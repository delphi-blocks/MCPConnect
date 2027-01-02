unit StorageServer.Tools;

{$SCOPEDENUMS ON}

interface

uses
  System.SysUtils,

  JRPC.Core,
  JRPC.Classes,

  MCPConnect.MCP.Attributes,
  MCPConnect.MCP.Response,
  MCPConnect.MCP.Middleware.Caching,
  MCPConnect.Storage;

type
  /// <summary>
  ///   Raw storage, shared by every caller: string values in a collection of the application's own, with an optional
  ///   time to live, enumerated through the store's IKeyValueEnumerable.
  /// </summary>
  /// <remarks>
  ///   Shared on purpose, so it works for any caller, anonymous or not: what one caller writes, every other one
  ///   reads. Per-user data is TProfileTools.
  /// </remarks>
  TNoteTools = class
  private const
    NotesCollection = 'notes';
    SInvalidName = 'Invalid name: use letters, digits, dot, dash and underscore, up to 64 characters';
  private
    [Context] FStorage: TMCPStorage;

    /// <summary>
    ///   Refuses a name the demo does not want as a key: WalKey takes up to 512 characters, this keeps them short
    ///   and readable in a FileTree folder.
    /// </summary>
    class function ValidName(const AName: string): Boolean; static;
  public
    [McpTool('note_put', 'Store a note under a name, shared with every caller. With ttl_seconds the note expires')]
    function NotePut(
      [McpParam('name', 'The note name: letters, digits, dot, dash and underscore, up to 64 characters')] const AName: string;
      [McpParam('text', 'What to remember')] const AText: string;
      [McpParam('ttl_seconds', 'Seconds before the note expires; 0 keeps it until deleted', 'optional')] ATTLSeconds: Integer = 0
    ): TMCPResponse<string>;

    [McpTool('note_get', 'Read a note back, with how long it has left when it expires', 'readonly')]
    function NoteGet(
      [McpParam('name', 'The note name')] const AName: string
    ): TMCPResponse<string>;

    [McpTool('note_list', 'List the names of the notes still alive', 'readonly')]
    function NoteList(): TMCPResponse<string>;

    [McpTool('note_delete', 'Delete a note', 'destructive,idempotent')]
    function NoteDelete(
      [McpParam('name', 'The note name')] const AName: string
    ): TMCPResponse<string>;
  end;

  /// <summary>
  ///   The caller's profile, as profile_set keeps it. Stored as camelCase JSON through Neon, like every other MCP
  ///   payload.
  /// </summary>
  TUserProfile = record
    DisplayName: string;
    Language: string;
    Units: string;
    UpdatedAt: TDateTime;
  end;

  /// <summary>
  ///   Typed, per-user storage: a record per caller through TMCPStorage.Typed&lt;T&gt;, keyed by TMCPIdentity.
  /// </summary>
  /// <remarks>
  ///   The key is '&lt;owner&gt;:profile' in the app collection: 'default' over STDIO, 'u_' and a SHA-256 of issuer and
  ///   subject over HTTP. A caller without an identity (the guest token) gets a tool error: a key shared by every such
  ///   caller would let any of them overwrite everybody's profile.
  /// </remarks>
  TProfileTools = class
  private const
    ProfileItem = 'profile';
    SNoIdentity = 'The profile is kept per user, and this request does not say who the user is. ' +
      'Over HTTP use the token alice or bob; guest is accepted but has no subject';
  private
    [Context] FStorage: TMCPStorage;
    [Context] FContext: TJRPCContext;
  public
    [McpTool('profile_set', 'Remember the caller''s display name, language and units. Kept per user')]
    function ProfileSet(
      [McpParam('display_name', 'How to address the user')] const ADisplayName: string;
      [McpParam('language', 'Preferred language, for instance "en" or "it"; en when omitted', 'optional')] const ALanguage: string = '';
      [McpParam('units', 'metric or imperial; metric when omitted', 'optional')] const AUnits: string = ''
    ): TMCPResponse<string>;

    [McpTool('profile_get', 'Read back the caller''s profile', 'readonly')]
    function ProfileGet(): TMCPResponse<string>;

    [McpTool('profile_clear', 'Forget the caller''s profile', 'destructive,idempotent')]
    function ProfileClear(): TMCPResponse<string>;
  end;

  /// <summary>
  ///   The response cache made visible: a slow tool whose calls are cached, the counters, and the manual switch.
  /// </summary>
  TCacheTools = class
  private
    [Context] FStorage: TMCPStorage;
    [Context] FCaching: TMCPResponseCaching;
    [Context] FContext: TJRPCContext;
  public
    /// <summary>
    ///   Slow on purpose (two seconds), and cached for 30 seconds per caller (EnableToolCallCaching in the config): a
    ///   second call with the same arguments comes back at once, with the same "computed at" time.
    /// </summary>
    [McpTool('exchange_rate', 'Look up an exchange rate (made up, slow on purpose; cached for 30 seconds)', 'readonly')]
    function ExchangeRate(
      [McpParam('from', 'Currency to convert from, for instance EUR')] const AFrom: string;
      [McpParam('to', 'Currency to convert to, for instance USD')] const ATo: string
    ): string;

    [McpTool('cache_stats', 'The response cache counters, per operation: hits, misses, stores, bypasses, errors', 'readonly')]
    function CacheStats(): string;

    [McpTool('cache_invalidate', 'Drop every cached response, so the next request of each kind runs again', 'idempotent')]
    function CacheInvalidate(): string;

    [McpTool('storage_info', 'Which store the server runs on, its collections, and who the caller is to it', 'readonly')]
    function StorageInfo(): string;
  end;

implementation

uses
  System.Classes, System.Generics.Collections, System.DateUtils, System.TypInfo, System.Hash,

  WalKey.Core,

  StorageServer.Config;

{ TNoteTools }

class function TNoteTools.ValidName(const AName: string): Boolean;
var
  LChar: Char;
begin
  if (AName = '') or (AName.Length > 64) then
    Exit(False);

  for LChar in AName do
    if not (CharInSet(LChar, ['a'..'z', 'A'..'Z', '0'..'9', '.', '-', '_'])) then
      Exit(False);

  Result := True;
end;

function TNoteTools.NotePut(const AName, AText: string; ATTLSeconds: Integer): TMCPResponse<string>;
begin
  if not ValidName(AName) then
    // TMCPResponse<string>: the tool answers a string (Ok), or, when the arguments are wrong, a ready-made result that
    // reports the failure to the model (Ready + TCallToolReply.Fail, isError: true) rather than a protocol error
    Exit(TMCPResponse<string>.Ready(TCallToolReply.Fail(SInvalidName)));
  if ATTLSeconds < 0 then
    Exit(TMCPResponse<string>.Ready(TCallToolReply.Fail('ttl_seconds cannot be negative')));

  // Collection(Name) is a view bound to one collection, prefixed like every other one (storagedemo_notes). The TTL
  // is in seconds; KV_NO_TTL keeps the entry until it is deleted
  if ATTLSeconds = 0 then
    FStorage.Collection(NotesCollection).Put(AName, AText)
  else
    FStorage.Collection(NotesCollection).Put(AName, AText, '', ATTLSeconds);

  if ATTLSeconds = 0 then
    Result := TMCPResponse<string>.Ok(Format('Saved "%s"', [AName]))
  else
    Result := TMCPResponse<string>.Ok(Format('Saved "%s" for %d seconds', [AName, ATTLSeconds]));
end;

function TNoteTools.NoteGet(const AName: string): TMCPResponse<string>;
var
  LEntry: TKVEntry;
  LText: string;
begin
  if not ValidName(AName) then
    Exit(TMCPResponse<string>.Ready(TCallToolReply.Fail('Invalid name')));

  // TryGetEntry rather than TryGet: the entry carries its expiry too. An expired entry is a miss, the store never
  // hands one out
  if not FStorage.Collection(NotesCollection).TryGetEntry(AName, '', LEntry) then
    Exit(TMCPResponse<string>.Ok(Format('No note named "%s" (never saved, deleted, or expired)', [AName])));

  LText := LEntry.Value;
  if LEntry.HasExpiry then
    LText := LText + sLineBreak + Format('(expires in %d seconds)',
      [Round(LEntry.TTLRemainingAt(TTimeZone.Local.ToUniversalTime(Now)))]);
  Result := TMCPResponse<string>.Ok(LText);
end;

function TNoteTools.NoteList: TMCPResponse<string>;
var
  LEnumerable: IKeyValueEnumerable;
  LKeys: TArray<string>;
begin
  // Enumeration is an optional capability: the memory and FileTree stores have it, the null store has nothing to
  // list. Store is the namespaced view, which takes and answers names without the prefix
  if not Supports(FStorage.Store, IKeyValueEnumerable, LEnumerable) then
    Exit(TMCPResponse<string>.Ok('This store cannot list its keys'));

  LKeys := LEnumerable.Keys(NotesCollection);
  if Length(LKeys) = 0 then
    Exit(TMCPResponse<string>.Ok('No notes'));

  TArray.Sort<string>(LKeys);
  Result := TMCPResponse<string>.Ok(string.Join(sLineBreak, LKeys));
end;

function TNoteTools.NoteDelete(const AName: string): TMCPResponse<string>;
begin
  if not ValidName(AName) then
    Exit(TMCPResponse<string>.Ready(TCallToolReply.Fail('Invalid name')));

  // Delete answers whether a live entry went: an expired one reports False even though its file is removed
  if FStorage.Collection(NotesCollection).Delete(AName) then
    Result := TMCPResponse<string>.Ok(Format('Deleted "%s"', [AName]))
  else
    Result := TMCPResponse<string>.Ok(Format('There was no note named "%s"', [AName]));
end;

{ TProfileTools }

function TProfileTools.ProfileSet(const ADisplayName, ALanguage, AUnits: string): TMCPResponse<string>;
var
  LKey, LLanguage, LUnits: string;
  LProfile: TUserProfile;
begin
  // The caller's own key, or nobody to keep the profile for
  if not TMCPIdentity.TryItemKey(FContext, ProfileItem, LKey) then
    Exit(TMCPResponse<string>.Ready(TCallToolReply.Fail(SNoIdentity)));

  // An argument the client leaves out arrives empty: RTTI does not carry the default value of a Delphi parameter, so
  // the "= ''" in the declaration only makes the argument optional, and the real default is applied here
  LLanguage := ALanguage.Trim.ToLower;
  if LLanguage = '' then
    LLanguage := 'en';

  LUnits := AUnits.Trim.ToLower;
  if LUnits = '' then
    LUnits := 'metric';
  if (LUnits <> 'metric') and (LUnits <> 'imperial') then
    Exit(TMCPResponse<string>.Ready(TCallToolReply.Fail('units must be metric or imperial')));

  LProfile.DisplayName := ADisplayName.Trim;
  LProfile.Language := LLanguage;
  LProfile.Units := LUnits;
  LProfile.UpdatedAt := Now();

  // Typed<T> writes a Delphi type through Neon; MCP_COLLECTION_APP is the collection kept for the application
  FStorage.Typed<TUserProfile>(MCP_COLLECTION_APP).Put(LKey, LProfile);

  Result := TMCPResponse<string>.Ok(Format('Saved the profile of %s', [LProfile.DisplayName]));
end;

function TProfileTools.ProfileGet: TMCPResponse<string>;
var
  LKey: string;
  LProfile: TUserProfile;
begin
  if not TMCPIdentity.TryItemKey(FContext, ProfileItem, LKey) then
    Exit(TMCPResponse<string>.Ready(TCallToolReply.Fail(SNoIdentity)));

  if not FStorage.Typed<TUserProfile>(MCP_COLLECTION_APP).TryGet(LKey, LProfile) then
    Exit(TMCPResponse<string>.Ok('No profile saved yet: profile_set saves one'));

  Result := TMCPResponse<string>.Ok(
    'Display name: ' + LProfile.DisplayName + sLineBreak +
    'Language: ' + LProfile.Language + sLineBreak +
    'Units: ' + LProfile.Units + sLineBreak +
    'Saved on ' + DateTimeToStr(LProfile.UpdatedAt));
end;

function TProfileTools.ProfileClear: TMCPResponse<string>;
var
  LKey: string;
begin
  if not TMCPIdentity.TryItemKey(FContext, ProfileItem, LKey) then
    Exit(TMCPResponse<string>.Ready(TCallToolReply.Fail(SNoIdentity)));

  if FStorage.Typed<TUserProfile>(MCP_COLLECTION_APP).Delete(LKey) then
    Result := TMCPResponse<string>.Ok('Profile deleted')
  else
    Result := TMCPResponse<string>.Ok('There was no profile to delete');
end;

{ TCacheTools }

function TCacheTools.ExchangeRate(const AFrom, ATo: string): string;
var
  LFrom, LTo: string;
  LRate: Double;
begin
  LFrom := AFrom.Trim.ToUpper;
  LTo := ATo.Trim.ToUpper;

  // The expensive part a cache is for
  TThread.Sleep(2000);

  // Made up, but stable for a pair: the same question gets the same answer
  if LFrom = LTo then
    LRate := 1
  else
    LRate := 0.5 + (THashBobJenkins.GetHashValue(LFrom + '/' + LTo) and $FFFF) / $FFFF;

  // The time tells a computed answer from a cached one: a hit repeats it
  Result := Format('1 %s = %.4f %s (computed at %s)', [LFrom, LRate, LTo, FormatDateTime('hh:nn:ss', Now)]);
end;

function TCacheTools.CacheStats: string;
var
  LOperation: TMCPCacheOperation;
  LStats: TMCPCacheStats;
  LLines: TStringList;
begin
  LLines := TStringList.Create;
  try
    LLines.Add(Format('%-14s %6s %6s %6s %8s %6s', ['operation', 'hits', 'misses', 'stores', 'bypasses', 'errors']));
    for LOperation := Low(TMCPCacheOperation) to High(TMCPCacheOperation) do
    begin
      LStats := FCaching.Stats(LOperation);
      LLines.Add(Format('%-14s %6d %6d %6d %8d %6d', [GetEnumName(TypeInfo(TMCPCacheOperation), Ord(LOperation)),
        LStats.Hits, LStats.Misses, LStats.Stores, LStats.Bypasses, LStats.Errors]));
    end;

    LStats := FCaching.Stats;
    LLines.Add(Format('%-14s %6d %6d %6d %8d %6d', ['total', LStats.Hits, LStats.Misses, LStats.Stores,
      LStats.Bypasses, LStats.Errors]));

    // This call is a tools/call too, and not cached: it runs every time and counts as a bypass of its own
    Result := LLines.Text.TrimRight;
  finally
    LLines.Free;
  end;
end;

function TCacheTools.CacheInvalidate: string;
begin
  // Writes a new generation for every operation: the old entries are never read again and leave by their TTL
  FCaching.InvalidateAll;
  Result := 'Every cached response is invalidated';
end;

function TCacheTools.StorageInfo: string;
var
  LOwner: string;
  LEnumerable: IKeyValueEnumerable;
  LLines: TStringList;
begin
  LLines := TStringList.Create;
  try
    LLines.Add('Store: ' + GetEnumName(TypeInfo(TDemoStore), Ord(TServerConfigurator.Store)));
    if TServerConfigurator.Store = TDemoStore.FileTree then
      LLines.Add('Folder: ' + TServerConfigurator.StorePath);
    LLines.Add('Prefix: ' + FStorage.Prefix);

    if Supports(FStorage.Store, IKeyValueEnumerable, LEnumerable) then
      LLines.Add('Collections: ' + string.Join(', ', LEnumerable.Collections));

    // Who the caller is, to the store and to the cache: two different rules on purpose. The owner is the person
    // (issuer + subject); the cache partition is the grant (it adds the client id and the scope)
    if TMCPIdentity.TryUserKey(FContext, LOwner) then
      LLines.Add('Owner key: ' + LOwner)
    else
      LLines.Add('Owner key: none (no per-user storage for this caller)');
    LLines.Add('Cache partition: ' + TMCPIdentity.PartitionKey(FContext));

    Result := LLines.Text.TrimRight;
  finally
    LLines.Free;
  end;
end;

end.
