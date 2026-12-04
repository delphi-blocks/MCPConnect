{******************************************************************************}
{                                                                              }
{  Delphi MCP Connect Library                                                  }
{                                                                              }
{  Copyright (c) Paolo Rossi <dev@paolorossi.net>                              }
{                Luca Minuti <code@lucaminuti.it>                              }
{  All rights reserved.                                                        }
{                                                                              }
{  https://github.com/delphi-blocks/MCPConnect                                 }
{                                                                              }
{  Licensed under the MIT license                                              }
{                                                                              }
{******************************************************************************}

/// <summary>
///   The key-value store MCPConnect and the application share, built on
///   WalKey (Libs/WalKey).
///
///   TMCPStorage keeps the store the application handed in and a namespaced
///   view of it, so every collection MCPConnect writes lands under one prefix
///   ('mcpconnect_cache', 'mcpconnect_oauth-keys', ...). Several servers can
///   then share one store, each with its own prefix.
///
///   TMCPIdentity derives from a request whom per-user data belongs to, and
///   which response-cache partition a request falls in.
/// </summary>
unit MCPConnect.Storage;

{$I MCPConnect.inc}
{$SCOPEDENUMS ON}

interface

uses
  System.SysUtils,

  Neon.Core.Persistence,

  WalKey.Core,
  WalKey.Adapters.Entity,

  JRPC.Core;

const
  /// <summary>
  ///   The namespace MCPConnect's collections live in unless the application
  ///   chooses another.
  /// </summary>
  MCP_STORAGE_PREFIX_DEFAULT = 'mcpconnect';

  /// <summary>
  ///   Between the prefix and a collection name. '_' keeps FileTree folder
  ///   names readable: 'mcpconnect_cache'.
  /// </summary>
  MCP_STORAGE_SEPARATOR = '_';

  /// <summary>
  ///   Between the parts of a key: '&lt;op&gt;:&lt;gen&gt;:...',
  ///   '&lt;owner&gt;:&lt;item&gt;'.
  /// </summary>
  MCP_KEY_SEPARATOR = ':';

  /// <summary>
  ///   How many entries a memory store built by TMCPStorageFactory holds
  ///   before it evicts the soonest to expire.
  /// </summary>
  MCP_STORAGE_MAX_ENTRIES_DEFAULT = 10000;

  MCP_COLLECTION_CACHE = 'cache';
  MCP_COLLECTION_CACHE_GEN = 'cache-gen';
  MCP_COLLECTION_OAUTH_METADATA = 'oauth-metadata';
  MCP_COLLECTION_OAUTH_KEYS = 'oauth-keys';
  MCP_COLLECTION_OAUTH_PROXY = 'oauth-metadata-proxy';
  MCP_COLLECTION_APP = 'app';

  /// <summary>
  ///   The owner of what a STDIO server keeps per user. The client launched
  ///   the process for one user, so there is one owner, and with a FileTree
  ///   store what it set survives a restart.
  /// </summary>
  MCP_OWNER_DEFAULT = 'default';

  /// <summary>
  ///   Starts the owner key of an authenticated caller: 'u_' and the SHA-256
  ///   of issuer and subject, in lower-case hex.
  /// </summary>
  MCP_OWNER_USER_PREFIX = 'u_';

  /// <summary>
  ///   The cache partition of a request nobody authenticated, and of one
  ///   carrying the static shared token, which is a gate and not an
  ///   identity.
  /// </summary>
  MCP_PARTITION_ANONYMOUS = 'anon';

  /// <summary>
  ///   How many hex digits of the identity hash name a private cache
  ///   partition.
  /// </summary>
  MCP_PARTITION_LENGTH = 16;

resourcestring
  SMCPStorageNoStore = 'Storage is not configured; call .Plugin.Configure<IStorageConfig> first';
  SMCPStorageNilStore = 'TMCPStorage needs a store';
  SMCPStorageNoPrefix = 'A storage key prefix cannot be empty';
  SMCPStorageCustomBackend = 'A custom store is built by the application, not by TMCPStorageFactory';
  SMCPIdentityNoOwner = 'A per-user key needs an owner';
  SMCPIdentityNoItem = 'A per-user key needs an item name';

type
  /// <summary>
  ///   The store MCPConnect and the application share.
  /// </summary>
  /// <remarks>
  ///   A plain TObject on purpose: Middleware.AddShared takes ownership and
  ///   frees it, which would bypass the reference count of a
  ///   TInterfacedObject implementing IKeyValue.
  /// </remarks>
  TMCPStorage = class
  private
    FRaw: IKeyValue;
    FBase: IKeyValue;
    FStore: IKeyValue;
    FPrefix: string;
  public
    /// <param name="AStore">
    ///   The store to share; nil is refused. Not wrapped in place: the
    ///   storage keeps it as is and builds the namespaced view next to it.
    /// </param>
    /// <param name="APrefix">
    ///   The namespace every collection is put in; an empty one is refused.
    /// </param>
    /// <param name="ABase">
    ///   The store under a near cache MCPConnect put over AStore, so that
    ///   culling and the memory store's counters still reach it. nil when
    ///   there is none: AStore is the base then.
    /// </param>
    /// <exception cref="EKVArgumentError">
    ///   A nil store, or an empty or ambiguous prefix.
    /// </exception>
    constructor Create(const AStore: IKeyValue; const APrefix: string = MCP_STORAGE_PREFIX_DEFAULT; const ABase: IKeyValue = nil);

    /// <summary>
    ///   A view bound to one collection, the prefix applied.
    /// </summary>
    /// <param name="AName">
    ///   The collection name as MCPConnect or the application calls it.
    /// </param>
    function Collection(const AName: string): IKeyValue;

    /// <summary>
    ///   Typed access to one collection over Neon.
    /// </summary>
    /// <param name="AName">
    ///   The collection every call lands in.
    /// </param>
    /// <param name="AConfig">
    ///   How Neon serializes. nil means MCPNeonConfig, the shape of every
    ///   other MCP payload, not Neon's own default.
    /// </param>
    /// <remarks>
    ///   A class T needs a parameterless constructor, and every instance a
    ///   read returns is owned by the caller.
    /// </remarks>
    function Typed<T>(const AName: string; const AConfig: INeonConfiguration = nil): IKVEntityAdapter<T>;

    /// <summary>
    ///   Sweeps expired entries from the whole store, other prefixes
    ///   included, which is harmless since only expired entries go.
    /// </summary>
    /// <returns>
    ///   How many entries were removed; 0 when the store cannot cull.
    /// </returns>
    /// <remarks>
    ///   Goes through Base: the prefix wrapper does not offer
    ///   IKeyValueCullable, and a near cache would hide the store under it. A wrapper the application built may declare the
    ///   capability and still refuse the call; that is answered 0 too.
    /// </remarks>
    function Cull: Integer;

    /// <summary>
    ///   The namespaced view: what every collection MCPConnect uses is read
    ///   from and written to.
    /// </summary>
    property Store: IKeyValue read FStore;

    /// <summary>
    ///   The store as the application handed it in, without the prefix.
    ///   Capability checks go here, never through Store.
    /// </summary>
    property Raw: IKeyValue read FRaw;

    /// <summary>
    ///   The store under the near cache IStorageConfig.SetNearCache put over
    ///   Raw; Raw itself when there is none. What Cull and the memory
    ///   store's counters (evictions, size) read.
    /// </summary>
    property Base: IKeyValue read FBase;

    /// <summary>
    ///   The namespace in use.
    /// </summary>
    property Prefix: string read FPrefix;
  end;

  /// <summary>
  ///   The stores TMCPStorageFactory can build.
  /// </summary>
  TMCPStorageBackend = (
    /// <summary>
    ///   In process, lost on restart, bounded by MaxEntries.
    /// </summary>
    Memory,

    /// <summary>
    ///   One folder per collection, one file per entry, under a dedicated
    ///   root.
    /// </summary>
    FileTree,

    /// <summary>
    ///   Keeps nothing: every read misses.
    /// </summary>
    Null,

    /// <summary>
    ///   A store the application builds itself (NATS, a wrapper stack).
    ///   The factory refuses it.
    /// </summary>
    Custom);

  TMCPStorageFactory = record
    /// <summary>
    ///   Builds one of the stores WalKey ships.
    /// </summary>
    /// <param name="ABackend">
    ///   Which store; Custom is refused.
    /// </param>
    /// <param name="APath">
    ///   The root folder for FileTree, ignored otherwise. It must be dedicated
    ///   to the store: destroying the store deletes every folder under it.
    /// </param>
    /// <param name="AMaxEntries">
    ///   The capacity of a Memory store, ignored otherwise; 0 is no limit.
    /// </param>
    /// <exception cref="EKVArgumentError">
    ///   Custom, or FileTree without a path.
    /// </exception>
    class function Create(ABackend: TMCPStorageBackend; const APath: string = '';
      AMaxEntries: Integer = MCP_STORAGE_MAX_ENTRIES_DEFAULT): IKeyValue; static;

    /// <summary>
    ///   Puts every collection of a store under a prefix, so several servers
    ///   can share it.
    /// </summary>
    /// <param name="AStore">
    ///   The store to wrap.
    /// </param>
    /// <param name="APrefix">
    ///   The namespace; an empty one is refused.
    /// </param>
    class function Namespaced(const AStore: IKeyValue; const APrefix: string): IKeyValue; static;
  end;

  /// <summary>
  ///   Whom a request is for, derived from the request itself: 2026-07-28 has
  ///   no session to hang per-user state on.
  /// </summary>
  /// <remarks>
  ///   Two rules, side by side, so that neither is reinvented in a tool. The
  ///   owner (TryUserKey) is the person: issuer and subject, the same in
  ///   every MCP client and across a change of scopes, which is what
  ///   preferences want. The partition (PartitionKey) is the grant: issuer,
  ///   subject, client and scope, which is what the response cache wants,
  ///   since the handlers authorize on scopes below it.
  ///
  ///   Both read TMCPAccessToken.Authenticated, never whether a token is in
  ///   the context: the transport puts one into every request, empty when
  ///   nobody authenticated. The static shared token (IAuthTokenConfig) does
  ///   not set it: it is a gate, and everybody holding it is the same caller.
  ///
  ///   The issuer is hashed in the form TOAuthMetadataProvider.NormalizeIssuer
  ///   gives it, since the validator accepts every spelling SameIssuer folds
  ///   (a trailing slash, the case of scheme and host) as one issuer: the
  ///   same person must not get a second owner from a second spelling.
  /// </remarks>
  TMCPIdentity = record
  public
    /// <summary>
    ///   The owner of what the caller keeps in the store.
    /// </summary>
    /// <param name="AContext">
    ///   The request context, as a tool gets it with [Context].
    /// </param>
    /// <param name="AKey">
    ///   MCP_OWNER_DEFAULT over STDIO; MCP_OWNER_USER_PREFIX and the SHA-256
    ///   of issuer and subject for a caller a validator authenticated over
    ///   HTTP; '' when the answer is False.
    /// </param>
    /// <returns>
    ///   False for an anonymous HTTP request, for one carrying only the
    ///   static shared token, for an authenticated token without a subject,
    ///   and for a context with no transport request in it. Nothing may then
    ///   be kept per user: a shared owner would let any caller change
    ///   everybody's data.
    /// </returns>
    /// <remarks>
    ///   STDIO is recognized by the transport (TMCPTransportRequest.Protocol),
    ///   never by a missing token, so an anonymous HTTP request cannot fall
    ///   back to the STDIO owner. Undefined counts as HTTP.
    /// </remarks>
    class function TryUserKey(AContext: TJRPCContext; out AKey: string): Boolean; static;

    /// <summary>
    ///   The key of one item the caller keeps: '&lt;owner&gt;:&lt;item&gt;',
    ///   the owner being TryUserKey's.
    /// </summary>
    /// <param name="AContext">
    ///   The request context.
    /// </param>
    /// <param name="AItem">
    ///   The item, named by the application ('todo.preferences',
    ///   'delphi.versions'). Never anything personal: it is stored as is.
    /// </param>
    /// <param name="AKey">
    ///   The key to read and write in MCP_COLLECTION_APP; '' when the answer
    ///   is False.
    /// </param>
    /// <returns>
    ///   False whenever TryUserKey is.
    /// </returns>
    /// <exception cref="EKVArgumentError">
    ///   An empty item.
    /// </exception>
    class function TryItemKey(AContext: TJRPCContext; const AItem: string; out AKey: string): Boolean; static;

    /// <summary>
    ///   '&lt;owner&gt;:&lt;item&gt;', for an owner already known.
    /// </summary>
    /// <exception cref="EKVArgumentError">
    ///   An empty owner or item.
    /// </exception>
    class function ItemKey(const AOwner, AItem: string): string; static;

    /// <summary>
    ///   The response-cache partition of a request.
    /// </summary>
    /// <param name="AContext">
    ///   The request context; nil reads as anonymous.
    /// </param>
    /// <returns>
    ///   MCP_PARTITION_ANONYMOUS for a request nobody authenticated (STDIO
    ///   included) or carrying the static shared token; '' for an
    ///   authenticated token without a subject, which must not be cached at
    ///   all (no identity, no cache); otherwise MCP_PARTITION_LENGTH hex
    ///   digits of the SHA-256 of issuer, subject, client id and scope.
    /// </returns>
    /// <remarks>
    ///   The subject is the stable part: hashing the whole token would turn
    ///   every refresh into a cold cache.
    /// </remarks>
    class function PartitionKey(AContext: TJRPCContext): string; static;
  end;

implementation

uses
  System.Hash,

  WalKey.Wrappers,
  WalKey.Stores.Memory,
  WalKey.Stores.FileTree,
  WalKey.Stores.Null,
  WalKey.Adapters.Neon,

  MCPConnect.MCP.Types.Base,
  MCPConnect.Security.Jwks,
  MCPConnect.Transport.Base;

{ TMCPStorage }

constructor TMCPStorage.Create(const AStore: IKeyValue; const APrefix: string; const ABase: IKeyValue);
begin
  inherited Create;
  if not Assigned(AStore) then
    raise EKVArgumentError.Create(SMCPStorageNilStore);

  FRaw := AStore;
  if Assigned(ABase) then
    FBase := ABase
  else
    FBase := AStore;
  FPrefix := APrefix;
  FStore := TMCPStorageFactory.Namespaced(AStore, APrefix);
end;

function TMCPStorage.Collection(const AName: string): IKeyValue;
begin
  Result := FStore.Collection(AName);
end;

function TMCPStorage.Typed<T>(const AName: string; const AConfig: INeonConfiguration): IKVEntityAdapter<T>;
var
  LConfig: INeonConfiguration;
begin
  // TKVNeonAdapter maps nil to TNeonConfiguration.Default, whose casing and
  // visibility differ from every other MCP payload
  LConfig := AConfig;
  if not Assigned(LConfig) then
    LConfig := MCPNeonConfig;

  Result := TKVNeonAdapter<T>.Create(FStore, AName, LConfig);
end;

function TMCPStorage.Cull: Integer;
var
  LCullable: IKeyValueCullable;
begin
  if not Supports(FBase, IKeyValueCullable, LCullable) then
    Exit(0);

  try
    Result := LCullable.Cull;
  except
    // A wrapper may declare the capability and only honour it when the store
    // under it does (TKVThreadSafeWrapper over a store that cannot cull)
    on EKVStoreError do
      Result := 0;
    on EKVArgumentError do
      Result := 0;
  end;
end;

{ TMCPStorageFactory }

class function TMCPStorageFactory.Create(ABackend: TMCPStorageBackend;
  const APath: string; AMaxEntries: Integer): IKeyValue;
var
  LMemory: TKVMemoryStore;
begin
  case ABackend of
    TMCPStorageBackend.Memory:
    begin
      LMemory := TKVMemoryStore.Create;
      Result := LMemory;
      LMemory.MaxEntries := AMaxEntries;
    end;
    TMCPStorageBackend.FileTree:
      Result := TKVFileTreeStore.Create(APath);
    TMCPStorageBackend.Null:
      Result := TKVNullStore.Create;
  else
    raise EKVArgumentError.Create(SMCPStorageCustomBackend);
  end;
end;

class function TMCPStorageFactory.Namespaced(const AStore: IKeyValue;
  const APrefix: string): IKeyValue;
begin
  if APrefix = '' then
    raise EKVArgumentError.Create(SMCPStorageNoPrefix);

  Result := TKVPrefixCollectionsWrapper.Create(AStore, APrefix, MCP_STORAGE_SEPARATOR);
end;

{ TMCPIdentity }

class function TMCPIdentity.TryUserKey(AContext: TJRPCContext; out AKey: string): Boolean;
var
  LRequest: TMCPTransportRequest;
  LToken: TMCPAccessToken;
begin
  AKey := '';
  if not Assigned(AContext) then
    Exit(False);

  // Without the transport nobody can tell STDIO from an anonymous HTTP
  // request (a test calling the API directly): fail closed
  LRequest := AContext.FindContextDataAs<TMCPTransportRequest>;
  if not Assigned(LRequest) then
    Exit(False);

  if LRequest.Protocol = TTransportProtocol.Stdio then
  begin
    AKey := MCP_OWNER_DEFAULT;
    Exit(True);
  end;

  // Every request carries a token, empty when nobody authenticated:
  // Authenticated is what says somebody did
  LToken := AContext.FindContextDataAs<TMCPAccessToken>;
  if not Assigned(LToken) or not LToken.Authenticated or (LToken.Subject = '') then
    Exit(False);

  // Not the client nor the scope: the same person in another client, or
  // with other scopes, keeps the same data
  AKey := MCP_OWNER_USER_PREFIX + THashSHA2.GetHashString(
    TOAuthMetadataProvider.NormalizeIssuer(LToken.Issuer) + #10 + LToken.Subject,
    THashSHA2.TSHA2Version.SHA256);
  Result := True;
end;

class function TMCPIdentity.TryItemKey(AContext: TJRPCContext; const AItem: string; out AKey: string): Boolean;
var
  LOwner: string;
begin
  // Refused whoever asks, not only when there is an owner to build it for
  if AItem = '' then
    raise EKVArgumentError.Create(SMCPIdentityNoItem);

  Result := TryUserKey(AContext, LOwner);
  if Result then
    AKey := ItemKey(LOwner, AItem)
  else
    AKey := '';
end;

class function TMCPIdentity.ItemKey(const AOwner, AItem: string): string;
begin
  if AOwner = '' then
    raise EKVArgumentError.Create(SMCPIdentityNoOwner);
  if AItem = '' then
    raise EKVArgumentError.Create(SMCPIdentityNoItem);

  Result := AOwner + MCP_KEY_SEPARATOR + AItem;
end;

class function TMCPIdentity.PartitionKey(AContext: TJRPCContext): string;
var
  LToken: TMCPAccessToken;
begin
  LToken := nil;
  if Assigned(AContext) then
    LToken := AContext.FindContextDataAs<TMCPAccessToken>;

  // The static shared token leaves Authenticated False, and everybody
  // holding it is rightly the same caller
  if not Assigned(LToken) or not LToken.Authenticated then
    Exit(MCP_PARTITION_ANONYMOUS);

  // Authenticated, and nobody in particular: no identity, no cache
  if LToken.Subject = '' then
    Exit('');

  Result := THashSHA2.GetHashString(
    TOAuthMetadataProvider.NormalizeIssuer(LToken.Issuer) + #10 + LToken.Subject + #10 +
    LToken.ClientId + #10 + LToken.Scope,
    THashSHA2.TSHA2Version.SHA256).Substring(0, MCP_PARTITION_LENGTH);
end;

end.
