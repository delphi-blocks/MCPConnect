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
///   IStorageConfig: the store a server shares with the application, and the
///   server-side response cache built on it.
///
///     FServer.Plugin.Configure&lt;IStorageConfig&gt;
///       .UseMemory
///       .EnableResponseCaching
///     .ApplyConfig;
///
///   ApplyConfig builds the store once, hands it (as TMCPStorage) and the
///   cache (TMCPResponseCaching) to the middleware list, which owns both and
///   publishes them into every request context, registers the caching
///   middleware when caching is on, connects the cache to
///   IMCPConfig.Subscriptions so that announcing a change invalidates it, and
///   moves the OAuth caches (IOAuthConfig) onto the store.
/// </summary>
unit MCPConnect.Configuration.Storage;

{$I MCPConnect.inc}
{$SCOPEDENUMS ON}

interface

uses
  System.SysUtils,

  WalKey.Core,

  MCPConnect.Configuration.Core,
  MCPConnect.MCP.Types.Base,
  MCPConnect.Storage,
  MCPConnect.MCP.Middleware.Caching;

resourcestring
  SStoragePublicScopeRefusedFmt = 'A public cache scope is refused for [%s]: the operation ' +
    'authorizes each caller, so a shared entry would answer every caller with the first ' +
    'one''s result';
  SStorageNearCacheArgs = 'SetNearCache needs a positive max age and a positive entry count';
  SStorageNearCacheRefusedFmt = 'A near cache needs a store that can be watched, and the %s ' +
    'store cannot: %s';
  SStorageNoMiddlewareList = 'IStorageConfig needs an application with a middleware list';
  SStorageNegativeMaxEntries = 'SetMaxEntries cannot be negative (0 is no limit)';
  SStorageCustomAuthorizerWarning = 'Response caching is on and a custom authorizer is ' +
    'installed, but no cache vary hook is set on [%s]: a cached answer skips the authorizer, ' +
    'so the key must capture everything it decides on. Use IStorageConfig.SetCacheVary, or ' +
    'leave the operation uncached.';

type
  /// <summary>
  ///   The storage plugin of a server.
  /// </summary>
  /// <remarks>
  ///   Configure it before ApplyConfig: ApplyConfig builds the store and the
  ///   cache once, and a second call changes nothing.
  /// </remarks>
  IStorageConfig = interface(IJRPCConfiguration)
    ['{EB43D3AE-10E6-4FDD-8E83-6D9BD7B373A7}']

    /// <summary>
    ///   An in-process store, lost on restart, bounded by SetMaxEntries. The
    ///   default.
    /// </summary>
    function UseMemory: IStorageConfig;

    /// <summary>
    ///   One folder per collection and one file per entry under APath, which
    ///   must be dedicated to the store: destroying it deletes every folder
    ///   under the root.
    /// </summary>
    function UseFileTree(const APath: string): IStorageConfig;

    /// <summary>
    ///   A store that keeps nothing: every read misses.
    /// </summary>
    function UseNull: IStorageConfig;

    /// <summary>
    ///   A store the application built (NATS, a wrapper stack). Taken as it
    ///   is; it must be thread-safe.
    /// </summary>
    function SetStore(const AStore: IKeyValue): IStorageConfig;

    /// <summary>
    ///   The namespace every collection is put in. Two servers sharing one
    ///   store need one each.
    /// </summary>
    function SetKeyPrefix(const APrefix: string): IStorageConfig;

    /// <summary>
    ///   TKVMemoryStore.MaxEntries for UseMemory; 0 is no limit. Default
    ///   MCP_STORAGE_MAX_ENTRIES_DEFAULT.
    /// </summary>
    function SetMaxEntries(AMaxEntries: Integer): IStorageConfig;

    /// <summary>
    ///   Puts an in-process near cache (TKVNearCacheWrapper) over the store,
    ///   for a remote one such as NATS. Pointless over Memory.
    /// </summary>
    /// <param name="AMaxAgeSeconds">
    ///   How long a near copy is trusted at most.
    /// </param>
    /// <param name="AMaxEntries">
    ///   How many near copies are kept.
    /// </param>
    /// <remarks>
    ///   The store must be watchable. ApplyConfig checks the store itself,
    ///   by opening a watch, and refuses one that cannot (FileTree, Null).
    /// </remarks>
    function SetNearCache(AMaxAgeSeconds, AMaxEntries: Integer): IStorageConfig;

    /// <summary>
    ///   Registers the caching middleware, with the default policies:
    ///   server/discover and the three lists cached, resources/read,
    ///   prompts/get and tools/call not.
    /// </summary>
    function EnableResponseCaching(const AEnabled: Boolean = True): IStorageConfig;

    /// <summary>
    ///   Whether the cache's counters and store gauges are also recorded into
    ///   MCPConnect.Metrics (meter MCP_CACHE_METER). On by default; the
    ///   cache's own Stats count either way.
    /// </summary>
    function SetCacheMetrics(AEnabled: Boolean): IStorageConfig;

    /// <summary>
    ///   How one operation is cached; turns response caching on.
    /// </summary>
    /// <param name="AOperation">
    ///   The operation.
    /// </param>
    /// <param name="ATTLSeconds">
    ///   The entry lifetime; 0 or less turns the operation off.
    /// </param>
    /// <param name="AScope">
    ///   Private keys by the caller; public shares one entry.
    /// </param>
    /// <exception cref="EJRPCException">
    ///   ScopePublic on tools/call, resources/read or prompts/get, which
    ///   authorize each caller.
    /// </exception>
    function SetCachePolicy(AOperation: TMCPCacheOperation; ATTLSeconds: Integer;
      AScope: TCacheScope = TCacheScope.ScopePrivate): IStorageConfig;

    /// <summary>
    ///   Which targets of an operation are cached (tool name, prompt name,
    ///   resource uri). nil caches every target.
    /// </summary>
    function SetCacheFilter(AOperation: TMCPCacheOperation;
      const AFilter: TMCPCacheFilter): IStorageConfig;

    /// <summary>
    ///   Adds an application value to the key of an operation: what its
    ///   answer varies on that the request does not say.
    /// </summary>
    function SetCacheVary(AOperation: TMCPCacheOperation;
      const AVary: TMCPCacheVary): IStorageConfig;

    /// <summary>
    ///   Caches tools/call for the tools named (every tool when the list is
    ///   empty); turns response caching on. Only for tools without side
    ///   effects.
    /// </summary>
    function EnableToolCallCaching(const AToolNames: TArray<string>;
      ATTLSeconds: Integer): IStorageConfig;

    /// <summary>
    ///   Caches prompts/get for the prompts named (every prompt when the list
    ///   is empty); turns response caching on.
    /// </summary>
    function EnablePromptGetCaching(const APromptNames: TArray<string>;
      ATTLSeconds: Integer): IStorageConfig;

    /// <summary>
    ///   The storage, nil until ApplyConfig. Owned by the server.
    /// </summary>
    function Storage: TMCPStorage;

    /// <summary>
    ///   The response cache, nil until ApplyConfig. Owned by the server.
    /// </summary>
    function Caching: TMCPResponseCaching;
  end;

  [Implements(IStorageConfig)]
  TStorageConfig = class(TJRPCConfiguration, IStorageConfig)
  private
    FBackend: TMCPStorageBackend;
    FPath: string;
    FPrefix: string;
    FCustom: IKeyValue;
    FMaxEntries: Integer;
    FNearCacheMaxAge: Integer;
    FNearCacheMaxEntries: Integer;
    FCachingEnabled: Boolean;
    FCacheMetrics: Boolean;
    FPolicies: TMCPCachePolicies;

    /// <summary>
    ///   ApplyConfig ran once: a second call changes nothing. The middleware
    ///   list does not dedupe, so without this a second call would register a
    ///   second caching middleware over the same cache.
    /// </summary>
    FBuilt: Boolean;

    /// <summary>
    ///   Not owned: AddShared hands it to the middleware list, which frees it
    ///   before this configuration is destroyed. Freeing it here is a double
    ///   free.
    /// </summary>
    FStorage: TMCPStorage;

    /// <summary>
    ///   Not owned; see FStorage.
    /// </summary>
    FCaching: TMCPResponseCaching;

    /// <summary>
    ///   The store ApplyConfig wraps: the backend, then the near cache.
    ///   Raises before anything is owned, so a refusal leaves nothing behind.
    /// </summary>
    /// <param name="ABase">
    ///   The backend under the near cache; the result itself when there is
    ///   no near cache.
    /// </param>
    function BuildStore(out ABase: IKeyValue): IKeyValue;

    /// <summary>
    ///   Connects the cache to IMCPConfig.Subscriptions, and warns about a
    ///   custom authorizer the key cannot see.
    /// </summary>
    procedure ConnectSubscriptions;
    procedure WarnCustomAuthorizer;

    /// <summary>
    ///   Hands the store to an OAuth configuration that already exists: the
    ///   half of the wiring for OAuth configured first. TOAuthConfig.ApplyConfig
    ///   does the other half, so the order of the two does not matter.
    /// </summary>
    procedure ConnectOAuth;

    function BackendName: string;
  public
    constructor Create(AApp: IJRPCApplication); override;

    function ApplyConfig: IJRPCApplication; override;

    { IStorageConfig }
    function UseMemory: IStorageConfig;
    function UseFileTree(const APath: string): IStorageConfig;
    function UseNull: IStorageConfig;
    function SetStore(const AStore: IKeyValue): IStorageConfig;
    function SetKeyPrefix(const APrefix: string): IStorageConfig;
    function SetMaxEntries(AMaxEntries: Integer): IStorageConfig;
    function SetNearCache(AMaxAgeSeconds, AMaxEntries: Integer): IStorageConfig;
    function EnableResponseCaching(const AEnabled: Boolean = True): IStorageConfig;
    function SetCacheMetrics(AEnabled: Boolean): IStorageConfig;
    function SetCachePolicy(AOperation: TMCPCacheOperation; ATTLSeconds: Integer;
      AScope: TCacheScope = TCacheScope.ScopePrivate): IStorageConfig;
    function SetCacheFilter(AOperation: TMCPCacheOperation;
      const AFilter: TMCPCacheFilter): IStorageConfig;
    function SetCacheVary(AOperation: TMCPCacheOperation;
      const AVary: TMCPCacheVary): IStorageConfig;
    function EnableToolCallCaching(const AToolNames: TArray<string>;
      ATTLSeconds: Integer): IStorageConfig;
    function EnablePromptGetCaching(const APromptNames: TArray<string>;
      ATTLSeconds: Integer): IStorageConfig;
    function Storage: TMCPStorage;
    function Caching: TMCPResponseCaching;

    /// <summary>
    ///   Whether response caching is on.
    /// </summary>
    property CachingEnabled: Boolean read FCachingEnabled;

    /// <summary>
    ///   The policies the cache is (or will be) built with.
    /// </summary>
    property Policies: TMCPCachePolicies read FPolicies;
  end;

implementation

uses
  JRPC.Core,

  Logify,

  WalKey.Wrappers,

  MCPConnect.JRPC.Middleware,
  MCPConnect.MCP.Authorization,
  MCPConnect.Configuration.MCP,
  // Reaches back to this unit for the other half of the OAuth wiring
  MCPConnect.Configuration.Auth;

/// <summary>
///   A filter that caches the targets named, every target when there is none.
/// </summary>
function NamesFilter(const ANames: TArray<string>): TMCPCacheFilter;
var
  LNames: TArray<string>;
begin
  if Length(ANames) = 0 then
    Exit(nil);

  LNames := Copy(ANames);
  Result :=
    function (AContext: TJRPCContext; AParams: TRequestMetaParams; const ATarget: string): Boolean
    var
      LName: string;
    begin
      for LName in LNames do
        if LName = ATarget then
          Exit(True);
      Result := False;
    end;
end;

{ TStorageConfig }

constructor TStorageConfig.Create(AApp: IJRPCApplication);
begin
  inherited;
  FBackend := TMCPStorageBackend.Memory;
  FPrefix := MCP_STORAGE_PREFIX_DEFAULT;
  FMaxEntries := MCP_STORAGE_MAX_ENTRIES_DEFAULT;
  FPolicies := TMCPResponseCaching.DefaultPolicies;
  FCacheMetrics := True;
end;

function TStorageConfig.UseMemory: IStorageConfig;
begin
  FBackend := TMCPStorageBackend.Memory;
  FCustom := nil;
  Result := Self;
end;

function TStorageConfig.UseFileTree(const APath: string): IStorageConfig;
begin
  FBackend := TMCPStorageBackend.FileTree;
  FPath := APath;
  FCustom := nil;
  Result := Self;
end;

function TStorageConfig.UseNull: IStorageConfig;
begin
  FBackend := TMCPStorageBackend.Null;
  FCustom := nil;
  Result := Self;
end;

function TStorageConfig.SetStore(const AStore: IKeyValue): IStorageConfig;
begin
  FBackend := TMCPStorageBackend.Custom;
  FCustom := AStore;
  Result := Self;
end;

function TStorageConfig.SetKeyPrefix(const APrefix: string): IStorageConfig;
begin
  // Refused here and not at ApplyConfig, where the line that set it is gone
  if APrefix = '' then
    raise EKVArgumentError.Create(SMCPStorageNoPrefix);

  FPrefix := APrefix;
  Result := Self;
end;

function TStorageConfig.SetMaxEntries(AMaxEntries: Integer): IStorageConfig;
begin
  if AMaxEntries < 0 then
    raise EKVArgumentError.Create(SStorageNegativeMaxEntries);

  FMaxEntries := AMaxEntries;
  Result := Self;
end;

function TStorageConfig.SetNearCache(AMaxAgeSeconds, AMaxEntries: Integer): IStorageConfig;
begin
  // Both numeric and in this order in TKVNearCacheWrapper too, so a swapped
  // pair compiles: refuse what cannot be meant
  if (AMaxAgeSeconds <= 0) or (AMaxEntries <= 0) then
    raise EKVArgumentError.Create(SStorageNearCacheArgs);

  FNearCacheMaxAge := AMaxAgeSeconds;
  FNearCacheMaxEntries := AMaxEntries;
  Result := Self;
end;

function TStorageConfig.SetCacheMetrics(AEnabled: Boolean): IStorageConfig;
begin
  FCacheMetrics := AEnabled;
  Result := Self;
end;

function TStorageConfig.EnableResponseCaching(const AEnabled: Boolean): IStorageConfig;
begin
  FCachingEnabled := AEnabled;
  Result := Self;
end;

function TStorageConfig.SetCachePolicy(AOperation: TMCPCacheOperation;
  ATTLSeconds: Integer; AScope: TCacheScope): IStorageConfig;
begin
  // A shared entry of an operation that authorizes each caller answers every
  // caller with the first one's result. Re-checking on a hit would not help:
  // the result was produced for another authorization context.
  if (AScope = TCacheScope.ScopePublic) and (AOperation in [TMCPCacheOperation.CallTool,
    TMCPCacheOperation.ReadResource, TMCPCacheOperation.GetPrompt]) then
    raise EJRPCException.CreateFmt(SStoragePublicScopeRefusedFmt,
      [TMCPResponseCaching.OperationName(AOperation)]);

  FPolicies[AOperation].TTLSeconds := ATTLSeconds;
  FPolicies[AOperation].Enabled := ATTLSeconds > 0;
  FPolicies[AOperation].Scope := AScope;

  // Asking for a policy is asking for the cache
  FCachingEnabled := True;
  Result := Self;
end;

function TStorageConfig.SetCacheFilter(AOperation: TMCPCacheOperation;
  const AFilter: TMCPCacheFilter): IStorageConfig;
begin
  FPolicies[AOperation].Filter := AFilter;
  Result := Self;
end;

function TStorageConfig.SetCacheVary(AOperation: TMCPCacheOperation;
  const AVary: TMCPCacheVary): IStorageConfig;
begin
  FPolicies[AOperation].Vary := AVary;
  Result := Self;
end;

function TStorageConfig.EnableToolCallCaching(const AToolNames: TArray<string>;
  ATTLSeconds: Integer): IStorageConfig;
begin
  SetCachePolicy(TMCPCacheOperation.CallTool, ATTLSeconds);
  FPolicies[TMCPCacheOperation.CallTool].Filter := NamesFilter(AToolNames);
  Result := Self;
end;

function TStorageConfig.EnablePromptGetCaching(const APromptNames: TArray<string>;
  ATTLSeconds: Integer): IStorageConfig;
begin
  SetCachePolicy(TMCPCacheOperation.GetPrompt, ATTLSeconds);
  FPolicies[TMCPCacheOperation.GetPrompt].Filter := NamesFilter(APromptNames);
  Result := Self;
end;

function TStorageConfig.Storage: TMCPStorage;
begin
  Result := FStorage;
end;

function TStorageConfig.Caching: TMCPResponseCaching;
begin
  Result := FCaching;
end;

function TStorageConfig.BackendName: string;
begin
  case FBackend of
    TMCPStorageBackend.Memory: Result := 'Memory';
    TMCPStorageBackend.FileTree: Result := 'FileTree';
    TMCPStorageBackend.Null: Result := 'Null';
  else
    Result := 'custom';
  end;
end;

function TStorageConfig.BuildStore(out ABase: IKeyValue): IKeyValue;
var
  LWatchable: IKeyValueWatchable;
  LWatch: IKVWatch;
begin
  if FBackend = TMCPStorageBackend.Custom then
    Result := FCustom
  else
    Result := TMCPStorageFactory.Create(FBackend, FPath, FMaxEntries);
  ABase := Result;

  if FNearCacheMaxAge <= 0 then
    Exit;

  // On WalKey, Supports is an intent and not a guarantee: a wrapper may
  // declare the capability and raise from the call when the store under it
  // cannot honour it. So the store is asked to watch, for real, here at
  // startup, rather than failing on the first lazy watch of the near cache.
  try
    if not Supports(Result, IKeyValueWatchable, LWatchable) then
      raise EKVArgumentError.Create('the store does not offer IKeyValueWatchable');

    LWatch := LWatchable.Watch(MCP_COLLECTION_CACHE_GEN,
      procedure (const AKey: string)
      begin
      end);
    LWatch := nil;
    LWatchable := nil;

    Result := TKVNearCacheWrapper.Create(Result, FNearCacheMaxAge, FNearCacheMaxEntries, nil);
  except
    on E: EKVError do
      raise EJRPCException.CreateFmt(SStorageNearCacheRefusedFmt, [BackendName, E.Message]);
  end;
end;

function TStorageConfig.ApplyConfig: IJRPCApplication;
var
  LMiddleware: TMiddlewareList;
  LStore: IKeyValue;
  LBase: IKeyValue;
  LStorage: TMCPStorage;
  LCaching: TMCPResponseCaching;
begin
  // 0. Once
  if FBuilt then
  begin
    Result := inherited ApplyConfig;
    Exit;
  end;

  LMiddleware := Application.GetMiddlewareList as TMiddlewareList;
  if not Assigned(LMiddleware) then
    raise EJRPCException.Create(SStorageNoMiddlewareList);

  // 1. The store, and the near cache over it. Everything that can refuse
  // the configuration does so here, before anything is owned.
  LStore := BuildStore(LBase);

  // 2-3. The storage and the cache
  // Base, not the near cache over it: Cull and the eviction counters read
  // the store that really holds the entries
  LStorage := TMCPStorage.Create(LStore, FPrefix, LBase);
  try
    LCaching := TMCPResponseCaching.Create(LStorage.Store, LStorage.Base, FPolicies);
    LCaching.MirrorMetrics := FCacheMetrics;
  except
    LStorage.Free;
    raise;
  end;

  // 4. The middleware list owns both from here on, and publishes them into
  // every request context
  LMiddleware.AddShared(LStorage);
  LMiddleware.AddShared(LCaching);
  FStorage := LStorage;
  FCaching := LCaching;

  if FCachingEnabled then
  begin
    // 5. The plain overload: the middleware finds the cache in the request
    // context, so there is no captured pointer whose lifetime depends on the
    // order things are freed in
    LMiddleware.Add(TMCPResponseCachingMiddleware, MW_PRIORITY_CACHING);

    // 6. Announcing a change invalidates the cache
    ConnectSubscriptions;
    WarnCustomAuthorizer;
  end;

  // 7. The OAuth caches move onto the store
  ConnectOAuth;

  // 8.
  FBuilt := True;
  Result := inherited ApplyConfig;
end;

procedure TStorageConfig.ConnectSubscriptions;
var
  LConfig: TMCPConfig;
  LSubscriptions: TMCPSubscriptionsConfig;
begin
  LConfig := Application.GetConfigByClassRef(TMCPConfig) as TMCPConfig;
  if not Assigned(LConfig) then
    Exit;

  LSubscriptions := LConfig.Subscriptions;
  LSubscriptions.CacheInvalidation := FCaching;

  // The middleware list frees the cache before the configurations, so the
  // section is still there to be detached from when the cache goes
  FCaching.OnDetach :=
    procedure
    begin
      LSubscriptions.CacheInvalidation := nil;
    end;
end;

procedure TStorageConfig.ConnectOAuth;
var
  LConfig: TJRPCConfiguration;
begin
  // GetConfigurations, not Configure<IOAuthConfig>: asking creates the
  // configuration, and a server not using OAuth must not grow one. Any OAuth
  // configuration that exists is connected, applied yet or not: connecting is
  // idempotent, and one never applied would otherwise be missed altogether
  for LConfig in Application.GetConfigurations do
    if LConfig is TOAuthConfig then
      TOAuthConfig(LConfig).ConnectStore(FStorage.Store);
end;

procedure TStorageConfig.WarnCustomAuthorizer;
var
  LConfig: TMCPConfig;
  LAuthorizer: TMCPAuthorizerFunc;
  LOperation: TMCPCacheOperation;
begin
  LConfig := Application.GetConfigByClassRef(TMCPConfig) as TMCPConfig;
  if not Assigned(LConfig) then
    Exit;

  LAuthorizer := LConfig.Security.Authorizer;
  if not Assigned(LAuthorizer) and not Assigned(LConfig.Security.AuthorizerClass) then
    Exit;

  // A hit skips the authorizer. The built-in one decides on what the private
  // partition hashes; a custom one may read any claim, header or the clock.
  // server/discover is exempt: it is not authorized per caller.
  for LOperation := Low(TMCPCacheOperation) to High(TMCPCacheOperation) do
    if (LOperation <> TMCPCacheOperation.Discover) and FPolicies[LOperation].Enabled and
       not Assigned(FPolicies[LOperation].Vary) then
      Logger.LogWarning(SStorageCustomAuthorizerWarning,
        [TMCPResponseCaching.OperationName(LOperation)]);
end;

initialization
  TJRPCConfigClassRegistry.Instance.RegisterConfigClass(TStorageConfig);

end.
