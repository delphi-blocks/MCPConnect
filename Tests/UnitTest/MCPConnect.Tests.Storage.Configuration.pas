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
///   IStorageConfig (MCPConnect.Configuration.Storage): what ApplyConfig
///   builds and registers, that it does so once, the default policies, what
///   it refuses, and the OAuth caches it moves onto the store.
/// </summary>
unit MCPConnect.Tests.Storage.Configuration;

interface

uses
  System.SysUtils,
  DUnitX.TestFramework,

  MCPConnect.Configuration.Auth,
  MCPConnect.Tests.MCP.Middleware.Caching;

type
  [TestFixture]
  TStorageConfigurationTest = class(TCachingTestBase)
  private
    /// <summary>
    ///   How many times AClass is registered on the server.
    /// </summary>
    function Registered(AClass: TClass): Integer;

    /// <summary>
    ///   How many shared objects of class AClass the server holds.
    /// </summary>
    function SharedOf(AClass: TClass): Integer;

    /// <summary>
    ///   Configures OAuth on the server (no request is sent, so nothing is
    ///   fetched), optionally applying it.
    /// </summary>
    procedure ConfigureOAuth(AApply: Boolean = True);

    function OAuth: TOAuthConfig;

    /// <summary>
    ///   Whether the OAuth configuration's caches are on the storage's store:
    ///   the proxy cache, and the metadata provider.
    /// </summary>
    procedure AssertOAuthOnTheStore;
  public
    [Test]
    procedure TestStorageAloneRegistersNoMiddleware();
    [Test]
    procedure TestEnableResponseCachingRegistersTheMiddleware();
    [Test]
    procedure TestASecondApplyConfigRegistersNothingMore();
    [Test]
    procedure TestStorageIsReachableThroughContext();
    [Test]
    procedure TestTheDefaultPolicyTable();
    [Test]
    procedure TestSetCachePolicyTurnsCachingOn();
    [Test]
    procedure TestSetKeyPrefixNamespacesTheCollections();
    [Test]
    procedure TestAnEmptyPrefixIsRefused();
    [Test]
    procedure TestSetStoreIsTakenAsItIs();
    [Test]
    procedure TestPublicScopeIsRefusedWhereCallersAreAuthorized();
    [Test]
    procedure TestNearCacheOverFileTreeIsRefused();
    [Test]
    procedure TestNearCacheOverMemoryIsAccepted();
    [Test]
    procedure TestCachingConnectsToSubscriptions();
    [Test]
    procedure TestOAuthIsConnectedWhenStorageIsAppliedFirst();
    [Test]
    procedure TestOAuthIsConnectedWhenStorageIsAppliedSecond();
    [Test]
    procedure TestOAuthConfiguredButNotYetAppliedIsConnected();
    [Test]
    procedure TestTheReplacedProviderKeepsItsSettings();
    [Test]
    procedure TestAnExplicitMetadataProviderIsKept();
    [Test]
    procedure TestASecondApplyConfigLeavesTheOAuthWiringAlone();
    [Test]
    procedure TestStorageAloneCreatesNoOAuthConfiguration();
  end;

implementation

uses
  System.IOUtils,

  JRPC.Core,
  JRPC.Classes,

  WalKey.Core,
  WalKey.Stores.Memory,
  WalKey.Wrappers,

  MCPConnect.Configuration.Core,
  MCPConnect.Configuration.MCP,
  MCPConnect.Configuration.Storage,
  MCPConnect.JRPC.Middleware,
  MCPConnect.MCP.Attributes,
  MCPConnect.MCP.Middleware.Caching,
  MCPConnect.MCP.Server,
  MCPConnect.MCP.Types.Base,
  MCPConnect.MCP.Types.Tools,
  MCPConnect.MCP.Types.Prompts,
  MCPConnect.MCP.Types.Resources,
  MCPConnect.Security.Jwks,
  MCPConnect.Storage;

type
  /// <summary>
  ///   A tool that finds the storage and the cache in its context.
  /// </summary>
  TStorageTools = class(TObject)
  private
    [Context] FStorage: TMCPStorage;
    [Context] FCaching: TMCPResponseCaching;
  public
    [McpTool('remember', 'Writes to the application collection')]
    function Remember: string;
  end;

function TStorageTools.Remember: string;
begin
  FStorage.Collection(MCP_COLLECTION_APP).Put('note', 'remembered');
  Result := Format('cached=%s', [BoolToStr(Assigned(FCaching), True)]);
end;

{ TStorageConfigurationTest }

function TStorageConfigurationTest.Registered(AClass: TClass): Integer;
var
  LClass: TMiddlewareClass;
begin
  Result := 0;
  for LClass in FServer.Middleware.ToArray do
    if LClass = AClass then
      Inc(Result);
end;

function TStorageConfigurationTest.SharedOf(AClass: TClass): Integer;
var
  LObject: TObject;
begin
  Result := 0;
  for LObject in FServer.Middleware.SharedObjects do
    if LObject.ClassType = AClass then
      Inc(Result);
end;

procedure TStorageConfigurationTest.ConfigureOAuth(AApply: Boolean);
var
  LConfig: IOAuthConfig;
begin
  LConfig := FServer.Plugin.Configure<IOAuthConfig>
    .SetResource('https://mcp.example.com/mcp')
    .AddAuthorizationServer('https://idp.example.com');

  if AApply then
    LConfig.ApplyConfig;
end;

function TStorageConfigurationTest.OAuth: TOAuthConfig;
begin
  Result := FServer.GetConfiguration<TOAuthConfig>;
end;

procedure TStorageConfigurationTest.AssertOAuthOnTheStore;
var
  LProvider: TOAuthMetadataProvider;
begin
  Assert.IsTrue(OAuth.Store = Storage.Storage.Store, 'the OAuth configuration has the store');
  Assert.IsTrue(OAuth.ProxyCache.Store = Storage.Storage.Store, 'the proxy cache is on it');

  LProvider := OAuth.MetadataProvider as TOAuthMetadataProvider;
  Assert.IsTrue(LProvider.Store = Storage.Storage.Store, 'and so is the metadata provider');
end;

procedure TStorageConfigurationTest.TestStorageAloneRegistersNoMiddleware;
begin
  ConfigureServer();
  Storage.UseMemory.ApplyConfig;

  Assert.IsNotNull(Storage.Storage);
  Assert.AreEqual(0, Registered(TMCPResponseCachingMiddleware),
    'storage without EnableResponseCaching caches nothing');
  Assert.AreEqual(1, SharedOf(TMCPStorage));
end;

procedure TStorageConfigurationTest.TestEnableResponseCachingRegistersTheMiddleware;
begin
  ConfigureServer();
  Storage.EnableResponseCaching.ApplyConfig;

  Assert.AreEqual(1, Registered(TMCPResponseCachingMiddleware));
  Assert.AreEqual(1, SharedOf(TMCPStorage));
  Assert.AreEqual(1, SharedOf(TMCPResponseCaching));
end;

procedure TStorageConfigurationTest.TestASecondApplyConfigRegistersNothingMore;
var
  LStorage: TMCPStorage;
begin
  ConfigureServer();
  Storage.EnableResponseCaching.ApplyConfig;
  LStorage := Storage.Storage;

  Storage.EnableResponseCaching.ApplyConfig;
  Storage.ApplyConfig;

  Assert.AreEqual(1, Registered(TMCPResponseCachingMiddleware));
  Assert.AreEqual(1, SharedOf(TMCPStorage));
  Assert.AreEqual(1, SharedOf(TMCPResponseCaching));
  Assert.IsTrue(LStorage = Storage.Storage, 'the store is built once');
end;

procedure TStorageConfigurationTest.TestStorageIsReachableThroughContext;
var
  LValue: string;
begin
  ConfigureServer();
  FServer.Plugin.Configure<IMCPConfig>
    .Tools
      .RegisterClass(TStorageTools)
    .BackToMCP
  .ApplyConfig;
  Storage.EnableResponseCaching.ApplyConfig;

  Assert.Contains(Call('tools/call', '"name":"remember"'), 'cached=True', False);

  Assert.IsTrue(Storage.Storage.Collection(MCP_COLLECTION_APP).TryGet('note', LValue));
  Assert.AreEqual('remembered', LValue);
end;

procedure TStorageConfigurationTest.TestTheDefaultPolicyTable;
var
  LPolicies: TMCPCachePolicies;
begin
  ConfigureServer();
  Storage.EnableResponseCaching.ApplyConfig;
  LPolicies := Caching.Policies;

  Assert.IsTrue(LPolicies[TMCPCacheOperation.Discover].Enabled);
  Assert.AreEqual(300, LPolicies[TMCPCacheOperation.Discover].TTLSeconds);
  Assert.IsTrue(LPolicies[TMCPCacheOperation.Discover].Scope = TCacheScope.ScopePublic);
  Assert.IsTrue(LPolicies[TMCPCacheOperation.Discover].ResultClass = TDiscoverResult);

  Assert.IsTrue(LPolicies[TMCPCacheOperation.ListTools].Enabled);
  Assert.AreEqual(300, LPolicies[TMCPCacheOperation.ListTools].TTLSeconds);
  Assert.IsTrue(LPolicies[TMCPCacheOperation.ListTools].Scope = TCacheScope.ScopePrivate);
  Assert.IsTrue(LPolicies[TMCPCacheOperation.ListTools].ResultClass = TListToolsResult);

  Assert.IsTrue(LPolicies[TMCPCacheOperation.ListResources].Enabled);
  Assert.IsTrue(LPolicies[TMCPCacheOperation.ListResources].ResultClass = TListResourcesResult);
  Assert.IsTrue(LPolicies[TMCPCacheOperation.ListPrompts].Enabled);
  Assert.IsTrue(LPolicies[TMCPCacheOperation.ListPrompts].ResultClass = TListPromptsResult);

  Assert.IsFalse(LPolicies[TMCPCacheOperation.ReadResource].Enabled, 'resources/read is off');
  Assert.AreEqual(60, LPolicies[TMCPCacheOperation.ReadResource].TTLSeconds);
  Assert.IsTrue(LPolicies[TMCPCacheOperation.ReadResource].ResultClass = TReadResourceResult);

  Assert.IsFalse(LPolicies[TMCPCacheOperation.GetPrompt].Enabled, 'prompts/get is off');
  Assert.IsTrue(LPolicies[TMCPCacheOperation.GetPrompt].ResultClass = TGetPromptResult);
  Assert.IsFalse(LPolicies[TMCPCacheOperation.CallTool].Enabled, 'tools/call is off');
  Assert.IsTrue(LPolicies[TMCPCacheOperation.CallTool].ResultClass = TCallToolResult);
end;

procedure TStorageConfigurationTest.TestSetCachePolicyTurnsCachingOn;
var
  LPolicies: TMCPCachePolicies;
begin
  ConfigureServer();
  Storage
    .SetCachePolicy(TMCPCacheOperation.ReadResource, 30)
    .SetCachePolicy(TMCPCacheOperation.ListPrompts, 0)
  .ApplyConfig;

  Assert.AreEqual(1, Registered(TMCPResponseCachingMiddleware));

  LPolicies := Caching.Policies;
  Assert.IsTrue(LPolicies[TMCPCacheOperation.ReadResource].Enabled);
  Assert.AreEqual(30, LPolicies[TMCPCacheOperation.ReadResource].TTLSeconds);
  Assert.IsFalse(LPolicies[TMCPCacheOperation.ListPrompts].Enabled, 'a TTL of 0 turns it off');
end;

procedure TStorageConfigurationTest.TestSetKeyPrefixNamespacesTheCollections;
var
  LStore: IKeyValue;
  LValue: string;
begin
  ConfigureServer();
  LStore := TKVMemoryStore.Create;
  Storage
    .SetStore(LStore)
    .SetKeyPrefix('server-a')
  .ApplyConfig;

  Assert.AreEqual('server-a', Storage.Storage.Prefix);

  Storage.Storage.Collection(MCP_COLLECTION_APP).Put('k', 'v');
  Assert.IsTrue(LStore.TryGet('k', 'server-a' + MCP_STORAGE_SEPARATOR + MCP_COLLECTION_APP, LValue));
  Assert.AreEqual('v', LValue);
end;

procedure TStorageConfigurationTest.TestAnEmptyPrefixIsRefused;
begin
  ConfigureServer();
  Assert.WillRaise(
    procedure
    begin
      Storage.SetKeyPrefix('');
    end,
    EKVArgumentError);
end;

procedure TStorageConfigurationTest.TestSetStoreIsTakenAsItIs;
var
  LStore: IKeyValue;
begin
  ConfigureServer();
  LStore := TKVMemoryStore.Create;
  Storage.SetStore(LStore).ApplyConfig;

  Assert.IsTrue(Storage.Storage.Raw = LStore);
end;

procedure TStorageConfigurationTest.TestPublicScopeIsRefusedWhereCallersAreAuthorized;
begin
  ConfigureServer();

  Assert.WillRaise(
    procedure
    begin
      Storage.SetCachePolicy(TMCPCacheOperation.CallTool, 60, TCacheScope.ScopePublic);
    end,
    EJRPCException);

  Assert.WillRaise(
    procedure
    begin
      Storage.SetCachePolicy(TMCPCacheOperation.ReadResource, 60, TCacheScope.ScopePublic);
    end,
    EJRPCException);

  Assert.WillRaise(
    procedure
    begin
      Storage.SetCachePolicy(TMCPCacheOperation.GetPrompt, 60, TCacheScope.ScopePublic);
    end,
    EJRPCException);

  // A list may be public, when it is the same for everybody
  Assert.WillNotRaise(
    procedure
    begin
      Storage.SetCachePolicy(TMCPCacheOperation.ListTools, 60, TCacheScope.ScopePublic);
    end);
end;

procedure TStorageConfigurationTest.TestNearCacheOverFileTreeIsRefused;
begin
  ConfigureServer();

  // The path is never touched: the refusal comes before anything is built
  Storage
    .UseFileTree(TPath.Combine(TPath.GetTempPath, 'mcpconnect-near-cache-refused'))
    .SetNearCache(30, 100)
    .EnableResponseCaching;

  Assert.WillRaise(
    procedure
    begin
      Storage.ApplyConfig;
    end,
    EJRPCException);

  Assert.IsNull(Storage.Storage, 'nothing was built');
  Assert.AreEqual(0, SharedOf(TMCPStorage));
  Assert.AreEqual(0, Registered(TMCPResponseCachingMiddleware));
end;

procedure TStorageConfigurationTest.TestNearCacheOverMemoryIsAccepted;
begin
  ConfigureServer();
  Storage
    .UseMemory
    .SetNearCache(30, 100)
    .EnableResponseCaching
  .ApplyConfig;

  Assert.IsTrue((Storage.Storage.Raw as TObject) is TKVNearCacheWrapper);

  // The store under it stays reachable, for Cull and the eviction counters
  Assert.IsTrue((Storage.Storage.Base as TObject) is TKVMemoryStore);
  Assert.IsTrue(Caching.Raw = Storage.Storage.Base,
    'the cache reads evictions from the memory store, not the near cache');

  // And it serves
  Call('tools/list');
  Assert.AreEqual(Int64(1), Caching.Stats.Stores);
end;

procedure TStorageConfigurationTest.TestCachingConnectsToSubscriptions;
var
  LMCP: TMCPConfig;
begin
  ConfigureServer();
  LMCP := FServer.GetConfiguration<TMCPConfig>;

  Storage.UseMemory.ApplyConfig;
  Assert.IsFalse(Assigned(LMCP.Subscriptions.CacheInvalidation), 'caching is off');

  // A server of its own, with caching on
  FServer.Free;
  FServer := TMCPServer.Create(nil);
  ConfigureServer();
  LMCP := FServer.GetConfiguration<TMCPConfig>;

  Storage.EnableResponseCaching.ApplyConfig;
  Assert.IsTrue(Assigned(LMCP.Subscriptions.CacheInvalidation));
end;

procedure TStorageConfigurationTest.TestOAuthIsConnectedWhenStorageIsAppliedFirst;
begin
  ConfigureServer(False);
  Storage.UseMemory.ApplyConfig;

  ConfigureOAuth;

  AssertOAuthOnTheStore;
end;

procedure TStorageConfigurationTest.TestOAuthIsConnectedWhenStorageIsAppliedSecond;
begin
  ConfigureServer(False);
  ConfigureOAuth;
  Assert.IsNull(OAuth.Store, 'in process until storage arrives');
  Assert.IsNull(OAuth.ProxyCache.Store);

  Storage.UseMemory.ApplyConfig;

  AssertOAuthOnTheStore;
end;

procedure TStorageConfigurationTest.TestOAuthConfiguredButNotYetAppliedIsConnected;
begin
  // AddAuthorizationServer already registers the middleware, so OAuth works
  // without its ApplyConfig: the storage side connects it anyway
  ConfigureServer(False);
  ConfigureOAuth(False);

  Storage.UseMemory.ApplyConfig;

  AssertOAuthOnTheStore;
end;

procedure TStorageConfigurationTest.TestTheReplacedProviderKeepsItsSettings;
var
  LBefore: IOAuthCacheableMetadataProvider;
  LAfter: IOAuthCacheableMetadataProvider;
begin
  ConfigureServer(False);
  ConfigureOAuth;
  FServer.Plugin.Configure<IOAuthConfig>.SetKeyCacheTTL(120);

  // Tuned through the provider itself, as only MetadataProvider allows
  LBefore := OAuth.MetadataProvider as IOAuthCacheableMetadataProvider;
  LBefore.MetadataTTL := 600;
  LBefore.KeysRefreshInterval := 30;
  LBefore.RequestTimeout := 2500;

  Storage.UseMemory.ApplyConfig;

  LAfter := OAuth.MetadataProvider as IOAuthCacheableMetadataProvider;
  Assert.IsFalse(LAfter = LBefore, 'the default provider is replaced');
  Assert.AreEqual(600, LAfter.MetadataTTL);
  Assert.AreEqual(120, LAfter.KeysTTL);
  Assert.AreEqual(30, LAfter.KeysRefreshInterval);
  Assert.AreEqual(2500, LAfter.RequestTimeout);
end;

procedure TStorageConfigurationTest.TestAnExplicitMetadataProviderIsKept;
var
  LMine: IOAuthMetadataProvider;
begin
  ConfigureServer(False);
  LMine := TOAuthMetadataProvider.Create;
  ConfigureOAuth(False);
  FServer.Plugin.Configure<IOAuthConfig>
    .SetMetadataProvider(LMine)
  .ApplyConfig;

  Storage.UseMemory.ApplyConfig;

  Assert.IsTrue(OAuth.MetadataProvider = LMine, 'an explicit provider is never replaced');
  Assert.IsNull((LMine as TOAuthMetadataProvider).Store);
  Assert.IsTrue(OAuth.ProxyCache.Store = Storage.Storage.Store,
    'the proxy cache is the configuration''s own, so it moves');
end;

procedure TStorageConfigurationTest.TestASecondApplyConfigLeavesTheOAuthWiringAlone;
var
  LProvider: IOAuthMetadataProvider;
  LProxyCache: TOAuthMetadataProxyCache;
begin
  ConfigureServer(False);
  Storage.UseMemory.ApplyConfig;
  ConfigureOAuth;
  LProvider := OAuth.MetadataProvider;
  LProxyCache := OAuth.ProxyCache;

  Storage.ApplyConfig;
  FServer.Plugin.Configure<IOAuthConfig>.ApplyConfig;

  Assert.IsTrue(OAuth.MetadataProvider = LProvider, 'the provider is not rebuilt');
  Assert.IsTrue(OAuth.ProxyCache = LProxyCache, 'nor the proxy cache');
  Assert.AreEqual(1, SharedOf(TMCPStorage));
  AssertOAuthOnTheStore;
end;

procedure TStorageConfigurationTest.TestStorageAloneCreatesNoOAuthConfiguration;
var
  LConfig: TJRPCConfiguration;
begin
  // Looking for an OAuth configuration must not create one
  ConfigureServer(False);
  Storage.UseMemory.ApplyConfig;

  for LConfig in FServer.GetConfigurations do
    Assert.IsFalse(LConfig is TOAuthConfig, 'no OAuth configuration was asked for');
end;

end.
