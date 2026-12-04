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
///   Server-side response caching: a universal middleware that answers a
///   repeated request from the shared store instead of running the operation
///   again.
///
///   What is cached, for how long and for whom is a policy per operation
///   (TMCPCachePolicy), configured through IStorageConfig
///   (MCPConnect.Configuration.Storage). Invalidation is by generation: the
///   application announces a change through IMCPConfig.Subscriptions, which
///   tells TMCPResponseCaching, which bumps the generation folded into every
///   key of the operations concerned. Old entries are never read again and
///   leave by TTL.
/// </summary>
unit MCPConnect.MCP.Middleware.Caching;

{$I MCPConnect.inc}
{$SCOPEDENUMS ON}

interface

uses
  System.SysUtils, System.SyncObjs,

  Neon.Core.Persistence,

  WalKey.Core,

  JRPC.Core,

  MCPConnect.JRPC.Middleware,
  MCPConnect.MCP.Middleware,
  MCPConnect.MCP.Types.Base;

const
  /// <summary>
  ///   Among the universal IMCPMiddleware hooks, after the built-in ones (the
  ///   last at 2300). It does not mean "after authorization": the operations
  ///   authorize inside their own handlers, below every middleware.
  /// </summary>
  MW_PRIORITY_CACHING = 3500;

  /// <summary>
  ///   Stamped into every stored value. A value carrying another one was
  ///   written by another version of the library: a quiet miss.
  /// </summary>
  MCP_CACHE_FORMAT = 1;

  /// <summary>
  ///   The partition of genuinely unauthenticated requests, and of requests
  ///   carrying the static shared token, which is a gate and not an identity.
  /// </summary>
  MCP_CACHE_ANON_PARTITION = 'anon';

  /// <summary>
  ///   The partition of an operation whose policy is ScopePublic: one entry
  ///   for every caller.
  /// </summary>
  MCP_CACHE_PUBLIC_PARTITION = 'public';

  /// <summary>
  ///   The generation of an operation (or uri) that was never invalidated.
  /// </summary>
  MCP_CACHE_GENERATION_ZERO = '0';

  /// <summary>
  ///   The TTL, in seconds, of the operations cached by default.
  /// </summary>
  MCP_CACHE_TTL_DEFAULT = 300;

  /// <summary>
  ///   The TTL, in seconds, resources/read gets when it is turned on.
  /// </summary>
  MCP_CACHE_READ_TTL_DEFAULT = 60;

  /// <summary>
  ///   The MCPConnect.Metrics meter the cache counters are mirrored into.
  /// </summary>
  MCP_CACHE_METER = 'mcpconnect';

type
  /// <summary>
  ///   The operations the cache knows. Everything else passes through.
  /// </summary>
  TMCPCacheOperation = (
    /// <summary>
    ///   server/discover.
    /// </summary>
    Discover,

    /// <summary>
    ///   tools/list.
    /// </summary>
    ListTools,

    /// <summary>
    ///   resources/list.
    /// </summary>
    ListResources,

    /// <summary>
    ///   resources/read.
    /// </summary>
    ReadResource,

    /// <summary>
    ///   prompts/list.
    /// </summary>
    ListPrompts,

    /// <summary>
    ///   prompts/get.
    /// </summary>
    GetPrompt,

    /// <summary>
    ///   tools/call.
    /// </summary>
    CallTool);

  /// <summary>
  ///   Decides which targets of an operation are cached.
  /// </summary>
  /// <param name="AContext">
  ///   The request context.
  /// </param>
  /// <param name="AParams">
  ///   The request params, as the operation receives them.
  /// </param>
  /// <param name="ATarget">
  ///   The tool or prompt name, the resource uri, '' for the lists and
  ///   server/discover.
  /// </param>
  TMCPCacheFilter = reference to function(AContext: TJRPCContext; AParams: TRequestMetaParams; const ATarget: string): Boolean;

  /// <summary>
  ///   A value added to the cache key: what the answer varies on that the
  ///   request does not say (a user's preferences, a claim a custom
  ///   authorizer reads). '' adds nothing.
  /// </summary>
  TMCPCacheVary = reference to function(AContext: TJRPCContext; AParams: TRequestMetaParams): string;

  /// <summary>
  ///   How one operation is cached.
  /// </summary>
  TMCPCachePolicy = record
  public
    /// <summary>
    ///   Whether the operation is cached at all.
    /// </summary>
    Enabled: Boolean;

    /// <summary>
    ///   How long, in seconds, an entry lives.
    /// </summary>
    TTLSeconds: Integer;

    /// <summary>
    ///   ScopePrivate keys an entry by the caller's identity; ScopePublic
    ///   shares it with every caller.
    /// </summary>
    Scope: TCacheScope;

    /// <summary>
    ///   The class a hit restores into. Only a result of exactly this class
    ///   is stored.
    /// </summary>
    ResultClass: TClass;

    /// <summary>
    ///   Which targets are cached; nil caches every one.
    /// </summary>
    Filter: TMCPCacheFilter;

    /// <summary>
    ///   What is added to the key; nil adds nothing.
    /// </summary>
    Vary: TMCPCacheVary;

    /// <param name="AResultClass">
    ///   The class a hit restores into.
    /// </param>
    /// <param name="ATTLSeconds">
    ///   The entry lifetime; 0 or less leaves the operation off.
    /// </param>
    /// <param name="AScope">
    ///   Private, the default, or public.
    /// </param>
    class function Create(AResultClass: TClass; ATTLSeconds: Integer;
      AScope: TCacheScope = TCacheScope.ScopePrivate): TMCPCachePolicy; static;
  end;

  TMCPCachePolicies = array[TMCPCacheOperation] of TMCPCachePolicy;

  /// <summary>
  ///   What the cache has done since the server started.
  /// </summary>
  TMCPCacheStats = record
    /// <summary>
    ///   Requests answered from the store.
    /// </summary>
    Hits: Int64;

    /// <summary>
    ///   Requests looked up and not found, which then ran the operation.
    /// </summary>
    Misses: Int64;

    /// <summary>
    ///   Results written to the store.
    /// </summary>
    Stores: Int64;

    /// <summary>
    ///   Requests of a cached operation that were not looked up at all: an
    ///   MRTR retry, or an authenticated caller without a subject.
    /// </summary>
    Bypasses: Int64;

    /// <summary>
    ///   Store interactions that failed: a refused write, a value that did
    ///   not restore, a generation that could not be read. None of them
    ///   failed the request.
    /// </summary>
    Errors: Int64;

    /// <summary>
    ///   TKVMemoryStore.Evictions, sampled when the stats are read: a
    ///   store-wide total, not accumulated here. 0 over any other store.
    /// </summary>
    Evictions: Int64;
  end;

  /// <summary>
  ///   The response cache of one server: the policies, the store, the
  ///   generations and the stats, shared by every request.
  /// </summary>
  /// <remarks>
  ///   Registered with Middleware.AddShared, which owns it and publishes it
  ///   into every request context, where TMCPResponseCachingMiddleware finds
  ///   it. It is also the IMCPCacheInvalidation IMCPConfig.Subscriptions
  ///   calls; the interface is not reference counted, since the middleware
  ///   list owns the object.
  ///
  ///   Every store interaction is fail-soft: a failure is counted in Errors
  ///   and logged, never raised to the request or to whoever announced a
  ///   change.
  /// </remarks>
  TMCPResponseCaching = class(TNoRefCountObject, IMCPCacheInvalidation)
  private
    FStore: IKeyValue;
    FRaw: IKeyValue;
    FPolicies: TMCPCachePolicies;
    FNeonConfig: INeonConfiguration;
    FLock: TCriticalSection;
    FStats: array[TMCPCacheOperation] of TMCPCacheStats;
    FOnDetach: TProc;
    FMirrorMetrics: Boolean;

    /// <summary>
    ///   The current generation stored under AKey, MCP_CACHE_GENERATION_ZERO
    ///   when there is none. Raises when the store does.
    /// </summary>
    function ReadGeneration(const AKey: string): string;

    /// <summary>
    ///   Writes a fresh generation under AKey, logging and counting a failure
    ///   against AOperation instead of raising.
    /// </summary>
    procedure Bump(AOperation: TMCPCacheOperation; const AKey: string; ATTL: TKVDuration);

    /// <summary>
    ///   Adds one to a counter, under the lock, and mirrors it into
    ///   MCPConnect.Metrics.
    /// </summary>
    procedure Count(AOperation: TMCPCacheOperation; const AMetric: string);

    /// <summary>
    ///   Samples the memory store's evictions and size into two gauges.
    /// </summary>
    procedure MirrorStoreGauges;

    function GetEvictions: Int64;

    { IMCPCacheInvalidation }
    procedure ToolsChanged;
    procedure ResourcesChanged;
    procedure PromptsChanged;
    procedure ResourceChanged(const AUri: string);
  public
    /// <param name="AStore">
    ///   The namespaced store (TMCPStorage.Store) the entries go to.
    /// </param>
    /// <param name="ARaw">
    ///   The store under the prefix and under any near cache
    ///   (TMCPStorage.Base), read for what it is (evictions, size).
    /// </param>
    /// <param name="APolicies">
    ///   Copied; changing the caller's array afterwards changes nothing.
    /// </param>
    constructor Create(const AStore, ARaw: IKeyValue; const APolicies: TMCPCachePolicies);
    destructor Destroy; override;

    /// <summary>
    ///   The policy table the cache starts from: server/discover and the
    ///   three lists on, resources/read, prompts/get and tools/call off.
    /// </summary>
    class function DefaultPolicies: TMCPCachePolicies; static;

    /// <summary>
    ///   The operation's name in keys, logs and metric labels:
    ///   'tools-list', 'resources-read', ...
    /// </summary>
    class function OperationName(AOperation: TMCPCacheOperation): string; static;

    /// <summary>
    ///   The operation a JSON-RPC method is, or False when the cache does not
    ///   know it.
    /// </summary>
    class function TryOperationOf(const AMethod: string; out AOperation: TMCPCacheOperation): Boolean; static;

    /// <summary>
    ///   Invalidates the three lists and server/discover, which reads the
    ///   same registries.
    /// </summary>
    procedure InvalidateLists;

    /// <summary>
    ///   Invalidates every entry of one operation.
    /// </summary>
    procedure Invalidate(AOperation: TMCPCacheOperation);

    /// <summary>
    ///   Invalidates the cached reads of one uri, leaving every other uri
    ///   alone. Does nothing while resources/read is not cached.
    /// </summary>
    /// <remarks>
    ///   The key it writes carries the resources/read TTL, so announcing many
    ///   uris never fills a bounded store: every entry the old generation
    ///   keyed has expired by the time the key does.
    /// </remarks>
    procedure InvalidateResource(const AUri: string);

    /// <summary>
    ///   Invalidates every operation.
    /// </summary>
    procedure InvalidateAll;

    /// <summary>
    ///   The generation folded into every key of AOperation; for
    ///   resources/read with a uri, the operation's and the uri's, joined.
    /// </summary>
    /// <exception cref="EKVError">
    ///   The store could not be read. The middleware takes that as a pass
    ///   through, not as generation zero.
    /// </exception>
    function Generation(AOperation: TMCPCacheOperation; const AUri: string = ''): string;

    /// <summary>
    ///   The totals across every operation.
    /// </summary>
    function Stats: TMCPCacheStats; overload;

    /// <summary>
    ///   The counters of one operation; Evictions is still store-wide.
    /// </summary>
    function Stats(AOperation: TMCPCacheOperation): TMCPCacheStats; overload;

    procedure CountHit(AOperation: TMCPCacheOperation);
    procedure CountMiss(AOperation: TMCPCacheOperation);
    procedure CountStore(AOperation: TMCPCacheOperation);
    procedure CountBypass(AOperation: TMCPCacheOperation);
    procedure CountError(AOperation: TMCPCacheOperation);

    /// <summary>
    ///   Called once from the destructor, to take the cache out of whatever
    ///   it was installed in (IMCPConfig.Subscriptions).
    /// </summary>
    property OnDetach: TProc read FOnDetach write FOnDetach;

    /// <summary>
    ///   The namespaced store the entries and the generations live in.
    /// </summary>
    property Store: IKeyValue read FStore;

    /// <summary>
    ///   The store under the prefix and under any near cache
    ///   (TMCPStorage.Base), for what it is (capabilities, evictions).
    /// </summary>
    property Raw: IKeyValue read FRaw;

    /// <summary>
    ///   One MCPNeonConfig for the life of the cache: the fingerprint, the
    ///   stored value and the restore all go through it, so Neon resolves
    ///   each type once and not once per request.
    /// </summary>
    property NeonConfig: INeonConfiguration read FNeonConfig;

    /// <summary>
    ///   Whether the counters and the store gauges are also recorded into
    ///   MCPConnect.Metrics (meter MCP_CACHE_METER). True by default; Stats
    ///   counts either way.
    /// </summary>
    property MirrorMetrics: Boolean read FMirrorMetrics write FMirrorMetrics;

    property Policies: TMCPCachePolicies read FPolicies;
  end;

  /// <summary>
  ///   How a cache key is made.
  /// </summary>
  TMCPCacheKey = record
    /// <summary>
    ///   SHA-256 of the method, the identity, the vary value and the params,
    ///   lower-case hex.
    /// </summary>
    /// <remarks>
    ///   The params lose their "_meta" (progress token, log level, client
    ///   capabilities: nothing the answer depends on), and a paginated
    ///   request its "cursor": the lists are paged after the chain, so the
    ///   cache sees and stores the whole list, and every page of it is the
    ///   same entry.
    /// </remarks>
    class function Fingerprint(const AMethod, AIdentity, AVary: string;
      AParams: TRequestMetaParams; const ANeonConfig: INeonConfiguration): string; static;

    /// <summary>
    ///   '&lt;op&gt;:&lt;generation&gt;:&lt;partition&gt;:&lt;fingerprint&gt;',
    ///   joined with MCP_KEY_SEPARATOR.
    /// </summary>
    class function Compose(AOperation: TMCPCacheOperation;
      const AGeneration, APartition, AFingerprint: string): string; static;
  end;

  /// <summary>
  ///   Answers a repeated request of a cached operation from the store.
  /// </summary>
  /// <remarks>
  ///   A universal middleware, so it wraps the typed chain of the operation:
  ///   a hit skips every typed middleware of that operation, and the
  ///   handler, authorization included. That is correct only while the
  ///   partition (and the vary hook) capture everything the handler and the
  ///   typed middleware vary on.
  ///
  ///   Nothing here can fail a request that would have answered: a store
  ///   that refuses, a value that does not restore, a hook that raises, all
  ///   end as a pass-through or a miss, counted in Errors.
  /// </remarks>
  TMCPResponseCachingMiddleware = class(TMiddleware, IMCPMiddleware)
  private
    /// <summary>
    ///   Who the entry is for: MCP_CACHE_PUBLIC_PARTITION for a public
    ///   policy, MCP_CACHE_ANON_PARTITION for an unauthenticated caller, a
    ///   hash of issuer, subject, client and scope otherwise. '' when the
    ///   caller is authenticated but has no subject: no identity, no cache.
    /// </summary>
    function PartitionOf(AContext: TMiddlewareContext; AScope: TCacheScope): string;

    /// <summary>
    ///   Whether AResult may be stored.
    /// </summary>
    function Cacheable(AContext: TMiddlewareContext; AResult: TBaseResult; const APolicy: TMCPCachePolicy): Boolean;

    /// <summary>
    ///   Reads a stored value back into a fresh result. A value of another
    ///   format or class is a quiet miss; one that does not restore is
    ///   dropped, counted, and a miss.
    /// </summary>
    function TryRestore(ACaching: TMCPResponseCaching; AOperation: TMCPCacheOperation;
      const APolicy: TMCPCachePolicy; const AKey, AValue: string; out AResult: TBaseResult): Boolean;

    /// <summary>
    ///   Writes AResult under AKey; a refusal is counted, never raised.
    /// </summary>
    procedure Save(ACaching: TMCPResponseCaching; AOperation: TMCPCacheOperation;
      const APolicy: TMCPCachePolicy; const AKey: string; AResult: TBaseResult);

    /// <summary>
    ///   The tool or prompt name, the resource uri, or ''.
    /// </summary>
    class function TargetOf(AParams: TRequestMetaParams): string; static;

    /// <summary>
    ///   Whether AParams carry MRTR input: the answer then depends on what
    ///   the client sent back, which no key captures.
    /// </summary>
    class function IsRetry(AParams: TRequestMetaParams): Boolean; static;
  public
    /// <summary>
    ///   MW_PRIORITY_CACHING.
    /// </summary>
    class function DefaultPriority: Integer; override;

    function Handle(AContext: TMiddlewareContext; AParams: TRequestMetaParams; const AChain: TMCPChain): TBaseResult;
  end;

implementation

uses
  System.Hash, System.JSON,

  Logify,

  Neon.Core.Utils,
  Neon.Core.Persistence.JSON,

  WalKey.Stores.Memory,

  MCPConnect.Metrics,
  MCPConnect.Storage,
  MCPConnect.MCP.Types.Mrtr,
  MCPConnect.MCP.Types.Tools,
  MCPConnect.MCP.Types.Prompts,
  MCPConnect.MCP.Types.Resources,
  MCPConnect.MCP.Types.Subscriptions;

resourcestring
  SMCPCacheInvalidateFailedFmt = 'Response cache: could not invalidate [%s]: %s';
  SMCPCacheReadFailedFmt = 'Response cache: lookup for [%s] failed, answering uncached: %s';
  SMCPCacheWriteFailedFmt = 'Response cache: could not store [%s]: %s';
  SMCPCacheRestoreFailedFmt = 'Response cache: a stored [%s] did not restore and was dropped: %s';

const
  METRIC_HITS = 'cache.hits';
  METRIC_MISSES = 'cache.misses';
  METRIC_STORES = 'cache.stores';
  METRIC_BYPASSES = 'cache.bypasses';
  METRIC_ERRORS = 'cache.errors';
  METRIC_EVICTIONS = 'cache.evictions';
  METRIC_ENTRIES = 'storage.entries';

  /// <summary>
  ///   The prefix of a per-uri generation key in MCP_COLLECTION_CACHE_GEN.
  /// </summary>
  URI_GENERATION_PREFIX = 'uri';

  /// <summary>
  ///   How many hex digits of the identity hash name a private partition.
  /// </summary>
  PARTITION_LENGTH = 16;

  /// <summary>
  ///   The envelope members: format, class, result.
  /// </summary>
  ENVELOPE_FORMAT = 'f';
  ENVELOPE_CLASS = 'c';
  ENVELOPE_RESULT = 'r';

{ TMCPCachePolicy }

class function TMCPCachePolicy.Create(AResultClass: TClass; ATTLSeconds: Integer; AScope: TCacheScope): TMCPCachePolicy;
begin
  Result := Default(TMCPCachePolicy);
  Result.Enabled := ATTLSeconds > 0;
  Result.TTLSeconds := ATTLSeconds;
  Result.Scope := AScope;
  Result.ResultClass := AResultClass;
end;

{ TMCPResponseCaching }

constructor TMCPResponseCaching.Create(const AStore, ARaw: IKeyValue; const APolicies: TMCPCachePolicies);
begin
  inherited Create;
  FStore := AStore;
  FRaw := ARaw;
  FPolicies := APolicies;

  // One configuration for the life of the cache: MCPNeonConfig answers a new
  // one, with its own RTTI cache, on every call
  FNeonConfig := MCPNeonConfig;
  FLock := TCriticalSection.Create;
  FMirrorMetrics := True;
end;

destructor TMCPResponseCaching.Destroy;
begin
  // The middleware list frees this before the configurations go, so the
  // subscriptions section that points here is still alive to be told
  if Assigned(FOnDetach) then
    FOnDetach();
  FOnDetach := nil;

  FLock.Free;
  inherited;
end;

class function TMCPResponseCaching.DefaultPolicies: TMCPCachePolicies;
begin
  Result[TMCPCacheOperation.Discover] :=
    TMCPCachePolicy.Create(TDiscoverResult, MCP_CACHE_TTL_DEFAULT, TCacheScope.ScopePublic);
  Result[TMCPCacheOperation.ListTools] :=
    TMCPCachePolicy.Create(TListToolsResult, MCP_CACHE_TTL_DEFAULT);
  Result[TMCPCacheOperation.ListResources] :=
    TMCPCachePolicy.Create(TListResourcesResult, MCP_CACHE_TTL_DEFAULT);
  Result[TMCPCacheOperation.ListPrompts] :=
    TMCPCachePolicy.Create(TListPromptsResult, MCP_CACHE_TTL_DEFAULT);

  // Off: the operation an application is most likely to vary. The TTL is the
  // one it gets when turned on, and the one per-uri generation keys carry.
  Result[TMCPCacheOperation.ReadResource] :=
    TMCPCachePolicy.Create(TReadResourceResult, MCP_CACHE_READ_TTL_DEFAULT);
  Result[TMCPCacheOperation.ReadResource].Enabled := False;

  // Off: a tool may have side effects, and a prompt is rarely worth it
  Result[TMCPCacheOperation.GetPrompt] := TMCPCachePolicy.Create(TGetPromptResult, 0);
  Result[TMCPCacheOperation.CallTool] := TMCPCachePolicy.Create(TCallToolResult, 0);
end;

class function TMCPResponseCaching.OperationName(AOperation: TMCPCacheOperation): string;
begin
  case AOperation of
    TMCPCacheOperation.Discover: Result := 'discover';
    TMCPCacheOperation.ListTools: Result := 'tools-list';
    TMCPCacheOperation.ListResources: Result := 'resources-list';
    TMCPCacheOperation.ReadResource: Result := 'resources-read';
    TMCPCacheOperation.ListPrompts: Result := 'prompts-list';
    TMCPCacheOperation.GetPrompt: Result := 'prompts-get';
    TMCPCacheOperation.CallTool: Result := 'tools-call';
  else
    Result := '';
  end;
end;

class function TMCPResponseCaching.TryOperationOf(const AMethod: string; out AOperation: TMCPCacheOperation): Boolean;
begin
  Result := True;
  if AMethod = 'server/discover' then
    AOperation := TMCPCacheOperation.Discover
  else if AMethod = 'tools/list' then
    AOperation := TMCPCacheOperation.ListTools
  else if AMethod = 'resources/list' then
    AOperation := TMCPCacheOperation.ListResources
  else if AMethod = 'resources/read' then
    AOperation := TMCPCacheOperation.ReadResource
  else if AMethod = 'prompts/list' then
    AOperation := TMCPCacheOperation.ListPrompts
  else if AMethod = 'prompts/get' then
    AOperation := TMCPCacheOperation.GetPrompt
  else if AMethod = 'tools/call' then
    AOperation := TMCPCacheOperation.CallTool
  else
    Result := False;
end;

function TMCPResponseCaching.ReadGeneration(const AKey: string): string;
begin
  if not FStore.TryGet(AKey, MCP_COLLECTION_CACHE_GEN, Result) then
    Result := MCP_CACHE_GENERATION_ZERO;
end;

function TMCPResponseCaching.Generation(AOperation: TMCPCacheOperation; const AUri: string): string;
begin
  Result := ReadGeneration(OperationName(AOperation));

  if (AOperation = TMCPCacheOperation.ReadResource) and (AUri <> '') then
    Result := Result + '.' + ReadGeneration(URI_GENERATION_PREFIX + MCP_KEY_SEPARATOR +
      THashSHA2.GetHashString(AUri, THashSHA2.TSHA2Version.SHA256));
end;

procedure TMCPResponseCaching.Bump(AOperation: TMCPCacheOperation; const AKey: string; ATTL: TKVDuration);
var
  LGeneration: string;
begin
  // A GUID and not a counter: two processes over one store bumping at once
  // must not both write the same next value
  LGeneration := TGUID.NewGuid.ToString.Replace('{', '').Replace('}', '').Replace('-', '');
  try
    FStore.Put(AKey, LGeneration, MCP_COLLECTION_CACHE_GEN, ATTL);
  except
    on E: Exception do
    begin
      CountError(AOperation);
      Logger.LogWarning(SMCPCacheInvalidateFailedFmt, [AKey, E.Message]);
    end;
  end;
end;

procedure TMCPResponseCaching.Invalidate(AOperation: TMCPCacheOperation);
begin
  // A handful of keys at most, so no TTL: they are what every entry of the
  // operation is keyed on
  Bump(AOperation, OperationName(AOperation), KV_NO_TTL);
end;

procedure TMCPResponseCaching.InvalidateLists;
begin
  Invalidate(TMCPCacheOperation.ListTools);
  Invalidate(TMCPCacheOperation.ListResources);
  Invalidate(TMCPCacheOperation.ListPrompts);

  // Discover reads the same registries: a server that registers its first
  // tool must not keep advertising no "tools" capability for a whole TTL
  Invalidate(TMCPCacheOperation.Discover);
end;

procedure TMCPResponseCaching.InvalidateResource(const AUri: string);
var
  LPolicy: TMCPCachePolicy;
begin
  LPolicy := FPolicies[TMCPCacheOperation.ReadResource];
  if (AUri = '') or not LPolicy.Enabled then
    Exit;

  // With the read TTL and not KV_NO_TTL: one key per uri ever announced would
  // otherwise fill a bounded store, since an entry without a TTL is never
  // evicted. Every entry keyed on the generation this replaces was stored
  // before it, so it has expired by the time this key does.
  Bump(TMCPCacheOperation.ReadResource,
    URI_GENERATION_PREFIX + MCP_KEY_SEPARATOR + THashSHA2.GetHashString(AUri, THashSHA2.TSHA2Version.SHA256),
    LPolicy.TTLSeconds);
end;

procedure TMCPResponseCaching.InvalidateAll;
var
  LOperation: TMCPCacheOperation;
begin
  for LOperation := Low(TMCPCacheOperation) to High(TMCPCacheOperation) do
    Invalidate(LOperation);
end;

procedure TMCPResponseCaching.ToolsChanged;
begin
  // tools/call too: a tool that was unregistered must stop answering from
  // the cache
  Invalidate(TMCPCacheOperation.ListTools);
  Invalidate(TMCPCacheOperation.CallTool);
  Invalidate(TMCPCacheOperation.Discover);
end;

procedure TMCPResponseCaching.ResourcesChanged;
begin
  Invalidate(TMCPCacheOperation.ListResources);
  Invalidate(TMCPCacheOperation.ReadResource);
  Invalidate(TMCPCacheOperation.Discover);
end;

procedure TMCPResponseCaching.PromptsChanged;
begin
  Invalidate(TMCPCacheOperation.ListPrompts);
  Invalidate(TMCPCacheOperation.GetPrompt);
  Invalidate(TMCPCacheOperation.Discover);
end;

procedure TMCPResponseCaching.ResourceChanged(const AUri: string);
begin
  InvalidateResource(AUri);
end;

procedure TMCPResponseCaching.Count(AOperation: TMCPCacheOperation; const AMetric: string);
begin
  FLock.Enter;
  try
    if AMetric = METRIC_HITS then
      Inc(FStats[AOperation].Hits)
    else if AMetric = METRIC_MISSES then
      Inc(FStats[AOperation].Misses)
    else if AMetric = METRIC_STORES then
      Inc(FStats[AOperation].Stores)
    else if AMetric = METRIC_BYPASSES then
      Inc(FStats[AOperation].Bypasses)
    else if AMetric = METRIC_ERRORS then
      Inc(FStats[AOperation].Errors);
  finally
    FLock.Leave;
  end;

  if not FMirrorMetrics then
    Exit;

  // Mirrored, never trusted: metrics that cannot be recorded (the provider
  // already gone at shutdown, a name taken by another kind) say nothing about
  // the request
  try
    TMetrics.Meter(MCP_CACHE_METER)
      .Counter(AMetric, 'MCPConnect response cache: ' + AMetric, 'requests')
      .Add(1, ['operation', OperationName(AOperation)]);
  except
    on Exception do
      ;
  end;
end;

procedure TMCPResponseCaching.MirrorStoreGauges;
var
  LObject: TObject;
begin
  if not FMirrorMetrics then
    Exit;

  LObject := FRaw as TObject;
  if not (LObject is TKVMemoryStore) then
    Exit;

  try
    // Gauges: both go down as well as up. A cache that keeps evicting live
    // entries is undersized, and nothing else would say so.
    TMetrics.Meter(MCP_CACHE_METER)
      .Gauge(METRIC_EVICTIONS, 'Live entries the memory store evicted', 'entries')
      .SetValue(TKVMemoryStore(LObject).Evictions);
    TMetrics.Meter(MCP_CACHE_METER)
      .Gauge(METRIC_ENTRIES, 'Entries the memory store holds', 'entries')
      .SetValue(TKVMemoryStore(LObject).Count);
  except
    on Exception do
      ;
  end;
end;

procedure TMCPResponseCaching.CountHit(AOperation: TMCPCacheOperation);
begin
  Count(AOperation, METRIC_HITS);
end;

procedure TMCPResponseCaching.CountMiss(AOperation: TMCPCacheOperation);
begin
  Count(AOperation, METRIC_MISSES);
end;

procedure TMCPResponseCaching.CountStore(AOperation: TMCPCacheOperation);
begin
  Count(AOperation, METRIC_STORES);
  MirrorStoreGauges;
end;

procedure TMCPResponseCaching.CountBypass(AOperation: TMCPCacheOperation);
begin
  Count(AOperation, METRIC_BYPASSES);
end;

procedure TMCPResponseCaching.CountError(AOperation: TMCPCacheOperation);
begin
  Count(AOperation, METRIC_ERRORS);
end;

function TMCPResponseCaching.GetEvictions: Int64;
var
  LObject: TObject;
begin
  Result := 0;
  LObject := FRaw as TObject;
  if LObject is TKVMemoryStore then
    Result := TKVMemoryStore(LObject).Evictions;
end;

function TMCPResponseCaching.Stats(AOperation: TMCPCacheOperation): TMCPCacheStats;
begin
  FLock.Enter;
  try
    Result := FStats[AOperation];
  finally
    FLock.Leave;
  end;
  Result.Evictions := GetEvictions;
end;

function TMCPResponseCaching.Stats: TMCPCacheStats;
var
  LOperation: TMCPCacheOperation;
begin
  Result := Default(TMCPCacheStats);
  FLock.Enter;
  try
    for LOperation := Low(TMCPCacheOperation) to High(TMCPCacheOperation) do
    begin
      Inc(Result.Hits, FStats[LOperation].Hits);
      Inc(Result.Misses, FStats[LOperation].Misses);
      Inc(Result.Stores, FStats[LOperation].Stores);
      Inc(Result.Bypasses, FStats[LOperation].Bypasses);
      Inc(Result.Errors, FStats[LOperation].Errors);
    end;
  finally
    FLock.Leave;
  end;
  Result.Evictions := GetEvictions;
end;

{ TMCPCacheKey }

class function TMCPCacheKey.Fingerprint(const AMethod, AIdentity, AVary: string;
  AParams: TRequestMetaParams; const ANeonConfig: INeonConfiguration): string;
var
  LValue: TJSONValue;
  LParams: string;
begin
  LParams := '';
  if Assigned(AParams) then
  begin
    // The runtime class: a tools/call carries name and arguments the base
    // class does not
    LValue := TNeon.ObjectToJSON(AParams, ANeonConfig);
    try
      if LValue is TJSONObject then
      begin
        // Progress token, log level, client capabilities: nothing the answer
        // depends on
        TJSONObject(LValue).RemovePair('_meta').Free;

        // The lists are paged after the chain, so every page is the same
        // whole list (and the same entry)
        if AParams is TPaginatedRequestParams then
          TJSONObject(LValue).RemovePair('cursor').Free;
      end;

      if Assigned(LValue) then
        LParams := LValue.ToJSON;
    finally
      LValue.Free;
    end;
  end;

  Result := THashSHA2.GetHashString(AMethod + #10 + AIdentity + #10 + AVary + #10 + LParams, THashSHA2.TSHA2Version.SHA256);
end;

class function TMCPCacheKey.Compose(AOperation: TMCPCacheOperation; const AGeneration, APartition, AFingerprint: string): string;
begin
  Result := TMCPResponseCaching.OperationName(AOperation) + MCP_KEY_SEPARATOR +
    AGeneration + MCP_KEY_SEPARATOR + APartition + MCP_KEY_SEPARATOR + AFingerprint;
end;

{ TMCPResponseCachingMiddleware }

class function TMCPResponseCachingMiddleware.DefaultPriority: Integer;
begin
  Result := MW_PRIORITY_CACHING;
end;

class function TMCPResponseCachingMiddleware.TargetOf(AParams: TRequestMetaParams): string;
begin
  // tools/call and prompts/get both carry a name
  if AParams is TMrtrRequestParams then
    Result := TMrtrRequestParams(AParams).Name
  else if AParams is TReadResourceParams then
    Result := TReadResourceParams(AParams).Uri
  else
    Result := '';
end;

class function TMCPResponseCachingMiddleware.IsRetry(AParams: TRequestMetaParams): Boolean;
var
  LInput: TInputRequestParams;
begin
  if not (AParams is TInputRequestParams) then
    Exit(False);

  // The same rule as TMCPApi.NoCache, which this middleware never sees: it
  // writes hints after the chain
  LInput := TInputRequestParams(AParams);
  Result := (Assigned(LInput.InputResponses) and (LInput.InputResponses.Count > 0)) or
    LInput.RequestState.HasValue;
end;

function TMCPResponseCachingMiddleware.PartitionOf(AContext: TMiddlewareContext; AScope: TCacheScope): string;
var
  LToken: TMCPAccessToken;
begin
  if AScope = TCacheScope.ScopePublic then
    Exit(MCP_CACHE_PUBLIC_PARTITION);

  // Every request carries a token, empty when nobody authenticated, so its
  // presence says nothing: Authenticated does. The static shared token leaves
  // it False, and everybody holding it is rightly the same caller.
  if not AContext.TryFind<TMCPAccessToken>(LToken) or not LToken.Authenticated then
    Exit(MCP_CACHE_ANON_PARTITION);

  // Authenticated, and nobody in particular: no identity, no cache
  if LToken.Subject = '' then
    Exit('');

  // The subject is the stable part: hashing the whole token would turn every
  // refresh into a cold cache
  Result := THashSHA2.GetHashString(
    LToken.Issuer + #10 + LToken.Subject + #10 + LToken.ClientId + #10 + LToken.Scope,
    THashSHA2.TSHA2Version.SHA256).Substring(0, PARTITION_LENGTH);
end;

function TMCPResponseCachingMiddleware.Cacheable(AContext: TMiddlewareContext;
  AResult: TBaseResult; const APolicy: TMCPCachePolicy): Boolean;
begin
  if not Assigned(AResult) then
    Exit(False);

  // An interim MRTR answer is a TBaseResult of another class, and its
  // ResultType says so too
  if AResult.ResultType <> TResultType.Complete then
    Exit(False);

  // Exactly the class a hit restores into: a descendant would come back as
  // its ancestor, without what it added
  if AResult.ClassType <> APolicy.ResultClass then
    Exit(False);

  if (AResult is TCallToolResult) and TCallToolResult(AResult).IsError.HasValue and
     TCallToolResult(AResult).IsError.Value then
    Exit(False);

  // A call that emitted notifications had side effects a hit would not repeat
  Result := Length(AContext.Produced) = 0;
end;

procedure TMCPResponseCachingMiddleware.Save(ACaching: TMCPResponseCaching; AOperation: TMCPCacheOperation; 
  const APolicy: TMCPCachePolicy; const AKey: string; AResult: TBaseResult);
var
  LEnvelope: TJSONObject;
begin
  try
    LEnvelope := TJSONObject.Create;
    try
      LEnvelope.AddPair(ENVELOPE_FORMAT, TJSONNumber.Create(MCP_CACHE_FORMAT));
      LEnvelope.AddPair(ENVELOPE_CLASS, AResult.ClassName);
      LEnvelope.AddPair(ENVELOPE_RESULT, TNeon.ObjectToJSON(AResult, ACaching.NeonConfig));

      ACaching.Store.Put(AKey, LEnvelope.ToJSON, MCP_COLLECTION_CACHE, APolicy.TTLSeconds);
    finally
      LEnvelope.Free;
    end;
    ACaching.CountStore(AOperation);
  except
    // A full memory store holding only entries without a TTL, a store that
    // is down: the answer is still good, it just is not kept
    on E: Exception do
    begin
      ACaching.CountError(AOperation);
      Logger.LogWarning(SMCPCacheWriteFailedFmt,
        [TMCPResponseCaching.OperationName(AOperation), E.Message]);
    end;
  end;
end;

function TMCPResponseCachingMiddleware.TryRestore(ACaching: TMCPResponseCaching; AOperation: TMCPCacheOperation; 
  const APolicy: TMCPCachePolicy; const AKey, AValue: string; out AResult: TBaseResult): Boolean;
var
  LValue, LBody: TJSONValue;
  LEnvelope: TJSONObject;
  LFormat: Integer;
  LClass: string;
begin
  AResult := nil;
  LValue := nil;
  try
    try
      LValue := TJSONObject.ParseJSONValue(AValue);
      if not (LValue is TJSONObject) then
        raise EKVSerializationError.Create('not a JSON object');

      LEnvelope := TJSONObject(LValue);
      LFormat := LEnvelope.GetValue<Integer>(ENVELOPE_FORMAT, 0);
      LClass := LEnvelope.GetValue<string>(ENVELOPE_CLASS, '');

      // Written by another version of the library: a quiet miss, and the
      // store that follows overwrites it
      if (LFormat <> MCP_CACHE_FORMAT) or (LClass <> APolicy.ResultClass.ClassName) then
        Exit(False);

      LBody := LEnvelope.GetValue(ENVELOPE_RESULT);
      if not (LBody is TJSONObject) then
        raise EKVSerializationError.Create('no result in the envelope');

      AResult := TRttiUtils.CreateInstance(APolicy.ResultClass) as TBaseResult;

      // Before decoding, not after: what a decode that fails halfway has
      // already added is then freed with the result
      if AResult is TCachedResult then
        TCachedResult(AResult).AdoptItems;

      TNeon.JSONToObject(AResult, LBody, ACaching.NeonConfig);
      Result := True;
    except
      // Not an answer: drop it so the next miss stores a fresh one, count it,
      // and fall through to the handler
      on E: Exception do
      begin
        FreeAndNil(AResult);
        ACaching.CountError(AOperation);
        Logger.LogWarning(SMCPCacheRestoreFailedFmt,
          [TMCPResponseCaching.OperationName(AOperation), E.Message]);
        try
          ACaching.Store.Delete(AKey, MCP_COLLECTION_CACHE);
        except
          on Exception do
            ;
        end;
        Result := False;
      end;
    end;
  finally
    LValue.Free;
  end;
end;

function TMCPResponseCachingMiddleware.Handle(AContext: TMiddlewareContext;
  AParams: TRequestMetaParams; const AChain: TMCPChain): TBaseResult;
var
  LCaching: TMCPResponseCaching;
  LOperation: TMCPCacheOperation;
  LPolicy: TMCPCachePolicy;
  LSupport: TMCPListenSupport;
  LPartition, LVary, LUri, LKey, LValue: string;
  LSkip, LLookedUp, LFound: Boolean;
begin
  // 1-2. No cache on this server, or not an operation it knows
  if not AContext.TryFind<TMCPResponseCaching>(LCaching) or
     not TMCPResponseCaching.TryOperationOf(AContext.Method, LOperation) then
    Exit(AChain.Next(AContext, AParams));

  // 3. Off, or filtered out
  LPolicy := LCaching.Policies[LOperation];
  if not LPolicy.Enabled then
    Exit(AChain.Next(AContext, AParams));

  // Nothing in this block calls the chain: an exception from the operation
  // itself must reach the caller, not be taken for a cache failure
  LLookedUp := False;
  LFound := False;
  try
    LSkip := Assigned(LPolicy.Filter) and
      not LPolicy.Filter(AContext.RPCContext, AParams, TargetOf(AParams));

    // 4. An MRTR retry answers for itself alone
    // 5. No identity, no cache
    LPartition := '';
    if not LSkip and not IsRetry(AParams) then
      LPartition := PartitionOf(AContext, LPolicy.Scope);

    if not LSkip and (LPartition = '') then
    begin
      LCaching.CountBypass(LOperation);
      LSkip := True;
    end;
  except
    on E: Exception do
    begin
      LSkip := True;
      LCaching.CountError(LOperation);
      Logger.LogWarning(SMCPCacheReadFailedFmt,
        [TMCPResponseCaching.OperationName(LOperation), E.Message]);
    end;
  end;

  if LSkip then
    Exit(AChain.Next(AContext, AParams));

  try
    // 6. The key, and the lookup
    LVary := '';
    if Assigned(LPolicy.Vary) then
      LVary := LPolicy.Vary(AContext.RPCContext, AParams);

    // Discover promises listChanged only where a listen can be held open:
    // that is per request, so the two shapes are two entries
    if LOperation = TMCPCacheOperation.Discover then
    begin
      LSupport := AContext.Find<TMCPListenSupport>;
      LVary := LVary + #10'listen=' + BoolToStr(Assigned(LSupport) and LSupport.Available, True);
    end;

    LUri := '';
    if LOperation = TMCPCacheOperation.ReadResource then
      LUri := TargetOf(AParams);

    LKey := TMCPCacheKey.Compose(LOperation, LCaching.Generation(LOperation, LUri), LPartition,
      TMCPCacheKey.Fingerprint(AContext.Method, LPartition, LVary, AParams, LCaching.NeonConfig));

    LFound := LCaching.Store.TryGet(LKey, MCP_COLLECTION_CACHE, LValue);
    LLookedUp := True;
  except
    // A store that cannot be read, a hook that raised: answered uncached
    on E: Exception do
    begin
      LCaching.CountError(LOperation);
      Logger.LogWarning(SMCPCacheReadFailedFmt,
        [TMCPResponseCaching.OperationName(LOperation), E.Message]);
    end;
  end;

  if not LLookedUp then
    Exit(AChain.Next(AContext, AParams));

  // A restored result is returned, and nothing else: the framework frees
  // what the operation returns, so owning it here as well would free it twice
  if LFound and TryRestore(LCaching, LOperation, LPolicy, LKey, LValue, Result) then
  begin
    LCaching.CountHit(LOperation);
    Exit;
  end;

  // 7. A miss
  LCaching.CountMiss(LOperation);
  Result := AChain.Next(AContext, AParams);

  // 8-9. Kept when it may be
  if Cacheable(AContext, Result, LPolicy) then
    Save(LCaching, LOperation, LPolicy, LKey, Result);
end;

end.
