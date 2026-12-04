# Storage and Response Caching

MCPConnect can give a server one key-value store, shared by the library and the application, and build a server-side response cache on it: a repeated `tools/list`, `server/discover` or (when you ask for it) `resources/read` is answered from the store instead of running the operation again. The OAuth caches — authorization server metadata, signing keys, the metadata proxy's documents — move onto the same store.

The store is [WalKey](https://github.com/delphi-blocks/WalKey) (`Libs/WalKey`, `89fffc0` or later): MCPConnect writes no store code of its own, it wires WalKey's stores and wrappers. `MCPConnect.dpk` requires its `WalKey` and `WalKeyNeon` packages; a project that compiles MCPConnect from source needs `Libs/WalKey/Source` on its search path.

## Quick Start

```pascal
uses
  MCPConnect.Configuration.Storage;

FServer.Plugin.Configure<IStorageConfig>
  .UseMemory
  .EnableResponseCaching
.ApplyConfig;
```

That is a bounded in-process store and the default cache policies: `server/discover` and the three lists cached for five minutes, `resources/read`, `prompts/get` and `tools/call` not cached at all.

Configure `IStorageConfig` once, then call `ApplyConfig`. `ApplyConfig` builds the store and the cache **once**; a second call changes nothing. Its place among the other plugins is free: it finds `IMCPConfig` (whose `Subscriptions` invalidate the cache) and `IOAuthConfig` whether they were configured before or after it.

The design-time wizard (**File > New > Other > MCPConnect > MCP Server Application Wizard**) offers the same choice on its *Storage* page — none, in memory, or files in a folder next to the executable, with or without the response cache — and `Demo/MCPServer` runs on a FileTree store with caching on.

## A Complete Configuration

A server over HTTP with OAuth, its storage in a folder of its own, and most of the cache options in use:

```pascal
uses
  System.SysUtils,
  JRPC.Core,                          // TJRPCContext
  MCPConnect.Configuration.MCP,
  MCPConnect.Configuration.Auth,
  MCPConnect.Configuration.Storage,
  MCPConnect.MCP.Types.Base,          // TRequestMetaParams
  MCPConnect.MCP.Middleware.Caching,  // TMCPCacheOperation
  MCPConnect.Security.Token.JOSE;

FServer
  .Plugin.Configure<IMCPConfig>
    .Server
      .SetName('docs-server')
      .SetVersion('1.0.0')
    .BackToMCP
    .Tools
      .RegisterClass(TDocsTools)
      .RegisterClass(TPlanTools)
    .BackToMCP
    .Resources
      .RegisterClass(TDocsResources)
    .BackToMCP
  .ApplyConfig

  .Plugin.Configure<IOAuthConfig>
    .SetResource('https://mcp.example.com/mcp')
    .AddAuthorizationServer('https://auth.example.com')
    .SetTokenValidatorClass(TJoseTokenValidator)
  .ApplyConfig

  .Plugin.Configure<IStorageConfig>
    // A folder nothing else writes to, next to the executable (<exe>.storage):
    // destroying the store empties it
    .UseFileTree(ChangeFileExt(ParamStr(0), '.storage'))
    // Collections land in docs_cache, docs_app, ... rather than mcpconnect_*
    .SetKeyPrefix('docs')
    // server/discover and the three lists, five minutes each (the defaults)
    .EnableResponseCaching
    // The static docs only, for an hour
    .SetCachePolicy(TMCPCacheOperation.ReadResource, 3600)
    .SetCacheFilter(TMCPCacheOperation.ReadResource,
      function (AContext: TJRPCContext; AParams: TRequestMetaParams;
        const ATarget: string): Boolean
      begin
        Result := ATarget.StartsWith('doc://');
      end)
    // Two tools without side effects, for thirty seconds
    .EnableToolCallCaching(['search_docs', 'get_page'], 30)
    // Not mirrored into MCPConnect.Metrics; Stats still counts
    .SetCacheMetrics(False)
  .ApplyConfig;
```

With OAuth on, each entry of the lists, the reads and the calls belongs to one caller (issuer, subject, client id, scope); `server/discover` is shared. The signing keys and the authorization server metadata move into the same folder, under `docs_oauth-keys` and `docs_oauth-metadata`.

For a store several servers share, `SetStore` takes any `IKeyValue` (WalKey's NATS store, or a wrapper stack you built) in place of `UseFileTree`; `SetNearCache` then keeps a local copy of what was read. Over memory, `SetMaxEntries` bounds the store.

## The Store

| Call | Store | Notes |
|---|---|---|
| `UseMemory` (default) | `TKVMemoryStore` | In process, lost on restart. Bounded by `SetMaxEntries` (default 10,000) |
| `UseFileTree(Path)` | `TKVFileTreeStore` | One folder per collection, one file per entry. The root must be **dedicated** (see below) |
| `UseNull` | `TKVNullStore` | Keeps nothing; every read misses |
| `SetStore(AStore)` | anything implementing `IKeyValue` | NATS, or a wrapper stack you built. Taken as it is; it must be thread-safe (wrap it in `TKVThreadSafeWrapper` when in doubt) |

Every collection MCPConnect writes is put under a prefix, `mcpconnect` by default: the cache lands in `mcpconnect_cache`, its generations in `mcpconnect_cache-gen`, and so on. `SetKeyPrefix` changes it.

### Reaching the store from a tool

`ApplyConfig` hands the store, as a `TMCPStorage`, to the server's middleware list, which owns it and publishes it into every request context. A tool takes it with `[Context]`:

```pascal
TPrefsTools = class
private
  [Context] FStorage: TMCPStorage;
public
  [McpTool('set_version', 'Remembers the Delphi version you use')]
  function SetVersion([McpParam('version', 'The Delphi version')] const AVersion: string): string;
end;

function TPrefsTools.SetVersion(const AVersion: string): string;
begin
  FStorage.Collection(MCP_COLLECTION_APP).Put('default:delphi.version', AVersion);
  Result := 'saved';
end;
```

`Collection(Name)` is a view of one collection; `Typed<T>(Name)` reads and writes Delphi types through Neon, with the same JSON shape as every other MCP payload. `IStorageConfig.Storage` answers the same object outside a request.

`MCP_COLLECTION_APP` (`app`) is the collection kept for the application; the library's own (`cache`, `cache-gen`, `oauth-*`) are better left alone. Any other name of your own works as well: it is prefixed like the rest.

### Typed storage

`Typed<T>` gives a store of `T` — a record or a class — over one collection, through WalKey's `IKVEntityAdapter<T>`:

```pascal
uses
  MCPConnect.Storage,
  WalKey.Adapters.Entity;   // IKVEntityAdapter<T>

type
  TPlanPreferences = record
    DailyGoal: Integer;
    Focus: string;
    UpdatedAt: TDateTime;
  end;

  TPlanTools = class
  private const
    PlanKey = 'default:plan';
  private
    [Context] FStorage: TMCPStorage;
    function Plans: IKVEntityAdapter<TPlanPreferences>;
  public
    [McpTool('set_daily_goal', 'Remembers how many tasks the user wants to complete each day')]
    function SetDailyGoal(
      [McpParam('goal', 'Tasks to complete each day')] AGoal: Integer;
      [McpParam('focus', 'Optional area to focus on')] const AFocus: string = ''
    ): string;

    [McpTool('get_daily_goal', 'Reads back the daily goal, 0 when none was set', 'readonly')]
    function GetDailyGoal: Integer;
  end;

function TPlanTools.Plans: IKVEntityAdapter<TPlanPreferences>;
begin
  Result := FStorage.Typed<TPlanPreferences>(MCP_COLLECTION_APP);
end;

function TPlanTools.SetDailyGoal(AGoal: Integer; const AFocus: string): string;
var
  LPlan: TPlanPreferences;
begin
  LPlan := Plans.GetDef(PlanKey, Default(TPlanPreferences));
  LPlan.DailyGoal := AGoal;
  LPlan.Focus := AFocus;
  LPlan.UpdatedAt := Now;
  Plans.Put(PlanKey, LPlan);
  Result := 'saved';
end;

function TPlanTools.GetDailyGoal: Integer;
var
  LPlan: TPlanPreferences;
begin
  if Plans.TryGet(PlanKey, LPlan) then
    Result := LPlan.DailyGoal
  else
    Result := 0;
end;
```

* What is stored is the JSON Neon writes with MCPConnect's configuration (`MCPNeonConfig`): camelCase, `{"dailyGoal":5,"focus":"docs","updatedAt":"..."}`. Pass a configuration as the second argument of `Typed<T>` for another shape — both sides must use the same one.
* `Get` answers `Default(T)` on a miss (a zeroed record, `nil` for a class), `TryGet` says whether the key was there, `GetDef` takes the value to answer instead. For a class, what they return is yours to free.
* `Put(Key, Value, TTLSeconds)` expires the entry; without a TTL it stays until deleted (`Delete`) — and, over memory, counts against `MaxEntries` for good (see Caveats).
* The tool object is built for every call, so the `[Context]` field is all it needs: there is no store to open or close.

`Demo/MCPServer` has a working pair, `set_preferences` / `get_preferences` (`TTodoPreferenceTools` in `MCPServer.Tools.pas`).

The key above is the same for every caller. On a server that authenticates them, put the caller in the key — a hash of the token's issuer and subject, never the raw subject (see Caveats, *Personal data*).

### Near cache

`SetNearCache(MaxAgeSeconds, MaxEntries)` puts WalKey's `TKVNearCacheWrapper` over the store: an in-process copy of what was read, invalidated through the store's watch. It is for a remote store such as NATS and pointless over memory. The store must be watchable: `ApplyConfig` opens a watch on it to make sure, and refuses `FileTree` and `Null` with an error naming the backend.

With a near cache, `TMCPStorage.Raw` is the wrapper and `TMCPStorage.Base` the store under it. `Cull` and the cache's eviction counters go through `Base`, so they keep reporting what the store really does.

## Response Caching

### What is cached by default

| Operation | Default | TTL (s) | Scope |
|---|---|---|---|
| `server/discover` | on | 300 | public, one entry per *listen bit* (below) |
| `tools/list` | on | 300 | private |
| `resources/list` | on | 300 | private |
| `prompts/list` | on | 300 | private |
| `resources/read` | **off** | 60 when enabled | private only |
| `prompts/get` | **off** | | private only |
| `tools/call` | **off** | | private only |

`resources/templates/list`, `completion/complete` and `subscriptions/listen` are never cached.

```pascal
FServer.Plugin.Configure<IStorageConfig>
  .UseMemory
  .EnableResponseCaching
  // resources/read for a minute, but only the static docs
  .SetCachePolicy(TMCPCacheOperation.ReadResource, 60)
  .SetCacheFilter(TMCPCacheOperation.ReadResource,
    function (AContext: TJRPCContext; AParams: TRequestMetaParams;
      const ATarget: string): Boolean
    begin
      Result := ATarget.StartsWith('doc://');
    end)
  // tools/call only for tools without side effects
  .EnableToolCallCaching(['get_weather', 'search_docs'], 30)
.ApplyConfig;
```

* `SetCachePolicy(Operation, TTLSeconds, Scope)` — a TTL of 0 turns the operation off. Setting a policy turns response caching on.
* `SetCacheFilter(Operation, Filter)` — which targets are cached: the tool or prompt name, the resource uri, `''` for the lists.
* `SetCacheVary(Operation, Vary)` — a string added to the key, for what the answer depends on that the request does not say.
* `EnableToolCallCaching(Names, TTL)` / `EnablePromptGetCaching(Names, TTL)` — the two opt-ins; an empty list means every tool (prompt).

The cache is separate from `SetCacheHints`: the hints tell **clients** how long they may keep an answer, the policy tells the **server**. A `public` hint never makes the server share an entry across callers.

### Who an entry is for

An entry is keyed by the operation, its generation, a *partition*, and a hash of the method, the params and the vary value. The params lose their `_meta` (progress token, log level, client capabilities) and, for the lists, their `cursor`: lists are paged after the cache, so every page is served from one stored whole list.

The partition:

* **public** for a public policy — one entry for every caller;
* **`anon`** for a request nobody authenticated, and for a request carrying the static shared token (`IAuthTokenConfig.SetToken`), which is a gate, not an identity;
* a hash of **issuer, subject, client id and scope** for a token an OAuth validator, or an `IAuthTokenConfig` validator, accepted.

**No identity, no cache.** A token that was accepted but carries no subject is not cached at all (counted in `Bypasses`): its caller cannot be told apart from any other.

`ScopePublic` is refused for `tools/call`, `resources/read` and `prompts/get`: they authorize each caller, and a shared entry would answer everybody with the first caller's result. A list may be made public only when it is the same for every caller — the tool list is filtered by the authorizer, so think twice.

### A hit skips the operation

The cache is a universal middleware (`MW_PRIORITY_CACHING = 3500`). It wraps the operation's typed middleware chain and its handler, so a hit skips **both**:

* every typed middleware of that operation (`IListToolsMiddleware`, `ICallToolMiddleware`, ...): one that audits, counts, or varies its answer per caller does not run on a hit;
* every universal middleware (`IMCPMiddleware`) inside the cache: one whose priority is above `MW_PRIORITY_CACHING`, which includes one registered without a priority (`MW_PRIORITY_USER`, 5000). What it added to the result on the miss — a `_meta` entry, a timing — is served again from the store. Register it with a priority below 3500 to have it run on hits too;
* the handler's authorization. That is correct only while **the key captures everything the authorizer varies on**. The built-in authorizer decides on scopes, which the private partition hashes. A custom one (`Security.SetAuthorizer` / `SetAuthorizerClass`) may read any claim, header or the clock: add what it reads to the key with `SetCacheVary`, or leave the operation uncached. `ApplyConfig` logs a warning when a custom authorizer is installed and an enabled operation has no vary hook.

The same holds for anything your tools read that the request does not carry — a user's stored preferences, the time of day. Filter those targets out, vary on them, or do not cache the operation.

### `server/discover` and the listen bit

A discovery result says nothing about the caller, but it does depend on the request: `listChanged` is promised only where the transport could hold a `subscriptions/listen` stream open. Discover is therefore cached publicly **per listen bit** — a streaming and a non-streaming transport get two entries — so a client is never promised notifications its transport cannot deliver.

### What is never stored

* an MRTR retry (`inputResponses` or `requestState` in the params): neither looked up nor stored;
* an `input_required` result;
* a `tools/call` result with `isError: true`;
* a result of any request that emitted a notification on the way (progress, log, ...): a hit would not repeat it;
* a result whose class is not exactly the policy's result class.

### Invalidation

Invalidation is by **generation**: every key carries the current generation of its operation, and invalidating writes a new one, so the old entries are never read again and leave by TTL.

The hook is the call the application already makes for clients: `IMCPConfig.Subscriptions`.

| You call | The cache invalidates |
|---|---|
| `Subscriptions.ToolsChanged` | `tools/list`, `tools/call`, `server/discover` |
| `Subscriptions.ResourcesChanged` | `resources/list`, `resources/read`, `server/discover` |
| `Subscriptions.PromptsChanged` | `prompts/list`, `prompts/get`, `server/discover` |
| `Subscriptions.ResourceUpdated(uri)` | the reads of that uri only, registered or not |

Registering or unregistering a tool, resource or prompt at runtime already raises the matching `...Changed`, so it invalidates too. `server/discover` follows every list, since it reports which features exist at all.

A change nobody announces is served stale until its TTL runs out — the same contract clients already have. To invalidate by hand, take `TMCPResponseCaching` with `[Context]` (or `IStorageConfig.Caching`) and call `InvalidateLists`, `Invalidate(Operation)`, `InvalidateResource(Uri)` or `InvalidateAll`.

### Nothing the cache does fails a request

A store that refuses a write, a stored value that does not read back, a generation that cannot be fetched, a filter or vary hook that raises: each is counted in `Errors`, logged as a warning, and the request goes on as a miss or a pass-through.

### Statistics and metrics

`TMCPResponseCaching.Stats` answers `Hits`, `Misses`, `Stores`, `Bypasses`, `Errors` and, over a memory store, the store's `Evictions`; `Stats(Operation)` answers one operation. The counters are mirrored into `MCPConnect.Metrics` on the `mcpconnect` meter — `cache.hits`, `cache.misses`, `cache.stores`, `cache.bypasses`, `cache.errors`, labelled by `operation` — with two gauges over a memory store, `cache.evictions` and `storage.entries`. A cache that keeps evicting live entries is undersized.

`SetCacheMetrics(False)` turns the mirror off, for a server whose metrics are meant for something else; `Stats` counts either way.

## OAuth Caches

With OAuth configured (see [OAuth](oauth.md)), the server caches three things it fetches from the identity provider. With storage configured too, all three live in the store, so every server over the same store — other processes, other machines over NATS — reuses what one of them fetched:

| What | Collection | Key | TTL |
|---|---|---|---|
| Authorization server metadata | `oauth-metadata` | the normalized issuer (`h_<sha256>` past 200 characters) | `MetadataTTL`, 24 h |
| JSON Web Key Set | `oauth-keys` | the same | `KeysTTL` (`SetKeyCacheTTL`), 1 h |
| Metadata proxy documents | `oauth-metadata-proxy` | `h_<sha256>` of upstream and proxy URL | 300 s |

Nothing to configure: the two plugins find each other, **in either order**. Whichever of `IStorageConfig` and `IOAuthConfig` is applied second completes the wiring, and applying either again changes nothing.

```pascal
FServer.Plugin.Configure<IOAuthConfig>
  .SetResource('https://mcp.example.com/mcp')
  .AddAuthorizationServer('https://auth.example.com')
  .SetTokenValidatorClass(TJoseTokenValidator)
.ApplyConfig;

FServer.Plugin.Configure<IStorageConfig>
  .SetStore(LNatsStore)      // shared by every instance of the server
.ApplyConfig;
```

* **Only the default metadata provider moves.** It is replaced by one built over the store, with the same TTLs, refresh interval and timeout. A provider you installed with `SetMetadataProvider` is kept as it is; build it with the store yourself (`TOAuthMetadataProvider.Create(Storage.Store)`) if it should share. The proxy cache always moves: it belongs to the configuration.
* **Stale-if-error survives.** An expired store entry is a miss, so each provider also keeps the last copy it read or fetched. When the identity provider cannot be reached, that copy keeps being served, exactly as without a store.
* **The issuer check runs on the way out of the store too.** A stored metadata document that does not declare the issuer it is stored under is ignored and refetched. Redirects are still refused on every fetch.
* **The store becomes part of what you trust.** Whoever can write to it can plant signing keys a validator will accept. A shared store must be as protected as the server's own configuration.
* **Wall-clock TTL.** In process, an entry's age is measured with a monotonic tick; in the store, by the store's TTL, which is wall-clock time. That is what a store shared between processes can offer, and the TTLs are short enough for it not to matter.
* **A TTL of zero or less stays in process.** A store reads 0 as "no expiry", the opposite of what it means to the provider.
* **A store that fails does not fail a request.** A refused write or a failed read is logged and the entry is kept in process; it is never a reason to reject a token.
* `IOAuthMetadataProvider.Invalidate` and `TOAuthConfig.ClearProxyCache` delete from the store as well, so every server over it refetches.
* The unknown-key-id rate limit (`KeysRefreshInterval`) stays per process. A key rotation one server fetched reaches the others through the store, without a request of their own.

## Caveats

* **A `FileTree` root must be dedicated to the store.** `DestroyAll` on a FileTree store deletes every folder under its root, whoever put it there. Name it after the server (`<exe>.storage`, as the wizard does) rather than a shared `data` or temp folder, and build the path from the executable, not the working directory: a STDIO server runs in whatever directory its client chose.
* **Names on disk.** Collection folders stay readable (`mcpconnect_cache`); keys longer than 64 characters, or with characters outside `[a-z0-9-_.]`, are stored as `h_<sha256>`. Cache keys always are. That is expected, and no sanitization strategy is needed.
* **Two servers over one store need a prefix each** (`SetKeyPrefix`). With the default prefix they share the cache and the application collection. The OAuth caches are safe to share either way: they are keyed by issuer and upstream, and say nothing about the caller.
* **A memory store is bounded, and entries without a TTL are never evicted.** Cache entries always carry a TTL; application data usually does not. When `MaxEntries` is filled by entries without a TTL, every new key is refused — cache writes included (counted, never raised), and your own writes with `EKVStoreError`. Size the limit for your data plus the cache. Data kept in a memory store is also lost on restart: a hosted server that keeps per-user data belongs on FileTree or NATS.
* **On WalKey, `Supports` is an intent, not a guarantee.** WalKey does not forward capabilities through wrappers, and some wrappers declare one they can honour only when the store under them has it. Check capabilities on `TMCPStorage.Raw`, never on the prefixed `Store`, and be ready for `EKVStoreError` from the call itself.
* **No background culler.** The memory store sheds expired entries on its own as it is written to; a FileTree store keeps expired files (they read as misses) until you call `TMCPStorage.Cull` from your own timer.
* **A cache hit skips the operation's middleware and its authorization.** The key must capture everything the authorizer varies on; a custom authorizer needs `SetCacheVary` or an uncached operation. See [A hit skips the operation](#a-hit-skips-the-operation).
* **No identity, no cache.** An accepted token without a subject bypasses the cache; see [Who an entry is for](#who-an-entry-is-for).
* **`server/discover` is cached per listen bit**, so a transport that cannot stream is never promised `listChanged`; see *`server/discover` and the listen bit* above.
* **The store is part of what you trust** once OAuth uses it: whoever can write to it can plant signing keys. See [OAuth Caches](#oauth-caches).
* **Personal data.** Anything stored per user is personal data on a hosted server: key it by a hash, never the raw subject, and give users a way to see and delete it.
