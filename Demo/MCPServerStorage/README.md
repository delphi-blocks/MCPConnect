# MCPServerStorage — storage and response caching

One small server that shows the storage features and nothing else: the
key-value store a server gets from `IStorageConfig`, what a tool does with it,
and the response cache built on it. `ClientTest/StorageTest.ps1` drives all of
it over HTTP and checks every answer, so the demo doubles as an end-to-end test
of the feature.

The guide is `Docs/storage.md`; this README only maps it onto the code.

## Layout

| File | What it is |
|---|---|
| `MCPStorageServer.dpr` | the console host: HTTP (Indy) by default, STDIO with `-stdio` |
| `StorageServer.Config.pas` | the server definition: the tools, a demo token validator, and the `IStorageConfig` section |
| `StorageServer.Tools.pas` | `TNoteTools`, `TProfileTools`, `TCacheTools` |
| `ClientTest/StorageTest.ps1` | starts the server, checks every feature, stops it |

## Running it

```
MCPStorageServer [-store memory|filetree|null] [-port 8080]
MCPStorageServer -stdio [-store memory|filetree|null]
```

The store defaults to `filetree`, in `MCPStorageServer.storage` next to the
executable (the project builds into `Demo/`): one folder per collection, one
JSON file per entry. Delete the folder to start over. `memory` forgets
everything when the server stops, and `null` keeps nothing at all: every read
misses and the cache never hits, which is a useful thing to see once.

Over HTTP the endpoint is `http://localhost:8080/`, and every request needs
`Authorization: Bearer <token>`:

| Token | Who | Per-user storage | Own cache partition |
|---|---|---|---|
| `alice` | subject `user-alice` | yes | yes |
| `bob` | subject `user-bob` | yes | yes |
| `guest` | accepted, **no subject** | no: the profile tools answer a tool error | no: never cached (a bypass) |
| none, or anything else | | | refused with 401 |

The validator (`SetTokenValidator` in `StorageServer.Config.pas`) stands in for
OAuth, so the per-user rules can be seen without an authorization server. What
makes a token an *identity* is the subject the validator fills in; the static
`IAuthTokenConfig.SetToken` would not do, since it is a gate, not an identity.
Over STDIO no token is read: the client launched the process for one user, and
that user is `default`.

## What the server exposes

| Tool | Shows |
|---|---|
| `note_put`, `note_get`, `note_list`, `note_delete` | raw storage **shared by every caller**: `TMCPStorage.Collection('notes')`, string values, an optional TTL (`ttl_seconds`), `TryGetEntry` for the expiry, `IKeyValueEnumerable` for the list |
| `profile_set`, `profile_get`, `profile_clear` | typed storage **per caller**: `TMCPStorage.Typed<TUserProfile>`, a record stored as camelCase JSON, keyed by `TMCPIdentity.TryItemKey` |
| `exchange_rate` | **tool-call caching**: two seconds slow on purpose, cached for 30 seconds per caller (`EnableToolCallCaching`). A hit repeats the "computed at" time |
| `cache_stats` | `TMCPResponseCaching.Stats`, per operation: hits, misses, stores, bypasses, errors |
| `cache_invalidate` | `InvalidateAll`: a new generation for every operation |
| `storage_info` | the store, its collections, and who the caller is to it: the owner key and the cache partition |

`server/discover` and the three lists are cached too, for five minutes: the
defaults of `EnableResponseCaching`.

## The configuration

```pascal
.Plugin.Configure<IStorageConfig>
  .UseFileTree(ChangeFileExt(ParamStr(0), '.storage'))   // or UseMemory / UseNull
  .SetKeyPrefix('storagedemo')
  .EnableResponseCaching
  .EnableToolCallCaching(['exchange_rate'], 30)
.ApplyConfig;
```

- **The FileTree root is a folder of its own**, named after the executable:
  destroying a FileTree store deletes every folder under its root. The path
  comes from `ParamStr(0)`, not the working directory, because a STDIO server
  runs wherever its client chose.
- **`SetKeyPrefix`** puts every collection under `storagedemo_`: the notes in
  `storagedemo_notes`, the profiles in `storagedemo_app`, the cache in
  `storagedemo_cache` and `storagedemo_cache-gen`. Look in the folder while the
  test runs.
- **Only a tool without side effects belongs in `EnableToolCallCaching`**: a
  hit answers the stored result without running the tool.

## Things worth noticing

- **The owner and the partition are different rules.** `storage_info` shows
  both: the owner key (`u_` + SHA-256 of issuer and subject) is the *person*,
  and is what the profile is stored under; the cache partition also hashes the
  client id and the scope, because the handlers authorize on the grant.
- **No identity, nothing per user.** `guest` reads and writes the shared notes
  like anyone else, but has no profile and is never cached. A key shared by
  every anonymous caller would let any of them overwrite everybody's data.
- **An expired entry is a miss**, never handed out: `note_get` after the TTL
  answers "No note", and `note_list` no longer names it.
- **Omitted arguments arrive empty.** RTTI does not carry the default value of
  a Delphi parameter, so `const ALanguage: string = ''` only makes the argument
  optional; `profile_set` applies its real defaults (`en`, `metric`) itself.
- **Under the debugger, a FileTree store raises on every miss.** `TKVFileTreeStore`
  reads the entry file and treats "not found" as a miss, so the IDE stops on an
  `EFileNotFoundException` (or `EDirectoryNotFoundException`, before a
  collection has its folder) that the store catches itself. Continue, or add
  both to the debugger's ignored exceptions; the server is fine.

## The test

```powershell
pwsh ./ClientTest/StorageTest.ps1                # memory store, port 8091
pwsh ./ClientTest/StorageTest.ps1 -Persistence   # also restarts a FileTree server
pwsh ./ClientTest/StorageTest.ps1 -NoStart -Port 8080
```

It starts the server itself (its output goes to `MCPStorageServer.test.log` in
the temp folder), runs 37 checks — authentication, notes, TTL, profiles per
user, the guest refusal, list and call caching, partitions, bypasses,
invalidation, and with `-Persistence` a profile that survives a restart — then
stops the server and exits with 1 if any check failed.
