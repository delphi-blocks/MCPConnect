unit StorageServer.Config;

{$SCOPEDENUMS ON}

interface

uses
  System.SysUtils,

  MCPConnect.MCP.Server;

type
  /// <summary>
  ///   The store the server keeps its data in, chosen on the command line.
  /// </summary>
  TDemoStore = (
    /// <summary>
    ///   TKVMemoryStore: in process, gone when the server stops.
    /// </summary>
    Memory,

    /// <summary>
    ///   TKVFileTreeStore in &lt;exe&gt;.storage: one folder per collection, one file per entry, kept across restarts.
    /// </summary>
    FileTree,

    /// <summary>
    ///   TKVNullStore: accepts every write and keeps nothing, so every read misses and the cache never hits.
    /// </summary>
    Null);

  TServerConfigurator = class
  public const
    /// <summary>
    ///   The issuer the demo's token validator stamps on the identities it accepts. With the subject it makes the
    ///   owner key TMCPIdentity derives, so changing it orphans what the users stored.
    /// </summary>
    DemoIssuer = 'https://storage-demo.example';
  private
    class var FStore: TDemoStore;
  public
    /// <summary>
    ///   Reads "-store memory|filetree|null" from the command line; FileTree when it is absent.
    /// </summary>
    /// <exception cref="EArgumentException">
    ///   The value names no store.
    /// </exception>
    class function StoreFromCommandLine: TDemoStore; static;

    /// <summary>
    ///   Where a FileTree store keeps its files: a folder named after the executable, next to it.
    /// </summary>
    class function StorePath: string; static;

    class procedure ConfigureServer(AServer: TMCPServer; AStore: TDemoStore);

    /// <summary>
    ///   The store the server was configured with, for the storage_info tool.
    /// </summary>
    class property Store: TDemoStore read FStore;
  end;

implementation

uses
  JRPC.Core,

  MCPConnect.MCP.Types.Base,
  MCPConnect.Configuration.MCP,
  MCPConnect.Configuration.Auth,
  MCPConnect.Configuration.Storage,

  StorageServer.Tools;

{ TServerConfigurator }

class function TServerConfigurator.StoreFromCommandLine: TDemoStore;
var
  LValue: string;
begin
  if not FindCmdLineSwitch('store', LValue, True, [clstValueNextParam, clstValueAppended]) then
    Exit(TDemoStore.FileTree);

  LValue := LValue.Trim.ToLower;
  if LValue = 'memory' then
    Result := TDemoStore.Memory
  else if LValue = 'filetree' then
    Result := TDemoStore.FileTree
  else if LValue = 'null' then
    Result := TDemoStore.Null
  else
    raise EArgumentException.CreateFmt('Unknown store "%s": use memory, filetree or null', [LValue]);
end;

class function TServerConfigurator.StorePath: string;
begin
  // ParamStr(0), not the current directory: a STDIO server runs wherever its client chose. And a folder of its own,
  // because destroying a FileTree store deletes every folder under its root
  Result := ChangeFileExt(ParamStr(0), '.storage');
end;

class procedure TServerConfigurator.ConfigureServer(AServer: TMCPServer; AStore: TDemoStore);
var
  LStorage: IStorageConfig;
begin
  FStore := AStore;

  AServer
    .Plugin.Configure<IMCPConfig>
      .Server
        .SetName('storage-demo-server')
        .SetVersion('1.0.0')
        .SetInstructions(
          'A server that remembers things. Notes are shared by every caller; the profile belongs to the caller. ' +
          'exchange_rate is slow on purpose and cached for 30 seconds per caller; cache_stats shows the hits.')
      .BackToMCP
      .Tools
        .RegisterClass(TNoteTools)
        .RegisterClass(TProfileTools)
        .RegisterClass(TCacheTools)
      .BackToMCP
    .ApplyConfig

    // A stand-in for OAuth, so the per-user storage can be tried over HTTP without an authorization server. Each
    // token names a user; a validator that fills in the subject is what turns a token into an identity
    // (TMCPIdentity keys on issuer + subject). The static SetToken would not do: it is a gate, not an identity.
    // Over STDIO no token is read, and the one user is "default".
    .Plugin.Configure<IAuthTokenConfig>
      .SetTokenValidator(
        function (AContext: TJRPCContext; const AToken: string; AIdentity: TMCPAccessToken): Boolean
        begin
          Result := (AToken = 'alice') or (AToken = 'bob') or (AToken = 'guest');
          if not Result then
            Exit;

          AIdentity.Issuer := DemoIssuer;
          AIdentity.Name := AToken;
          // guest is let in without a subject: an accepted caller nobody can tell apart from another one, so it
          // gets no per-user storage and no cache entries of its own
          if AToken <> 'guest' then
            AIdentity.Subject := 'user-' + AToken;
        end)
    .ApplyConfig;

  LStorage := AServer.Plugin.Configure<IStorageConfig>;
  case AStore of
    TDemoStore.Memory:   LStorage.UseMemory;
    TDemoStore.FileTree: LStorage.UseFileTree(StorePath);
    TDemoStore.Null:     LStorage.UseNull;
  end;

  LStorage
    // Collections land in storagedemo_notes, storagedemo_app, storagedemo_cache, ... instead of mcpconnect_*
    .SetKeyPrefix('storagedemo')
    // server/discover and the three lists for five minutes, the defaults
    .EnableResponseCaching
    // And one tool's calls, for thirty seconds. Only a tool without side effects belongs here: a hit answers the
    // stored result without running the tool at all
    .EnableToolCallCaching(['exchange_rate'], 30)
  .ApplyConfig;
end;

end.
