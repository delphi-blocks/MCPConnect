unit MCPServer.Config;

interface

uses
  System.SysUtils, System.Classes,
  IdGlobal, IdContext, IdBaseComponent, IdComponent,
  IdCustomTCPServer, IdCustomHTTPServer, IdHTTPServer,

  JRPC.Core,
  JRPC.Classes,

  MCPConnect.MCP.Server,
  MCPConnect.MCP.Server.Api,
  MCPConnect.MCP.Types.Base,

  MCPConnect.Configuration.MCP,
  MCPConnect.Configuration.Auth,
  MCPConnect.Configuration.Legacy,
  MCPConnect.Configuration.Storage,

  MCPConnect.Content.Writers.RTL
  {$IFDEF FRAMEWORK_VCL}
  , MCPConnect.Content.Writers.VCL
  {$ENDIF}
  ;

type
  TServerConfigurator = class
    class procedure ConfigureServer(AServer: TMCPServer);
    class procedure UnregisterFeatures(AServer: TMCPServer);
  end;

implementation

uses
  System.IOUtils,
  System.TypInfo,
  Logify,
  Logify.Adapter.Debug,

  MCPServer.Resources,
  MCPServer.Apps,
  MCPServer.Tools,
  MCPServer.Tools.Mrtr,
  MCPServer.Prompts,
  MCPServer.Middleware;

{ TServerConfigurator }

class procedure TServerConfigurator.ConfigureServer(AServer: TMCPServer);
begin
  AServer

    .Middleware
      .Add(TMessageMiddleWare)
      .Add(TCallToolMiddleware)
      .Add(TDiscoverMiddleware)
      .Add(TDiagnosticMiddleware)
      .Add(TMCPMiddleware)
    .BackToApp

    .Plugin.Configure<IMCPConfig>

      .Server
        .SetName('todo-mcp-server')
        .SetVersion('1.0.0')
        .RegisterWriter(TMCPStreamWriter)
        .RegisterWriter(TMCPStringListWriter)
      .BackToMCP

      .Security
        .SetCORS(True)
        .SetAllowedMethods(['GET', 'POST'])
        .SetAllowedOrigins(['*'])
        //.SetRequireOrigin(True)
      .BackToMCP

      .Resources
        .RegisterClass(TTodoResources)
        .RegisterClass(TTodoAppUI)     // the ui:// app linked from list_tasks
      .BackToMCP

      .Prompts
        .RegisterClass(TTodoPrompts)
      .BackToMCP

      .Tools
        .RegisterClass(TTodoTools)
        .RegisterClass(TTodoPreferenceTools)
        //.RegisterClass(TTodoMrtrTools)
      .BackToMCP

    .BackToApp

    // One key-value store for the library and the tools (set_preferences
    // writes to it), in a folder of its own next to the executable: a FileTree
    // root must be dedicated, because destroying the store deletes every
    // folder under it. ParamStr(0), not GetCurrentDir - the STDIO host runs
    // in whatever directory the client chose.
    // The response cache sits on the same store: server/discover and the
    // three lists are answered from it for five minutes; tools/call,
    // resources/read and prompts/get are not cached. The cache is the
    // innermost universal middleware, so TDiagnosticMiddleware and
    // TMCPMiddleware run on a hit too; only the typed middleware and the
    // handler are skipped.
    .Plugin.Configure<IStorageConfig>
      .UseFileTree(ChangeFileExt(ParamStr(0), '.storage'))
      .EnableResponseCaching
    .ApplyConfig

    // .Plugin.Configure<IAuthTokenConfig>
    //   .SetToken('my-secret-token')

    // Answer clients written against MCP 2025-06-18 too: serves the initialize
    // handshake and relaxes the header/_meta validation to Lenient. Partial
    // support - the results stay shaped as 2026-07-28 - which is what the
    // warning it logs says.
//     .Plugin.Configure<IMCPLegacyConfig>
//       .SetEnabled(True)
//     .ApplyConfig
  ;
end;

class procedure TServerConfigurator.UnregisterFeatures(AServer: TMCPServer);
begin
  AServer.Plugin.Configure<IMCPConfig>

  .Tools
    .UnregisterClass(TTodoTools)
    .UnregisterClass(TTodoPreferenceTools)
    //.UnregisterClass(TTodoMrtrTools)
  .BackToMCP

  .Resources
    .UnregisterClass(TTodoResources)
    .UnregisterClass(TTodoAppUI)
  .BackToMCP

  .Prompts
    .ClearAll()
  .BackToMCP

  ;
end;

initialization
  // Route MCPConnect's internal logging to the IDE's Event Log (OutputDebugString).
  // Swap TLogifyAdapterDebugFactory for a file/console adapter to keep a trace
  // outside the debugger. Lowering the level from Debug to Info silences the
  // per-request [PERF] timings.
  TLoggerAdapterRegistry.Instance.RegisterFactory(
    TLogifyAdapterDebugFactory.CreateAdapterFactory('Debug log', TLogLevel.Debug));

end.
