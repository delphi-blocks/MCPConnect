program MCPServerIndyConsole;

{
  ==============================================================================
   MCPConnect demo - MCP server over HTTP, Indy host, console (Windows + Linux)
  ==============================================================================

  The same server as MCPServerIndy.dpr, without the VCL form: this is the
  flavour to compile for Linux64 (or to run headless on Windows). The server
  definition is again the shared ..\MCPServer.Config.pas, unchanged.

  Usage:

      MCPServerIndyConsole [-port 8080]

  The port can also come from the MCP_PORT environment variable (handy in a
  container or a systemd unit). The MCP endpoint is then

      http://<host>:8080/

  Stop it with Ctrl+C, or with SIGTERM on Linux (kill, systemctl stop,
  docker stop): the server closes the socket and frees everything cleanly.

  As with the other demos, copy (or link) the Demo/data folder next to the
  executable - on Linux too, it is looked up relative to the binary.
}

{$APPTYPE CONSOLE}

{$R *.res}

uses
  System.SysUtils,
  Logify,
  Logify.Adapter.Console,
  MCPServer.Apps in '..\MCPServer.Apps.pas',
  MCPServer.Config in '..\MCPServer.Config.pas',
  MCPServer.Console in '..\MCPServer.Console.pas',
  MCPServer.Resources in '..\MCPServer.Resources.pas',
  MCPServer.Tools in '..\MCPServer.Tools.pas',
  MCPServer.Tools.Mrtr in '..\MCPServer.Tools.Mrtr.pas',
  MCPServer.Prompts in '..\MCPServer.Prompts.pas',
  MCPServer.Notifications in '..\MCPServer.Notifications.pas',
  MCPServer.Middleware in '..\MCPServer.Middleware.pas',
  MCPConnect.Configuration.Auth in '..\..\..\Source\MCPConnect.Configuration.Auth.pas',
  MCPConnect.Configuration.Core in '..\..\..\Source\MCPConnect.Configuration.Core.pas',
  MCPConnect.Configuration.MCP in '..\..\..\Source\MCPConnect.Configuration.MCP.pas',
  MCPConnect.Configuration.Neon in '..\..\..\Source\MCPConnect.Configuration.Neon.pas',
  MCPConnect.Configuration.Legacy in '..\..\..\Source\MCPConnect.Configuration.Legacy.pas',
  MCPConnect.Content.Writers in '..\..\..\Source\MCPConnect.Content.Writers.pas',
  MCPConnect.Content.Writers.RTL in '..\..\..\Source\MCPConnect.Content.Writers.RTL.pas',
  MCPConnect.JRPC.Middleware in '..\..\..\Source\MCPConnect.JRPC.Middleware.pas',
  MCPConnect.MCP.Attributes in '..\..\..\Source\MCPConnect.MCP.Attributes.pas',
  MCPConnect.MCP.Config in '..\..\..\Source\MCPConnect.MCP.Config.pas',
  MCPConnect.MCP.Invoker in '..\..\..\Source\MCPConnect.MCP.Invoker.pas',
  MCPConnect.MCP.Middleware in '..\..\..\Source\MCPConnect.MCP.Middleware.pas',
  MCPConnect.MCP.Middleware.Default in '..\..\..\Source\MCPConnect.MCP.Middleware.Default.pas',
  MCPConnect.MCP.Server in '..\..\..\Source\MCPConnect.MCP.Server.pas',
  MCPConnect.MCP.Server.Api in '..\..\..\Source\MCPConnect.MCP.Server.Api.pas',
  MCPConnect.MCP.Types.Base in '..\..\..\Source\MCPConnect.MCP.Types.Base.pas',
  MCPConnect.MCP.Types.Mrtr in '..\..\..\Source\MCPConnect.MCP.Types.Mrtr.pas',
  MCPConnect.MCP.Types.Prompts in '..\..\..\Source\MCPConnect.MCP.Types.Prompts.pas',
  MCPConnect.MCP.Types.Resources in '..\..\..\Source\MCPConnect.MCP.Types.Resources.pas',
  MCPConnect.MCP.Types.Tool in '..\..\..\Source\MCPConnect.MCP.Types.Tool.pas',
  MCPConnect.MCP.Types.Tools in '..\..\..\Source\MCPConnect.MCP.Types.Tools.pas',
  MCPConnect.Transport.Indy in '..\..\..\Source\MCPConnect.Transport.Indy.pas',
  MCPConnect.Transport.Base in '..\..\..\Source\MCPConnect.Transport.Base.pas',
  MCPConnect.Transport.AcceptParser in '..\..\..\Source\MCPConnect.Transport.AcceptParser.pas',
  MCPConnect.Transport.MediaType in '..\..\..\Source\MCPConnect.Transport.MediaType.pas';

procedure RunServer;
var
  LServer: TMCPIndyServer;
begin
  // Before any thread exists: on Linux the Indy threads must inherit the
  // blocked SIGINT/SIGTERM mask (see MCPServer.Console.pas).
  PrepareShutdown;

  // Same three steps as the VCL host: build the transport, declare the
  // features, open the socket.
  LServer := TMCPIndyServer.CreateMCPServer(nil);
  try
    TServerConfigurator.ConfigureServer(LServer.MCPServer);

    LServer.Bindings.Clear;
    LServer.DefaultPort := GetServerPort(8080);
    LServer.Active := True;

    Writeln(Format('MCP server (Indy) listening on http://localhost:%d/', [LServer.DefaultPort]));
    Writeln('Press Ctrl+C to stop');

    WaitForShutdown;

    Writeln('Stopping...');
    LServer.Active := False;
    TServerConfigurator.UnregisterFeatures(LServer.MCPServer);
  finally
    LServer.Free;
  end;
end;

begin
  ReportMemoryLeaksOnShutdown := True;

  // Console adapter instead of the memo used by the VCL host: on Linux there
  // is no form to show the log. Info keeps the per-request [PERF] timings out
  // of the way; switch to TLogLevel.Debug to see them.
  TLoggerAdapterRegistry.Instance.RegisterFactory(
    TLogifyAdapterConsoleFactory.CreateAdapterFactory('Console log', TLogLevel.Info));

  try
    RunServer;
  except
    on E: Exception do
    begin
      Writeln(ErrOutput, E.ClassName, ': ', E.Message);
      ExitCode := 1;
    end;
  end;
end.
