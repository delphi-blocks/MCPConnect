program MCPServerWebBrokerConsole;

{
  ==============================================================================
   MCPConnect demo - MCP server over WebBroker, console (Windows + Linux)
  ==============================================================================

  The same web module as MCPServerWebBroker.dpr, hosted by the Indy WebBroker
  bridge from a console application instead of a VCL form: this is the
  flavour to compile for Linux64 (or to run headless on Windows). Neither the
  web module nor the shared server definition change.

  Usage:

      MCPServerWebBrokerConsole [-port 8080]

  The port can also come from the MCP_PORT environment variable. Endpoint with
  the default port:  http://<host>:8080/mcp

  Stop it with Ctrl+C, or with SIGTERM on Linux (kill, systemctl stop,
  docker stop).

  For a production Linux deployment you would rather swap this .dpr for an
  Apache module project hosting the same web module.

  SSE (server -> client notifications) over WebBroker needs Delphi 13.1, see
  HAS_WEBBROKER_SSE in Source/MCPConnect.inc.

  As with the other demos, copy the Demo/data folder next to the executable.
}

{$APPTYPE CONSOLE}

{$R *.res}

uses
  System.SysUtils,
  Web.WebReq,
  IdHTTPWebBrokerBridge,
  IdContext,
  MCPConnect.Configuration.Auth in '..\..\..\Source\MCPConnect.Configuration.Auth.pas',
  MCPConnect.Configuration.Core in '..\..\..\Source\MCPConnect.Configuration.Core.pas',
  MCPConnect.Configuration.MCP in '..\..\..\Source\MCPConnect.Configuration.MCP.pas',
  MCPConnect.Configuration.Neon in '..\..\..\Source\MCPConnect.Configuration.Neon.pas',
  MCPConnect.Content.Writers in '..\..\..\Source\MCPConnect.Content.Writers.pas',
  MCPConnect.Content.Writers.RTL in '..\..\..\Source\MCPConnect.Content.Writers.RTL.pas',
  MCPConnect.JRPC.Classes in '..\..\..\Source\MCPConnect.JRPC.Classes.pas',
  MCPConnect.JRPC.Core in '..\..\..\Source\MCPConnect.JRPC.Core.pas',
  MCPConnect.JRPC.Invoker in '..\..\..\Source\MCPConnect.JRPC.Invoker.pas',
  MCPConnect.JRPC.Server in '..\..\..\Source\MCPConnect.JRPC.Server.pas',
  MCPConnect.MCP.Attributes in '..\..\..\Source\MCPConnect.MCP.Attributes.pas',
  MCPConnect.MCP.Invoker in '..\..\..\Source\MCPConnect.MCP.Invoker.pas',
  MCPConnect.MCP.Prompts in '..\..\..\Source\MCPConnect.MCP.Prompts.pas',
  MCPConnect.MCP.Resources in '..\..\..\Source\MCPConnect.MCP.Resources.pas',
  MCPConnect.MCP.Server.Api in '..\..\..\Source\MCPConnect.MCP.Server.Api.pas',
  MCPConnect.MCP.Tools in '..\..\..\Source\MCPConnect.MCP.Tools.pas',
  MCPConnect.MCP.Types in '..\..\..\Source\MCPConnect.MCP.Types.pas',
  MCPConnect.MCP.Config in '..\..\..\Source\MCPConnect.MCP.Config.pas',
  MCPConnect.Transport.WebBroker in '..\..\..\Source\MCPConnect.Transport.WebBroker.pas',
  MCPServer.Tools in '..\MCPServer.Tools.pas',
  MCPServer.Resources in '..\MCPServer.Resources.pas',
  MCPServer.Apps in '..\MCPServer.Apps.pas',
  MCPServer.Config in '..\MCPServer.Config.pas',
  MCPServer.Console in '..\MCPServer.Console.pas',
  MCPServer.Notifications in '..\MCPServer.Notifications.pas',
  MCPServer.Prompts in '..\MCPServer.Prompts.pas',
  MCPServerWebBroker.WebModule in 'MCPServerWebBroker.WebModule.pas' {WebModule1: TWebModule};

type
  TBridgeEvents = class
  public
    /// <summary>
    ///   Same trick as the VCL host: claim the Authorization header as handled
    ///   so Indy does not reject "Bearer" and MCPConnect can read the token.
    /// </summary>
    class procedure ParseAuthentication(AContext: TIdContext; const AAuthType,
      AAuthData: string; var VUsername, VPassword: string; var VHandled: Boolean);
  end;

class procedure TBridgeEvents.ParseAuthentication(AContext: TIdContext;
  const AAuthType, AAuthData: string; var VUsername, VPassword: string;
  var VHandled: Boolean);
begin
  VHandled := True;
end;

procedure RunServer;
var
  LServer: TIdHTTPWebBrokerBridge;
begin
  // Before any thread exists (see MCPServer.Console.pas)
  PrepareShutdown;

  LServer := TIdHTTPWebBrokerBridge.Create(nil);
  try
    LServer.OnParseAuthentication := TBridgeEvents.ParseAuthentication;
    LServer.Bindings.Clear;
    LServer.DefaultPort := GetServerPort(8080);
    LServer.Active := True;

    Writeln(Format('MCP server (WebBroker) listening on http://localhost:%d/mcp', [LServer.DefaultPort]));
    Writeln('Press Ctrl+C to stop');

    WaitForShutdown;

    Writeln('Stopping...');
    LServer.Active := False;
  finally
    LServer.Free;
  end;
end;

begin
  ReportMemoryLeaksOnShutdown := True;

  // The whole connection between the .dpr and the MCP endpoint, as in the
  // VCL host: the web module (and its TJRPCDispatcher) is created per request.
  if WebRequestHandler <> nil then
    WebRequestHandler.WebModuleClass := WebModuleClass;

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
