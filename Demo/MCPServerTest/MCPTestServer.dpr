program MCPTestServer;

{
  ==============================================================================
   MCPConnect demo - a server to test clients with
  ==============================================================================

  Nothing here is useful by itself: every tool, resource and prompt exists to
  make a client do one thing - draw a progress bar, show a log, cancel a call,
  preview an image, ask the user a question - and says what it should look like.
  See README.md for the list.

  Usage:

      MCPTestServer [-port 8080] [options]
      MCPTestServer -stdio [options]

      -page N       pages the lists, N items at a time
      -token X      asks for "Authorization: Bearer X" (HTTP only)
      -legacy       answers the initialize handshake of the older clients too
}

{$APPTYPE CONSOLE}

{$R *.res}

uses
  System.SysUtils,
  Logify,
  Logify.Adapter.Console,
  MCPConnect.Transport.Indy,
  MCPConnect.Transport.Stdio,
  MCPServer.Console in '..\MCPServer\MCPServer.Console.pas',
  TestServer.Config in 'TestServer.Config.pas',
  TestServer.Samples in 'TestServer.Samples.pas',
  TestServer.Tools in 'TestServer.Tools.pas',
  TestServer.Tools.Ask in 'TestServer.Tools.Ask.pas',
  TestServer.Features in 'TestServer.Features.pas';

procedure RunHttp(const AOptions: TTestOptions);
var
  LServer: TMCPIndyServer;
begin
  // Before any thread exists (see MCPServer.Console.pas)
  PrepareShutdown;

  LServer := TMCPIndyServer.CreateMCPServer(nil);
  try
    TServerConfigurator.ConfigureServer(LServer.MCPServer, AOptions);

    LServer.Bindings.Clear;
    LServer.DefaultPort := GetServerPort(8080);
    LServer.Active := True;

    Writeln(Format('MCP test server on http://localhost:%d/mcp', [LServer.DefaultPort]));
    Writeln('Options: ', AOptions.ToString);
    Writeln('Press Ctrl+C to stop');

    WaitForShutdown;

    Writeln('Stopping...');
    LServer.Active := False;
  finally
    LServer.Free;
  end;
end;

procedure RunStdio(const AOptions: TTestOptions);
var
  LServer: TMCPStdioServer;
begin
  LServer := TMCPStdioServer.Create(nil);
  try
    TServerConfigurator.ConfigureServer(LServer.MCPServer, AOptions);
    LServer.StartServerAndWait;
  finally
    LServer.Free;
  end;
end;

var
  LOptions: TTestOptions;
begin
  try
    LOptions := TTestOptions.FromCommandLine;

    if FindCmdLineSwitch('stdio', True) then
      // No console logger: stdout belongs to the protocol
      RunStdio(LOptions)
    else
    begin
      TLoggerAdapterRegistry.Instance.RegisterFactory(
        TLogifyAdapterConsoleFactory.CreateAdapterFactory('Console log', TLogLevel.Info));
      RunHttp(LOptions);
    end;
  except
    on E: Exception do
    begin
      // ErrOutput: over STDIO the default output belongs to the protocol
      Writeln(ErrOutput, E.ClassName, ': ', E.Message);
      ExitCode := 1;
    end;
  end;
end.
