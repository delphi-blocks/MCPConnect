program MCPStorageServer;

{
  ==============================================================================
   MCPConnect demo - storage and response caching
  ==============================================================================

  One server, the storage features only: shared notes (raw values, TTL,
  enumeration), a per-user profile (typed values keyed by TMCPIdentity), and
  the response cache (lists, one cached tool, the counters).

  Usage:

      MCPStorageServer [-store memory|filetree|null] [-port 8080]
      MCPStorageServer -stdio [-store memory|filetree|null]

  The default store is filetree, in MCPStorageServer.storage next to the
  executable: delete the folder to start over. Over HTTP the endpoint is

      http://localhost:8080/

  and every request needs "Authorization: Bearer <token>", with alice, bob or
  guest as the token (see StorageServer.Config). Over STDIO there are no
  tokens: the one user is "default".

  ClientTest\StorageTest.ps1 drives every feature over HTTP and checks it.
}

{$APPTYPE CONSOLE}

{$R *.res}

uses
  System.SysUtils,
  System.TypInfo,
  Logify,
  Logify.Adapter.Console,
  MCPConnect.Transport.Indy,
  MCPConnect.Transport.Stdio,
  MCPServer.Console in '..\MCPServer\MCPServer.Console.pas',
  StorageServer.Config in 'StorageServer.Config.pas',
  StorageServer.Tools in 'StorageServer.Tools.pas';

procedure RunHttp(AStore: TDemoStore);
var
  LServer: TMCPIndyServer;
begin
  // Before any thread exists (see MCPServer.Console.pas)
  PrepareShutdown;

  LServer := TMCPIndyServer.CreateMCPServer(nil);
  try
    TServerConfigurator.ConfigureServer(LServer.MCPServer, AStore);

    LServer.Bindings.Clear;
    LServer.DefaultPort := GetServerPort(8080);
    LServer.Active := True;

    Writeln(Format('MCP storage demo on http://localhost:%d/ (tokens: alice, bob, guest)', [LServer.DefaultPort]));
    if AStore = TDemoStore.FileTree then
      Writeln('Store: FileTree, ', TServerConfigurator.StorePath)
    else
      Writeln('Store: ', GetEnumName(TypeInfo(TDemoStore), Ord(AStore)));
    Writeln('Press Ctrl+C to stop');

    WaitForShutdown;

    Writeln('Stopping...');
    LServer.Active := False;
  finally
    LServer.Free;
  end;
end;

procedure RunStdio(AStore: TDemoStore);
var
  LServer: TMCPStdioServer;
begin
  LServer := TMCPStdioServer.Create(nil);
  try
    TServerConfigurator.ConfigureServer(LServer.MCPServer, AStore);
    LServer.StartServerAndWait;
  finally
    LServer.Free;
  end;
end;

var
  LStore: TDemoStore;
begin
  ReportMemoryLeaksOnShutdown := True;
  try
    LStore := TServerConfigurator.StoreFromCommandLine;

    if FindCmdLineSwitch('stdio', True) then
      // No console logger: stdout belongs to the protocol
      RunStdio(LStore)
    else
    begin
      TLoggerAdapterRegistry.Instance.RegisterFactory(
        TLogifyAdapterConsoleFactory.CreateAdapterFactory('Console log', TLogLevel.Info));
      RunHttp(LStore);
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
