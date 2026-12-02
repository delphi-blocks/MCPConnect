unit MCPServer.Console;

{
  ==============================================================================
   MCPConnect demo - helpers shared by the console (Windows + Linux) hosts
  ==============================================================================

  The console flavours of the Indy and WebBroker demos have no form and no
  Start/Stop buttons, so they need two things the VCL hosts get for free:

    * a way to choose the port         -> GetServerPort
    * a way to stay alive until asked
      to stop, and then stop cleanly   -> PrepareShutdown + WaitForShutdown

  Waiting on ReadLn is the usual shortcut, but it breaks as soon as the server
  runs without a terminal (systemd, Docker, nohup, "&"): stdin is at EOF, ReadLn
  returns at once and the server exits right after starting. Waiting for the
  OS stop request instead works in every case:

    Windows  Ctrl+C, Ctrl+Break, closing the console window
    Linux    SIGINT (Ctrl+C) and SIGTERM (kill, systemctl stop, docker stop)
}

interface

/// <summary>
///   Returns the port to listen on: "-port 9090" (or "-port:9090", "--port
///   9090", "/port 9090" on Windows) on the command line, otherwise the
///   MCP_PORT environment variable, otherwise ADefault.
/// </summary>
function GetServerPort(ADefault: Integer): Integer;

/// <summary>
///   Must be called before the server starts any thread. On Linux it blocks
///   SIGINT/SIGTERM in the main thread, so that every thread created later
///   (Indy's listener and connection threads) inherits the mask and the
///   signals are left for WaitForShutdown to collect. On Windows it installs
///   the console control handler.
/// </summary>
procedure PrepareShutdown;

/// <summary>
///   Blocks the calling thread until the process is asked to terminate.
/// </summary>
procedure WaitForShutdown;

implementation

uses
  System.SysUtils, System.SyncObjs
  {$IFDEF MSWINDOWS}, Winapi.Windows{$ENDIF}
  {$IFDEF POSIX}, Posix.Signal{$ENDIF};

function GetServerPort(ADefault: Integer): Integer;
var
  LValue: string;
begin
  if not FindCmdLineSwitch('port', LValue, True, [clstValueNextParam, clstValueAppended]) then
    if not FindCmdLineSwitch('-port', LValue, True, [clstValueNextParam, clstValueAppended]) then
      LValue := GetEnvironmentVariable('MCP_PORT');

  Result := StrToIntDef(LValue, ADefault);
end;

{$IFDEF MSWINDOWS}

var
  ShutdownEvent: TEvent;

function ConsoleCtrlHandler(ACtrlType: DWORD): BOOL; stdcall;
begin
  // Runs on a thread Windows creates for the purpose: just signal the main one
  case ACtrlType of
    CTRL_C_EVENT, CTRL_BREAK_EVENT, CTRL_CLOSE_EVENT, CTRL_SHUTDOWN_EVENT:
    begin
      ShutdownEvent.SetEvent;
      Result := True;
    end;
  else
    Result := False;
  end;
end;

procedure PrepareShutdown;
begin
  SetConsoleCtrlHandler(@ConsoleCtrlHandler, True);
end;

procedure WaitForShutdown;
begin
  ShutdownEvent.WaitFor(INFINITE);
end;

{$ENDIF}

{$IFDEF POSIX}

var
  ShutdownSignals: sigset_t;

procedure PrepareShutdown;
begin
  sigemptyset(ShutdownSignals);
  sigaddset(ShutdownSignals, SIGINT);
  sigaddset(ShutdownSignals, SIGTERM);
  pthread_sigmask(SIG_BLOCK, @ShutdownSignals, nil);
end;

procedure WaitForShutdown;
var
  LSignal: Integer;
begin
  // sigwait is the POSIX-blessed way to handle signals synchronously: no
  // async handler, so no restriction on what can be done once it returns.
  sigwait(ShutdownSignals, @LSignal);
end;

{$ENDIF}

{$IFDEF MSWINDOWS}
initialization
  ShutdownEvent := TEvent.Create(nil, True, False, '');

finalization
  SetConsoleCtrlHandler(@ConsoleCtrlHandler, False);
  ShutdownEvent.Free;
{$ENDIF}

end.
