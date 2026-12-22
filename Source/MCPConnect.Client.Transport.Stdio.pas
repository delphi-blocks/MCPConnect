{******************************************************************************}
{                                                                              }
{  Delphi MCP Connect Library                                                  }
{                                                                              }
{  Copyright (c) Paolo Rossi <dev@paolorossi.net>                              }
{                Luca Minuti <code@lucaminuti.it>                              }
{                                                                              }
{  All rights reserved.                                                        }
{                                                                              }
{  https://github.com/delphi-blocks/MCPConnect                                 }
{                                                                              }
{  Licensed under the MIT license                                              }
{                                                                              }
{******************************************************************************}
unit MCPConnect.Client.Transport.Stdio;

interface

uses
  System.SysUtils, System.Classes, System.SyncObjs,

  Winapi.Windows,

  JRPC.Core,
  JRPC.Connection,

  MCPConnect.Client;

resourcestring
  SMCPStdioPipeFailed = 'Could not create the stdio pipes: Windows error %d';
  SMCPStdioStartFailed = 'Could not start the stdio server [%s]: Windows error %d';
  SMCPStdioWriteFailed = 'Could not write to the stdio server: Windows error %d';
  SMCPStdioEnded = 'The stdio server closed its output';
  SMCPStdioClosed = 'The stdio transport is closed';
  SMCPStdioBatchArgument = 'An argument for the batch file [%s] contains a line break or a NUL, which cmd cannot pass on';
  SMCPStdioBatchBackslashQuote = 'An argument for the batch file [%s] has a backslash right before a double quote, ' +
    'which C runtimes read back differently once it has gone through cmd';
  SMCPStdioBatchPath = 'The batch file path [%s] contains a double quote';

type
  /// <summary>
  ///   A child process spoken to over its standard streams: one UTF-8 JSON
  ///   message per line, the MCP stdio transport.
  /// </summary>
  /// <remarks>
  ///   Implements IJRPCMessageTransport, so it is driven by TJRPCConnection:
  ///   the connection's reader thread blocks in Receive, and every line is one
  ///   JSON-RPC message. The child's stderr is drained on a thread of its own -
  ///   a full pipe would block the child, and stdout is the protocol channel -
  ///   and only its end is kept, for the error of a child that ends on its own
  ///   (FailureOutput).
  ///
  ///   The child runs in a job object of its own, created suspended and
  ///   assigned before its first instruction, so everything it starts - the
  ///   real server behind a "cmd /c" or "npx" wrapper, a helper - is in the
  ///   job too. Closing shuts the child's stdin (EOF ends a well-behaved stdio
  ///   server), waits CloseTimeout for it, then terminates the whole job: a
  ///   survivor anywhere in the tree would keep the stdout and stderr pipes
  ///   open and the reads waiting forever. The job is also set to kill on
  ///   close, so the tree goes with the transport even if this process dies.
  ///   Where a job cannot be used (an enclosing job that forbids nesting),
  ///   only the child itself is terminated, and reads still blocked are
  ///   cancelled rather than waited for.
  ///
  ///   The pipe handles are closed by the destructor, after the connection
  ///   has joined its reader.
  /// </remarks>
  TMCPStdioTransport = class(TInterfacedObject, IJRPCMessageTransport, IMCPServerOutputTransport,
    IMCPTraceableTransport)
  private
    FProcess: THandle;
    FJob: THandle;
    FStdin: THandle;
    FStdout: THandle;
    FStderr: THandle;
    FBuffer: TBytes;
    FSendLock: TCriticalSection;
    FStderrThread: TThread;
    FStderrTail: TBytes;
    FStderrCut: Boolean;
    FStderrLine: TBytes;
    FTracer: TMCPTracer;
    FStderrLock: TCriticalSection;
    FStderrDone: TEvent;
    FEnded: Boolean;
    FClosed: Boolean;
    FCloseTimeout: Cardinal;

    procedure Launch(const ACommandLine, AWorkingDir, AEnvironment: string);
    function CreateKillOnCloseJob: THandle;
    procedure JoinStderrThread;

    function ReadChunk: Boolean;
    function ExtractLine(out AText: string): Boolean;
    procedure StartDrainStderr;
    procedure KeepStderr(const ABuffer: array of Byte; ACount: Integer);
    procedure TraceStderr(const ABuffer: array of Byte; ACount: Integer);
    procedure FlushStderrLine;
    class function DecodeOutput(const ABytes: TBytes): string; static;
  public
    /// <summary>
    ///   Starts ACommandLine, with its standard streams redirected to the
    ///   transport. AWorkingDir, when given, is the child's working directory.
    /// </summary>
    /// <remarks>
    ///   The command line is passed to CreateProcess as it is: quote the
    ///   executable path when it contains spaces.
    /// </remarks>
    constructor Create(const ACommandLine: string;
      const AWorkingDir: string = ''); overload;

    /// <summary>
    ///   Starts ACommand with AArgs, each passed to the child as one argument however it is
    ///   written, and AEnv laid over the inherited environment.
    /// </summary>
    /// <param name="ACommand">
    ///   The program: a path, or a name looked up as CreateProcess does. A batch file - a .cmd or
    ///   .bat, or a name that only resolves to one, such as "npx" or "uvx" - runs through
    ///   "cmd /c", since CreateProcess cannot start one by itself.
    /// </param>
    /// <param name="AArgs">
    ///   The arguments, unquoted: BuildCommandLine quotes them.
    /// </param>
    /// <param name="AEnv">
    ///   "NAME=value" lines that set or replace a variable in the child, and "NAME" lines that
    ///   remove one. Nil or empty: the child inherits this process's environment as it is.
    /// </param>
    /// <param name="AWorkingDir">
    ///   The child's working directory, when given.
    /// </param>
    /// <remarks>
    ///   A name without an extension is resolved before the child starts, with this process's
    ///   PATH, not the one AEnv may give the child.
    /// </remarks>
    constructor Create(const ACommand: string; const AArgs: array of string; AEnv: TStrings = nil;
      const AWorkingDir: string = ''); overload;
    destructor Destroy; override;

    /// <summary>
    ///   One argument quoted so that the C runtime (CommandLineToArgvW and the MSVC rules every
    ///   ordinary Windows program parses its command line with) reads it back unchanged.
    /// </summary>
    class function QuoteArgument(const AArg: string): string; static;

    /// <summary>
    ///   One argument quoted for a batch file run through "cmd /c": always quoted, embedded
    ///   quotes doubled, and "%" written so that cmd does not expand a variable out of it.
    /// </summary>
    /// <remarks>
    ///   Raises EArgumentException for a line break or a NUL, which no quoting gets through cmd, and
    ///   for a backslash right before a double quote: through cmd the quote has to be doubled, and
    ///   after a backslash run the older C runtimes (msvcrt) and the newer one (UCRT) read a doubled
    ///   quote differently.
    /// </remarks>
    class function QuoteBatchArgument(const AArg: string): string; static;

    /// <summary>
    ///   The full command line Create gives CreateProcess for ACommand and AArgs, the "cmd /c"
    ///   wrapper included when ACommand is, or resolves to, a batch file.
    /// </summary>
    class function BuildCommandLine(const ACommand: string; const AArgs: array of string): string; static;

    /// <summary>
    ///   The batch file ACommand stands for, or an empty string when it is not one: a .cmd or
    ///   .bat path, or a name with no extension that resolves to no .exe but to a .cmd or .bat.
    /// </summary>
    class function ResolveBatchFile(const ACommand: string): string; static;

    /// <summary>
    ///   This process's environment with AEnv laid over it, as the Unicode block CreateProcess
    ///   takes: "NAME=value" entries sorted by name, each ending in a NUL, then one more NUL.
    ///   Empty when AEnv is nil or empty.
    /// </summary>
    class function BuildEnvironment(AEnv: TStrings): string; static;

    /// <summary>
    ///   Blocks until the next line arrives and returns it decoded as UTF-8.
    ///   False when the child closed its stdout or the transport was closed.
    /// </summary>
    function Receive(out AText: string): Boolean;

    /// <summary>
    ///   Writes one message as one UTF-8 line. Raises EJRPCClientError when
    ///   the child has closed its input.
    /// </summary>
    procedure Send(const AText: string);

    /// <summary>
    ///   Ends the child and everything it started: stdin closes first, and
    ///   whatever is still running after CloseTimeout is terminated.
    ///   Idempotent.
    /// </summary>
    procedure Close;

    /// <summary>
    ///   The end of what the child wrote to stderr - the last 4 KB, from the start of a line - when
    ///   it ended on its own. Empty while it is running and after Close.
    /// </summary>
    function FailureOutput: string;

    /// <summary>
    ///   Who is told about every message and every line of stderr; nil to stop. TMCPClient.OnTrace sets it.
    /// </summary>
    procedure SetTraceHandler(const AHandler: TMCPTraceHandler);

    /// <summary>The child's process id, or 0 when it is not running.</summary>
    function ProcessId: Cardinal;

    /// <summary>
    ///   Milliseconds Close gives the child to exit on its own once its stdin
    ///   is closed. Default 5000.
    /// </summary>
    property CloseTimeout: Cardinal read FCloseTimeout write FCloseTimeout;
  end;

implementation

const
  // Enough for an error and the first lines of its stack
  STDERR_TAIL_SIZE = 4096;

  // A line of stderr longer than this is traced in pieces: a server that never breaks one must not fill the memory
  STDERR_LINE_SIZE = 65536;

  // How long FailureOutput waits for the rest of stderr once stdout has ended: the two pipes are read
  // by two threads, and something the child left running may hold stderr open
  STDERR_DRAIN_TIMEOUT = 500;

type
  /// <summary>
  ///   Drains the child's stderr so it never fills and blocks the child.
  ///   The transport keeps the end of it.
  /// </summary>
  TMCPStdErrThread = class(TThread)
  private
    FHandle: THandle;
    FTransport: TMCPStdioTransport;
  protected
    procedure Execute; override;
  public
    constructor Create(ATransport: TMCPStdioTransport; AHandle: THandle);
  end;

{ TMCPStdErrThread }

constructor TMCPStdErrThread.Create(ATransport: TMCPStdioTransport; AHandle: THandle);
begin
  // Create(True) leaves it suspended; the owner calls Start after the
  // constructor returns. Starting it here would make AfterConstruction start
  // it a second time, which raises EThread.
  inherited Create(True);
  FTransport := ATransport;
  FHandle := AHandle;
  FreeOnTerminate := False;
end;

procedure TMCPStdErrThread.Execute;
var
  LBuffer: array[0..4095] of Byte;
  LRead: Cardinal;
begin
  try
    while not Terminated do
    begin
      if not ReadFile(FHandle, LBuffer, SizeOf(LBuffer), LRead, nil) then
        Break;
      if LRead = 0 then
        Break;
      FTransport.KeepStderr(LBuffer, LRead);
      FTransport.TraceStderr(LBuffer, LRead);
    end;
    FTransport.FlushStderrLine;
  finally
    FTransport.FStderrDone.SetEvent;
  end;
end;

{ TMCPStdioTransport }

constructor TMCPStdioTransport.Create(const ACommandLine: string;
  const AWorkingDir: string);
begin
  inherited Create;
  Launch(ACommandLine, AWorkingDir, '');
end;

constructor TMCPStdioTransport.Create(const ACommand: string; const AArgs: array of string; AEnv: TStrings;
  const AWorkingDir: string);
begin
  inherited Create;
  Launch(BuildCommandLine(ACommand, AArgs), AWorkingDir, BuildEnvironment(AEnv));
end;

procedure TMCPStdioTransport.Launch(const ACommandLine, AWorkingDir, AEnvironment: string);
var
  LSecurity: TSecurityAttributes;
  LStdinRead, LStdinWrite: THandle;
  LStdoutRead, LStdoutWrite: THandle;
  LStderrRead, LStderrWrite: THandle;
  LStartup: TStartupInfo;
  LProcess: TProcessInformation;
  LCommandLine, LWorkingDir: string;
  LCurrentDir: PChar;
  LEnvironment: Pointer;
  LFlags: Cardinal;
  LError: Cardinal;
begin
  FSendLock := TCriticalSection.Create;
  FStderrLock := TCriticalSection.Create;
  FStderrDone := TEvent.Create(nil, True, False, '');
  FTracer := TMCPTracer.Create;
  FProcess := 0;
  FJob := 0;
  FStdin := 0;
  FStdout := 0;
  FStderr := 0;
  FClosed := False;
  FCloseTimeout := 5000;

  FillChar(LSecurity, SizeOf(LSecurity), 0);
  LSecurity.nLength := SizeOf(LSecurity);
  LSecurity.bInheritHandle := True;

  if not CreatePipe(LStdinRead, LStdinWrite, @LSecurity, 0) then
    raise EJRPCClientError.CreateFmt(SMCPStdioPipeFailed, [GetLastError]);

  if not CreatePipe(LStdoutRead, LStdoutWrite, @LSecurity, 0) then
  begin
    LError := GetLastError;
    CloseHandle(LStdinRead);
    CloseHandle(LStdinWrite);
    raise EJRPCClientError.CreateFmt(SMCPStdioPipeFailed, [LError]);
  end;

  if not CreatePipe(LStderrRead, LStderrWrite, @LSecurity, 0) then
  begin
    LError := GetLastError;
    CloseHandle(LStdinRead);
    CloseHandle(LStdinWrite);
    CloseHandle(LStdoutRead);
    CloseHandle(LStdoutWrite);
    raise EJRPCClientError.CreateFmt(SMCPStdioPipeFailed, [LError]);
  end;

  // The parent's ends must not leak into the child (a grandchild would hold
  // them open and the pipes would never reach EOF).
  SetHandleInformation(LStdinWrite, HANDLE_FLAG_INHERIT, 0);
  SetHandleInformation(LStdoutRead, HANDLE_FLAG_INHERIT, 0);
  SetHandleInformation(LStderrRead, HANDLE_FLAG_INHERIT, 0);

  FillChar(LStartup, SizeOf(LStartup), 0);
  LStartup.cb := SizeOf(LStartup);
  LStartup.dwFlags := STARTF_USESTDHANDLES;
  LStartup.hStdInput := LStdinRead;
  LStartup.hStdOutput := LStdoutWrite;
  LStartup.hStdError := LStderrWrite;

  LCommandLine := ACommandLine;
  UniqueString(LCommandLine);

  LWorkingDir := AWorkingDir;
  if LWorkingDir = '' then
    LCurrentDir := nil
  else
    LCurrentDir := PChar(LWorkingDir);

  // No block: the child inherits this process's environment
  LFlags := CREATE_NO_WINDOW or CREATE_SUSPENDED;
  if AEnvironment = '' then
    LEnvironment := nil
  else
  begin
    LEnvironment := PChar(AEnvironment);
    LFlags := LFlags or CREATE_UNICODE_ENVIRONMENT;
  end;

  // Created suspended: the child is put in the job before it runs a single
  // instruction, so nothing it starts can be born outside it.
  if not CreateProcessW(nil, PChar(LCommandLine), nil, nil, True,
    LFlags, LEnvironment, LCurrentDir, LStartup, LProcess) then
  begin
    LError := GetLastError;

    CloseHandle(LStdinRead);
    CloseHandle(LStdinWrite);
    CloseHandle(LStdoutRead);
    CloseHandle(LStdoutWrite);
    CloseHandle(LStderrRead);
    CloseHandle(LStderrWrite);

    raise EJRPCClientError.CreateFmt(SMCPStdioStartFailed,
      [ACommandLine, LError]);
  end;

  // Best effort: without a job (one could not be created, or an enclosing job
  // refuses nesting) Close falls back to terminating the child alone.
  FJob := CreateKillOnCloseJob;
  if (FJob <> 0) and not AssignProcessToJobObject(FJob, LProcess.hProcess) then
  begin
    CloseHandle(FJob);
    FJob := 0;
  end;

  ResumeThread(LProcess.hThread);
  CloseHandle(LProcess.hThread);

  // The child's ends stay only in the child.
  CloseHandle(LStdinRead);
  CloseHandle(LStdoutWrite);
  CloseHandle(LStderrWrite);

  FProcess := LProcess.hProcess;
  FStdin := LStdinWrite;
  FStdout := LStdoutRead;
  FStderr := LStderrRead;

  StartDrainStderr;
end;

class function TMCPStdioTransport.QuoteArgument(const AArg: string): string;
var
  LIndex, LSlashes: Integer;
begin
  if (AArg <> '') and (AArg.IndexOfAny([' ', #9, #10, #11, '"']) < 0) then
    Exit(AArg);

  // Backslashes are literal unless they come before a quote, the closing one included: there
  // each one is doubled, and an embedded quote gets one more to escape it.
  Result := '"';
  LIndex := 1;
  while True do
  begin
    LSlashes := 0;
    while (LIndex <= Length(AArg)) and (AArg[LIndex] = '\') do
    begin
      Inc(LSlashes);
      Inc(LIndex);
    end;

    if LIndex > Length(AArg) then
    begin
      Result := Result + StringOfChar('\', LSlashes * 2);
      Break;
    end;

    if AArg[LIndex] = '"' then
      Result := Result + StringOfChar('\', LSlashes * 2 + 1) + '"'
    else
      Result := Result + StringOfChar('\', LSlashes) + AArg[LIndex];
    Inc(LIndex);
  end;
  Result := Result + '"';
end;

class function TMCPStdioTransport.QuoteBatchArgument(const AArg: string): string;
var
  LChar: Char;
  LSlashes: Integer;
begin
  if AArg.IndexOfAny([#0, #10, #13]) >= 0 then
    raise EArgumentException.CreateFmt(SMCPStdioBatchArgument, [AArg]);

  // Inside quotes cmd leaves & | < > ( ) ^ alone. What it still reads is "%" - "%cd:~,%" expands
  // to nothing, so "%%cd:~,%" leaves one literal "%" - and a quote, doubled here so it does not end
  // the quoted run. The program behind the batch file then parses the argument with the C
  // runtime rules, which the trailing backslash doubling is for, as in QuoteArgument.
  Result := '"';
  LSlashes := 0;
  for LChar in AArg do
  begin
    if LChar = '\' then
    begin
      Inc(LSlashes);
      Result := Result + LChar;
      Continue;
    end;

    if LChar = '"' then
    begin
      if LSlashes > 0 then
        raise EArgumentException.CreateFmt(SMCPStdioBatchBackslashQuote, [AArg]);
      Result := Result + '""';
    end
    else if LChar = '%' then
      Result := Result + '%%cd:~,%'
    else
      Result := Result + LChar;
    LSlashes := 0;
  end;
  Result := Result + StringOfChar('\', LSlashes) + '"';
end;

function SearchFor(const AName, AExtension: string; out APath: string): Boolean;
var
  LBuffer: array[0..MAX_PATH] of Char;
  LFilePart: PChar;
  LLength: Cardinal;
begin
  LLength := SearchPath(nil, PChar(AName), PChar(AExtension), Length(LBuffer), LBuffer, LFilePart);
  Result := (LLength > 0) and (LLength < Cardinal(Length(LBuffer)));
  if Result then
    APath := LBuffer
  else
    APath := '';
end;

class function TMCPStdioTransport.ResolveBatchFile(const ACommand: string): string;
var
  LExtension, LFound: string;
begin
  Result := '';
  LExtension := ExtractFileExt(ACommand);

  if SameText(LExtension, '.cmd') or SameText(LExtension, '.bat') then
    Exit(ACommand);
  if LExtension <> '' then
    Exit;

  // A program wins over a batch file of the same name, as it does when cmd looks a name up
  if SearchFor(ACommand, '.exe', LFound) or SearchFor(ACommand, '.com', LFound) then
    Exit;

  if SearchFor(ACommand, '.cmd', LFound) or SearchFor(ACommand, '.bat', LFound) then
    Result := LFound;
end;

class function TMCPStdioTransport.BuildCommandLine(const ACommand: string; const AArgs: array of string): string;
var
  LBatch, LShell: string;
  LArg: string;
begin
  LBatch := ResolveBatchFile(ACommand);
  if LBatch = '' then
  begin
    Result := QuoteArgument(ACommand);
    for LArg in AArgs do
      Result := Result + ' ' + QuoteArgument(LArg);
    Exit;
  end;

  if LBatch.Contains('"') then
    raise EArgumentException.CreateFmt(SMCPStdioBatchPath, [LBatch]);

  // /d: no AutoRun commands from the registry; /s with the whole command in one pair of quotes:
  // cmd drops exactly those two and runs the rest as written.
  LShell := GetEnvironmentVariable('ComSpec');
  if LShell = '' then
    LShell := 'cmd.exe';

  Result := '"' + LBatch.Replace('%', '%%cd:~,%') + '"';
  for LArg in AArgs do
    Result := Result + ' ' + QuoteBatchArgument(LArg);
  Result := QuoteArgument(LShell) + ' /d /s /c "' + Result + '"';
end;

function EnvironmentName(const AEntry: string): string;
var
  LPos: Integer;
begin
  // Skip the first character: the per-drive entries ("=C:=C:\Work") are named "=C:"
  LPos := Pos('=', AEntry, 2);
  if LPos = 0 then
    Result := AEntry
  else
    Result := Copy(AEntry, 1, LPos - 1);
end;

function CompareEnvironmentEntries(AList: TStringList; AIndex1, AIndex2: Integer): Integer;
begin
  // Ordinal on the upper-cased names, the order Windows keeps its own block in
  Result := CompareStr(AnsiUpperCase(EnvironmentName(AList[AIndex1])),
    AnsiUpperCase(EnvironmentName(AList[AIndex2])));
end;

class function TMCPStdioTransport.BuildEnvironment(AEnv: TStrings): string;
var
  LBlock, LCursor: PChar;
  LEntries: TStringList;
  LLine, LName: string;
  LIndex: Integer;
  LFound: Boolean;
begin
  Result := '';
  if not Assigned(AEnv) or (AEnv.Count = 0) then
    Exit;

  LEntries := TStringList.Create;
  try
    LBlock := GetEnvironmentStrings;
    if Assigned(LBlock) then
    try
      LCursor := LBlock;
      while LCursor^ <> #0 do
      begin
        LEntries.Add(LCursor);
        Inc(LCursor, StrLen(LCursor) + 1);
      end;
    finally
      FreeEnvironmentStrings(LBlock);
    end;

    for LLine in AEnv do
    begin
      if LLine.Trim = '' then
        Continue;

      LName := EnvironmentName(LLine);
      // Names are case-insensitive: one entry per name, the override replacing the inherited one
      LFound := False;
      for LIndex := LEntries.Count - 1 downto 0 do
        if SameText(EnvironmentName(LEntries[LIndex]), LName) then
        begin
          LFound := True;
          if LName = LLine then
            LEntries.Delete(LIndex)
          else
            LEntries[LIndex] := LLine;
        end;

      // A bare "NAME" removes; one the parent does not have is nothing to remove
      if not LFound and (LName <> LLine) then
        LEntries.Add(LLine);
    end;

    LEntries.CustomSort(CompareEnvironmentEntries);

    for LLine in LEntries do
      Result := Result + LLine + #0;
    Result := Result + #0;
  finally
    LEntries.Free;
  end;
end;

destructor TMCPStdioTransport.Destroy;
begin
  Close;

  if FStdout <> 0 then
    CloseHandle(FStdout);
  if FStderr <> 0 then
    CloseHandle(FStderr);
  if FProcess <> 0 then
    CloseHandle(FProcess);
  // Kill-on-close: anything Close could not reach goes with the last handle
  if FJob <> 0 then
    CloseHandle(FJob);

  FTracer.Free;
  FStderrDone.Free;
  FStderrLock.Free;
  FSendLock.Free;
  inherited;
end;

function TMCPStdioTransport.CreateKillOnCloseJob: THandle;
var
  LLimits: TJobObjectExtendedLimitInformation;
begin
  Result := CreateJobObject(nil, nil);
  if Result = 0 then
    Exit;

  FillChar(LLimits, SizeOf(LLimits), 0);
  LLimits.BasicLimitInformation.LimitFlags := JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE;
  if not SetInformationJobObject(Result, JobObjectExtendedLimitInformation,
    @LLimits, SizeOf(LLimits)) then
  begin
    CloseHandle(Result);
    Result := 0;
  end;
end;

procedure TMCPStdioTransport.JoinStderrThread;
begin
  if not Assigned(FStderrThread) then
    Exit;

  FStderrThread.Terminate;

  // Once the tree is gone the pipe reaches EOF and the thread ends by itself.
  // A process outside the job (one that broke away, or inherited the pipe
  // from somewhere else) could still hold its write end: then the blocked
  // read is cancelled instead of waited for - repeatedly, since a cancel that
  // lands between two reads has nothing to cancel.
  while WaitForSingleObject(FStderrThread.Handle, 200) <> WAIT_OBJECT_0 do
    CancelSynchronousIo(FStderrThread.Handle);

  FreeAndNil(FStderrThread);
end;

procedure TMCPStdioTransport.StartDrainStderr;
begin
  FStderrThread := TMCPStdErrThread.Create(Self, FStderr);
  FStderrThread.Start;
end;

procedure TMCPStdioTransport.KeepStderr(const ABuffer: array of Byte; ACount: Integer);
var
  LOld, LExcess: Integer;
begin
  FStderrLock.Enter;
  try
    LOld := Length(FStderrTail);
    SetLength(FStderrTail, LOld + ACount);
    Move(ABuffer[0], FStderrTail[LOld], ACount);

    LExcess := Length(FStderrTail) - STDERR_TAIL_SIZE;
    if LExcess > 0 then
    begin
      Delete(FStderrTail, 0, LExcess);
      FStderrCut := True;
    end;
  finally
    FStderrLock.Leave;
  end;
end;

procedure TMCPStdioTransport.SetTraceHandler(const AHandler: TMCPTraceHandler);
begin
  FTracer.Handler := AHandler;
end;

procedure TMCPStdioTransport.TraceStderr(const ABuffer: array of Byte; ACount: Integer);
var
  LIndex, LStart: Integer;

  procedure Take(AEnd: Integer);
  var
    LOld: Integer;
  begin
    if AEnd <= LStart then
      Exit;
    LOld := Length(FStderrLine);
    SetLength(FStderrLine, LOld + AEnd - LStart);
    Move(ABuffer[LStart], FStderrLine[LOld], AEnd - LStart);
  end;

begin
  // Only the stderr thread touches FStderrLine
  if not FTracer.Active then
  begin
    FStderrLine := nil;
    Exit;
  end;

  LStart := 0;
  for LIndex := 0 to ACount - 1 do
    if ABuffer[LIndex] = 10 then
    begin
      Take(LIndex);
      FlushStderrLine;
      LStart := LIndex + 1;
    end;
  Take(ACount);

  if Length(FStderrLine) >= STDERR_LINE_SIZE then
    FlushStderrLine;
end;

procedure TMCPStdioTransport.FlushStderrLine;
var
  LText: string;
begin
  LText := DecodeOutput(FStderrLine).TrimRight;
  FStderrLine := nil;
  if LText <> '' then
    FTracer.Emit(TMCPTraceKind.ServerOutput, LText);
end;

class function TMCPStdioTransport.DecodeOutput(const ABytes: TBytes): string;
var
  LEncoding: TEncoding;
begin
  if Length(ABytes) = 0 then
    Exit('');

  try
    Result := TEncoding.UTF8.GetString(ABytes);
  except
    on EEncodingError do
    begin
      // Not UTF-8: cmd and most console programs write in the OEM code page
      LEncoding := TEncoding.GetEncoding(GetOEMCP);
      try
        Result := LEncoding.GetString(ABytes);
      finally
        LEncoding.Free;
      end;
    end;
  end;
end;

function TMCPStdioTransport.FailureOutput: string;
var
  LTail: TBytes;
  LCut: Boolean;
  LStart: Integer;
begin
  Result := '';
  if FClosed or not FEnded then
    Exit;

  FStderrDone.WaitFor(STDERR_DRAIN_TIMEOUT);

  FStderrLock.Enter;
  try
    LTail := Copy(FStderrTail);
    LCut := FStderrCut;
  finally
    FStderrLock.Leave;
  end;

  if LCut then
  begin
    // From a whole line, or at least from a whole UTF-8 character when there is only one line
    LStart := 0;
    while (LStart < Length(LTail)) and (LTail[LStart] <> 10) do
      Inc(LStart);
    if LStart >= Length(LTail) - 1 then
    begin
      LStart := 0;
      while (LStart < Length(LTail)) and (LTail[LStart] and $C0 = $80) do
        Inc(LStart);
    end;
    Delete(LTail, 0, LStart);
  end;

  Result := DecodeOutput(LTail).Trim;
end;

function TMCPStdioTransport.ExtractLine(out AText: string): Boolean;
var
  LIndex, LEnd, LRemaining: Integer;
  LLine: TBytes;
begin
  AText := '';
  LIndex := -1;

  for var I := 0 to High(FBuffer) do
    if FBuffer[I] = 10 then
    begin
      LIndex := I;
      Break;
    end;

  if LIndex < 0 then
    Exit(False);

  LEnd := LIndex;
  if (LEnd > 0) and (FBuffer[LEnd - 1] = 13) then
    Dec(LEnd);

  if LEnd > 0 then
  begin
    SetLength(LLine, LEnd);
    Move(FBuffer[0], LLine[0], LEnd);
    AText := TEncoding.UTF8.GetString(LLine);
  end;

  LRemaining := Length(FBuffer) - (LIndex + 1);
  if LRemaining > 0 then
    Move(FBuffer[LIndex + 1], FBuffer[0], LRemaining);
  SetLength(FBuffer, LRemaining);

  Result := True;
end;

function TMCPStdioTransport.ReadChunk: Boolean;
var
  LChunk: array[0..4095] of Byte;
  LRead, LOld: Cardinal;
begin
  if FStdout = 0 then
    Exit(False);

  if not ReadFile(FStdout, LChunk, SizeOf(LChunk), LRead, nil) then
    Exit(False);
  if LRead = 0 then
    Exit(False);

  LOld := Length(FBuffer);
  SetLength(FBuffer, LOld + LRead);
  Move(LChunk, FBuffer[LOld], LRead);

  Result := True;
end;

function TMCPStdioTransport.Receive(out AText: string): Boolean;
begin
  AText := '';

  if FClosed then
    Exit(False);

  while True do
  begin
    if ExtractLine(AText) then
    begin
      if AText <> '' then
        FTracer.Emit(TMCPTraceKind.Received, AText);
      Exit(True);
    end;
    if not ReadChunk then
    begin
      // Not when it was closed from this side: that is no news
      if not FClosed then
        FTracer.Emit(TMCPTraceKind.Failed, SMCPStdioEnded);
      FEnded := True;
      Exit(False);
    end;
  end;
end;

procedure TMCPStdioTransport.Send(const AText: string);
var
  LBytes: TBytes;
  LWritten, LError: Cardinal;
begin
  if FClosed or (FStdin = 0) then
    raise EJRPCClientError.Create(SMCPStdioClosed);

  LBytes := TEncoding.UTF8.GetBytes(AText + #10);

  // Before the write: the answer may be read, and traced, before it returns
  FTracer.Emit(TMCPTraceKind.Sent, AText);

  FSendLock.Enter;
  try
    if not WriteFile(FStdin, LBytes[0], Length(LBytes), LWritten, nil) or
      (LWritten <> Cardinal(Length(LBytes))) then
    begin
      LError := GetLastError;
      // The child is gone, whether or not the reader has seen it yet
      FEnded := True;
      FTracer.Emit(TMCPTraceKind.Failed, Format(SMCPStdioWriteFailed, [LError]));
      raise EJRPCClientError.CreateFmt(SMCPStdioWriteFailed, [LError]);
    end;
  finally
    FSendLock.Leave;
  end;
end;

procedure TMCPStdioTransport.Close;
begin
  if FClosed then
    Exit;

  FClosed := True;

  // EOF ends a well-behaved stdio server; a stuck one is terminated.
  if FStdin <> 0 then
  begin
    CloseHandle(FStdin);
    FStdin := 0;
  end;

  // The grace period, for a server that ends on EOF
  if FProcess <> 0 then
    WaitForSingleObject(FProcess, FCloseTimeout);

  // Then whatever is left of the tree. Not only a stuck child: behind a
  // wrapper the direct child may be "cmd" while the real server lives on as
  // its child, holding the write ends of stdout and stderr - terminating the
  // wrapper alone would leave the reads waiting on it forever.
  if FJob <> 0 then
    TerminateJobObject(FJob, 1)
  else if (FProcess <> 0) and (WaitForSingleObject(FProcess, 0) <> WAIT_OBJECT_0) then
    TerminateProcess(FProcess, 1);

  if FProcess <> 0 then
    WaitForSingleObject(FProcess, 5000);

  JoinStderrThread;

  // The connection's reader may be blocked on stdout just the same; with the
  // tree gone it sees EOF, and this covers a writer outside the job.
  if FStdout <> 0 then
    CancelIoEx(FStdout, nil);
end;

function TMCPStdioTransport.ProcessId: Cardinal;
begin
  Result := GetProcessId(FProcess);
end;

end.
