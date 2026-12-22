{******************************************************************************}
{                                                                              }
{  Delphi MCP Connect Library                                                  }
{                                                                              }
{  Copyright (c) Paolo Rossi <dev@paolorossi.net>                              }
{  All rights reserved.                                                        }
{                                                                              }
{  https://github.com/delphi-blocks/MCPConnect                                 }
{                                                                              }
{******************************************************************************}

/// <summary>
///   TMCPStdioTransport started from a command, its arguments and an environment: the quoting,
///   the environment block and the "cmd /c" wrapper for batch launchers such as npx.
/// </summary>
/// <remarks>
///   The end-to-end tests spawn this executable with --print-args: it answers one JSON line with
///   the arguments as the C runtime parses them - what node, python or any MSVC-built server sees
///   behind an npx-style batch file - and its MCPCONNECT_TEST_* variables, then exits.
/// </remarks>
unit MCPConnect.Tests.Client.Stdio;

interface

uses
  System.SysUtils, System.Classes, System.JSON, System.IOUtils,

  DUnitX.TestFramework,

  JRPC.Core,
  JRPC.Connection,

  MCPConnect.Client,
  MCPConnect.Client.Transport.Stdio;

/// <summary>
///   Runs this process as the --print-args helper.
/// </summary>
procedure RunPrintArgs;

type
  [TestFixture]
  TMCPStdioLaunchTest = class
  private
    FFolder: string;
    function Spawn(const ACommand: string; const AArgs: array of string; AEnv: TStrings = nil): TJSONObject;
    function ArgsOf(AReport: TJSONObject): TArray<string>;
    procedure AssertArgs(const AExpected: array of string; AReport: TJSONObject);
    function WriteBatch(const AName: string): string;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    [TestCase('plain', 'abc|abc', '|')]
    [TestCase('empty', '|""', '|')]
    [TestCase('space', 'a b|"a b"', '|')]
    [TestCase('quote', 'say "hi"|"say \"hi\""', '|')]
    [TestCase('inner backslash', 'C:\dir\file|C:\dir\file', '|')]
    [TestCase('trailing backslash', 'C:\my dir\|"C:\my dir\\"', '|')]
    [TestCase('backslash before quote', 'a\"b|"a\\\"b"', '|')]
    procedure TestQuoteArgument(const AArg, AExpected: string);

    [Test]
    procedure TestQuoteBatchArgument;
    [Test]
    procedure TestBatchArgumentRefusesLineBreaks;

    [Test]
    procedure TestArgumentsArriveUnchanged;
    [Test]
    procedure TestEnvironmentIsLaidOver;
    [Test]
    procedure TestNoEnvironmentInheritsAll;
    [Test]
    procedure TestBatchFileRunsThroughCmd;
    [Test]
    procedure TestNameWithoutExtensionFindsBatchFile;
    [Test]
    procedure TestExecutableIsNotWrapped;
  end;

  /// <summary>
  ///   What the error says when the server ends on its own: the end of its stderr.
  /// </summary>
  [TestFixture]
  TMCPStdioFailureTest = class
  private
    function ConnectError(const ACommand: string; AProtocol: TMCPClientProtocol): string;
  public
    [Test]
    [TestCase('auto', 'Auto')]
    [TestCase('modern', 'Modern')]
    [TestCase('legacy', 'Legacy')]
    procedure TestErrorCarriesStderr(AProtocol: TMCPClientProtocol);
    [Test]
    procedure TestLaterCallCarriesStderr;
    [Test]
    procedure TestSilentServerAddsNothing;
    [Test]
    procedure TestOnlyTheEndIsKept;
    [Test]
    procedure TestOemOutputIsDecoded;
    [Test]
    procedure TestNothingAfterClose;
  end;

implementation

uses
  Winapi.Windows;

// The C runtime's own parser, not CommandLineToArgvW: the two disagree on a backslash run before
// a doubled quote, and the programs behind a batch launcher use the former.
function __wgetmainargs(var AArgc: Integer; var AArgv: PPWideChar; var AEnv: PPWideChar;
  ADoWildCard: Integer; var AStartInfo: Integer): Integer; cdecl; external 'msvcrt.dll';

function TrickyArgs(ABatch: Boolean = False): TArray<string>;
begin
  Result := ['plain', 'with space', '', 'say "hi"', 'C:\my dir\', '100%', '%PATH%', 'x&y|z<w>(v)^',
    'caf' + #$00E9];
  // A backslash before a quote only goes straight to a program, never through cmd
  if not ABatch then
    Result := Result + ['a\"b'];
end;

procedure RunPrintArgs;
var
  LArgv, LCrtEnv: PPWideChar;
  LCount, LIndex, LStartInfo: Integer;
  LReport, LEnv: TJSONObject;
  LArgs: TJSONArray;
  LBlock, LCursor: PChar;
  LEntry: string;
  LBytes: TBytes;
  LWritten: Cardinal;
begin
  LReport := TJSONObject.Create;
  try
    LArgs := TJSONArray.Create;
    LReport.AddPair('args', LArgs);
    LStartInfo := 0;
    __wgetmainargs(LCount, LArgv, LCrtEnv, 0, LStartInfo);
    // argv[0] is this program, argv[1] the switch; the arrays belong to the C runtime
    for LIndex := 2 to LCount - 1 do
      LArgs.Add(string(PPWideChar(NativeUInt(LArgv) + NativeUInt(LIndex * SizeOf(PWideChar)))^));

    LEnv := TJSONObject.Create;
    LReport.AddPair('env', LEnv);
    LBlock := GetEnvironmentStrings;
    try
      LCursor := LBlock;
      while LCursor^ <> #0 do
      begin
        LEntry := LCursor;
        if LEntry.StartsWith('MCPCONNECT_TEST_', True) then
          LEnv.AddPair(LEntry.Substring(0, LEntry.IndexOf('=')), LEntry.Substring(LEntry.IndexOf('=') + 1));
        Inc(LCursor, StrLen(LCursor) + 1);
      end;
    finally
      FreeEnvironmentStrings(LBlock);
    end;

    LBytes := TEncoding.UTF8.GetBytes(LReport.ToJSON + #10);
    WriteFile(GetStdHandle(STD_OUTPUT_HANDLE), LBytes[0], Length(LBytes), LWritten, nil);
  finally
    LReport.Free;
  end;
end;

{ TMCPStdioLaunchTest }

procedure TMCPStdioLaunchTest.Setup;
begin
  // A folder with a space in its name: the batch file path has to be quoted too
  FFolder := TPath.Combine(TPath.GetTempPath, 'mcp stdio ' + TGUID.NewGuid.ToString.Trim(['{', '}']));
  TDirectory.CreateDirectory(FFolder);
end;

procedure TMCPStdioLaunchTest.TearDown;
begin
  if TDirectory.Exists(FFolder) then
    TDirectory.Delete(FFolder, True);
end;

function TMCPStdioLaunchTest.WriteBatch(const AName: string): string;
begin
  // What npx.cmd does, in short: run the real program with every argument it was given
  Result := TPath.Combine(FFolder, AName);
  TFile.WriteAllText(Result, Format('@"%s" --print-args %%*'#13#10, [ParamStr(0)]), TEncoding.ANSI);
end;

function TMCPStdioLaunchTest.Spawn(const ACommand: string; const AArgs: array of string;
  AEnv: TStrings): TJSONObject;
var
  LTransport: TMCPStdioTransport;
  LIntf: IInterface;
  LLine: string;
begin
  LTransport := TMCPStdioTransport.Create(ACommand, AArgs, AEnv);
  LIntf := LTransport;
  Assert.IsTrue(LTransport.Receive(LLine), 'the child wrote no report');
  Result := TJSONObject.ParseJSONValue(LLine) as TJSONObject;
  Assert.IsNotNull(Result, 'not a JSON report: ' + LLine);
  LTransport.Close;
end;

function TMCPStdioLaunchTest.ArgsOf(AReport: TJSONObject): TArray<string>;
var
  LValue: TJSONValue;
begin
  Result := [];
  for LValue in AReport.GetValue<TJSONArray>('args') do
    Result := Result + [LValue.Value];
end;

procedure TMCPStdioLaunchTest.AssertArgs(const AExpected: array of string; AReport: TJSONObject);
var
  LActual: TArray<string>;
  LIndex: Integer;
begin
  LActual := ArgsOf(AReport);
  Assert.AreEqual(Length(AExpected), Length(LActual), 'argument count: ' + AReport.ToJSON);
  for LIndex := 0 to High(AExpected) do
    Assert.AreEqual(AExpected[LIndex], LActual[LIndex], Format('argument %d', [LIndex]));
end;

procedure TMCPStdioLaunchTest.TestQuoteArgument(const AArg, AExpected: string);
begin
  Assert.AreEqual(AExpected, TMCPStdioTransport.QuoteArgument(AArg));
end;

procedure TMCPStdioLaunchTest.TestQuoteBatchArgument;
begin
  Assert.AreEqual('"a b"', TMCPStdioTransport.QuoteBatchArgument('a b'));
  Assert.AreEqual('""', TMCPStdioTransport.QuoteBatchArgument(''));
  Assert.AreEqual('"say ""hi"""', TMCPStdioTransport.QuoteBatchArgument('say "hi"'));
  Assert.AreEqual('"100%%cd:~,%"', TMCPStdioTransport.QuoteBatchArgument('100%'));
  Assert.AreEqual('"C:\dir\\"', TMCPStdioTransport.QuoteBatchArgument('C:\dir\'));
end;

procedure TMCPStdioLaunchTest.TestBatchArgumentRefusesLineBreaks;
begin
  Assert.WillRaise(
    procedure
    begin
      TMCPStdioTransport.QuoteBatchArgument('one'#13#10'two');
    end, EArgumentException);

  // No encoding survives cmd for every C runtime: refused rather than passed on wrong
  Assert.WillRaise(
    procedure
    begin
      TMCPStdioTransport.QuoteBatchArgument('a\"b');
    end, EArgumentException);
end;

procedure TMCPStdioLaunchTest.TestArgumentsArriveUnchanged;
var
  LReport: TJSONObject;
  LArgs: TArray<string>;
begin
  LArgs := TArray<string>.Create('--print-args') + TrickyArgs;
  LReport := Spawn(ParamStr(0), LArgs);
  try
    AssertArgs(TrickyArgs, LReport);
  finally
    LReport.Free;
  end;
end;

procedure TMCPStdioLaunchTest.TestEnvironmentIsLaidOver;
var
  LEnv: TStringList;
  LReport: TJSONObject;
begin
  SetEnvironmentVariable('MCPCONNECT_TEST_INHERITED', 'from parent');
  SetEnvironmentVariable('MCPCONNECT_TEST_REPLACED', 'old');
  SetEnvironmentVariable('MCPCONNECT_TEST_REMOVED', 'gone soon');
  LEnv := TStringList.Create;
  try
    LEnv.Add('MCPCONNECT_TEST_TOKEN=ghp_ secret=with=equals');
    // Names are case-insensitive: this replaces the inherited one
    LEnv.Add('mcpconnect_test_replaced=new');
    LEnv.Add('MCPCONNECT_TEST_REMOVED');
    LEnv.Add('MCPCONNECT_TEST_UNICODE=caf' + #$00E9);

    LReport := Spawn(ParamStr(0), ['--print-args'], LEnv);
    try
      Assert.AreEqual('from parent', LReport.GetValue<string>('env.MCPCONNECT_TEST_INHERITED'));
      Assert.AreEqual('ghp_ secret=with=equals', LReport.GetValue<string>('env.MCPCONNECT_TEST_TOKEN'));
      Assert.AreEqual('new', LReport.GetValue<string>('env.mcpconnect_test_replaced'));
      Assert.IsNull(LReport.GetValue<TJSONObject>('env').GetValue('MCPCONNECT_TEST_REPLACED'), 'both spellings kept');
      Assert.IsNull(LReport.GetValue<TJSONObject>('env').GetValue('MCPCONNECT_TEST_REMOVED'), 'not removed');
      Assert.AreEqual('caf' + #$00E9, LReport.GetValue<string>('env.MCPCONNECT_TEST_UNICODE'));
    finally
      LReport.Free;
    end;
  finally
    LEnv.Free;
    SetEnvironmentVariable('MCPCONNECT_TEST_INHERITED', nil);
    SetEnvironmentVariable('MCPCONNECT_TEST_REPLACED', nil);
    SetEnvironmentVariable('MCPCONNECT_TEST_REMOVED', nil);
  end;
end;

procedure TMCPStdioLaunchTest.TestNoEnvironmentInheritsAll;
var
  LReport: TJSONObject;
begin
  Assert.AreEqual('', TMCPStdioTransport.BuildEnvironment(nil));

  SetEnvironmentVariable('MCPCONNECT_TEST_INHERITED', 'as is');
  try
    LReport := Spawn(ParamStr(0), ['--print-args'], nil);
    try
      Assert.AreEqual('as is', LReport.GetValue<string>('env.MCPCONNECT_TEST_INHERITED'));
    finally
      LReport.Free;
    end;
  finally
    SetEnvironmentVariable('MCPCONNECT_TEST_INHERITED', nil);
  end;
end;

procedure TMCPStdioLaunchTest.TestBatchFileRunsThroughCmd;
var
  LBatch: string;
  LReport: TJSONObject;
  LEnv: TStringList;
begin
  LBatch := WriteBatch('fake server.cmd');
  Assert.Contains(TMCPStdioTransport.BuildCommandLine(LBatch, []), ' /d /s /c ');

  LEnv := TStringList.Create;
  try
    LEnv.Add('MCPCONNECT_TEST_TOKEN=through cmd');
    LReport := Spawn(LBatch, TrickyArgs(True), LEnv);
    try
      AssertArgs(TrickyArgs(True), LReport);
      Assert.AreEqual('through cmd', LReport.GetValue<string>('env.MCPCONNECT_TEST_TOKEN'));
    finally
      LReport.Free;
    end;
  finally
    LEnv.Free;
  end;
end;

procedure TMCPStdioLaunchTest.TestNameWithoutExtensionFindsBatchFile;
var
  LReport: TJSONObject;
begin
  // As "npx" resolves to npx.cmd
  WriteBatch('fakenpx.cmd');
  Assert.AreEqual(TPath.Combine(FFolder, 'fakenpx.cmd'),
    TMCPStdioTransport.ResolveBatchFile(TPath.Combine(FFolder, 'fakenpx')));

  LReport := Spawn(TPath.Combine(FFolder, 'fakenpx'), ['-y', '@modelcontextprotocol/server-everything']);
  try
    AssertArgs(['-y', '@modelcontextprotocol/server-everything'], LReport);
  finally
    LReport.Free;
  end;
end;

procedure TMCPStdioLaunchTest.TestExecutableIsNotWrapped;
begin
  Assert.AreEqual('', TMCPStdioTransport.ResolveBatchFile(ParamStr(0)));
  // A name that resolves to a program, not a batch file
  Assert.AreEqual('', TMCPStdioTransport.ResolveBatchFile('cmd'));
  Assert.AreEqual(TMCPStdioTransport.QuoteArgument(ParamStr(0)) + ' "a b"',
    TMCPStdioTransport.BuildCommandLine(ParamStr(0), ['a b']));
end;

{ TMCPStdioFailureTest }

function TMCPStdioFailureTest.ConnectError(const ACommand: string; AProtocol: TMCPClientProtocol): string;
var
  LTransport: IJRPCMessageTransport;
  LClient: TMCPClient;
begin
  Result := '';
  LTransport := TMCPStdioTransport.Create('cmd.exe /d /s /c "' + ACommand + '"');
  LClient := TMCPClient.Create(LTransport);
  try
    LClient.Protocol := AProtocol;
    try
      LClient.Connect;
    except
      on E: EJRPCClientError do
        Result := E.Message;
    end;
  finally
    LClient.Free;
  end;
  Assert.AreNotEqual('', Result, 'Connect did not fail');
end;

procedure TMCPStdioFailureTest.TestErrorCarriesStderr(AProtocol: TMCPClientProtocol);
var
  LMessage: string;
begin
  // It takes the request before it ends, so the failure is the closed connection, not the write
  LMessage := ConnectError('set /p X= & echo EPERM: cannot open the cache 1>&2', AProtocol);
  Assert.StartsWith(SJRPCConnectionClosedByPeer, LMessage);
  Assert.EndsWith('EPERM: cannot open the cache', LMessage);
end;

procedure TMCPStdioFailureTest.TestLaterCallCarriesStderr;
var
  LTransport: IJRPCMessageTransport;
  LClient: TMCPClient;
  LRound: Integer;
begin
  LTransport := TMCPStdioTransport.Create('cmd.exe /d /s /c "set /p X= & echo gone 1>&2"');
  LClient := TMCPClient.Create(LTransport);
  try
    for LRound := 1 to 2 do
      try
        LClient.ListTools.Free;
        Assert.Fail('ListTools did not fail');
      except
        on E: EJRPCClientError do
          Assert.EndsWith('gone', E.Message);
      end;
  finally
    LClient.Free;
  end;
end;

procedure TMCPStdioFailureTest.TestSilentServerAddsNothing;
begin
  Assert.AreEqual(SJRPCConnectionClosedByPeer, ConnectError('set /p X=', TMCPClientProtocol.Auto));
end;

procedure TMCPStdioFailureTest.TestOnlyTheEndIsKept;
var
  LMessage: string;
begin
  LMessage := ConnectError('set /p X= & (for /l %i in (1,1,1000) do @echo line %i.) 1>&2', TMCPClientProtocol.Auto);
  Assert.EndsWith('line 1000.', LMessage);
  Assert.IsFalse(LMessage.Contains('line 1.'), 'the start was kept');
  Assert.IsTrue(Length(LMessage) < 4300, 'too long: ' + Length(LMessage).ToString);
  // Cut at a line, not in the middle of one
  Assert.StartsWith('line ', LMessage.Substring(LMessage.IndexOf(#10) + 1));
end;

procedure TMCPStdioFailureTest.TestOemOutputIsDecoded;
begin
  Assert.EndsWith('caf' + #$00E9, ConnectError('set /p X= & >&2 echo caf' + #$00E9, TMCPClientProtocol.Auto));
end;

procedure TMCPStdioFailureTest.TestNothingAfterClose;
var
  LTransport: TMCPStdioTransport;
  LIntf: IInterface;
begin
  LTransport := TMCPStdioTransport.Create('cmd.exe /d /s /c "echo bye 1>&2 & set /p X="');
  LIntf := LTransport;
  Assert.AreEqual('', LTransport.FailureOutput, 'still running');
  LTransport.Close;
  Assert.AreEqual('', LTransport.FailureOutput, 'closed from this side');
end;

initialization
  TDUnitX.RegisterTestFixture(TMCPStdioLaunchTest);
  TDUnitX.RegisterTestFixture(TMCPStdioFailureTest);

end.
