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
///   The client against pre-2026 servers: the initialize handshake, the HTTP session, the
///   automatic fallback from server/discover, and the requests a legacy server sends on its own.
/// </summary>
/// <remarks>
///   The servers are scripted stand-ins written to the older revisions (a stdio one, run by
///   spawning this executable with --legacy-stdio-server, and an Indy-hosted HTTP one), plus a
///   real TMCPServer with the legacy plugin enabled.
/// </remarks>
unit MCPConnect.Tests.Client.Legacy;

interface

uses
  System.SysUtils, System.Classes, System.JSON, System.SyncObjs,

  DUnitX.TestFramework,

  IdSocketHandle, IdContext, IdCustomHTTPServer, IdHTTPServer,

  MCPConnect.MCP.Types.Base,
  MCPConnect.Client,
  MCPConnect.Client.Transport.HTTP,
  MCPConnect.Client.Transport.Stdio,
  MCPConnect.Transport.Indy;

/// <summary>
///   Runs this process as a pre-2026 stdio server until stdin closes.
/// </summary>
/// <param name="ASilentProbe">
///   True to leave a request that comes before initialize unanswered, as some older servers do,
///   instead of refusing it with -32601.
/// </param>
procedure RunLegacyStdioServer(ASilentProbe: Boolean);

type
  /// <summary>
  ///   A pre-2026 Streamable HTTP server: initialize assigns an Mcp-Session-Id, every later
  ///   request must carry it (400 otherwise, which is also how server/discover is answered),
  ///   DELETE ends it, and the "ask" tool asks the client for input on the answer stream.
  /// </summary>
  TLegacyHTTPServer = class
  private
    FServer: TIdHTTPServer;
    FLock: TCriticalSection;
    FLog: TStringList;
    FSessionId: string;
    FDeleted: string;
    FInitializeParams: string;
    FAnswer: string;
    FAnswered: TEvent;
    FSlowRelease: TEvent;
    procedure Command(AContext: TIdContext; ARequestInfo: TIdHTTPRequestInfo;
      AResponseInfo: TIdHTTPResponseInfo);
    procedure AddLog(const ALine: string);
    procedure AnswerJSON(AResponseInfo: TIdHTTPResponseInfo; const AId, AResult: string);
    procedure AnswerAsk(AContext: TIdContext; AResponseInfo: TIdHTTPResponseInfo; const AId: string);
    procedure AnswerSlow(AContext: TIdContext; AResponseInfo: TIdHTTPResponseInfo; const AId: string);
  public
    constructor Create;
    destructor Destroy; override;
    function URL: string;

    /// <summary>
    ///   One line per request: "method|session|MCP-Protocol-Version|Mcp-Method|meta".
    /// </summary>
    function Log: TArray<string>;

    /// <summary>
    ///   The line of the last request for AMethod, empty when none.
    /// </summary>
    function LastFor(const AMethod: string): string;

    property SessionId: string read FSessionId;
    property Deleted: string read FDeleted;
    property InitializeParams: string read FInitializeParams;
  end;

  [TestFixture]
  TMCPLegacyHTTPClientTest = class
  private
    FServer: TLegacyHTTPServer;
    FClient: TMCPClient;
    function NewClient: TMCPClient;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestAutoFallsBackToLegacy;
    [Test]
    procedure TestForcedLegacySkipsDiscover;
    [Test]
    procedure TestModernDoesNotFallBack;
    [Test]
    procedure TestCallCarriesSession;
    [Test]
    procedure TestServerAsksOnTheAnswerStream;
    [Test]
    procedure TestExtensionsAreInInitialize;
    [Test]
    procedure TestFreeEndsSession;
    [Test]
    procedure TestReconnectStartsANewSession;
    [Test]
    procedure TestListenRefused;
  end;

  [TestFixture]
  TMCPLegacyStdioClientTest = class
  private
    FTransport: TMCPStdioTransport;
    FClient: TMCPClient;
    procedure Start(const ASwitch: string; AProtocol: TMCPClientProtocol;
      AInstallHandlers: Boolean = False);
    function CallText(const AName: string): string;
  public
    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestAutoFallsBackToLegacy;
    [Test]
    procedure TestForcedLegacySkipsDiscover;
    [Test]
    procedure TestSilentProbeTimesOut;
    [Test]
    procedure TestCallHasNoModernMeta;
    [Test]
    procedure TestServerRequestsAreAnswered;
    [Test]
    procedure TestServerRequestWithoutHandler;
    [Test]
    procedure TestNotificationsReachTheClient;
  end;

  /// <summary>
  ///   A real TMCPServer with IMCPLegacyConfig enabled, spoken to by a client forced to Legacy.
  /// </summary>
  [TestFixture]
  TMCPLegacyServerClientTest = class
  private
    FServer: TMCPIndyServer;
    FClient: TMCPClient;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestHandshakeAndCall;
  end;

implementation

uses
  Winapi.Windows, System.StrUtils,

  IdGlobal,

  JRPC.Core,

  MCPConnect.Configuration.MCP,
  MCPConnect.Configuration.Legacy,
  MCPConnect.MCP.Types.Tools,
  MCPConnect.MCP.Types.Subscriptions,
  MCPConnect.Tests.Client;

const
  LEGACY_TOOLS =
    '{"tools":[' +
    '{"name":"greet","description":"Greets","inputSchema":{"type":"object","properties":{"name":{"type":"string"}}}},' +
    '{"name":"ask","description":"Asks the client","inputSchema":{"type":"object"}},' +
    '{"name":"roots","description":"Asks for roots","inputSchema":{"type":"object"}},' +
    '{"name":"notify","description":"Sends a notification first","inputSchema":{"type":"object"}},' +
    '{"name":"stats","description":"What the server saw","inputSchema":{"type":"object"}}' +
    ']}';

function TextResult(const AText: string): string;
var
  LResult, LItem: TJSONObject;
  LContent: TJSONArray;
begin
  LResult := TJSONObject.Create;
  try
    LContent := TJSONArray.Create;
    LResult.AddPair('content', LContent);
    LItem := TJSONObject.Create;
    LContent.AddElement(LItem);
    LItem.AddPair('type', 'text');
    LItem.AddPair('text', AText);
    Result := LResult.ToJSON;
  finally
    LResult.Free;
  end;
end;

function HasModernMeta(AMessage: TJSONObject): Boolean;
var
  LParams, LMeta: TJSONValue;
  LIndex: Integer;
begin
  Result := False;
  LParams := AMessage.GetValue('params');
  if not (LParams is TJSONObject) then
    Exit;

  LMeta := TJSONObject(LParams).GetValue('_meta');
  if not (LMeta is TJSONObject) then
    Exit;

  for LIndex := 0 to TJSONObject(LMeta).Count - 1 do
    if TJSONObject(LMeta).Pairs[LIndex].JsonString.Value.StartsWith('io.modelcontextprotocol/') then
      Exit(True);
end;

function ToolName(AMessage: TJSONObject): string;
var
  LParams: TJSONValue;
begin
  Result := '';
  LParams := AMessage.GetValue('params');
  if LParams is TJSONObject then
    Result := TJSONObject(LParams).GetValue<string>('name', '');
end;

{ legacy stdio server }

type
  TLegacyStdioEmulator = class
  private
    FPending: TBytes;
    FEnded: Boolean;
    FSilentProbe: Boolean;
    FInitialized: Boolean;
    FDiscovers: Integer;
    FElicitation: Boolean;
    FModernMeta: Boolean;
    function ReadLine(out ALine: string): Boolean;
    procedure WriteLine(const AText: string);
    procedure Answer(AId: TJSONValue; const AResult: string);
    procedure Refuse(AId: TJSONValue; ACode: Integer; const AMessage: string);
    function Ask(const AId, AMethod, AParams: string): TJSONObject;
    procedure Handle(AMessage: TJSONObject);
    procedure CallTool(AMessage: TJSONObject);
  public
    constructor Create(ASilentProbe: Boolean);
    procedure Run;
  end;

constructor TLegacyStdioEmulator.Create(ASilentProbe: Boolean);
begin
  inherited Create;
  FSilentProbe := ASilentProbe;
end;

function TLegacyStdioEmulator.ReadLine(out ALine: string): Boolean;
var
  LBuffer: array[0..4095] of Byte;
  LRead: Cardinal;
  LIndex, LOld: Integer;
begin
  // Straight from the handle, a line at a time: a buffered reader may wait for more than a pipe holds
  repeat
    for LIndex := 0 to High(FPending) do
      if FPending[LIndex] = 10 then
      begin
        ALine := TEncoding.UTF8.GetString(FPending, 0, LIndex).TrimRight([#13]);
        FPending := Copy(FPending, LIndex + 1, MaxInt);
        Exit(True);
      end;

    if FEnded or not ReadFile(GetStdHandle(STD_INPUT_HANDLE), LBuffer, SizeOf(LBuffer), LRead, nil) or
      (LRead = 0) then
    begin
      FEnded := True;
      Exit(False);
    end;

    LOld := Length(FPending);
    SetLength(FPending, LOld + Integer(LRead));
    Move(LBuffer, FPending[LOld], LRead);
  until False;
end;

procedure TLegacyStdioEmulator.WriteLine(const AText: string);
var
  LBytes: TBytes;
  LWritten: Cardinal;
begin
  // Straight to the handle: nothing buffered between the line and the pipe
  LBytes := TEncoding.UTF8.GetBytes(AText + #10);
  WriteFile(GetStdHandle(STD_OUTPUT_HANDLE), LBytes[0], Length(LBytes), LWritten, nil);
end;

procedure TLegacyStdioEmulator.Answer(AId: TJSONValue; const AResult: string);
begin
  WriteLine(Format('{"jsonrpc":"2.0","id":%s,"result":%s}', [AId.ToJSON, AResult]));
end;

procedure TLegacyStdioEmulator.Refuse(AId: TJSONValue; ACode: Integer; const AMessage: string);
var
  LMessage: TJSONString;
begin
  LMessage := TJSONString.Create(AMessage);
  try
    WriteLine(Format('{"jsonrpc":"2.0","id":%s,"error":{"code":%d,"message":%s}}',
      [AId.ToJSON, ACode, LMessage.ToJSON]));
  finally
    LMessage.Free;
  end;
end;

function TLegacyStdioEmulator.Ask(const AId, AMethod, AParams: string): TJSONObject;
var
  LValue: TJSONValue;
  LLine: string;
begin
  WriteLine(Format('{"jsonrpc":"2.0","id":"%s","method":"%s","params":%s}', [AId, AMethod, AParams]));

  // Whatever else comes in meanwhile is not part of these tests
  while ReadLine(LLine) do
  begin
    LValue := TJSONObject.ParseJSONValue(LLine);
    if (LValue is TJSONObject) and (TJSONObject(LValue).GetValue<string>('id', '') = AId) and
      not Assigned(TJSONObject(LValue).GetValue('method')) then
      Exit(TJSONObject(LValue));
    LValue.Free;
  end;
  Result := nil;
end;

procedure TLegacyStdioEmulator.CallTool(AMessage: TJSONObject);
var
  LName, LText: string;
  LAnswer: TJSONObject;
  LResult: TJSONValue;
begin
  LName := ToolName(AMessage);

  if LName = 'greet' then
    Answer(AMessage.GetValue('id'), TextResult('hello ' +
      AMessage.GetValue<string>('params.arguments.name', '?')))
  else if LName = 'stats' then
    Answer(AMessage.GetValue('id'), TextResult(Format('discover=%d;elicitation=%s;meta=%s',
      [FDiscovers, BoolToStr(FElicitation, True), BoolToStr(FModernMeta, True)])))
  else if LName = 'ask' then
  begin
    LAnswer := Ask('srv-ping', 'ping', '{}');
    try
      if Assigned(LAnswer) and (LAnswer.GetValue('result') is TJSONObject) then
        LText := 'ping=ok'
      else
        LText := 'ping=failed';
    finally
      LAnswer.Free;
    end;

    LAnswer := Ask('srv-elicit', 'elicitation/create',
      '{"message":"Proceed?","requestedSchema":{"type":"object","properties":{"ok":{"type":"boolean"}}}}');
    try
      LResult := nil;
      if Assigned(LAnswer) then
        LResult := LAnswer.GetValue('result');
      if LResult is TJSONObject then
        LText := LText + Format(';action=%s;ok=%s', [TJSONObject(LResult).GetValue<string>('action', ''),
          TJSONObject(LResult).GetValue<string>('content.ok', '')])
      else
        LText := LText + ';elicitation=failed';
    finally
      LAnswer.Free;
    end;

    Answer(AMessage.GetValue('id'), TextResult(LText));
  end
  else if LName = 'roots' then
  begin
    LAnswer := Ask('srv-roots', 'roots/list', '{}');
    try
      if Assigned(LAnswer) and (LAnswer.GetValue('error') is TJSONObject) then
        LText := 'error=' + LAnswer.GetValue<string>('error.code', '')
      else
        LText := 'unexpected';
    finally
      LAnswer.Free;
    end;
    Answer(AMessage.GetValue('id'), TextResult(LText));
  end
  else if LName = 'notify' then
  begin
    WriteLine('{"jsonrpc":"2.0","method":"notifications/tools/list_changed"}');
    Answer(AMessage.GetValue('id'), TextResult('notified'));
  end
  else
    Refuse(AMessage.GetValue('id'), JRPC_INVALID_PARAMS, 'Unknown tool: ' + LName);
end;

procedure TLegacyStdioEmulator.Handle(AMessage: TJSONObject);
var
  LMethod: string;
  LId: TJSONValue;
begin
  LMethod := AMessage.GetValue<string>('method', '');
  LId := AMessage.GetValue('id');

  if HasModernMeta(AMessage) and (LMethod <> 'server/discover') then
    FModernMeta := True;

  if LMethod = 'notifications/initialized' then
  begin
    FInitialized := True;
    Exit;
  end;

  // Notifications and responses ask for nothing
  if not Assigned(LId) or (LMethod = '') then
    Exit;

  if LMethod = 'initialize' then
  begin
    FElicitation := Assigned(AMessage.FindValue('params.capabilities.elicitation'));
    // An older revision than the one asked for: the client must take the server's word
    Answer(LId, '{"protocolVersion":"2025-06-18","capabilities":{"tools":{"listChanged":true}},' +
      '"serverInfo":{"name":"legacy-stdio","version":"0.9"},"instructions":"Be legacy"}');
    Exit;
  end;

  if not FInitialized then
  begin
    if LMethod = 'server/discover' then
      Inc(FDiscovers);
    if not FSilentProbe then
      Refuse(LId, JRPC_METHOD_NOT_FOUND, 'Method not found');
    Exit;
  end;

  if LMethod = 'tools/list' then
    Answer(LId, LEGACY_TOOLS)
  else if LMethod = 'tools/call' then
    CallTool(AMessage)
  else
    Refuse(LId, JRPC_METHOD_NOT_FOUND, 'Method not found');
end;

procedure TLegacyStdioEmulator.Run;
var
  LValue: TJSONValue;
  LLine: string;
begin
  while ReadLine(LLine) do
  begin
    LValue := TJSONObject.ParseJSONValue(LLine);
    try
      if LValue is TJSONObject then
        Handle(TJSONObject(LValue));
    finally
      LValue.Free;
    end;
  end;
end;

procedure RunLegacyStdioServer(ASilentProbe: Boolean);
var
  LEmulator: TLegacyStdioEmulator;
begin
  LEmulator := TLegacyStdioEmulator.Create(ASilentProbe);
  try
    LEmulator.Run;
  finally
    LEmulator.Free;
  end;
end;

{ TLegacyHTTPServer }

constructor TLegacyHTTPServer.Create;
var
  LBinding: TIdSocketHandle;
begin
  inherited Create;
  FLock := TCriticalSection.Create;
  FLog := TStringList.Create;
  FAnswered := TEvent.Create(nil, False, False, '');
  FSlowRelease := TEvent.Create(nil, True, False, '');

  FServer := TIdHTTPServer.Create(nil);
  FServer.OnCommandGet := Command;
  FServer.OnCommandOther := Command;
  LBinding := FServer.Bindings.Add;
  LBinding.IP := '127.0.0.1';
  LBinding.Port := 0;
  FServer.Active := True;
end;

destructor TLegacyHTTPServer.Destroy;
begin
  // A held answer stream is let go, or deactivating would wait for it
  FAnswered.SetEvent;
  FSlowRelease.SetEvent;
  FServer.Active := False;
  FServer.Free;
  FAnswered.Free;
  FSlowRelease.Free;
  FLog.Free;
  FLock.Free;
  inherited;
end;

function TLegacyHTTPServer.URL: string;
begin
  Result := Format('http://127.0.0.1:%d/mcp', [FServer.Bindings[0].Port]);
end;

procedure TLegacyHTTPServer.AddLog(const ALine: string);
begin
  FLock.Enter;
  try
    FLog.Add(ALine);
  finally
    FLock.Leave;
  end;
end;

function TLegacyHTTPServer.Log: TArray<string>;
begin
  FLock.Enter;
  try
    Result := FLog.ToStringArray;
  finally
    FLock.Leave;
  end;
end;

function TLegacyHTTPServer.LastFor(const AMethod: string): string;
var
  LLine: string;
begin
  Result := '';
  for LLine in Log do
    if LLine.StartsWith(AMethod + '|') then
      Result := LLine;
end;

procedure TLegacyHTTPServer.AnswerJSON(AResponseInfo: TIdHTTPResponseInfo; const AId, AResult: string);
begin
  AResponseInfo.ResponseNo := 200;
  AResponseInfo.ContentType := 'application/json';
  AResponseInfo.CharSet := 'utf-8';
  AResponseInfo.ContentText := Format('{"jsonrpc":"2.0","id":%s,"result":%s}', [AId, AResult]);
end;

procedure TLegacyHTTPServer.AnswerAsk(AContext: TIdContext; AResponseInfo: TIdHTTPResponseInfo;
  const AId: string);

  procedure WriteEvent(const AData: string);
  begin
    AContext.Connection.IOHandler.Write('event: message'#10'data: ' + AData + #10#10, IndyTextEncoding_UTF8);
  end;

var
  LAnswer: string;
begin
  AResponseInfo.ResponseNo := 200;
  AResponseInfo.ContentType := 'text/event-stream';
  AResponseInfo.CacheControl := 'no-cache';
  AResponseInfo.CloseConnection := True;
  // No Content-Length: the stream ends when the connection does
  AResponseInfo.ContentLength := -2;
  AResponseInfo.WriteHeader;

  // The question goes out on this stream; the answer comes back with a POST of its own
  WriteEvent('{"jsonrpc":"2.0","id":"srv-elicit","method":"elicitation/create","params":' +
    '{"message":"Proceed?","requestedSchema":{"type":"object","properties":{"ok":{"type":"boolean"}}}}}');

  if FAnswered.WaitFor(10000) = wrSignaled then
  begin
    FLock.Enter;
    try
      LAnswer := FAnswer;
    finally
      FLock.Leave;
    end;
  end
  else
    LAnswer := 'timeout';

  WriteEvent(Format('{"jsonrpc":"2.0","id":%s,"result":%s}', [AId, TextResult('answer=' + LAnswer)]));
end;

procedure TLegacyHTTPServer.AnswerSlow(AContext: TIdContext; AResponseInfo: TIdHTTPResponseInfo;
  const AId: string);
begin
  // An answer stream that stays open, with nothing on it, until the server goes
  AResponseInfo.ResponseNo := 200;
  AResponseInfo.ContentType := 'text/event-stream';
  AResponseInfo.CacheControl := 'no-cache';
  AResponseInfo.CloseConnection := True;
  AResponseInfo.ContentLength := -2;
  AResponseInfo.WriteHeader;

  FSlowRelease.WaitFor(10000);
  AContext.Connection.IOHandler.Write('event: message'#10'data: ' +
    Format('{"jsonrpc":"2.0","id":%s,"result":%s}', [AId, TextResult('slow done')]) + #10#10, IndyTextEncoding_UTF8);
end;

procedure TLegacyHTTPServer.Command(AContext: TIdContext; ARequestInfo: TIdHTTPRequestInfo;
  AResponseInfo: TIdHTTPResponseInfo);
var
  LText: TStringStream;
  LValue: TJSONValue;
  LMessage: TJSONObject;
  LMethod, LSession, LId, LMeta: string;
begin
  LSession := ARequestInfo.RawHeaders.Values['Mcp-Session-Id'];

  if ARequestInfo.Command = 'DELETE' then
  begin
    AddLog('DELETE|' + LSession);
    if (LSession <> '') and (LSession = FSessionId) then
    begin
      FDeleted := LSession;
      AResponseInfo.ResponseNo := 200;
    end
    else
      AResponseInfo.ResponseNo := 404;
    Exit;
  end;

  if ARequestInfo.Command <> 'POST' then
  begin
    AResponseInfo.ResponseNo := 405;
    Exit;
  end;

  LText := TStringStream.Create('', TEncoding.UTF8);
  try
    if Assigned(ARequestInfo.PostStream) then
    begin
      ARequestInfo.PostStream.Position := 0;
      LText.CopyFrom(ARequestInfo.PostStream, 0);
    end;
    LValue := TJSONObject.ParseJSONValue(LText.DataString);
  finally
    LText.Free;
  end;

  try
    if not (LValue is TJSONObject) then
    begin
      AResponseInfo.ResponseNo := 400;
      Exit;
    end;
    LMessage := TJSONObject(LValue);

    LMethod := LMessage.GetValue<string>('method', '');
    LId := '';
    if Assigned(LMessage.GetValue('id')) then
      LId := LMessage.GetValue('id').ToJSON;
    LMeta := BoolToStr(HasModernMeta(LMessage), True);

    AddLog(Format('%s|%s|%s|%s|%s', [IfThen(LMethod = '', 'response', LMethod), LSession,
      ARequestInfo.RawHeaders.Values['MCP-Protocol-Version'], ARequestInfo.RawHeaders.Values['Mcp-Method'],
      LMeta]));

    if LMethod = 'initialize' then
    begin
      FInitializeParams := LMessage.GetValue('params').ToJSON;
      FSessionId := TGUID.NewGuid.ToString.Trim(['{', '}']);
      AResponseInfo.CustomHeaders.AddValue('Mcp-Session-Id', FSessionId);
      AnswerJSON(AResponseInfo, LId, '{"protocolVersion":"2025-11-25","capabilities":{"tools":{}},' +
        '"serverInfo":{"name":"legacy-http","version":"1.0"}}');
      Exit;
    end;

    // What the TypeScript SDK answers a request outside a session
    if (LSession = '') or (LSession <> FSessionId) then
    begin
      AResponseInfo.ResponseNo := 400;
      AResponseInfo.ContentType := 'text/plain';
      AResponseInfo.ContentText := 'Bad Request: No valid session ID provided';
      Exit;
    end;

    // A notification, or the client's answer to a question of the server's
    if LId = '' then
    begin
      AResponseInfo.ResponseNo := 202;
      Exit;
    end;

    if LMethod = '' then
    begin
      FLock.Enter;
      try
        if LMessage.GetValue('result') is TJSONObject then
          FAnswer := TJSONObject(LMessage.GetValue('result')).GetValue<string>('action', '') + ',' +
            TJSONObject(LMessage.GetValue('result')).GetValue<string>('content.ok', '')
        else
          FAnswer := 'error';
      finally
        FLock.Leave;
      end;
      FAnswered.SetEvent;
      AResponseInfo.ResponseNo := 202;
      Exit;
    end;

    if LMethod = 'tools/list' then
      AnswerJSON(AResponseInfo, LId, LEGACY_TOOLS)
    else if (LMethod = 'tools/call') and (ToolName(LMessage) = 'ask') then
      AnswerAsk(AContext, AResponseInfo, LId)
    else if (LMethod = 'tools/call') and (ToolName(LMessage) = 'slow') then
      AnswerSlow(AContext, AResponseInfo, LId)
    else if LMethod = 'tools/call' then
      AnswerJSON(AResponseInfo, LId, TextResult('hello ' + LMessage.GetValue<string>('params.arguments.name', '?')))
    else
      AnswerJSON(AResponseInfo, LId, '{}');
  finally
    LValue.Free;
  end;
end;

{ TMCPLegacyHTTPClientTest }

procedure TMCPLegacyHTTPClientTest.Setup;
begin
  FServer := TLegacyHTTPServer.Create;
end;

procedure TMCPLegacyHTTPClientTest.TearDown;
begin
  FreeAndNil(FClient);
  FreeAndNil(FServer);
end;

function TMCPLegacyHTTPClientTest.NewClient: TMCPClient;
var
  LTransport: TMCPHTTPTransport;
begin
  LTransport := TMCPHTTPTransport.Create(FServer.URL);
  LTransport.Timeout := 15000;
  Result := TMCPClient.Create(LTransport);
end;

procedure TMCPLegacyHTTPClientTest.TestAutoFallsBackToLegacy;
var
  LInit: string;
begin
  FClient := NewClient;
  FClient.Connect;

  Assert.IsTrue(FClient.IsLegacy);
  Assert.AreEqual('2025-11-25', FClient.ProtocolVersion);
  Assert.AreEqual('legacy-http', FClient.ServerInfo.Name);
  Assert.AreEqual('1.0', FClient.ServerInfo.Version);

  // server/discover was refused with 400, then the handshake went through
  Assert.IsTrue(FServer.LastFor('server/discover') <> '', 'discover was not tried first');

  // initialize itself carries no session and no version: it is what assigns them
  LInit := FServer.LastFor('initialize');
  Assert.AreEqual('initialize||||False', LInit);
  Assert.AreEqual(Format('notifications/initialized|%s|2025-11-25||False', [FServer.SessionId]),
    FServer.LastFor('notifications/initialized'));
end;

procedure TMCPLegacyHTTPClientTest.TestForcedLegacySkipsDiscover;
begin
  FClient := NewClient;
  FClient.Protocol := TMCPClientProtocol.Legacy;
  FClient.Connect;

  Assert.IsTrue(FClient.IsLegacy);
  Assert.AreEqual('', FServer.LastFor('server/discover'));
end;

procedure TMCPLegacyHTTPClientTest.TestModernDoesNotFallBack;
begin
  FClient := NewClient;
  FClient.Protocol := TMCPClientProtocol.Modern;

  Assert.WillRaise(
    procedure
    begin
      FClient.Connect;
    end, EMCPHTTPStatusError);

  Assert.IsFalse(FClient.IsLegacy);
  Assert.AreEqual('', FServer.LastFor('initialize'));
end;

procedure TMCPLegacyHTTPClientTest.TestCallCarriesSession;
var
  LArgs: TJSONObject;
  LResult: TCallToolResult;
  LTools: TMCPTools;
begin
  FClient := NewClient;
  FClient.Connect;

  LTools := FClient.ListTools;
  try
    Assert.AreEqual(5, Integer(LTools.Count));
  finally
    LTools.Free;
  end;

  LArgs := TJSONObject.Create;
  try
    LArgs.AddPair('name', 'world');
    LResult := FClient.CallTool('greet', LArgs);
    try
      Assert.AreEqual('hello world', TTextContent(LResult.Content[0]).Text);
    finally
      LResult.Free;
    end;
  finally
    LArgs.Free;
  end;

  // The session and the negotiated version; no Mcp-Method and no 2026 "_meta"
  Assert.AreEqual(Format('tools/call|%s|2025-11-25||False', [FServer.SessionId]), FServer.LastFor('tools/call'));
end;

procedure TMCPLegacyHTTPClientTest.TestServerAsksOnTheAnswerStream;
var
  LCalls: Integer;
  LResult: TCallToolResult;
begin
  LCalls := 0;
  FClient := NewClient;
  // Before Connect: this is where a legacy client declares the capability
  FClient.OnElicitation :=
    function(const ARequest: TElicitRequestParams): TElicitResult
    begin
      Inc(LCalls);
      Assert.AreEqual('Proceed?', ARequest.Message);
      Result := TElicitResult.Create;
      Result.Action := TElicitAction.Accept;
      Result.Content := TJSONObject.ParseJSONValue('{"ok":true}');
    end;
  FClient.Connect;

  Assert.Contains(FServer.InitializeParams, '"elicitation":');

  LResult := FClient.CallTool('ask');
  try
    Assert.AreEqual('answer=accept,true', TTextContent(LResult.Content[0]).Text);
  finally
    LResult.Free;
  end;

  Assert.AreEqual(1, LCalls);
  // The answer went back inside the session
  Assert.AreEqual(Format('response|%s|2025-11-25||False', [FServer.SessionId]), FServer.LastFor('response'));
end;

procedure TMCPLegacyHTTPClientTest.TestExtensionsAreInInitialize;
begin
  FClient := NewClient;
  FClient.AddExtension('com.example/plain', TJSONObject.Create.AddPair('level', 'full'));
  FClient.Connect;

  Assert.Contains(FServer.InitializeParams.Replace('\/', '/'), '"extensions":{"com.example/plain":{"level":"full"}}');
end;

procedure TMCPLegacyHTTPClientTest.TestFreeEndsSession;
var
  LSession: string;
begin
  FClient := NewClient;
  FClient.Connect;
  LSession := FServer.SessionId;
  Assert.IsTrue(LSession <> '');

  FreeAndNil(FClient);

  Assert.AreEqual(LSession, FServer.Deleted);
end;

procedure TMCPLegacyHTTPClientTest.TestReconnectStartsANewSession;
var
  LFirst: string;
begin
  FClient := NewClient;
  FClient.Connect;
  LFirst := FServer.SessionId;

  FClient.Connect;

  // The first session was ended, and the probe ran outside any session again
  Assert.AreEqual(LFirst, FServer.Deleted);
  Assert.AreNotEqual(LFirst, FServer.SessionId);
  Assert.IsTrue(FClient.IsLegacy);
  Assert.AreEqual('server/discover||' + MCP_LATEST_PROTOCOL_VERSION + '|server/discover|True',
    FServer.LastFor('server/discover'));
end;

procedure TMCPLegacyHTTPClientTest.TestListenRefused;
begin
  FClient := NewClient;
  FClient.Connect;

  Assert.WillRaise(
    procedure
    var
      LFilter: TSubscriptionFilter;
    begin
      LFilter := TSubscriptionFilter.Create;
      try
        FClient.Listen(LFilter, nil);
      finally
        LFilter.Free;
      end;
    end, EJRPCClientError);
end;

{ TMCPLegacyStdioClientTest }

procedure TMCPLegacyStdioClientTest.Start(const ASwitch: string; AProtocol: TMCPClientProtocol;
  AInstallHandlers: Boolean);
begin
  FTransport := TMCPStdioTransport.Create(Format('"%s" %s', [ParamStr(0), ASwitch]));
  FClient := TMCPClient.Create(FTransport);
  FClient.CallTimeout := 15000;
  FClient.Protocol := AProtocol;

  if AInstallHandlers then
    FClient.OnElicitation :=
      function(const ARequest: TElicitRequestParams): TElicitResult
      begin
        Result := TElicitResult.Create;
        Result.Action := TElicitAction.Accept;
        Result.Content := TJSONObject.ParseJSONValue('{"ok":true}');
      end;

  FClient.Connect;
end;

procedure TMCPLegacyStdioClientTest.TearDown;
begin
  FreeAndNil(FClient);
  // The connection held the transport's only interface reference
  FTransport := nil;
end;

function TMCPLegacyStdioClientTest.CallText(const AName: string): string;
var
  LResult: TCallToolResult;
begin
  LResult := FClient.CallTool(AName);
  try
    Result := TTextContent(LResult.Content[0]).Text;
  finally
    LResult.Free;
  end;
end;

procedure TMCPLegacyStdioClientTest.TestAutoFallsBackToLegacy;
begin
  Start('--legacy-stdio-server', TMCPClientProtocol.Auto);

  Assert.IsTrue(FClient.IsLegacy);
  // The server's version, not the one asked for
  Assert.AreEqual('2025-06-18', FClient.ProtocolVersion);
  Assert.AreEqual('legacy-stdio', FClient.ServerInfo.Name);
  Assert.AreEqual('Be legacy', FClient.Instructions);
  Assert.StartsWith('discover=1;', CallText('stats'));
end;

procedure TMCPLegacyStdioClientTest.TestForcedLegacySkipsDiscover;
begin
  Start('--legacy-stdio-server', TMCPClientProtocol.Legacy);

  Assert.IsTrue(FClient.IsLegacy);
  Assert.StartsWith('discover=0;', CallText('stats'));
end;

procedure TMCPLegacyStdioClientTest.TestSilentProbeTimesOut;
var
  LStart: TDateTime;
begin
  FTransport := TMCPStdioTransport.Create(Format('"%s" --legacy-stdio-silent', [ParamStr(0)]));
  FClient := TMCPClient.Create(FTransport);
  FClient.CallTimeout := 15000;
  FClient.ProbeTimeout := 1000;

  LStart := Now;
  FClient.Connect;

  Assert.IsTrue(FClient.IsLegacy);
  // The probe gave up after ProbeTimeout, not CallTimeout
  Assert.IsTrue((Now - LStart) * SecsPerDay < 10, 'the probe waited for CallTimeout');
  Assert.StartsWith('discover=1;', CallText('stats'));
end;

procedure TMCPLegacyStdioClientTest.TestCallHasNoModernMeta;
var
  LArgs: TJSONObject;
  LResult: TCallToolResult;
begin
  Start('--legacy-stdio-server', TMCPClientProtocol.Auto);

  LArgs := TJSONObject.Create;
  try
    LArgs.AddPair('name', 'stdio');
    LResult := FClient.CallTool('greet', LArgs);
    try
      Assert.AreEqual('hello stdio', TTextContent(LResult.Content[0]).Text);
    finally
      LResult.Free;
    end;
  finally
    LArgs.Free;
  end;

  Assert.EndsWith(';meta=False', CallText('stats'));
end;

procedure TMCPLegacyStdioClientTest.TestServerRequestsAreAnswered;
begin
  Start('--legacy-stdio-server', TMCPClientProtocol.Auto, True);

  Assert.Contains(CallText('stats'), 'elicitation=True');
  Assert.AreEqual('ping=ok;action=accept;ok=true', CallText('ask'));
end;

procedure TMCPLegacyStdioClientTest.TestServerRequestWithoutHandler;
begin
  Start('--legacy-stdio-server', TMCPClientProtocol.Auto);

  // No OnRoots: the capability was never declared, and the request is refused as unknown
  Assert.AreEqual('error=' + IntToStr(JRPC_METHOD_NOT_FOUND), CallText('roots'));
  Assert.Contains(CallText('stats'), 'elicitation=False');
end;

procedure TMCPLegacyStdioClientTest.TestNotificationsReachTheClient;
var
  LMethod: string;
  LReceived: TEvent;
begin
  LReceived := TEvent.Create(nil, True, False, '');
  try
    Start('--legacy-stdio-server', TMCPClientProtocol.Auto);
    FClient.OnNotification :=
      procedure(const ANotification: TJRPCNotification)
      begin
        LMethod := ANotification.Method;
        LReceived.SetEvent;
      end;

    Assert.AreEqual('notified', CallText('notify'));
    Assert.AreEqual(wrSignaled, LReceived.WaitFor(5000));
    Assert.AreEqual('notifications/tools/list_changed', LMethod);
  finally
    // The handler refers to the event: it goes before the event does
    FreeAndNil(FClient);
    FTransport := nil;
    LReceived.Free;
  end;
end;

{ TMCPLegacyServerClientTest }

procedure TMCPLegacyServerClientTest.Setup;
var
  LBinding: TIdSocketHandle;
begin
  FServer := TMCPIndyServer.CreateMCPServer(nil);
  FServer.MCPServer.Plugin.Configure<IMCPConfig>
    .Server
      .SetName('legacy-server')
      .SetVersion('2.0')
    .BackToMCP
    .Tools
      .RegisterClass(TClientTestTools)
    .BackToMCP
  .ApplyConfig;

  FServer.MCPServer.Plugin.Configure<IMCPLegacyConfig>
    .SetEnabled(True)
    .SetLogWarning(False)
  .ApplyConfig;

  LBinding := FServer.Bindings.Add;
  LBinding.IP := '127.0.0.1';
  LBinding.Port := 0;
  FServer.Active := True;

  FClient := TMCPClient.Create(TMCPHTTPTransport.Create(
    Format('http://127.0.0.1:%d/mcp', [FServer.Bindings[0].Port])));
  FClient.Protocol := TMCPClientProtocol.Legacy;
end;

procedure TMCPLegacyServerClientTest.TearDown;
begin
  FreeAndNil(FClient);
  FServer.Active := False;
  FreeAndNil(FServer);
end;

procedure TMCPLegacyServerClientTest.TestHandshakeAndCall;
var
  LArgs: TJSONObject;
  LResult: TCallToolResult;
begin
  FClient.Connect;

  Assert.IsTrue(FClient.IsLegacy);
  Assert.AreEqual('2025-11-25', FClient.ProtocolVersion);
  Assert.AreEqual('legacy-server', FClient.ServerInfo.Name);

  LArgs := TJSONObject.Create;
  try
    LArgs.AddPair('text', 'from the past');
    LResult := FClient.CallTool('clienttest_echo_arg', LArgs);
    try

      Assert.AreEqual('from the past', TTextContent(LResult.Content[0]).Text);
    finally
      LResult.Free;
    end;
  finally
    LArgs.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TMCPLegacyHTTPClientTest);
  TDUnitX.RegisterTestFixture(TMCPLegacyStdioClientTest);
  TDUnitX.RegisterTestFixture(TMCPLegacyServerClientTest);

end.
