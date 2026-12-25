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
///   TMCPClient.Cancel from another thread: over stdio (the server is told), over 2026 HTTP (the
///   stream is closed) and over a legacy HTTP session (closed, and the server is told). Then a
///   Cancel that lands between two requests of one operation: pages, rounds, the handshake.
/// </summary>
unit MCPConnect.Tests.Client.Cancel;

interface

uses
  System.SysUtils, System.Classes, System.SyncObjs,

  DUnitX.TestFramework,

  JRPC.Client,
  JRPC.Connection,

  MCPConnect.Client,
  MCPConnect.Client.Transport.HTTP,
  MCPConnect.Client.Transport.Stdio,
  MCPConnect.MCP.Types.Tools;

type
  /// <summary>
  ///   Runs one call on a thread of its own and keeps the class of what it raised.
  /// </summary>
  TBackgroundCall = class(TThread)
  private
    FProc: TProc;
    FErrorClass: string;
    FErrorMessage: string;
  protected
    procedure Execute; override;
  public
    constructor Create(const AProc: TProc);

    /// <summary>
    ///   True when the call ended within ATimeout ms.
    /// </summary>
    function Ended(ATimeout: Cardinal): Boolean;

    property ErrorClass: string read FErrorClass;
    property ErrorMessage: string read FErrorMessage;
  end;

  /// <summary>
  ///   A server that reads everything and never answers. Keeps what the client sent.
  /// </summary>
  TSilentTransport = class(TInterfacedObject, IJRPCMessageTransport)
  private
    FLock: TCriticalSection;
    FClosed: TEvent;
    FSent: string;
    FOnSend: TProc;
  public
    constructor Create;
    destructor Destroy; override;

    function Receive(out AText: string): Boolean;
    procedure Send(const AText: string);
    procedure Close;

    /// <summary>
    ///   True when a message for AMethod was sent.
    /// </summary>
    function WasSent(const AMethod: string): Boolean;

    /// <summary>
    ///   Runs once, inside the next Send: before the client knows the request has left.
    /// </summary>
    property OnSend: TProc read FOnSend write FOnSend;
  end;

  /// <summary>
  ///   An in-memory server for requests sent one at a time: it answers with the results of a script, in
  ///   order, and can run something at the very end of an answer.
  /// </summary>
  TScriptedTransport = class(TInterfacedObject, IJRPCClientTransport, IJRPCStreamingTransport, IMCPToolHeadersTransport)
  private
    FResults: TArray<string>;
    FSent: TArray<string>;
    FAnswered: Integer;
    FToolHeadersKnown: Boolean;
    FOnAnswered: TProc;
  public
    constructor Create(const AResults: TArray<string>);

    function SendAndReceive(const ARequest: string): string;
    procedure Send(const ARequest: string);
    procedure SendAndReceiveFrames(const ARequest: string; const AOnFrame: TJRPCFrameProc);
    procedure UpdateToolHeaders(ATools: TMCPTools);
    function ToolHeadersKnown: Boolean;

    /// <summary>
    ///   The methods sent so far, separated by commas.
    /// </summary>
    function Methods: string;

    /// <summary>
    ///   False makes the first tools/call list the tools before it.
    /// </summary>
    property HeadersKnown: Boolean read FToolHeadersKnown write FToolHeadersKnown;

    /// <summary>
    ///   Runs once, when the next answer has arrived but its request has not returned yet.
    /// </summary>
    property OnAnswered: TProc read FOnAnswered write FOnAnswered;
  end;

  [TestFixture]
  TMCPClientCancelTest = class
  private
    function WaitUntil(const ACondition: TFunc<Boolean>; ATimeout: Cardinal): Boolean;
    function ToolText(AClient: TMCPClient; const AName: string): string;
    procedure CancelWhenRunning(AClient: TMCPClient; ACall: TBackgroundCall);
    function LegacyClient(out ASilent: TSilentTransport): TMCPClient;
    procedure CheckOnlyInitialize(ASilent: TSilentTransport);
  public
    [Test]
    procedure TestStdioCancelReachesTheServer;
    [Test]
    procedure TestStdioCancelWithNothingRunning;
    [Test]
    procedure TestCancelDuringAutoProbeStopsConnect;
    [Test]
    procedure TestHttpCancelClosesTheStream;
    [Test]
    procedure TestHttpCancelTypedCall;
    [Test]
    procedure TestLegacyHttpCancelTellsTheSession;
    [Test]
    procedure TestStdioCancelWhileSending;
    [Test]
    procedure TestStdioCancelOfInitializeIsNotSent;
    [Test]
    procedure TestStdioCancelWhileSendingInitialize;
    [Test]
    procedure TestStdioTimeoutOfInitializeIsNotSent;
  end;

  /// <summary>
  ///   Cancel between two requests of the same operation.
  /// </summary>
  [TestFixture]
  TMCPClientCancelOperationTest = class
  private
    FTransport: TScriptedTransport;
    FClient: TMCPClient;
    procedure Start(const AResults: TArray<string>);
    procedure CancelAfterAnswer;
    procedure CheckCancelled(const AOperation: TTestLocalMethod; const AMethods: string);
  public
    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestListTools;
    [Test]
    procedure TestListResources;
    [Test]
    procedure TestListResourceTemplates;
    [Test]
    procedure TestListPrompts;
    [Test]
    procedure TestLastPageIsReturned;
    [Test]
    procedure TestNextOperationIsNotAffected;
    [Test]
    procedure TestHandlerStopsTheNextRound;
    [Test]
    procedure TestHandlerStopsTheNextQuestion;
    [Test]
    procedure TestCallStartedInACancelledHandler;
    [Test]
    procedure TestToolListingBeforeTheCall;
    [Test]
    procedure TestLegacyHandshake;
  end;

implementation

uses
  Winapi.Windows, System.JSON,

  JRPC.Core,

  MCPConnect.MCP.Types.Base,
  MCPConnect.Tests.Client,
  MCPConnect.Tests.Client.Legacy;

{ TBackgroundCall }

constructor TBackgroundCall.Create(const AProc: TProc);
begin
  inherited Create(True);
  FreeOnTerminate := False;
  FProc := AProc;
end;

procedure TBackgroundCall.Execute;
begin
  try
    FProc();
  except
    on E: Exception do
    begin
      FErrorClass := E.ClassName;
      FErrorMessage := E.Message;
    end;
  end;
end;

function TBackgroundCall.Ended(ATimeout: Cardinal): Boolean;
begin
  Result := WaitForSingleObject(Handle, ATimeout) = WAIT_OBJECT_0;
end;

{ TSilentTransport }

constructor TSilentTransport.Create;
begin
  inherited Create;
  FLock := TCriticalSection.Create;
  FClosed := TEvent.Create(nil, True, False, '');
end;

destructor TSilentTransport.Destroy;
begin
  FClosed.Free;
  FLock.Free;
  inherited;
end;

function TSilentTransport.Receive(out AText: string): Boolean;
begin
  AText := '';
  FClosed.WaitFor(INFINITE);
  Result := False;
end;

procedure TSilentTransport.Send(const AText: string);
var
  LOnSend: TProc;
begin
  FLock.Enter;
  try
    FSent := FSent + AText + sLineBreak;
    LOnSend := FOnSend;
    FOnSend := nil;
  finally
    FLock.Leave;
  end;

  if Assigned(LOnSend) then
    LOnSend();
end;

procedure TSilentTransport.Close;
begin
  FClosed.SetEvent;
end;

function TSilentTransport.WasSent(const AMethod: string): Boolean;
begin
  FLock.Enter;
  try
    Result := FSent.Replace('\/', '/').Contains('"' + AMethod + '"');
  finally
    FLock.Leave;
  end;
end;

{ TScriptedTransport }

constructor TScriptedTransport.Create(const AResults: TArray<string>);
begin
  inherited Create;
  FResults := AResults;
  FToolHeadersKnown := True;
end;

function TScriptedTransport.SendAndReceive(const ARequest: string): string;
var
  LRequest: TJSONValue;
begin
  Send(ARequest);
  if FAnswered >= Length(FResults) then
    raise EJRPCClientError.Create('A request the script has no answer for: ' + ARequest);

  LRequest := TJSONObject.ParseJSONValue(ARequest);
  try
    Result := Format('{"jsonrpc":"2.0","id":%s,"result":%s}',
      [(LRequest as TJSONObject).GetValue('id').ToJSON, FResults[FAnswered]]);
  finally
    LRequest.Free;
  end;
  Inc(FAnswered);
end;

procedure TScriptedTransport.Send(const ARequest: string);
var
  LRequest: TJSONValue;
begin
  LRequest := TJSONObject.ParseJSONValue(ARequest);
  try
    FSent := FSent + [LRequest.GetValue<string>('method')];
  finally
    LRequest.Free;
  end;
end;

procedure TScriptedTransport.SendAndReceiveFrames(const ARequest: string; const AOnFrame: TJRPCFrameProc);
var
  LOnAnswered: TProc;
begin
  AOnFrame(SendAndReceive(ARequest));

  LOnAnswered := FOnAnswered;
  FOnAnswered := nil;
  if Assigned(LOnAnswered) then
    LOnAnswered();
end;

procedure TScriptedTransport.UpdateToolHeaders(ATools: TMCPTools);
begin
  FToolHeadersKnown := True;
end;

function TScriptedTransport.ToolHeadersKnown: Boolean;
begin
  Result := FToolHeadersKnown;
end;

function TScriptedTransport.Methods: string;
begin
  Result := string.Join(',', FSent);
end;

{ TMCPClientCancelTest }

function TMCPClientCancelTest.WaitUntil(const ACondition: TFunc<Boolean>; ATimeout: Cardinal): Boolean;
var
  LStart: Cardinal;
begin
  LStart := GetTickCount;
  repeat
    if ACondition() then
      Exit(True);
    Sleep(50);
  until GetTickCount - LStart > ATimeout;
  Result := False;
end;

function TMCPClientCancelTest.ToolText(AClient: TMCPClient; const AName: string): string;
var
  LResult: TCallToolResult;
begin
  LResult := AClient.CallTool(AName);
  try
    Result := (LResult.Content[0] as TTextContent).Text;
  finally
    LResult.Free;
  end;
end;

procedure TMCPClientCancelTest.CancelWhenRunning(AClient: TMCPClient; ACall: TBackgroundCall);
begin
  ACall.Start;
  // Long enough for the request to have left; the server holds the answer for seconds
  Sleep(500);
  Assert.IsFalse(ACall.Ended(0), 'the call ended before Cancel: ' + ACall.ErrorMessage);

  AClient.Cancel;

  Assert.IsTrue(ACall.Ended(5000), 'Cancel did not stop the call');
  Assert.AreEqual(EMCPClientCancelledError.ClassName, ACall.ErrorClass, ACall.ErrorMessage);
end;

procedure TMCPClientCancelTest.TestStdioCancelReachesTheServer;
var
  LTransport: TMCPStdioTransport;
  LClient: TMCPClient;
  LCall: TBackgroundCall;
begin
  LTransport := TMCPStdioTransport.Create(Format('"%s" --stdio-server', [ParamStr(0)]));
  LClient := TMCPClient.Create(LTransport);
  try
    LClient.CallTimeout := 15000;
    LClient.Connect;

    LCall := TBackgroundCall.Create(
      procedure
      begin
        LClient.CallTool('stdiotest_slow').Free;
      end);
    try
      CancelWhenRunning(LClient, LCall);
    finally
      LCall.Free;
    end;

    // The connection multiplexes: the client is still usable, and the tool saw the cancel
    Assert.IsTrue(WaitUntil(
      function: Boolean
      begin
        Result := ToolText(LClient, 'stdiotest_slow_state') = 'cancelled';
      end, 5000), 'the server did not hear about the cancel');
  finally
    LClient.Free;
  end;
end;

procedure TMCPClientCancelTest.TestStdioCancelWithNothingRunning;
var
  LTransport: TMCPStdioTransport;
  LClient: TMCPClient;
begin
  LTransport := TMCPStdioTransport.Create(Format('"%s" --stdio-server', [ParamStr(0)]));
  LClient := TMCPClient.Create(LTransport);
  try
    LClient.CallTimeout := 15000;
    LClient.Connect;

    LClient.Cancel;

    // An earlier Cancel does not touch a call that starts after it
    Assert.AreEqual('echo', ToolText(LClient, 'clienttest_echo'));
  finally
    LClient.Free;
  end;
end;

procedure TMCPClientCancelTest.TestCancelDuringAutoProbeStopsConnect;
var
  LSilent: TSilentTransport;
  LTransport: IJRPCMessageTransport;
  LClient: TMCPClient;
  LCall: TBackgroundCall;
begin
  LSilent := TSilentTransport.Create;
  LTransport := LSilent;
  LClient := TMCPClient.Create(LTransport);
  try
    LClient.Protocol := TMCPClientProtocol.Auto;
    // Ends the handshake of a Connect that goes on after the cancel, so the test fails, not hangs
    LClient.CallTimeout := 8000;

    LCall := TBackgroundCall.Create(
      procedure
      begin
        LClient.Connect;
      end);
    try
      CancelWhenRunning(LClient, LCall);
    finally
      LCall.Free;
    end;

    Assert.IsTrue(LSilent.WasSent('server/discover'), 'the probe was not sent');
    // A cancelled probe says nothing about the server: it is no reason to try the older handshake
    Assert.IsFalse(LSilent.WasSent('initialize'), 'Connect went on to initialize after the cancel');
  finally
    LClient.Free;
  end;
end;

procedure TMCPClientCancelTest.TestHttpCancelClosesTheStream;
var
  LServer: TFixedAnswerServer;
  LClient: TMCPClient;
  LCall: TBackgroundCall;
begin
  // A stream that stays open with nothing on it for half a minute
  LServer := TFixedAnswerServer.Create(200, 'text/event-stream', '', 30000);
  try
    LClient := TMCPClient.Create(TMCPHTTPTransport.Create(LServer.URL, '', 0));
    try
      LCall := TBackgroundCall.Create(
        procedure
        var
          LParams: TRequestMetaParams;
        begin
          LParams := TRequestMetaParams.Create;
          try
            LClient.Call('tools/list', LParams).Free;
          finally
            LParams.Free;
          end;
        end);
      try
        CancelWhenRunning(LClient, LCall);
      finally
        LCall.Free;
      end;
    finally
      LClient.Free;
    end;
  finally
    LServer.Free;
  end;
end;

procedure TMCPClientCancelTest.TestHttpCancelTypedCall;
var
  LServer: TFixedAnswerServer;
  LClient: TMCPClient;
  LCall: TBackgroundCall;
begin
  LServer := TFixedAnswerServer.Create(200, 'text/event-stream', '', 30000);
  try
    LClient := TMCPClient.Create(TMCPHTTPTransport.Create(LServer.URL, '', 0));
    try
      // CallTool goes through ExecuteAs<T>, the other way a call leaves over HTTP
      LCall := TBackgroundCall.Create(
        procedure
        begin
          LClient.CallTool('anything').Free;
        end);
      try
        CancelWhenRunning(LClient, LCall);
      finally
        LCall.Free;
      end;
    finally
      LClient.Free;
    end;
  finally
    LServer.Free;
  end;
end;

procedure TMCPClientCancelTest.TestLegacyHttpCancelTellsTheSession;
var
  LServer: TLegacyHTTPServer;
  LClient: TMCPClient;
  LCall: TBackgroundCall;
begin
  LServer := TLegacyHTTPServer.Create;
  try
    LClient := TMCPClient.Create(TMCPHTTPTransport.Create(LServer.URL, '', 0));
    try
      LClient.Protocol := TMCPClientProtocol.Legacy;
      LClient.Connect;

      LCall := TBackgroundCall.Create(
        procedure
        begin
          LClient.CallTool('slow').Free;
        end);
      try
        CancelWhenRunning(LClient, LCall);
      finally
        LCall.Free;
      end;

      // Sent from a thread of its own, inside the session
      Assert.IsTrue(WaitUntil(
        function: Boolean
        begin
          Result := LServer.LastFor('notifications/cancelled') <> '';
        end, 3000), 'no notifications/cancelled reached the server');
      Assert.StartsWith(Format('notifications/cancelled|%s|', [LServer.SessionId]),
        LServer.LastFor('notifications/cancelled'));
    finally
      LClient.Free;
    end;
  finally
    LServer.Free;
  end;
end;

procedure TMCPClientCancelTest.TestStdioCancelWhileSending;
var
  LSilent: TSilentTransport;
  LTransport: IJRPCMessageTransport;
  LClient: TMCPClient;
begin
  LSilent := TSilentTransport.Create;
  LTransport := LSilent;
  LClient := TMCPClient.Create(LTransport);
  try
    // A cancel that is missed ends here, with an error of another class
    LClient.CallTimeout := 3000;
    LSilent.OnSend :=
      procedure
      begin
        LClient.Cancel;
      end;

    Assert.WillRaise(
      procedure
      begin
        LClient.CallTool('anything').Free;
      end, EMCPClientCancelledError);

    Assert.IsTrue(LSilent.WasSent('notifications/cancelled'), 'the server was not told');
  finally
    LClient.Free;
  end;
end;

function TMCPClientCancelTest.LegacyClient(out ASilent: TSilentTransport): TMCPClient;
var
  LTransport: IJRPCMessageTransport;
begin
  ASilent := TSilentTransport.Create;
  LTransport := ASilent;
  Result := TMCPClient.Create(LTransport);
  Result.Protocol := TMCPClientProtocol.Legacy;
  // A cancel that is missed ends here, with an error of another class
  Result.CallTimeout := 8000;
end;

procedure TMCPClientCancelTest.CheckOnlyInitialize(ASilent: TSilentTransport);
begin
  Assert.IsTrue(ASilent.WasSent('initialize'), 'initialize was not sent');
  Assert.IsFalse(ASilent.WasSent('notifications/cancelled'), 'initialize must not be cancelled');
end;

procedure TMCPClientCancelTest.TestStdioCancelOfInitializeIsNotSent;
var
  LSilent: TSilentTransport;
  LClient: TMCPClient;
  LCall: TBackgroundCall;
begin
  LClient := LegacyClient(LSilent);
  try
    LCall := TBackgroundCall.Create(
      procedure
      begin
        LClient.Connect;
      end);
    try
      CancelWhenRunning(LClient, LCall);
    finally
      LCall.Free;
    end;
    CheckOnlyInitialize(LSilent);
  finally
    LClient.Free;
  end;
end;

procedure TMCPClientCancelTest.TestStdioCancelWhileSendingInitialize;
var
  LSilent: TSilentTransport;
  LClient: TMCPClient;
begin
  LClient := LegacyClient(LSilent);
  try
    LSilent.OnSend :=
      procedure
      begin
        LClient.Cancel;
      end;

    Assert.WillRaise(
      procedure
      begin
        LClient.Connect;
      end, EMCPClientCancelledError);
    CheckOnlyInitialize(LSilent);
  finally
    LClient.Free;
  end;
end;

procedure TMCPClientCancelTest.TestStdioTimeoutOfInitializeIsNotSent;
var
  LSilent: TSilentTransport;
  LClient: TMCPClient;
begin
  LClient := LegacyClient(LSilent);
  try
    LClient.CallTimeout := 200;
    Assert.WillRaise(
      procedure
      begin
        LClient.Connect;
      end, EJRPCClientError);
    CheckOnlyInitialize(LSilent);
  finally
    LClient.Free;
  end;
end;

{ TMCPClientCancelOperationTest }

const
  ASK_ONE = '{"resultType":"input_required","requestState":"s1","inputRequests":{' +
    '"a":{"method":"elicitation/create","params":{"mode":"form","message":"A?",' +
    '"requestedSchema":{"type":"object","properties":{}}}}}}';
  ASK_TWO = '{"resultType":"input_required","requestState":"s1","inputRequests":{' +
    '"a":{"method":"elicitation/create","params":{"mode":"form","message":"A?",' +
    '"requestedSchema":{"type":"object","properties":{}}}},' +
    '"b":{"method":"elicitation/create","params":{"mode":"form","message":"B?",' +
    '"requestedSchema":{"type":"object","properties":{}}}}}}';
  TOOL_DONE = '{"resultType":"complete","content":[{"type":"text","text":"done"}]}';

procedure TMCPClientCancelOperationTest.Start(const AResults: TArray<string>);
var
  LTransport: IJRPCStreamingTransport;
begin
  FTransport := TScriptedTransport.Create(AResults);
  LTransport := FTransport;
  FClient := TMCPClient.Create(LTransport);
end;

procedure TMCPClientCancelOperationTest.TearDown;
begin
  // The transport goes with the client
  FreeAndNil(FClient);
end;

procedure TMCPClientCancelOperationTest.CancelAfterAnswer;
begin
  FTransport.OnAnswered :=
    procedure
    begin
      FClient.Cancel;
    end;
end;

procedure TMCPClientCancelOperationTest.CheckCancelled(const AOperation: TTestLocalMethod; const AMethods: string);
begin
  Assert.WillRaise(AOperation, EMCPClientCancelledError);
  Assert.AreEqual(AMethods, FTransport.Methods);
end;

procedure TMCPClientCancelOperationTest.TestListTools;
begin
  Start(['{"tools":[],"nextCursor":"2"}', '{"tools":[]}']);
  CancelAfterAnswer;
  CheckCancelled(
    procedure
    begin
      FClient.ListTools.Free;
    end, 'tools/list');
end;

procedure TMCPClientCancelOperationTest.TestListResources;
begin
  Start(['{"resources":[],"nextCursor":"2"}', '{"resources":[]}']);
  CancelAfterAnswer;
  CheckCancelled(
    procedure
    begin
      FClient.ListResources.Free;
    end, 'resources/list');
end;

procedure TMCPClientCancelOperationTest.TestListResourceTemplates;
begin
  Start(['{"resourceTemplates":[],"nextCursor":"2"}', '{"resourceTemplates":[]}']);
  CancelAfterAnswer;
  CheckCancelled(
    procedure
    begin
      FClient.ListResourceTemplates.Free;
    end, 'resources/templates/list');
end;

procedure TMCPClientCancelOperationTest.TestListPrompts;
begin
  Start(['{"prompts":[],"nextCursor":"2"}', '{"prompts":[]}']);
  CancelAfterAnswer;
  CheckCancelled(
    procedure
    begin
      FClient.ListPrompts.Free;
    end, 'prompts/list');
end;

procedure TMCPClientCancelOperationTest.TestLastPageIsReturned;
var
  LTools: TMCPTools;
begin
  // Nothing is left to stop: the answer is here
  Start(['{"tools":[]}']);
  CancelAfterAnswer;
  LTools := FClient.ListTools;
  try
    Assert.IsNotNull(LTools);
  finally
    LTools.Free;
  end;
end;

procedure TMCPClientCancelOperationTest.TestNextOperationIsNotAffected;
begin
  Start(['{"tools":[],"nextCursor":"2"}', '{"tools":[],"nextCursor":"2"}', '{"tools":[]}']);
  CancelAfterAnswer;
  CheckCancelled(
    procedure
    begin
      FClient.ListTools.Free;
    end, 'tools/list');

  FClient.ListTools.Free;
  Assert.AreEqual('tools/list,tools/list,tools/list', FTransport.Methods);
end;

procedure TMCPClientCancelOperationTest.TestHandlerStopsTheNextRound;
begin
  Start([ASK_ONE, TOOL_DONE]);
  FClient.OnElicitation :=
    function(const ARequest: TElicitRequestParams): TElicitResult
    begin
      FClient.Cancel;
      Result := TElicitResult.Create;
      Result.Action := TElicitAction.Decline;
    end;

  CheckCancelled(
    procedure
    begin
      FClient.CallTool('anything').Free;
    end, 'tools/call');
end;

procedure TMCPClientCancelOperationTest.TestHandlerStopsTheNextQuestion;
var
  LAsked: Integer;
begin
  LAsked := 0;
  Start([ASK_TWO, TOOL_DONE]);
  FClient.OnElicitation :=
    function(const ARequest: TElicitRequestParams): TElicitResult
    begin
      Inc(LAsked);
      FClient.Cancel;
      Result := TElicitResult.Create;
      Result.Action := TElicitAction.Decline;
    end;

  CheckCancelled(
    procedure
    begin
      FClient.CallTool('anything').Free;
    end, 'tools/call');
  Assert.AreEqual(1, LAsked);
end;

procedure TMCPClientCancelOperationTest.TestCallStartedInACancelledHandler;
begin
  // A call the handler makes after the cancel is an operation of its own: it runs, the outer one stops
  Start([ASK_ONE, '{"tools":[]}', TOOL_DONE]);
  FClient.OnElicitation :=
    function(const ARequest: TElicitRequestParams): TElicitResult
    begin
      FClient.Cancel;
      FClient.ListTools.Free;
      Result := TElicitResult.Create;
      Result.Action := TElicitAction.Decline;
    end;

  CheckCancelled(
    procedure
    begin
      FClient.CallTool('anything').Free;
    end, 'tools/call,tools/list');
end;

procedure TMCPClientCancelOperationTest.TestToolListingBeforeTheCall;
begin
  Start(['{"tools":[]}', TOOL_DONE]);
  FTransport.HeadersKnown := False;
  CancelAfterAnswer;
  CheckCancelled(
    procedure
    begin
      FClient.CallTool('anything').Free;
    end, 'tools/list');
end;

procedure TMCPClientCancelOperationTest.TestLegacyHandshake;
begin
  Start(['{"protocolVersion":"2025-11-25","capabilities":{},"serverInfo":{"name":"s","version":"1"}}']);
  FClient.Protocol := TMCPClientProtocol.Legacy;
  CancelAfterAnswer;
  CheckCancelled(
    procedure
    begin
      FClient.Connect;
    end, 'initialize');
  Assert.IsFalse(FClient.IsLegacy, 'the cancelled handshake left a session behind');

  // A notification would come from a thread of its own, maybe later than the check above
  Sleep(200);
  Assert.AreEqual('initialize', FTransport.Methods, 'initialize must not be cancelled');
end;

initialization
  TDUnitX.RegisterTestFixture(TMCPClientCancelTest);
  TDUnitX.RegisterTestFixture(TMCPClientCancelOperationTest);

end.
