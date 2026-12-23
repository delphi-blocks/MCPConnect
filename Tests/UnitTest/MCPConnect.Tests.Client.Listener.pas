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
///   TMCPClient.CallTool with a listener: which call a progress or a log message is told to, over a
///   connection (one stream for every call) and over a streaming transport (one stream each), and what
///   is left to OnNotification.
/// </summary>
unit MCPConnect.Tests.Client.Listener;

interface

uses
  System.SysUtils, System.Classes, System.SyncObjs, System.JSON, System.Generics.Collections,

  DUnitX.TestFramework,

  JRPC.Client,
  JRPC.Connection,

  MCPConnect.Client;

type
  /// <summary>
  ///   What a test server sends back for a request, message by message.
  /// </summary>
  TTestResponder = reference to function(const ARequest: TJSONObject): TArray<string>;

  /// <summary>
  ///   An in-memory server behind one stream, as stdio is.
  /// </summary>
  TTestMessageTransport = class(TInterfacedObject, IJRPCMessageTransport)
  private
    FResponder: TTestResponder;
    FQueue: TQueue<string>;
    FLock: TCriticalSection;
    FReady: TSemaphore;
    FClosed: Boolean;
  public
    constructor Create(const AResponder: TTestResponder);
    destructor Destroy; override;

    function Receive(out AText: string): Boolean;
    procedure Send(const AText: string);
    procedure Close;

    /// <summary>
    ///   Sends AText to the client.
    /// </summary>
    procedure Push(const AText: string);
  end;

  /// <summary>
  ///   An in-memory server that answers each request on a stream of its own, as HTTP does.
  /// </summary>
  TTestStreamTransport = class(TInterfacedObject, IJRPCClientTransport, IJRPCStreamingTransport)
  private
    FResponder: TTestResponder;
  public
    constructor Create(const AResponder: TTestResponder);

    function SendAndReceive(const ARequest: string): string;
    procedure Send(const ARequest: string);
    procedure SendAndReceiveFrames(const ARequest: string; const AOnFrame: TJRPCFrameProc);
  end;

  [TestFixture]
  TMCPClientListenerTest = class
  private
    FClient: TMCPClient;
    FConnection: TTestMessageTransport;
    FLock: TCriticalSection;

    /// <summary>
    ///   What the listeners were told, "name:what" each.
    /// </summary>
    FHeard: TStringList;

    /// <summary>
    ///   The methods that reached OnNotification.
    /// </summary>
    FUnheard: TStringList;

    procedure Add(AList: TStringList; const AText: string);
    procedure Watch;
    procedure StartConnection(const AResponder: TTestResponder);
    procedure StartStream(const AResponder: TTestResponder);
    function Listener(const AName: string): TMCPCallListener;
    procedure CallTool(const AName: string; const AListener: TMCPCallListener);
    procedure TwoCallsAtOnce(AHeld, AHolding: TEvent);
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestConnectionTellsTheListener;
    [Test]
    procedure TestStreamTellsTheListener;
    [Test]
    procedure TestTypedParams;
    [Test]
    procedure TestOtherTokenIsNotForTheListener;
    [Test]
    procedure TestLateProgressIsNotForTheNextCall;
    [Test]
    procedure TestInvalidParamsAreNotForTheListener;
    [Test]
    procedure TestNothingAskedWithoutOnProgress;
    [Test]
    procedure TestCallerTokenIsPutBack;
    [Test]
    procedure TestCallerTokenIsPutBackOnFailure;
    [Test]
    procedure TestConnectionTwoCallsAtOnce;
    [Test]
    procedure TestStreamTwoCallsAtOnce;
    [Test]
    procedure TestLegacyServerIsAskedForProgress;
  end;

implementation

uses
  JRPC.Core,

  MCPConnect.MCP.Types.Base,
  MCPConnect.MCP.Types.Tools,
  MCPConnect.MCP.Types.Notifications;

const
  TIMEOUT = 5000;

function Reply(const ARequest: TJSONObject; const AResult: string = '{"resultType":"complete","content":[]}'): string;
begin
  Result := Format('{"jsonrpc":"2.0","id":%s,"result":%s}', [ARequest.GetValue('id').ToJSON, AResult]);
end;

function TokenOf(const ARequest: TJSONObject): string;
var
  LToken: TJSONValue;
begin
  LToken := ARequest.FindValue('params._meta.progressToken');
  if Assigned(LToken) then
    Result := LToken.ToJSON
  else
    Result := '';
end;

function Progress(const AToken: string; AProgress: Integer): string;
begin
  Result := Format('{"jsonrpc":"2.0","method":"notifications/progress","params":{"progressToken":%s,"progress":%d}}',
    [AToken, AProgress]);
end;

function LogMessage(const AText: string): string;
begin
  Result := Format('{"jsonrpc":"2.0","method":"notifications/message","params":{"level":"info","data":"%s"}}', [AText]);
end;

function ToolOf(const ARequest: TJSONObject): string;
begin
  Result := ARequest.GetValue<string>('params.name');
end;

{ TTestMessageTransport }

constructor TTestMessageTransport.Create(const AResponder: TTestResponder);
begin
  inherited Create;
  FResponder := AResponder;
  FQueue := TQueue<string>.Create;
  FLock := TCriticalSection.Create;
  FReady := TSemaphore.Create(nil, 0, MaxInt, '');
end;

destructor TTestMessageTransport.Destroy;
begin
  FReady.Free;
  FLock.Free;
  FQueue.Free;
  inherited;
end;

function TTestMessageTransport.Receive(out AText: string): Boolean;
begin
  AText := '';
  FReady.Acquire;
  FLock.Enter;
  try
    Result := not FClosed;
    if Result then
      AText := FQueue.Dequeue;
  finally
    FLock.Leave;
  end;
end;

procedure TTestMessageTransport.Push(const AText: string);
begin
  FLock.Enter;
  try
    FQueue.Enqueue(AText);
  finally
    FLock.Leave;
  end;
  FReady.Release;
end;

procedure TTestMessageTransport.Send(const AText: string);
var
  LRequest: TJSONObject;
  LText: string;
begin
  LRequest := TJSONObject.ParseJSONValue(AText) as TJSONObject;
  try
    if Assigned(LRequest.GetValue('id')) then
      for LText in FResponder(LRequest) do
        Push(LText);
  finally
    LRequest.Free;
  end;
end;

procedure TTestMessageTransport.Close;
begin
  FLock.Enter;
  try
    FClosed := True;
  finally
    FLock.Leave;
  end;
  FReady.Release;
end;

{ TTestStreamTransport }

constructor TTestStreamTransport.Create(const AResponder: TTestResponder);
begin
  inherited Create;
  FResponder := AResponder;
end;

function TTestStreamTransport.SendAndReceive(const ARequest: string): string;
begin
  raise ENotSupportedException.Create('Only frames');
end;

procedure TTestStreamTransport.Send(const ARequest: string);
begin
  // A notification: nothing to answer
end;

procedure TTestStreamTransport.SendAndReceiveFrames(const ARequest: string; const AOnFrame: TJRPCFrameProc);
var
  LRequest: TJSONObject;
  LText: string;
begin
  LRequest := TJSONObject.ParseJSONValue(ARequest) as TJSONObject;
  try
    for LText in FResponder(LRequest) do
      if not AOnFrame(LText) then
        Break;
  finally
    LRequest.Free;
  end;
end;

{ TMCPClientListenerTest }

procedure TMCPClientListenerTest.Setup;
begin
  FLock := TCriticalSection.Create;
  FHeard := TStringList.Create;
  FUnheard := TStringList.Create;
end;

procedure TMCPClientListenerTest.TearDown;
begin
  FreeAndNil(FClient);
  FConnection := nil;
  FUnheard.Free;
  FHeard.Free;
  FLock.Free;
end;

procedure TMCPClientListenerTest.Add(AList: TStringList; const AText: string);
begin
  FLock.Enter;
  try
    AList.Add(AText);
  finally
    FLock.Leave;
  end;
end;

procedure TMCPClientListenerTest.Watch;
begin
  FClient.CallTimeout := TIMEOUT;
  FClient.OnNotification :=
    procedure(const ANotification: TJRPCNotification)
    begin
      Add(FUnheard, ANotification.Method);
    end;
end;

procedure TMCPClientListenerTest.StartConnection(const AResponder: TTestResponder);
var
  LTransport: IJRPCMessageTransport;
begin
  FConnection := TTestMessageTransport.Create(AResponder);
  LTransport := FConnection;
  FClient := TMCPClient.Create(LTransport);
  Watch;
end;

procedure TMCPClientListenerTest.StartStream(const AResponder: TTestResponder);
var
  LTransport: IJRPCStreamingTransport;
begin
  LTransport := TTestStreamTransport.Create(AResponder);
  FClient := TMCPClient.Create(LTransport);
  Watch;
end;

function TMCPClientListenerTest.Listener(const AName: string): TMCPCallListener;
begin
  Result.OnProgress :=
    procedure(const AProgress: TProgressNotificationParams)
    begin
      Add(FHeard, Format('%s:%d', [AName, Round(AProgress.Progress)]));
    end;
  Result.OnMessage :=
    procedure(const AMessage: TLoggingMessageNotificationParams)
    begin
      Add(FHeard, AName + ':' + AMessage.Data.Value);
    end;
end;

procedure TMCPClientListenerTest.CallTool(const AName: string; const AListener: TMCPCallListener);
var
  LParams: TCallToolRequestParams;
begin
  LParams := TCallToolRequestParams.Create;
  try
    LParams.Name := AName;
    LParams.RequestMeta.LogLevel := TMCPLogLevel.Info;
    FClient.CallTool(LParams, AListener).Free;
  finally
    LParams.Free;
  end;
end;

procedure TMCPClientListenerTest.TestConnectionTellsTheListener;
begin
  StartConnection(
    function(const ARequest: TJSONObject): TArray<string>
    begin
      Result := [Progress(TokenOf(ARequest), 1), LogMessage('hello'), Progress(TokenOf(ARequest), 2), Reply(ARequest)];
    end);

  CallTool('a', Listener('a'));
  Assert.AreEqual('a:1,a:hello,a:2', FHeard.CommaText);
  Assert.AreEqual('', FUnheard.CommaText);
end;

procedure TMCPClientListenerTest.TestStreamTellsTheListener;
begin
  StartStream(
    function(const ARequest: TJSONObject): TArray<string>
    begin
      Result := [Progress(TokenOf(ARequest), 1), LogMessage('hello'), Progress(TokenOf(ARequest), 2), Reply(ARequest)];
    end);

  CallTool('a', Listener('a'));
  Assert.AreEqual('a:1,a:hello,a:2', FHeard.CommaText);
  Assert.AreEqual('', FUnheard.CommaText);
end;

procedure TMCPClientListenerTest.TestTypedParams;
var
  LListener: TMCPCallListener;
begin
  StartStream(
    function(const ARequest: TJSONObject): TArray<string>
    begin
      Result := [
        Format('{"jsonrpc":"2.0","method":"notifications/progress","params":{"progressToken":%s,"progress":0.5,' +
          '"total":2,"message":"half"}}', [TokenOf(ARequest)]),
        Progress(TokenOf(ARequest), 1),
        '{"jsonrpc":"2.0","method":"notifications/message","params":{"level":"warning","logger":"db","data":{"rows":3}}}',
        Reply(ARequest)];
    end);

  LListener.OnProgress :=
    procedure(const AProgress: TProgressNotificationParams)
    begin
      if AProgress.Total.HasValue then
        Add(FHeard, Format('%g/%g/%s', [AProgress.Progress, AProgress.Total.Value, AProgress.Message.Value],
          TFormatSettings.Invariant))
      else
        Add(FHeard, 'no total');
    end;
  LListener.OnMessage :=
    procedure(const AMessage: TLoggingMessageNotificationParams)
    begin
      Assert.AreEqual<TMCPLogLevel>(TMCPLogLevel.Warning, AMessage.Level);
      Add(FHeard, AMessage.Logger.Value + '/' + AMessage.Data.ToJSON);
    end;

  CallTool('a', LListener);
  Assert.AreEqual('0.5/2/half' + sLineBreak + 'no total' + sLineBreak + 'db/{"rows":3}', FHeard.Text.Trim);
end;

procedure TMCPClientListenerTest.TestOtherTokenIsNotForTheListener;
begin
  StartConnection(
    function(const ARequest: TJSONObject): TArray<string>
    begin
      Result := [Progress('"other"', 1), Progress('1', 1), Reply(ARequest)];
    end);

  CallTool('a', Listener('a'));
  Assert.AreEqual('', FHeard.CommaText);
  Assert.AreEqual('notifications/progress,notifications/progress', FUnheard.CommaText);
end;

procedure TMCPClientListenerTest.TestLateProgressIsNotForTheNextCall;
var
  LFirst: string;
begin
  LFirst := '';
  StartConnection(
    function(const ARequest: TJSONObject): TArray<string>
    begin
      if LFirst = '' then
      begin
        LFirst := TokenOf(ARequest);
        Result := [Reply(ARequest)];
        Exit;
      end;
      Result := [Progress(LFirst, 9), Progress(TokenOf(ARequest), 1), Reply(ARequest)];
    end);

  CallTool('a', Listener('a'));
  CallTool('b', Listener('b'));
  Assert.AreEqual('b:1', FHeard.CommaText);
  Assert.AreEqual('notifications/progress', FUnheard.CommaText);
end;

procedure TMCPClientListenerTest.TestInvalidParamsAreNotForTheListener;
begin
  StartConnection(
    function(const ARequest: TJSONObject): TArray<string>
    begin
      Result := [
        Format('{"jsonrpc":"2.0","method":"notifications/progress","params":{"progressToken":%s}}', [TokenOf(ARequest)]),
        '{"jsonrpc":"2.0","method":"notifications/message","params":{"level":"loud","data":"x"}}',
        '{"jsonrpc":"2.0","method":"notifications/message","params":{"level":"info"}}',
        '{"jsonrpc":"2.0","method":"notifications/message"}',
        Reply(ARequest)];
    end);

  CallTool('a', Listener('a'));
  Assert.AreEqual('', FHeard.CommaText);
  Assert.AreEqual(4, FUnheard.Count, FUnheard.CommaText);
end;

procedure TMCPClientListenerTest.TestNothingAskedWithoutOnProgress;
var
  LListener: TMCPCallListener;
  LToken: string;
begin
  LToken := 'not called';
  StartConnection(
    function(const ARequest: TJSONObject): TArray<string>
    begin
      LToken := TokenOf(ARequest);
      Result := [LogMessage('hello'), Reply(ARequest)];
    end);

  LListener := Listener('a');
  LListener.OnProgress := nil;
  CallTool('a', LListener);
  Assert.AreEqual('', LToken);
  Assert.AreEqual('a:hello', FHeard.CommaText);
end;

procedure TMCPClientListenerTest.TestCallerTokenIsPutBack;
var
  LParams: TCallToolRequestParams;
  LSent: string;
begin
  StartConnection(
    function(const ARequest: TJSONObject): TArray<string>
    begin
      LSent := TokenOf(ARequest);
      Result := [Reply(ARequest)];
    end);

  LParams := TCallToolRequestParams.Create;
  try
    LParams.Name := 'a';
    LParams.RequestMeta.SetProgressToken('mine');
    FClient.CallTool(LParams, Listener('a')).Free;

    Assert.AreNotEqual('"mine"', LSent);
    Assert.AreEqual('"mine"', LParams.RequestMeta.ProgressToken.ToJSON);
  finally
    LParams.Free;
  end;
end;

procedure TMCPClientListenerTest.TestCallerTokenIsPutBackOnFailure;
var
  LParams: TCallToolRequestParams;
begin
  StartConnection(
    function(const ARequest: TJSONObject): TArray<string>
    begin
      Result := [Format('{"jsonrpc":"2.0","id":%s,"error":{"code":-32602,"message":"no"}}', [ARequest.GetValue('id').ToJSON])];
    end);

  LParams := TCallToolRequestParams.Create;
  try
    LParams.Name := 'a';
    Assert.WillRaise(
      procedure
      begin
        FClient.CallTool(LParams, Listener('a')).Free;
      end, EJRPCRemoteError);
    Assert.IsFalse(LParams.RequestMeta.HasProgressToken, 'the token of the call is still in the params');
  finally
    LParams.Free;
  end;
end;

procedure TMCPClientListenerTest.TwoCallsAtOnce(AHeld, AHolding: TEvent);
var
  LError: string;
  LThread: TThread;
begin
  LError := '';
  LThread := TThread.CreateAnonymousThread(
    procedure
    begin
      try
        CallTool('slow', Listener('slow'));
      except
        on E: Exception do
          LError := E.Message;
      end;
    end);
  LThread.FreeOnTerminate := False;
  try
    LThread.Start;
    try
      Assert.IsTrue(AHolding.WaitFor(TIMEOUT) = wrSignaled, 'the slow call was not sent');
      CallTool('fast', Listener('fast'));
    finally
      AHeld.SetEvent;
      LThread.WaitFor;
    end;
  finally
    LThread.Free;
  end;
  Assert.AreEqual('', LError);
end;

procedure TMCPClientListenerTest.TestConnectionTwoCallsAtOnce;
var
  LHeld, LHolding: TEvent;
  LSlowReply: string;
begin
  LHeld := TEvent.Create(nil, True, False, '');
  LHolding := TEvent.Create(nil, True, False, '');
  try
    StartConnection(
      function(const ARequest: TJSONObject): TArray<string>
      begin
        if ToolOf(ARequest) = 'slow' then
        begin
          // Answered by the fast one, after its own
          LSlowReply := Reply(ARequest);
          LHolding.SetEvent;
          Exit(nil);
        end;
        Result := [Progress(TokenOf(ARequest), 1), LogMessage('whose'), Reply(ARequest), LSlowReply];
      end);

    TwoCallsAtOnce(LHeld, LHolding);

    // The token says whose the progress is; nothing says whose the message is
    Assert.AreEqual('fast:1', FHeard.CommaText);
    Assert.AreEqual('notifications/message', FUnheard.CommaText);
  finally
    LHolding.Free;
    LHeld.Free;
  end;
end;

procedure TMCPClientListenerTest.TestStreamTwoCallsAtOnce;
var
  LHeld, LHolding: TEvent;
begin
  LHeld := TEvent.Create(nil, True, False, '');
  LHolding := TEvent.Create(nil, True, False, '');
  try
    StartStream(
      function(const ARequest: TJSONObject): TArray<string>
      begin
        if ToolOf(ARequest) = 'slow' then
        begin
          LHolding.SetEvent;
          LHeld.WaitFor(TIMEOUT);
        end;
        Result := [Progress(TokenOf(ARequest), 1), LogMessage('mine'), Reply(ARequest)];
      end);

    TwoCallsAtOnce(LHeld, LHolding);

    Assert.AreEqual('fast:1,fast:mine,slow:1,slow:mine', FHeard.CommaText);
    Assert.AreEqual('', FUnheard.CommaText);
  finally
    LHolding.Free;
    LHeld.Free;
  end;
end;

procedure TMCPClientListenerTest.TestLegacyServerIsAskedForProgress;
var
  LMeta: string;
begin
  StartConnection(
    function(const ARequest: TJSONObject): TArray<string>
    begin
      if ARequest.GetValue<string>('method') = 'initialize' then
      begin
        Result := [Reply(ARequest,
          '{"protocolVersion":"2025-11-25","capabilities":{},"serverInfo":{"name":"s","version":"1"}}')];
        Exit;
      end;

      LMeta := ARequest.FindValue('params._meta').ToJSON;
      Result := [Progress(TokenOf(ARequest), 1), LogMessage('hello'), Reply(ARequest)];
    end);

  FClient.Protocol := TMCPClientProtocol.Legacy;
  FClient.Connect;
  CallTool('a', Listener('a'));

  Assert.AreEqual('a:1,a:hello', FHeard.CommaText);
  // The level is a 2026-07-28 key, which an older server does not know
  Assert.IsFalse(LMeta.Contains('logLevel'), LMeta);
end;

initialization
  TDUnitX.RegisterTestFixture(TMCPClientListenerTest);

end.
