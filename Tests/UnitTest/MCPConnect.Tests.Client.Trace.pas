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
///   TMCPClient.OnTrace: what each transport reports, in which order, and what it keeps to itself.
/// </summary>
unit MCPConnect.Tests.Client.Trace;

interface

uses
  System.SysUtils, System.Classes, System.SyncObjs, System.Generics.Collections,

  DUnitX.TestFramework,

  JRPC.Core,
  JRPC.Client,
  JRPC.Connection,

  MCPConnect.Client,
  MCPConnect.Client.Transport.HTTP,
  MCPConnect.Client.Transport.Stdio,
  MCPConnect.MCP.Types.Subscriptions;

type
  /// <summary>
  ///   Collects the events, from any thread.
  /// </summary>
  TTraceRecorder = class
  private
    FLock: TCriticalSection;
    FEvents: TList<TMCPTraceEvent>;
  public
    constructor Create;
    destructor Destroy; override;
    function Handler: TMCPTraceHandler;
    function Events: TArray<TMCPTraceEvent>;
    function Count(AKind: TMCPTraceKind): Integer;

    /// <summary>
    ///   The first event of AKind whose text contains AText; fails the test when there is none.
    /// </summary>
    function Find(AKind: TMCPTraceKind; const AText: string = ''): TMCPTraceEvent;

    /// <summary>
    ///   The kinds in order, comma separated.
    /// </summary>
    function Kinds: string;

    class function Header(const AEvent: TMCPTraceEvent; const AName: string): string; static;
  end;

  [TestFixture]
  TMCPClientTraceTest = class
  private
    FTrace: TTraceRecorder;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestHttpJsonAnswer;
    [Test]
    procedure TestHttpSseAnswer;
    [Test]
    procedure TestHttpSecretsAreMasked;
    [Test]
    procedure TestHttpRefusalBody;
    [Test]
    procedure TestHttpJsonRpcRefusalIsReceivedOnce;
    [Test]
    procedure TestHttpUnreachable;
    [Test]
    procedure TestHttpNotification;
    [Test]
    procedure TestHttpLegacySession;
    [Test]
    procedure TestRaisingHandlerIsIgnored;
    [Test]
    procedure TestNilStops;
    [Test]
    procedure TestTransportOutlivesClient;
    [Test]
    procedure TestListenTransportIsTraced;
    [Test]
    procedure TestStdioMessages;
    [Test]
    procedure TestStdioServerOutput;
  end;

implementation

uses
  System.Rtti,
  IdContext, IdCustomHTTPServer, IdHTTPServer, IdSocketHandle,
  MCPConnect.Tests.Client;

const
  REQUEST = '{"jsonrpc":"2.0","id":1,"method":"tools/list","params":{}}';
  ANSWER = '{"jsonrpc":"2.0","id":1,"result":{}}';

type
  /// <summary>
  ///   Answers with a session id and a cookie, to see them masked.
  /// </summary>
  TSessionServer = class
  private
    FServer: TIdHTTPServer;
    procedure Command(AContext: TIdContext; ARequestInfo: TIdHTTPRequestInfo; AResponseInfo: TIdHTTPResponseInfo);
    procedure ParseAuthentication(AContext: TIdContext; const AAuthType, AAuthData: string;
      var VUsername, VPassword: string; var VHandled: Boolean);
  public
    constructor Create;
    destructor Destroy; override;
    function URL: string;
  end;

constructor TSessionServer.Create;
var
  LBinding: TIdSocketHandle;
begin
  inherited Create;
  FServer := TIdHTTPServer.Create(nil);
  FServer.OnCommandGet := Command;
  FServer.OnCommandOther := Command;
  FServer.OnParseAuthentication := ParseAuthentication;
  LBinding := FServer.Bindings.Add;
  LBinding.IP := '127.0.0.1';
  LBinding.Port := 0;
  FServer.Active := True;
end;

procedure TSessionServer.ParseAuthentication(AContext: TIdContext; const AAuthType, AAuthData: string;
  var VUsername, VPassword: string; var VHandled: Boolean);
begin
  // Indy answers 401 to a scheme it does not know, Bearer included
  VHandled := True;
end;

destructor TSessionServer.Destroy;
begin
  FServer.Active := False;
  FServer.Free;
  inherited;
end;

function TSessionServer.URL: string;
begin
  Result := Format('http://127.0.0.1:%d/mcp', [FServer.Bindings[0].Port]);
end;

procedure TSessionServer.Command(AContext: TIdContext; ARequestInfo: TIdHTTPRequestInfo;
  AResponseInfo: TIdHTTPResponseInfo);
begin
  AResponseInfo.CustomHeaders.Values['Mcp-Session-Id'] := 'topsecret-session';
  AResponseInfo.CustomHeaders.Values['Set-Cookie'] := 'sid=topsecret-cookie';
  AResponseInfo.ContentType := 'application/json';
  AResponseInfo.ContentText := ANSWER;
end;

{ TTraceRecorder }

constructor TTraceRecorder.Create;
begin
  inherited Create;
  FLock := TCriticalSection.Create;
  FEvents := TList<TMCPTraceEvent>.Create;
end;

destructor TTraceRecorder.Destroy;
begin
  FEvents.Free;
  FLock.Free;
  inherited;
end;

function TTraceRecorder.Handler: TMCPTraceHandler;
begin
  Result :=
    procedure(const AEvent: TMCPTraceEvent)
    begin
      FLock.Enter;
      try
        FEvents.Add(AEvent);
      finally
        FLock.Leave;
      end;
    end;
end;

function TTraceRecorder.Events: TArray<TMCPTraceEvent>;
begin
  FLock.Enter;
  try
    Result := FEvents.ToArray;
  finally
    FLock.Leave;
  end;
end;

function TTraceRecorder.Count(AKind: TMCPTraceKind): Integer;
var
  LEvent: TMCPTraceEvent;
begin
  Result := 0;
  for LEvent in Events do
    if LEvent.Kind = AKind then
      Inc(Result);
end;

function TTraceRecorder.Find(AKind: TMCPTraceKind; const AText: string): TMCPTraceEvent;
var
  LEvent: TMCPTraceEvent;
begin
  Result := Default(TMCPTraceEvent);
  for LEvent in Events do
    if (LEvent.Kind = AKind) and ((AText = '') or LEvent.Text.Contains(AText)) then
      Exit(LEvent);
  Assert.Fail(Format('no such event [%s] in: %s', [AText, Kinds]));
end;

function TTraceRecorder.Kinds: string;
var
  LEvent: TMCPTraceEvent;
begin
  Result := '';
  for LEvent in Events do
  begin
    if Result <> '' then
      Result := Result + ',';
    Result := Result + TRttiEnumerationType.GetName<TMCPTraceKind>(LEvent.Kind);
  end;
end;

class function TTraceRecorder.Header(const AEvent: TMCPTraceEvent; const AName: string): string;
var
  LHeader: TPair<string, string>;
begin
  Result := '';
  for LHeader in AEvent.Headers do
    if SameText(LHeader.Key, AName) then
      Exit(LHeader.Value);
end;

{ TMCPClientTraceTest }

procedure TMCPClientTraceTest.Setup;
begin
  FTrace := TTraceRecorder.Create;
end;

procedure TMCPClientTraceTest.TearDown;
begin
  FreeAndNil(FTrace);
end;

procedure TMCPClientTraceTest.TestHttpJsonAnswer;
var
  LServer: TFixedAnswerServer;
  LTransport: IJRPCStreamingTransport;
  LEvents: TArray<TMCPTraceEvent>;
begin
  LServer := TFixedAnswerServer.Create(200, 'application/json', ANSWER);
  try
    LTransport := TMCPHTTPTransport.Create(LServer.URL);
    (LTransport as IMCPTraceableTransport).SetTraceHandler(FTrace.Handler());
    LTransport.SendAndReceive(REQUEST);

    Assert.AreEqual('Sent,Response,Received', FTrace.Kinds);
    LEvents := FTrace.Events;
    Assert.AreEqual(REQUEST, LEvents[0].Text);
    Assert.AreEqual('POST', LEvents[0].Method);
    Assert.AreEqual(LServer.URL, LEvents[0].URL);
    Assert.AreEqual('tools/list', FTrace.Header(LEvents[0], 'Mcp-Method'));
    Assert.AreEqual(200, LEvents[1].StatusCode);
    Assert.AreEqual('', LEvents[1].Text);
    Assert.AreEqual(ANSWER, LEvents[2].Text);

    Assert.IsTrue(LEvents[0].Exchange > 0);
    Assert.AreEqual(LEvents[0].Exchange, LEvents[1].Exchange);
    Assert.AreEqual(LEvents[0].Exchange, LEvents[2].Exchange);

    LTransport.SendAndReceive(REQUEST);
    Assert.AreNotEqual(LEvents[0].Exchange, FTrace.Events[3].Exchange, 'a request of its own');
  finally
    LTransport := nil;
    LServer.Free;
  end;
end;

procedure TMCPClientTraceTest.TestHttpSseAnswer;
const
  NOTIFICATION = '{"jsonrpc":"2.0","method":"notifications/message","params":{}}';
var
  LServer: TFixedAnswerServer;
  LTransport: IJRPCStreamingTransport;
begin
  LServer := TFixedAnswerServer.Create(200, 'text/event-stream',
    'data: ' + NOTIFICATION + #10#10'data: ' + ANSWER + #10#10);
  try
    LTransport := TMCPHTTPTransport.Create(LServer.URL);
    (LTransport as IMCPTraceableTransport).SetTraceHandler(FTrace.Handler());
    // Stops at the answer, as a client does: the status must not be lost for that
    LTransport.SendAndReceiveFrames(REQUEST,
      function(const AJSON: string): Boolean
      begin
        Result := AJSON <> ANSWER;
      end);

    Assert.AreEqual('Sent,Received,Received,Response', FTrace.Kinds);
    Assert.AreEqual(NOTIFICATION, FTrace.Events[1].Text);
    Assert.AreEqual(200, FTrace.Events[3].StatusCode);
  finally
    LTransport := nil;
    LServer.Free;
  end;
end;

procedure TMCPClientTraceTest.TestHttpSecretsAreMasked;
var
  LServer: TSessionServer;
  LTransport: TMCPHTTPTransport;
  LKeep: IInterface;
  LEvent: TMCPTraceEvent;
  LHeader: TPair<string, string>;
begin
  LServer := TSessionServer.Create;
  try
    LTransport := TMCPHTTPTransport.Create(LServer.URL, 'topsecret-token');
    LKeep := LTransport;
    LTransport.SetTraceHandler(FTrace.Handler());
    LTransport.Headers.Add('X-Api-Key=topsecret-key');
    LTransport.SetLegacy(True);
    LTransport.SendAndReceive(REQUEST);
    // Now with the session the server assigned
    LTransport.SendAndReceive(REQUEST);
    Assert.AreEqual('topsecret-session', LTransport.LegacySessionId);

    LEvent := FTrace.Events[3];
    Assert.AreEqual('Bearer ***', FTrace.Header(LEvent, 'Authorization'));
    Assert.AreEqual('***', FTrace.Header(LEvent, 'X-Api-Key'));
    Assert.AreEqual('***', FTrace.Header(LEvent, 'Mcp-Session-Id'));
    Assert.AreEqual('application/json', FTrace.Header(LEvent, 'Content-Type'));
    Assert.AreEqual('***', FTrace.Header(FTrace.Events[1], 'Mcp-Session-Id'));

    for LEvent in FTrace.Events do
      for LHeader in LEvent.Headers do
        Assert.IsFalse(LHeader.Value.Contains('topsecret'), LHeader.Key);
  finally
    LKeep := nil;
    LServer.Free;
  end;
end;

procedure TMCPClientTraceTest.TestHttpRefusalBody;
var
  LServer: TFixedAnswerServer;
  LTransport: IJRPCStreamingTransport;
  LEvent: TMCPTraceEvent;
begin
  LServer := TFixedAnswerServer.Create(502, 'text/html', '<html>Bad Gateway</html>');
  try
    LTransport := TMCPHTTPTransport.Create(LServer.URL);
    (LTransport as IMCPTraceableTransport).SetTraceHandler(FTrace.Handler());
    Assert.WillRaise(procedure begin LTransport.SendAndReceive(REQUEST) end, EMCPHTTPStatusError);
    Assert.WillRaise(procedure begin LTransport.Send(REQUEST) end, EMCPHTTPStatusError);

    Assert.AreEqual('Sent,Response,Sent,Response', FTrace.Kinds);
    for LEvent in FTrace.Events do
      if LEvent.Kind = TMCPTraceKind.Response then
      begin
        Assert.AreEqual(502, LEvent.StatusCode);
        Assert.AreEqual('<html>Bad Gateway</html>', LEvent.Text);
      end;
  finally
    LTransport := nil;
    LServer.Free;
  end;
end;

procedure TMCPClientTraceTest.TestHttpJsonRpcRefusalIsReceivedOnce;
const
  REFUSAL = '{"jsonrpc":"2.0","id":1,"error":{"code":-32020,"message":"HeaderMismatch"}}';
var
  LServer: TFixedAnswerServer;
  LTransport: IJRPCStreamingTransport;
begin
  LServer := TFixedAnswerServer.Create(400, 'application/json', REFUSAL);
  try
    LTransport := TMCPHTTPTransport.Create(LServer.URL);
    (LTransport as IMCPTraceableTransport).SetTraceHandler(FTrace.Handler());
    LTransport.SendAndReceive(REQUEST);

    Assert.AreEqual('Sent,Response,Received', FTrace.Kinds);
    Assert.AreEqual('', FTrace.Events[1].Text, 'the body is the message');
    Assert.AreEqual(REFUSAL, FTrace.Events[2].Text);
  finally
    LTransport := nil;
    LServer.Free;
  end;
end;

procedure TMCPClientTraceTest.TestHttpUnreachable;
var
  LServer: TFixedAnswerServer;
  LTransport: IJRPCStreamingTransport;
  LURL: string;
begin
  // A port that was free a moment ago
  LServer := TFixedAnswerServer.Create(200, 'text/plain', '');
  LURL := LServer.URL;
  LServer.Free;

  LTransport := TMCPHTTPTransport.Create(LURL);
  (LTransport as IMCPTraceableTransport).SetTraceHandler(FTrace.Handler());
  Assert.WillRaise(procedure begin LTransport.SendAndReceive(REQUEST) end, EJRPCClientError);
  Assert.AreEqual('Sent,Failed', FTrace.Kinds);
  Assert.AreNotEqual('', FTrace.Events[1].Text);
end;

procedure TMCPClientTraceTest.TestHttpNotification;
var
  LServer: TFixedAnswerServer;
  LTransport: IJRPCStreamingTransport;
begin
  LServer := TFixedAnswerServer.Create(202, 'text/plain', '');
  try
    LTransport := TMCPHTTPTransport.Create(LServer.URL);
    (LTransport as IMCPTraceableTransport).SetTraceHandler(FTrace.Handler());
    LTransport.Send('{"jsonrpc":"2.0","method":"notifications/initialized"}');
    Assert.AreEqual('Sent,Response', FTrace.Kinds);
    Assert.AreEqual(202, FTrace.Events[1].StatusCode);
  finally
    LTransport := nil;
    LServer.Free;
  end;
end;

procedure TMCPClientTraceTest.TestHttpLegacySession;
var
  LServer: TSessionServer;
  LTransport: TMCPHTTPTransport;
  LKeep: IInterface;
begin
  LServer := TSessionServer.Create;
  try
    LTransport := TMCPHTTPTransport.Create(LServer.URL);
    LKeep := LTransport;
    LTransport.SetLegacy(True);
    LTransport.SendAndReceive(REQUEST);
    LTransport.SetTraceHandler(FTrace.Handler());
    LTransport.EndLegacySession;
    Assert.AreEqual('Sent,Response', FTrace.Kinds);
    Assert.AreEqual('DELETE', FTrace.Events[0].Method);
  finally
    LKeep := nil;
    LServer.Free;
  end;
end;

procedure TMCPClientTraceTest.TestRaisingHandlerIsIgnored;
var
  LServer: TFixedAnswerServer;
  LTransport: IJRPCStreamingTransport;
begin
  LServer := TFixedAnswerServer.Create(200, 'application/json', ANSWER);
  try
    LTransport := TMCPHTTPTransport.Create(LServer.URL);
    (LTransport as IMCPTraceableTransport).SetTraceHandler(
      procedure(const AEvent: TMCPTraceEvent)
      begin
        raise Exception.Create('a broken trace');
      end);
    Assert.AreEqual(ANSWER, LTransport.SendAndReceive(REQUEST));
  finally
    LTransport := nil;
    LServer.Free;
  end;
end;

procedure TMCPClientTraceTest.TestNilStops;
var
  LServer: TFixedAnswerServer;
  LTransport: IJRPCStreamingTransport;
  LClient: TMCPClient;
begin
  LServer := TFixedAnswerServer.Create(200, 'application/json', ANSWER);
  try
    LTransport := TMCPHTTPTransport.Create(LServer.URL);
    LClient := TMCPClient.Create(LTransport);
    try
      LClient.OnTrace := FTrace.Handler();
      LTransport.SendAndReceive(REQUEST);
      LClient.OnTrace := nil;
      LTransport.SendAndReceive(REQUEST);
      Assert.AreEqual(1, FTrace.Count(TMCPTraceKind.Sent));
    finally
      LClient.Free;
    end;
  finally
    LTransport := nil;
    LServer.Free;
  end;
end;

procedure TMCPClientTraceTest.TestTransportOutlivesClient;
var
  LServer: TFixedAnswerServer;
  LTransport: IJRPCStreamingTransport;
  LClient: TMCPClient;
begin
  LServer := TFixedAnswerServer.Create(200, 'application/json', ANSWER);
  try
    LTransport := TMCPHTTPTransport.Create(LServer.URL);
    LClient := TMCPClient.Create(LTransport);
    LClient.OnTrace := FTrace.Handler();
    LClient.Free;
    LTransport.SendAndReceive(REQUEST);
    Assert.AreEqual('', FTrace.Kinds, 'the handler went with the client');
  finally
    LTransport := nil;
    LServer.Free;
  end;
end;

procedure TMCPClientTraceTest.TestListenTransportIsTraced;
var
  LServer: TFixedAnswerServer;
  LClient: TMCPClient;
  LFilter: TSubscriptionFilter;
  LURL: string;
begin
  // A stream that ends at once: Listen raises, and the trace says what went over its own transport
  LServer := TFixedAnswerServer.Create(200, 'text/event-stream', '');
  try
    LURL := LServer.URL;
    LClient := TMCPClient.Create(TMCPHTTPTransport.Create(LURL));
    LFilter := TSubscriptionFilter.Create;
    try
      LClient.OnTrace := FTrace.Handler();
      LClient.TransportFactory :=
        function: IJRPCStreamingTransport
        begin
          Result := TMCPHTTPTransport.Create(LURL, '', 0);
        end;
      Assert.WillRaise(
        procedure
        begin
          LClient.Listen(LFilter, procedure(const ANotification: TJRPCNotification) begin end);
        end, EJRPCClientError);
      FTrace.Find(TMCPTraceKind.Sent, 'subscriptions/listen');
    finally
      LFilter.Free;
      LClient.Free;
    end;
  finally
    LServer.Free;
  end;
end;

procedure TMCPClientTraceTest.TestStdioMessages;
var
  LClient: TMCPClient;
  LEvent: TMCPTraceEvent;
begin
  LClient := TMCPClient.Create(TMCPStdioTransport.Create(ParamStr(0), ['--stdio-server']));
  try
    LClient.OnTrace := FTrace.Handler();
    LClient.Connect;
    LClient.ListTools.Free;

    Assert.StartsWith('Sent,Received,Sent,Received', FTrace.Kinds);
    LEvent := FTrace.Find(TMCPTraceKind.Sent, 'server/discover');
    Assert.AreEqual(0, LEvent.Exchange);
    Assert.AreEqual('', LEvent.Method);
    FTrace.Find(TMCPTraceKind.Received, 'stdio-test');
  finally
    LClient.Free;
  end;
  Assert.AreEqual(0, FTrace.Count(TMCPTraceKind.Failed), 'closing is not a failure');
end;

procedure TMCPClientTraceTest.TestStdioServerOutput;
var
  LClient: TMCPClient;
begin
  LClient := TMCPClient.Create(TMCPStdioTransport.Create(
    'cmd.exe /d /s /c "set /p X= & (echo first& echo caf' + #$00E9 + ') 1>&2 & echo not json& <nul set /p =tail 1>&2"'));
  try
    LClient.OnTrace := FTrace.Handler();
    Assert.WillRaiseAny(procedure begin LClient.Connect end);
  finally
    LClient.Free;
  end;

  // The client is gone, so both of its reading threads are done
  Assert.AreEqual('first', FTrace.Find(TMCPTraceKind.ServerOutput, 'first').Text);
  FTrace.Find(TMCPTraceKind.ServerOutput, 'caf' + #$00E9);
  FTrace.Find(TMCPTraceKind.ServerOutput, 'tail');
  // What does not belong on the protocol channel is exactly what one looks for here
  FTrace.Find(TMCPTraceKind.Received, 'not json');
  Assert.AreEqual(1, FTrace.Count(TMCPTraceKind.Failed));
end;

initialization
  TDUnitX.RegisterTestFixture(TMCPClientTraceTest);

end.
