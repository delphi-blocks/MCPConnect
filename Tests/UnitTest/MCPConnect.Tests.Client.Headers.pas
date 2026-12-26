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
///   TMCPHTTPTransport.Headers: the custom headers sent on every request, and the ones refused. Also what becomes of
///   them, and of the token, when the server answers with a redirect.
/// </summary>
unit MCPConnect.Tests.Client.Headers;

interface

uses
  System.SysUtils, System.Classes, System.SyncObjs,

  DUnitX.TestFramework,

  IdSocketHandle, IdContext, IdCustomHTTPServer, IdHTTPServer,

  MCPConnect.Client,
  MCPConnect.Client.Transport.HTTP;

type
  /// <summary>
  ///   Records the headers of every request and answers it with an empty result, or with a redirect.
  /// </summary>
  THeaderRecordingServer = class
  private
    FServer: TIdHTTPServer;
    FLock: TCriticalSection;
    FRequests: TStringList;
    FRedirectStatus: Integer;
    FRedirectTo: string;
    FSessionId: string;
    procedure Command(AContext: TIdContext; ARequestInfo: TIdHTTPRequestInfo;
      AResponseInfo: TIdHTTPResponseInfo);

    /// <summary>
    ///   Without it Indy answers 401 to any scheme but Basic, and the request is never recorded.
    /// </summary>
    procedure ParseAuthentication(AContext: TIdContext; const AAuthType, AAuthData: string;
      var VUsername, VPassword: string; var VHandled: Boolean);
  public
    constructor Create;
    destructor Destroy; override;
    function URL: string;

    /// <summary>
    ///   The value of AName in the last request, empty when it was not sent.
    /// </summary>
    function LastHeader(const AName: string): string;

    /// <summary>
    ///   How many times AName appears in the last request.
    /// </summary>
    function LastHeaderCount(const AName: string): Integer;

    function RequestCount: Integer;

    /// <summary>
    ///   From now on every request is answered with AStatus and ALocation; no Location header when it is empty.
    /// </summary>
    procedure Redirect(AStatus: Integer; const ALocation: string);

    /// <summary>
    ///   Sent as Mcp-Session-Id with every answer when not empty.
    /// </summary>
    property SessionId: string read FSessionId write FSessionId;
  end;

  [TestFixture]
  TMCPHTTPHeadersTest = class
  private
    FServer: THeaderRecordingServer;
    FTransport: TMCPHTTPTransport;
    FKeep: IInterface;
    procedure Post;
    procedure AssertRefused(const ALine: string);
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestHeadersAreSent;
    [Test]
    procedure TestHeadersOnNotifications;
    [Test]
    procedure TestHeadersInLegacyMode;
    [Test]
    procedure TestAuthorizationWithoutToken;
    [Test]
    procedure TestAuthorizationWithTokenRefused;
    [Test]
    procedure TestBlankLinesSkipped;

    [Test]
    [TestCase('protocol version', 'MCP-Protocol-Version=2020-01-01')]
    [TestCase('method', 'mcp-method=tools/call')]
    [TestCase('name', 'Mcp-Name=x')]
    [TestCase('param', 'Mcp-Param-Region=eu')]
    [TestCase('session', 'Mcp-Session-Id=stolen')]
    [TestCase('content type', 'Content-Type=text/plain')]
    [TestCase('accept', 'Accept=*/*')]
    [TestCase('length', 'Content-Length=0')]
    [TestCase('host', 'Host=example.com')]
    procedure TestReservedRefused(const ALine: string);

    [Test]
    procedure TestBadNameRefused;
    [Test]
    procedure TestInjectionRefused;
  end;

  /// <summary>
  ///   A redirect is refused, never followed: the RTL would send the token, the custom headers and the body again to
  ///   whatever host the answer names.
  /// </summary>
  [TestFixture]
  TMCPHTTPRedirectTest = class
  private
    FServer: THeaderRecordingServer;
    FTarget: THeaderRecordingServer;
    FTransport: TMCPHTTPTransport;
    FKeep: IInterface;

    /// <summary>
    ///   Runs ACall, which has to raise the status error of the redirect.
    /// </summary>
    procedure AssertNotFollowed(AStatus: Integer; const ACall: TProc);
    procedure AssertTargetUntouched;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    [TestCase('301', '301')]
    [TestCase('302', '302')]
    [TestCase('303', '303')]
    [TestCase('307', '307')]
    [TestCase('308', '308')]
    procedure TestRequestNotFollowed(AStatus: Integer);

    [Test]
    [TestCase('302', '302')]
    [TestCase('307', '307')]
    procedure TestNotificationNotFollowed(AStatus: Integer);

    [Test]
    procedure TestLegacySessionEndNotFollowed;
    [Test]
    procedure TestSameOriginNotFollowed;
    [Test]
    procedure TestRedirectWithoutLocation;
  end;

implementation

uses
  JRPC.Core;

const
  REQUEST = '{"jsonrpc":"2.0","id":1,"method":"tools/list","params":{}}';
  NOTIFICATION = '{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":1}}';

{ THeaderRecordingServer }

constructor THeaderRecordingServer.Create;
var
  LBinding: TIdSocketHandle;
begin
  inherited Create;
  FLock := TCriticalSection.Create;
  FRequests := TStringList.Create;
  FServer := TIdHTTPServer.Create(nil);
  FServer.OnCommandGet := Command;
  FServer.OnCommandOther := Command;
  FServer.OnParseAuthentication := ParseAuthentication;
  LBinding := FServer.Bindings.Add;
  LBinding.IP := '127.0.0.1';
  LBinding.Port := 0;
  FServer.Active := True;
end;

destructor THeaderRecordingServer.Destroy;
begin
  FServer.Active := False;
  FServer.Free;
  FRequests.Free;
  FLock.Free;
  inherited;
end;

function THeaderRecordingServer.URL: string;
begin
  Result := Format('http://127.0.0.1:%d/mcp', [FServer.Bindings[0].Port]);
end;

procedure THeaderRecordingServer.Command(AContext: TIdContext; ARequestInfo: TIdHTTPRequestInfo;
  AResponseInfo: TIdHTTPResponseInfo);
var
  LBody: TStringStream;
begin
  FLock.Enter;
  try
    FRequests.Add(ARequestInfo.RawHeaders.Text);
  finally
    FLock.Leave;
  end;

  if FSessionId <> '' then
    AResponseInfo.CustomHeaders.Values['Mcp-Session-Id'] := FSessionId;

  if FRedirectStatus <> 0 then
  begin
    AResponseInfo.ResponseNo := FRedirectStatus;
    if FRedirectTo <> '' then
      AResponseInfo.Location := FRedirectTo;
    Exit;
  end;

  LBody := TStringStream.Create('', TEncoding.UTF8);
  try
    if Assigned(ARequestInfo.PostStream) then
    begin
      ARequestInfo.PostStream.Position := 0;
      LBody.CopyFrom(ARequestInfo.PostStream, 0);
    end;

    // A notification is accepted, a request answered
    if LBody.DataString.Contains('"id"') then
    begin
      AResponseInfo.ResponseNo := 200;
      AResponseInfo.ContentType := 'application/json';
      AResponseInfo.ContentText := '{"jsonrpc":"2.0","id":1,"result":{}}';
    end
    else
      AResponseInfo.ResponseNo := 202;
  finally
    LBody.Free;
  end;
end;

procedure THeaderRecordingServer.ParseAuthentication(AContext: TIdContext; const AAuthType, AAuthData: string;
  var VUsername, VPassword: string; var VHandled: Boolean);
begin
  VHandled := True;
end;

procedure THeaderRecordingServer.Redirect(AStatus: Integer; const ALocation: string);
begin
  FRedirectStatus := AStatus;
  FRedirectTo := ALocation;
end;

function THeaderRecordingServer.RequestCount: Integer;
begin
  FLock.Enter;
  try
    Result := FRequests.Count;
  finally
    FLock.Leave;
  end;
end;

function THeaderRecordingServer.LastHeader(const AName: string): string;
var
  LLines: TStringList;
  LLine: string;
begin
  Result := '';
  LLines := TStringList.Create;
  try
    FLock.Enter;
    try
      if FRequests.Count > 0 then
        LLines.Text := FRequests[FRequests.Count - 1];
    finally
      FLock.Leave;
    end;

    for LLine in LLines do
      if LLine.StartsWith(AName + ':', True) then
        Exit(LLine.Substring(Length(AName) + 1).Trim);
  finally
    LLines.Free;
  end;
end;

function THeaderRecordingServer.LastHeaderCount(const AName: string): Integer;
var
  LLines: TStringList;
  LLine: string;
begin
  Result := 0;
  LLines := TStringList.Create;
  try
    FLock.Enter;
    try
      if FRequests.Count > 0 then
        LLines.Text := FRequests[FRequests.Count - 1];
    finally
      FLock.Leave;
    end;

    for LLine in LLines do
      if LLine.StartsWith(AName + ':', True) then
        Inc(Result);
  finally
    LLines.Free;
  end;
end;

{ TMCPHTTPHeadersTest }

procedure TMCPHTTPHeadersTest.Setup;
begin
  FServer := THeaderRecordingServer.Create;
  FTransport := TMCPHTTPTransport.Create(FServer.URL);
  FKeep := FTransport;
end;

procedure TMCPHTTPHeadersTest.TearDown;
begin
  FKeep := nil;
  FTransport := nil;
  FreeAndNil(FServer);
end;

procedure TMCPHTTPHeadersTest.Post;
begin
  FTransport.SendAndReceive(REQUEST);
end;

procedure TMCPHTTPHeadersTest.AssertRefused(const ALine: string);
begin
  FTransport.Headers.Text := ALine;
  Assert.WillRaise(Post, EJRPCClientError);
  // Refused before anything went out
  Assert.AreEqual(0, FServer.RequestCount);
end;

procedure TMCPHTTPHeadersTest.TestHeadersAreSent;
begin
  FTransport.Headers.Add('X-Api-Key=abc 123');
  FTransport.Headers.Add('X-Tenant = acme ');
  Post;

  Assert.AreEqual('abc 123', FServer.LastHeader('X-Api-Key'));
  Assert.AreEqual('acme', FServer.LastHeader('X-Tenant'));
  // Alongside the protocol headers, not instead of them
  Assert.AreEqual('tools/list', FServer.LastHeader('Mcp-Method'));
end;

procedure TMCPHTTPHeadersTest.TestHeadersOnNotifications;
begin
  FTransport.Headers.Add('X-Api-Key=abc');
  FTransport.Send('{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":1}}');

  Assert.AreEqual('abc', FServer.LastHeader('X-Api-Key'));
end;

procedure TMCPHTTPHeadersTest.TestHeadersInLegacyMode;
var
  LLegacy: IMCPLegacyTransport;
begin
  Assert.IsTrue(Supports(FKeep, IMCPLegacyTransport, LLegacy));
  LLegacy.SetLegacy(True);
  FTransport.Headers.Add('X-Api-Key=legacy');
  Post;

  Assert.AreEqual('legacy', FServer.LastHeader('X-Api-Key'));
  Assert.AreEqual('', FServer.LastHeader('Mcp-Method'));
end;

procedure TMCPHTTPHeadersTest.TestAuthorizationWithoutToken;
begin
  // A scheme other than Bearer, which Token cannot express
  FTransport.Headers.Add('Authorization=Basic dXNlcjpwYXNz');
  Post;

  Assert.AreEqual('Basic dXNlcjpwYXNz', FServer.LastHeader('Authorization'));
  Assert.AreEqual(1, FServer.LastHeaderCount('Authorization'));
end;

procedure TMCPHTTPHeadersTest.TestAuthorizationWithTokenRefused;
begin
  FTransport.Token := 'secret';
  AssertRefused('Authorization=Basic dXNlcjpwYXNz');
end;

procedure TMCPHTTPHeadersTest.TestBlankLinesSkipped;
begin
  FTransport.Headers.Text := #13#10'X-One=1'#13#10'   '#13#10'X-Two=2'#13#10;
  Post;

  Assert.AreEqual('1', FServer.LastHeader('X-One'));
  Assert.AreEqual('2', FServer.LastHeader('X-Two'));
end;

procedure TMCPHTTPHeadersTest.TestReservedRefused(const ALine: string);
begin
  AssertRefused(ALine);
end;

procedure TMCPHTTPHeadersTest.TestBadNameRefused;
begin
  AssertRefused('X Api Key=abc');
end;

procedure TMCPHTTPHeadersTest.TestInjectionRefused;
begin
  // A value that would end the header and start another one
  // Add keeps the line break inside the one entry, as a caller copying a value might
  FTransport.Headers.Add('X-Api-Key=abc'#13#10'X-Admin: true');
  Assert.WillRaise(Post, EJRPCClientError);
  Assert.AreEqual(0, FServer.RequestCount);
end;

{ TMCPHTTPRedirectTest }

procedure TMCPHTTPRedirectTest.Setup;
begin
  FServer := THeaderRecordingServer.Create;
  // Another port is another origin
  FTarget := THeaderRecordingServer.Create;

  FTransport := TMCPHTTPTransport.Create(FServer.URL, 'secret');
  FKeep := FTransport;
  FTransport.Headers.Add('X-Api-Key=abc');
end;

procedure TMCPHTTPRedirectTest.TearDown;
begin
  FKeep := nil;
  FTransport := nil;
  FreeAndNil(FTarget);
  FreeAndNil(FServer);
end;

procedure TMCPHTTPRedirectTest.AssertTargetUntouched;
begin
  // The credentials first: they are the reason, and the clearer failure
  Assert.AreEqual('', FTarget.LastHeader('Authorization'), 'the token reached the target');
  Assert.AreEqual('', FTarget.LastHeader('X-Api-Key'), 'a custom header reached the target');
  Assert.AreEqual(0, FTarget.RequestCount, 'the redirect was followed');
end;

procedure TMCPHTTPRedirectTest.AssertNotFollowed(AStatus: Integer; const ACall: TProc);
var
  LStatus: Integer;
  LMessage: string;
begin
  LStatus := 0;
  LMessage := '';
  try
    ACall();
  except
    on E: EMCPHTTPStatusError do
    begin
      LStatus := E.StatusCode;
      LMessage := E.Message;
    end;
  end;

  AssertTargetUntouched;
  Assert.AreEqual(AStatus, LStatus);
  // Where the server wanted to send the client is what the user needs to fix the URL
  Assert.Contains(LMessage, FTarget.URL);
end;

procedure TMCPHTTPRedirectTest.TestRequestNotFollowed(AStatus: Integer);
begin
  FServer.Redirect(AStatus, FTarget.URL);
  AssertNotFollowed(AStatus,
    procedure
    begin
      FTransport.SendAndReceive(REQUEST);
    end);
end;

procedure TMCPHTTPRedirectTest.TestNotificationNotFollowed(AStatus: Integer);
begin
  FServer.Redirect(AStatus, FTarget.URL);
  AssertNotFollowed(AStatus,
    procedure
    begin
      FTransport.Send(NOTIFICATION);
    end);
end;

procedure TMCPHTTPRedirectTest.TestLegacySessionEndNotFollowed;
begin
  FTransport.SetLegacy(True);
  FServer.SessionId := 'session-1';
  FTransport.SendAndReceive(REQUEST);
  Assert.AreEqual('session-1', FTransport.LegacySessionId);

  // Never raises, whatever the answer
  FServer.Redirect(307, FTarget.URL);
  FTransport.EndLegacySession;

  Assert.AreEqual(2, FServer.RequestCount, 'the DELETE was not sent');
  AssertTargetUntouched;
end;

procedure TMCPHTTPRedirectTest.TestSameOriginNotFollowed;
begin
  FServer.Redirect(307, '/mcp/');
  Assert.WillRaise(
    procedure
    begin
      FTransport.SendAndReceive(REQUEST);
    end, EMCPHTTPStatusError);
  Assert.AreEqual(1, FServer.RequestCount);
end;

procedure TMCPHTTPRedirectTest.TestRedirectWithoutLocation;
begin
  // Still a refusal, not an empty answer
  FServer.Redirect(302, '');
  Assert.WillRaise(
    procedure
    begin
      FTransport.SendAndReceive(REQUEST);
    end, EMCPHTTPStatusError);
end;

initialization
  TDUnitX.RegisterTestFixture(TMCPHTTPHeadersTest);
  TDUnitX.RegisterTestFixture(TMCPHTTPRedirectTest);

end.
