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
///   TMCPHTTPTransport.Headers: the custom headers sent on every request, and the ones refused.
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
  ///   Records the headers of every request and answers it with an empty result.
  /// </summary>
  THeaderRecordingServer = class
  private
    FServer: TIdHTTPServer;
    FLock: TCriticalSection;
    FRequests: TStringList;
    procedure Command(AContext: TIdContext; ARequestInfo: TIdHTTPRequestInfo;
      AResponseInfo: TIdHTTPResponseInfo);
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

implementation

uses
  JRPC.Core;

const
  REQUEST = '{"jsonrpc":"2.0","id":1,"method":"tools/list","params":{}}';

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

initialization
  TDUnitX.RegisterTestFixture(TMCPHTTPHeadersTest);

end.
