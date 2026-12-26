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
///   What the HTTP transport does with a server that refuses it: the reading of WWW-Authenticate, and the requests sent
///   again with the token an IMCPAuthorizer came up with.
/// </summary>
unit MCPConnect.Tests.Client.Auth;

interface

{$SCOPEDENUMS ON}

uses
  System.SysUtils, System.Classes, System.SyncObjs,

  DUnitX.TestFramework,

  IdSocketHandle, IdContext, IdCustomHTTPServer, IdHTTPServer,

  MCPConnect.Transport.Indy,
  MCPConnect.Client,
  MCPConnect.Client.Transport.HTTP;

type
  /// <summary>
  ///   Answers a request that carries the good token, and refuses the others.
  /// </summary>
  TProtectedServer = class
  private
    FServer: TIdHTTPServer;
    FLock: TCriticalSection;
    FTokens: TStringList;
    procedure Command(AContext: TIdContext; ARequestInfo: TIdHTTPRequestInfo; AResponseInfo: TIdHTTPResponseInfo);
    procedure ParseAuthentication(AContext: TIdContext; const AAuthType, AAuthData: string;
      var VUsername, VPassword: string; var VHandled: Boolean);
  public const
    GOOD_TOKEN = 'good';
  public
    /// <summary>
    ///   How a request without the good token is refused.
    /// </summary>
    Status: Integer;

    /// <summary>
    ///   The WWW-Authenticate lines of a refusal.
    /// </summary>
    Challenges: TArray<string>;
    RefusalBody: string;

    constructor Create;
    destructor Destroy; override;
    function URL: string;

    /// <summary>
    ///   The Authorization header of every request so far, separated by "|".
    /// </summary>
    function Seen: string;
  end;

  /// <summary>
  ///   Hands out the tokens it was given, one more at each challenge.
  /// </summary>
  TFakeAuthorizer = class(TInterfacedObject, IMCPAuthorizer)
  private
    FTokens: TArray<string>;
    FIndex: Integer;
  public
    Challenges: TArray<TMCPAuthChallenge>;

    /// <summary>
    ///   Raised by both methods when not empty.
    /// </summary>
    Failure: string;

    /// <summary>
    ///   Runs in HandleChallenge, in place of a login.
    /// </summary>
    OnChallenge: TProc<TMCPCancelCheck>;

    constructor Create(const ATokens: TArray<string>);

    function AccessToken(const AResourceURL: string; const ACancelled: TMCPCancelCheck): string;
    function HandleChallenge(const AChallenge: TMCPAuthChallenge; const ACancelled: TMCPCancelCheck): Boolean;
  end;

  [TestFixture]
  TMCPAuthChallengeTest = class
  public
    [Test]
    procedure TestOurOwnChallenge;
    [Test]
    procedure TestQuotedText;
    [Test]
    procedure TestUnquotedAndSpaced;
    [Test]
    procedure TestOtherSchemesAround;
    [Test]
    procedure TestSchemeInsideString;
    [Test]
    procedure TestBareBearer;

    [Test]
    [TestCase('empty', '')]
    [TestCase('other scheme', 'Basic realm="x"')]
    [TestCase('token68', 'Negotiate YIIabc==')]
    [TestCase('punctuation', ',=,"', ';')]
    procedure TestNoBearer(const AHeader: string);

    [Test]
    [TestCase('open string', 'Bearer error="oops')]
    [TestCase('ends in a backslash', 'Bearer error="oops\')]
    [TestCase('ends after equals', 'Bearer error=oops; scope=')]
    procedure TestMalformedEnds(const AHeader: string);
  end;

  [TestFixture]
  TMCPHTTPAuthorizerTest = class
  private
    FServer: TProtectedServer;
    FTransport: TMCPHTTPTransport;
    FKeep: IInterface;
    FAuthorizer: TFakeAuthorizer;
    procedure Authorize(const ATokens: TArray<string>);
    function Post: string;
    function StatusOf(const ACall: TProc): Integer;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestTokenIsSent;
    [Test]
    procedure TestRetryAfterChallenge;
    [Test]
    procedure TestChallengeWithoutHeader;
    [Test]
    procedure TestChallengesOnSeveralLines;
    [Test]
    procedure TestRefusalWithJSONRPCBody;
    [Test]
    procedure TestInsufficientScope;
    [Test]
    procedure TestOtherForbiddenIsFinal;
    [Test]
    procedure TestAuthorizerGivesUp;
    [Test]
    procedure TestRetryLimit;
    [Test]
    procedure TestAuthorizerRaises;
    [Test]
    procedure TestNotification;
    [Test]
    procedure TestLegacyMode;
    [Test]
    procedure TestLegacySessionEndNeverRaises;
    [Test]
    procedure TestTokenAndAuthorizerRefused;
    [Test]
    procedure TestHeaderAndAuthorizerRefused;
    [Test]
    procedure TestCancelDuringChallenge;
  end;

  /// <summary>
  ///   The same against a server of this library with IOAuthConfig: the two halves have to understand each other.
  /// </summary>
  [TestFixture]
  TMCPAuthorizerServerTest = class
  private
    FServer: TMCPIndyServer;
    function URL: string;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestConnectAndCall;
    [Test]
    procedure TestRefusedWithoutAuthorizer;
  end;

implementation

uses
  JRPC.Core,

  MCPConnect.Configuration.MCP,
  MCPConnect.Configuration.Auth,
  MCPConnect.MCP.Types.Tools,
  MCPConnect.Tests.Client,
  MCPConnect.Tests.Transport.OAuth;

const
  REQUEST = '{"jsonrpc":"2.0","id":1,"method":"tools/list","params":{}}';
  NOTIFICATION = '{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":1}}';

{ TProtectedServer }

constructor TProtectedServer.Create;
var
  LBinding: TIdSocketHandle;
begin
  inherited Create;
  Status := 401;
  Challenges := ['Bearer realm="mcp"'];
  FLock := TCriticalSection.Create;
  FTokens := TStringList.Create;
  FServer := TIdHTTPServer.Create(nil);
  FServer.OnCommandGet := Command;
  FServer.OnCommandOther := Command;
  // Without it Indy answers 401 by itself to any scheme but Basic
  FServer.OnParseAuthentication := ParseAuthentication;
  LBinding := FServer.Bindings.Add;
  LBinding.IP := '127.0.0.1';
  LBinding.Port := 0;
  FServer.Active := True;
end;

destructor TProtectedServer.Destroy;
begin
  FServer.Active := False;
  FServer.Free;
  FTokens.Free;
  FLock.Free;
  inherited;
end;

function TProtectedServer.URL: string;
begin
  Result := Format('http://127.0.0.1:%d/mcp', [FServer.Bindings[0].Port]);
end;

function TProtectedServer.Seen: string;
begin
  FLock.Enter;
  try
    Result := string.Join('|', FTokens.ToStringArray);
  finally
    FLock.Leave;
  end;
end;

procedure TProtectedServer.ParseAuthentication(AContext: TIdContext; const AAuthType, AAuthData: string;
  var VUsername, VPassword: string; var VHandled: Boolean);
begin
  VHandled := True;
end;

procedure TProtectedServer.Command(AContext: TIdContext; ARequestInfo: TIdHTTPRequestInfo;
  AResponseInfo: TIdHTTPResponseInfo);
var
  LToken, LChallenge: string;
begin
  LToken := ARequestInfo.RawHeaders.Values['Authorization'];
  FLock.Enter;
  try
    FTokens.Add(LToken);
  finally
    FLock.Leave;
  end;

  if LToken = 'Bearer ' + GOOD_TOKEN then
  begin
    AResponseInfo.CustomHeaders.Values['Mcp-Session-Id'] := 'session-1';
    AResponseInfo.ContentType := 'application/json';
    AResponseInfo.ContentText := '{"jsonrpc":"2.0","id":1,"result":{}}';
    Exit;
  end;

  AResponseInfo.ResponseNo := Status;
  for LChallenge in Challenges do
    AResponseInfo.CustomHeaders.AddValue('WWW-Authenticate', LChallenge);
  if RefusalBody <> '' then
  begin
    AResponseInfo.ContentType := 'application/json';
    AResponseInfo.ContentText := RefusalBody;
  end;
end;

{ TFakeAuthorizer }

constructor TFakeAuthorizer.Create(const ATokens: TArray<string>);
begin
  inherited Create;
  FTokens := ATokens;
end;

function TFakeAuthorizer.AccessToken(const AResourceURL: string; const ACancelled: TMCPCancelCheck): string;
begin
  if Failure <> '' then
    raise EJRPCClientError.Create(Failure);
  Result := FTokens[FIndex];
end;

function TFakeAuthorizer.HandleChallenge(const AChallenge: TMCPAuthChallenge;
  const ACancelled: TMCPCancelCheck): Boolean;
begin
  Challenges := Challenges + [AChallenge];
  if Assigned(OnChallenge) then
    OnChallenge(ACancelled);
  Result := FIndex < High(FTokens);
  if Result then
    Inc(FIndex);
end;

{ TMCPAuthChallengeTest }

procedure TMCPAuthChallengeTest.TestOurOwnChallenge;
var
  LChallenge: TMCPAuthChallenge;
begin
  LChallenge := TMCPAuthChallenge.Parse('Bearer realm="mcp", ' +
    'resource_metadata="https://mcp.example.com/.well-known/oauth-protected-resource/mcp", scope="read write", ' +
    'error="insufficient_scope", error_description="needs more"');

  Assert.IsTrue(LChallenge.HasBearer);
  Assert.AreEqual('mcp', LChallenge.Realm);
  Assert.AreEqual('https://mcp.example.com/.well-known/oauth-protected-resource/mcp', LChallenge.ResourceMetadata);
  Assert.AreEqual('read,write', string.Join(',', LChallenge.Scopes));
  Assert.IsTrue(LChallenge.IsInsufficientScope);
  Assert.AreEqual('needs more', LChallenge.ErrorDescription);
end;

procedure TMCPAuthChallengeTest.TestQuotedText;
var
  LChallenge: TMCPAuthChallenge;
begin
  LChallenge := TMCPAuthChallenge.Parse('Bearer error_description="a, \"b\"=c \\ d", error="invalid_token"');
  Assert.AreEqual('a, "b"=c \ d', LChallenge.ErrorDescription);
  Assert.AreEqual('invalid_token', LChallenge.Error);
end;

procedure TMCPAuthChallengeTest.TestUnquotedAndSpaced;
var
  LChallenge: TMCPAuthChallenge;
begin
  // Names in any case, blanks around the equals sign; the first of two stands
  LChallenge := TMCPAuthChallenge.Parse('bearer Error=invalid_token , SCOPE = "a" , scope="b"');
  Assert.AreEqual('invalid_token', LChallenge.Error);
  Assert.AreEqual('a', LChallenge.Scope);
end;

procedure TMCPAuthChallengeTest.TestOtherSchemesAround;
var
  LChallenge: TMCPAuthChallenge;
begin
  LChallenge := TMCPAuthChallenge.Parse(
    'Negotiate, NTLM TlRMTVNTUAAC==, Basic realm="basic", Bearer scope="a", error="x", Digest realm="digest", nonce="n"');
  Assert.IsTrue(LChallenge.HasBearer);
  Assert.AreEqual('a', LChallenge.Scope);
  Assert.AreEqual('x', LChallenge.Error);
  Assert.AreEqual('', LChallenge.Realm);
end;

procedure TMCPAuthChallengeTest.TestSchemeInsideString;
begin
  Assert.IsFalse(TMCPAuthChallenge.Parse('Basic realm="x, Bearer scope=evil"').HasBearer);
end;

procedure TMCPAuthChallengeTest.TestBareBearer;
var
  LChallenge: TMCPAuthChallenge;
begin
  LChallenge := TMCPAuthChallenge.Parse('Bearer');
  Assert.IsTrue(LChallenge.HasBearer);
  Assert.AreEqual(0, Integer(Length(LChallenge.Scopes)));
end;

procedure TMCPAuthChallengeTest.TestNoBearer(const AHeader: string);
begin
  Assert.IsFalse(TMCPAuthChallenge.Parse(AHeader).HasBearer);
end;

procedure TMCPAuthChallengeTest.TestMalformedEnds(const AHeader: string);
begin
  Assert.StartsWith('oops', TMCPAuthChallenge.Parse(AHeader).Error);
end;

{ TMCPHTTPAuthorizerTest }

procedure TMCPHTTPAuthorizerTest.Setup;
begin
  FServer := TProtectedServer.Create;
  FTransport := TMCPHTTPTransport.Create(FServer.URL);
  FKeep := FTransport;
end;

procedure TMCPHTTPAuthorizerTest.TearDown;
begin
  FTransport := nil;
  // The authorizer goes with it
  FKeep := nil;
  FAuthorizer := nil;
  FreeAndNil(FServer);
end;

procedure TMCPHTTPAuthorizerTest.Authorize(const ATokens: TArray<string>);
begin
  FAuthorizer := TFakeAuthorizer.Create(ATokens);
  FTransport.Authorizer := FAuthorizer;
end;

function TMCPHTTPAuthorizerTest.Post: string;
begin
  Result := FTransport.SendAndReceive(REQUEST);
end;

function TMCPHTTPAuthorizerTest.StatusOf(const ACall: TProc): Integer;
begin
  Result := 0;
  try
    ACall();
  except
    on E: EMCPHTTPStatusError do
      Result := E.StatusCode;
  end;
end;

procedure TMCPHTTPAuthorizerTest.TestTokenIsSent;
begin
  Authorize(['good']);
  Assert.Contains(Post, '"result"');
  Assert.AreEqual('Bearer good', FServer.Seen);
  Assert.AreEqual(0, Integer(Length(FAuthorizer.Challenges)));
end;

procedure TMCPHTTPAuthorizerTest.TestRetryAfterChallenge;
var
  LFrames: Integer;
begin
  FServer.Challenges := ['Bearer realm="mcp", scope="read", resource_metadata="https://x.example.com/meta"'];
  Authorize(['', 'old', 'good']);

  LFrames := 0;
  FTransport.SendAndReceiveFrames(REQUEST,
    function(const AJSON: string): Boolean
    begin
      Inc(LFrames);
      Result := True;
    end);

  Assert.AreEqual(1, LFrames);
  Assert.AreEqual('|Bearer old|Bearer good', FServer.Seen);
  Assert.AreEqual(2, Integer(Length(FAuthorizer.Challenges)));
  Assert.AreEqual('', FAuthorizer.Challenges[0].Token);
  Assert.AreEqual('old', FAuthorizer.Challenges[1].Token);
  Assert.AreEqual(401, FAuthorizer.Challenges[1].StatusCode);
  Assert.AreEqual(FServer.URL, FAuthorizer.Challenges[1].ResourceURL);
  Assert.AreEqual('read', FAuthorizer.Challenges[1].Scope);
  Assert.AreEqual('https://x.example.com/meta', FAuthorizer.Challenges[1].ResourceMetadata);
  Assert.IsTrue(FAuthorizer.Challenges[1].Interactive);
end;

procedure TMCPHTTPAuthorizerTest.TestChallengeWithoutHeader;
begin
  // The well-known URLs are still there to be tried
  FServer.Challenges := [];
  Authorize(['', 'good']);
  Post;
  Assert.AreEqual(1, Integer(Length(FAuthorizer.Challenges)));
  Assert.IsFalse(FAuthorizer.Challenges[0].HasBearer);
end;

procedure TMCPHTTPAuthorizerTest.TestChallengesOnSeveralLines;
begin
  FServer.Challenges := ['Basic realm="basic"', 'Bearer realm="mcp", scope="read"'];
  Authorize(['', 'good']);
  Post;
  Assert.AreEqual('mcp', FAuthorizer.Challenges[0].Realm);
  Assert.AreEqual('read', FAuthorizer.Challenges[0].Scope);
end;

procedure TMCPHTTPAuthorizerTest.TestRefusalWithJSONRPCBody;
var
  LAnswer: string;
begin
  FServer.RefusalBody := '{"jsonrpc":"2.0","id":1,"error":{"code":-32000,"message":"Unauthorized"}}';
  Authorize(['', 'good']);
  LAnswer := Post;
  Assert.Contains(LAnswer, '"result"');
end;

procedure TMCPHTTPAuthorizerTest.TestInsufficientScope;
begin
  FServer.Status := 403;
  FServer.Challenges := ['Bearer error="insufficient_scope", scope="write"'];
  Authorize(['read-only', 'good']);
  Post;
  Assert.AreEqual(403, FAuthorizer.Challenges[0].StatusCode);
  Assert.AreEqual('write', FAuthorizer.Challenges[0].Scope);
end;

procedure TMCPHTTPAuthorizerTest.TestOtherForbiddenIsFinal;
begin
  FServer.Status := 403;
  Authorize(['old', 'good']);
  Assert.AreEqual(403, StatusOf(procedure begin Post end));
  Assert.AreEqual(0, Integer(Length(FAuthorizer.Challenges)));
end;

procedure TMCPHTTPAuthorizerTest.TestAuthorizerGivesUp;
begin
  Authorize(['old']);
  Assert.AreEqual(401, StatusOf(procedure begin Post end));
  Assert.AreEqual('Bearer old', FServer.Seen);
end;

procedure TMCPHTTPAuthorizerTest.TestRetryLimit;
begin
  Authorize(['1', '2', '3', '4', '5', '6']);
  Assert.AreEqual(401, StatusOf(procedure begin Post end));
  Assert.AreEqual('Bearer 1|Bearer 2|Bearer 3|Bearer 4', FServer.Seen);
  Assert.AreEqual(MCP_HTTP_MAX_CHALLENGES, Integer(Length(FAuthorizer.Challenges)));
end;

procedure TMCPHTTPAuthorizerTest.TestAuthorizerRaises;
begin
  Authorize(['good']);
  FAuthorizer.Failure := 'no token today';
  Assert.WillRaiseWithMessage(procedure begin Post end, EJRPCClientError, 'no token today');
  Assert.AreEqual('', FServer.Seen);
end;

procedure TMCPHTTPAuthorizerTest.TestNotification;
begin
  Authorize(['old', 'good']);
  FTransport.Send(NOTIFICATION);
  Assert.AreEqual('Bearer old|Bearer good', FServer.Seen);
  Assert.IsFalse(FAuthorizer.Challenges[0].Interactive);
end;

procedure TMCPHTTPAuthorizerTest.TestLegacyMode;
begin
  FTransport.SetLegacy(True);
  Authorize(['old', 'good']);
  Post;
  Assert.AreEqual('session-1', FTransport.LegacySessionId);
  FTransport.EndLegacySession;
  Assert.AreEqual('Bearer old|Bearer good|Bearer good', FServer.Seen);
end;

procedure TMCPHTTPAuthorizerTest.TestLegacySessionEndNeverRaises;
begin
  FTransport.SetLegacy(True);
  Authorize(['good']);
  Post;

  FAuthorizer.Failure := 'no token today';
  FTransport.EndLegacySession;
  Assert.AreEqual('', FTransport.LegacySessionId);
end;

procedure TMCPHTTPAuthorizerTest.TestTokenAndAuthorizerRefused;
begin
  Authorize(['good']);
  FTransport.Token := 'fixed';
  Assert.WillRaise(procedure begin Post end, EJRPCClientError);
  Assert.AreEqual('', FServer.Seen);
end;

procedure TMCPHTTPAuthorizerTest.TestHeaderAndAuthorizerRefused;
begin
  Authorize(['']);
  FTransport.Headers.Add('Authorization=Basic dXNlcjpwYXNz');
  Assert.WillRaise(procedure begin Post end, EJRPCClientError);
end;

procedure TMCPHTTPAuthorizerTest.TestCancelDuringChallenge;
var
  LClient: TMCPClient;
  LWaiting: TEvent;
  LThread: TThread;
  LNoticed: Boolean;
begin
  Authorize(['old', 'good']);
  LNoticed := False;
  LWaiting := TEvent.Create;
  LClient := TMCPClient.Create(FTransport);
  try
    LClient.Protocol := TMCPClientProtocol.Modern;
    FAuthorizer.OnChallenge :=
      procedure(ACancelled: TMCPCancelCheck)
      var
        LIndex: Integer;
      begin
        LWaiting.SetEvent;
        // The user is looking at the login page
        for LIndex := 1 to 500 do
        begin
          if ACancelled() then
          begin
            LNoticed := True;
            Exit;
          end;
          Sleep(10);
        end;
      end;

    LThread := TThread.CreateAnonymousThread(
      procedure
      begin
        LWaiting.WaitFor(5000);
        LClient.Cancel;
      end);
    LThread.FreeOnTerminate := False;
    try
      LThread.Start;
      Assert.WillRaise(procedure begin LClient.Connect end, EMCPClientCancelledError);
      LThread.WaitFor;
    finally
      LThread.Free;
    end;

    Assert.IsTrue(LNoticed, 'the authorizer was not told');
    // Not sent again, though the authorizer had a good token by then
    Assert.AreEqual('Bearer old', FServer.Seen);
  finally
    LClient.Free;
    LWaiting.Free;
  end;
end;

{ TMCPAuthorizerServerTest }

procedure TMCPAuthorizerServerTest.Setup;
var
  LBinding: TIdSocketHandle;
begin
  FServer := TMCPIndyServer.CreateMCPServer(nil);
  FServer.MCPServer.Plugin.Configure<IOAuthConfig>
    .SetResource('https://mcp.example.com/mcp')
    .AddAuthorizationServer('https://idp.example.com')
    .AddScopesSupported('read')
    .SetTokenValidatorClass(TStubTokenValidator)
  .ApplyConfig;
  FServer.MCPServer.Plugin.Configure<IMCPConfig>
    .Server
      .SetName('protected-server')
      .SetVersion('1.0')
    .BackToMCP
    .Tools
      .RegisterClass(TClientTestTools)
    .BackToMCP
  .ApplyConfig;

  LBinding := FServer.Bindings.Add;
  LBinding.IP := '127.0.0.1';
  LBinding.Port := 0;
  FServer.Active := True;
end;

procedure TMCPAuthorizerServerTest.TearDown;
begin
  FServer.Active := False;
  FreeAndNil(FServer);
end;

function TMCPAuthorizerServerTest.URL: string;
begin
  Result := Format('http://127.0.0.1:%d/mcp', [FServer.Bindings[0].Port]);
end;

procedure TMCPAuthorizerServerTest.TestConnectAndCall;
var
  LTransport: TMCPHTTPTransport;
  LAuthorizer: TFakeAuthorizer;
  LClient: TMCPClient;
  LTools: TMCPTools;
begin
  LAuthorizer := TFakeAuthorizer.Create(['', 'expired', TStubTokenValidator.GoodToken]);
  LTransport := TMCPHTTPTransport.Create(URL);
  LTransport.Authorizer := LAuthorizer;
  LClient := TMCPClient.Create(LTransport);
  try
    LClient.Connect;
    Assert.AreEqual('protected-server', LClient.ServerInfo.Name);
    Assert.IsFalse(LClient.IsLegacy);

    LTools := LClient.ListTools;
    try
      Assert.IsTrue(LTools.Count > 0);
    finally
      LTools.Free;
    end;

    Assert.AreEqual(2, Integer(Length(LAuthorizer.Challenges)));
    Assert.AreEqual('https://mcp.example.com/.well-known/oauth-protected-resource/mcp',
      LAuthorizer.Challenges[0].ResourceMetadata);
    Assert.AreEqual('read', LAuthorizer.Challenges[0].Scope);
    Assert.AreEqual('', LAuthorizer.Challenges[0].Error);
    Assert.AreEqual('invalid_token', LAuthorizer.Challenges[1].Error);
  finally
    LClient.Free;
  end;
end;

procedure TMCPAuthorizerServerTest.TestRefusedWithoutAuthorizer;
var
  LClient: TMCPClient;
begin
  LClient := TMCPClient.Create(TMCPHTTPTransport.Create(URL));
  try
    Assert.WillRaise(procedure begin LClient.Connect end, EMCPHTTPStatusError);
  finally
    LClient.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TMCPAuthChallengeTest);
  TDUnitX.RegisterTestFixture(TMCPHTTPAuthorizerTest);
  TDUnitX.RegisterTestFixture(TMCPAuthorizerServerTest);

end.
