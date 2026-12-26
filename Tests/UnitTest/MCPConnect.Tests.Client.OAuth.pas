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
///   TMCPOAuthAuthorizer and TMCPLoopbackLogin against an authorization server that checks what it is sent, and that can
///   be made to misbehave.
/// </summary>
unit MCPConnect.Tests.Client.OAuth;

interface

{$SCOPEDENUMS ON}

uses
  System.SysUtils, System.Classes, System.SyncObjs, System.JSON, System.Generics.Collections,

  DUnitX.TestFramework,

  IdSocketHandle, IdContext, IdCustomHTTPServer, IdHTTPServer,

  MCPConnect.Transport.Indy,
  MCPConnect.Client,
  MCPConnect.Client.Auth,
  MCPConnect.Client.Auth.Loopback,
  MCPConnect.Client.Auth.Store,
  MCPConnect.Client.Transport.HTTP;

type
  /// <summary>
  ///   An authorization server, and the metadata of a resource at /mcp, on one loopback port.
  /// </summary>
  TFakeAuthServer = class
  private
    FServer: TIdHTTPServer;
    FLock: TCriticalSection;
    FPaths: TStringList;
    procedure Command(AContext: TIdContext; ARequestInfo: TIdHTTPRequestInfo; AResponseInfo: TIdHTTPResponseInfo);
    procedure ParseAuthentication(AContext: TIdContext; const AAuthType, AAuthData: string;
      var VUsername, VPassword: string; var VHandled: Boolean);
    procedure Authorize(ARequestInfo: TIdHTTPRequestInfo; AResponseInfo: TIdHTTPResponseInfo);
    procedure RegisterClient(ARequestInfo: TIdHTTPRequestInfo; AResponseInfo: TIdHTTPResponseInfo);
    procedure IssueToken(ARequestInfo: TIdHTTPRequestInfo; AResponseInfo: TIdHTTPResponseInfo);
  public const
    CODE = 'the-code';
  public
    /// <summary>
    ///   Path to document. A value of "-> URL" is a redirect.
    /// </summary>
    Documents: TDictionary<string, string>;

    /// <summary>
    ///   Added to the redirect of /authorize, after code and state.
    /// </summary>
    ExtraAnswer: string;

    /// <summary>
    ///   Sent instead of the code when not empty: "error=...".
    /// </summary>
    Refusal: string;

    /// <summary>
    ///   The answer of /token when the request is right.
    /// </summary>
    TokenAnswer: string;

    /// <summary>
    ///   The refresh token /token takes, and its answer: the next one in the array each time, the last one for good.
    /// </summary>
    RefreshToken: string;
    RefreshAnswers: TArray<string>;
    RefreshStatus: Integer;
    RefreshError: string;
    Refreshes: Integer;
    OnRefresh: TProc;

    /// <summary>
    ///   What /register was sent last, and how often. It answers with the client id "dyn-1", "dyn-2"..., with
    ///   RegisterExtra added to the object; or with RegisterError and a 400.
    /// </summary>
    Registered: string;
    Registrations: Integer;
    RegisterExtra: string;
    RegisterError: string;

    /// <summary>
    ///   What the last requests to /authorize and /token carried.
    /// </summary>
    Asked: TDictionary<string, string>;
    Redeemed: TDictionary<string, string>;
    TokenAuthorization: string;

    constructor Create;
    destructor Destroy; override;

    function URL(const APath: string = ''): string;
    procedure OfferRegistration;

    /// <summary>
    ///   How many requests had APath.
    /// </summary>
    function Hits(const APath: string): Integer;

    /// <summary>
    ///   Replaces ACut with APaste in the document at APath.
    /// </summary>
    procedure Change(const APath, ACut, APaste: string);
  end;

  /// <summary>
  ///   A user who agrees at once: follows the login page as far as the redirect, without a browser.
  /// </summary>
  TFakeLoginAgent = class(TInterfacedObject, IMCPLoginAgent)
  public
    Logins: Integer;

    /// <summary>
    ///   Changes the query that comes back.
    /// </summary>
    Tamper: TFunc<string, string>;

    /// <summary>
    ///   Milliseconds the user takes.
    /// </summary>
    Delay: Integer;
    RedirectURI: string;

    /// <summary>
    ///   What Start was given last.
    /// </summary>
    Registered: string;
    constructor Create;
    function Start(const ARedirectURI: string): IMCPLoginSession;
  end;

  /// <summary>
  ///   A store in memory, which outlives the authorizers.
  /// </summary>
  TFakeStore = class(TInterfacedObject, IMCPTokenStore)
  public
    Values: TDictionary<string, string>;
    Broken: Boolean;
    constructor Create;
    destructor Destroy; override;
    function Load(const AKey: string): string;
    procedure Save(const AKey, AValue: string);
    procedure Delete(const AKey: string);
  end;

  [TestFixture]
  TMCPOAuthURLTest = class
  public
    [Test]
    [TestCase('https', 'https://auth.example.com/authorize?x=1,https://mcp.example.com/mcp')]
    [TestCase('loopback', 'http://127.0.0.1:81/a,http://localhost:80/mcp')]
    [TestCase('ipv6', 'http://[::1]:81/a,http://127.0.0.1/mcp')]
    procedure TestAccepted(const AURL, AServer: string);

    [Test]
    [TestCase('http', 'http://auth.example.com/a,https://mcp.example.com/mcp')]
    [TestCase('loopback for a remote server', 'http://127.0.0.1/a,https://mcp.example.com/mcp')]
    [TestCase('not quite loopback', 'http://127.0.0.1.example.com/a,http://127.0.0.1/mcp')]
    [TestCase('file', 'file:///c:/windows/notepad.exe,http://127.0.0.1/mcp')]
    [TestCase('program', 'calc.exe,http://127.0.0.1/mcp')]
    [TestCase('javascript', 'javascript:alert(1),http://127.0.0.1/mcp')]
    [TestCase('quote', 'https://auth.example.com/" --flag,https://mcp.example.com/mcp')]
    [TestCase('user', 'https://user:pw@auth.example.com/a,https://mcp.example.com/mcp')]
    [TestCase('empty', ',https://mcp.example.com/mcp')]
    procedure TestRefused(const AURL, AServer: string);

    [Test]
    [TestCase('same', 'https://a.example.com/mcp,https://a.example.com/mcp,True')]
    [TestCase('origin', 'https://a.example.com,https://a.example.com/mcp,True')]
    [TestCase('origin with slash', 'https://A.example.com:443/,https://a.example.com/mcp,True')]
    [TestCase('parent', 'https://a.example.com/api,https://a.example.com/api/mcp,True')]
    [TestCase('half a segment', 'https://a.example.com/ap,https://a.example.com/api,False')]
    [TestCase('child', 'https://a.example.com/api/mcp,https://a.example.com/api,False')]
    [TestCase('host', 'https://b.example.com/mcp,https://a.example.com/mcp,False')]
    [TestCase('port', 'https://a.example.com:8443/mcp,https://a.example.com/mcp,False')]
    [TestCase('scheme', 'http://a.example.com/mcp,https://a.example.com/mcp,False')]
    [TestCase('fragment', 'https://a.example.com/mcp#x,https://a.example.com/mcp,False')]
    [TestCase('empty', ',https://a.example.com/mcp,False')]
    procedure TestCovers(const AResource, AServer: string; AExpected: Boolean);

    [Test]
    procedure TestResourceMetadataURLs;
    [Test]
    procedure TestQueryRoundTrip;
    [Test]
    procedure TestQueryMalformed;
    [Test]
    procedure TestPkceOfTheRFC;
    [Test]
    procedure TestPkceIsNew;
  end;

  [TestFixture]
  TMCPOAuthAuthorizerTest = class
  private
    FAuth: TFakeAuthServer;
    FAgent: TFakeLoginAgent;
    FAuthorizer: TMCPOAuthAuthorizer;
    FKeep: IMCPAuthorizer;
    FChallenge: TMCPAuthChallenge;
    FStore: TFakeStore;
    FKeepStore: IMCPTokenStore;
    FKeepAgent: IMCPLoginAgent;
    FTrace: string;

    /// <summary>
    ///   Another run of the application: what is not in the store is lost.
    /// </summary>
    procedure NewRun(AKnownClient: Boolean = True);
    procedure CollectTrace;
    function Handle: Boolean;
    function Token: string;

    /// <summary>
    ///   Signs in for a token that lasts ALifetime seconds and comes with the refresh token "r1".
    /// </summary>
    procedure LoginWithRefresh(ALifetime: Integer);

    /// <summary>
    ///   An authorizer without a client id, and a server that registers clients.
    /// </summary>
    procedure UseRegistration;
    procedure AskForScope(const AScope: string);
    procedure AssertFails(AStage: TMCPAuthStage; const AMessage: string; const AOAuthError: string = '');
  private const
    RESOURCE_DOC = '/.well-known/oauth-protected-resource/mcp';
    SERVER_DOC = '/.well-known/oauth-authorization-server';
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestLogin;
    [Test]
    procedure TestScopesOfTheChallenge;
    [Test]
    procedure TestNoScopes;
    [Test]
    procedure TestResourceMetadataOfTheChallenge;
    [Test]
    procedure TestResourceMetadataAtTheRoot;
    [Test]
    procedure TestOpenIDDiscovery;
    [Test]
    procedure TestIssuerTrailingSlash;
    [Test]
    procedure TestServerWithAClientIsPreferred;
    [Test]
    procedure TestSelectServer;
    [Test]
    procedure TestSelectServerNotListed;
    [Test]
    procedure TestClientSecretBasic;
    [Test]
    procedure TestClientSecretPost;

    // Discovery that must not be trusted
    [Test]
    procedure TestNoResourceMetadata;
    [Test]
    procedure TestResourceMetadataRedirected;
    [Test]
    procedure TestResourceMetadataTooLarge;
    [Test]
    procedure TestOtherResource;
    [Test]
    procedure TestNoAuthorizationServers;
    [Test]
    procedure TestIssuerMismatch;
    [Test]
    procedure TestServerMetadataRedirected;
    [Test]
    procedure TestNoPkce;
    [Test]
    procedure TestPlainPkceOnly;
    [Test]
    procedure TestEndpointNotForABrowser;
    [Test]
    procedure TestNoClient;

    // Getting a client id
    [Test]
    procedure TestRegister;
    [Test]
    procedure TestRegisterOnce;
    [Test]
    procedure TestRegisterAgainForAnotherRedirect;
    [Test]
    procedure TestRegisterAgainForMoreScopes;
    [Test]
    procedure TestRegisterAgainAfterAFailure;
    [Test]
    procedure TestRegistrationIsKeptWhenTheUserRefuses;
    [Test]
    procedure TestRegisterAgainWhenForgotten;
    [Test]
    procedure TestRegisterWithSecret;
    [Test]
    procedure TestRegisterRefused;
    [Test]
    procedure TestRegisterWithoutClientId;
    [Test]
    procedure TestRegistrationEndpointIsChecked;
    [Test]
    procedure TestKnownClientComesFirst;
    [Test]
    procedure TestMetadataURL;
    [Test]
    procedure TestMetadataURLNotSupported;
    [Test]
    procedure TestMetadataURLIsMissing;
    [Test]
    [TestCase('http', 'http://example.com/client.json')]
    [TestCase('no path', 'https://example.com')]
    [TestCase('root', 'https://example.com/')]
    [TestCase('fragment', 'https://example.com/client.json#x')]
    [TestCase('dots', 'https://example.com/a/../client.json')]
    [TestCase('user', 'https://me@example.com/client.json')]
    procedure TestMetadataURLInvalid(const AURL: string);

    // Answers that must not be trusted
    [Test]
    procedure TestStateMismatch;
    [Test]
    procedure TestIssAccepted;
    [Test]
    procedure TestIssMismatch;
    [Test]
    procedure TestIssMissing;
    [Test]
    procedure TestIssIsComparedExactly;
    [Test]
    procedure TestUserRefuses;
    [Test]
    procedure TestErrorOfAnotherServerIsNotShown;
    [Test]
    procedure TestNoCode;

    // The token
    [Test]
    procedure TestTokenRefused;
    [Test]
    [TestCase('no token', '{"token_type":"Bearer"}', '|')]
    [TestCase('another type', '{"access_token":"t","token_type":"DPoP"}', '|')]
    [TestCase('line break', '{"access_token":"t\r\nX-Evil: 1","token_type":"Bearer"}', '|')]
    procedure TestTokenUnusable(const AAnswer: string);
    [Test]
    procedure TestTokenExpires;
    [Test]
    procedure TestTokenIsForOneServer;
    [Test]
    procedure TestLogout;
    [Test]
    procedure TestFreshTokenRejected;
    [Test]
    procedure TestRenewedInTheMeantime;
    [Test]
    procedure TestInteractiveOff;
    [Test]
    procedure TestNotificationDoesNotWaitForTheUser;

    // Renewing it
    [Test]
    procedure TestRefreshWhenExpired;
    [Test]
    procedure TestRefreshBeforeItExpires;
    [Test]
    procedure TestRefreshWhenRefused;
    [Test]
    procedure TestRefreshWithoutTheUser;
    [Test]
    procedure TestRefreshTokenRotates;
    [Test]
    procedure TestRefreshTokenIsKept;
    [Test]
    procedure TestRefreshRefused;
    [Test]
    procedure TestRefreshFailsForNow;
    [Test]
    procedure TestRefreshFailsWhileStillValid;
    [Test]
    procedure TestRefreshedTokenRefused;
    [Test]
    procedure TestRefreshWithSecret;
    [Test]
    procedure TestOneRefreshForManyCalls;
    [Test]
    procedure TestLogoutDuringRefresh;
    [Test]
    procedure TestOfflineAccess;
    [Test]
    procedure TestOfflineAccessNotOnItsOwn;

    // Keeping it
    [Test]
    procedure TestStoredToken;
    [Test]
    procedure TestStoredTokenExpired;
    [Test]
    procedure TestStoredTokenRefused;
    [Test]
    procedure TestStoreAfterRefresh;
    [Test]
    procedure TestStoreSharedWithAnotherProcess;
    [Test]
    procedure TestStoreAfterLogout;
    [Test]
    procedure TestStoredRegistration;
    [Test]
    procedure TestStoredRegistrationIsDropped;
    [Test]
    procedure TestStoreIsBroken;
    [Test]
    [TestCase('garbage', '"token_endpoint"|x', '|')]
    [TestCase('not JSON', '{|', '|')]
    [TestCase('endpoint', '127.0.0.1|evil.example.com', '|')]
    procedure TestStoredTokenUnusable(const ACut, APaste: string);

    [Test]
    procedure TestTraceHasNoSecrets;
    [Test]
    procedure TestTraceOfARegistration;

    // Asking for more scopes
    [Test]
    procedure TestStepUp;
    [Test]
    procedure TestStepUpOnlyOnce;
    [Test]
    procedure TestStepUpRefusedByTheUser;
    [Test]
    procedure TestStepUpWithoutScopes;
    [Test]
    procedure TestStepUpIsKeptByTheNextLogin;
    [Test]
    procedure TestNotInteractive;
    [Test]
    procedure TestCancelled;
    [Test]
    procedure TestOneLoginForManyCalls;
  end;

  [TestFixture]
  TMCPLoopbackLoginTest = class
  private
    FQuery: string;
    function Answer(const ALogin: TMCPLoopbackLogin; const AVisit: TProc<string>; ATimeout: Cardinal = 5000): string;
  public
    [Test]
    procedure TestAnswer;
    [Test]
    procedure TestStrangersAreIgnored;
    [Test]
    procedure TestTimeout;
    [Test]
    procedure TestCancel;
    [Test]
    procedure TestRedirectURI;
    [Test]
    procedure TestHostHasToBeLoopback;
    [Test]
    procedure TestPortInUse;
    [Test]
    procedure TestPortIsKept;
  end;

  [TestFixture]
  TMCPProtectedFileStoreTest = class
  private
    FFileName: string;
    FStore: IMCPTokenStore;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;
    [Test]
    procedure TestRoundTrip;
    [Test]
    procedure TestFileIsEncrypted;
    [Test]
    procedure TestDamagedFile;
    [Test]
    procedure TestLockedFileIsNotReplaced;
  end;

  /// <summary>
  ///   Everything together: TMCPClient, the loopback login, and a protected server of this library.
  /// </summary>
  [TestFixture]
  TMCPOAuthEndToEndTest = class
  public
    [Test]
    [TestCase('with a client id', 'True')]
    [TestCase('registering', 'False')]
    procedure TestConnect(AKnown: Boolean);
  end;

implementation

uses
  System.Math, System.IOUtils, System.Net.HttpClient, System.Net.URLClient,

  JRPC.Core,

  MCPConnect.Configuration.MCP,
  MCPConnect.Configuration.Auth,
  MCPConnect.MCP.Types.Tools,
  MCPConnect.Tests.Client,
  MCPConnect.Tests.Transport.OAuth;

function Never: TMCPCancelCheck;
begin
  Result :=
    function: Boolean
    begin
      Result := False;
    end;
end;

/// <summary>
///   GETs AURL without following a redirect; returns the status, and the Location in ALocation.
/// </summary>
function Visit(const AURL: string; out ALocation: string): Integer;
var
  LHTTP: THTTPClient;
  LResponse: IHTTPResponse;
begin
  LHTTP := THTTPClient.Create;
  try
    LHTTP.HandleRedirects := False;
    LResponse := LHTTP.Get(AURL);
    ALocation := LResponse.HeaderValue['Location'];
    Result := LResponse.StatusCode;
  finally
    LHTTP.Free;
  end;
end;

{ TFakeAuthServer }

constructor TFakeAuthServer.Create;
var
  LBinding: TIdSocketHandle;
begin
  inherited Create;
  FLock := TCriticalSection.Create;
  FPaths := TStringList.Create;
  Documents := TDictionary<string, string>.Create;
  Asked := TDictionary<string, string>.Create;
  Redeemed := TDictionary<string, string>.Create;

  RefreshError := 'invalid_grant';
  FServer := TIdHTTPServer.Create(nil);
  FServer.OnCommandGet := Command;
  FServer.OnParseAuthentication := ParseAuthentication;
  LBinding := FServer.Bindings.Add;
  LBinding.IP := '127.0.0.1';
  LBinding.Port := 0;
  FServer.Active := True;

  TokenAnswer := '{"access_token":"good","token_type":"Bearer","expires_in":3600}';
  Documents.Add('/.well-known/oauth-protected-resource/mcp',
    Format('{"resource":"%s","authorization_servers":["%s"],"scopes_supported":["read","write"]}', [URL('/mcp'), URL]));
  Documents.Add('/.well-known/oauth-authorization-server',
    Format('{"issuer":"%s","authorization_endpoint":"%0:s/authorize","token_endpoint":"%0:s/token",' +
      '"code_challenge_methods_supported":["S256"]}', [URL]));
end;

destructor TFakeAuthServer.Destroy;
begin
  FServer.Active := False;
  FServer.Free;
  Redeemed.Free;
  Asked.Free;
  Documents.Free;
  FPaths.Free;
  FLock.Free;
  inherited;
end;

function TFakeAuthServer.URL(const APath: string): string;
begin
  Result := Format('http://127.0.0.1:%d%s', [FServer.Bindings[0].Port, APath]);
end;

procedure TFakeAuthServer.OfferRegistration;
begin
  Change('/.well-known/oauth-authorization-server', '{', Format('{"registration_endpoint":"%s",', [URL('/register')]));
end;

function TFakeAuthServer.Hits(const APath: string): Integer;
var
  LPath: string;
begin
  Result := 0;
  FLock.Enter;
  try
    for LPath in FPaths do
      if LPath = APath then
        Inc(Result);
  finally
    FLock.Leave;
  end;
end;

procedure TFakeAuthServer.Change(const APath, ACut, APaste: string);
begin
  Assert.Contains(Documents[APath], ACut);
  Documents[APath] := Documents[APath].Replace(ACut, APaste);
end;

procedure TFakeAuthServer.ParseAuthentication(AContext: TIdContext; const AAuthType, AAuthData: string;
  var VUsername, VPassword: string; var VHandled: Boolean);
begin
  VHandled := True;
end;

procedure TFakeAuthServer.Command(AContext: TIdContext; ARequestInfo: TIdHTTPRequestInfo;
  AResponseInfo: TIdHTTPResponseInfo);
var
  LDocument: string;
begin
  FLock.Enter;
  try
    FPaths.Add(ARequestInfo.Document);

    if ARequestInfo.Document = '/authorize' then
      Authorize(ARequestInfo, AResponseInfo)
    else if ARequestInfo.Document = '/register' then
      RegisterClient(ARequestInfo, AResponseInfo)
    else if ARequestInfo.Document = '/token' then
      IssueToken(ARequestInfo, AResponseInfo)
    else if not Documents.TryGetValue(ARequestInfo.Document, LDocument) then
      AResponseInfo.ResponseNo := 404
    else if LDocument.StartsWith('-> ') then
      AResponseInfo.Redirect(LDocument.Substring(3))
    else
    begin
      AResponseInfo.ContentType := 'application/json';
      AResponseInfo.ContentText := LDocument;
    end;
  finally
    FLock.Leave;
  end;
end;

procedure TFakeAuthServer.Authorize(ARequestInfo: TIdHTTPRequestInfo; AResponseInfo: TIdHTTPResponseInfo);
var
  LAnswer: string;
begin
  Asked.Free;
  Asked := TMCPOAuthURL.ParseQuery(ARequestInfo.QueryParams);

  LAnswer := 'code=' + CODE;
  if Refusal <> '' then
    LAnswer := Refusal;
  AResponseInfo.Redirect(Asked['redirect_uri'] + '?' + LAnswer + '&state=' + TMCPOAuthURL.Encode(Asked['state']) +
    ExtraAnswer);
end;

procedure TFakeAuthServer.RegisterClient(ARequestInfo: TIdHTTPRequestInfo; AResponseInfo: TIdHTTPResponseInfo);
var
  LBody: TStringStream;
begin
  LBody := TStringStream.Create('', TEncoding.UTF8);
  try
    ARequestInfo.PostStream.Position := 0;
    LBody.CopyFrom(ARequestInfo.PostStream, ARequestInfo.PostStream.Size);
    Registered := LBody.DataString;
  finally
    LBody.Free;
  end;
  Inc(Registrations);

  AResponseInfo.ContentType := 'application/json';
  if RegisterError <> '' then
  begin
    AResponseInfo.ResponseNo := 400;
    AResponseInfo.ContentText := RegisterError;
    Exit;
  end;
  AResponseInfo.ResponseNo := 201;
  AResponseInfo.ContentText := Format('{"client_id":"dyn-%d"%s}', [Registrations, RegisterExtra]);
end;

procedure TFakeAuthServer.IssueToken(ARequestInfo: TIdHTTPRequestInfo; AResponseInfo: TIdHTTPResponseInfo);

  function Param(const AName: string): string;
  begin
    if not Redeemed.TryGetValue(AName, Result) then
      Result := '';
  end;

begin
  // Indy has read the body of a form already: there is no PostStream
  Redeemed.Free;
  Redeemed := TMCPOAuthURL.ParseQuery(ARequestInfo.FormParams);
  TokenAuthorization := ARequestInfo.RawHeaders.Values['Authorization'];

  AResponseInfo.ContentType := 'application/json';
  if Param('grant_type') = 'refresh_token' then
  begin
    Inc(Refreshes);
    if Assigned(OnRefresh) then
      OnRefresh();
    if RefreshStatus <> 0 then
      AResponseInfo.ResponseNo := RefreshStatus
    else if (Param('refresh_token') <> RefreshToken) or (Param('resource') <> Asked['resource']) then
    begin
      AResponseInfo.ResponseNo := 400;
      AResponseInfo.ContentText := Format('{"error":"%s"}', [RefreshError]);
    end
    else
      AResponseInfo.ContentText := RefreshAnswers[Min(Refreshes, Length(RefreshAnswers)) - 1];
  end
  else if (Param('grant_type') <> 'authorization_code') or (Param('code') <> CODE) or
    (Param('redirect_uri') <> Asked['redirect_uri']) or (Param('resource') <> Asked['resource']) or
    (TMCPPkce.ChallengeOf(Param('code_verifier')) <> Asked['code_challenge']) then
  begin
    AResponseInfo.ResponseNo := 400;
    AResponseInfo.ContentText := '{"error":"invalid_grant","error_description":"the code does not match"}';
  end
  else
    AResponseInfo.ContentText := TokenAnswer;
end;

{ TFakeLoginAgent }

type
  TFakeLoginSession = class(TInterfacedObject, IMCPLoginSession)
  private
    FAgent: TFakeLoginAgent;
  public
    function RedirectURI: string;
    function Authorize(const AURL, AState: string; ATimeout: Cardinal; const ACancelled: TMCPCancelCheck): string;
  end;

function TFakeLoginSession.RedirectURI: string;
begin
  Result := FAgent.RedirectURI;
end;

function TFakeLoginSession.Authorize(const AURL, AState: string; ATimeout: Cardinal;
  const ACancelled: TMCPCancelCheck): string;
var
  LLocation: string;
begin
  TInterlocked.Increment(FAgent.Logins);
  Sleep(FAgent.Delay);
  Visit(AURL, LLocation);
  Result := LLocation.Substring(LLocation.IndexOf('?') + 1);
  if Assigned(FAgent.Tamper) then
    Result := FAgent.Tamper(Result);
end;

constructor TFakeStore.Create;
begin
  inherited Create;
  Values := TDictionary<string, string>.Create;
end;

destructor TFakeStore.Destroy;
begin
  Values.Free;
  inherited;
end;

function TFakeStore.Load(const AKey: string): string;
begin
  if Broken then
    raise Exception.Create('no disk');
  if not Values.TryGetValue(AKey, Result) then
    Result := '';
end;

procedure TFakeStore.Save(const AKey, AValue: string);
begin
  if Broken then
    raise Exception.Create('no disk');
  Values.AddOrSetValue(AKey, AValue);
end;

procedure TFakeStore.Delete(const AKey: string);
begin
  if Broken then
    raise Exception.Create('no disk');
  Values.Remove(AKey);
end;

constructor TFakeLoginAgent.Create;
begin
  inherited Create;
  RedirectURI := 'http://127.0.0.1:9/callback';
end;

function TFakeLoginAgent.Start(const ARedirectURI: string): IMCPLoginSession;
var
  LSession: TFakeLoginSession;
begin
  Registered := ARedirectURI;
  LSession := TFakeLoginSession.Create;
  LSession.FAgent := Self;
  Result := LSession;
end;

{ TMCPOAuthURLTest }

procedure TMCPOAuthURLTest.TestAccepted(const AURL, AServer: string);
begin
  Assert.AreEqual('', TMCPOAuthURL.Check(AURL, AServer));
end;

procedure TMCPOAuthURLTest.TestRefused(const AURL, AServer: string);
begin
  Assert.AreNotEqual('', TMCPOAuthURL.Check(AURL, AServer));
end;

procedure TMCPOAuthURLTest.TestCovers(const AResource, AServer: string; AExpected: Boolean);
begin
  Assert.AreEqual(AExpected, TMCPOAuthURL.Covers(AResource, AServer));
end;

procedure TMCPOAuthURLTest.TestResourceMetadataURLs;
begin
  Assert.AreEqual('https://a.example.com/.well-known/oauth-protected-resource/public/mcp|' +
    'https://a.example.com/.well-known/oauth-protected-resource',
    string.Join('|', TMCPOAuthURL.ResourceMetadataURLs('https://a.example.com/public/mcp?x=/1')));
  Assert.AreEqual('https://a.example.com:8443/.well-known/oauth-protected-resource',
    string.Join('|', TMCPOAuthURL.ResourceMetadataURLs('https://a.example.com:8443')));
end;

procedure TMCPOAuthURLTest.TestQueryRoundTrip;
var
  LParams: TDictionary<string, string>;
  LValue: string;
begin
  LValue := 'a b&c=d%/+?' + #$00E8 + #$20AC;
  Assert.AreEqual('a%20b%2B~', TMCPOAuthURL.Encode('a b+~'));

  LParams := TMCPOAuthURL.ParseQuery('x=' + TMCPOAuthURL.Encode(LValue) + '&y=1+2&y=3&z');
  try
    Assert.AreEqual(LValue, LParams['x']);
    Assert.AreEqual('1 2', LParams['y']);
    Assert.AreEqual('', LParams['z']);
  finally
    LParams.Free;
  end;
end;

procedure TMCPOAuthURLTest.TestQueryMalformed;
var
  LParams: TDictionary<string, string>;
begin
  LParams := TMCPOAuthURL.ParseQuery('a=%zz&b=%4&c=%&&=x&d=%FF');
  try
    Assert.AreEqual('%zz', LParams['a']);
    Assert.AreEqual('%4', LParams['b']);
    Assert.AreEqual('%', LParams['c']);
  finally
    LParams.Free;
  end;
end;

procedure TMCPOAuthURLTest.TestPkceOfTheRFC;
begin
  // RFC 7636, appendix B
  Assert.AreEqual('E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM',
    TMCPPkce.ChallengeOf('dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk'));
end;

procedure TMCPOAuthURLTest.TestPkceIsNew;
var
  LFirst, LSecond: TMCPPkce;
begin
  LFirst := TMCPPkce.New;
  LSecond := TMCPPkce.New;
  Assert.AreEqual(43, LFirst.Verifier.Length);
  Assert.AreNotEqual(LFirst.Verifier, LSecond.Verifier);
  Assert.AreEqual(TMCPPkce.ChallengeOf(LFirst.Verifier), LFirst.Challenge);
end;

{ TMCPOAuthAuthorizerTest }

procedure TMCPOAuthAuthorizerTest.Setup;
begin
  FAuth := TFakeAuthServer.Create;
  FAgent := TFakeLoginAgent.Create;
  FKeepAgent := FAgent;
  FStore := TFakeStore.Create;
  FKeepStore := FStore;
  FTrace := '';
  FAuthorizer := TMCPOAuthAuthorizer.Create(FAgent);
  FKeep := FAuthorizer;
  FAuthorizer.AddClient(FAuth.URL, 'my-app');

  FChallenge := Default(TMCPAuthChallenge);
  FChallenge.StatusCode := 401;
  FChallenge.ResourceURL := FAuth.URL('/mcp');
  FChallenge.Interactive := True;
end;

procedure TMCPOAuthAuthorizerTest.TearDown;
begin
  FAuthorizer := nil;
  FKeep := nil;
  FAgent := nil;
  FKeepAgent := nil;
  FStore := nil;
  FKeepStore := nil;
  FreeAndNil(FAuth);
end;

function TMCPOAuthAuthorizerTest.Handle: Boolean;
begin
  Result := FAuthorizer.HandleChallenge(FChallenge, Never());
end;

function TMCPOAuthAuthorizerTest.Token: string;
begin
  Result := FAuthorizer.AccessToken(FChallenge.ResourceURL, Never());
end;

procedure TMCPOAuthAuthorizerTest.LoginWithRefresh(ALifetime: Integer);
begin
  FAuth.TokenAnswer := Format('{"access_token":"first","token_type":"Bearer","expires_in":%d,"refresh_token":"r1"}',
    [ALifetime]);
  FAuth.RefreshToken := 'r1';
  FAuth.RefreshAnswers := ['{"access_token":"renewed","token_type":"Bearer","expires_in":3600}'];
  Assert.IsTrue(Handle);
  Assert.AreEqual(1, FAgent.Logins);
  FChallenge.Token := 'first';
end;

procedure TMCPOAuthAuthorizerTest.UseRegistration;
begin
  FAuthorizer := TMCPOAuthAuthorizer.Create(FAgent);
  FKeep := FAuthorizer;
  FAuthorizer.ClientName := 'My "App"';
  FAuthorizer.LoginInterval := 0;
  FAuth.OfferRegistration;
end;

procedure TMCPOAuthAuthorizerTest.AskForScope(const AScope: string);
begin
  FChallenge.StatusCode := 403;
  FChallenge.Error := 'insufficient_scope';
  FChallenge.Scope := AScope;
  FChallenge.Token := Token;
end;

procedure TMCPOAuthAuthorizerTest.AssertFails(AStage: TMCPAuthStage; const AMessage, AOAuthError: string);
begin
  try
    Handle;
  except
    on E: EMCPAuthorizationError do
    begin
      Assert.AreEqual(AStage, E.Stage, E.Message);
      Assert.Contains(E.Message, AMessage);
      Assert.AreEqual(AOAuthError, E.OAuthError);
      if AStage < TMCPAuthStage.Token then
        Assert.AreEqual(0, FAuth.Hits('/token'), 'the code was sent all the same');
      if AStage < TMCPAuthStage.Login then
        Assert.AreEqual(0, FAgent.Logins, 'the user was asked all the same');
      Exit;
    end;
  end;
  Assert.Fail('no EMCPAuthorizationError');
end;

procedure TMCPOAuthAuthorizerTest.TestLogin;
begin
  Assert.AreEqual('', Token);
  Assert.IsTrue(Handle);
  Assert.AreEqual('good', Token);

  Assert.AreEqual('code', FAuth.Asked['response_type']);
  Assert.AreEqual('my-app', FAuth.Asked['client_id']);
  Assert.AreEqual('S256', FAuth.Asked['code_challenge_method']);
  Assert.AreEqual(FAuth.URL('/mcp'), FAuth.Asked['resource']);
  Assert.AreEqual('read write', FAuth.Asked['scope']);
  Assert.AreEqual('my-app', FAuth.Redeemed['client_id']);
  Assert.AreEqual('', FAuth.TokenAuthorization);
end;

procedure TMCPOAuthAuthorizerTest.TestScopesOfTheChallenge;
begin
  FChallenge.Scope := 'admin';
  Handle;
  Assert.AreEqual('admin', FAuth.Asked['scope']);
end;

procedure TMCPOAuthAuthorizerTest.TestNoScopes;
begin
  FAuth.Change(RESOURCE_DOC, ',"scopes_supported":["read","write"]', '');
  Handle;
  Assert.IsFalse(FAuth.Asked.ContainsKey('scope'));
end;

procedure TMCPOAuthAuthorizerTest.TestResourceMetadataOfTheChallenge;
begin
  FAuth.Documents.Add('/elsewhere', FAuth.Documents[RESOURCE_DOC]);
  FChallenge.ResourceMetadata := FAuth.URL('/elsewhere');
  Assert.IsTrue(Handle);
  Assert.AreEqual(0, FAuth.Hits(RESOURCE_DOC));
end;

procedure TMCPOAuthAuthorizerTest.TestResourceMetadataAtTheRoot;
begin
  FAuth.Documents.Add('/.well-known/oauth-protected-resource', FAuth.Documents[RESOURCE_DOC]);
  FAuth.Documents.Remove(RESOURCE_DOC);
  Assert.IsTrue(Handle);
  Assert.AreEqual(1, FAuth.Hits(RESOURCE_DOC), 'the one with the path comes first');
end;

procedure TMCPOAuthAuthorizerTest.TestOpenIDDiscovery;
begin
  FAuth.Documents.Add('/.well-known/openid-configuration', FAuth.Documents[SERVER_DOC]);
  FAuth.Documents.Remove(SERVER_DOC);
  Assert.IsTrue(Handle);
end;

procedure TMCPOAuthAuthorizerTest.TestIssuerTrailingSlash;
begin
  // What a server of this library advertises for an issuer that ends in a slash
  FAuth.Change(SERVER_DOC, Format('"issuer":"%s"', [FAuth.URL]), Format('"issuer":"%s/"', [FAuth.URL]));
  FAuth.ExtraAnswer := '&iss=' + TMCPOAuthURL.Encode(FAuth.URL('/'));
  Assert.IsTrue(Handle);
end;

procedure TMCPOAuthAuthorizerTest.TestServerWithAClientIsPreferred;
begin
  FAuth.Change(RESOURCE_DOC, '"authorization_servers":[', '"authorization_servers":["https://other.example.com",');
  Assert.IsTrue(Handle);
end;

procedure TMCPOAuthAuthorizerTest.TestSelectServer;
var
  LOffered: Integer;
begin
  FAuth.Change(RESOURCE_DOC, '"authorization_servers":[', '"authorization_servers":["https://other.example.com",');
  LOffered := 0;
  FAuthorizer.OnSelectServer :=
    function(const AIssuers: TArray<string>): string
    begin
      LOffered := Length(AIssuers);
      Result := AIssuers[1];
    end;
  Assert.IsTrue(Handle);
  Assert.AreEqual(2, LOffered);
end;

procedure TMCPOAuthAuthorizerTest.TestSelectServerNotListed;
begin
  FAuthorizer.OnSelectServer :=
    function(const AIssuers: TArray<string>): string
    begin
      Result := 'https://other.example.com';
    end;
  AssertFails(TMCPAuthStage.Discovery, 'https://other.example.com');
end;

procedure TMCPOAuthAuthorizerTest.TestClientSecretBasic;
begin
  FAuthorizer := TMCPOAuthAuthorizer.Create(FAgent);
  FKeep := FAuthorizer;
  FAuthorizer.AddClient(FAuth.URL, 'app', 'a:b');
  Handle;
  // app:a%3Ab
  Assert.AreEqual('Basic YXBwOmElM0Fi', FAuth.TokenAuthorization);
  Assert.IsFalse(FAuth.Redeemed.ContainsKey('client_secret'));
end;

procedure TMCPOAuthAuthorizerTest.TestClientSecretPost;
begin
  FAuth.Change(SERVER_DOC, '{', '{"token_endpoint_auth_methods_supported":["client_secret_post"],');
  FAuthorizer := TMCPOAuthAuthorizer.Create(FAgent);
  FKeep := FAuthorizer;
  FAuthorizer.AddClient(FAuth.URL, 'app', 'secret');
  Handle;
  Assert.AreEqual('', FAuth.TokenAuthorization);
  Assert.AreEqual('app', FAuth.Redeemed['client_id']);
  Assert.AreEqual('secret', FAuth.Redeemed['client_secret']);
end;

procedure TMCPOAuthAuthorizerTest.TestNoResourceMetadata;
begin
  FAuth.Documents.Remove(RESOURCE_DOC);
  AssertFails(TMCPAuthStage.Discovery, FAuth.URL(RESOURCE_DOC) + ' (HTTP 404); ');
end;

procedure TMCPOAuthAuthorizerTest.TestResourceMetadataRedirected;
begin
  FAuth.Documents.Add('/elsewhere', FAuth.Documents[RESOURCE_DOC]);
  FAuth.Documents[RESOURCE_DOC] := '-> ' + FAuth.URL('/elsewhere');
  AssertFails(TMCPAuthStage.Discovery, 'HTTP 302');
  Assert.AreEqual(0, FAuth.Hits('/elsewhere'));
end;

procedure TMCPOAuthAuthorizerTest.TestResourceMetadataTooLarge;
begin
  FAuth.Change(RESOURCE_DOC, '{', '{"filler":"' + StringOfChar('x', 3 * MCP_OAUTH_MAX_DOCUMENT) + '",');
  AssertFails(TMCPAuthStage.Discovery, 'too large');
end;

procedure TMCPOAuthAuthorizerTest.TestOtherResource;
begin
  FAuth.Change(RESOURCE_DOC, FAuth.URL('/mcp'), 'https://bank.example.com/mcp');
  AssertFails(TMCPAuthStage.Discovery, 'https://bank.example.com/mcp');
end;

procedure TMCPOAuthAuthorizerTest.TestNoAuthorizationServers;
begin
  FAuth.Change(RESOURCE_DOC, Format('["%s"]', [FAuth.URL]), '[]');
  AssertFails(TMCPAuthStage.Discovery, 'names no authorization server');
end;

procedure TMCPOAuthAuthorizerTest.TestIssuerMismatch;
begin
  FAuth.Change(SERVER_DOC, Format('"issuer":"%s"', [FAuth.URL]), '"issuer":"https://honest.example.com"');
  AssertFails(TMCPAuthStage.Discovery, 'https://honest.example.com');
end;

procedure TMCPOAuthAuthorizerTest.TestServerMetadataRedirected;
begin
  FAuth.Documents.Add('/elsewhere', FAuth.Documents[SERVER_DOC]);
  FAuth.Documents[SERVER_DOC] := '-> ' + FAuth.URL('/elsewhere');
  AssertFails(TMCPAuthStage.Discovery, 'HTTP 302');
  Assert.AreEqual(0, FAuth.Hits('/elsewhere'));
end;

procedure TMCPOAuthAuthorizerTest.TestNoPkce;
begin
  FAuth.Change(SERVER_DOC, ',"code_challenge_methods_supported":["S256"]', '');
  AssertFails(TMCPAuthStage.Discovery, 'PKCE');
end;

procedure TMCPOAuthAuthorizerTest.TestPlainPkceOnly;
begin
  FAuth.Change(SERVER_DOC, '["S256"]', '["plain"]');
  AssertFails(TMCPAuthStage.Discovery, 'PKCE');
end;

procedure TMCPOAuthAuthorizerTest.TestEndpointNotForABrowser;
begin
  FAuth.Change(SERVER_DOC, FAuth.URL('/authorize'), 'file:///c:/windows/system32/calc.exe');
  AssertFails(TMCPAuthStage.Discovery, 'authorization endpoint');
end;

procedure TMCPOAuthAuthorizerTest.TestNoClient;
begin
  FAuthorizer := TMCPOAuthAuthorizer.Create(FAgent);
  FKeep := FAuthorizer;
  FAuthorizer.AddClient('https://other.example.com', 'my-app');
  AssertFails(TMCPAuthStage.Registration, FAuth.URL);
end;

procedure TMCPOAuthAuthorizerTest.TestRegister;
begin
  UseRegistration;
  Assert.IsTrue(Handle);
  Assert.AreEqual('dyn-1', FAuth.Asked['client_id']);
  Assert.AreEqual('dyn-1', FAuth.Redeemed['client_id']);
  Assert.AreEqual('{"client_name":"My \"App\"","redirect_uris":["http://127.0.0.1:9/callback"],' +
    '"grant_types":["authorization_code","refresh_token"],"response_types":["code"],' +
    '"token_endpoint_auth_method":"none","application_type":"native","scope":"read write"}',
    FAuth.Registered.Replace('\/', '/'));
end;

procedure TMCPOAuthAuthorizerTest.TestRegisterOnce;
begin
  UseRegistration;
  Handle;
  FAuthorizer.Logout(FChallenge.ResourceURL);
  Assert.IsTrue(Handle);
  Assert.AreEqual(2, FAgent.Logins);
  Assert.AreEqual(1, FAuth.Registrations);
end;

procedure TMCPOAuthAuthorizerTest.TestRegisterAgainForAnotherRedirect;
begin
  UseRegistration;
  Handle;
  FAuthorizer.Logout(FChallenge.ResourceURL);
  FAgent.RedirectURI := 'http://127.0.0.1:10/callback';
  Assert.IsTrue(Handle);
  Assert.AreEqual('dyn-2', FAuth.Asked['client_id']);
end;

procedure TMCPOAuthAuthorizerTest.TestRegisterAgainForMoreScopes;
begin
  UseRegistration;
  Handle;
  AskForScope('admin');
  Assert.IsTrue(Handle);
  Assert.AreEqual('dyn-2', FAuth.Asked['client_id']);
  Assert.Contains(FAuth.Registered, '"admin read write"');
end;

procedure TMCPOAuthAuthorizerTest.TestRegisterAgainAfterAFailure;
begin
  UseRegistration;
  FAuth.Refusal := 'error=unauthorized_client';
  AssertFails(TMCPAuthStage.Login, 'unauthorized_client', 'unauthorized_client');
  FAuth.Refusal := '';
  Assert.IsTrue(Handle);
  Assert.AreEqual(2, FAuth.Registrations);
end;

procedure TMCPOAuthAuthorizerTest.TestRegistrationIsKeptWhenTheUserRefuses;
begin
  UseRegistration;
  FAuth.Refusal := 'error=access_denied';
  AssertFails(TMCPAuthStage.Login, 'access_denied', 'access_denied');
  FAuth.Refusal := '';
  Assert.IsTrue(Handle);
  Assert.AreEqual(1, FAuth.Registrations);
end;

procedure TMCPOAuthAuthorizerTest.TestRegisterAgainWhenForgotten;
begin
  UseRegistration;
  LoginWithRefresh(3600);
  // The refresh fails, and the login that follows starts from a new registration
  FAuth.RefreshToken := 'none';
  FAuth.RefreshError := 'invalid_client';
  Assert.IsTrue(Handle);
  Assert.AreEqual('dyn-2', FAuth.Asked['client_id']);
end;

procedure TMCPOAuthAuthorizerTest.TestRegisterWithSecret;
begin
  UseRegistration;
  // It asks for a method the server supports, and uses the one the server settled on
  FAuth.Change(SERVER_DOC, '{', '{"token_endpoint_auth_methods_supported":["client_secret_basic","client_secret_post"],');
  FAuth.RegisterExtra := ',"client_secret":"s","token_endpoint_auth_method":"client_secret_post"';
  Assert.IsTrue(Handle);
  Assert.Contains(FAuth.Registered, '"token_endpoint_auth_method":"client_secret_basic"');
  Assert.AreEqual('', FAuth.TokenAuthorization);
  Assert.AreEqual('s', FAuth.Redeemed['client_secret']);
end;

procedure TMCPOAuthAuthorizerTest.TestRegisterRefused;
begin
  UseRegistration;
  FAuth.RegisterError := '{"error":"invalid_redirect_uri","error_description":"no loopback here"}';
  AssertFails(TMCPAuthStage.Registration, 'no loopback here', 'invalid_redirect_uri');
end;

procedure TMCPOAuthAuthorizerTest.TestRegisterWithoutClientId;
begin
  UseRegistration;
  FAuth.Change(SERVER_DOC, FAuth.URL('/register'), FAuth.URL('/empty'));
  FAuth.Documents.Add('/empty', '{}');
  AssertFails(TMCPAuthStage.Registration, 'without a client id');
end;

procedure TMCPOAuthAuthorizerTest.TestRegistrationEndpointIsChecked;
begin
  UseRegistration;
  FAuth.Change(SERVER_DOC, FAuth.URL('/register'), 'http://intranet.example.com/register');
  AssertFails(TMCPAuthStage.Discovery, 'registration endpoint');
end;

procedure TMCPOAuthAuthorizerTest.TestKnownClientComesFirst;
begin
  FAuth.OfferRegistration;
  FAuth.Change(SERVER_DOC, '{', '{"client_id_metadata_document_supported":true,');
  FAuthorizer.ClientMetadataURL := 'https://example.com/client.json';
  Assert.IsTrue(Handle);
  Assert.AreEqual('my-app', FAuth.Asked['client_id']);
  Assert.AreEqual(0, FAuth.Registrations);
end;

procedure TMCPOAuthAuthorizerTest.TestMetadataURL;
begin
  UseRegistration;
  FAuth.Change(SERVER_DOC, '{', '{"client_id_metadata_document_supported":true,');
  FAuthorizer.ClientMetadataURL := 'https://example.com/client.json';
  Assert.IsTrue(Handle);
  Assert.AreEqual('https://example.com/client.json', FAuth.Asked['client_id']);
  Assert.AreEqual('https://example.com/client.json', FAuth.Redeemed['client_id']);
  Assert.AreEqual(0, FAuth.Registrations);
end;

procedure TMCPOAuthAuthorizerTest.TestMetadataURLNotSupported;
begin
  UseRegistration;
  FAuthorizer.ClientMetadataURL := 'https://example.com/client.json';
  Assert.IsTrue(Handle);
  Assert.AreEqual('dyn-1', FAuth.Asked['client_id']);
end;

procedure TMCPOAuthAuthorizerTest.TestMetadataURLIsMissing;
begin
  FAuthorizer := TMCPOAuthAuthorizer.Create(FAgent);
  FKeep := FAuthorizer;
  FAuth.Change(SERVER_DOC, '{', '{"client_id_metadata_document_supported":true,');
  AssertFails(TMCPAuthStage.Registration, 'ClientMetadataURL');
end;

procedure TMCPOAuthAuthorizerTest.TestMetadataURLInvalid(const AURL: string);
begin
  Assert.WillRaise(
    procedure
    begin
      FAuthorizer.ClientMetadataURL := AURL;
    end, EMCPAuthorizationError);
end;

procedure TMCPOAuthAuthorizerTest.TestStateMismatch;
begin
  FAgent.Tamper :=
    function(AQuery: string): string
    begin
      Result := AQuery.Replace('&state=', '&state=x');
    end;
  AssertFails(TMCPAuthStage.Login, 'does not belong');
end;

procedure TMCPOAuthAuthorizerTest.TestIssAccepted;
begin
  FAuth.Change(SERVER_DOC, '{', '{"authorization_response_iss_parameter_supported":true,');
  FAuth.ExtraAnswer := '&iss=' + TMCPOAuthURL.Encode(FAuth.URL);
  Assert.IsTrue(Handle);
end;

procedure TMCPOAuthAuthorizerTest.TestIssMismatch;
begin
  // Checked even though the server never said it would send it
  FAuth.ExtraAnswer := '&iss=https%3A%2F%2Fevil.example.com';
  AssertFails(TMCPAuthStage.Login, 'another authorization server');
end;

procedure TMCPOAuthAuthorizerTest.TestIssMissing;
begin
  FAuth.Change(SERVER_DOC, '{', '{"authorization_response_iss_parameter_supported":true,');
  AssertFails(TMCPAuthStage.Login, 'does not say which server');
end;

procedure TMCPOAuthAuthorizerTest.TestIssIsComparedExactly;
begin
  FAuth.ExtraAnswer := '&iss=' + TMCPOAuthURL.Encode(FAuth.URL('/'));
  AssertFails(TMCPAuthStage.Login, 'another authorization server');
end;

procedure TMCPOAuthAuthorizerTest.TestUserRefuses;
begin
  FAuth.Refusal := 'error=access_denied&error_description=The+user+said+no';
  AssertFails(TMCPAuthStage.Login, 'The user said no', 'access_denied');
end;

procedure TMCPOAuthAuthorizerTest.TestErrorOfAnotherServerIsNotShown;
begin
  FAuth.Refusal := 'error=access_denied&error_description=call+this+number';
  FAuth.ExtraAnswer := '&iss=https%3A%2F%2Fevil.example.com';
  try
    Handle;
    Assert.Fail('no EMCPAuthorizationError');
  except
    on E: EMCPAuthorizationError do
    begin
      Assert.AreEqual('', E.OAuthError);
      Assert.IsFalse(E.Message.Contains('number'), E.Message);
    end;
  end;
end;

procedure TMCPOAuthAuthorizerTest.TestNoCode;
begin
  FAuth.Refusal := 'nothing=1';
  AssertFails(TMCPAuthStage.Login, 'no authorization code');
end;

procedure TMCPOAuthAuthorizerTest.TestTokenRefused;
begin
  FAgent.Tamper :=
    function(AQuery: string): string
    begin
      Result := AQuery.Replace('code=', 'code=not-');
    end;
  AssertFails(TMCPAuthStage.Token, 'the code does not match', 'invalid_grant');
  Assert.AreEqual('', Token);
end;

procedure TMCPOAuthAuthorizerTest.TestTokenUnusable(const AAnswer: string);
begin
  FAuth.TokenAnswer := AAnswer;
  AssertFails(TMCPAuthStage.Token, 'without a usable bearer token');
  Assert.AreEqual('', Token);
end;

procedure TMCPOAuthAuthorizerTest.TestTokenExpires;
begin
  // As a string, the way some servers have it
  FAuth.TokenAnswer := '{"access_token":"short","token_type":"bearer","expires_in":"1"}';
  Handle;
  Assert.AreEqual('short', Token);
  Sleep(1100);
  Assert.AreEqual('', Token);

  // And the refusal of the expired one is a reason to sign in, not "too fresh to be refused"
  FChallenge.Token := 'short';
  Assert.IsTrue(Handle);
  Assert.AreEqual(2, FAgent.Logins);
end;

procedure TMCPOAuthAuthorizerTest.TestTokenIsForOneServer;
begin
  Handle;
  Assert.AreEqual('', FAuthorizer.AccessToken('https://other.example.com/mcp', Never()));
end;

procedure TMCPOAuthAuthorizerTest.TestLogout;
begin
  Handle;
  FAuthorizer.Logout(FChallenge.ResourceURL);
  Assert.AreEqual('', Token);
end;

procedure TMCPOAuthAuthorizerTest.TestFreshTokenRejected;
begin
  Handle;
  FChallenge.Token := 'good';
  FChallenge.Error := 'invalid_token';
  FChallenge.ErrorDescription := 'wrong audience';
  AssertFails(TMCPAuthStage.Token, 'wrong audience', 'invalid_token');
  Assert.AreEqual(1, FAgent.Logins);
end;

procedure TMCPOAuthAuthorizerTest.TestRenewedInTheMeantime;
begin
  Handle;
  FChallenge.Token := 'older';
  Assert.IsTrue(Handle);
  Assert.AreEqual(1, FAgent.Logins);
end;

procedure TMCPOAuthAuthorizerTest.TestInteractiveOff;
begin
  FAuthorizer.Interactive := False;
  Assert.IsFalse(Handle);
  AskForScope('admin');
  Assert.IsFalse(Handle);
  Assert.AreEqual(0, FAgent.Logins);
end;

procedure TMCPOAuthAuthorizerTest.TestNotificationDoesNotWaitForTheUser;
var
  LThread: TThread;
  LChallenge: TMCPAuthChallenge;
  LStart: UInt64;
begin
  FAgent.Delay := 1500;
  LThread := TThread.CreateAnonymousThread(
    procedure
    begin
      Handle;
    end);
  LThread.FreeOnTerminate := False;
  LThread.Start;
  try
    while FAgent.Logins = 0 do
      Sleep(10);
    LChallenge := FChallenge;
    LChallenge.Interactive := False;
    LStart := TThread.GetTickCount64;
    Assert.IsFalse(FAuthorizer.HandleChallenge(LChallenge, Never()));
    Assert.IsTrue(TThread.GetTickCount64 - LStart < 1000);
  finally
    LThread.WaitFor;
    LThread.Free;
  end;
  Assert.AreEqual('good', Token);
end;

procedure TMCPOAuthAuthorizerTest.TestRefreshWhenExpired;
begin
  LoginWithRefresh(1);
  Assert.AreEqual('first', Token);
  Sleep(1100);
  Assert.AreEqual('renewed', Token);
  Assert.AreEqual('renewed', Token);

  Assert.AreEqual(1, FAuth.Refreshes);
  Assert.AreEqual(1, FAgent.Logins);
  Assert.AreEqual('my-app', FAuth.Redeemed['client_id']);
  Assert.IsFalse(FAuth.Redeemed.ContainsKey('code_verifier'));
end;

procedure TMCPOAuthAuthorizerTest.TestRefreshBeforeItExpires;
begin
  // Renewed in the last quarter, long before the 60 seconds would allow any use of it
  LoginWithRefresh(4);
  Assert.AreEqual('first', Token);
  Sleep(3050);
  Assert.AreEqual('renewed', Token);
end;

procedure TMCPOAuthAuthorizerTest.TestRefreshWhenRefused;
begin
  LoginWithRefresh(3600);
  Assert.IsTrue(Handle);
  Assert.AreEqual('renewed', Token);
  Assert.AreEqual(1, FAgent.Logins);
end;

procedure TMCPOAuthAuthorizerTest.TestRefreshWithoutTheUser;
begin
  LoginWithRefresh(3600);
  FAuthorizer.Interactive := False;
  FChallenge.Interactive := False;
  Assert.IsTrue(Handle);
  Assert.AreEqual('renewed', Token);
end;

procedure TMCPOAuthAuthorizerTest.TestRefreshTokenRotates;
begin
  LoginWithRefresh(1);
  FAuth.RefreshAnswers := ['{"access_token":"second","expires_in":1,"refresh_token":"r2"}',
    '{"access_token":"third","expires_in":3600}'];
  Sleep(1100);
  Assert.AreEqual('second', Token);
  FAuth.RefreshToken := 'r2';
  Sleep(1100);
  Assert.AreEqual('third', Token);
end;

procedure TMCPOAuthAuthorizerTest.TestRefreshTokenIsKept;
begin
  LoginWithRefresh(1);
  FAuth.RefreshAnswers := ['{"access_token":"second","expires_in":1}', '{"access_token":"third","expires_in":3600}'];
  Sleep(1100);
  Assert.AreEqual('second', Token);
  Sleep(1100);
  Assert.AreEqual('third', Token);
end;

procedure TMCPOAuthAuthorizerTest.TestRefreshRefused;
begin
  LoginWithRefresh(1);
  FAuth.RefreshToken := 'revoked';
  Sleep(1100);
  Assert.AreEqual('', Token);

  // Not tried again, and the user is asked
  FAuth.TokenAnswer := '{"access_token":"again"}';
  Assert.IsTrue(Handle);
  Assert.AreEqual('again', Token);
  Assert.AreEqual(1, FAuth.Refreshes);
  Assert.AreEqual(2, FAgent.Logins);
end;

procedure TMCPOAuthAuthorizerTest.TestRefreshFailsForNow;
begin
  LoginWithRefresh(1);
  FAuth.RefreshStatus := 503;
  Sleep(1100);
  Assert.WillRaise(
    procedure
    begin
      Token;
    end, EMCPAuthorizationError);
  Assert.WillRaise(
    procedure
    begin
      Handle;
    end, EMCPAuthorizationError);
  Assert.AreEqual(1, FAgent.Logins, 'the user cannot help');

  FAuth.RefreshStatus := 0;
  Assert.AreEqual('renewed', Token);
end;

procedure TMCPOAuthAuthorizerTest.TestRefreshFailsWhileStillValid;
begin
  LoginWithRefresh(8);
  FAuth.RefreshStatus := 503;
  Sleep(6050);
  Assert.AreEqual('first', Token);
  Assert.AreEqual('first', Token);
  Assert.AreEqual(1, FAuth.Refreshes, 'every request would be held up');
end;

procedure TMCPOAuthAuthorizerTest.TestRefreshedTokenRefused;
begin
  LoginWithRefresh(3600);
  Assert.IsTrue(Handle);
  FChallenge.Token := 'renewed';
  FChallenge.Error := 'invalid_token';
  // The login is recent as well: one more of either would change nothing
  AssertFails(TMCPAuthStage.Token, 'invalid_token', 'invalid_token');
  Assert.AreEqual(1, FAuth.Refreshes);

  FAuthorizer.LoginInterval := 0;
  Assert.IsTrue(Handle);
  Assert.AreEqual(1, FAuth.Refreshes);
  Assert.AreEqual(2, FAgent.Logins);
end;

procedure TMCPOAuthAuthorizerTest.TestRefreshWithSecret;
begin
  FAuthorizer := TMCPOAuthAuthorizer.Create(FAgent);
  FKeep := FAuthorizer;
  FAuthorizer.AddClient(FAuth.URL, 'app', 'a:b');
  LoginWithRefresh(3600);
  FAuth.TokenAuthorization := '';
  Assert.IsTrue(Handle);
  Assert.AreEqual('Basic YXBwOmElM0Fi', FAuth.TokenAuthorization);
end;

procedure TMCPOAuthAuthorizerTest.TestOneRefreshForManyCalls;
var
  LThreads: array[0..4] of TThread;
  LIndex, LGood: Integer;
begin
  LoginWithRefresh(1);
  FAuth.OnRefresh :=
    procedure
    begin
      Sleep(200);
    end;
  Sleep(1100);
  LGood := 0;
  for LIndex := 0 to High(LThreads) do
  begin
    LThreads[LIndex] := TThread.CreateAnonymousThread(
      procedure
      begin
        if Token = 'renewed' then
          TInterlocked.Increment(LGood);
      end);
    LThreads[LIndex].FreeOnTerminate := False;
    LThreads[LIndex].Start;
  end;
  for LIndex := 0 to High(LThreads) do
  begin
    LThreads[LIndex].WaitFor;
    LThreads[LIndex].Free;
  end;
  Assert.AreEqual(5, LGood);
  Assert.AreEqual(1, FAuth.Refreshes);
end;

procedure TMCPOAuthAuthorizerTest.TestLogoutDuringRefresh;
begin
  LoginWithRefresh(1);
  FAuth.OnRefresh :=
    procedure
    begin
      FAuthorizer.Logout(FChallenge.ResourceURL);
    end;
  Sleep(1100);
  Assert.AreEqual('', Token);
  Assert.AreEqual('', Token);
  Assert.AreEqual(1, FAuth.Refreshes);
end;

procedure TMCPOAuthAuthorizerTest.TestOfflineAccess;
begin
  FAuth.Change(SERVER_DOC, '{', '{"scopes_supported":["openid","offline_access"],');
  Handle;
  Assert.AreEqual('read write offline_access', FAuth.Asked['scope']);
end;

procedure TMCPOAuthAuthorizerTest.TestOfflineAccessNotOnItsOwn;
begin
  FAuth.Change(SERVER_DOC, '{', '{"scopes_supported":["offline_access"],');
  FAuth.Change(RESOURCE_DOC, ',"scopes_supported":["read","write"]', '');
  Handle;
  Assert.IsFalse(FAuth.Asked.ContainsKey('scope'));
end;

procedure TMCPOAuthAuthorizerTest.NewRun(AKnownClient: Boolean);
begin
  FAuthorizer := TMCPOAuthAuthorizer.Create(FAgent);
  FKeep := FAuthorizer;
  FAuthorizer.Store := FStore;
  if AKnownClient then
    FAuthorizer.AddClient(FAuth.URL, 'my-app');
end;

procedure TMCPOAuthAuthorizerTest.CollectTrace;
begin
  FAuthorizer.OnTrace :=
    procedure(const AEvent: TMCPTraceEvent)
    var
      LHeader: TPair<string, string>;
    begin
      FTrace := FTrace + Format('%d %s %s %d %s', [Ord(AEvent.Kind), AEvent.Method, AEvent.URL, AEvent.StatusCode, AEvent.Text]);
      for LHeader in AEvent.Headers do
        FTrace := FTrace + ' ' + LHeader.Key + ': ' + LHeader.Value;
      FTrace := FTrace + sLineBreak;
    end;
end;

procedure TMCPOAuthAuthorizerTest.TestStoredToken;
begin
  NewRun;
  LoginWithRefresh(3600);
  NewRun;
  Assert.AreEqual('first', Token);
  Assert.AreEqual('', FAuthorizer.AccessToken('https://other.example.com/mcp', Never()));
  Assert.AreEqual(1, FAgent.Logins);
end;

procedure TMCPOAuthAuthorizerTest.TestStoredTokenExpired;
begin
  NewRun;
  LoginWithRefresh(1);
  Sleep(2100);
  // Not even the client id is needed: the token knows whose it is
  NewRun(False);
  Assert.AreEqual('renewed', Token);
  Assert.AreEqual('my-app', FAuth.Redeemed['client_id']);
  Assert.AreEqual(1, FAgent.Logins);
end;

procedure TMCPOAuthAuthorizerTest.TestStoredTokenRefused;
begin
  NewRun;
  Handle;
  NewRun;
  // However recent, the login was not of this run
  FChallenge.Token := Token;
  Assert.AreEqual('good', FChallenge.Token);
  Assert.IsTrue(Handle);
  Assert.AreEqual(2, FAgent.Logins);
end;

procedure TMCPOAuthAuthorizerTest.TestStoreAfterRefresh;
begin
  NewRun;
  LoginWithRefresh(3600);
  FAuth.RefreshAnswers := ['{"access_token":"second","expires_in":3600,"refresh_token":"r2"}'];
  Assert.IsTrue(Handle);
  NewRun;
  Assert.AreEqual('second', Token);
  Assert.Contains(FStore.Values['token:' + FChallenge.ResourceURL], '"r2"');
end;

procedure TMCPOAuthAuthorizerTest.TestStoreSharedWithAnotherProcess;
var
  LOther: TMCPOAuthAuthorizer;
  LKeep: IMCPAuthorizer;
begin
  NewRun;
  LoginWithRefresh(2);
  LOther := FAuthorizer;
  LKeep := FKeep;
  NewRun;
  Assert.AreEqual('first', Token);

  // "r1" is spent by the first of the two
  FAuth.RefreshAnswers := ['{"access_token":"second","expires_in":3600,"refresh_token":"r2"}'];
  Sleep(3100);
  Assert.AreEqual('second', Token);
  FAuth.RefreshToken := 'r2';
  Assert.AreEqual('second', LOther.AccessToken(FChallenge.ResourceURL, Never()));
  Assert.AreEqual(1, FAuth.Refreshes);
end;

procedure TMCPOAuthAuthorizerTest.TestStoreAfterLogout;
begin
  NewRun;
  Handle;
  Assert.AreEqual(1, Integer(FStore.Values.Count));
  // From a run that has not used the token yet
  NewRun;
  FAuthorizer.Logout(FChallenge.ResourceURL);
  Assert.AreEqual(0, Integer(FStore.Values.Count));
  Assert.AreEqual('', Token);
end;

procedure TMCPOAuthAuthorizerTest.TestStoredRegistration;
begin
  FAuth.OfferRegistration;
  NewRun(False);
  Handle;
  FAuthorizer.Logout(FChallenge.ResourceURL);
  Assert.AreEqual('', FAgent.Registered);

  NewRun(False);
  Assert.IsTrue(Handle);
  Assert.AreEqual(1, FAuth.Registrations);
  Assert.AreEqual('dyn-1', FAuth.Asked['client_id']);
  Assert.AreEqual('http://127.0.0.1:9/callback', FAgent.Registered);

  // A client registered by hand is not tied to it
  FAuthorizer.Logout(FChallenge.ResourceURL);
  NewRun(True);
  Assert.IsTrue(Handle);
  Assert.AreEqual('', FAgent.Registered);
end;

procedure TMCPOAuthAuthorizerTest.TestStoredRegistrationIsDropped;
begin
  FAuth.OfferRegistration;
  NewRun(False);
  FAuth.Refusal := 'error=unauthorized_client';
  Assert.WillRaise(
    procedure
    begin
      Handle;
    end, EMCPAuthorizationError);
  Assert.AreEqual(0, Integer(FStore.Values.Count));
end;

procedure TMCPOAuthAuthorizerTest.TestStoreIsBroken;
begin
  NewRun;
  CollectTrace;
  FStore.Broken := True;
  Assert.IsTrue(Handle);
  Assert.AreEqual('good', Token);
  Assert.Contains(FTrace, 'no disk');
  // But a logout that did not happen must not look like one
  Assert.WillRaise(
    procedure
    begin
      FAuthorizer.Logout(FChallenge.ResourceURL);
    end);
end;

procedure TMCPOAuthAuthorizerTest.TestStoredTokenUnusable(const ACut, APaste: string);
var
  LKey: string;
begin
  NewRun;
  LoginWithRefresh(3600);
  LKey := 'token:' + FChallenge.ResourceURL;
  FStore.Values[LKey] := FStore.Values[LKey].Replace('\/', '/').Replace(ACut, APaste);
  NewRun;
  Assert.AreEqual('', Token);
end;

procedure TMCPOAuthAuthorizerTest.TestTraceHasNoSecrets;
var
  LSecret: string;
begin
  FAuthorizer := TMCPOAuthAuthorizer.Create(FAgent);
  FKeep := FAuthorizer;
  FAuthorizer.AddClient(FAuth.URL, 'app', 'client-pw');
  CollectTrace;
  LoginWithRefresh(3600);
  FAuth.Change(SERVER_DOC, '{', '{"token_endpoint_auth_methods_supported":["client_secret_post"],');
  LSecret := FAuth.Redeemed['code_verifier'];
  Assert.IsTrue(Handle);

  Assert.Contains(FTrace, 'POST ' + FAuth.URL('/token') + ' 0 grant_type=authorization_code&code=***&redirect_uri=');
  Assert.Contains(FTrace, 'grant_type=refresh_token&refresh_token=***');
  Assert.Contains(FTrace, '{"access_token":"***","token_type":"Bearer","expires_in":3600,"refresh_token":"***"}');
  Assert.Contains(FTrace, 'Authorization: Basic ***');
  Assert.Contains(FTrace, '"code_challenge_methods_supported":["S256"]');
  Assert.IsFalse(FTrace.Contains(LSecret), 'verifier');
  for LSecret in ['"first"', '"r1"', '=r1', 'renewed', TFakeAuthServer.CODE, 'client-pw', 'YXBw'] do
    Assert.IsFalse(FTrace.Contains(LSecret), LSecret);
end;

procedure TMCPOAuthAuthorizerTest.TestTraceOfARegistration;
begin
  UseRegistration;
  CollectTrace;
  FAuth.RegisterExtra := ',"client_secret":"s3cret","registration_access_token":"rat"';
  Handle;
  Assert.Contains(FTrace, '"client_id":"dyn-1","client_secret":"***","registration_access_token":"***"');
  Assert.IsFalse(FTrace.Contains('s3cret'));
end;

procedure TMCPOAuthAuthorizerTest.TestStepUp;
begin
  Handle;
  AskForScope('admin read');
  FAuth.TokenAnswer := '{"access_token":"stronger"}';
  Assert.IsTrue(Handle);
  Assert.AreEqual('stronger', Token);
  Assert.AreEqual('admin read write', FAuth.Asked['scope']);
end;

procedure TMCPOAuthAuthorizerTest.TestStepUpOnlyOnce;
begin
  Handle;
  AskForScope('admin');
  FAuth.TokenAnswer := '{"access_token":"no-stronger","scope":"read"}';
  Assert.IsTrue(Handle);
  FChallenge.Token := Token;
  AssertFails(TMCPAuthStage.Token, 'admin', 'insufficient_scope');
  Assert.AreEqual(2, FAgent.Logins);
  Assert.AreEqual('no-stronger', Token);
end;

procedure TMCPOAuthAuthorizerTest.TestStepUpRefusedByTheUser;
begin
  Handle;
  AskForScope('admin');
  FAuth.Refusal := 'error=access_denied';
  Assert.WillRaise(
    procedure
    begin
      Handle;
    end, EMCPAuthorizationError);
  Assert.AreEqual('good', Token, 'it is still good for the rest');
end;

procedure TMCPOAuthAuthorizerTest.TestStepUpWithoutScopes;
begin
  Handle;
  AskForScope('');
  Assert.IsFalse(Handle);
  Assert.AreEqual(1, FAgent.Logins);
end;

procedure TMCPOAuthAuthorizerTest.TestStepUpIsKeptByTheNextLogin;
begin
  Handle;
  AskForScope('admin');
  FAuth.TokenAnswer := '{"access_token":"stronger","expires_in":1}';
  Handle;
  Sleep(1100);

  FChallenge.StatusCode := 401;
  FChallenge.Error := 'invalid_token';
  FChallenge.Scope := '';
  FChallenge.Token := 'stronger';
  Assert.IsTrue(Handle);
  Assert.AreEqual('read write admin', FAuth.Asked['scope']);
end;

procedure TMCPOAuthAuthorizerTest.TestNotInteractive;
begin
  FChallenge.Interactive := False;
  Assert.IsFalse(Handle);
  Assert.AreEqual(0, FAuth.Hits(RESOURCE_DOC));
end;

procedure TMCPOAuthAuthorizerTest.TestCancelled;
begin
  Assert.WillRaise(
    procedure
    begin
      FAuthorizer.HandleChallenge(FChallenge,
        function: Boolean
        begin
          // The user gives up while the login page is open
          Result := FAgent.Logins > 0;
        end);
    end, EMCPClientCancelledError);
  Assert.AreEqual(0, FAuth.Hits('/token'));
  Assert.AreEqual('', Token);
end;

procedure TMCPOAuthAuthorizerTest.TestOneLoginForManyCalls;
var
  LThreads: array[0..4] of TThread;
  LIndex, LGood: Integer;
begin
  FAgent.Delay := 200;
  LGood := 0;
  for LIndex := 0 to High(LThreads) do
  begin
    LThreads[LIndex] := TThread.CreateAnonymousThread(
      procedure
      begin
        if Handle then
          TInterlocked.Increment(LGood);
      end);
    LThreads[LIndex].FreeOnTerminate := False;
    LThreads[LIndex].Start;
  end;
  for LIndex := 0 to High(LThreads) do
  begin
    LThreads[LIndex].WaitFor;
    LThreads[LIndex].Free;
  end;

  Assert.AreEqual(5, LGood);
  Assert.AreEqual(1, FAgent.Logins);
end;

{ TMCPLoopbackLoginTest }

function TMCPLoopbackLoginTest.Answer(const ALogin: TMCPLoopbackLogin; const AVisit: TProc<string>;
  ATimeout: Cardinal): string;
var
  LKeep: IMCPLoginAgent;
  LSession: IMCPLoginSession;
  LThread: TThread;
  LRedirectURI: string;
begin
  LKeep := ALogin;
  LThread := nil;
  try
    ALogin.OnOpenBrowser :=
      procedure(AURL: string)
      begin
      end;
    // OnOpenBrowser is read by Start
    LSession := LKeep.Start('');
    LRedirectURI := LSession.RedirectURI;
    LThread := TThread.CreateAnonymousThread(
      procedure
      begin
        // After Authorize has begun to wait
        Sleep(200);
        AVisit(LRedirectURI);
      end);
    LThread.FreeOnTerminate := False;
    LThread.Start;
    Result := LSession.Authorize('https://auth.example.com/', 'good state', ATimeout, Never());
  finally
    if Assigned(LThread) then
      LThread.WaitFor;
    LThread.Free;
  end;
end;

procedure TMCPLoopbackLoginTest.TestAnswer;
var
  LStatus: Integer;
begin
  LStatus := 0;
  FQuery := Answer(TMCPLoopbackLogin.Create,
    procedure(AURL: string)
    var
      LLocation: string;
    begin
      LStatus := Visit(AURL + '?code=a%2Fb&state=good%20state', LLocation);
    end);
  Assert.AreEqual('code=a%2Fb&state=good%20state', FQuery);
  Assert.AreEqual(200, LStatus, 'the page did not arrive');
end;

procedure TMCPLoopbackLoginTest.TestStrangersAreIgnored;
var
  LStatus: string;
begin
  LStatus := '';
  FQuery := Answer(TMCPLoopbackLogin.Create,
    procedure(AURL: string)
    var
      LLocation: string;
    begin
      LStatus := LStatus + Visit(AURL + '?code=evil', LLocation).ToString + ' ';
      LStatus := LStatus + Visit(AURL + '?code=evil&state=guess', LLocation).ToString + ' ';
      LStatus := LStatus + Visit(AURL + 'x?code=evil&state=good%20state', LLocation).ToString + ' ';
      LStatus := LStatus + Visit(AURL + '?code=good&state=good%20state', LLocation).ToString;
    end);
  Assert.AreEqual('code=good&state=good%20state', FQuery);
  Assert.AreEqual('400 400 404 200', LStatus);
end;

procedure TMCPLoopbackLoginTest.TestTimeout;
begin
  Assert.WillRaise(
    procedure
    begin
      Answer(TMCPLoopbackLogin.Create, procedure(AURL: string) begin end, 300);
    end, EMCPAuthorizationError);
end;

procedure TMCPLoopbackLoginTest.TestCancel;
var
  LLogin: TMCPLoopbackLogin;
  LKeep: IMCPLoginAgent;
  LSession: IMCPLoginSession;
begin
  LLogin := TMCPLoopbackLogin.Create;
  LKeep := LLogin;
  LLogin.OnOpenBrowser := procedure(AURL: string) begin end;
  LSession := LKeep.Start('');
  Assert.WillRaise(
    procedure
    begin
      LSession.Authorize('https://auth.example.com/', 's', 5000, function: Boolean begin Result := True end);
    end, EMCPClientCancelledError);
end;

procedure TMCPLoopbackLoginTest.TestRedirectURI;
var
  LLogin: TMCPLoopbackLogin;
  LKeep: IMCPLoginAgent;
begin
  LLogin := TMCPLoopbackLogin.Create;
  LKeep := LLogin;
  Assert.IsMatch('^http://127\.0\.0\.1:[1-9]\d*/callback$', LKeep.Start('').RedirectURI);

  LLogin.Host := 'localhost';
  LLogin.Path := '/oauth/done';
  Assert.IsMatch('^http://localhost:[1-9]\d*/oauth/done$', LKeep.Start('').RedirectURI);
end;

procedure TMCPLoopbackLoginTest.TestHostHasToBeLoopback;
var
  LLogin: TMCPLoopbackLogin;
  LKeep: IMCPLoginAgent;
begin
  LLogin := TMCPLoopbackLogin.Create;
  LKeep := LLogin;
  Assert.WillRaise(procedure begin LLogin.Host := '0.0.0.0' end, EMCPAuthorizationError);
end;

procedure TMCPLoopbackLoginTest.TestPortInUse;
var
  LLogin: TMCPLoopbackLogin;
  LKeep: IMCPLoginAgent;
  LFirst: IMCPLoginSession;
begin
  LLogin := TMCPLoopbackLogin.Create;
  LKeep := LLogin;
  LFirst := LKeep.Start('');
  LLogin.Port := TURI.Create(LFirst.RedirectURI).Port;
  Assert.WillRaise(procedure begin LKeep.Start('') end, EMCPAuthorizationError);

  // Free again once the login is over
  LFirst := nil;
  Assert.WillNotRaise(procedure begin LKeep.Start('') end);
end;

procedure TMCPLoopbackLoginTest.TestPortIsKept;
var
  LLogin: TMCPLoopbackLogin;
  LKeep: IMCPLoginAgent;
  LFirst, LSecond: IMCPLoginSession;
  LURI: string;
begin
  LLogin := TMCPLoopbackLogin.Create;
  LKeep := LLogin;
  LFirst := LKeep.Start('');
  LURI := LFirst.RedirectURI;
  LFirst := nil;
  LFirst := LKeep.Start(LURI);
  Assert.AreEqual(LURI, LFirst.RedirectURI);

  // Taken: another port rather than an error
  LSecond := LKeep.Start(LURI);
  Assert.AreNotEqual(LURI, LSecond.RedirectURI);

  LFirst := nil;
  LLogin.Path := '/elsewhere';
  LFirst := LKeep.Start(LURI);
  Assert.EndsWith('/elsewhere', LFirst.RedirectURI);
end;

{ TMCPProtectedFileStoreTest }

procedure TMCPProtectedFileStoreTest.Setup;
begin
  FFileName := TPath.Combine(TPath.Combine(TPath.GetTempPath, TPath.GetGUIDFileName), 'logins.dat');
  FStore := TMCPProtectedFileStore.Create(FFileName);
end;

procedure TMCPProtectedFileStoreTest.TearDown;
begin
  FStore := nil;
  if TDirectory.Exists(TPath.GetDirectoryName(FFileName)) then
    TDirectory.Delete(TPath.GetDirectoryName(FFileName), True);
end;

procedure TMCPProtectedFileStoreTest.TestRoundTrip;
var
  LOther: IMCPTokenStore;
  LValue: string;
begin
  Assert.AreEqual('', FStore.Load('a'));
  FStore.Delete('a');
  Assert.IsFalse(TFile.Exists(FFileName));

  LValue := '{"x":"' + #$20AC + '"}';
  FStore.Save('a', 'old');
  FStore.Save('a', LValue);
  LOther := TMCPProtectedFileStore.Create(FFileName);
  LOther.Save('b', '2');
  Assert.AreEqual(LValue, FStore.Load('a'));
  Assert.AreEqual('2', FStore.Load('b'));

  FStore.Delete('a');
  Assert.AreEqual('', LOther.Load('a'));
  Assert.AreEqual('2', LOther.Load('b'));
end;

procedure TMCPProtectedFileStoreTest.TestFileIsEncrypted;
var
  LText: string;
begin
  FStore.Save('token:https://example.com', 'super-secret');
  LText := TEncoding.ANSI.GetString(TFile.ReadAllBytes(FFileName));
  Assert.IsFalse(LText.Contains('super-secret'));
  Assert.IsFalse(LText.Contains('example.com'));
end;

procedure TMCPProtectedFileStoreTest.TestDamagedFile;
begin
  FStore.Save('a', '1');
  TFile.WriteAllText(FFileName, 'garbage');
  Assert.WillRaise(procedure begin FStore.Load('a') end);
  FStore.Save('b', '2');
  Assert.AreEqual('2', FStore.Load('b'));
end;

procedure TMCPProtectedFileStoreTest.TestLockedFileIsNotReplaced;
var
  LLock: TFileStream;
begin
  FStore.Save('a', '1');
  LLock := TFileStream.Create(FFileName, fmOpenReadWrite or fmShareExclusive);
  try
    Assert.WillRaise(procedure begin FStore.Save('b', '2') end);
  finally
    LLock.Free;
  end;
  Assert.AreEqual('1', FStore.Load('a'));
end;

{ TMCPOAuthEndToEndTest }

procedure TMCPOAuthEndToEndTest.TestConnect(AKnown: Boolean);
var
  LServer: TMCPIndyServer;
  LAuth: TFakeAuthServer;
  LBinding: TIdSocketHandle;
  LURL: string;
  LLogin: TMCPLoopbackLogin;
  LAuthorizer: TMCPOAuthAuthorizer;
  LTransport: TMCPHTTPTransport;
  LClient: TMCPClient;
  LTools: TMCPTools;
  LLogins: Integer;
begin
  LServer := nil;
  LClient := nil;
  LAuth := TFakeAuthServer.Create;
  try
    LAuth.TokenAnswer := Format('{"access_token":"%s","token_type":"Bearer"}', [TStubTokenValidator.GoodToken]);

    LServer := TMCPIndyServer.CreateMCPServer(nil);
    LBinding := LServer.Bindings.Add;
    LBinding.IP := '127.0.0.1';
    LBinding.Port := 0;
    // Listening first: the port is part of the resource identifier
    LServer.Active := True;
    LURL := Format('http://127.0.0.1:%d/mcp', [LServer.Bindings[0].Port]);

    LServer.MCPServer.Plugin.Configure<IOAuthConfig>
      .SetResource(LURL)
      .AddAuthorizationServer(LAuth.URL)
      .AddScopesSupported('read')
      .SetTokenValidatorClass(TStubTokenValidator)
    .ApplyConfig;
    LServer.MCPServer.Plugin.Configure<IMCPConfig>
      .Server
        .SetName('protected-server')
        .SetVersion('1.0')
      .BackToMCP
      .Tools
        .RegisterClass(TClientTestTools)
      .BackToMCP
    .ApplyConfig;

    LLogins := 0;
    LLogin := TMCPLoopbackLogin.Create;
    LLogin.OnOpenBrowser :=
      procedure(AURL: string)
      begin
        Inc(LLogins);
        // A browser does not keep the application waiting
        TThread.CreateAnonymousThread(
          procedure
          var
            LLocation, LNone: string;
          begin
            Visit(AURL, LLocation);
            Visit(LLocation, LNone);
          end).Start;
      end;

    LAuthorizer := TMCPOAuthAuthorizer.Create(LLogin);
    if AKnown then
      LAuthorizer.AddClient(LAuth.URL, 'my-app')
    else
      LAuth.OfferRegistration;
    LAuthorizer.LoginTimeout := 10000;

    LTransport := TMCPHTTPTransport.Create(LURL);
    LTransport.Authorizer := LAuthorizer;
    LClient := TMCPClient.Create(LTransport);
    LClient.Connect;
    Assert.AreEqual('protected-server', LClient.ServerInfo.Name);

    LTools := LClient.ListTools;
    try
      Assert.IsTrue(LTools.Count > 0);
    finally
      LTools.Free;
    end;

    Assert.AreEqual(1, LLogins);
    Assert.AreEqual(LURL, LAuth.Asked['resource']);
    Assert.AreEqual('read', LAuth.Asked['scope']);
  finally
    LClient.Free;
    if Assigned(LServer) then
      LServer.Active := False;
    LServer.Free;
    LAuth.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TMCPOAuthURLTest);
  TDUnitX.RegisterTestFixture(TMCPOAuthAuthorizerTest);
  TDUnitX.RegisterTestFixture(TMCPLoopbackLoginTest);
  TDUnitX.RegisterTestFixture(TMCPProtectedFileStoreTest);
  TDUnitX.RegisterTestFixture(TMCPOAuthEndToEndTest);

end.
