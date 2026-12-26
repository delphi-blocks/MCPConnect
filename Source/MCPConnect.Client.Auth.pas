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
unit MCPConnect.Client.Auth;

{
  The OAuth 2.1 side of the client: TMCPOAuthAuthorizer signs the user in to a
  server that answers 401, and hands the token to the HTTP transport.

  It follows the authorization pages of MCP 2026-07-28: protected resource
  metadata (RFC 9728), authorization server metadata (RFC 8414 and OpenID
  Connect Discovery), the authorization code flow with PKCE, the resource
  parameter (RFC 8707) and the issuer of the answer (RFC 9207).

  Nearly every URL here is chosen by the server, or by a server it names. That
  is why each one goes through TMCPOAuthURL.Check before it is requested or
  shown to the browser, and why no request follows a redirect.
}

interface

{$I MCPConnect.inc}
{$SCOPEDENUMS ON}

uses
  System.SysUtils, System.Classes, System.JSON, System.SyncObjs,
  System.Generics.Collections, System.Net.URLClient,

  JRPC.Core,

  MCPConnect.Client;

const
  /// <summary>
  ///   Milliseconds the user has to sign in.
  /// </summary>
  MCP_OAUTH_LOGIN_TIMEOUT = 180000;

  /// <summary>
  ///   Milliseconds one request to the metadata URLs or to the token endpoint may take.
  /// </summary>
  MCP_OAUTH_REQUEST_TIMEOUT = 10000;

  /// <summary>
  ///   The largest OAuth document that is read, in bytes.
  /// </summary>
  MCP_OAUTH_MAX_DOCUMENT = 1024 * 1024;

  /// <summary>
  ///   Seconds after a login in which another one is not started: it would give the same token.
  /// </summary>
  MCP_OAUTH_LOGIN_INTERVAL = 60;

  /// <summary>
  ///   Seconds before its end in which a token is renewed; less for a token that lives shorter than four times this.
  /// </summary>
  MCP_OAUTH_REFRESH_MARGIN = 60;

  /// <summary>
  ///   Seconds after a failed renewal in which it is not tried again, as long as the token is still valid.
  /// </summary>
  MCP_OAUTH_REFRESH_RETRY = 30;

type
  /// <summary>
  ///   Where the authorization failed.
  /// </summary>
  TMCPAuthStage = (
    /// <summary>
    ///   Finding the authorization server, or trusting what it publishes.
    /// </summary>
    Discovery,

    /// <summary>
    ///   Getting a client id for that server.
    /// </summary>
    Registration,

    /// <summary>
    ///   The user, the browser, or the answer that came back from it.
    /// </summary>
    Login,

    /// <summary>
    ///   Getting the token, or having it accepted by the MCP server.
    /// </summary>
    Token);

  /// <summary>
  ///   The client could not be authorized. The message never contains a token, a code or a secret.
  /// </summary>
  EMCPAuthorizationError = class(EJRPCClientError)
  private
    FStage: TMCPAuthStage;
    FOAuthError: string;
  public
    constructor Create(AStage: TMCPAuthStage; const AMessage: string; const AOAuthError: string = ''); reintroduce;

    property Stage: TMCPAuthStage read FStage;

    /// <summary>
    ///   The "error" the authorization server answered with (access_denied, invalid_grant...), empty when the failure
    ///   is not its own.
    /// </summary>
    property OAuthError: string read FOAuthError;
  end;

  /// <summary>
  ///   One login in progress. Letting go of the interface ends it.
  /// </summary>
  IMCPLoginSession = interface
  ['{0C5B6B1F-6E0A-4B0C-9D6E-6B7C1C1F7A42}']
    /// <summary>
    ///   Where the authorization server sends the browser back to.
    /// </summary>
    function RedirectURI: string;

    /// <summary>
    ///   Shows AURL to the user and waits for the browser to come back. Returns the query of that request, undecoded.
    /// </summary>
    /// <remarks>
    ///   A request whose "state" is not AState did not come from this login: ignore it and go on waiting. Raise
    ///   EMCPAuthorizationError when ATimeout milliseconds have passed, and EMCPClientCancelledError when ACancelled
    ///   turns True.
    /// </remarks>
    function Authorize(const AURL, AState: string; ATimeout: Cardinal; const ACancelled: TMCPCancelCheck): string;
  end;

  /// <summary>
  ///   Shows the login page and receives the answer. TMCPLoopbackLogin (MCPConnect.Client.Auth.Loopback) does it with
  ///   the system browser; an application can have its own.
  /// </summary>
  IMCPLoginAgent = interface
  ['{5E0F8A3D-2C47-4D19-B5B1-90E3D7A6C458}']
    /// <summary>
    ///   Gets ready to receive the answer: the redirect URI has to be known before the login page is asked for.
    /// </summary>
    function Start: IMCPLoginSession;
  end;

  /// <summary>
  ///   The checks on a URL that a server chose.
  /// </summary>
  TMCPOAuthURL = class
  private
    class function IsLoopbackHost(const AHost: string): Boolean; static;
    class function Parse(const AURL: string; out AURI: TURI): Boolean; static;
  public
    /// <summary>
    ///   Why AURL must not be used, empty when it can.
    /// </summary>
    /// <remarks>
    ///   It has to be https. Plain http is for loopback only, and only when the MCP server is on loopback too: a remote
    ///   server has no business sending the client to a service of the local computer. A character that does not belong
    ///   in a URL is refused because the browser gets the URL on a command line, where a quote would end it.
    /// </remarks>
    class function Check(const AURL, AServerURL: string): string; static;

    /// <summary>
    ///   Whether a resource identifier speaks for AServerURL: same origin, and a path that is the same or a parent, by
    ///   whole segments.
    /// </summary>
    class function Covers(const AResource, AServerURL: string): Boolean; static;

    /// <summary>
    ///   The well-known URLs of the protected resource metadata, in the order to try them.
    /// </summary>
    class function ResourceMetadataURLs(const AServerURL: string): TArray<string>; static;

    /// <summary>
    ///   Percent-encodes everything but the unreserved characters.
    /// </summary>
    class function Encode(const AValue: string): string; static;

    /// <summary>
    ///   The decoded parameters of a query; the first of two with the same name stands. The caller owns it.
    /// </summary>
    class function ParseQuery(const AQuery: string): TDictionary<string, string>; static;
  end;

  /// <summary>
  ///   The verifier and the challenge of RFC 7636, method S256, and the random strings of the flow.
  /// </summary>
  TMCPPkce = record
    Verifier: string;
    Challenge: string;

    class function New: TMCPPkce; static;

    /// <summary>
    ///   BASE64URL(SHA256(AVerifier)).
    /// </summary>
    class function ChallengeOf(const AVerifier: string): string; static;

    /// <summary>
    ///   256 bits of the operating system's cryptographic generator, in base64url.
    /// </summary>
    class function RandomText: string; static;
  end;

  /// <summary>
  ///   Chooses among the authorization servers a resource names. Called from the thread of the request.
  /// </summary>
  TMCPSelectServerFunc = reference to function(const AIssuers: TArray<string>): string;

  /// <summary>
  ///   Signs the user in when an MCP server asks for it, and keeps the token for the requests that follow.
  /// </summary>
  /// <remarks>
  ///   The request that was refused waits until the user has signed in: call from a worker thread in an application with
  ///   a UI. Set the properties and the clients before the first request; after that every method can be called from any
  ///   thread, and calls refused together share one login.
  ///
  ///   A token is renewed without the user as long as the authorization server gives refresh tokens. The user is asked
  ///   when that ends, and when an operation needs more scopes than the token has. Tokens are in memory only.
  /// </remarks>
  TMCPOAuthAuthorizer = class(TInterfacedObject, IMCPAuthorizer)
  private type
    TClient = record
      Issuer: string;
      Id: string;
      Secret: string;

      /// <summary>
      ///   How the secret is sent. Empty to choose from what the server supports.
      /// </summary>
      AuthMethod: string;

      // What a dynamic registration was made for; it is good for nothing else
      RedirectURI: string;
      Scopes: TArray<string>;
    end;

    TResource = record
      Identifier: string;
      Issuers: TArray<string>;
      Scopes: TArray<string>;
    end;

    TServer = record
      Issuer: string;
      AuthorizationEndpoint: string;
      TokenEndpoint: string;
      RegistrationEndpoint: string;
      TakesMetadataURL: Boolean;
      AuthMethods: TArray<string>;
      Scopes: TArray<string>;
      SendsIssuer: Boolean;
    end;

    /// <summary>
    ///   A token, and what it takes to renew it. The refresh token only ever goes to the server that issued it.
    /// </summary>
    TToken = record
      AccessToken: string;
      RefreshToken: string;
      Server: TServer;
      Client: TClient;
      Resource: string;

      /// <summary>
      ///   The scopes the user has been asked for, granted or not.
      /// </summary>
      Scopes: TArray<string>;

      /// <summary>
      ///   Seconds; 0 when the server did not say.
      /// </summary>
      Lifetime: Int64;

      /// <summary>
      ///   It came from the refresh token, not from a login.
      /// </summary>
      Renewed: Boolean;

      // Ticks, in milliseconds
      IssuedAt: UInt64;
      LoginAt: UInt64;
      RetryAt: UInt64;

      function Age: Int64;
      function Expired: Boolean;
      function AboutToExpire: Boolean;
    end;
  private
    FAgent: IMCPLoginAgent;
    FClients: TArray<TClient>;
    // From dynamic registration. Guarded by FLoginLock.
    FRegistered: TArray<TClient>;
    FClientName: string;
    FClientMetadataURL: string;
    FLoginLock: TCriticalSection;
    FTokensLock: TCriticalSection;
    FTokens: TDictionary<string, TToken>;
    FLoginTimeout: Cardinal;
    FRequestTimeout: Cardinal;
    FLoginInterval: Cardinal;
    FInteractive: Boolean;
    // A login is waiting for the user. Written by the thread that holds FLoginLock.
    FAsking: Boolean;
    FOnSelectServer: TMCPSelectServerFunc;

    class procedure CheckCancelled(const ACancelled: TMCPCancelCheck); static;
    class procedure CheckURL(const AURL, AServerURL, AWhat: string); static;
    class function SameIssuer(const A, B: string): Boolean; static;
    class function Text(AObject: TJSONObject; const AName: string): string; static;
    class function List(AObject: TJSONObject; const AName: string): TArray<string>; static;

    /// <summary>
    ///   What a server wrote, fit for an error message.
    /// </summary>
    class function Printable(const AText: string): string; static;

    /// <summary>
    ///   Puts what an OAuth error answer says in the place of AProblem, and returns its error code. AAnswer may be nil.
    /// </summary>
    class function ErrorOf(AAnswer: TJSONObject; var AProblem: string): string; static;

    procedure SetClientMetadataURL(const AValue: string);

    /// <summary>
    ///   Gets or, with ABody, posts to AURL. Returns the JSON object of the answer, nil when there is none; the caller
    ///   owns it. AProblem says why it is not usable: with an error status there may be both. AStatus is 0 when there
    ///   was no answer.
    /// </summary>
    function Request(const AURL, ABody: string; const AHeaders: TNetHeaders; out AStatus: Integer;
      out AProblem: string): TJSONObject;

    /// <summary>
    ///   Takes FLoginLock. Without AWaitForUser it gives up, and returns False, when the one who has it is waiting for
    ///   the user to sign in.
    /// </summary>
    function Lock(AWaitForUser: Boolean; const ACancelled: TMCPCancelCheck): Boolean;

    function FindToken(const AResourceURL: string; out AToken: TToken): Boolean;

    /// <summary>
    ///   Puts ANew in the place of AOld. False when AOld is no longer there: the user has logged out in the meantime.
    /// </summary>
    function ReplaceToken(const AResourceURL: string; const AOld, ANew: TToken): Boolean;

    /// <summary>
    ///   Renews AToken with its refresh token; FLoginLock has to be held. False when the authorization server does not
    ///   take the refresh token any more, which is then forgotten. Raises when it could not be asked.
    /// </summary>
    function Refresh(const AResourceURL: string; const AToken: TToken): Boolean;

    function FindClient(const AIssuer: string; out AClient: TClient): Boolean;

    /// <summary>
    ///   The client id for AServer: the one from AddClient, the metadata URL, or a dynamic registration, in this order.
    /// </summary>
    function ObtainClient(const AServer: TServer; const AServerURL, ARedirectURI: string;
      const AScopes: TArray<string>): TClient;

    /// <summary>
    ///   Dynamic registration (RFC 7591).
    /// </summary>
    function RegisterClient(const AServer: TServer; const ARedirectURI: string; const AScopes: TArray<string>): TClient;

    /// <summary>
    ///   Drops a registration that may be the reason of a failure, so that the next login makes a new one.
    /// </summary>
    procedure ForgetRegistration(const AClient: TClient);

    function FindResource(const AChallenge: TMCPAuthChallenge): TResource;
    function SelectIssuer(const AResource: TResource): string;
    function FindServer(const AIssuer, AServerURL: string): TServer;

    /// <summary>
    ///   Has the user sign in. The scopes of APrevious are asked for again, so that a new one does not cost the others.
    /// </summary>
    function Login(const AChallenge: TMCPAuthChallenge; const APrevious: TToken;
      const ACancelled: TMCPCancelCheck): TToken;
    class function CodeOf(const AQuery, AState: string; const AServer: TServer): string; static;

    /// <summary>
    ///   Sends AGrant to the token endpoint of AToken.Server, and puts the answer into AToken. When it raises, ARefused
    ///   tells whether the server turned the grant down, or could not deal with it now.
    /// </summary>
    procedure RequestToken(var AToken: TToken; const AGrant: string; out ARefused: Boolean);
  public
    constructor Create(const AAgent: IMCPLoginAgent);
    destructor Destroy; override;

    /// <summary>
    ///   The client id the application was registered with at the authorization server AIssuer. It is never used with
    ///   another server. A desktop application is a public client and has no secret.
    /// </summary>
    procedure AddClient(const AIssuer, AClientId: string; const AClientSecret: string = '');

    /// <summary>
    ///   The name the user sees when asked to authorize the application, sent with a dynamic registration. The name of
    ///   the executable by default.
    /// </summary>
    property ClientName: string read FClientName write FClientName;

    /// <summary>
    ///   The https URL where the application publishes its Client ID Metadata Document. It is the client id for the
    ///   authorization servers that support this, unless AddClient knows a better one.
    /// </summary>
    property ClientMetadataURL: string read FClientMetadataURL write SetClientMetadataURL;

    /// <summary>
    ///   Forgets the token for a server: the next request signs in again. The authorization server is not told, and the
    ///   browser may still be signed in there.
    /// </summary>
    procedure Logout(const AResourceURL: string);

    function AccessToken(const AResourceURL: string; const ACancelled: TMCPCancelCheck): string;
    function HandleChallenge(const AChallenge: TMCPAuthChallenge; const ACancelled: TMCPCancelCheck): Boolean;

    property LoginTimeout: Cardinal read FLoginTimeout write FLoginTimeout;
    property RequestTimeout: Cardinal read FRequestTimeout write FRequestTimeout;

    /// <summary>
    ///   False to renew tokens but never ask the user to sign in: the refusal of the server reaches the caller. For a
    ///   service, or while nobody is at the screen. True by default; can be changed at any time.
    /// </summary>
    property Interactive: Boolean read FInteractive write FInteractive;

    /// <summary>
    ///   Seconds that have to pass after a login before a refusal of its token starts another. Until then the refusal
    ///   raises an EMCPAuthorizationError: it is the configuration that is wrong, not the token.
    /// </summary>
    property LoginInterval: Cardinal read FLoginInterval write FLoginInterval;

    /// <summary>
    ///   Without it, the first server AddClient knows is used, or simply the first.
    /// </summary>
    property OnSelectServer: TMCPSelectServerFunc read FOnSelectServer write FOnSelectServer;
  end;

resourcestring
  SMCPAuthNoAgent = 'TMCPOAuthAuthorizer needs a login agent';
  SMCPAuthURLInvalid = 'it is not a valid absolute URL';
  SMCPAuthURLCredentials = 'it contains a user name';
  SMCPAuthURLScheme = 'it is not https';
  SMCPAuthURLLoopback = 'plain http is accepted on loopback only, for an MCP server on loopback';
  SMCPAuthURLRefused = 'The %s [%s] cannot be used: %s';
  SMCPAuthNoResourceMetadata = 'The server [%s] asks for authorization but does not say from whom: no protected ' +
    'resource metadata found. Tried: %s';
  SMCPAuthResourceMismatch = 'The metadata of [%s] is about another resource, [%s]';
  SMCPAuthNoServers = 'The metadata of [%s] names no authorization server';
  SMCPAuthServerNotListed = 'The authorization server [%s] is not one the resource names';
  SMCPAuthNoServerMetadata = 'No usable metadata for the authorization server [%s]. Tried: %s';
  SMCPAuthIssuerMismatch = 'it declares the issuer [%s]';
  SMCPAuthNoEndpoints = 'The authorization server [%s] does not publish an authorization and a token endpoint';
  SMCPAuthNoPkce = 'The authorization server [%s] does not declare support for PKCE with S256 ' +
    '(code_challenge_methods_supported), which MCP requires';
  SMCPAuthNoClient = 'There is no client id for the authorization server [%s], and it has no dynamic registration: ' +
    'register the application there and pass the id to AddClient';
  SMCPAuthNoClientMetadata = 'There is no client id for the authorization server [%s]. It accepts the URL of a client ' +
    'metadata document: set ClientMetadataURL, or register the application there and pass the id to AddClient';
  SMCPAuthMetadataURL = 'The client metadata URL [%s] cannot be used: %s';
  SMCPAuthMetadataURLPath = 'it needs a path, and neither a fragment nor dot segments';
  SMCPAuthRegistrationRefused = 'The authorization server [%s] refused to register the application: %s';
  SMCPAuthRegistrationInvalid = 'it answered without a client id';
  SMCPAuthStateMismatch = 'The answer of the login does not belong to this request';
  SMCPAuthIssMissing = 'The answer of the login does not say which server it is from, though [%s] declares it would';
  SMCPAuthIssMismatch = 'The answer of the login is from another authorization server, not from [%s]. A server that ' +
    'republishes the metadata of its authorization server (EnableMetadataProxy) causes this as well';
  SMCPAuthLoginRefused = 'The authorization server refused the login: %s';
  SMCPAuthNoCode = 'The answer of the login has no authorization code';
  SMCPAuthTokenRefused = 'The authorization server refused to issue a token: %s';
  SMCPAuthTokenInvalid = 'The authorization server answered without a usable bearer token';
  SMCPAuthTokenRejected = 'The server [%s] refuses the token the user has just signed in for: %s';
  SMCPAuthScopeRejected = 'The server [%s] needs the scope "%s", and the token still does not have it after the user ' +
    'has signed in for it. Logout starts over';
  SMCPAuthNotJSON = 'the answer is not a JSON object';
  SMCPAuthTooLarge = 'the answer is too large';
  SMCPAuthCancelled = 'The login was cancelled';

implementation

uses
  System.Math, System.NetEncoding, System.Hash, System.Net.HttpClient,

  MCPConnect.Security.Jwks;

const
  RESOURCE_METADATA_PATH = '/.well-known/oauth-protected-resource';
  OFFLINE_ACCESS = 'offline_access';

{$IFDEF MSWINDOWS}
const
  BCRYPT_USE_SYSTEM_PREFERRED_RNG = $00000002;

function BCryptGenRandom(AAlgorithm: Pointer; ABuffer: PByte; ACount, AFlags: Cardinal): Integer; stdcall;
  external 'bcrypt.dll';
{$ENDIF}

function RandomBytes(ACount: Integer): TBytes;
{$IFNDEF MSWINDOWS}
var
  LStream: TFileStream;
{$ENDIF}
begin
  SetLength(Result, ACount);
  // Never System.Random: its state can be worked out from what it produced
  {$IFDEF MSWINDOWS}
  if BCryptGenRandom(nil, PByte(Result), ACount, BCRYPT_USE_SYSTEM_PREFERRED_RNG) <> 0 then
    RaiseLastOSError;
  {$ELSE}
  LStream := TFileStream.Create('/dev/urandom', fmOpenRead or fmShareDenyNone);
  try
    LStream.ReadBuffer(Result, ACount);
  finally
    LStream.Free;
  end;
  {$ENDIF}
end;

function Base64URL(const ABytes: TBytes): string;
begin
  Result := TNetEncoding.Base64String.EncodeBytesToString(ABytes)
    .Replace('+', '-').Replace('/', '_').TrimRight(['=']);
end;

function Contains(const AList: TArray<string>; const AValue: string): Boolean;
var
  LItem: string;
begin
  for LItem in AList do
    if LItem = AValue then
      Exit(True);
  Result := False;
end;

{ EMCPAuthorizationError }

constructor EMCPAuthorizationError.Create(AStage: TMCPAuthStage; const AMessage, AOAuthError: string);
begin
  inherited Create(AMessage);
  FStage := AStage;
  FOAuthError := AOAuthError;
end;

{ TMCPOAuthURL }

class function TMCPOAuthURL.Parse(const AURL: string; out AURI: TURI): Boolean;
begin
  try
    AURI := TURI.Create(AURL);
    Result := (AURI.Scheme <> '') and (AURI.Host <> '');
  except
    on ENetURIException do
      Result := False;
  end;
end;

class function TMCPOAuthURL.IsLoopbackHost(const AHost: string): Boolean;
var
  LParts: TArray<string>;
  LPart: string;
  LValue: Integer;
begin
  if SameText(AHost, 'localhost') or (AHost = '::1') or (AHost = '[::1]') then
    Exit(True);

  // All of it, or 127.example.com would pass
  LParts := AHost.Split(['.']);
  if (Length(LParts) <> 4) or (LParts[0] <> '127') then
    Exit(False);
  for LPart in LParts do
    if not TryStrToInt(LPart, LValue) or (LValue < 0) or (LValue > 255) then
      Exit(False);
  Result := True;
end;

class function TMCPOAuthURL.Check(const AURL, AServerURL: string): string;
const
  // RFC 3986: reserved, unreserved and the percent sign
  URL_CHARS = ['A'..'Z', 'a'..'z', '0'..'9', '-', '.', '_', '~', ':', '/', '?', '#', '[', ']', '@', '!', '$', '&', '''',
    '(', ')', '*', '+', ',', ';', '=', '%'];
var
  LChar: Char;
  LURI, LServer: TURI;
begin
  for LChar in AURL do
    if not CharInSet(LChar, URL_CHARS) then
      Exit(SMCPAuthURLInvalid);
  if not Parse(AURL, LURI) then
    Exit(SMCPAuthURLInvalid);
  if (LURI.Username <> '') or (LURI.Password <> '') then
    Exit(SMCPAuthURLCredentials);

  if SameText(LURI.Scheme, 'https') then
    Exit('');
  if not SameText(LURI.Scheme, 'http') then
    Exit(SMCPAuthURLScheme);
  if not IsLoopbackHost(LURI.Host) or not Parse(AServerURL, LServer) or not IsLoopbackHost(LServer.Host) then
    Exit(SMCPAuthURLLoopback);
  Result := '';
end;

class function TMCPOAuthURL.Covers(const AResource, AServerURL: string): Boolean;
var
  LResource, LServer: TURI;
  LPath: string;
begin
  if not Parse(AResource, LResource) or not Parse(AServerURL, LServer) or (LResource.Fragment <> '') then
    Exit(False);
  if not SameText(LResource.Scheme, LServer.Scheme) or not SameText(LResource.Host, LServer.Host) or
    (LResource.Port <> LServer.Port) then
    Exit(False);

  LPath := LResource.Path.TrimRight(['/']) + '/';
  Result := (LServer.Path.TrimRight(['/']) + '/').StartsWith(LPath);
end;

class function TMCPOAuthURL.ResourceMetadataURLs(const AServerURL: string): TArray<string>;
var
  LURL, LOrigin, LPath: string;
  LStart: Integer;
begin
  // By hand, as TOAuthMetadataProvider.DiscoveryUrlsFor does: TURI would write the default port into the URL
  LURL := AServerURL;
  LStart := LURL.IndexOfAny(['?', '#']);
  if LStart >= 0 then
    LURL := LURL.Substring(0, LStart);

  LStart := LURL.IndexOf('/', LURL.IndexOf('://') + 3);
  if LStart < 0 then
    LStart := LURL.Length;
  LOrigin := LURL.Substring(0, LStart);
  LPath := LURL.Substring(LStart);

  Result := [LOrigin + RESOURCE_METADATA_PATH];
  if (LPath <> '') and (LPath <> '/') then
    Result := [LOrigin + RESOURCE_METADATA_PATH + LPath] + Result;
end;

class function TMCPOAuthURL.Encode(const AValue: string): string;
var
  LByte: Byte;
begin
  Result := '';
  for LByte in TEncoding.UTF8.GetBytes(AValue) do
    if AnsiChar(LByte) in ['A'..'Z', 'a'..'z', '0'..'9', '-', '.', '_', '~'] then
      Result := Result + Char(LByte)
    else
      Result := Result + '%' + IntToHex(LByte, 2);
end;

class function TMCPOAuthURL.ParseQuery(const AQuery: string): TDictionary<string, string>;

  function Decode(const AText: string): string;
  var
    LBytes: TBytes;
    LIndex, LCount, LValue, LCode: Integer;
  begin
    // One byte for each character is the most it can take
    SetLength(LBytes, AText.Length);
    LCount := 0;
    LIndex := 0;
    while LIndex < AText.Length do
    begin
      LValue := Ord(AText.Chars[LIndex]);
      if AText.Chars[LIndex] = '+' then
        LValue := Ord(' ')
      else if (AText.Chars[LIndex] = '%') and (LIndex + 2 < AText.Length) and
        TryStrToInt('$' + AText.Substring(LIndex + 1, 2), LCode) then
      begin
        LValue := LCode;
        Inc(LIndex, 2);
      end;
      if LValue < 256 then
      begin
        LBytes[LCount] := LValue;
        Inc(LCount);
      end;
      Inc(LIndex);
    end;
    try
      Result := TEncoding.UTF8.GetString(LBytes, 0, LCount);
    except
      on EEncodingError do
        Result := '';
    end;
  end;

var
  LPair, LName: string;
  LEquals: Integer;
begin
  Result := TDictionary<string, string>.Create;
  try
    for LPair in AQuery.Split(['&'], TStringSplitOptions.ExcludeEmpty) do
    begin
      LEquals := LPair.IndexOf('=');
      if LEquals < 0 then
        LEquals := LPair.Length;
      LName := Decode(LPair.Substring(0, LEquals));
      if not Result.ContainsKey(LName) then
        Result.Add(LName, Decode(LPair.Substring(LEquals + 1)));
    end;
  except
    Result.Free;
    raise;
  end;
end;

{ TMCPPkce }

class function TMCPPkce.RandomText: string;
begin
  Result := Base64URL(RandomBytes(32));
end;

class function TMCPPkce.ChallengeOf(const AVerifier: string): string;
begin
  Result := Base64URL(THashSHA2.GetHashBytes(AVerifier));
end;

class function TMCPPkce.New: TMCPPkce;
begin
  Result.Verifier := RandomText;
  Result.Challenge := ChallengeOf(Result.Verifier);
end;

{ TMCPOAuthAuthorizer.TToken }

function TMCPOAuthAuthorizer.TToken.Age: Int64;
begin
  Result := (TThread.GetTickCount64 - IssuedAt) div 1000;
end;

function TMCPOAuthAuthorizer.TToken.Expired: Boolean;
begin
  Result := (AccessToken = '') or ((Lifetime > 0) and (Age >= Lifetime));
end;

function TMCPOAuthAuthorizer.TToken.AboutToExpire: Boolean;
begin
  Result := Expired or ((Lifetime > 0) and (Age >= Lifetime - Min(MCP_OAUTH_REFRESH_MARGIN, Lifetime div 4)));
end;

{ TMCPOAuthAuthorizer }

constructor TMCPOAuthAuthorizer.Create(const AAgent: IMCPLoginAgent);
begin
  inherited Create;
  if not Assigned(AAgent) then
    raise EMCPAuthorizationError.Create(TMCPAuthStage.Login, SMCPAuthNoAgent);

  FAgent := AAgent;
  FLoginTimeout := MCP_OAUTH_LOGIN_TIMEOUT;
  FRequestTimeout := MCP_OAUTH_REQUEST_TIMEOUT;
  FLoginInterval := MCP_OAUTH_LOGIN_INTERVAL;
  FClientName := ChangeFileExt(ExtractFileName(GetModuleName(MainInstance)), '');
  FInteractive := True;
  FLoginLock := TCriticalSection.Create;
  FTokensLock := TCriticalSection.Create;
  FTokens := TDictionary<string, TToken>.Create;
end;

destructor TMCPOAuthAuthorizer.Destroy;
begin
  FTokens.Free;
  FTokensLock.Free;
  FLoginLock.Free;
  inherited;
end;

class procedure TMCPOAuthAuthorizer.CheckCancelled(const ACancelled: TMCPCancelCheck);
begin
  if ACancelled() then
    raise EMCPClientCancelledError.Create(SMCPAuthCancelled);
end;

class procedure TMCPOAuthAuthorizer.CheckURL(const AURL, AServerURL, AWhat: string);
var
  LProblem: string;
begin
  LProblem := TMCPOAuthURL.Check(AURL, AServerURL);
  if LProblem <> '' then
    raise EMCPAuthorizationError.Create(TMCPAuthStage.Discovery,
      Format(SMCPAuthURLRefused, [AWhat, Printable(AURL), LProblem]));
end;

class function TMCPOAuthAuthorizer.SameIssuer(const A, B: string): Boolean;
begin
  // RFC 8414 wants them identical. One trailing slash is let through because "authorization_servers" often lacks the
  // one of the issuer: TOAuthConfig.AddAuthorizationServer, for one, removes it. Nothing else is folded.
  Result := (A <> '') and ((A = B) or (A + '/' = B) or (A = B + '/'));
end;

class function TMCPOAuthAuthorizer.Text(AObject: TJSONObject; const AName: string): string;
var
  LValue: TJSONValue;
begin
  LValue := AObject.Values[AName];
  if LValue is TJSONString then
    Result := LValue.Value
  else
    Result := '';
end;

class function TMCPOAuthAuthorizer.List(AObject: TJSONObject; const AName: string): TArray<string>;
var
  LValue, LItem: TJSONValue;
begin
  Result := [];
  LValue := AObject.Values[AName];
  if LValue is TJSONArray then
    for LItem in TJSONArray(LValue) do
      if (LItem is TJSONString) and (LItem.Value <> '') then
        Result := Result + [LItem.Value];
end;

class function TMCPOAuthAuthorizer.Printable(const AText: string): string;
const
  MAX_LENGTH = 300;
var
  LIndex: Integer;
begin
  Result := AText.Substring(0, MAX_LENGTH);
  for LIndex := 1 to Length(Result) do
    if (Result[LIndex] < ' ') or (Result[LIndex] = #127) then
      Result[LIndex] := ' ';
end;

class function TMCPOAuthAuthorizer.ErrorOf(AAnswer: TJSONObject; var AProblem: string): string;
begin
  Result := '';
  if not Assigned(AAnswer) then
    Exit;

  Result := Text(AAnswer, 'error');
  if Text(AAnswer, 'error_description') <> '' then
    AProblem := Text(AAnswer, 'error_description')
  else if Result <> '' then
    AProblem := Result;
end;

procedure TMCPOAuthAuthorizer.SetClientMetadataURL(const AValue: string);
var
  LProblem, LPath: string;
begin
  if AValue <> '' then
  begin
    // The authorization server reads it, so not even loopback can be plain http
    LProblem := TMCPOAuthURL.Check(AValue, '');
    if LProblem = SMCPAuthURLLoopback then
      LProblem := SMCPAuthURLScheme;
    if LProblem = '' then
    begin
      LPath := TURI.Create(AValue).Path + '/';
      if (LPath = '/') or (LPath = '//') or AValue.Contains('#') or AValue.Contains('/./') or AValue.Contains('/../') then
        LProblem := SMCPAuthMetadataURLPath;
    end;
    if LProblem <> '' then
      raise EMCPAuthorizationError.Create(TMCPAuthStage.Registration,
        Format(SMCPAuthMetadataURL, [Printable(AValue), LProblem]));
  end;
  FClientMetadataURL := AValue;
end;

function TMCPOAuthAuthorizer.Request(const AURL, ABody: string; const AHeaders: TNetHeaders; out AStatus: Integer;
  out AProblem: string): TJSONObject;
var
  LHTTP: THTTPClient;
  LResponse: IHTTPResponse;
  LSource: TStringStream;
  LHeaders: TNetHeaders;
  LValue: TJSONValue;
  LTooLarge: Boolean;
begin
  Result := nil;
  AProblem := '';
  AStatus := 0;
  LTooLarge := False;

  LSource := nil;
  LHTTP := THTTPClient.Create;
  try
    LHTTP.ConnectionTimeout := FRequestTimeout;
    LHTTP.ResponseTimeout := FRequestTimeout;
    // Whoever answers at the other end of a redirect also writes the document, and can claim any issuer in it. At the
    // token endpoint it would be handed the code and the verifier.
    LHTTP.HandleRedirects := False;
    // Nor is the Windows account of the user for a server that asks for it: these URLs are not the user's choice
    LHTTP.UseDefaultCredentials := False;
    LHTTP.ReceiveDataCallBack :=
      procedure(const ASender: TObject; AContentLength, AReadCount: Int64; var AAbort: Boolean)
      begin
        if AReadCount > MCP_OAUTH_MAX_DOCUMENT then
        begin
          LTooLarge := True;
          AAbort := True;
        end;
      end;

    LHeaders := AHeaders + [TNameValuePair.Create('Accept', 'application/json')];

    try
      if ABody = '' then
        LResponse := LHTTP.Get(AURL, nil, LHeaders)
      else
      begin
        LSource := TStringStream.Create(ABody, TEncoding.UTF8);
        LResponse := LHTTP.Post(AURL, LSource, nil, LHeaders);
      end;

      AStatus := LResponse.StatusCode;
      if LTooLarge then
      begin
        AProblem := SMCPAuthTooLarge;
        Exit;
      end;

      LValue := TJSONObject.ParseJSONValue(LResponse.ContentAsString(TEncoding.UTF8));
      if LValue is TJSONObject then
        Result := TJSONObject(LValue)
      else
      begin
        LValue.Free;
        AProblem := SMCPAuthNotJSON;
      end;

      // 201 is what a registration answers
      if (LResponse.StatusCode <> 200) and (LResponse.StatusCode <> 201) then
        AProblem := Format('HTTP %d', [LResponse.StatusCode]);
    except
      on E: Exception do
      begin
        FreeAndNil(Result);
        if LTooLarge then
          AProblem := SMCPAuthTooLarge
        else
          AProblem := E.Message;
      end;
    end;
  finally
    LHTTP.Free;
    LSource.Free;
  end;
end;

procedure TMCPOAuthAuthorizer.AddClient(const AIssuer, AClientId, AClientSecret: string);
var
  LClient: TClient;
begin
  LClient := Default(TClient);
  LClient.Issuer := AIssuer;
  LClient.Id := AClientId;
  LClient.Secret := AClientSecret;
  FClients := FClients + [LClient];
end;

function TMCPOAuthAuthorizer.FindClient(const AIssuer: string; out AClient: TClient): Boolean;
var
  LClient: TClient;
begin
  for LClient in FClients do
    if SameIssuer(LClient.Issuer, AIssuer) then
    begin
      AClient := LClient;
      Exit(True);
    end;
  Result := False;
end;

function TMCPOAuthAuthorizer.ObtainClient(const AServer: TServer; const AServerURL, ARedirectURI: string;
  const AScopes: TArray<string>): TClient;
var
  LClient: TClient;
  LScope: string;
  LEnough: Boolean;
begin
  if FindClient(AServer.Issuer, Result) then
    Exit;

  if AServer.TakesMetadataURL and (FClientMetadataURL <> '') then
  begin
    // The one id that is good for every server: they all read it from the same place
    Result := Default(TClient);
    Result.Issuer := AServer.Issuer;
    Result.Id := FClientMetadataURL;
    Exit;
  end;

  if AServer.RegistrationEndpoint = '' then
  begin
    if AServer.TakesMetadataURL then
      raise EMCPAuthorizationError.Create(TMCPAuthStage.Registration, Format(SMCPAuthNoClientMetadata, [AServer.Issuer]));
    raise EMCPAuthorizationError.Create(TMCPAuthStage.Registration, Format(SMCPAuthNoClient, [AServer.Issuer]));
  end;

  for LClient in FRegistered do
    if (LClient.Issuer = AServer.Issuer) and (LClient.RedirectURI = ARedirectURI) then
    begin
      LEnough := True;
      for LScope in AScopes do
        LEnough := LEnough and Contains(LClient.Scopes, LScope);
      if LEnough then
        Exit(LClient);
    end;

  CheckURL(AServer.RegistrationEndpoint, AServerURL, 'registration endpoint');
  Result := RegisterClient(AServer, ARedirectURI, AScopes);
  FRegistered := FRegistered + [Result];
end;

function TMCPOAuthAuthorizer.RegisterClient(const AServer: TServer; const ARedirectURI: string;
  const AScopes: TArray<string>): TClient;
var
  LBody, LAnswer: TJSONObject;
  LText, LMethod, LProblem, LError: string;
  LStatus: Integer;
begin
  // A secret in a desktop application is not one: only for a server that insists
  LMethod := 'none';
  if (Length(AServer.AuthMethods) > 0) and not Contains(AServer.AuthMethods, 'none') then
    if Contains(AServer.AuthMethods, 'client_secret_basic') then
      LMethod := 'client_secret_basic'
    else if Contains(AServer.AuthMethods, 'client_secret_post') then
      LMethod := 'client_secret_post';

  LBody := TJSONObject.Create;
  try
    LBody.AddPair('client_name', FClientName);
    LBody.AddPair('redirect_uris', TJSONArray.Create.Add(ARedirectURI));
    LBody.AddPair('grant_types', TJSONArray.Create.Add('authorization_code').Add('refresh_token'));
    LBody.AddPair('response_types', TJSONArray.Create.Add('code'));
    LBody.AddPair('token_endpoint_auth_method', LMethod);
    // Without it an OpenID Connect server takes the client for a web application, and refuses a loopback redirect
    LBody.AddPair('application_type', 'native');
    if Length(AScopes) > 0 then
      LBody.AddPair('scope', string.Join(' ', AScopes));
    LText := LBody.ToJSON;
  finally
    LBody.Free;
  end;

  LAnswer := Request(AServer.RegistrationEndpoint, LText,
    [TNameValuePair.Create('Content-Type', 'application/json')], LStatus, LProblem);
  try
    LError := '';
    if LProblem <> '' then
      LError := ErrorOf(LAnswer, LProblem)
    else if Text(LAnswer, 'client_id') = '' then
      LProblem := SMCPAuthRegistrationInvalid;
    if LProblem <> '' then
      raise EMCPAuthorizationError.Create(TMCPAuthStage.Registration,
        Format(SMCPAuthRegistrationRefused, [AServer.Issuer, Printable(LProblem)]), LError);

    Result := Default(TClient);
    Result.Issuer := AServer.Issuer;
    Result.Id := Text(LAnswer, 'client_id');
    Result.RedirectURI := ARedirectURI;
    Result.Scopes := AScopes;
    // The server may have decided otherwise
    Result.AuthMethod := Text(LAnswer, 'token_endpoint_auth_method');
    if Result.AuthMethod <> 'none' then
      Result.Secret := Text(LAnswer, 'client_secret');
  finally
    LAnswer.Free;
  end;
end;

procedure TMCPOAuthAuthorizer.ForgetRegistration(const AClient: TClient);
var
  LClient: TClient;
  LKept: TArray<TClient>;
begin
  LKept := [];
  for LClient in FRegistered do
    if (LClient.Issuer <> AClient.Issuer) or (LClient.Id <> AClient.Id) then
      LKept := LKept + [LClient];
  FRegistered := LKept;
end;

procedure TMCPOAuthAuthorizer.Logout(const AResourceURL: string);
begin
  FTokensLock.Enter;
  try
    FTokens.Remove(AResourceURL);
  finally
    FTokensLock.Leave;
  end;
end;

function TMCPOAuthAuthorizer.Lock(AWaitForUser: Boolean; const ACancelled: TMCPCancelCheck): Boolean;
begin
  // No plain Enter: the thread that holds it may be waiting for a person
  while not FLoginLock.TryEnter do
  begin
    CheckCancelled(ACancelled);
    if FAsking and not AWaitForUser then
      Exit(False);
    Sleep(50);
  end;
  Result := True;
end;

function TMCPOAuthAuthorizer.FindToken(const AResourceURL: string; out AToken: TToken): Boolean;
begin
  FTokensLock.Enter;
  try
    Result := FTokens.TryGetValue(AResourceURL, AToken);
  finally
    FTokensLock.Leave;
  end;
  if not Result then
    AToken := Default(TToken);
end;

function TMCPOAuthAuthorizer.ReplaceToken(const AResourceURL: string; const AOld, ANew: TToken): Boolean;
var
  LCurrent: TToken;
begin
  FTokensLock.Enter;
  try
    Result := FTokens.TryGetValue(AResourceURL, LCurrent) and (LCurrent.IssuedAt = AOld.IssuedAt) and
      (LCurrent.AccessToken = AOld.AccessToken);
    if Result then
      FTokens[AResourceURL] := ANew;
  finally
    FTokensLock.Leave;
  end;
end;

function TMCPOAuthAuthorizer.Refresh(const AResourceURL: string; const AToken: TToken): Boolean;
var
  LToken: TToken;
  LRefused: Boolean;
begin
  LToken := AToken;
  LRefused := False;
  try
    // A server that rotates refresh tokens sends a new one; from another the old one goes on being good
    RequestToken(LToken, 'grant_type=refresh_token&refresh_token=' + TMCPOAuthURL.Encode(AToken.RefreshToken), LRefused);
    LToken.Renewed := True;
    LToken.RetryAt := 0;
    Result := ReplaceToken(AResourceURL, AToken, LToken);
  except
    on E: EMCPAuthorizationError do
    begin
      LToken := AToken;
      if E.OAuthError = 'invalid_client' then
        ForgetRegistration(AToken.Client);
      if LRefused then
        LToken.RefreshToken := ''
      else
        LToken.RetryAt := TThread.GetTickCount64 + MCP_OAUTH_REFRESH_RETRY * 1000;
      ReplaceToken(AResourceURL, AToken, LToken);
      if not LRefused then
        raise;
      Result := False;
    end;
  end;
end;

function TMCPOAuthAuthorizer.AccessToken(const AResourceURL: string; const ACancelled: TMCPCancelCheck): string;

  function Usable(const AToken: TToken): string;
  begin
    if AToken.Expired then
      Result := ''
    else
      Result := AToken.AccessToken;
  end;

var
  LToken: TToken;
begin
  if not FindToken(AResourceURL, LToken) or not LToken.AboutToExpire or (LToken.RefreshToken = '') then
    Exit(Usable(LToken));

  if LToken.Expired then
  begin
    // Someone is signing in: go without a token, and let HandleChallenge decide whether this request can wait
    if not Lock(False, ACancelled) then
      Exit('');
  end
  // Still good: worth renewing, but not worth waiting for
  else if (TThread.GetTickCount64 < LToken.RetryAt) or not FLoginLock.TryEnter then
    Exit(Usable(LToken));

  try
    // Again, now that no one else can change it
    if FindToken(AResourceURL, LToken) and LToken.AboutToExpire and (LToken.RefreshToken <> '') then
    begin
      try
        Refresh(AResourceURL, LToken);
      except
        on E: EMCPAuthorizationError do
          if LToken.Expired then
            raise;
      end;
      FindToken(AResourceURL, LToken);
    end;
    Result := Usable(LToken);
  finally
    FLoginLock.Leave;
  end;
end;

function TMCPOAuthAuthorizer.HandleChallenge(const AChallenge: TMCPAuthChallenge;
  const ACancelled: TMCPCancelCheck): Boolean;
var
  LReason, LScope: string;
  LInteractive, LAsked: Boolean;
  LToken, LNew: TToken;
begin
  LInteractive := AChallenge.Interactive and FInteractive;
  if not Lock(LInteractive, ACancelled) then
    Exit(False);
  try
    CheckCancelled(ACancelled);
    FindToken(AChallenge.ResourceURL, LToken);

    // Another call renewed it while this one was being refused, or waiting above
    if not LToken.Expired and (LToken.AccessToken <> AChallenge.Token) then
      Exit(True);

    if AChallenge.IsInsufficientScope then
    begin
      // Only the user can grant more, and only if the server says what
      if not LInteractive or (Length(AChallenge.Scopes) = 0) then
        Exit(False);

      // Whether the token has a scope is for the MCP server to say. When it still does not after the user was asked for
      // it, asking again would open the browser at every call.
      LAsked := True;
      for LScope in AChallenge.Scopes do
        LAsked := LAsked and Contains(LToken.Scopes, LScope);
      if LAsked then
        raise EMCPAuthorizationError.Create(TMCPAuthStage.Token,
          Format(SMCPAuthScopeRejected, [AChallenge.ResourceURL, Printable(AChallenge.Scope)]), AChallenge.Error);
    end
    else
    begin
      // Not when the token refused has just come from there
      if (LToken.RefreshToken <> '') and
        (LToken.Expired or not LToken.Renewed or (LToken.Age >= MCP_OAUTH_REFRESH_MARGIN)) then
      begin
        if Refresh(AChallenge.ResourceURL, LToken) then
          Exit(True);
        CheckCancelled(ACancelled);
      end;

      if not LInteractive then
        Exit(False);

      // Not the token but the configuration is wrong - the audience, the issuer. The browser would open again and again.
      if not LToken.Expired and (TThread.GetTickCount64 - LToken.LoginAt < UInt64(FLoginInterval) * 1000) then
      begin
        LReason := AChallenge.ErrorDescription;
        if LReason = '' then
          LReason := AChallenge.Error;
        if LReason = '' then
          LReason := Format('HTTP %d', [AChallenge.StatusCode]);
        raise EMCPAuthorizationError.Create(TMCPAuthStage.Token,
          Format(SMCPAuthTokenRejected, [AChallenge.ResourceURL, Printable(LReason)]), AChallenge.Error);
      end;
    end;

    // The token at hand stays until there is a new one: when the user does not grant more, it is still good for the rest
    FAsking := True;
    try
      LNew := Login(AChallenge, LToken, ACancelled);
    finally
      FAsking := False;
    end;

    FTokensLock.Enter;
    try
      FTokens.AddOrSetValue(AChallenge.ResourceURL, LNew);
    finally
      FTokensLock.Leave;
    end;
    Result := True;
  finally
    FLoginLock.Leave;
  end;
end;

function TMCPOAuthAuthorizer.FindResource(const AChallenge: TMCPAuthChallenge): TResource;
var
  LURLs, LReport: TArray<string>;
  LURL, LProblem: string;
  LDocument: TJSONObject;
  LStatus: Integer;
begin
  // The server's own word stands alone; the well-known URLs are for one that gave none
  if AChallenge.ResourceMetadata <> '' then
    LURLs := [AChallenge.ResourceMetadata]
  else
    LURLs := TMCPOAuthURL.ResourceMetadataURLs(AChallenge.ResourceURL);

  LReport := [];
  for LURL in LURLs do
  begin
    CheckURL(LURL, AChallenge.ResourceURL, 'resource metadata URL');

    LDocument := Request(LURL, '', nil, LStatus, LProblem);
    try
      if LProblem = '' then
      begin
        Result.Identifier := Text(LDocument, 'resource');
        Result.Issuers := List(LDocument, 'authorization_servers');
        Result.Scopes := List(LDocument, 'scopes_supported');

        // A token for one resource must not be asked for in the name of another
        if not TMCPOAuthURL.Covers(Result.Identifier, AChallenge.ResourceURL) then
          raise EMCPAuthorizationError.Create(TMCPAuthStage.Discovery,
            Format(SMCPAuthResourceMismatch, [AChallenge.ResourceURL, Printable(Result.Identifier)]));
        if Length(Result.Issuers) = 0 then
          raise EMCPAuthorizationError.Create(TMCPAuthStage.Discovery,
            Format(SMCPAuthNoServers, [AChallenge.ResourceURL]));
        Exit;
      end;
    finally
      LDocument.Free;
    end;
    LReport := LReport + [Format('%s (%s)', [LURL, LProblem])];
  end;

  raise EMCPAuthorizationError.Create(TMCPAuthStage.Discovery,
    Format(SMCPAuthNoResourceMetadata, [AChallenge.ResourceURL, string.Join('; ', LReport)]));
end;

function TMCPOAuthAuthorizer.SelectIssuer(const AResource: TResource): string;
var
  LIssuer: string;
  LClient: TClient;
begin
  if Assigned(FOnSelectServer) then
  begin
    Result := FOnSelectServer(AResource.Issuers);
    if not Contains(AResource.Issuers, Result) then
      raise EMCPAuthorizationError.Create(TMCPAuthStage.Discovery, Format(SMCPAuthServerNotListed, [Result]));
    Exit;
  end;

  for LIssuer in AResource.Issuers do
    if FindClient(LIssuer, LClient) then
      Exit(LIssuer);
  Result := AResource.Issuers[0];
end;

function TMCPOAuthAuthorizer.FindServer(const AIssuer, AServerURL: string): TServer;
var
  LURL, LProblem: string;
  LReport: TArray<string>;
  LDocument: TJSONObject;
  LStatus: Integer;
begin
  CheckURL(AIssuer, AServerURL, 'authorization server');

  LReport := [];
  for LURL in TOAuthMetadataProvider.DiscoveryUrlsFor(AIssuer) do
  begin
    LDocument := Request(LURL, '', nil, LStatus, LProblem);
    try
      if LProblem = '' then
      begin
        // As the document spells it: the "iss" of the answer is compared with this one, exactly
        Result.Issuer := Text(LDocument, 'issuer');
        if SameIssuer(Result.Issuer, AIssuer) then
        begin
          Result.AuthorizationEndpoint := Text(LDocument, 'authorization_endpoint');
          Result.TokenEndpoint := Text(LDocument, 'token_endpoint');
          Result.RegistrationEndpoint := Text(LDocument, 'registration_endpoint');
          Result.TakesMetadataURL := LDocument.Values['client_id_metadata_document_supported'] is TJSONTrue;
          Result.AuthMethods := List(LDocument, 'token_endpoint_auth_methods_supported');
          Result.Scopes := List(LDocument, 'scopes_supported');
          Result.SendsIssuer := LDocument.Values['authorization_response_iss_parameter_supported'] is TJSONTrue;

          if (Result.AuthorizationEndpoint = '') or (Result.TokenEndpoint = '') then
            raise EMCPAuthorizationError.Create(TMCPAuthStage.Discovery, Format(SMCPAuthNoEndpoints, [AIssuer]));
          CheckURL(Result.AuthorizationEndpoint, AServerURL, 'authorization endpoint');
          CheckURL(Result.TokenEndpoint, AServerURL, 'token endpoint');

          // Absent means no PKCE, and the specification forbids going on without
          if not Contains(List(LDocument, 'code_challenge_methods_supported'), 'S256') then
            raise EMCPAuthorizationError.Create(TMCPAuthStage.Discovery, Format(SMCPAuthNoPkce, [AIssuer]));
          Exit;
        end;
        LProblem := Format(SMCPAuthIssuerMismatch, [Printable(Result.Issuer)]);
      end;
    finally
      LDocument.Free;
    end;
    LReport := LReport + [Format('%s (%s)', [LURL, LProblem])];
  end;

  raise EMCPAuthorizationError.Create(TMCPAuthStage.Discovery,
    Format(SMCPAuthNoServerMetadata, [AIssuer, string.Join('; ', LReport)]));
end;

function TMCPOAuthAuthorizer.Login(const AChallenge: TMCPAuthChallenge; const APrevious: TToken;
  const ACancelled: TMCPCancelCheck): TToken;
var
  LResource: TResource;
  LServer: TServer;
  LClient: TClient;
  LSession: IMCPLoginSession;
  LPkce: TMCPPkce;
  LScopes: TArray<string>;
  LState, LURL, LRedirectURI, LCode, LScope: string;
  LRefused: Boolean;

  procedure Add(const AName, AValue: string);
  begin
    if LURL.Contains('?') then
      LURL := LURL + '&'
    else
      LURL := LURL + '?';
    LURL := LURL + AName + '=' + TMCPOAuthURL.Encode(AValue);
  end;

begin
  LResource := FindResource(AChallenge);
  CheckCancelled(ACancelled);
  LServer := FindServer(SelectIssuer(LResource), AChallenge.ResourceURL);
  CheckCancelled(ACancelled);

  // What the challenge asks for is what the operation needs; the metadata only says what there is
  LScopes := AChallenge.Scopes;
  if Length(LScopes) = 0 then
    LScopes := LResource.Scopes;
  // Another server may not know them
  if APrevious.Server.Issuer = LServer.Issuer then
    for LScope in APrevious.Scopes do
      if not Contains(LScopes, LScope) then
        LScopes := LScopes + [LScope];
  // What some servers want before they give a refresh token. Not on its own: no scope at all means the default ones.
  if (Length(LScopes) > 0) and Contains(LServer.Scopes, OFFLINE_ACCESS) and not Contains(LScopes, OFFLINE_ACCESS) then
    LScopes := LScopes + [OFFLINE_ACCESS];

  LSession := FAgent.Start;
  LRedirectURI := LSession.RedirectURI;
  LClient := ObtainClient(LServer, AChallenge.ResourceURL, LRedirectURI, LScopes);
  CheckCancelled(ACancelled);
  LPkce := TMCPPkce.New;
  LState := TMCPPkce.RandomText;

  LURL := LServer.AuthorizationEndpoint;
  Add('response_type', 'code');
  Add('client_id', LClient.Id);
  Add('redirect_uri', LRedirectURI);
  Add('code_challenge', LPkce.Challenge);
  Add('code_challenge_method', 'S256');
  Add('state', LState);
  Add('resource', LResource.Identifier);
  if Length(LScopes) > 0 then
    Add('scope', string.Join(' ', LScopes));

  Result := Default(TToken);
  Result.Server := LServer;
  Result.Client := LClient;
  Result.Resource := LResource.Identifier;
  Result.Scopes := LScopes;
  try
    LCode := CodeOf(LSession.Authorize(LURL, LState, FLoginTimeout, ACancelled), LState, LServer);
    LSession := nil;
    CheckCancelled(ACancelled);

    RequestToken(Result, 'grant_type=authorization_code&code=' + TMCPOAuthURL.Encode(LCode) +
      '&redirect_uri=' + TMCPOAuthURL.Encode(LRedirectURI) +
      '&code_verifier=' + TMCPOAuthURL.Encode(LPkce.Verifier), LRefused);
  except
    on E: Exception do
    begin
      // A server that no longer knows the client says so in the browser only: here it looks like a user who never came
      // back. A user who said no is the one case where the client is certainly good.
      if not (E is EMCPAuthorizationError) or (EMCPAuthorizationError(E).OAuthError <> 'access_denied') then
        ForgetRegistration(LClient);
      raise;
    end;
  end;
  Result.LoginAt := Result.IssuedAt;
end;

class function TMCPOAuthAuthorizer.CodeOf(const AQuery, AState: string; const AServer: TServer): string;
var
  LParams: TDictionary<string, string>;
  LValue, LError: string;
begin
  LParams := TMCPOAuthURL.ParseQuery(AQuery);
  try
    // Whose answer it is comes first: until then not even its error text is to be believed
    if not LParams.TryGetValue('state', LValue) or (LValue <> AState) then
      raise EMCPAuthorizationError.Create(TMCPAuthStage.Login, SMCPAuthStateMismatch);

    if LParams.TryGetValue('iss', LValue) then
    begin
      if LValue <> AServer.Issuer then
        raise EMCPAuthorizationError.Create(TMCPAuthStage.Login, Format(SMCPAuthIssMismatch, [AServer.Issuer]));
    end
    else if AServer.SendsIssuer then
      raise EMCPAuthorizationError.Create(TMCPAuthStage.Login, Format(SMCPAuthIssMissing, [AServer.Issuer]));

    if LParams.TryGetValue('error', LError) then
    begin
      if not LParams.TryGetValue('error_description', LValue) or (LValue = '') then
        LValue := LError;
      raise EMCPAuthorizationError.Create(TMCPAuthStage.Login, Format(SMCPAuthLoginRefused, [Printable(LValue)]),
        LError);
    end;

    if not LParams.TryGetValue('code', Result) or (Result = '') then
      raise EMCPAuthorizationError.Create(TMCPAuthStage.Login, SMCPAuthNoCode);
  finally
    LParams.Free;
  end;
end;

procedure TMCPOAuthAuthorizer.RequestToken(var AToken: TToken; const AGrant: string; out ARefused: Boolean);
var
  LBody, LMethod, LProblem, LError, LType, LAccessToken: string;
  LHeaders: TNetHeaders;
  LAnswer: TJSONObject;
  LStatus: Integer;
  LChar: Char;
  LValid: Boolean;

  procedure Add(const AName, AValue: string);
  begin
    LBody := LBody + '&' + AName + '=' + TMCPOAuthURL.Encode(AValue);
  end;

begin
  ARefused := False;
  LBody := AGrant;
  Add('resource', AToken.Resource);

  LMethod := AToken.Client.AuthMethod;
  if LMethod = '' then
    // Basic is the default of RFC 8414 for a server that does not say
    if (Length(AToken.Server.AuthMethods) = 0) or Contains(AToken.Server.AuthMethods, 'client_secret_basic') then
      LMethod := 'client_secret_basic'
    else
      LMethod := 'client_secret_post';

  LHeaders := [TNameValuePair.Create('Content-Type', 'application/x-www-form-urlencoded')];
  if AToken.Client.Secret = '' then
    Add('client_id', AToken.Client.Id)
  else if LMethod = 'client_secret_basic' then
    LHeaders := LHeaders + [TNameValuePair.Create('Authorization', 'Basic ' + TNetEncoding.Base64String.Encode(
      TMCPOAuthURL.Encode(AToken.Client.Id) + ':' + TMCPOAuthURL.Encode(AToken.Client.Secret)))]
  else
  begin
    Add('client_id', AToken.Client.Id);
    Add('client_secret', AToken.Client.Secret);
  end;

  LAnswer := Request(AToken.Server.TokenEndpoint, LBody, LHeaders, LStatus, LProblem);
  try
    // Too many requests, a timeout, a server error: the same grant may be good later
    ARefused := (LStatus >= 200) and (LStatus < 500) and (LStatus <> 408) and (LStatus <> 429);
    if LProblem <> '' then
    begin
      LError := ErrorOf(LAnswer, LProblem);
      raise EMCPAuthorizationError.Create(TMCPAuthStage.Token, Format(SMCPAuthTokenRefused, [Printable(LProblem)]),
        LError);
    end;

    LAccessToken := Text(LAnswer, 'access_token');
    LType := Text(LAnswer, 'token_type');

    // It goes into a header: nothing but visible characters
    LValid := (LAccessToken <> '') and ((LType = '') or SameText(LType, 'Bearer'));
    for LChar in LAccessToken do
      if (LChar <= ' ') or (LChar >= #127) then
        LValid := False;
    if not LValid then
      raise EMCPAuthorizationError.Create(TMCPAuthStage.Token, SMCPAuthTokenInvalid);

    ARefused := False;
    AToken.AccessToken := LAccessToken;
    if Text(LAnswer, 'refresh_token') <> '' then
      AToken.RefreshToken := Text(LAnswer, 'refresh_token');
    AToken.IssuedAt := TThread.GetTickCount64;
    // A number, but some servers write it as a string
    AToken.Lifetime := 0;
    if Assigned(LAnswer.Values['expires_in']) then
      AToken.Lifetime := StrToInt64Def(LAnswer.Values['expires_in'].Value, 0);
    if AToken.Lifetime < 0 then
      AToken.Lifetime := 0;
  finally
    LAnswer.Free;
  end;
end;

end.
