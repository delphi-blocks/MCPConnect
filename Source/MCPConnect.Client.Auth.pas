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
  ///   Seconds after a login in which a refusal of its token is final. Another login would give the same token.
  /// </summary>
  MCP_OAUTH_FRESH_TOKEN = 60;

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
    ///   There is no client id for that server.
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
  ///   Tokens are in memory only. An expired one means signing in again, and a request for more scopes is not acted
  ///   upon: the refusal reaches the caller.
  /// </remarks>
  TMCPOAuthAuthorizer = class(TInterfacedObject, IMCPAuthorizer)
  private type
    TClient = record
      Issuer: string;
      Id: string;
      Secret: string;
    end;

    TToken = record
      AccessToken: string;
      IssuedAt: UInt64;

      /// <summary>
      ///   Seconds; 0 when the server did not say.
      /// </summary>
      Lifetime: Int64;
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
      AuthMethods: TArray<string>;
      SendsIssuer: Boolean;
    end;
  private
    FAgent: IMCPLoginAgent;
    FClients: TArray<TClient>;
    FLoginLock: TCriticalSection;
    FTokensLock: TCriticalSection;
    FTokens: TDictionary<string, TToken>;
    FLoginTimeout: Cardinal;
    FRequestTimeout: Cardinal;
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
    ///   Gets or, with ABody, posts to AURL. Returns the JSON object of the answer, nil when there is none; the caller
    ///   owns it. AProblem says why it is not usable: with an error status there may be both.
    /// </summary>
    function Request(const AURL, ABody, AAuthorization: string; out AProblem: string): TJSONObject;

    /// <summary>
    ///   The token for AResourceURL, empty when there is none or it has expired. AAge is its age in seconds.
    /// </summary>
    function ValidToken(const AResourceURL: string; out AAge: Int64): string;

    function FindClient(const AIssuer: string; out AClient: TClient): Boolean;
    function FindResource(const AChallenge: TMCPAuthChallenge): TResource;
    function SelectIssuer(const AResource: TResource): string;
    function FindServer(const AIssuer, AServerURL: string): TServer;
    function Login(const AChallenge: TMCPAuthChallenge; const ACancelled: TMCPCancelCheck): TToken;
    class function CodeOf(const AQuery, AState: string; const AServer: TServer): string; static;
    function Redeem(const AServer: TServer; const AClient: TClient;
      const ACode, ARedirectURI, AVerifier, AResource: string): TToken;
  public
    constructor Create(const AAgent: IMCPLoginAgent);
    destructor Destroy; override;

    /// <summary>
    ///   The client id the application was registered with at the authorization server AIssuer. It is never used with
    ///   another server. A desktop application is a public client and has no secret.
    /// </summary>
    procedure AddClient(const AIssuer, AClientId: string; const AClientSecret: string = '');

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
  SMCPAuthNoClient = 'There is no client id for the authorization server [%s]: register the application there and ' +
    'pass the id to AddClient';
  SMCPAuthStateMismatch = 'The answer of the login does not belong to this request';
  SMCPAuthIssMissing = 'The answer of the login does not say which server it is from, though [%s] declares it would';
  SMCPAuthIssMismatch = 'The answer of the login is from another authorization server, not from [%s]. A server that ' +
    'republishes the metadata of its authorization server (EnableMetadataProxy) causes this as well';
  SMCPAuthLoginRefused = 'The authorization server refused the login: %s';
  SMCPAuthNoCode = 'The answer of the login has no authorization code';
  SMCPAuthTokenRefused = 'The authorization server refused to issue a token: %s';
  SMCPAuthTokenInvalid = 'The authorization server answered without a usable bearer token';
  SMCPAuthTokenRejected = 'The server [%s] refuses the token the user has just signed in for: %s';
  SMCPAuthNotJSON = 'the answer is not a JSON object';
  SMCPAuthTooLarge = 'the answer is too large';
  SMCPAuthCancelled = 'The login was cancelled';

implementation

uses
  System.NetEncoding, System.Hash, System.Net.HttpClient,

  MCPConnect.Security.Jwks;

const
  RESOURCE_METADATA_PATH = '/.well-known/oauth-protected-resource';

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

{ TMCPOAuthAuthorizer }

constructor TMCPOAuthAuthorizer.Create(const AAgent: IMCPLoginAgent);
begin
  inherited Create;
  if not Assigned(AAgent) then
    raise EMCPAuthorizationError.Create(TMCPAuthStage.Login, SMCPAuthNoAgent);

  FAgent := AAgent;
  FLoginTimeout := MCP_OAUTH_LOGIN_TIMEOUT;
  FRequestTimeout := MCP_OAUTH_REQUEST_TIMEOUT;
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

function TMCPOAuthAuthorizer.Request(const AURL, ABody, AAuthorization: string; out AProblem: string): TJSONObject;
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

    LHeaders := [TNameValuePair.Create('Accept', 'application/json')];
    if AAuthorization <> '' then
      LHeaders := LHeaders + [TNameValuePair.Create('Authorization', AAuthorization)];

    try
      if ABody = '' then
        LResponse := LHTTP.Get(AURL, nil, LHeaders)
      else
      begin
        LHeaders := LHeaders + [TNameValuePair.Create('Content-Type', 'application/x-www-form-urlencoded')];
        LSource := TStringStream.Create(ABody, TEncoding.UTF8);
        LResponse := LHTTP.Post(AURL, LSource, nil, LHeaders);
      end;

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

      if LResponse.StatusCode <> 200 then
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

procedure TMCPOAuthAuthorizer.Logout(const AResourceURL: string);
begin
  FTokensLock.Enter;
  try
    FTokens.Remove(AResourceURL);
  finally
    FTokensLock.Leave;
  end;
end;

function TMCPOAuthAuthorizer.ValidToken(const AResourceURL: string; out AAge: Int64): string;
var
  LToken: TToken;
begin
  Result := '';
  AAge := 0;

  FTokensLock.Enter;
  try
    if not FTokens.TryGetValue(AResourceURL, LToken) then
      Exit;
  finally
    FTokensLock.Leave;
  end;

  AAge := (TThread.GetTickCount64 - LToken.IssuedAt) div 1000;
  if (LToken.Lifetime = 0) or (AAge < LToken.Lifetime) then
    Result := LToken.AccessToken;
end;

function TMCPOAuthAuthorizer.AccessToken(const AResourceURL: string; const ACancelled: TMCPCancelCheck): string;
var
  LAge: Int64;
begin
  Result := ValidToken(AResourceURL, LAge);
end;

function TMCPOAuthAuthorizer.HandleChallenge(const AChallenge: TMCPAuthChallenge;
  const ACancelled: TMCPCancelCheck): Boolean;
var
  LCurrent, LReason: string;
  LAge: Int64;
  LToken: TToken;
begin
  // The token is good, and signing in the same way would give the same one
  if AChallenge.IsInsufficientScope then
    Exit(False);

  // No plain Enter: the thread that holds it may be waiting for a person
  while not FLoginLock.TryEnter do
  begin
    CheckCancelled(ACancelled);
    Sleep(50);
  end;
  try
    CheckCancelled(ACancelled);

    LCurrent := ValidToken(AChallenge.ResourceURL, LAge);
    // Another call signed in while this one was being refused, or waiting above
    if (LCurrent <> '') and (LCurrent <> AChallenge.Token) then
      Exit(True);

    if not AChallenge.Interactive then
      Exit(False);

    // Not the token but the configuration is wrong - the audience, the issuer. The browser would open again and again.
    if (LCurrent <> '') and (LAge < MCP_OAUTH_FRESH_TOKEN) then
    begin
      LReason := AChallenge.ErrorDescription;
      if LReason = '' then
        LReason := AChallenge.Error;
      if LReason = '' then
        LReason := Format('HTTP %d', [AChallenge.StatusCode]);
      raise EMCPAuthorizationError.Create(TMCPAuthStage.Token,
        Format(SMCPAuthTokenRejected, [AChallenge.ResourceURL, Printable(LReason)]), AChallenge.Error);
    end;

    LToken := Login(AChallenge, ACancelled);

    FTokensLock.Enter;
    try
      FTokens.AddOrSetValue(AChallenge.ResourceURL, LToken);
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

    LDocument := Request(LURL, '', '', LProblem);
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
begin
  CheckURL(AIssuer, AServerURL, 'authorization server');

  LReport := [];
  for LURL in TOAuthMetadataProvider.DiscoveryUrlsFor(AIssuer) do
  begin
    LDocument := Request(LURL, '', '', LProblem);
    try
      if LProblem = '' then
      begin
        // As the document spells it: the "iss" of the answer is compared with this one, exactly
        Result.Issuer := Text(LDocument, 'issuer');
        if SameIssuer(Result.Issuer, AIssuer) then
        begin
          Result.AuthorizationEndpoint := Text(LDocument, 'authorization_endpoint');
          Result.TokenEndpoint := Text(LDocument, 'token_endpoint');
          Result.AuthMethods := List(LDocument, 'token_endpoint_auth_methods_supported');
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

function TMCPOAuthAuthorizer.Login(const AChallenge: TMCPAuthChallenge; const ACancelled: TMCPCancelCheck): TToken;
var
  LResource: TResource;
  LServer: TServer;
  LClient: TClient;
  LSession: IMCPLoginSession;
  LPkce: TMCPPkce;
  LScopes: TArray<string>;
  LState, LURL, LRedirectURI, LCode: string;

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

  if not FindClient(LServer.Issuer, LClient) then
    raise EMCPAuthorizationError.Create(TMCPAuthStage.Registration, Format(SMCPAuthNoClient, [LServer.Issuer]));

  // What the challenge asks for is what the operation needs; the metadata only says what there is
  LScopes := AChallenge.Scopes;
  if Length(LScopes) = 0 then
    LScopes := LResource.Scopes;

  LSession := FAgent.Start;
  LRedirectURI := LSession.RedirectURI;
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

  LCode := CodeOf(LSession.Authorize(LURL, LState, FLoginTimeout, ACancelled), LState, LServer);
  LSession := nil;
  CheckCancelled(ACancelled);

  Result := Redeem(LServer, LClient, LCode, LRedirectURI, LPkce.Verifier, LResource.Identifier);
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

function TMCPOAuthAuthorizer.Redeem(const AServer: TServer; const AClient: TClient;
  const ACode, ARedirectURI, AVerifier, AResource: string): TToken;
var
  LBody, LAuthorization, LProblem, LError, LType: string;
  LAnswer: TJSONObject;
  LChar: Char;
  LValid: Boolean;

  procedure Add(const AName, AValue: string);
  begin
    LBody := LBody + '&' + AName + '=' + TMCPOAuthURL.Encode(AValue);
  end;

begin
  LBody := 'grant_type=authorization_code';
  Add('code', ACode);
  Add('redirect_uri', ARedirectURI);
  Add('code_verifier', AVerifier);
  Add('resource', AResource);

  LAuthorization := '';
  if AClient.Secret = '' then
    Add('client_id', AClient.Id)
  else if (Length(AServer.AuthMethods) = 0) or Contains(AServer.AuthMethods, 'client_secret_basic') then
    // The default of RFC 8414 for a server that does not say
    LAuthorization := 'Basic ' + TNetEncoding.Base64String.Encode(
      TMCPOAuthURL.Encode(AClient.Id) + ':' + TMCPOAuthURL.Encode(AClient.Secret))
  else
  begin
    Add('client_id', AClient.Id);
    Add('client_secret', AClient.Secret);
  end;

  LAnswer := Request(AServer.TokenEndpoint, LBody, LAuthorization, LProblem);
  try
    if LProblem <> '' then
    begin
      LError := '';
      if Assigned(LAnswer) then
      begin
        LError := Text(LAnswer, 'error');
        if Text(LAnswer, 'error_description') <> '' then
          LProblem := Text(LAnswer, 'error_description')
        else if LError <> '' then
          LProblem := LError;
      end;
      raise EMCPAuthorizationError.Create(TMCPAuthStage.Token, Format(SMCPAuthTokenRefused, [Printable(LProblem)]),
        LError);
    end;

    Result.AccessToken := Text(LAnswer, 'access_token');
    LType := Text(LAnswer, 'token_type');

    // It goes into a header: nothing but visible characters
    LValid := (Result.AccessToken <> '') and ((LType = '') or SameText(LType, 'Bearer'));
    for LChar in Result.AccessToken do
      if (LChar <= ' ') or (LChar >= #127) then
        LValid := False;
    if not LValid then
      raise EMCPAuthorizationError.Create(TMCPAuthStage.Token, SMCPAuthTokenInvalid);

    Result.IssuedAt := TThread.GetTickCount64;
    // A number, but some servers write it as a string
    Result.Lifetime := 0;
    if Assigned(LAnswer.Values['expires_in']) then
      Result.Lifetime := StrToInt64Def(LAnswer.Values['expires_in'].Value, 0);
    if Result.Lifetime < 0 then
      Result.Lifetime := 0;
  finally
    LAnswer.Free;
  end;
end;

end.
