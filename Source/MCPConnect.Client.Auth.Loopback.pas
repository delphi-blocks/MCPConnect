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
unit MCPConnect.Client.Auth.Loopback;

interface

{$I MCPConnect.inc}
{$SCOPEDENUMS ON}

uses
  System.SysUtils, System.Classes, System.SyncObjs,

  MCPConnect.Client,
  MCPConnect.Client.Auth;

type
  /// <summary>
  ///   Signs the user in with the system browser, and receives the answer on a small HTTP server on loopback (RFC 8252).
  /// </summary>
  /// <remarks>
  ///   The server is there only while a login is in progress. It listens on 127.0.0.1, and takes one answer: the first
  ///   that carries the "state" of the login.
  /// </remarks>
  TMCPLoopbackLogin = class(TInterfacedObject, IMCPLoginAgent)
  private
    FHost: string;
    FPort: Word;
    FPath: string;
    FOnOpenBrowser: TProc<string>;
    procedure SetHost(const AValue: string);
    procedure SetPath(const AValue: string);
  public
    constructor Create;

    function Start(const ARedirectURI: string): IMCPLoginSession;

    /// <summary>
    ///   The host in the redirect URI, 127.0.0.1 (default) or localhost: what the client was registered with. It
    ///   listens on 127.0.0.1 either way.
    /// </summary>
    property Host: string read FHost write SetHost;

    /// <summary>
    ///   0 (default) takes any free port, which an authorization server has to allow for loopback (RFC 8252). A client
    ///   that registered itself gets the port of that time, if it is free. Set the registered one for a server that
    ///   compares the port.
    /// </summary>
    property Port: Word read FPort write FPort;

    /// <summary>
    ///   The path of the redirect URI, /callback by default.
    /// </summary>
    property Path: string read FPath write SetPath;

    /// <summary>
    ///   Opens the login page in place of the system browser. Needed on every platform but Windows.
    /// </summary>
    property OnOpenBrowser: TProc<string> read FOnOpenBrowser write FOnOpenBrowser;
  end;

resourcestring
  SMCPLoopbackHost = 'The host of the redirect URI has to be 127.0.0.1 or localhost, not [%s]';
  SMCPLoopbackPath = 'The path of the redirect URI has to begin with a slash: [%s]';
  SMCPLoopbackListen = 'Cannot listen for the answer of the login on port %d: %s';
  SMCPLoopbackBrowser = 'Cannot open the browser: %s';
  SMCPLoopbackNoBrowser = 'Opening the browser is not supported on this platform: set OnOpenBrowser';
  SMCPLoopbackTimeout = 'The login was not completed in time';
  SMCPLoopbackCancelled = 'The login was cancelled';
  SMCPLoopbackPage = 'You can close this page and go back to the application.';

implementation

uses
  {$IFDEF MSWINDOWS}
  Winapi.Windows, Winapi.ShellAPI, Winapi.ActiveX,
  {$ENDIF}
  System.Generics.Collections, System.NetEncoding, System.Net.URLClient,
  IdContext, IdSocketHandle, IdCustomHTTPServer, IdHTTPServer;

type
  TLoopbackSession = class(TInterfacedObject, IMCPLoginSession)
  private
    FServer: TIdHTTPServer;
    FLock: TCriticalSection;
    FAnswered: TEvent;
    FState: string;
    FAnswer: string;
    FRedirectURI: string;
    FPath: string;
    FOnOpenBrowser: TProc<string>;
    procedure Command(AContext: TIdContext; ARequestInfo: TIdHTTPRequestInfo; AResponseInfo: TIdHTTPResponseInfo);

    /// <summary>
    ///   Keeps AQuery when it is the answer this login waits for.
    /// </summary>
    function Accept(const AQuery: string): Boolean;
  public
    constructor Create(const AHost, APath: string; APort: Word; const AOnOpenBrowser: TProc<string>);
    destructor Destroy; override;

    function RedirectURI: string;
    function Authorize(const AURL, AState: string; ATimeout: Cardinal; const ACancelled: TMCPCancelCheck): string;
  end;

procedure OpenSystemBrowser(const AURL: string);
{$IFDEF MSWINDOWS}
var
  LInitialized: Boolean;
  LCode: HINST;
begin
  // A shell extension may need COM, and a worker thread seldom has it
  LInitialized := Succeeded(CoInitializeEx(nil, COINIT_APARTMENTTHREADED or COINIT_DISABLE_OLE1DDE));
  try
    LCode := ShellExecute(0, 'open', PChar(AURL), nil, nil, SW_SHOWNORMAL);
    if LCode <= 32 then
      raise EMCPAuthorizationError.Create(TMCPAuthStage.Login,
        Format(SMCPLoopbackBrowser, [SysErrorMessage(LCode)]));
  finally
    if LInitialized then
      CoUninitialize;
  end;
end;
{$ELSE}
begin
  raise EMCPAuthorizationError.Create(TMCPAuthStage.Login, SMCPLoopbackNoBrowser);
end;
{$ENDIF}

{ TMCPLoopbackLogin }

constructor TMCPLoopbackLogin.Create;
begin
  inherited Create;
  FHost := '127.0.0.1';
  FPath := '/callback';
end;

procedure TMCPLoopbackLogin.SetHost(const AValue: string);
begin
  if (AValue <> '127.0.0.1') and (AValue <> 'localhost') then
    raise EMCPAuthorizationError.Create(TMCPAuthStage.Login, Format(SMCPLoopbackHost, [AValue]));
  FHost := AValue;
end;

procedure TMCPLoopbackLogin.SetPath(const AValue: string);
begin
  if not AValue.StartsWith('/') then
    raise EMCPAuthorizationError.Create(TMCPAuthStage.Login, Format(SMCPLoopbackPath, [AValue]));
  FPath := AValue;
end;

function TMCPLoopbackLogin.Start(const ARedirectURI: string): IMCPLoginSession;
var
  LPort: Integer;
begin
  if (FPort = 0) and (ARedirectURI <> '') then
  begin
    LPort := TURI.Create(ARedirectURI).Port;
    // Not when Host or Path have changed since
    if (LPort > 0) and (LPort <= High(Word)) and (ARedirectURI = Format('http://%s:%d%s', [FHost, LPort, FPath])) then
    try
      Exit(TLoopbackSession.Create(FHost, FPath, LPort, FOnOpenBrowser));
    except
      on EMCPAuthorizationError do
        ; // Taken in the meantime: any other will do
    end;
  end;

  Result := TLoopbackSession.Create(FHost, FPath, FPort, FOnOpenBrowser);
end;

{ TLoopbackSession }

constructor TLoopbackSession.Create(const AHost, APath: string; APort: Word; const AOnOpenBrowser: TProc<string>);
var
  LBinding: TIdSocketHandle;
begin
  inherited Create;
  FPath := APath;
  FOnOpenBrowser := AOnOpenBrowser;
  FLock := TCriticalSection.Create;
  FAnswered := TEvent.Create;
  FServer := TIdHTTPServer.Create(nil);
  FServer.OnCommandGet := Command;
  FServer.OnCommandOther := Command;

  LBinding := FServer.Bindings.Add;
  LBinding.IP := '127.0.0.1';
  LBinding.Port := APort;
  try
    FServer.Active := True;
  except
    on E: Exception do
      raise EMCPAuthorizationError.Create(TMCPAuthStage.Login, Format(SMCPLoopbackListen, [APort, E.Message]));
  end;
  FRedirectURI := Format('http://%s:%d%s', [AHost, FServer.Bindings[0].Port, APath]);
end;

destructor TLoopbackSession.Destroy;
begin
  if Assigned(FServer) then
    FServer.Active := False;
  FServer.Free;
  FAnswered.Free;
  FLock.Free;
  inherited;
end;

function TLoopbackSession.RedirectURI: string;
begin
  Result := FRedirectURI;
end;

function TLoopbackSession.Accept(const AQuery: string): Boolean;
var
  LParams: TDictionary<string, string>;
  LState: string;
begin
  LParams := TMCPOAuthURL.ParseQuery(AQuery);
  try
    if not LParams.TryGetValue('state', LState) then
      LState := '';
  finally
    LParams.Free;
  end;

  FLock.Enter;
  try
    // Any page or program can send a request here: only the login knows the state. One answer, and no second thoughts.
    Result := (FState <> '') and (LState = FState) and (FAnswer = '');
    if Result then
      FAnswer := AQuery;
  finally
    FLock.Leave;
  end;
end;

procedure TLoopbackSession.Command(AContext: TIdContext; ARequestInfo: TIdHTTPRequestInfo;
  AResponseInfo: TIdHTTPResponseInfo);
begin
  AResponseInfo.CloseConnection := True;
  AResponseInfo.CacheControl := 'no-store';
  AResponseInfo.CustomHeaders.Values['Referrer-Policy'] := 'no-referrer';
  AResponseInfo.CustomHeaders.Values['Content-Security-Policy'] := 'default-src ''none''';
  AResponseInfo.ContentType := 'text/html; charset=utf-8';

  if (ARequestInfo.CommandType <> hcGET) or (ARequestInfo.Document <> FPath) then
  begin
    AResponseInfo.ResponseNo := 404;
    Exit;
  end;

  if not Accept(ARequestInfo.QueryParams) then
  begin
    AResponseInfo.ResponseNo := 400;
    Exit;
  end;

  // The same page for a success and for a refusal, and nothing of the request in it: whether the answer is good is
  // still to be seen, and the application is the one to say.
  AResponseInfo.ContentText := '<!DOCTYPE html><meta charset="utf-8"><title>MCP</title><p>' +
    TNetEncoding.HTML.Encode(SMCPLoopbackPage) + '</p>';
  // Written here, before the waiting thread wakes and closes the server
  AResponseInfo.WriteHeader;
  AResponseInfo.WriteContent;
  FAnswered.SetEvent;
end;

function TLoopbackSession.Authorize(const AURL, AState: string; ATimeout: Cardinal;
  const ACancelled: TMCPCancelCheck): string;
const
  POLL = 100;
var
  LStart: UInt64;
begin
  FLock.Enter;
  try
    FState := AState;
  finally
    FLock.Leave;
  end;

  if Assigned(FOnOpenBrowser) then
    FOnOpenBrowser(AURL)
  else
    OpenSystemBrowser(AURL);

  LStart := TThread.GetTickCount64;
  while FAnswered.WaitFor(POLL) <> wrSignaled do
  begin
    if ACancelled() then
      raise EMCPClientCancelledError.Create(SMCPLoopbackCancelled);
    if TThread.GetTickCount64 - LStart >= ATimeout then
      raise EMCPAuthorizationError.Create(TMCPAuthStage.Login, SMCPLoopbackTimeout);
  end;

  FLock.Enter;
  try
    Result := FAnswer;
  finally
    FLock.Leave;
  end;
end;

end.
