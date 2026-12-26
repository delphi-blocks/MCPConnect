unit MCPExplorer.Connection;

{
  The MCP half of the explorer: one connection to one server and what the server
  exposes. There is no VCL here.

  Open, Load and Close block on the server, so the form runs them on a worker
  thread. Cancel is the one method meant to be called from another thread while
  they run. The lists are replaced by Load: read them only when no work is running.
}

interface

{$SCOPEDENUMS ON}

uses
  System.SysUtils, System.Classes, System.SyncObjs, System.JSON,

  Neon.Core.Attributes,

  JRPC.Core,

  MCPConnect.Client,
  MCPConnect.Client.Auth,
  MCPConnect.MCP.Types.Base,
  MCPConnect.MCP.Types.Tools,
  MCPConnect.MCP.Types.Resources,
  MCPConnect.MCP.Types.Prompts,

  MCPExplorer.Secrets;

type
  [NeonEnumNames('http,stdio')]
  TExplorerTransport = (HTTP, Stdio);

  [NeonEnumNames('token,oauth')]
  TExplorerAuthorization = (
    /// <summary>
    ///   The token of the settings, or none when it is empty.
    /// </summary>
    Token,

    /// <summary>
    ///   The user signs in with the browser, if the server asks.
    /// </summary>
    OAuth);

  /// <summary>
  ///   How to reach the server. Only the fields of the chosen transport are read.
  /// </summary>
  /// <remarks>
  ///   The attributes are for the file of the profiles (MCPExplorer.Config).
  /// </remarks>
  TExplorerSettings = record
    Transport: TExplorerTransport;
    Protocol: TMCPClientProtocol;

    /// <summary>
    ///   Milliseconds one request may take; 0 waits forever.
    /// </summary>
    Timeout: Cardinal;

    [NeonProperty('url'), NeonInclude(IncludeIf.NotEmpty)] URL: string;

    Authorization: TExplorerAuthorization;

    [NeonSerialize(TSecretSerializer), NeonDeserialize(TSecretSerializer)] Token: string;

    /// <summary>
    ///   The client id for OAuth, and the authorization server it was registered with. Both empty to let the client
    ///   register itself.
    /// </summary>
    [NeonInclude(IncludeIf.NotEmpty)] ClientId: string;
    [NeonInclude(IncludeIf.NotEmpty)] Issuer: string;

    /// <summary>
    ///   Extra HTTP headers, one "Name=Value" each.
    /// </summary>
    [NeonSerialize(TSecretSerializer), NeonDeserialize(TSecretSerializer)] Headers: TArray<string>;

    [NeonInclude(IncludeIf.NotEmpty)] Command: string;

    /// <summary>
    ///   The arguments of Command, one each and unquoted: the transport quotes them.
    /// </summary>
    [NeonInclude(IncludeIf.NotEmpty)] Arguments: TArray<string>;

    /// <summary>
    ///   "NAME=value" entries laid over this process's environment.
    /// </summary>
    [NeonSerialize(TSecretSerializer), NeonDeserialize(TSecretSerializer)] Environment: TArray<string>;

    [NeonInclude(IncludeIf.NotEmpty)] WorkingDir: string;

    /// <summary>
    ///   No server yet, and the defaults for the rest.
    /// </summary>
    class function New: TExplorerSettings; static;
  end;

  TExplorerSection = (Tools, Resources, Templates, Prompts);

  TExplorerSectionState = (
    /// <summary>
    ///   Not asked for yet.
    /// </summary>
    Pending,

    /// <summary>
    ///   The server answered: the list is complete, and may be empty.
    /// </summary>
    Loaded,

    /// <summary>
    ///   The server does not implement the list method.
    /// </summary>
    Unsupported,

    /// <summary>
    ///   The call failed: SectionError says why.
    /// </summary>
    Failed);

  /// <summary>
  ///   Called with a line for the log, from whatever thread produced it.
  /// </summary>
  TExplorerLogProc = reference to procedure(const AMessage: string);

  TExplorerConnection = class
  private const
    /// <summary>
    ///   Milliseconds a stdio server is given to exit by itself when the connection closes.
    /// </summary>
    STDIO_CLOSE_TIMEOUT = 2000;

    SECTION_METHODS: array[TExplorerSection] of string =
      ('tools/list', 'resources/list', 'resources/templates/list', 'prompts/list');
  private
    FSettings: TExplorerSettings;
    FClient: TMCPClient;
    FClientLock: TCriticalSection;
    FCancelled: Boolean;

    FOnLog: TExplorerLogProc;
    FOnTrace: TMCPTraceHandler;
    FTools: TMCPTools;
    FResources: TMCPResources;
    FTemplates: TMCPTemplates;
    FPrompts: TMCPPrompts;
    FStates: array[TExplorerSection] of TExplorerSectionState;
    FErrors: array[TExplorerSection] of string;

    function CreateClient: TMCPClient;
    function CreateHTTPClient: TMCPClient;
    function CreateStdioClient: TMCPClient;
    class function CreateAuthorizer: TMCPOAuthAuthorizer; static;
    procedure HandleNotification(const ANotification: TJRPCNotification);
    procedure Log(const AMessage: string);
    procedure CheckCancelled;
    procedure ClearLists;
    procedure LoadSection(ASection: TExplorerSection; const AList: TProc);

    function GetSectionState(ASection: TExplorerSection): TExplorerSectionState;
    function GetSectionError(ASection: TExplorerSection): string;
  public
    /// <param name="AOnTrace">
    ///   Called with the traffic, from the threads TMCPClient.OnTrace names.
    /// </param>
    constructor Create(const ASettings: TExplorerSettings; const AOnLog: TExplorerLogProc;
      const AOnTrace: TMCPTraceHandler);
    destructor Destroy; override;

    /// <summary>
    ///   Where the OAuth logins of this user are.
    /// </summary>
    class function LoginsFileName: string; static;

    /// <summary>
    ///   Forgets the OAuth login for the server at AURL. Not while connected to it.
    /// </summary>
    class procedure Logout(const AURL: string); static;

    /// <summary>
    ///   Reaches the server (launching it, over stdio), connects and loads the lists. When it raises
    ///   the connection is already closed.
    /// </summary>
    procedure Open;

    /// <summary>
    ///   Asks for the four lists again.
    /// </summary>
    /// <remarks>
    ///   A list that fails does not stop the others: its state and error are kept per section, since
    ///   a server with one broken list is exactly what an explorer is for. Only Cancel raises.
    /// </remarks>
    procedure Load;

    /// <summary>
    ///   Calls a tool and waits for its answer. The caller owns the result; AArguments stay the
    ///   caller's.
    /// </summary>
    /// <param name="ALogLevel">
    ///   The least severe messages the server is asked to log, by name; empty asks for none.
    /// </param>
    /// <param name="AListener">
    ///   Told of the progress and of the messages.
    /// </param>
    /// <remarks>
    ///   ALogLevel is not sent to a pre-2026 server: it knows no log level for a single request.
    /// </remarks>
    function CallTool(const AName: string; AArguments: TJSONObject; const ALogLevel: string;
      const AListener: TMCPCallListener): TCallToolResult;

    /// <summary>
    ///   Reads a resource and waits for its contents. AUri is a URI, not a template. The caller owns
    ///   the result.
    /// </summary>
    function ReadResource(const AUri: string): TReadResourceResult;

    /// <summary>
    ///   Gets the messages of a prompt. The caller owns the result; AArguments stay the caller's.
    /// </summary>
    function GetPrompt(const AName: string; AArguments: TJSONObject): TGetPromptResult;

    /// <summary>
    ///   Ends the connection, and the server process over stdio. Idempotent.
    /// </summary>
    procedure Close;

    /// <summary>
    ///   Stops an Open, a Load or a call in progress, which raises EMCPClientCancelledError. Any thread.
    /// </summary>
    /// <remarks>
    ///   TMCPClient.Cancel stops a whole operation, pages and rounds included. Still worth repeating until
    ///   the work ends, for what it cannot see: work that has not reached the client yet, the step from one
    ///   list to the next, and an HTTP request that is just leaving.
    /// </remarks>
    procedure Cancel;

    /// <summary>
    ///   The connected client: its server info, capabilities and protocol version. Nil when closed.
    /// </summary>
    property Client: TMCPClient read FClient;

    property Settings: TExplorerSettings read FSettings;
    property Tools: TMCPTools read FTools;
    property Resources: TMCPResources read FResources;
    property Templates: TMCPTemplates read FTemplates;
    property Prompts: TMCPPrompts read FPrompts;
    property SectionState[ASection: TExplorerSection]: TExplorerSectionState read GetSectionState;
    property SectionError[ASection: TExplorerSection]: string read GetSectionError;
  end;

implementation

uses
  System.IOUtils,

  JRPC.Client,
  JRPC.Connection,

  MCPConnect.Client.Auth.Loopback,
  MCPConnect.Client.Auth.Store,
  MCPConnect.Client.Transport.HTTP,
  MCPConnect.Client.Transport.Stdio;

const
  /// <summary>
  ///   Milliseconds.
  /// </summary>
  DEFAULT_TIMEOUT = 30000;

{ TExplorerSettings }

class function TExplorerSettings.New: TExplorerSettings;
begin
  Result := Default(TExplorerSettings);
  Result.Timeout := DEFAULT_TIMEOUT;
end;

{ TExplorerConnection }

constructor TExplorerConnection.Create(const ASettings: TExplorerSettings; const AOnLog: TExplorerLogProc;
  const AOnTrace: TMCPTraceHandler);
begin
  inherited Create;
  FClientLock := TCriticalSection.Create;
  FSettings := ASettings;
  FOnLog := AOnLog;
  FOnTrace := AOnTrace;
end;

destructor TExplorerConnection.Destroy;
begin
  Close;
  FClientLock.Free;
  inherited;
end;

procedure TExplorerConnection.Log(const AMessage: string);
begin
  if Assigned(FOnLog) then
    FOnLog(AMessage);
end;

class function TExplorerConnection.LoginsFileName: string;
begin
  Result := TPath.Combine(TPath.Combine(TPath.GetHomePath, 'MCPExplorer'), 'logins.dat');
end;

class function TExplorerConnection.CreateAuthorizer: TMCPOAuthAuthorizer;
begin
  Result := TMCPOAuthAuthorizer.Create(TMCPLoopbackLogin.Create);
  Result.ClientName := 'MCP Explorer';
  Result.Store := TMCPProtectedFileStore.Create(LoginsFileName);
end;

class procedure TExplorerConnection.Logout(const AURL: string);
var
  LOAuth: TMCPOAuthAuthorizer;
  LAuthorizer: IMCPAuthorizer;
begin
  LOAuth := CreateAuthorizer;
  LAuthorizer := LOAuth;
  LOAuth.Logout(AURL);
end;

function TExplorerConnection.CreateHTTPClient: TMCPClient;
var
  LOAuth: TMCPOAuthAuthorizer;
  LAuthorizer: IMCPAuthorizer;
  LHTTP: TMCPHTTPTransport;
  LTransport: IJRPCStreamingTransport;
  LHeader: string;
begin
  LHTTP := TMCPHTTPTransport.Create(FSettings.URL, '', FSettings.Timeout);
  // Reference counted: the interface owns it from here
  LTransport := LHTTP;

  if FSettings.Authorization = TExplorerAuthorization.OAuth then
  begin
    // An id is good for one server only, and without the server it would be ignored
    if (FSettings.ClientId <> '') <> (FSettings.Issuer <> '') then
      raise EArgumentException.Create('The client id and its authorization server go together');

    LOAuth := CreateAuthorizer;
    LAuthorizer := LOAuth;
    if FSettings.ClientId <> '' then
      LOAuth.AddClient(FSettings.Issuer, FSettings.ClientId);
    LOAuth.OnTrace := FOnTrace;
    LHTTP.Authorizer := LAuthorizer;
    Log('If the server asks for it, sign in with the browser. Cancel to give up');
  end
  else
    LHTTP.Token := FSettings.Token;

  for LHeader in FSettings.Headers do
    LHTTP.Headers.Add(LHeader);

  Result := TMCPClient.Create(LTransport);
end;

function TExplorerConnection.CreateStdioClient: TMCPClient;
var
  LStdio: TMCPStdioTransport;
  LTransport: IJRPCMessageTransport;
  LEnvironment: TStringList;
begin
  LEnvironment := TStringList.Create;
  try
    LEnvironment.AddStrings(FSettings.Environment);
    // The server process starts here
    LStdio := TMCPStdioTransport.Create(FSettings.Command, FSettings.Arguments, LEnvironment, FSettings.WorkingDir);
    LTransport := LStdio;
  finally
    LEnvironment.Free;
  end;
  LStdio.CloseTimeout := STDIO_CLOSE_TIMEOUT;

  Result := TMCPClient.Create(LTransport);
  // Over HTTP the timeout belongs to the transport, over stdio to the client
  Result.CallTimeout := FSettings.Timeout;
end;

function TExplorerConnection.CreateClient: TMCPClient;
begin
  if FSettings.Transport = TExplorerTransport.Stdio then
    Result := CreateStdioClient
  else
    Result := CreateHTTPClient;

  Result.Protocol := FSettings.Protocol;
  Result.OnNotification := HandleNotification;
  // Before Connect, so the handshake is in it
  Result.OnTrace := FOnTrace;
end;

procedure TExplorerConnection.HandleNotification(const ANotification: TJRPCNotification);
begin
  // What no listener was told. A pre-2026 stdio server announces list changes this way, without being asked
  Log('Notification: ' + ANotification.ToJson);
end;

procedure TExplorerConnection.Open;
var
  LClient: TMCPClient;
begin
  Close;
  FCancelled := False;

  LClient := CreateClient;
  FClientLock.Enter;
  try
    FClient := LClient;
  finally
    FClientLock.Leave;
  end;

  try
    CheckCancelled;
    FClient.Connect;
    Log(Format('Connected to %s %s, protocol %s',
      [FClient.ServerInfo.Name, FClient.ServerInfo.Version, FClient.ProtocolVersion]));
    Load;
  except
    Close;
    raise;
  end;
end;

procedure TExplorerConnection.Load;
begin
  FCancelled := False;
  ClearLists;

  // The capabilities could tell which lists to ask for, but servers get them wrong: asking is
  // cheap, and "method not found" is a clear answer.
  LoadSection(TExplorerSection.Tools, procedure begin FTools := FClient.ListTools end);
  LoadSection(TExplorerSection.Resources, procedure begin FResources := FClient.ListResources end);
  LoadSection(TExplorerSection.Templates, procedure begin FTemplates := FClient.ListResourceTemplates end);
  LoadSection(TExplorerSection.Prompts, procedure begin FPrompts := FClient.ListPrompts end);
end;

function TExplorerConnection.CallTool(const AName: string; AArguments: TJSONObject; const ALogLevel: string;
  const AListener: TMCPCallListener): TCallToolResult;
var
  LParams: TCallToolRequestParams;
  LLevel: TMCPLogLevel;
begin
  FCancelled := False;
  LParams := TCallToolRequestParams.Create;
  try
    LParams.Name := AName;
    LParams.Arguments.Free;
    LParams.Arguments := AArguments.Clone as TJSONObject;

    if MCPLogLevelFromName(ALogLevel, LLevel) then
      LParams.RequestMeta.LogLevel := LLevel;

    Result := FClient.CallTool(LParams, AListener);
  finally
    LParams.Free;
  end;
end;

function TExplorerConnection.ReadResource(const AUri: string): TReadResourceResult;
begin
  FCancelled := False;
  Result := FClient.ReadResource(AUri);
end;

function TExplorerConnection.GetPrompt(const AName: string; AArguments: TJSONObject): TGetPromptResult;
begin
  FCancelled := False;
  Result := FClient.GetPrompt(AName, AArguments);
end;

procedure TExplorerConnection.LoadSection(ASection: TExplorerSection; const AList: TProc);
begin
  CheckCancelled;
  try
    AList();
    FStates[ASection] := TExplorerSectionState.Loaded;
  except
    on E: EMCPClientCancelledError do
      raise;
    on E: Exception do
    begin
      if (E is EJRPCRemoteError) and (EJRPCRemoteError(E).Code = JRPC_METHOD_NOT_FOUND) then
        FStates[ASection] := TExplorerSectionState.Unsupported
      else
        FStates[ASection] := TExplorerSectionState.Failed;
      FErrors[ASection] := E.Message;
      Log(Format('%s: %s', [SECTION_METHODS[ASection], E.Message]));
    end;
  end;
end;

procedure TExplorerConnection.ClearLists;
var
  LSection: TExplorerSection;
begin
  FreeAndNil(FTools);
  FreeAndNil(FResources);
  FreeAndNil(FTemplates);
  FreeAndNil(FPrompts);

  for LSection := Low(TExplorerSection) to High(TExplorerSection) do
  begin
    FStates[LSection] := TExplorerSectionState.Pending;
    FErrors[LSection] := '';
  end;
end;

procedure TExplorerConnection.Close;
var
  LClient: TMCPClient;
begin
  ClearLists;

  // Taken out under the lock, freed outside it: freeing waits for the server to go
  FClientLock.Enter;
  try
    LClient := FClient;
    FClient := nil;
  finally
    FClientLock.Leave;
  end;
  LClient.Free;
end;

procedure TExplorerConnection.Cancel;
begin
  FClientLock.Enter;
  try
    FCancelled := True;
    if Assigned(FClient) then
      FClient.Cancel;
  finally
    FClientLock.Leave;
  end;
end;

procedure TExplorerConnection.CheckCancelled;
begin
  if FCancelled then
    raise EMCPClientCancelledError.Create('Cancelled');
end;

function TExplorerConnection.GetSectionState(ASection: TExplorerSection): TExplorerSectionState;
begin
  Result := FStates[ASection];
end;

function TExplorerConnection.GetSectionError(ASection: TExplorerSection): string;
begin
  Result := FErrors[ASection];
end;

end.
