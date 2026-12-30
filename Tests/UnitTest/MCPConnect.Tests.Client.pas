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

/// <summary>
///   The MCP client core and the Streamable HTTP transport, against a real
///   Indy-hosted TMCPServer on loopback: discovery, tools/list paging, a tool
///   call with progress and log notifications, and a typed remote error.
/// </summary>
unit MCPConnect.Tests.Client;

interface

uses
  System.SysUtils, System.Classes, System.JSON, System.SyncObjs,

  DUnitX.TestFramework,

  IdSocketHandle, IdContext, IdCustomHTTPServer, IdHTTPServer,

  JRPC.Core,
  JRPC.Classes,

  MCPConnect.Configuration.MCP,
  MCPConnect.MCP.Attributes,
  MCPConnect.MCP.Types.Base,
  MCPConnect.MCP.Types.Notifications,
  MCPConnect.MCP.Types.Tools,
  MCPConnect.MCP.Types.Resources,
  MCPConnect.MCP.Types.Prompts,
  MCPConnect.MCP.Types.Completion,
  MCPConnect.MCP.Types.Errors,
  MCPConnect.MCP.Response,
  MCPConnect.Transport.Indy,
  MCPConnect.Transport.Stdio,
  MCPConnect.Client,
  MCPConnect.Client.Transport.HTTP,
  MCPConnect.Client.Transport.Stdio;

/// <summary>
///   Runs this executable as a stdio MCP server: the client tests spawn it
///   with --stdio-server and talk to it over the pipes.
/// </summary>
procedure RunStdioServer;

/// <summary>
///   Runs this executable as a stdio server that never ends on its own: it
///   writes its process id as one line, then ignores stdin and its EOF and
///   stays alive for a minute with stdout and stderr open.
/// </summary>
procedure RunStubbornStdioServer;

type
  /// <summary>The structured content one test tool returns.</summary>
  TClientStructured = record
    Answer: Integer;
    LabelText: string;
  end;

  /// <summary>
  ///   A tool class the client tests call: one tool reports progress and logs,
  ///   one answers mixed content, one structured content, one a failure.
  /// </summary>
  [McpScope('clienttest')]
  TClientTestTools = class
  private
    [Context] FProgress: TMCPProgress;
    [Context] FLog: TMCPLog;
    [Context] FParams: TCallToolRequestParams;
    [Context] FConfig: TMCPConfig;
  public
    [McpTool('ping', 'Answers pong and reports progress')]
    function Ping: string;

    [McpTool('echo', 'Answers echo')]
    function Echo: string;

    [McpTool('echo_arg', 'Echoes the text it is given')]
    function EchoArg([McpParam('text', 'The text to echo')] const AText: string): string;

    [McpTool('mix', 'Answers every content type')]
    function Mix: TContentList;

    [McpTool('structured', 'Answers structured content', 'structured')]
    function Structured: TClientStructured;

    [McpTool('fail', 'Reports a failure to the model')]
    function Fail: TCallToolResult;

    [McpTool('confirm_delete', 'Asks for confirmation before answering')]
    function ConfirmDelete: TMCPResponse<string>;

    [McpTool('notify', 'Publishes a tools/list_changed notification')]
    function Notify: string;
  end;

  /// <summary>
  ///   Registered on the stdio test server only: a slow tool that a client
  ///   timeout should cancel, and a tool that says how the slow one ended.
  /// </summary>
  [McpScope('stdiotest')]
  TStdioSlowTools = class
  private
    [Context] FCancel: TMCPCancellation;
  public
    [McpTool('slow', 'Waits up to ten seconds, or until it is cancelled')]
    function Slow: string;

    [McpTool('slow_state', 'How the last slow call ended')]
    function SlowState: string;
  end;

  [McpScope('clienttest')]
  TClientTestResources = class
  public
    [McpResource('greeting', 'clienttest://greeting', 'text/plain', 'A greeting')]
    function Greeting: string;

    [McpResource('blob', 'clienttest://blob', 'application/octet-stream', 'A blob')]
    function Blob: TStream;

    [McpTemplate('item', 'clienttest://items/{id}', 'text/plain', 'One item')]
    function Item([McpParam('id', 'The item id')] const id: string): string;
  end;

  [McpScope('clienttest')]
  TClientTestPrompts = class
  public
    [McpPrompt('greet', 'Greeting', 'Greets someone')]
    function Greet([McpArgument('name', 'Who to greet')] const name: string): TPromptMessages;
  end;

  [McpScope('clienttest')]
  TClientTestCompletions = class
  public
    [McpComplete('greet', 'name')]
    function CompleteName(const AValue: string): TArray<string>;
  end;

  /// <summary>
  ///   A tool whose arguments are mirrored into Mcp-Param-* headers. The test
  ///   server validates headers Strict (the default), so a call that does not
  ///   carry them is refused with HeaderMismatch.
  /// </summary>
  [McpScope('routed')]
  TClientRoutedTools = class
  public
    [McpTool('query', 'Answers the arguments it was routed with')]
    function Query(
      [McpParam('region', 'The region to run in', 'header=Region')] const region: string;
      [McpParam('page', 'The page index', 'header=Page')] const page: Integer;
      [McpParam('flag', 'A switch', 'header=Flag')] const flag: Boolean;
      [McpParam('note', 'Not mirrored')] const note: string
    ): string;
  end;

  [TestFixture]
  TMCPClientTest = class
  private
    FServer: TMCPIndyServer;
    FTransport: TMCPHTTPTransport;
    FClient: TMCPClient;
    FURL: string;

    /// <summary>The extensions in the capabilities of each request, as JSON, one per item; "none" without them.</summary>
    function SentExtensions: TArray<string>;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;

    [Test] procedure TestConnectDiscoversServer;
    [Test] procedure TestListToolsFollowsPaging;
    [Test] procedure TestCallReturnsRawResult;
    [Test] procedure TestProgressAndLogNotifications;
    [Test] procedure TestCallListener;
    [Test] procedure TestRemoteErrorIsTyped;
    [Test] procedure TestCallToolContentMapping;
    [Test] procedure TestCallToolArguments;
    [Test] procedure TestCallToolStructured;
    [Test] procedure TestCallToolIsError;
    [Test] procedure TestCallToolMrtrElicitation;
    [Test] procedure TestCallToolMrtrWithoutCapability;
    [Test] procedure TestCallToolMrtrParamsReusable;
    [Test] procedure TestListenReceivesNotification;
    [Test] procedure TestListenCancellation;
    [Test] procedure TestListResources;
    [Test] procedure TestReadResourceText;
    [Test] procedure TestReadResourceBlob;
    [Test] procedure TestListPrompts;
    [Test] procedure TestGetPrompt;
    [Test] procedure TestComplete;
    [Test] procedure TestErrorDataDecoding;
    [Test] procedure TestCallToolParamHeaders;
    [Test] procedure TestCallToolParamHeadersEncoded;
    [Test] procedure TestCallToolParamHeadersAfterListTools;
    [Test] procedure TestHttpRefusalBodyIsRemoteError;
    [Test]
    [TestCase('HtmlPage', '502,text/html,<html><body>Bad Gateway</body></html>', ',')]
    [TestCase('OAuthJson', '401,application/json,{"error":"invalid_token"}', ',')]
    procedure TestHttpErrorWithoutJsonRpcBody(AStatus: Integer;
      const AContentType, ABody: string);
    [Test] procedure TestListenSilentServerTimesOut;
    [Test]
    [TestCase('EmptyStream', '200,text/event-stream,EMPTY', ',')]
    [TestCase('Accepted', '202,text/plain,EMPTY', ',')]
    [TestCase('HtmlPage', '200,text/html,<html>not a stream</html>', ',')]
    procedure TestListenEndsWithoutAck(AStatus: Integer;
      const AContentType, ABody: string);
    [Test]
    [TestCase('Tools', 'tools')]
    [TestCase('Resources', 'resources')]
    [TestCase('Templates', 'resourceTemplates')]
    [TestCase('Prompts', 'prompts')]
    procedure TestListRepeatedCursorRaises(const AKey: string);
    [Test] procedure TestReadResourceWithUnsafeNameHeader;
    [Test] procedure TestListEndlessPagingRaises;
    [Test] procedure TestNoExtensionIsDeclaredByDefault;
    [Test] procedure TestExtensionsAreInEveryRequest;
  end;

  /// <summary>
  ///   Not an MCP server: answers every request with one fixed status and
  ///   body, the way a proxy or an OAuth layer in front of one would.
  /// </summary>
  /// <remarks>
  ///   With AHoldMs it first sits on the request that long - or until it is
  ///   destroyed - sending nothing at all, the way a server that accepted a
  ///   connection and went silent would.
  /// </remarks>
  TFixedAnswerServer = class
  private
    FServer: TIdHTTPServer;
    FStatus: Integer;
    FContentType: string;
    FBody: string;
    FHoldMs: Cardinal;
    FRelease: TEvent;
    procedure CommandGet(AContext: TIdContext; ARequestInfo: TIdHTTPRequestInfo;
      AResponseInfo: TIdHTTPResponseInfo);
  public
    constructor Create(AStatus: Integer; const AContentType, ABody: string;
      AHoldMs: Cardinal = 0);
    destructor Destroy; override;
    function URL: string;
  end;

  /// <summary>
  ///   The same client over stdio: this executable is spawned with
  ///   --stdio-server and driven through a real child process and pipes.
  /// </summary>
  [TestFixture]
  TMCPStdioClientTest = class
  private
    FTransport: TMCPStdioTransport;
    FClient: TMCPClient;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;

    [Test] procedure TestStdioCloseEndsTheWholeTree;
    [Test] procedure TestStdioTimeoutCancelsOnTheServer;
    [Test] procedure TestStdioConnect;
    [Test] procedure TestStdioListTools;
    [Test] procedure TestStdioCallToolWithMrtr;
    [Test] procedure TestStdioProgress;
    [Test] procedure TestStdioCallListener;
  end;

implementation

uses
  System.Generics.Collections, System.Diagnostics,
  Winapi.Windows,

  JRPC.Client,
  JRPC.Connection,
  MCPConnect.MCP.Types.Mrtr,
  MCPConnect.Content.Writers.RTL,
  MCPConnect.MCP.Types.Subscriptions;

{ stdio server }

procedure RunStubbornStdioServer;
var
  LLine: UTF8String;
  LWritten: Cardinal;
begin
  // Written straight to the handle: no buffering between the line and the
  // pipe, and nothing read from stdin, so its EOF changes nothing.
  LLine := UTF8String(IntToStr(GetCurrentProcessId) + #10);
  WriteFile(GetStdHandle(STD_OUTPUT_HANDLE), LLine[1], Length(LLine), LWritten, nil);

  // Long enough to outlive any Close that only waits for it; short enough
  // that a regression leaves no process behind for long.
  Sleep(60000);
end;

procedure RunStdioServer;
var
  LServer: TMCPStdioServer;
begin
  LServer := TMCPStdioServer.CreateMCPServer(nil);
  try
    LServer.MCPServer.Plugin.Configure<IMCPConfig>
      .Server
        .SetName('stdio-test')
        .SetVersion('1.0')
      .BackToMCP
      .Tools
        .RegisterClass(TClientTestTools)
        .RegisterClass(TStdioSlowTools)
      .BackToMCP
    .ApplyConfig;

    LServer.StartServerAndWait;
  finally
    LServer.Free;
  end;
end;

{ TClientTestTools }

function TClientTestTools.Ping: string;
begin
  FProgress.Report(1, 2, 'half way');
  FLog.Log(TMCPLogLevel.Warning, 'a warning from the tool');
  Result := 'pong';
end;

function TClientTestTools.Echo: string;
begin
  Result := 'echo';
end;

function TClientTestTools.EchoArg(const AText: string): string;
begin
  Result := AText;
end;

function TClientTestTools.Mix: TContentList;
var
  LEmbedded: TEmbeddedResourceText;
begin
  Result := TContentList.Create;
  Result.AddText('first');
  Result.AddImage('image/png', 'aGVsbG8=');       // base64 of 'hello'
  Result.AddAudio('audio/wav', 'YXVkaW8=');       // base64 of 'audio'
  Result.AddLink('text/html', 'https://example.com', 'Example');
  Result.AddBlob('application/octet-stream', 'YmxvYg==');  // base64 of 'blob'

  // The embedded resource has two shapes; the blob one came from AddBlob, this
  // is the text one.
  LEmbedded := TEmbeddedResourceText.Create;
  LEmbedded.Resource.Uri := 'resource://embedded';
  LEmbedded.Resource.MimeType := 'text/plain';
  LEmbedded.Resource.Text := 'embedded';
  Result.Add(LEmbedded);
end;

function TClientTestTools.Structured: TClientStructured;
begin
  Result.Answer := 42;
  Result.LabelText := 'structured';
end;

function TClientTestTools.Fail: TCallToolResult;
begin
  Result := TCallToolReply.Fail('boom');
end;

function TClientTestTools.ConfirmDelete: TMCPResponse<string>;
begin
  // No answer yet: ask, carrying a requestState the retry will echo back.
  if not FParams.InputResponses.Confirmed('confirm') then
  begin
    var LInput := TMCPInput.New('confirm-state');
    LInput.Confirm('confirm', 'Proceed?');
    Exit(TMCPResponse<string>.Needs(LInput));
  end;

  Result := TMCPResponse<string>.Value('confirmed');
end;

function TClientTestTools.Notify: string;
begin
  // Fans out to every open subscriptions/listen stream.
  FConfig.Subscriptions.ToolsChanged;
  Result := 'notified';
end;

{ TStdioSlowTools }

var
  // How the last slow call ended, in the stdio server process: 0 never ran,
  // 1 running, 2 cancelled, 3 ran to the end. Set from the request's thread.
  GSlowState: Integer = 0;

function TStdioSlowTools.Slow: string;
begin
  TInterlocked.Exchange(GSlowState, 1);

  // True as soon as the client's notifications/cancelled reaches the request
  if FCancel.WaitFor(10000) then
  begin
    TInterlocked.Exchange(GSlowState, 2);
    // A cancelled request answers nothing at all
    FCancel.CheckCancelled;
  end;

  TInterlocked.Exchange(GSlowState, 3);
  Result := 'finished';
end;

function TStdioSlowTools.SlowState: string;
begin
  case TInterlocked.CompareExchange(GSlowState, 0, 0) of
    1: Result := 'running';
    2: Result := 'cancelled';
    3: Result := 'finished';
  else
    Result := 'idle';
  end;
end;

{ TClientTestResources }

function TClientTestResources.Greeting: string;
begin
  Result := 'hello from the resource';
end;

function TClientTestResources.Blob: TStream;
var
  LBytes: TBytes;
begin
  LBytes := [1, 2, 3];
  Result := TBytesStream.Create(LBytes);
end;

function TClientTestResources.Item(const id: string): string;
begin
  Result := 'item ' + id;
end;

{ TClientTestPrompts }

function TClientTestPrompts.Greet(const name: string): TPromptMessages;
begin
  Result := TPromptMessages.Create;
  Result.AddText(TRole.User, 'Hello ' + name);
end;

{ TClientTestCompletions }

function TClientTestCompletions.CompleteName(const AValue: string): TArray<string>;
begin
  if (AValue = '') or SameText(AValue, 'a') then
    Result := ['Ada', 'Alan']
  else if SameText(AValue, 'ad') then
    Result := ['Ada']
  else
    Result := [];
end;

{ TClientRoutedTools }

function TClientRoutedTools.Query(const region: string; const page: Integer;
  const flag: Boolean; const note: string): string;
begin
  Result := Format('%s|%d|%s|%s', [region, page, BoolToStr(flag, True), note]);
end;

{ TMCPClientTest }

procedure TMCPClientTest.Setup;
var
  LBinding: TIdSocketHandle;
  LConfig: IMCPConfig;
begin
  FServer := TMCPIndyServer.CreateMCPServer(nil);
  LConfig := FServer.MCPServer.Plugin.Configure<IMCPConfig>;
  LConfig.Server
    .SetName('mcp-client-test')
    .SetVersion('1.0')
    // One tool per page, so tools/list has to follow the cursor.
    .SetPageSize(1)
    .RegisterWriter(TMCPStreamWriter);

  try
    LConfig.Tools.RegisterClass(TClientTestTools);
    LConfig.Tools.RegisterClass(TClientRoutedTools);
  except
    on E: Exception do
      raise Exception.Create('tools: ' + E.Message);
  end;

  try
    LConfig.Resources.RegisterClass(TClientTestResources);
  except
    on E: Exception do
      raise Exception.Create('resources: ' + E.Message);
  end;

  try
    LConfig.Prompts.RegisterClass(TClientTestPrompts);
  except
    on E: Exception do
      raise Exception.Create('prompts: ' + E.Message);
  end;

  try
    LConfig.Completions.RegisterClass(TClientTestCompletions);
  except
    on E: Exception do
      raise Exception.Create('completions: ' + E.Message);
  end;

  LConfig.ApplyConfig;

  LBinding := FServer.Bindings.Add;
  LBinding.IP := '127.0.0.1';
  LBinding.Port := 0;
  FServer.Active := True;

  FURL := Format('http://127.0.0.1:%d/mcp', [FServer.Bindings[0].Port]);

  FTransport := TMCPHTTPTransport.Create(FURL);
  FClient := TMCPClient.Create(FTransport);
  FClient.Connect;
end;

procedure TMCPClientTest.TearDown;
begin
  FClient.Free;
  // The client held the only interface reference to the transport.
  FTransport := nil;
  FServer.Active := False;
  FServer.Free;
end;

function TMCPClientTest.SentExtensions: TArray<string>;
var
  LSent: TArray<string>;
  LText: string;
  LMessage, LCaps, LExtensions: TJSONValue;
begin
  LSent := [];
  FClient.OnTrace :=
    procedure(const AEvent: TMCPTraceEvent)
    begin
      if (AEvent.Kind = TMCPTraceKind.Sent) and (AEvent.Text <> '') then
        LSent := LSent + [AEvent.Text];
    end;
  FClient.Connect;
  FClient.ListPrompts.Free;
  FClient.OnTrace := nil;

  Result := [];
  for LText in LSent do
  begin
    LMessage := TJSONObject.ParseJSONValue(LText);
    try
      LCaps := (LMessage.FindValue('params._meta') as TJSONObject).GetValue(MCP_META_CLIENT_CAPABILITIES);
      LExtensions := (LCaps as TJSONObject).GetValue('extensions');
      if Assigned(LExtensions) then
        Result := Result + [LExtensions.ToJSON]
      else
        Result := Result + ['none'];
    finally
      LMessage.Free;
    end;
  end;
end;

procedure TMCPClientTest.TestNoExtensionIsDeclaredByDefault;
begin
  Assert.AreEqual('none|none', string.Join('|', SentExtensions));
end;

procedure TMCPClientTest.TestExtensionsAreInEveryRequest;
const
  DECLARED = '{"com.example/plain":{},"io.modelcontextprotocol/ui":{"mimeTypes":["text/html;profile=mcp-app"]}}';
begin
  FClient.AddExtension('com.example/plain');
  // Declared twice: the last settings count
  FClient.AddExtension('io.modelcontextprotocol/ui');
  FClient.AddExtension('io.modelcontextprotocol/ui',
    TJSONObject.Create.AddPair('mimeTypes', TJSONArray.Create.Add(MCP_APP_MIME_TYPE)));

  // server/discover and prompts/list
  Assert.AreEqual(DECLARED + '|' + DECLARED, string.Join('|', SentExtensions).Replace('\/', '/'));
end;

procedure TMCPClientTest.TestConnectDiscoversServer;
begin
  Assert.AreEqual('2026-07-28', FClient.ProtocolVersion);
  Assert.AreEqual('mcp-client-test', FClient.ServerInfo.Name);
  Assert.AreEqual('1.0', FClient.ServerInfo.Version);
end;

procedure TMCPClientTest.TestListToolsFollowsPaging;
var
  LTools: TMCPTools;
begin
  LTools := FClient.ListTools;
  try
    Assert.AreEqual(9, LTools.Count);
    Assert.AreEqual('clienttest_confirm_delete', LTools[0].Name);
    Assert.AreEqual('clienttest_echo', LTools[1].Name);
    Assert.AreEqual('clienttest_echo_arg', LTools[2].Name);
    Assert.AreEqual('clienttest_fail', LTools[3].Name);
    Assert.AreEqual('clienttest_mix', LTools[4].Name);
    Assert.AreEqual('clienttest_notify', LTools[5].Name);
    Assert.AreEqual('clienttest_ping', LTools[6].Name);
    Assert.AreEqual('clienttest_structured', LTools[7].Name);
    Assert.AreEqual('routed_query', LTools[8].Name);
  finally
    LTools.Free;
  end;
end;

procedure TMCPClientTest.TestCallReturnsRawResult;
var
  LParams: TCallToolRequestParams;
  LResult: TJSONValue;
begin
  LParams := TCallToolRequestParams.Create;
  try
    LParams.Name := 'clienttest_echo';

    LResult := FClient.Call('tools/call', LParams);
    try
      Assert.IsTrue(LResult.ToJSON.Contains('echo'), LResult.ToJSON);
    finally
      LResult.Free;
    end;
  finally
    LParams.Free;
  end;
end;

procedure CheckListener(AClient: TMCPClient);
var
  LParams: TCallToolRequestParams;
  LListener: TMCPCallListener;
  LProgress, LMessage: string;
begin
  LListener.OnProgress :=
    procedure(const AProgress: TProgressNotificationParams)
    begin
      LProgress := AProgress.Message.Value;
    end;
  LListener.OnMessage :=
    procedure(const AMessage: TLoggingMessageNotificationParams)
    begin
      LMessage := AMessage.Data.Value;
    end;

  LParams := TCallToolRequestParams.Create;
  try
    LParams.Name := 'clienttest_ping';
    LParams.RequestMeta.LogLevel := TMCPLogLevel.Warning;
    AClient.CallTool(LParams, LListener).Free;
  finally
    LParams.Free;
  end;

  Assert.AreEqual('half way', LProgress);
  Assert.AreEqual('a warning from the tool', LMessage);
end;

procedure TMCPClientTest.TestCallListener;
begin
  CheckListener(FClient);
end;

procedure TMCPClientTest.TestProgressAndLogNotifications;
var
  LParams: TCallToolRequestParams;
  LResult: TJSONValue;
  LMethods: TStringList;
begin
  LMethods := TStringList.Create;
  try
    FClient.OnNotification :=
      procedure(const ANotification: TJRPCNotification)
      begin
        LMethods.Add(ANotification.Method);
      end;

    LParams := TCallToolRequestParams.Create;
    try
      LParams.Name := 'clienttest_ping';
      // Both channels are opt-in per request.
      LParams.RequestMeta.SetProgressToken('progress-1');
      LParams.RequestMeta.LogLevel := TMCPLogLevel.Warning;

      LResult := FClient.Call('tools/call', LParams);
      try
        Assert.IsTrue(LResult.ToJSON.Contains('pong'), LResult.ToJSON);
      finally
        LResult.Free;
      end;
    finally
      LParams.Free;
    end;

    Assert.IsTrue(LMethods.IndexOf('notifications/progress') >= 0,
      'progress notification not seen: ' + LMethods.Text);
    Assert.IsTrue(LMethods.IndexOf('notifications/message') >= 0,
      'log notification not seen: ' + LMethods.Text);
  finally
    FClient.OnNotification := nil;
    LMethods.Free;
  end;
end;

procedure TMCPClientTest.TestRemoteErrorIsTyped;
var
  LParams: TCallToolRequestParams;
begin
  LParams := TCallToolRequestParams.Create;
  try
    LParams.Name := 'clienttest_missing';

    try
      FClient.Call('tools/call', LParams).Free;
      Assert.Fail('expected EJRPCRemoteError');
    except
      on E: EJRPCRemoteError do
        // The server answers an unknown tool with Invalid Params.
        Assert.AreEqual(-32602, E.Code, E.Message);
    end;
  finally
    LParams.Free;
  end;
end;

procedure TMCPClientTest.TestCallToolContentMapping;
var
  LResult: TCallToolResult;
begin
  LResult := FClient.CallTool('clienttest_mix');
  try
    Assert.AreEqual(6, LResult.Content.Count);

    Assert.IsTrue(LResult.Content[0] is TTextContent, LResult.Content[0].ClassName);
    Assert.AreEqual('first', TTextContent(LResult.Content[0]).Text);

    Assert.IsTrue(LResult.Content[1] is TImageContent, LResult.Content[1].ClassName);
    Assert.AreEqual('image/png', TImageContent(LResult.Content[1]).MimeType);
    Assert.AreEqual('aGVsbG8=', TImageContent(LResult.Content[1]).Data);

    Assert.IsTrue(LResult.Content[2] is TAudioContent, LResult.Content[2].ClassName);
    Assert.AreEqual('audio/wav', TAudioContent(LResult.Content[2]).MimeType);

    Assert.IsTrue(LResult.Content[3] is TResourceLink, LResult.Content[3].ClassName);
    Assert.AreEqual('https://example.com', TResourceLink(LResult.Content[3]).Uri);
    Assert.AreEqual('Example', TResourceLink(LResult.Content[3]).Description);

    Assert.IsTrue(LResult.Content[4] is TEmbeddedResourceBlob,
      LResult.Content[4].ClassName);
    Assert.IsTrue(TEmbeddedResourceBlob(LResult.Content[4]).Resource.MimeType =
      'application/octet-stream');
    Assert.IsTrue(TEmbeddedResourceBlob(LResult.Content[4]).Resource.Blob =
      'YmxvYg==');

    Assert.IsTrue(LResult.Content[5] is TEmbeddedResourceText,
      LResult.Content[5].ClassName);
    Assert.AreEqual('embedded', TEmbeddedResourceText(LResult.Content[5]).Resource.Text);
  finally
    LResult.Free;
  end;
end;

procedure TMCPClientTest.TestCallToolArguments;
var
  LArguments: TJSONObject;
  LResult: TCallToolResult;
begin
  LArguments := TJSONObject.Create;
  try
    LArguments.AddPair('text', 'hello');

    LResult := FClient.CallTool('clienttest_echo_arg', LArguments);
    try
      Assert.AreEqual(1, LResult.Content.Count);
      Assert.IsTrue(LResult.Content[0] is TTextContent, LResult.Content[0].ClassName);
      Assert.AreEqual('hello', TTextContent(LResult.Content[0]).Text);
    finally
      LResult.Free;
    end;

    // CallTool clones the arguments, so the caller still owns and holds them.
    Assert.IsNotNull(LArguments.GetValue('text'));
  finally
    LArguments.Free;
  end;
end;

procedure TMCPClientTest.TestCallToolStructured;
var
  LResult: TCallToolResult;
  LStructured: TJSONObject;
begin
  LResult := FClient.CallTool('clienttest_structured');
  try
    Assert.IsNotNull(LResult.StructuredContent);
    Assert.IsTrue(LResult.StructuredContent is TJSONObject,
      LResult.StructuredContent.ClassName);

    LStructured := TJSONObject(LResult.StructuredContent);
    Assert.AreEqual(42, LStructured.GetValue<Integer>('answer'));
    Assert.AreEqual('structured', LStructured.GetValue<string>('labelText'));
  finally
    LResult.Free;
  end;
end;

procedure TMCPClientTest.TestCallToolIsError;
var
  LResult: TCallToolResult;
begin
  LResult := FClient.CallTool('clienttest_fail');
  try
    Assert.IsTrue(LResult.IsError.HasValue, 'isError must be present');
    Assert.IsTrue(LResult.IsError.Value, 'the tool reported a failure');

    Assert.IsTrue(LResult.Content.Count >= 1);
    Assert.IsTrue(LResult.Content[0] is TTextContent, LResult.Content[0].ClassName);
    Assert.IsTrue(TTextContent(LResult.Content[0]).Text.Contains('boom'));
  finally
    LResult.Free;
  end;
end;

procedure TMCPClientTest.TestCallToolMrtrElicitation;
var
  LResult: TCallToolResult;
  LCalls: Integer;
begin
  LCalls := 0;
  FClient.OnElicitation :=
    function(const ARequest: TElicitRequestParams): TElicitResult
    begin
      Inc(LCalls);
      Assert.AreEqual('Proceed?', ARequest.Message);

      Result := TElicitResult.Create;
      Result.Action := TElicitAction.Accept;
      Result.Content := TJSONObject.ParseJSONValue('{"confirm":true}');
    end;

  try
    LResult := FClient.CallTool('clienttest_confirm_delete');
    try
      Assert.AreEqual(1, LResult.Content.Count);
      Assert.AreEqual('confirmed', TTextContent(LResult.Content[0]).Text);
    finally
      LResult.Free;
    end;

    Assert.AreEqual(1, LCalls, 'the interim round asked once');
  finally
    FClient.OnElicitation := nil;
  end;
end;

procedure TMCPClientTest.TestCallToolMrtrParamsReusable;
var
  LParams: TCallToolRequestParams;
  LOriginal: TInputResponses;
  LResult: TCallToolResult;
  LCalls: Integer;
  LRound: Integer;
begin
  LCalls := 0;
  FClient.OnElicitation :=
    function(const ARequest: TElicitRequestParams): TElicitResult
    begin
      Inc(LCalls);
      Result := TElicitResult.Create;
      Result.Action := TElicitAction.Accept;
      Result.Content := TJSONObject.ParseJSONValue('{"confirm":true}');
    end;

  LParams := TCallToolRequestParams.Create;
  try
    LParams.Name := 'clienttest_confirm_delete';
    LOriginal := LParams.InputResponses;

    // Two calls with the same params object. Each is a call of its own and
    // must go through its own confirmation: if the first left its answers and
    // requestState behind, the second would go out as a retry of the first
    // and be "confirmed" without ever asking.
    for LRound := 1 to 2 do
    begin
      LResult := FClient.CallTool(LParams);
      try
        Assert.AreEqual('confirmed', TTextContent(LResult.Content[0]).Text);
      finally
        LResult.Free;
      end;

      Assert.IsTrue(LParams.InputResponses = LOriginal,
        'the caller''s InputResponses must be put back');
      Assert.AreEqual(0, LParams.InputResponses.Count, 'no answers left behind');
      Assert.IsFalse(LParams.RequestState.HasValue, 'no requestState left behind');
    end;

    Assert.AreEqual(2, LCalls, 'each call asks for its own confirmation');
  finally
    LParams.Free;
    FClient.OnElicitation := nil;
  end;
end;

procedure TMCPClientTest.TestCallToolMrtrWithoutCapability;
var
  LCaps: TMCPClientCapabilities;
begin
  // No elicitation handler: the client declares no such capability, and the
  // server refuses the interim result with -32021 instead of asking.
  FClient.OnElicitation := nil;

  try
    FClient.CallTool('clienttest_confirm_delete').Free;
    Assert.Fail('expected EJRPCRemoteError');
  except
    on E: EJRPCRemoteError do
    begin
      Assert.AreEqual(MCP_MISSING_REQUIRED_CLIENT_CAPABILITY, E.Code, E.Message);
      Assert.IsTrue(TMCPClientErrors.TryRequiredCapabilities(E, LCaps));
      // No mode was declared at all, so the server asks for elicitation as a
      // whole rather than for the form mode specifically.
      Assert.IsTrue(TMCPClientCapability.Elicitation in LCaps);
    end;
  end;
end;

procedure TMCPClientTest.TestListenReceivesNotification;
var
  LFilter: TSubscriptionFilter;
  LSub: IMCPSubscription;
  LReceived: TEvent;
  LMethod: string;
begin
  FClient.TransportFactory :=
    function: IJRPCStreamingTransport
    begin
      // A dedicated transport for the stream: no read timeout, since a listen
      // stays open until it is closed.
      Result := TMCPHTTPTransport.Create(FURL, '', 0);
    end;

  LFilter := TSubscriptionFilter.Create;
  try
    LFilter.ToolsListChanged := True;

    LReceived := TEvent.Create(nil, True, False, '');
    try
      LMethod := '';
      LSub := FClient.Listen(LFilter,
        procedure(const ANotification: TJRPCNotification)
        begin
          LMethod := ANotification.Method;
          LReceived.SetEvent;
        end);
      try
        Assert.IsTrue(LSub.Acknowledged, 'Listen returns only after the ack');

        // A call on the client's own transport, while the listen stream is
        // open on its dedicated one.
        FClient.CallTool('clienttest_notify').Free;

        Assert.IsTrue(LReceived.WaitFor(5000) = wrSignaled,
          'the subscription notification must arrive');
        Assert.AreEqual('notifications/tools/list_changed', LMethod);
      finally
        LSub.Close;
        Assert.IsTrue(LSub.Wait(5000), 'the stream must end after Close');
        LSub := nil;
      end;
    finally
      LReceived.Free;
    end;
  finally
    LFilter.Free;
    FClient.TransportFactory := nil;
  end;
end;

procedure TMCPClientTest.TestListenCancellation;
var
  LFilter: TSubscriptionFilter;
  LSub: IMCPSubscription;
begin
  FClient.TransportFactory :=
    function: IJRPCStreamingTransport
    begin
      Result := TMCPHTTPTransport.Create(FURL, '', 0);
    end;

  LFilter := TSubscriptionFilter.Create;
  try
    LFilter.ResourcesListChanged := True;

    LSub := FClient.Listen(LFilter, nil);
    try
      Assert.IsTrue(LSub.Acknowledged);
    finally
      LSub.Close;
    end;

    Assert.IsTrue(LSub.Wait(5000), 'Close must end the stream');
    Assert.IsTrue(LSub.Completed);
  finally
    LFilter.Free;
    FClient.TransportFactory := nil;
  end;
end;

procedure TMCPClientTest.TestListResources;
var
  LResources: TMCPResources;
  LTemplates: TMCPTemplates;
begin
  LResources := FClient.ListResources;
  try
    Assert.AreEqual(2, LResources.Count);
    Assert.AreEqual('clienttest://blob', LResources[0].Uri);
    Assert.AreEqual('clienttest://greeting', LResources[1].Uri);
  finally
    LResources.Free;
  end;

  LTemplates := FClient.ListResourceTemplates;
  try
    Assert.AreEqual(1, LTemplates.Count);
    Assert.AreEqual('clienttest://items/{id}', LTemplates[0].UriTemplate.Value);
  finally
    LTemplates.Free;
  end;
end;

procedure TMCPClientTest.TestReadResourceText;
var
  LResult: TReadResourceResult;
  LItem: TReadResourceResult;
begin
  LResult := FClient.ReadResource('clienttest://greeting');
  try
    Assert.AreEqual(1, LResult.Contents.Count);
    Assert.IsTrue(LResult.Contents[0] is TTextResourceContents);
    Assert.AreEqual('hello from the resource',
      TTextResourceContents(LResult.Contents[0]).Text);
    Assert.AreEqual('text/plain', LResult.Contents[0].MimeType.Value);
    // The test server sets no hints, so the honest defaults travel.
    Assert.AreEqual(UInt64(0), LResult.TtlMs);
    Assert.AreEqual(TCacheScope.ScopePrivate, LResult.CacheScope);
  finally
    LResult.Free;
  end;

  // The template is read like any other resource.
  LItem := FClient.ReadResource('clienttest://items/7');
  try
    Assert.AreEqual('item 7', TTextResourceContents(LItem.Contents[0]).Text);
  finally
    LItem.Free;
  end;
end;

procedure TMCPClientTest.TestReadResourceBlob;
var
  LResult: TReadResourceResult;
begin
  LResult := FClient.ReadResource('clienttest://blob');
  try
    Assert.AreEqual(1, LResult.Contents.Count);
    Assert.IsTrue(LResult.Contents[0] is TBlobResourceContents);
    Assert.AreEqual('AQID', TBlobResourceContents(LResult.Contents[0]).Blob);
  finally
    LResult.Free;
  end;
end;

procedure TMCPClientTest.TestListPrompts;
var
  LPrompts: TMCPPrompts;
begin
  LPrompts := FClient.ListPrompts;
  try
    Assert.AreEqual(1, LPrompts.Count);
    Assert.AreEqual('clienttest_greet', LPrompts[0].Name);
  finally
    LPrompts.Free;
  end;
end;

procedure TMCPClientTest.TestGetPrompt;
var
  LArgs: TJSONObject;
  LResult: TGetPromptResult;
  LMessage: TPromptMessageBase;
begin
  LArgs := TJSONObject.ParseJSONValue('{"name":"Ada"}') as TJSONObject;
  try
    LResult := FClient.GetPrompt('clienttest_greet', LArgs);
    try
      Assert.AreEqual(1, LResult.Messages.Count);

      LMessage := LResult.Messages[0];
      Assert.IsTrue(LMessage is TPromptMessage<TTextContent>);
      Assert.AreEqual(TRole.User, LMessage.Role);
      Assert.AreEqual('Hello Ada',
        (LMessage as TPromptMessage<TTextContent>).Content.Text);
    finally
      LResult.Free;
    end;
  finally
    LArgs.Free;
  end;
end;

procedure TMCPClientTest.TestComplete;
var
  LRef: TMCPCompletionReference;
  LResult: TCompleteResult;
begin
  LRef := TMCPCompletionReference.Create;
  try
    LRef.&Type := MCP_REF_PROMPT;
    LRef.Name := 'clienttest_greet';

    LResult := FClient.Complete(LRef, 'name', 'A');
    try
      Assert.AreEqual(2, Length(LResult.Completion.Values));
      Assert.AreEqual('Ada', LResult.Completion.Values[0]);
      Assert.AreEqual('Alan', LResult.Completion.Values[1]);
    finally
      LResult.Free;
    end;
  finally
    LRef.Free;
  end;
end;

procedure TMCPClientTest.TestErrorDataDecoding;
var
  LError: EJRPCRemoteError;
  LData: TMCPUnsupportedVersionErrorData;
  LCaps: TMCPClientCapabilities;
begin
  LError := EJRPCRemoteError.Create(MCP_UNSUPPORTED_PROTOCOL_VERSION, 'unsupported',
    TJSONObject.ParseJSONValue(
      '{"requested":"2025-11-25","supported":["2026-07-28","2025-11-25"]}'));
  try
    Assert.IsTrue(TMCPClientErrors.TryUnsupportedVersion(LError, LData));
    try
      Assert.AreEqual('2025-11-25', LData.Requested);
      Assert.AreEqual(2, Length(LData.Supported));
      Assert.AreEqual('2026-07-28', LData.Supported[0]);
    finally
      LData.Free;
    end;
  finally
    LError.Free;
  end;

  LError := EJRPCRemoteError.Create(MCP_MISSING_REQUIRED_CLIENT_CAPABILITY, 'missing',
    TJSONObject.ParseJSONValue(
      '{"requiredCapabilities":{"elicitation":{"form":{}},"roots":{}}}'));
  try
    Assert.IsTrue(TMCPClientErrors.TryRequiredCapabilities(LError, LCaps));
    Assert.IsTrue(TMCPClientCapability.Elicitation in LCaps);
    Assert.IsTrue(TMCPClientCapability.ElicitationForm in LCaps);
    Assert.IsTrue(TMCPClientCapability.Roots in LCaps);
  finally
    LError.Free;
  end;
end;

/// <summary>
///   Calls routed_query and answers the text it returned. The tool is not
///   listed first: the call itself has to learn the annotations.
/// </summary>
function CallRouted(AClient: TMCPClient; const ARegion: string; APage: Integer;
  AFlag: Boolean): string;
var
  LArguments: TJSONObject;
  LResult: TCallToolResult;
begin
  LArguments := TJSONObject.Create;
  try
    LArguments.AddPair('region', ARegion);
    LArguments.AddPair('page', TJSONNumber.Create(APage));
    LArguments.AddPair('flag', TJSONBool.Create(AFlag));
    LArguments.AddPair('note', 'n');

    LResult := AClient.CallTool('routed_query', LArguments);
    try
      Assert.AreEqual(1, LResult.Content.Count);
      Result := (LResult.Content[0] as TTextContent).Text;
    finally
      LResult.Free;
    end;
  finally
    LArguments.Free;
  end;
end;

procedure TMCPClientTest.TestCallToolParamHeaders;
begin
  // The server validates Strict: without Mcp-Param-Region/-Page/-Flag the
  // call is refused with HeaderMismatch before the tool runs.
  Assert.AreEqual('eu-west|3|True|n', CallRouted(FClient, 'eu-west', 3, True));
end;

procedure TMCPClientTest.TestCallToolParamHeadersEncoded;
var
  LRegion: string;
begin
  // Non-ASCII, and a trailing blank: neither can travel as a plain header
  // value, so both go in the Base64 sentinel the server decodes.
  LRegion := 'citt' + #$00E0 + ' ';
  Assert.AreEqual(LRegion + '|0|False|n', CallRouted(FClient, LRegion, 0, False));

  // The empty string is a value, not an absent header
  Assert.AreEqual('|1|True|n', CallRouted(FClient, '', 1, True));
end;

procedure TMCPClientTest.TestCallToolParamHeadersAfterListTools;
begin
  // An explicit listing hands the annotations over too; the call after it
  // has nothing left to learn.
  FClient.ListTools.Free;
  Assert.AreEqual('us-east|7|True|n', CallRouted(FClient, 'us-east', 7, True));
end;

procedure TMCPClientTest.TestHttpRefusalBodyIsRemoteError;
var
  LParams: TCallToolRequestParams;
begin
  // Call goes around CallTool, so the transport never learns the x-mcp-header
  // annotations and the Mcp-Param-* headers are missing: the server refuses
  // with 400 and a JSON-RPC body, which must reach the caller as the remote
  // error it is rather than as a bare "HTTP 400".
  LParams := TCallToolRequestParams.Create;
  try
    LParams.Name := 'routed_query';
    LParams.Arguments.AddPair('region', 'eu-west');
    LParams.Arguments.AddPair('page', TJSONNumber.Create(1));
    LParams.Arguments.AddPair('flag', TJSONBool.Create(True));
    LParams.Arguments.AddPair('note', 'n');

    try
      FClient.Call('tools/call', LParams).Free;
      Assert.Fail('expected EJRPCRemoteError');
    except
      on E: EJRPCRemoteError do
        Assert.AreEqual(MCP_HEADER_MISMATCH, E.Code, E.Message);
    end;
  finally
    LParams.Free;
  end;
end;

procedure TMCPClientTest.TestHttpErrorWithoutJsonRpcBody(AStatus: Integer;
  const AContentType, ABody: string);
var
  LServer: TFixedAnswerServer;
  LClient: TMCPClient;
begin
  // The body is not a JSON-RPC message: reading it as one would report a
  // malformed reply and hide the status, which is what the caller needs.
  LServer := TFixedAnswerServer.Create(AStatus, AContentType, ABody);
  try
    LClient := TMCPClient.Create(TMCPHTTPTransport.Create(LServer.URL) as IJRPCStreamingTransport);
    try
      try
        LClient.Connect;
        Assert.Fail('expected EJRPCClientError');
      except
        on E: EJRPCRemoteError do
          Assert.Fail('a non JSON-RPC body was read as a remote error: ' + E.Message);
        on E: EJRPCClientError do
          Assert.Contains(E.Message, Format('HTTP %d', [AStatus]), E.Message);
      end;
    finally
      LClient.Free;
    end;
  finally
    LServer.Free;
  end;
end;

procedure TMCPClientTest.TestListenSilentServerTimesOut;
var
  LServer: TFixedAnswerServer;
  LClient: TMCPClient;
  LFilter: TSubscriptionFilter;
  LWatch: TStopwatch;
begin
  // A server that takes the listen and never says a word: no headers, no
  // acknowledgement, no keep-alive. The listen transport has no timeout, so
  // only Close can end the read - and the subscription it belonged to is
  // released while the stream thread is still in it.
  LServer := TFixedAnswerServer.Create(200, 'text/event-stream', '', 30000);
  try
    LClient := TMCPClient.Create(TMCPHTTPTransport.Create(LServer.URL) as IJRPCStreamingTransport);
    try
      LClient.ListenTimeout := 300;
      LClient.TransportFactory :=
        function: IJRPCStreamingTransport
        begin
          Result := TMCPHTTPTransport.Create(LServer.URL, '', 0);
        end;

      LFilter := TSubscriptionFilter.Create;
      try
        LFilter.ResourcesListChanged := True;

        LWatch := TStopwatch.StartNew;
        Assert.WillRaise(
          procedure
          begin
            LClient.Listen(LFilter, nil);
          end,
          EJRPCClientError);
        LWatch.Stop;
      finally
        LFilter.Free;
      end;

      // Close has to cancel the blocked read: a subscription that could only
      // wait for the next chunk would sit out its whole 5 s grace period and
      // then free the client under a thread that is still reading.
      Assert.IsTrue(LWatch.ElapsedMilliseconds < 3000,
        Format('Listen took %d ms to give up', [LWatch.ElapsedMilliseconds]));
    finally
      LClient.Free;
    end;
  finally
    LServer.Free;
  end;
end;

procedure TMCPClientTest.TestListenEndsWithoutAck(AStatus: Integer;
  const AContentType, ABody: string);
var
  LServer: TFixedAnswerServer;
  LClient: TMCPClient;
  LFilter: TSubscriptionFilter;
  LWatch: TStopwatch;
  LBody: string;
  LMessage: string;
begin
  // A successful answer that carries no frame at all: the stream is over
  // before anything could acknowledge it, so Listen must not sit out its
  // timeout (or, at 0, wait forever).
  if ABody = 'EMPTY' then
    LBody := ''
  else
    LBody := ABody;

  LServer := TFixedAnswerServer.Create(AStatus, AContentType, LBody);
  try
    LClient := TMCPClient.Create(TMCPHTTPTransport.Create(LServer.URL) as IJRPCStreamingTransport);
    try
      LClient.ListenTimeout := 10000;
      LClient.TransportFactory :=
        function: IJRPCStreamingTransport
        begin
          Result := TMCPHTTPTransport.Create(LServer.URL, '', 0);
        end;

      LFilter := TSubscriptionFilter.Create;
      try
        LFilter.ResourcesListChanged := True;

        LMessage := '';
        LWatch := TStopwatch.StartNew;
        try
          LClient.Listen(LFilter, nil);
          Assert.Fail('expected EJRPCClientError');
        except
          on E: EJRPCClientError do
            LMessage := E.Message;
        end;
        LWatch.Stop;
      finally
        LFilter.Free;
      end;

      Assert.AreEqual(SMCPListenEndedBeforeAck, LMessage);
      Assert.IsTrue(LWatch.ElapsedMilliseconds < 3000,
        Format('Listen took %d ms to notice the stream had ended',
          [LWatch.ElapsedMilliseconds]));
    finally
      LClient.Free;
    end;
  finally
    LServer.Free;
  end;
end;

procedure TMCPClientTest.TestReadResourceWithUnsafeNameHeader;

  function ReadText(const AUri: string): string;
  var
    LResult: TReadResourceResult;
  begin
    LResult := FClient.ReadResource(AUri);
    try
      Assert.AreEqual(1, LResult.Contents.Count);
      Result := (LResult.Contents[0] as TTextResourceContents).Text;
    finally
      LResult.Free;
    end;
  end;

var
  LAccented: string;
begin
  // Mcp-Name mirrors the URI, and the server checks the two agree (Strict).
  // Non-ASCII text cannot travel as a plain header value, and a blank at the
  // end would be trimmed by any intermediary: both go Base64-wrapped.
  LAccented := 'citt' + #$00E0;
  Assert.AreEqual('item ' + LAccented, ReadText('clienttest://items/' + LAccented));
  Assert.AreEqual('item x ', ReadText('clienttest://items/x '));
end;

/// <summary>
///   Calls the list method whose result carries its items under AKey.
/// </summary>
procedure ListByKey(AClient: TMCPClient; const AKey: string);
begin
  if AKey = 'tools' then
    AClient.ListTools.Free
  else if AKey = 'resources' then
    AClient.ListResources.Free
  else if AKey = 'resourceTemplates' then
    AClient.ListResourceTemplates.Free
  else if AKey = 'prompts' then
    AClient.ListPrompts.Free
  else
    raise Exception.CreateFmt('Unknown list [%s]', [AKey]);
end;

procedure TMCPClientTest.TestListRepeatedCursorRaises(const AKey: string);
var
  LServer: TFixedAnswerServer;
  LClient: TMCPClient;
  LMessage: string;
begin
  // A server that answers every page with the same nextCursor: following it
  // would never end, and every page would add its items again.
  LServer := TFixedAnswerServer.Create(200, 'application/json',
    '{"jsonrpc":"2.0","id":{{id}},"result":{"' + AKey + '":[],"nextCursor":"again"}}');
  try
    LClient := TMCPClient.Create(TMCPHTTPTransport.Create(LServer.URL) as IJRPCStreamingTransport);
    try
      LMessage := '';
      try
        ListByKey(LClient, AKey);
        Assert.Fail('expected EJRPCClientError');
      except
        on E: EJRPCClientError do
          LMessage := E.Message;
      end;
      Assert.IsTrue(LMessage.Contains('[again]'), LMessage);
    finally
      LClient.Free;
    end;
  finally
    LServer.Free;
  end;
end;

procedure TMCPClientTest.TestListEndlessPagingRaises;
var
  LServer: TFixedAnswerServer;
  LClient: TMCPClient;
  LMessage: string;
begin
  // A fresh cursor every time - the request id - so no cursor repeats: only
  // the page cap can stop it.
  LServer := TFixedAnswerServer.Create(200, 'application/json',
    '{"jsonrpc":"2.0","id":{{id}},"result":{"prompts":[],"nextCursor":"c{{id}}"}}');
  try
    LClient := TMCPClient.Create(TMCPHTTPTransport.Create(LServer.URL) as IJRPCStreamingTransport);
    try
      LMessage := '';
      try
        LClient.ListPrompts.Free;
        Assert.Fail('expected EJRPCClientError');
      except
        on E: EJRPCClientError do
          LMessage := E.Message;
      end;
      Assert.IsTrue(LMessage.Contains(IntToStr(MCP_CLIENT_MAX_PAGES)), LMessage);
    finally
      LClient.Free;
    end;
  finally
    LServer.Free;
  end;
end;

{ TFixedAnswerServer }

constructor TFixedAnswerServer.Create(AStatus: Integer; const AContentType, ABody: string;
  AHoldMs: Cardinal);
var
  LBinding: TIdSocketHandle;
begin
  inherited Create;
  FStatus := AStatus;
  FContentType := AContentType;
  FBody := ABody;
  FHoldMs := AHoldMs;
  FRelease := TEvent.Create(nil, True, False, '');

  FServer := TIdHTTPServer.Create(nil);
  FServer.OnCommandGet := CommandGet;
  LBinding := FServer.Bindings.Add;
  LBinding.IP := '127.0.0.1';
  LBinding.Port := 0;
  FServer.Active := True;
end;

destructor TFixedAnswerServer.Destroy;
begin
  // A held request is let go, or deactivating would wait for it
  FRelease.SetEvent;
  FServer.Active := False;
  FServer.Free;
  FRelease.Free;
  inherited;
end;

procedure TFixedAnswerServer.CommandGet(AContext: TIdContext;
  ARequestInfo: TIdHTTPRequestInfo; AResponseInfo: TIdHTTPResponseInfo);
var
  LBody: string;
  LRequest: TJSONValue;
  LId: TJSONValue;
  LText: TStringStream;
begin
  if FHoldMs > 0 then
    FRelease.WaitFor(FHoldMs);

  // "{{id}}" in the body is the id of the request being answered, so a fixed
  // answer can still be one the client accepts as its reply.
  LBody := FBody;
  if LBody.Contains('{{id}}') and Assigned(ARequestInfo.PostStream) then
  begin
    LText := TStringStream.Create('', TEncoding.UTF8);
    try
      ARequestInfo.PostStream.Position := 0;
      LText.CopyFrom(ARequestInfo.PostStream, 0);
      LRequest := TJSONObject.ParseJSONValue(LText.DataString);
      try
        if LRequest is TJSONObject then
        begin
          LId := TJSONObject(LRequest).GetValue('id');
          if Assigned(LId) then
            LBody := LBody.Replace('{{id}}', LId.ToJSON, [rfReplaceAll]);
        end;
      finally
        LRequest.Free;
      end;
    finally
      LText.Free;
    end;
  end;

  AResponseInfo.ResponseNo := FStatus;
  AResponseInfo.ContentType := FContentType;
  AResponseInfo.ContentText := LBody;
end;

function TFixedAnswerServer.URL: string;
begin
  Result := Format('http://127.0.0.1:%d/mcp', [FServer.Bindings[0].Port]);
end;

procedure TMCPStdioClientTest.Setup;
begin
  FTransport := TMCPStdioTransport.Create(
    Format('"%s" --stdio-server', [ParamStr(0)]));

  FClient := TMCPClient.Create(FTransport);
  FClient.CallTimeout := 15000;
  FClient.Connect;
end;

procedure TMCPStdioClientTest.TearDown;
begin
  FClient.Free;
  // The connection held the transport's only interface reference.
  FTransport := nil;
end;

procedure TMCPStdioClientTest.TestStdioCloseEndsTheWholeTree;
var
  LTransport: TMCPStdioTransport;
  LRef: IJRPCMessageTransport;
  LLine: string;
  LPid: Cardinal;
  LServer: THandle;
  LWatch: TStopwatch;
begin
  // The server behind a wrapper: "cmd /c" is the direct child, the server is
  // its child and ignores stdin's EOF. Terminating the wrapper alone left the
  // server running and holding stdout/stderr, so Close waited on the stderr
  // thread forever and the server was orphaned.
  LTransport := TMCPStdioTransport.Create(Format('"%s" /c ""%s" --stdio-stubborn"',
    [GetEnvironmentVariable('ComSpec'), ParamStr(0)]));
  LRef := LTransport;
  LTransport.CloseTimeout := 300;

  Assert.IsTrue(LTransport.Receive(LLine), 'the server must report its pid');
  LPid := StrToInt(LLine.Trim);

  LServer := OpenProcess(SYNCHRONIZE, False, LPid);
  Assert.IsTrue(LServer <> 0, 'the server must be running');
  try
    LWatch := TStopwatch.StartNew;
    LTransport.Close;
    LWatch.Stop;

    Assert.IsTrue(LWatch.ElapsedMilliseconds < 5000,
      Format('Close took %d ms', [LWatch.ElapsedMilliseconds]));
    Assert.IsTrue(WaitForSingleObject(LServer, 3000) = WAIT_OBJECT_0,
      'the server behind the wrapper must be gone after Close');
  finally
    CloseHandle(LServer);
  end;
end;

procedure TMCPStdioClientTest.TestStdioTimeoutCancelsOnTheServer;

  function SlowState: string;
  var
    LResult: TCallToolResult;
  begin
    LResult := FClient.CallTool('stdiotest_slow_state');
    try
      Result := (LResult.Content[0] as TTextContent).Text;
    finally
      LResult.Free;
    end;
  end;

var
  LMessage: string;
  LState: string;
  LWaited: Integer;
begin
  // The client gives up after 300 ms; the tool would run for ten seconds. The
  // timeout must reach the server as notifications/cancelled, or the tool
  // keeps working for an answer nobody will read.
  FClient.CallTimeout := 300;
  LMessage := '';
  try
    FClient.CallTool('stdiotest_slow').Free;
  except
    on E: EJRPCClientError do
      LMessage := E.Message;
  end;
  Assert.IsTrue(LMessage.Contains('300'), 'expected the timeout, got: ' + LMessage);

  FClient.CallTimeout := 15000;

  LWaited := 0;
  repeat
    LState := SlowState;
    if LState = 'cancelled' then
      Break;
    Sleep(50);
    Inc(LWaited, 50);
  until LWaited >= 3000;

  Assert.AreEqual('cancelled', LState,
    'the server must have been told the call was given up');
end;

procedure TMCPStdioClientTest.TestStdioConnect;
begin
  Assert.AreEqual('2026-07-28', FClient.ProtocolVersion);
  Assert.AreEqual('stdio-test', FClient.ServerInfo.Name);
  Assert.AreEqual('1.0', FClient.ServerInfo.Version);
end;

procedure TMCPStdioClientTest.TestStdioListTools;
var
  LTools: TMCPTools;
begin
  LTools := FClient.ListTools;
  try
    // The eight clienttest_* tools and the two stdiotest_* ones
    Assert.AreEqual(10, LTools.Count);
    Assert.AreEqual('clienttest_echo', LTools[1].Name);
  finally
    LTools.Free;
  end;
end;

procedure TMCPStdioClientTest.TestStdioCallToolWithMrtr;
var
  LResult: TCallToolResult;
begin
  FClient.OnElicitation :=
    function(const ARequest: TElicitRequestParams): TElicitResult
    begin
      Result := TElicitResult.Create;
      Result.Action := TElicitAction.Accept;
      Result.Content := TJSONObject.ParseJSONValue('{"confirm":true}');
    end;

  try
    LResult := FClient.CallTool('clienttest_confirm_delete');
    try
      Assert.AreEqual(1, LResult.Content.Count);
      Assert.AreEqual('confirmed', TTextContent(LResult.Content[0]).Text);
    finally
      LResult.Free;
    end;
  finally
    FClient.OnElicitation := nil;
  end;
end;

procedure TMCPStdioClientTest.TestStdioCallListener;
begin
  CheckListener(FClient);
end;

procedure TMCPStdioClientTest.TestStdioProgress;
var
  LParams: TCallToolRequestParams;
  LResult: TJSONValue;
  LMethods: TStringList;
begin
  LMethods := TStringList.Create;
  try
    FClient.OnNotification :=
      procedure(const ANotification: TJRPCNotification)
      begin
        LMethods.Add(ANotification.Method);
      end;

    LParams := TCallToolRequestParams.Create;
    try
      LParams.Name := 'clienttest_ping';
      LParams.RequestMeta.SetProgressToken('stdio-progress');
      LParams.RequestMeta.LogLevel := TMCPLogLevel.Warning;

      LResult := FClient.Call('tools/call', LParams);
      try
        Assert.IsTrue(LResult.ToJSON.Contains('pong'), LResult.ToJSON);
      finally
        LResult.Free;
      end;
    finally
      LParams.Free;
    end;

    Assert.IsTrue(LMethods.IndexOf('notifications/progress') >= 0, LMethods.Text);
    Assert.IsTrue(LMethods.IndexOf('notifications/message') >= 0, LMethods.Text);
  finally
    FClient.OnNotification := nil;
    LMethods.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TMCPClientTest);
  TDUnitX.RegisterTestFixture(TMCPStdioClientTest);

end.
