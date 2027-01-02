unit TestServer.Tools;

{$SCOPEDENUMS ON}

interface

uses
  System.SysUtils,

  JRPC.Core,
  JRPC.Classes,

  MCPConnect.Configuration.MCP,
  MCPConnect.MCP.Attributes,
  MCPConnect.MCP.Types.Base,
  MCPConnect.MCP.Types.Notifications,
  MCPConnect.MCP.Types.Tools;

type
  /// <summary>
  ///   Calls that take their time: the progress bar, the Cancel button and the timeout of a client.
  /// </summary>
  [McpScope('slow')]
  TSlowTools = class
  private
    [Context] FCancel: TMCPCancellation;
    [Context] FProgress: TMCPProgress;
  public
    [McpTool('call', 'Waits, says nothing meanwhile, then answers. It stops at once when cancelled', 'readonly')]
    function Call(
      [McpParam('seconds', 'How long to wait, up to 600')] ASeconds: Integer
    ): string;

    [McpTool('progress', 'Reports each step with the total and a message: a bar that fills up', 'readonly')]
    function Progress(
      [McpParam('steps', 'How many steps, from 1 to 1000')] ASteps: Integer;
      [McpParam('delay_ms', 'Milliseconds each step takes, up to 60000')] ADelay: Integer
    ): string;

    [McpTool('progress_no_total', 'Reports steps without saying how many there are: a bar that only moves', 'readonly')]
    function ProgressNoTotal(
      [McpParam('steps', 'How many steps, from 1 to 1000')] ASteps: Integer;
      [McpParam('delay_ms', 'Milliseconds each step takes, up to 60000')] ADelay: Integer
    ): string;

    [McpTool('uncancellable', 'Waits and ignores a cancel: the client must go on without the answer', 'readonly')]
    function Uncancellable(
      [McpParam('seconds', 'How long to wait, up to 60')] ASeconds: Integer
    ): string;
  end;

  /// <summary>
  ///   Log messages. They are sent only to a call that asks for a log level, and only from that severity up.
  /// </summary>
  [McpScope('log')]
  TLogTools = class
  private
    [Context] FCancel: TMCPCancellation;
    [Context] FLog: TMCPLog;
    [Context] FProgress: TMCPProgress;
    [Context] FQueue: TMCPMessageQueue;
  public
    [McpTool('levels', 'Logs one message for each of the eight severities: the level asked for decides which arrive', 'readonly')]
    function Levels: string;

    [McpTool('steps', 'Logs a message and reports progress at each step, so the two arrive interleaved', 'readonly')]
    function Steps(
      [McpParam('steps', 'How many steps, from 1 to 1000')] ASteps: Integer;
      [McpParam('delay_ms', 'Milliseconds each step takes, up to 60000')] ADelay: Integer
    ): string;

    [McpTool('burst', 'Logs many info messages as fast as they can be sent: does the client keep up?', 'readonly')]
    function Burst(
      [McpParam('count', 'How many messages, up to 100000')] ACount: Integer
    ): string;

    [McpTool('shapes', 'Logs what is not a plain line: an object, an array, several lines, a very long line, no logger',
      'readonly')]
    function Shapes: string;

    [McpTool('stderr', 'Writes to the standard error of the server, which a client that started it can show', 'readonly')]
    function StdErr(
      [McpParam('text', 'What to write')] const AText: string
    ): string;
  end;

  TStockItem = record
    Code: string;
    Quantity: Integer;
    Price: Double;
    Available: Boolean;
  end;

  /// <summary>
  ///   One tool for each kind of content a result can hold.
  /// </summary>
  [McpScope('content')]
  TContentTools = class
  public
    [McpTool('text', 'Answers with a few lines of plain text', 'readonly')]
    function Text: string;

    [McpTool('unicode', 'Answers with accents, Greek, Chinese and an emoji: is the encoding right?', 'readonly')]
    function Unicode: string;

    [McpTool('image', 'Answers with a PNG: a color gradient in a white frame', 'readonly')]
    function Image(
      [McpParam('width', 'Pixels, from 1 to 2000')] AWidth: Integer;
      [McpParam('height', 'Pixels, from 1 to 2000')] AHeight: Integer
    ): TCallToolResult;

    [McpTool('audio', 'Answers with a WAV: one second of a 440 Hz tone', 'readonly')]
    function Audio: TCallToolResult;

    [McpTool('binary', 'Answers with an embedded resource of 1024 bytes that are no known format', 'readonly')]
    function Binary: TCallToolResult;

    [McpTool('link', 'Answers with a link to a resource of this server, not with its content', 'readonly')]
    function Link: TCallToolResult;

    [McpTool('mixed', 'Answers with a text, an image, an audio, a link and another text, in this order', 'readonly')]
    function Mixed: TContentList;

    [McpTool('empty', 'Succeeds with no content at all', 'readonly')]
    function Empty: TCallToolResult;

    [McpTool('large', 'Answers with a long text, in numbered lines', 'readonly')]
    function Large(
      [McpParam('kilobytes', 'The size of the text, up to 20000')] AKilobytes: Integer
    ): string;

    [McpTool('structured', 'Answers with an object, as structuredContent and as text', 'readonly,structured')]
    function Structured: TStockItem;

    [McpTool('structured_list', 'Answers with an array, as structuredContent and as text', 'readonly,structured')]
    function StructuredList: TArray<TStockItem>;
  end;

  /// <summary>
  ///   The ways a call can go wrong, which a client should tell apart.
  /// </summary>
  [McpScope('error')]
  TErrorTools = class
  public
    [McpTool('tool', 'The tool ran and failed: a result with isError, whose text is for the model to read', 'readonly')]
    function Tool: TCallToolResult;

    [McpTool('exception', 'The tool raised an exception: a result with isError, whose text is the message of the exception', 'readonly')]
    function Unexpected: string;

    [McpTool('exit', 'The server stops at once, without answering. You have to start it again', 'destructive')]
    function ExitServer: string;
  end;

  TColor = (Red, Green, Blue);

  TAddress = record
    Street: string;
    City: string;
    Zip: Integer;
  end;

  /// <summary>
  ///   The kinds of parameter a client has to offer an editor for. Every tool answers with the arguments as they came.
  /// </summary>
  [McpScope('params')]
  TParamTools = class
  private
    [Context] FParams: TCallToolRequestParams;
    function Echo: string;
  public
    [McpTool('none', 'Takes no parameters', 'readonly')]
    function None: string;

    [McpTool('all', 'One required parameter of each type, echoed back', 'readonly')]
    function All(
      [McpParam('text', 'Any text, several lines too')] const AText: string;
      [McpParam('count', 'A whole number')] ACount: Integer;
      [McpParam('price', 'A number with decimals')] APrice: Double;
      [McpParam('active', 'Yes or no')] AActive: Boolean;
      [McpParam('color', 'One of three')] AColor: TColor;
      [McpParam('tags', 'A list of texts')] const ATags: TArray<string>;
      [McpParam('address', 'An object')] const AAddress: TAddress
    ): string;

    [McpTool('optional', 'One required parameter; the others can be left out, and two have a default', 'readonly')]
    function Optional(
      [McpParam('name', 'The only one required')] const AName: string;
      [McpParam('language', 'Has a list and a default')] const ALanguage: string;
      [McpParam('limit', 'Has a range and a default')] ALimit: Integer;
      [McpParam('note', 'Has no default')] const ANote: string
    ): string;

    [McpTool('header', 'The region also travels as the HTTP header Mcp-Param-Region, which must agree with it', 'readonly')]
    function Header(
      [McpParam('region', 'Try a value with accents or spaces too', 'header=Region')] const ARegion: string
    ): string;

    /// <summary>
    ///   Replaces the inputSchema of params_optional. The one generated from a method asks for every parameter; this
    ///   one is written by hand to have the optional ones, the defaults and the limits other servers declare.
    /// </summary>
    class procedure WriteOptionalSchema(ATools: TMCPToolsConfig);
  end;

  /// <summary>
  ///   Changes in what the server offers, announced to the clients that listen (subscriptions/listen). The others see
  ///   them the next time they ask for the lists.
  /// </summary>
  [McpScope('change')]
  TChangeTools = class
  public const
    ExtraTool = 'change_extra';
  private
    class var FCounter: Integer;
  private
    [Context] FConfig: TMCPConfig;
  public
    [McpTool('tools', 'Adds the tool change_extra, or removes it when it is there: tools/list_changed')]
    function ChangeTools: string;

    [McpTool('counter', 'Adds one to the resource test://counter: resources/updated')]
    function ChangeCounter: string;

    class property Counter: Integer read FCounter;
  end;

  /// <summary>
  ///   The tool change_tools adds and removes.
  /// </summary>
  TExtraTools = class
  public
    function Extra: string;
  end;

  /// <summary>
  ///   Mistakes on purpose, for a client that checks what a server declares.
  /// </summary>
  [McpScope('sloppy')]
  TSloppyTools = class
  public
    [McpTool('tool', '', 'readonly,destructive')]
    function Tool(
      [McpParam('value', '')] const AValue: string
    ): string;

    [McpTool('output_mismatch', 'Its structuredContent breaks the outputSchema three times: a text for the number ' +
      'quantity, a price below the minimum, and no available', 'readonly')]
    function OutputMismatch: TCallToolResult;

    [McpTool('output_missing', 'Declares an outputSchema and succeeds without structuredContent', 'readonly')]
    function OutputMissing: TCallToolResult;

    [McpTool('output_remote_ref', 'Its outputSchema is a $ref to another document, which a client should not fetch: ' +
      'the result cannot be judged', 'readonly')]
    function OutputRemoteRef: TCallToolResult;

    [McpTool('output_unevaluated', 'Its outputSchema uses unevaluatedProperties, which few validators know. The ' +
      'result is right', 'readonly')]
    function OutputUnevaluated: TCallToolResult;

    [McpTool('output_error', 'Declares an outputSchema and fails: a result with isError needs no structuredContent, ' +
      'so there is nothing to report', 'readonly')]
    function OutputError: TCallToolResult;

    /// <summary>
    ///   Gives the output_* tools their outputSchema. The one generated from a method always agrees with its result.
    /// </summary>
    class procedure WriteOutputSchemas(ATools: TMCPToolsConfig);
  end;

implementation

uses
  System.Classes,
  System.JSON,
  System.Math,
  System.SyncObjs,
  {$IFDEF MSWINDOWS}
  Winapi.Windows,
  {$ENDIF}
  {$IFDEF POSIX}
  Posix.Unistd,
  {$ENDIF}

  MCPConnect.MCP.Response,

  TestServer.Features,
  TestServer.Samples;

const
  LOGGER_NAME = 'test';

var
  // change_tools looks and then acts, and two calls may do so at once
  ChangeLock: TCriticalSection;

{ TSlowTools }

function TSlowTools.Call(ASeconds: Integer): string;
begin
  ASeconds := EnsureRange(ASeconds, 0, 600);

  // WaitFor wakes as soon as the client cancels, and CheckCancelled then drops the request: nothing is answered
  FCancel.WaitFor(ASeconds * 1000);
  FCancel.CheckCancelled;

  Result := Format('Waited %d seconds', [ASeconds]);
end;

function TSlowTools.Progress(ASteps, ADelay: Integer): string;
var
  LStep: Integer;
begin
  ASteps := EnsureRange(ASteps, 1, 1000);
  ADelay := EnsureRange(ADelay, 0, 60000);

  for LStep := 1 to ASteps do
  begin
    FCancel.WaitFor(ADelay);
    FCancel.CheckCancelled;
    FProgress.Report(LStep, ASteps, Format('Step %d', [LStep]));
  end;

  Result := Format('%d steps done. Progress asked for: %s', [ASteps, BoolToStr(FProgress.Wanted, True)]);
end;

function TSlowTools.ProgressNoTotal(ASteps, ADelay: Integer): string;
var
  LStep: Integer;
begin
  ASteps := EnsureRange(ASteps, 1, 1000);
  ADelay := EnsureRange(ADelay, 0, 60000);

  for LStep := 1 to ASteps do
  begin
    FCancel.WaitFor(ADelay);
    FCancel.CheckCancelled;
    FProgress.Report(LStep);
  end;

  Result := Format('%d steps done. Progress asked for: %s', [ASteps, BoolToStr(FProgress.Wanted, True)]);
end;

function TSlowTools.Uncancellable(ASeconds: Integer): string;
begin
  ASeconds := EnsureRange(ASeconds, 0, 60);
  TThread.Sleep(ASeconds * 1000);
  Result := Format('Waited %d seconds, whatever the client said', [ASeconds]);
end;

{ TLogTools }

function TLogTools.Levels: string;
begin
  FLog.Log(TMCPLogLevel.Debug, 'This is debug, the least severe', LOGGER_NAME);
  FLog.Log(TMCPLogLevel.Info, 'This is info', LOGGER_NAME);
  FLog.Log(TMCPLogLevel.Notice, 'This is notice', LOGGER_NAME);
  FLog.Log(TMCPLogLevel.Warning, 'This is warning', LOGGER_NAME);
  FLog.Log(TMCPLogLevel.Error, 'This is error', LOGGER_NAME);
  FLog.Log(TMCPLogLevel.Critical, 'This is critical', LOGGER_NAME);
  FLog.Log(TMCPLogLevel.Alert, 'This is alert', LOGGER_NAME);
  FLog.Log(TMCPLogLevel.Emergency, 'This is emergency, the most severe', LOGGER_NAME);

  if FLog.Wanted then
    Result := 'Logged 8 messages: only those from the level you asked for up are sent'
  else
    Result := 'Logged 8 messages, none sent: the call asked for no log level';
end;

function TLogTools.Steps(ASteps, ADelay: Integer): string;
var
  LStep: Integer;
begin
  ASteps := EnsureRange(ASteps, 1, 1000);
  ADelay := EnsureRange(ADelay, 0, 60000);

  for LStep := 1 to ASteps do
  begin
    FCancel.WaitFor(ADelay);
    FCancel.CheckCancelled;

    // Every third one is a warning, so that the level makes a difference
    if LStep mod 3 = 0 then
      FLog.Log(TMCPLogLevel.Warning, Format('Step %d took longer', [LStep]), LOGGER_NAME)
    else
      FLog.Log(TMCPLogLevel.Info, Format('Step %d done', [LStep]), LOGGER_NAME);
    FProgress.Report(LStep, ASteps, Format('Step %d', [LStep]));
  end;

  Result := Format('%d steps done', [ASteps]);
end;

function TLogTools.Burst(ACount: Integer): string;
const
  // A request keeps 1000 messages waiting, and drops the oldest to make room for another
  MAX_WAITING = 500;
var
  LIndex: Integer;
begin
  ACount := EnsureRange(ACount, 0, 100000);
  for LIndex := 1 to ACount do
  begin
    // Whatever is missing on the other side has to be the client's fault, so nothing may be dropped here
    while FQueue.Count > MAX_WAITING do
      FCancel.WaitFor(1);
    FCancel.CheckCancelled;
    FLog.Log(TMCPLogLevel.Info, Format('Message %d of %d', [LIndex, ACount]), LOGGER_NAME);
  end;
  Result := Format('Logged %d messages', [ACount]);
end;

function TLogTools.Shapes: string;
begin
  // Log takes the JSON over
  FLog.Log(TMCPLogLevel.Info,
    TJSONObject.Create.AddPair('event', 'saved').AddPair('rows', TJSONNumber.Create(12)), LOGGER_NAME);
  FLog.Log(TMCPLogLevel.Info, TJSONArray.Create('one', 'two'), LOGGER_NAME);
  FLog.Log(TMCPLogLevel.Info, 'The first line'#10'The second line', LOGGER_NAME);
  FLog.Log(TMCPLogLevel.Info, 'Long: ' + StringOfChar('x', 5000), LOGGER_NAME);
  FLog.Log(TMCPLogLevel.Info, 'A message without a logger');
  Result := 'Logged 5 messages, info';
end;

function TLogTools.StdErr(const AText: string): string;
begin
  Writeln(ErrOutput, AText);
  Flush(ErrOutput);
  Result := 'Written to the standard error';
end;

{ TContentTools }

function TContentTools.Text: string;
begin
  Result := 'The first line'#10'The second line, after a line feed'#10#10'The last one, after an empty line';
end;

function TContentTools.Unicode: string;
begin
  // Code points and not literals: the compiler reads this file as ANSI
  Result :=
    'Accents: caff' + #$00E8 + ', ma' + #$00F1 + 'ana'#10 +
    'Greek: ' + #$03B1#$03B2#$03B3 + #10 +
    'Chinese: ' + #$4F60#$597D + #10 +
    'Emoji: ' + #$D83D#$DE80;
end;

function TContentTools.Image(AWidth, AHeight: Integer): TCallToolResult;
begin
  Result := TCallToolReply.Image('image/png',
    TSamples.Png(EnsureRange(AWidth, 1, 2000), EnsureRange(AHeight, 1, 2000)));
end;

function TContentTools.Audio: TCallToolResult;
begin
  Result := TCallToolReply.Audio('audio/wav', TSamples.Wav(440, 1000));
end;

function TContentTools.Binary: TCallToolResult;
begin
  Result := TCallToolReply.Blob('application/octet-stream', TSamples.Binary(1024));
end;

function TContentTools.Link: TCallToolResult;
begin
  Result := TCallToolReply.Link('text/markdown', RES_TEXT, 'The text resource of this server');
end;

function TContentTools.Mixed: TContentList;
var
  LStream: TBytesStream;
begin
  Result := TContentList.Create;
  try
    Result.AddText('The first of five contents');

    LStream := TBytesStream.Create(TSamples.Png(160, 100));
    try
      Result.AddImage('image/png', LStream);
    finally
      LStream.Free;
    end;

    LStream := TBytesStream.Create(TSamples.Wav(880, 300));
    try
      Result.AddAudio('audio/wav', LStream);
    finally
      LStream.Free;
    end;

    Result.AddLink('application/json', RES_JSON, 'The JSON resource of this server');
    Result.AddText('The last of five contents');
  except
    Result.Free;
    raise;
  end;
end;

function TContentTools.Empty: TCallToolResult;
begin
  Result := TCallToolReply.Empty;
end;

function TContentTools.Large(AKilobytes: Integer): string;
const
  // With its line feed, a line is 64 characters
  LINE_LENGTH = 63;
var
  LBuilder: TStringBuilder;
  LLine: Integer;
begin
  LBuilder := TStringBuilder.Create;
  try
    for LLine := 1 to EnsureRange(AKilobytes, 1, 20000) * 1024 div (LINE_LENGTH + 1) do
      LBuilder.Append(Format('Line %.7d ', [LLine]).PadRight(LINE_LENGTH, '.')).Append(#10);
    Result := LBuilder.ToString;
  finally
    LBuilder.Free;
  end;
end;

function TContentTools.Structured: TStockItem;
begin
  Result.Code := 'A-100';
  Result.Quantity := 12;
  Result.Price := 9.95;
  Result.Available := True;
end;

function TContentTools.StructuredList: TArray<TStockItem>;
begin
  SetLength(Result, 2);
  Result[0] := Structured;
  Result[1].Code := 'B-200';
  Result[1].Quantity := 0;
  Result[1].Price := 120;
  Result[1].Available := False;
end;

{ TErrorTools }

function TErrorTools.Tool: TCallToolResult;
begin
  Result := TCallToolReply.Fail('The tool failed on purpose: this text is part of the result');
end;

function TErrorTools.Unexpected: string;
begin
  raise EInvalidOpException.Create('Raised on purpose');
end;

function TErrorTools.ExitServer: string;
begin
  // As a crash would: no shutdown, no goodbye
  {$IFDEF MSWINDOWS}
  TerminateProcess(GetCurrentProcess, 3);
  {$ENDIF}
  {$IFDEF POSIX}
  _exit(3);
  {$ENDIF}
end;

{ TParamTools }

function TParamTools.Echo: string;
begin
  if Assigned(FParams.Arguments) then
    Result := FParams.Arguments.Format
  else
    Result := 'No arguments';
end;

function TParamTools.None: string;
begin
  Result := Echo;
end;

function TParamTools.All(const AText: string; ACount: Integer; APrice: Double; AActive: Boolean; AColor: TColor;
  const ATags: TArray<string>; const AAddress: TAddress): string;
begin
  Result := Echo;
end;

function TParamTools.Optional(const AName, ALanguage: string; ALimit: Integer; const ANote: string): string;
begin
  Result := Echo;
end;

function TParamTools.Header(const ARegion: string): string;
begin
  Result := Echo;
end;

class procedure TParamTools.WriteOptionalSchema(ATools: TMCPToolsConfig);
const
  SCHEMA =
    '{"type":"object","properties":{' +
    '"name":{"type":"string","description":"The only one required"},' +
    '"language":{"type":"string","description":"Has a list and a default","enum":["en","it","de"],"default":"en"},' +
    '"limit":{"type":"integer","description":"Has a range and a default","minimum":1,"maximum":100,"default":10},' +
    '"note":{"type":"string","description":"Has no default"}},' +
    '"required":["name"]}';
begin
  ATools.Registry['params_optional'].ExchangeInputSchema(TJSONObject.ParseJSONValue(SCHEMA) as TJSONObject);
end;

{ TChangeTools }

function TChangeTools.ChangeTools: string;
begin
  // Registering and unregistering publish the notification themselves
  ChangeLock.Enter;
  try
    if FConfig.Tools.Registry.ContainsKey(ExtraTool) then
    begin
      FConfig.Tools.UnregisterTool(ExtraTool);
      Result := ExtraTool + ' removed';
    end
    else
    begin
      FConfig.Tools.RegisterTool(TExtraTools, 'Extra', ExtraTool, 'Added while the server runs', 'readonly').EndTool;
      Result := ExtraTool + ' added';
    end;
  finally
    ChangeLock.Leave;
  end;
end;

function TChangeTools.ChangeCounter: string;
begin
  Result := Format('%s is now %d', [RES_COUNTER, TInterlocked.Increment(FCounter)]);
  FConfig.Subscriptions.ResourceUpdated(RES_COUNTER);
end;

{ TExtraTools }

function TExtraTools.Extra: string;
begin
  Result := 'The tool that was not there';
end;

{ TSloppyTools }

function TSloppyTools.Tool(const AValue: string): string;
begin
  Result := 'Nothing wrong with the answer, only with the definition';
end;

function StructuredReply(const AJson: string): TCallToolResult;
begin
  // The same JSON as text too, as the specification recommends
  Result := TCallToolReply.Structured(TJSONObject.ParseJSONValue(AJson), AJson);
end;

function TSloppyTools.OutputMismatch: TCallToolResult;
begin
  Result := StructuredReply('{"code":"A-100","quantity":"twelve","price":-5}');
end;

function TSloppyTools.OutputMissing: TCallToolResult;
begin
  Result := TCallToolReply.Text('Only this text: the structuredContent the outputSchema promises is not there');
end;

function TSloppyTools.OutputRemoteRef: TCallToolResult;
begin
  Result := StructuredReply('{"code":"A-100","quantity":12,"price":9.95,"available":true}');
end;

function TSloppyTools.OutputUnevaluated: TCallToolResult;
begin
  Result := StructuredReply('{"code":"A-100","quantity":12,"price":9.95,"available":true}');
end;

function TSloppyTools.OutputError: TCallToolResult;
begin
  Result := TCallToolReply.Fail('The tool failed on purpose, so it has no structuredContent');
end;

class procedure TSloppyTools.WriteOutputSchemas(ATools: TMCPToolsConfig);
const
  ITEM =
    '"type":"object","properties":{' +
    '"code":{"type":"string"},' +
    '"quantity":{"type":"integer","minimum":0},' +
    '"price":{"type":"number","minimum":0},' +
    '"available":{"type":"boolean"}},' +
    '"required":["code","quantity","price","available"]';

  procedure Write(const AName, ASchema: string);
  begin
    ATools.Registry[AName].ExchangeOutputSchema(TJSONObject.ParseJSONValue(ASchema) as TJSONObject);
  end;

begin
  Write('sloppy_output_mismatch', '{' + ITEM + '}');
  Write('sloppy_output_missing', '{' + ITEM + '}');
  Write('sloppy_output_remote_ref', '{"$ref":"https://example.com/schemas/stock-item.json"}');
  Write('sloppy_output_unevaluated', '{' + ITEM + ',"unevaluatedProperties":false}');
  Write('sloppy_output_error', '{' + ITEM + '}');
end;

initialization
  ChangeLock := TCriticalSection.Create;

finalization
  ChangeLock.Free;

end.
