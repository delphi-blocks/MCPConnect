unit TestServer.Features;

{$SCOPEDENUMS ON}

interface

uses
  JRPC.Classes,

  MCPConnect.MCP.Attributes,
  MCPConnect.MCP.Types.Completion,
  MCPConnect.MCP.Types.Notifications,
  MCPConnect.MCP.Types.Prompts,
  MCPConnect.MCP.Types.Resources;

const
  RES_TEXT = 'test://text';
  RES_JSON = 'test://json';
  RES_IMAGE = 'test://image';
  RES_BINARY = 'test://binary';
  RES_SEVERAL = 'test://several';
  RES_EMPTY = 'test://empty';
  RES_COUNTER = 'test://counter';
  RES_SLOW = 'test://slow';
  RES_ERROR = 'test://error';
  TPL_GREETING = 'test://greeting/{language}/{name}';
  TPL_PICTURE = 'test://picture/{width}/{height}';

type
  /// <summary>
  ///   A resource for each way a client may have to show one, and the templates with their completions.
  /// </summary>
  TTestResources = class
  private
    [Context] FCancel: TMCPCancellation;
  public
    [McpResource('text', RES_TEXT, 'text/markdown', 'A short Markdown text')]
    function Text: string;

    [McpResource('json', RES_JSON, 'application/json', 'A JSON object')]
    function JSON: string;

    [McpResource('image', RES_IMAGE, 'image/png', 'A PNG of 320 by 200 pixels')]
    function Image: TReadResourceResult;

    [McpResource('binary', RES_BINARY, 'application/octet-stream', '4096 bytes that are no known format')]
    function Binary: TReadResourceResult;

    [McpResource('several', RES_SEVERAL, 'text/plain', 'Three contents in one resource: two texts and an image')]
    function Several: TReadResourceResult;

    [McpResource('empty', RES_EMPTY, 'text/plain', 'A text with nothing in it')]
    function Empty: string;

    [McpResource('counter', RES_COUNTER, 'text/plain', 'A number that the tool change_counter moves')]
    function Counter: string;

    [McpResource('slow', RES_SLOW, 'text/plain', 'Takes five seconds to read, and can be cancelled')]
    function Slow: string;

    [McpResource('error', RES_ERROR, 'text/plain', 'Cannot be read: the server fails')]
    function Error: string;

    [McpTemplate('greeting', TPL_GREETING, 'text/plain', 'A greeting in a language: en, it, de, fr or es')]
    function Greeting(
      [McpParam('language', 'The language code')] const ALanguage: string;
      [McpParam('name', 'Who to greet')] const AName: string
    ): string;

    [McpTemplate('picture', TPL_PICTURE, 'image/png', 'A PNG of the size you ask for, up to 2000 by 2000')]
    function Picture(
      [McpParam('width', 'Pixels')] const AWidth: string;
      [McpParam('height', 'Pixels')] const AHeight: string
    ): TReadResourceResult;

    [McpCompleteTemplate(TPL_GREETING, 'language')]
    function CompleteLanguage(const AValue: string): TArray<string>;
  end;

  /// <summary>
  ///   Prompts, and the three kinds of completion of their arguments.
  /// </summary>
  TTestPrompts = class
  public
    [McpPrompt('simple', 'Simple', 'One message, no arguments')]
    function Simple: string;

    [McpPrompt('arguments', 'Arguments', 'A required argument and an optional one, both with completion')]
    function Arguments(
      [McpArgument('language', 'A programming language', 'required')] const ALanguage: string;
      [McpArgument('library', 'A library: what is offered depends on the language')] const ALibrary: string
    ): string;

    [McpPrompt('conversation', 'Conversation', 'Messages of both roles, one of them an image')]
    function Conversation: TPromptMessages;

    [McpPrompt('many_values', 'Many values', 'An argument with 250 values to complete: more than an answer can hold')]
    function ManyValues(
      [McpArgument('item', 'From item-001 to item-250', 'required')] const AItem: string
    ): string;

    [McpPrompt('error', 'Error', 'Cannot be expanded: the server fails')]
    function Error: string;

    [McpComplete('arguments', 'language')]
    function CompleteLanguage(const AValue: string): TArray<string>;

    [McpComplete('arguments', 'library')]
    function CompleteLibrary(const AValue: string; AContext: TMCPCompletionContext): TArray<string>;

    [McpComplete('many_values', 'item')]
    function CompleteItem(const AValue: string): TArray<string>;
  end;

implementation

uses
  System.Math,
  System.NetEncoding,
  System.StrUtils,
  System.SysUtils,

  JRPC.Core,

  MCPConnect.MCP.Types.Base,

  TestServer.Samples,
  TestServer.Tools;

/// <summary>
///   The values that start with what was typed so far, in any case.
/// </summary>
function Matching(const AValue: string; const AValues: TArray<string>): TArray<string>;
var
  LValue: string;
begin
  Result := nil;
  for LValue in AValues do
    if LValue.StartsWith(AValue, True) then
      Result := Result + [LValue];
end;

function Base64(const ABytes: TBytes): string;
begin
  Result := TNetEncoding.Base64String.EncodeBytesToString(ABytes);
end;

{ TTestResources }

function TTestResources.Text: string;
begin
  Result := '# Test'#10#10'A *short* text, with:'#10#10'- a list'#10'- of two items'#10;
end;

function TTestResources.JSON: string;
begin
  Result := '{"name":"test","values":[1,2.5,null,true],"nested":{"empty":{}}}';
end;

function TTestResources.Image: TReadResourceResult;
begin
  Result := TReadResourceResult.Create;
  Result.AddBase64Content(RES_IMAGE, 'image/png', Base64(TSamples.Png(320, 200)));
end;

function TTestResources.Binary: TReadResourceResult;
begin
  Result := TReadResourceResult.Create;
  Result.AddBase64Content(RES_BINARY, 'application/octet-stream', Base64(TSamples.Binary(4096)));
end;

function TTestResources.Several: TReadResourceResult;
begin
  Result := TReadResourceResult.Create;
  Result.AddTextContent(RES_SEVERAL + '/one', 'text/plain', 'The first text');
  Result.AddTextContent(RES_SEVERAL + '/two', 'text/plain', 'The second text');
  Result.AddBase64Content(RES_SEVERAL + '/three', 'image/png', Base64(TSamples.Png(64, 64)));
end;

function TTestResources.Empty: string;
begin
  Result := '';
end;

function TTestResources.Counter: string;
begin
  Result := TChangeTools.Counter.ToString;
end;

function TTestResources.Slow: string;
begin
  FCancel.WaitFor(5000);
  FCancel.CheckCancelled;
  Result := 'Read after five seconds';
end;

function TTestResources.Error: string;
begin
  raise EInvalidOpException.Create('This message is in the log of the server, not in the answer');
end;

function TTestResources.Greeting(const ALanguage, AName: string): string;
const
  LANGUAGES: array [0 .. 4] of string = ('en', 'it', 'de', 'fr', 'es');
  WORDS: array [0 .. 4] of string = ('Hello', 'Ciao', 'Hallo', 'Bonjour', 'Hola');
var
  LIndex: Integer;
begin
  LIndex := IndexText(ALanguage, LANGUAGES);
  if LIndex < 0 then
    raise EJRPCInvalidParamsError.CreateFmt('Unknown language "%s"', [ALanguage]);
  Result := Format('%s, %s!', [WORDS[LIndex], AName]);
end;

function TTestResources.Picture(const AWidth, AHeight: string): TReadResourceResult;
var
  LHeight: Integer;
  LWidth: Integer;
begin
  if not TryStrToInt(AWidth, LWidth) or not TryStrToInt(AHeight, LHeight) or
     not InRange(LWidth, 1, 2000) or not InRange(LHeight, 1, 2000) then
    raise EJRPCInvalidParamsError.CreateFmt('"%s" by "%s" is not a size from 1 to 2000', [AWidth, AHeight]);

  Result := TReadResourceResult.Create;
  Result.AddBase64Content(Format('test://picture/%d/%d', [LWidth, LHeight]), 'image/png',
    Base64(TSamples.Png(LWidth, LHeight)));
end;

function TTestResources.CompleteLanguage(const AValue: string): TArray<string>;
begin
  Result := Matching(AValue, ['en', 'it', 'de', 'fr', 'es']);
end;

{ TTestPrompts }

function TTestPrompts.Simple: string;
begin
  Result := 'Say hello.';
end;

function TTestPrompts.Arguments(const ALanguage, ALibrary: string): string;
begin
  Result := Format('Explain the %s language', [ALanguage]);
  if not ALibrary.IsEmpty then
    Result := Result + Format(' and its %s library', [ALibrary]);
  Result := Result + '.';
end;

function TTestPrompts.Conversation: TPromptMessages;
begin
  Result := TPromptMessages.Create;
  try
    Result.AddText(TRole.User, 'What is in this picture?');
    Result.AddImage(TRole.User, 'image/png', Base64(TSamples.Png(160, 100)));
    Result.AddText(TRole.Assistant, 'A color gradient in a white frame.');
    Result.AddText(TRole.User, 'Which colors?');
  except
    Result.Free;
    raise;
  end;
end;

function TTestPrompts.ManyValues(const AItem: string): string;
begin
  Result := Format('Tell me about %s.', [AItem]);
end;

function TTestPrompts.Error: string;
begin
  raise EInvalidOpException.Create('This message is in the log of the server, not in the answer');
end;

function TTestPrompts.CompleteLanguage(const AValue: string): TArray<string>;
begin
  Result := Matching(AValue, ['Delphi', 'Python', 'JavaScript', 'Java', 'C++', 'C#']);
end;

function TTestPrompts.CompleteLibrary(const AValue: string; AContext: TMCPCompletionContext): TArray<string>;
var
  LLanguage: string;
begin
  // The context carries the arguments already filled in; a client that sends none gets nothing here
  LLanguage := '';
  if Assigned(AContext) then
    LLanguage := AContext.ArgumentValue('language');

  if SameText(LLanguage, 'Delphi') then
    Result := Matching(AValue, ['MCPConnect', 'Neon', 'Logify', 'WalKey'])
  else if SameText(LLanguage, 'Python') then
    Result := Matching(AValue, ['numpy', 'pandas', 'requests'])
  else
    Result := nil;
end;

function TTestPrompts.CompleteItem(const AValue: string): TArray<string>;
var
  LIndex: Integer;
  LItems: TArray<string>;
begin
  SetLength(LItems, 250);
  for LIndex := 0 to High(LItems) do
    LItems[LIndex] := Format('item-%.3d', [LIndex + 1]);
  Result := Matching(AValue, LItems);
end;

end.
