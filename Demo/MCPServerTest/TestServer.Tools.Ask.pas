unit TestServer.Tools.Ask;

{$SCOPEDENUMS ON}

interface

uses
  Neon.Core.Persistence.JSON.Schema,

  JRPC.Classes,

  MCPConnect.MCP.Attributes,
  MCPConnect.MCP.Response,
  MCPConnect.MCP.Types.Tools;

type
  TFruit = (Apple, Banana, Cherry, Orange);
  TFruits = set of TFruit;

  /// <summary>
  ///   What ask_form asks for: a field of each type a form can have.
  /// </summary>
  TPersonForm = record
    [JsonSchema('title=Name, description=At least two characters, required, minLength=2, maxLength=40')]
    Name: string;

    [JsonSchema('title=Age, description=From 0 to 130, required, minimum=0, maximum=130')]
    Age: Integer;

    [JsonSchema('title=Height, description=In meters')]
    Height: Double;

    [JsonSchema('title=Newsletter, description=Yes or no')]
    Newsletter: Boolean;

    [JsonSchema('title=Favorite fruit')]
    Fruit: TFruit;
  end;

  /// <summary>
  ///   Tools that need something from the client before they can answer (MRTR). A client that has not declared the
  ///   capability is refused with error -32021.
  /// </summary>
  /// <remarks>
  ///   Each tool runs from the start at every round: with no answer yet it asks, with one it says what it got.
  /// </remarks>
  [McpScope('ask')]
  TAskTools = class
  private
    [Context] FParams: TCallToolRequestParams;

    /// <summary>
    ///   How the user answered AKey, for a tool to report a refusal; empty when it was accepted.
    /// </summary>
    function Refusal(const AKey: string): string;
  public
    [McpTool('confirm', 'Asks the user yes or no', 'readonly')]
    function Confirm: TMCPResponse<string>;

    [McpTool('form', 'Asks the user to fill in a form with a field of each type, two of them required', 'readonly')]
    function Form: TMCPResponse<string>;

    [McpTool('choice', 'Asks two questions at once: one fruit, and any number of them', 'readonly')]
    function Choice: TMCPResponse<string>;

    [McpTool('steps', 'Asks twice, one question after the other: the second depends on the first answer', 'readonly')]
    function Steps: TMCPResponse<string>;

    [McpTool('url', 'Asks the user to open a page in the browser (example.com)', 'readonly')]
    function Url: TMCPResponse<string>;

    [McpTool('model', 'Asks the client to have its model write a sentence (sampling)', 'readonly')]
    function Model: TMCPResponse<string>;

    [McpTool('roots', 'Asks the client which folders it works in, and lists them', 'readonly')]
    function Roots: TMCPResponse<string>;
  end;

implementation

uses
  System.Classes,
  System.SysUtils,
  System.TypInfo,

  MCPConnect.MCP.Types.Base,
  MCPConnect.MCP.Types.Mrtr;

type
  /// <summary>
  ///   What ask_steps has to remember between a round and the next: the server keeps nothing itself.
  /// </summary>
  TStepsState = record
    Name: string;
  end;

{ TAskTools }

function TAskTools.Refusal(const AKey: string): string;
begin
  case FParams.InputResponses.Outcome(AKey) of
    TElicitationOutcome.Declined:  Result := 'The user declined';
    TElicitationOutcome.Cancelled: Result := 'The user closed the question without answering';
  else
    Result := '';
  end;
end;

function TAskTools.Confirm: TMCPResponse<string>;
begin
  if FParams.InputResponses.Outcome('confirm') = TElicitationOutcome.Absent then
    Exit(TMCPResponse<string>.Needs(TMCPInput.New.Confirm('confirm', 'Is this question easy to answer?')));

  if not Refusal('confirm').IsEmpty then
    Exit(TMCPResponse<string>.Value(Refusal('confirm')));

  if FParams.InputResponses.Confirmed('confirm') then
    Result := TMCPResponse<string>.Value('The user said yes')
  else
    Result := TMCPResponse<string>.Value('The user said no');
end;

function TAskTools.Form: TMCPResponse<string>;
var
  LForm: TPersonForm;
begin
  if FParams.InputResponses.Outcome('person') = TElicitationOutcome.Absent then
    Exit(TMCPResponse<string>.Needs(TMCPInput.New.Ask<TPersonForm>('person', 'Tell us about yourself')));

  if not Refusal('person').IsEmpty then
    Exit(TMCPResponse<string>.Value(Refusal('person')));

  LForm := FParams.InputResponses.StructAs<TPersonForm>('person');
  Result := TMCPResponse<string>.Value(Format('Name: %s'#10'Age: %d'#10'Height: %s'#10'Newsletter: %s'#10'Fruit: %s',
    [LForm.Name, LForm.Age, FloatToStr(LForm.Height, TFormatSettings.Invariant), BoolToStr(LForm.Newsletter, True),
     GetEnumName(TypeInfo(TFruit), Ord(LForm.Fruit))]));
end;

function TAskTools.Choice: TMCPResponse<string>;
var
  LFruit: TFruit;
  LFruits: TFruits;
begin
  if FParams.InputResponses.Outcome('one') = TElicitationOutcome.Absent then
    Exit(TMCPResponse<string>.Needs(
      TMCPInput.New
        .AskChoice<TFruit>('one', 'Which fruit do you like best?', 'fruit', 'Fruit')
        .AskMultiChoice<TFruits>('many', 'Which ones would you eat?', 'fruits', 'Fruits')));

  if not Refusal('one').IsEmpty then
    Exit(TMCPResponse<string>.Value('First question: ' + Refusal('one')));
  if not Refusal('many').IsEmpty then
    Exit(TMCPResponse<string>.Value('Second question: ' + Refusal('many')));

  LFruit := FParams.InputResponses.FieldAs<TFruit>('one', 'fruit');
  LFruits := FParams.InputResponses.FieldAs<TFruits>('many', 'fruits');
  Result := TMCPResponse<string>.Value(Format('Best: %s'#10'Would eat: %s',
    [GetEnumName(TypeInfo(TFruit), Ord(LFruit)), SetToString(PTypeInfo(TypeInfo(TFruits)), @LFruits, True)]));
end;

function TAskTools.Steps: TMCPResponse<string>;
var
  LState: TStepsState;
begin
  // The second answer: the state says whose it is
  if FParams.TryStateAsStruct<TStepsState>(LState) then
  begin
    if not Refusal('color').IsEmpty then
      Exit(TMCPResponse<string>.Value('Second question: ' + Refusal('color')));
    Exit(TMCPResponse<string>.Value(
      Format('%s likes %s', [LState.Name, FParams.InputResponses.FieldAsString('color', 'color')])));
  end;

  if FParams.InputResponses.Outcome('name') = TElicitationOutcome.Absent then
    Exit(TMCPResponse<string>.Needs(TMCPInput.New.AskText('name', 'What is your name?', 'name', 'Name')));

  if not Refusal('name').IsEmpty then
    Exit(TMCPResponse<string>.Value('First question: ' + Refusal('name')));

  LState.Name := FParams.InputResponses.FieldAsString('name', 'name');
  Result := TMCPResponse<string>.Needs(
    TMCPInput.New(TMCPRequestState.EncodeStruct<TStepsState>(LState))
      .AskText('color', Format('Which color do you like, %s?', [LState.Name]), 'color', 'Color'));
end;

function TAskTools.Url: TMCPResponse<string>;
begin
  if FParams.InputResponses.Outcome('page') = TElicitationOutcome.Absent then
    Exit(TMCPResponse<string>.Needs(
      TMCPInput.New.ElicitUrl('page', 'Open this page, then come back', 'https://example.com/')));

  if not Refusal('page').IsEmpty then
    Exit(TMCPResponse<string>.Value(Refusal('page')));

  Result := TMCPResponse<string>.Value('The user agreed to open the page');
end;

function TAskTools.Model: TMCPResponse<string>;
var
  LMessage: TSamplingMessage;
  LParams: TCreateMessageRequestParams;
  LReply: TCreateMessageResult;
begin
  LReply := FParams.InputResponses.SamplingFor('sentence');
  if LReply = nil then
  begin
    LParams := TCreateMessageRequestParams.Create;
    try
      LParams.SystemPrompt := 'Answer with one sentence and nothing else.';
      LParams.MaxTokens := 100;
      LMessage := TSamplingMessage.Create;
      LParams.Messages.Add(LMessage);
      LMessage.Role := TRole.User;
      LMessage.AddText('Write a sentence about the sea.');
    except
      LParams.Free;
      raise;
    end;
    Exit(TMCPResponse<string>.Needs(TMCPInput.New.Sample('sentence', LParams)));
  end;

  if (LReply.ContentCount = 0) or (LReply.ContentTypeAt(0) <> MCP_CONTENT_TEXT) then
    Exit(TMCPResponse<string>.Ready(TCallToolReply.Fail('The client answered without a text')));

  Result := TMCPResponse<string>.Value(Format('%s wrote: %s', [LReply.Model, LReply.AsText(0).Text]));
end;

function TAskTools.Roots: TMCPResponse<string>;
var
  LLines: TStringList;
  LRoot: TRoot;
  LRoots: TListRootsResult;
begin
  LRoots := FParams.InputResponses.RootsFor('roots');
  if LRoots = nil then
    Exit(TMCPResponse<string>.Needs(TMCPInput.New.Roots('roots')));

  LLines := TStringList.Create;
  try
    LLines.LineBreak := #10;
    LLines.Add(Format('%d roots', [LRoots.Roots.Count]));
    for LRoot in LRoots.Roots do
      LLines.Add(LRoot.Uri);
    Result := TMCPResponse<string>.Value(LLines.Text.TrimRight);
  finally
    LLines.Free;
  end;
end;

end.
