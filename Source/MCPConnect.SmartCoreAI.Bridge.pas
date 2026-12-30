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
///   The tools of a MCP server as function tools of a SmartCore AI agent, and its resources and prompts as messages. The
///   application calls the server: the provider of the model only sees the definitions of the tools and their results.
/// </summary>
/// <remarks>
///   It needs SmartCore AI, so Delphi 13, and is in a package of its own: MCPConnectSmartCoreAI. It uses only the public
///   interface of SmartCore AI 1.1.
/// </remarks>
unit MCPConnect.SmartCoreAI.Bridge;

interface

{$I MCPConnect.inc}

uses
  System.SysUtils, System.Classes, System.SyncObjs, System.JSON, System.Generics.Collections,

  SmartCoreAI.Comp,

  MCPConnect.Client,
  MCPConnect.Client.ModelMessages,
  MCPConnect.Client.ModelTools,
  MCPConnect.MCP.Types.Resources,
  MCPConnect.MCP.Types.Tool,
  MCPConnect.MCP.Types.Tools;

type
  /// <summary>
  ///   The tools cannot be added to the agent.
  /// </summary>
  EMCPToolBridgeError = class(Exception);

  /// <summary>
  ///   A tool that answered with isError. The message is what it said, for the model.
  /// </summary>
  EMCPToolError = class(Exception);

  /// <summary>
  ///   Puts the tools of a server among those of an agent, and maps their results. It makes no call: it is for an application
  ///   that has a connection, and a way to call, of its own. The others want TMCPToolBridge.
  /// </summary>
  TMCPAgentTools = class
  private
    FTools: TDictionary<TAICustomTool, TMCPTool>;
  public
    constructor Create;
    destructor Destroy; override;

    /// <summary>
    ///   Adds to ATools a function tool for each of AModelTools. Every name is checked before any is added.
    /// </summary>
    /// <param name="AModelTools">
    ///   Not used after this, but the TMCPTool objects in it have to live until Remove.
    /// </param>
    /// <param name="AOnExecute">
    ///   Makes the call, in the thread of the agent. FindTool gives the tool to call from AContext.Tool.
    /// </param>
    /// <exception cref="EMCPToolBridgeError">
    ///   ATools has a tool with one of the names, whatever the case. Nothing has been added.
    /// </exception>
    procedure Add(AModelTools: TMCPModelTools; ATools: TAITools; const AOnExecute: TAIToolContextEvent);

    /// <summary>
    ///   Removes from ATools the tools added here, and only them. Never while the agent is running.
    /// </summary>
    procedure Remove(ATools: TAITools);

    /// <summary>
    ///   The MCP tool behind ATool; nil when it was not added here.
    /// </summary>
    function FindTool(ATool: TAICustomTool): TMCPTool;

    /// <summary>
    ///   Whether ATool is still behind a tool of an agent.
    /// </summary>
    function IsUsed(ATool: TMCPTool): Boolean;

    /// <summary>
    ///   To call from OnConfigure of the agent. SmartCore AI marks every function tool as strict, and the strict mode of the
    ///   providers refuses most of the schemas of MCP, for example those with an optional parameter: the tools added here are
    ///   sent as not strict. The other tools of the agent do not change.
    /// </summary>
    procedure ConfigureContext(AContext: TAIAgentContext);

    /// <summary>
    ///   Gives the model what a tool answered. With a structuredContent the texts are left out, because they say the same.
    /// </summary>
    /// <param name="ATakesImages">
    ///   Whether the provider takes an image in the result of a tool. An image it does not take, and any other binary content,
    ///   becomes a text that says what it was: a driver may refuse the whole message for one of them.
    /// </param>
    class procedure MapContents(AResult: TCallToolResult; ATakesImages: Boolean; AOutput: TAIToolResult); static;
  end;

  /// <summary>
  ///   Turns that cannot be given to an agent.
  /// </summary>
  EMCPAgentMessagesError = class(Exception);

  /// <summary>
  ///   Gives an agent the resources and the prompts that the application, or its user, has chosen.
  /// </summary>
  TMCPAgentMessages = class
  public
    /// <summary>
    ///   Puts ATurns in AAgent, for the next Execute: the last turn in its Inputs, in the place of what is there, and the others
    ///   at the end of its session. Then call Execute with an empty prompt, because a prompt goes before the Inputs.
    /// </summary>
    /// <param name="AAgent">
    ///   Not running. Its Inputs are sent again by every Execute, so clear them after the first one. If that fails, delete from
    ///   the session what was added.
    /// </param>
    /// <param name="ATurns">
    ///   Those of TMCPModelMessages.Conversation, with the text of the user in them.
    /// </param>
    /// <exception cref="EMCPAgentMessagesError">
    ///   There are no turns, or the last one is of the model, as with a prompt that ends so and no text of the user. Nothing has
    ///   been added.
    /// </exception>
    class procedure Add(AAgent: TAICustomAgent; const ATurns: TArray<TMCPModelTurn>); static;
  end;

  /// <summary>
  ///   Gives the tools of one MCP server to one or more agents, and calls the server when the model asks for one. For several
  ///   servers use a bridge each, with different prefixes.
  /// </summary>
  /// <remarks>
  ///   To ask the user before a call, use OnToolCall of the agent: when the handler writes in AContext.Output, that is the answer
  ///   for the model and the server is not called.
  /// </remarks>
  TMCPToolBridge = class(TComponent)
  private type
    /// <summary>
    ///   Repeats a cancel until it is freed.
    /// </summary>
    TCanceller = class(TThread)
    private const
      INTERVAL = 100;
    private
      FClient: TMCPClient;
      FStop: TEvent;
    protected
      procedure Execute; override;
      procedure TerminatedSet; override;
    public
      constructor Create(AClient: TMCPClient);
      destructor Destroy; override;
    end;
  private
    FClient: TMCPClient;
    FCallLock: TCriticalSection;
    FAgentTools: TMCPAgentTools;
    // One for each AddTools, as long as an agent has a tool of it
    FLists: TObjectList<TMCPTools>;
    FPrefix: string;
    FTakesImages: Boolean;
    FResourceTools: Boolean;
    FMaxResourceText: Integer;

    /// <summary>
    ///   Runs ACall, which asks something to the server, one at a time and until the agent is cancelled.
    /// </summary>
    procedure CallServer(AContext: TAIToolContext; const ACall: TProc);

    /// <summary>
    ///   Adds the two tools of ResourceTools to AList, which owns them, and to AModelTools.
    /// </summary>
    procedure AddResourceTools(AList: TMCPTools; AModelTools: TMCPModelTools; const APrefix: string);

    /// <summary>
    ///   What the server has, as JSON.
    /// </summary>
    function ResourceList(AResources: TMCPResources; ATemplates: TMCPTemplates): TJSONObject;

    procedure ListResources(AContext: TAIToolContext);
    procedure ReadResource(AContext: TAIToolContext);
    procedure CallTool(AContext: TAIToolContext);
    procedure ExecuteTool(Sender: TObject; AContext: TAIToolContext);
  private const
    /// <summary>
    ///   In characters.
    /// </summary>
    MAX_RESOURCE_LIST = 50000;
  public const
    /// <summary>
    ///   The names of the two tools of ResourceTools, before the prefix.
    /// </summary>
    LIST_RESOURCES = 'list_resources';
    READ_RESOURCE = 'read_resource';

    /// <summary>
    ///   Of MaxResourceText: more or less 12000 tokens.
    /// </summary>
    DEFAULT_MAX_RESOURCE_TEXT = 50000;
  public
    /// <param name="AClient">
    ///   Owned by the bridge from now on. It has to be connected before AddTools.
    /// </param>
    constructor Create(AOwner: TComponent; AClient: TMCPClient); reintroduce;

    /// <summary>
    ///   Call RemoveTools before, for every agent that goes on: its tools would call a bridge that is gone.
    /// </summary>
    destructor Destroy; override;

    /// <summary>
    ///   Asks the server for its tools and adds to ATools those that are for a model, and the two of ResourceTools. Returns how many they are.
    /// </summary>
    /// <param name="APrefix">
    ///   See TMCPModelTools.Load. Empty for none.
    /// </param>
    /// <exception cref="EMCPToolBridgeError">
    ///   ATools has a tool with one of the names: the prefix is used by another server. Nothing has been added.
    /// </exception>
    /// <exception cref="EMCPModelToolsError">
    ///   APrefix is not valid. Nothing has been added.
    /// </exception>
    function AddTools(ATools: TAITools; const APrefix: string): Integer;

    /// <summary>
    ///   Removes from ATools the tools of this bridge, and only them. Never while the agent is running.
    /// </summary>
    procedure RemoveTools(ATools: TAITools);

    /// <summary>
    ///   The name that the server gives to ATool, LIST_RESOURCES or READ_RESOURCE for one of ResourceTools. 
    ///   False when it is not of this bridge.
    /// </summary>
    function TryGetMCPName(ATool: TAICustomTool; out AName: string): Boolean;

    /// <summary>
    ///   The MCP tool behind ATool, which lives until RemoveTools; nil when it is not of this bridge.
    /// </summary>
    function FindTool(ATool: TAICustomTool): TMCPTool;

    /// <summary>
    ///   Whether ATool is one of the two of ResourceTools: the server may have a tool of its own with the same name.
    /// </summary>
    function IsResourceTool(ATool: TAICustomTool): Boolean;

    /// <summary>
    ///   To call from OnConfigure of the agent: see TMCPAgentTools.ConfigureContext.
    /// </summary>
    procedure ConfigureContext(AContext: TAIAgentContext);

    /// <summary>
    ///   Owned by the bridge. When an agent is cancelled during a call, everything this client is doing is cancelled.
    /// </summary>
    property Client: TMCPClient read FClient;

    /// <summary>
    ///   The prefix of the last AddTools.
    /// </summary>
    property Prefix: string read FPrefix;

    /// <summary>
    ///   Set it to True when the provider takes an image in the result of a tool. False by default: the model then reads that
    ///   there was one. The driver of Ollama, for example, ends the run with an error for an image.
    /// </summary>
    property TakesImages: Boolean read FTakesImages write FTakesImages;

    /// <summary>
    ///   Makes AddTools add two tools more, with which the model lists the resources of the server and reads one. False by
    ///   default, because the model can then read all that the server exposes, and that goes to the provider. OnToolCall of the
    ///   agent can refuse a read, as any other call. It counts when AddTools is called.
    /// </summary>
    property ResourceTools: Boolean read FResourceTools write FResourceTools;

    /// <summary>
    ///   How many characters of text one read may give to the model, which is told what was left out: a large file fills the
    ///   context, and is paid for again at each request. 0 for no limit. An image does not count. The list of the resources has a
    ///   fixed limit of its own, because without the URIs the model can only guess them.
    /// </summary>
    property MaxResourceText: Integer read FMaxResourceText write FMaxResourceText;
  end;

implementation

uses
  System.Character, System.StrUtils, System.NetEncoding,

  SmartCoreAI.Driver.Models,

  JRPC.Core,

  MCPConnect.MCP.Types.Base;

const
  SNameInUseFmt = 'The agent already has a tool named "%s" (MCP tool "%s"): is the prefix used by another server?';
  SResourceLinkFmt = 'Resource link: %s <%s>';
  SNoContent = '(the tool has answered without any content)';
  SFailedWithoutText = 'The tool has failed without saying why';
  SListDescription = 'Lists the resources of the server, such as files or records, with the URI to read each one. A template is ' +
    'an RFC 6570 URI with parts to fill in.';
  SReadDescription = 'Reads a resource of the server, by its URI.';
  SReadSchema = '{"type":"object","properties":{"uri":{"type":"string","description":"The URI, from the list of the resources, ' +
    'from a filled template or from a resource link"}},"required":["uri"]}';
  SListSchema = '{"type":"object"}';
  SListCutFmt = 'The list is not complete: %d more are left out, because there is no room for them';
  SEmptyResource = '(the resource is empty)';
  SNoUri = 'The argument "uri" is missing, or is not a text';
  SCutFmt = '(cut here: these are the first %d characters of %d, and you cannot be given the others)';
  SNoRoomFmt = '(the text of %s, %d characters, is left out: there is no room for it)';
  SNoTurns = 'There is nothing to say to the model';
  SLastTurnOfModel = 'The last turn is of the model: the user has to say something after it';

type
  /// <summary>
  ///   A tool that leaves the FTools of its owner when it is freed. An agent may go without a Remove, and a tool of the
  ///   application at the address of one of its own would be taken for it.
  /// </summary>
  TAgentTool = class(TAIFunctionTool)
  private
    FOwner: TMCPAgentTools;
  public
    destructor Destroy; override;
  end;

  /// <summary>
  ///   A tool that the server does not have: the bridge does it.
  /// </summary>
  TResourceTool = class(TMCPTool);

procedure AddTextContent(AOutput: TAIToolResult; const AText: string);
begin
  // The driver of Ollama refuses the whole message for an empty one
  if AText <> '' then
    AOutput.AddText(AText);
end;

procedure AddBinary(AOutput: TAIToolResult; const ABase64, AMimeType: string; ATakesImages: Boolean);
begin
  if ATakesImages and TMCPModelPart.IsImageType(AMimeType) then
    AOutput.AddStream(TBytesStream.Create(TNetEncoding.Base64.DecodeStringToBytes(ABase64)), True,
      TAIContentKind.Image).MimeType := AMimeType.ToLower
  else
    AOutput.AddText(TMCPModelPart.NotGiven(AMimeType, Int64(Length(ABase64)) * 3 div 4));
end;

/// <summary>
///   Runs ARequest, unless the server does not know its method: it may have resources and no templates, or neither.
/// </summary>
procedure RunIfKnown(const ARequest: TProc);
begin
  try
    ARequest();
  except
    on E: EJRPCRemoteError do
      if E.Code <> JRPC_METHOD_NOT_FOUND then
        raise;
  end;
end;

{ TAgentTool }

destructor TAgentTool.Destroy;
begin
  if Assigned(FOwner) then
    FOwner.FTools.Remove(Self);
  inherited;
end;

{ TMCPAgentTools }

constructor TMCPAgentTools.Create;
begin
  inherited;
  FTools := TDictionary<TAICustomTool, TMCPTool>.Create;
end;

destructor TMCPAgentTools.Destroy;
var
  LTool: TAICustomTool;
begin
  // Those that an agent still has
  for LTool in FTools.Keys do
    TAgentTool(LTool).FOwner := nil;
  FTools.Free;
  inherited;
end;

procedure TMCPAgentTools.Add(AModelTools: TMCPModelTools; ATools: TAITools; const AOnExecute: TAIToolContextEvent);
var
  LName: string;
  LTool: TMCPTool;
  LFunction: TAgentTool;
begin
  for LName in AModelTools.Names do
    if Assigned(ATools.FindTool(LName)) then
      raise EMCPToolBridgeError.CreateFmt(SNameInUseFmt, [LName, AModelTools.Find(LName).Name]);

  for LName in AModelTools.Names do
  begin
    LTool := AModelTools.Find(LName);
    LFunction := TAgentTool.Create(ATools.Functions);
    LFunction.FOwner := Self;
    FTools.Add(LFunction, LTool);
    LFunction.Name := LName;
    LFunction.Description := LTool.Description.GetValueOrDefault;
    if Assigned(LTool.InputSchema) and (LTool.InputSchema.Count > 0) then
      LFunction.SetParametersSchema(LTool.InputSchema.Clone as TJSONObject)
    else
      LFunction.SetParametersSchema(TJSONObject.Create(TJSONPair.Create('type', 'object')));
    LFunction.OnExecute := AOnExecute;
  end;
end;

procedure TMCPAgentTools.Remove(ATools: TAITools);
var
  LIndex: Integer;
begin
  for LIndex := ATools.Functions.Count - 1 downto 0 do
    if FTools.ContainsKey(ATools.Functions[LIndex]) then
      ATools.Functions[LIndex].Free;
end;

function TMCPAgentTools.FindTool(ATool: TAICustomTool): TMCPTool;
begin
  if not Assigned(ATool) or not FTools.TryGetValue(ATool, Result) then
    Result := nil;
end;

function TMCPAgentTools.IsUsed(ATool: TMCPTool): Boolean;
begin
  Result := FTools.ContainsValue(ATool);
end;

procedure TMCPAgentTools.ConfigureContext(AContext: TAIAgentContext);
var
  LDefinition: TAIToolDef;
begin
  // By the tool and not by its name, which has the namespace of the skill in front when the tool is in one
  for LDefinition in AContext.Tools do
    if Assigned(FindTool(AContext.FindTool(LDefinition.Name))) then
      LDefinition.StrictCompatible := False;
end;

class procedure TMCPAgentTools.MapContents(AResult: TCallToolResult; ATakesImages: Boolean; AOutput: TAIToolResult);
var
  LItem: TToolContent;
  LStructured: Boolean;
begin
  LStructured := Assigned(AResult.StructuredContent);
  if LStructured then
    AOutput.AddJSON(AResult.StructuredContent.Clone as TJSONValue);

  if Assigned(AResult.Content) then
    for LItem in AResult.Content do
    begin
      if LItem is TTextContent then
      begin
        if not LStructured then
          AddTextContent(AOutput, TTextContent(LItem).Text);
      end
      else if LItem is TImageContent then
        AddBinary(AOutput, TImageContent(LItem).Data, TImageContent(LItem).MimeType, ATakesImages)
      else if LItem is TAudioContent then
        AddBinary(AOutput, TAudioContent(LItem).Data, TAudioContent(LItem).MimeType, ATakesImages)
      else if LItem is TResourceLink then
        // The model cannot read a resource by itself
        AOutput.AddText(Format(SResourceLinkFmt, [TResourceLink(LItem).Name, TResourceLink(LItem).Uri]))
      else if LItem is TEmbeddedResourceText then
      begin
        if Assigned(TEmbeddedResourceText(LItem).Resource) then
          AddTextContent(AOutput, TEmbeddedResourceText(LItem).Resource.Text);
      end
      else if LItem is TEmbeddedResourceBlob then
      begin
        if Assigned(TEmbeddedResourceBlob(LItem).Resource) then
          AddBinary(AOutput, TEmbeddedResourceBlob(LItem).Resource.Blob,
            TEmbeddedResourceBlob(LItem).Resource.MimeType.GetValueOrDefault, ATakesImages);
      end;
    end;

  if AOutput.IsEmpty then
    AOutput.AddText(SNoContent);
end;

{ TMCPAgentMessages }

class procedure TMCPAgentMessages.Add(AAgent: TAICustomAgent; const ATurns: TArray<TMCPModelTurn>);

  procedure AddParts(AContents: TAIContents; const AParts: TArray<TMCPModelPart>);
  var
    LPart: TMCPModelPart;
  begin
    for LPart in AParts do
      if LPart.IsImage then
        AContents.AddStream(TBytesStream.Create(LPart.Data), True, TAIContentKind.Image).MimeType := LPart.MimeType
      else
        AContents.AddText(LPart.Text);
  end;

var
  LIndex: Integer;
  LMessage: TAIMessage;
begin
  if ATurns = nil then
    raise EMCPAgentMessagesError.Create(SNoTurns);
  if ATurns[High(ATurns)].FromModel then
    raise EMCPAgentMessagesError.Create(SLastTurnOfModel);

  // A new agent has none until its first Execute
  if not Assigned(AAgent.Session) then
    AAgent.NewSession;
  for LIndex := 0 to High(ATurns) - 1 do
  begin
    LMessage := TAIMessage.Create;
    AAgent.Session.Messages.Add(LMessage);
    if ATurns[LIndex].FromModel then
      LMessage.Role := TAIMessageRole.Assistant
    else
      LMessage.Role := TAIMessageRole.User;
    AddParts(LMessage.Contents, ATurns[LIndex].Parts);
  end;
  AAgent.Inputs.Clear;
  AddParts(AAgent.Inputs, ATurns[High(ATurns)].Parts);
end;

{ TMCPToolBridge.TCanceller }

constructor TMCPToolBridge.TCanceller.Create(AClient: TMCPClient);
begin
  FClient := AClient;
  FStop := TEvent.Create;
  inherited Create(False);
end;

destructor TMCPToolBridge.TCanceller.Destroy;
begin
  // Terminates the thread and waits for it
  inherited;
  FStop.Free;
end;

procedure TMCPToolBridge.TCanceller.TerminatedSet;
begin
  inherited;
  FStop.SetEvent;
end;

procedure TMCPToolBridge.TCanceller.Execute;
begin
  repeat
    FClient.Cancel;
  until FStop.WaitFor(INTERVAL) <> wrTimeout;
end;

{ TMCPToolBridge }

constructor TMCPToolBridge.Create(AOwner: TComponent; AClient: TMCPClient);
begin
  inherited Create(AOwner);
  FClient := AClient;
  FCallLock := TCriticalSection.Create;
  FAgentTools := TMCPAgentTools.Create;
  FLists := TObjectList<TMCPTools>.Create(True);
  FMaxResourceText := DEFAULT_MAX_RESOURCE_TEXT;
end;

destructor TMCPToolBridge.Destroy;
begin
  FAgentTools.Free;
  FLists.Free;
  FClient.Free;
  FCallLock.Free;
  inherited;
end;

function TMCPToolBridge.AddTools(ATools: TAITools; const APrefix: string): Integer;
var
  LList: TMCPTools;
  LModelTools: TMCPModelTools;
begin
  LModelTools := nil;
  LList := FClient.ListTools;
  try
    LModelTools := TMCPModelTools.Create;
    LModelTools.Load(LList, APrefix);
    if FResourceTools then
      AddResourceTools(LList, LModelTools, APrefix);
    FAgentTools.Add(LModelTools, ATools, ExecuteTool);
    Result := Length(LModelTools.Names);
    FPrefix := APrefix;
    if Result > 0 then
    begin
      FLists.Add(LList);
      LList := nil;
    end;
  finally
    LModelTools.Free;
    LList.Free;
  end;
end;

procedure TMCPToolBridge.AddResourceTools(AList: TMCPTools; AModelTools: TMCPModelTools; const APrefix: string);

  procedure AddTool(const AName, ADescription, ASchema: string);
  var
    LTool: TResourceTool;
  begin
    LTool := TResourceTool.Create;
    AList.Add(LTool);
    LTool.Name := AName;
    LTool.Description := ADescription;
    LTool.ExchangeInputSchema(TJSONObject.ParseJSONValue(ASchema) as TJSONObject);
    LTool.Annotations.ReadOnlyHint := True;
    AModelTools.Add(LTool, APrefix);
  end;

begin
  AddTool(LIST_RESOURCES, SListDescription, SListSchema);
  AddTool(READ_RESOURCE, SReadDescription, SReadSchema);
end;

procedure TMCPToolBridge.RemoveTools(ATools: TAITools);
var
  LIndex: Integer;
  LTool: TMCPTool;
  LUsed: Boolean;
begin
  FAgentTools.Remove(ATools);

  // Another agent may still have those of another AddTools
  for LIndex := FLists.Count - 1 downto 0 do
  begin
    LUsed := False;
    for LTool in FLists[LIndex] do
      LUsed := LUsed or FAgentTools.IsUsed(LTool);
    if not LUsed then
      FLists.Delete(LIndex);
  end;
end;

function TMCPToolBridge.FindTool(ATool: TAICustomTool): TMCPTool;
begin
  Result := FAgentTools.FindTool(ATool);
end;

function TMCPToolBridge.TryGetMCPName(ATool: TAICustomTool; out AName: string): Boolean;
var
  LTool: TMCPTool;
begin
  AName := '';
  LTool := FindTool(ATool);
  Result := Assigned(LTool);
  if Result then
    AName := LTool.Name;
end;

function TMCPToolBridge.IsResourceTool(ATool: TAICustomTool): Boolean;
begin
  Result := FindTool(ATool) is TResourceTool;
end;

procedure TMCPToolBridge.ConfigureContext(AContext: TAIAgentContext);
begin
  FAgentTools.ConfigureContext(AContext);
end;

procedure TMCPToolBridge.CallServer(AContext: TAIToolContext; const ACall: TProc);
var
  LCanceller: TCanceller;
begin
  LCanceller := nil;
  // One call at a time: two agents may share the bridge
  FCallLock.Enter;
  try
    try
      // Raises when the agent has been cancelled already. From a thread and more than once, because a request that is about to
      // leave escapes a single Cancel, and the agent would wait for the answer of the server
      AContext.OnCancel :=
        procedure
        begin
          if not Assigned(LCanceller) then
            LCanceller := TCanceller.Create(FClient);
        end;
      // What a cancelled call raises does not get to the model: SmartCore AI looks at the cancel before it writes an error
      ACall();
    finally
      // After this no canceller is created, and the one there is must not reach the next call
      AContext.OnCancel := nil;
      LCanceller.Free;
    end;
  finally
    FCallLock.Leave;
  end;
end;

procedure TMCPToolBridge.CallTool(AContext: TAIToolContext);
var
  LArguments: TJSONObject;
  LResult: TCallToolResult;
  LText: string;
begin
  LResult := nil;
  LArguments := TMCPModelTools.Arguments(AContext.Arguments);
  try
    CallServer(AContext,
      procedure
      begin
        LResult := FClient.CallTool(FindTool(AContext.Tool).Name, LArguments);
      end);
    TMCPAgentTools.MapContents(LResult, FTakesImages, AContext.Output);
    // SmartCore AI 1.1 has no other way to say that a tool has failed. The message takes the place of the content, so it is it
    if LResult.IsError.GetValueOrDefault(False) then
    begin
      LText := AContext.Output.Text;
      raise EMCPToolError.Create(IfThen(MatchStr(LText, ['', SNoContent]), SFailedWithoutText, LText));
    end;
  finally
    LResult.Free;
    LArguments.Free;
  end;
end;

function TMCPToolBridge.ResourceList(AResources: TMCPResources; ATemplates: TMCPTemplates): TJSONObject;
var
  LLength, LOmitted: Integer;

  procedure AddItem(AItems: TJSONArray; AResource: TMCPResourceBase; const AUriName, AUri: string);
  var
    LItem: TJSONObject;
  begin
    // The pages of the MCP Apps are not for a model
    if AUri.StartsWith('ui://', True) then
      Exit;

    LItem := TJSONObject.Create;
    LItem.AddPair('name', AResource.Name);
    LItem.AddPair(AUriName, AUri);
    if AResource.MimeType.GetValueOrDefault('') <> '' then
      LItem.AddPair('mimeType', AResource.MimeType.Value);
    if AResource.Description.GetValueOrDefault('') <> '' then
      LItem.AddPair('description', AResource.Description.Value);

    // From the first one that has no room, or the model would see a list with holes in it
    Inc(LLength, Length(LItem.ToJSON));
    if (LOmitted > 0) or (LLength > MAX_RESOURCE_LIST) then
    begin
      Inc(LOmitted);
      LItem.Free;
    end
    else
      AItems.AddElement(LItem);
  end;

var
  LItems: TJSONArray;
  LResource: TMCPResource;
  LTemplate: TMCPResourceTemplate;
begin
  LLength := 0;
  LOmitted := 0;
  Result := TJSONObject.Create;
  try
    LItems := TJSONArray.Create;
    Result.AddPair('resources', LItems);
    if Assigned(AResources) then
      for LResource in AResources do
        AddItem(LItems, LResource, 'uri', LResource.Uri);

    LItems := TJSONArray.Create;
    Result.AddPair('templates', LItems);
    if Assigned(ATemplates) then
      for LTemplate in ATemplates do
        AddItem(LItems, LTemplate, 'uriTemplate', LTemplate.UriTemplate.GetValueOrDefault(''));

    if LOmitted > 0 then
      Result.AddPair('note', Format(SListCutFmt, [LOmitted]));
  except
    Result.Free;
    raise;
  end;
end;

procedure TMCPToolBridge.ListResources(AContext: TAIToolContext);
var
  LResources: TMCPResources;
  LTemplates: TMCPTemplates;
begin
  LResources := nil;
  LTemplates := nil;
  try
    CallServer(AContext,
      procedure
      begin
        RunIfKnown(
          procedure
          begin
            LResources := FClient.ListResources;
          end);
        RunIfKnown(
          procedure
          begin
            LTemplates := FClient.ListResourceTemplates;
          end);
      end);
    AContext.Output.AddJSON(ResourceList(LResources, LTemplates));
  finally
    LTemplates.Free;
    LResources.Free;
  end;
end;

procedure TMCPToolBridge.ReadResource(AContext: TAIToolContext);
var
  LResult: TReadResourceResult;
  LContents: TResourceContents;
  LUri: TJSONValue;
  LLeft: Integer;

  procedure AddLimited(const AText: string);
  var
    LLength: Integer;
  begin
    if (FMaxResourceText <= 0) or (Length(AText) <= LLeft) then
    begin
      AddTextContent(AContext.Output, AText);
      Dec(LLeft, Length(AText));
      Exit;
    end;

    LLength := LLeft;
    // Not in the middle of a character made of two
    if (LLength > 0) and AText[LLength].IsHighSurrogate then
      Dec(LLength);
    if LLength > 0 then
    begin
      AContext.Output.AddText(Copy(AText, 1, LLength));
      AContext.Output.AddText(Format(SCutFmt, [LLength, Length(AText)]));
    end
    else
      AContext.Output.AddText(Format(SNoRoomFmt, [LContents.Uri, Length(AText)]));
    LLeft := 0;
  end;

begin
  LUri := nil;
  if AContext.Arguments is TJSONObject then
    LUri := TJSONObject(AContext.Arguments).GetValue('uri');
  if not (LUri is TJSONString) or (LUri is TJSONNumber) or (LUri.Value = '') then
    raise EMCPToolError.Create(SNoUri);

  LResult := nil;
  try
    CallServer(AContext,
      procedure
      begin
        LResult := FClient.ReadResource(LUri.Value);
      end);

    LLeft := FMaxResourceText;
    if Assigned(LResult.Contents) then
      for LContents in LResult.Contents do
        if LContents is TTextResourceContents then
          AddLimited(TTextResourceContents(LContents).Text)
        else if LContents is TBlobResourceContents then
          AddBinary(AContext.Output, TBlobResourceContents(LContents).Blob, LContents.MimeType.GetValueOrDefault(''),
            FTakesImages);
    if AContext.Output.IsEmpty then
      AContext.Output.AddText(SEmptyResource);
  finally
    LResult.Free;
  end;
end;

procedure TMCPToolBridge.ExecuteTool(Sender: TObject; AContext: TAIToolContext);
begin
  if not IsResourceTool(AContext.Tool) then
    CallTool(AContext)
  else if FindTool(AContext.Tool).Name = LIST_RESOURCES then
    ListResources(AContext)
  else
    ReadResource(AContext);
end;

end.
