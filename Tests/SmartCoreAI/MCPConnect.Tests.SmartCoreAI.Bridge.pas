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
///   TMCPToolBridge and TMCPAgentTools on a real agent: what the model reads of a result, which tools an agent has, the approval
///   of a call and its cancel. The provider and the server are those of MCPConnect.Tests.SmartCoreAI.Fakes.
/// </summary>
unit MCPConnect.Tests.SmartCoreAI.Bridge;

interface

uses
  System.SysUtils, System.Classes, System.SyncObjs, System.JSON,

  DUnitX.TestFramework,

  SmartCoreAI.Comp,
  SmartCoreAI.Driver.Models,

  JRPC.Client,

  MCPConnect.Client,
  MCPConnect.Client.ModelMessages,
  MCPConnect.Client.ModelTools,
  MCPConnect.MCP.Types.Tool,
  MCPConnect.MCP.Types.Tools,
  MCPConnect.SmartCoreAI.Bridge,
  MCPConnect.Tests.SmartCoreAI.Fakes;

type
  /// <summary>
  ///   One server, one bridge and one agent, with no tool yet.
  /// </summary>
  TBridgeTestBase = class
  protected
    FServer: TFakeServer;
    FTransport: IJRPCStreamingTransport;
    FBridge: TMCPToolBridge;
    FConnection: TAIConnection;
    FAgent: TAIChatAgent;

    /// <summary>
    ///   The tools of the last request to the model: "name", with a "!" after those that are strict.
    /// </summary>
    FSentTools: string;

    /// <summary>
    ///   The schemas of the same tools.
    /// </summary>
    FSentSchemas: string;

    FRefused: string;

    procedure Configure(Sender: TObject; AContext: TAIAgentContext);
    procedure BeforeRequest(Sender: TObject; ARequest: TObject);
    procedure OwnExecute(Sender: TObject; AContext: TAIToolContext);

    /// <summary>
    ///   For OnToolCall: refuses the calls to FRefused.
    /// </summary>
    procedure Refuse(Sender: TObject; AContext: TAIToolContext);

    function NewAgent: TAIChatAgent;

    /// <summary>
    ///   Adds to ATools a tool of the application.
    /// </summary>
    function AddOwn(ATools: TAITools): TAIFunctionTool;

    /// <summary>
    ///   Has the agent make the calls, and gives what the model gets back for them: see Results.
    /// </summary>
    /// <param name="ACalls">
    ///   One for each line, "name arguments".
    /// </param>
    function Run(const ACalls: string): string;

    /// <summary>
    ///   Runs a call that hangs, and cancels the agent once the server has it.
    /// </summary>
    procedure RunAndCancel(const ACall: string = 'hang {}');

    /// <summary>
    ///   What the model got for each call, with a semicolon between them. The contents of one have a "+" between them: a text as
    ///   it is, the rest with its kind in front.
    /// </summary>
    function Results(AAgent: TAIChatAgent): string;

    /// <summary>
    ///   The names of the function tools, with a comma between them.
    /// </summary>
    function Names(AAgent: TAIChatAgent): string;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;
  end;

  [TestFixture]
  TMCPMapContentsTest = class(TBridgeTestBase)
  public
    [Test]
    [TestCase('Texts', '{"type":"text","text":"one"},{"type":"text","text":"two"}|one+two', '|')]
    [TestCase('Empty text', '{"type":"text","text":""},{"type":"text","text":"two"}|two', '|')]
    [TestCase('Link', '{"type":"resource_link","name":"Log","uri":"file:///a.log"}|Resource link: Log <file:///a.log>', '|')]
    [TestCase('Embedded text', '{"type":"resource","resource":{"uri":"file:///a","text":"inside"}}|inside', '|')]
    [TestCase('No content', '|(the tool has answered without any content)', '|')]
    [TestCase('Only an empty text', '{"type":"text","text":""}|(the tool has answered without any content)', '|')]
    procedure TestText(const AContent, AExpected: string);

    [Test]
    [TestCase('Object', '{"n":1}|{"n":1}', '|')]
    [TestCase('List', '[1,2]|[1,2]', '|')]
    procedure TestStructuredOnce(const AStructured, AExpected: string);
    [Test]
    procedure TestStructuredWithAnImage;

    [Test]
    [TestCase('Image', '{"type":"image","data":"AQID","mimeType":"image/png"}|image/png', '|')]
    [TestCase('Audio', '{"type":"audio","data":"AQID","mimeType":"audio/wav"}|audio/wav', '|')]
    [TestCase('Blob', '{"type":"resource","resource":{"uri":"file:///a",' +
      '"blob":"AQID","mimeType":"application/pdf"}}|application/pdf', '|')]
    [TestCase('Blob without a type', '{"type":"resource","resource":{"uri":"file:///a","blob":"AQID"}}|unknown', '|')]
    procedure TestBinaryIsNotGiven(const AContent, AType: string);

    [Test]
    [TestCase('PNG', '{"type":"image","data":"AQID","mimeType":"image/png"}|Image image/png 010203', '|')]
    [TestCase('JPEG', '{"type":"image","data":"AQID","mimeType":"IMAGE/JPEG"}|Image image/jpeg 010203', '|')]
    [TestCase('Blob', '{"type":"resource","resource":{"uri":"file:///a",' +
      '"blob":"AQID","mimeType":"image/webp"}}|Image image/webp 010203', '|')]
    procedure TestImageTaken(const AContent, AExpected: string);

    [Test]
    [TestCase('SVG', '{"type":"image","data":"AQID","mimeType":"image/svg+xml"}|image/svg+xml', '|')]
    [TestCase('Audio', '{"type":"audio","data":"AQID","mimeType":"audio/wav"}|audio/wav', '|')]
    procedure TestImagesTakenButNotThis(const AContent, AType: string);
  end;

  [TestFixture]
  TMCPToolBridgeTest = class(TBridgeTestBase)
  private
    procedure CancelAgent(Sender: TObject; AContext: TAIToolContext);
    procedure ExecuteWithoutBridge(Sender: TObject; AContext: TAIToolContext);
  public
    // Tools of an agent

    [Test]
    procedure TestTools;
    [Test]
    procedure TestSchemas;
    [Test]
    procedure TestTwoServers;
    [Test]
    [TestCase('Same case', 'mcp')]
    [TestCase('Another case', 'MCP')]
    procedure TestPrefixInUseAddsNothing(const APrefix: string);
    [Test]
    procedure TestWrongPrefixAddsNothing;
    [Test]
    procedure TestRemoveTools;
    [Test]
    procedure TestTwoAgents;
    [Test]
    procedure TestAgentFreedWithItsTools;
    [Test]
    procedure TestBridgeFreedBeforeTheAgent;
    [Test]
    procedure TestFindTool;
    [Test]
    procedure TestAgentToolsAlone;

    // Strict

    [Test]
    procedure TestOwnToolsStayStrict;
    [Test]
    procedure TestStrictInANamespace;

    // Calls

    [Test]
    procedure TestCall;
    [Test]
    procedure TestIsError;
    [Test]
    procedure TestIsErrorWithoutText;
    [Test]
    procedure TestErrorOfTheServer;

    // Approval: the server must not get a call that OnToolCall has answered

    [Test]
    procedure TestRefusedCall;
    [Test]
    procedure TestRefusedCallBesideAnAllowedOne;

    // Cancel

    [Test]
    procedure TestCancelBeforeTheCall;
    [Test]
    [TestCase('First abort taken', '1')]
    [TestCase('First abort lost', '2')]
    procedure TestCancelDuringTheCall(AAbortsNeeded: Integer);
    [Test]
    procedure TestCallAfterACancel;
    [Test]
    procedure TestCancelOfAnotherAgent;
  end;

  /// <summary>
  ///   The two tools of ResourceTools, on with the prefix "s" unless a test says otherwise.
  /// </summary>
  [TestFixture]
  TMCPResourceToolsTest = class(TBridgeTestBase)
  private
    procedure AddTools;

    /// <summary>
    ///   What the model gets when it reads AUri.
    /// </summary>
    function Read(const AUri: string): string;
  public
    [Test]
    procedure TestOff;
    [Test]
    procedure TestTools;
    [Test]
    procedure TestServerWithoutTools;
    [Test]
    procedure TestServerWithTheSameName;
    [Test]
    procedure TestPrefixInUseAddsNothing;
    [Test]
    procedure TestRemoveTools;

    [Test]
    procedure TestList;
    [Test]
    procedure TestListWithoutResources;
    [Test]
    procedure TestListWithoutTemplates;
    [Test]
    procedure TestListOverTheLimit;
    [Test]
    procedure TestListWithALowLimitForTheReads;

    [Test]
    procedure TestText;
    [Test]
    procedure TestMoreContents;
    [Test]
    procedure TestBinary;
    [Test]
    procedure TestImage;
    [Test]
    [TestCase('No contents', '')]
    [TestCase('Empty text', '{"uri":"a://b","text":""}', '|')]
    procedure TestEmpty(const AContents: string);
    [Test]
    procedure TestUnknownUri;
    [Test]
    [TestCase('None', '{}')]
    [TestCase('Empty', '{"uri":""}')]
    [TestCase('Null', '{"uri":null}')]
    [TestCase('A number', '{"uri":1}')]
    procedure TestNoUri(const AArguments: string);
    [Test]
    [TestCase('Under', '6,12345')]
    [TestCase('Exact', '5,12345')]
    [TestCase('No limit', '0,12345')]
    [TestCase('Over', '4,1234+(cut here: these are the first 4 characters of 5; and you cannot be given the others)')]
    procedure TestLimit(AMax: Integer; const AExpected: string);
    [Test]
    procedure TestLimitOfMoreContents;
    [Test]
    procedure TestLimitInsideACharacter;
    [Test]
    procedure TestRefused;
    [Test]
    procedure TestCancel;
  end;

  [TestFixture]
  TMCPAgentMessagesTest = class(TBridgeTestBase)
  private
    /// <summary>
    ///   A turn of the user, or of the model, that says AText.
    /// </summary>
    function Turn(const AText: string; AFromModel: Boolean = False): TMCPModelTurn;

    /// <summary>
    ///   The messages of the session, "role:text", with a semicolon between them.
    /// </summary>
    function Messages: string;
  public
    [Test]
    procedure TestOneTurn;
    [Test]
    procedure TestTurnsBeforeTheLast;
    [Test]
    procedure TestInTheMiddleOfASession;
    [Test]
    procedure TestInputsAreReplaced;
    [Test]
    procedure TestImage;
    [Test]
    procedure TestNoTurns;
    [Test]
    procedure TestLastTurnOfTheModel;
  end;

implementation

const
  NOT_GIVEN = '(a content of type %s, about 3 bytes, that you cannot be given)';

{ TBridgeTestBase }

procedure TBridgeTestBase.Setup;
begin
  FSentTools := '';
  FSentSchemas := '';
  FServer := TFakeServer.Create;
  FTransport := FServer;
  FBridge := TMCPToolBridge.Create(nil, TMCPClient.Create(FTransport));
  FConnection := TAIConnection.Create(nil);
  FConnection.SynchronizeEvents := False;
  FConnection.DriverName := TFakeDriver.ID;
  FAgent := NewAgent;
end;

procedure TBridgeTestBase.TearDown;
begin
  FAgent.Free;
  FConnection.Free;
  FBridge.Free;
  FTransport := nil;
end;

function TBridgeTestBase.NewAgent: TAIChatAgent;
begin
  Result := TAIChatAgent.Create(nil);
  Result.Connection := FConnection;
  Result.Model := 'fake';
  Result.OnConfigure := Configure;
  Result.OnTurnBeforeRequest := BeforeRequest;
end;

procedure TBridgeTestBase.Configure(Sender: TObject; AContext: TAIAgentContext);
begin
  FBridge.ConfigureContext(AContext);
end;

procedure TBridgeTestBase.BeforeRequest(Sender: TObject; ARequest: TObject);
var
  LTool: TAIToolDef;
begin
  // The tests with two agents at once look only at the first
  if Sender <> FAgent then
    Exit;
  FSentTools := '';
  FSentSchemas := '';
  for LTool in (ARequest as TAIModelRequest).Tools do
  begin
    FSentTools := FSentTools + LTool.Name;
    if LTool.StrictCompatible then
      FSentTools := FSentTools + '!';
    FSentTools := FSentTools + ',';
    if Assigned(LTool.ParametersSchema) then
      FSentSchemas := FSentSchemas + LTool.ParametersSchema.ToJSON;
    FSentSchemas := FSentSchemas + ',';
  end;
  FSentTools := FSentTools.TrimRight([',']);
  FSentSchemas := FSentSchemas.TrimRight([',']);
end;

procedure TBridgeTestBase.OwnExecute(Sender: TObject; AContext: TAIToolContext);
begin
  AContext.Output.AddText('own');
end;

function TBridgeTestBase.AddOwn(ATools: TAITools): TAIFunctionTool;
begin
  Result := ATools.Functions.Add;
  Result.Name := 'own';
  Result.OnExecute := OwnExecute;
end;

function TBridgeTestBase.Run(const ACalls: string): string;
begin
  FAgent.ClearSession;
  FAgent.Execute(ACalls);
  Result := Results(FAgent);
end;

function TBridgeTestBase.Results(AAgent: TAIChatAgent): string;

  function Describe(AContent: TAIContent): string;
  var
    LBytes: TBytes;
    LByte: Byte;
  begin
    if AContent.Kind in [TAIContentKind.Text, TAIContentKind.JSON] then
      Exit(AContent.Text);
    if AContent.Kind = TAIContentKind.Image then
      Result := 'Image '
    else
      Result := 'Other ';
    Result := Result + AContent.MimeType + ' ';
    SetLength(LBytes, AContent.Stream.Size);
    AContent.Stream.Position := 0;
    AContent.Stream.ReadBuffer(LBytes, Length(LBytes));
    for LByte in LBytes do
      Result := Result + IntToHex(LByte, 2);
  end;

var
  LMessage: TAIMessage;
  LContent: TAIContent;
  LText, LSeparator: string;
begin
  Result := '';
  LSeparator := '';
  for LMessage in AAgent.Session.Messages do
    if LMessage.Role = TAIMessageRole.Tool then
    begin
      LText := '';
      for LContent in LMessage.Contents do
      begin
        if LText <> '' then
          LText := LText + '+';
        LText := LText + Describe(LContent);
      end;
      Result := Result + LSeparator + LText;
      LSeparator := ';';
    end;
end;

function TBridgeTestBase.Names(AAgent: TAIChatAgent): string;
var
  LIndex: Integer;
begin
  Result := '';
  for LIndex := 0 to AAgent.Tools.Functions.Count - 1 do
    Result := Result + ',' + AAgent.Tools.Functions[LIndex].Name;
  Result := Result.Substring(1);
end;

{ TMCPMapContentsTest }

procedure TMCPMapContentsTest.TestText(const AContent, AExpected: string);
begin
  FServer.AddTool('t', AContent);
  FBridge.AddTools(FAgent.Tools, '');
  Assert.AreEqual(AExpected, Run('t {}'));
end;

procedure TMCPMapContentsTest.TestStructuredOnce(const AStructured, AExpected: string);
begin
  FServer.AddTool('t', '="structuredContent":' + AStructured + ',"content":[{"type":"text","text":"the same as text"}]');
  FBridge.AddTools(FAgent.Tools, '');
  Assert.AreEqual(AExpected, Run('t {}'));
end;

procedure TMCPMapContentsTest.TestStructuredWithAnImage;
begin
  FServer.AddTool('t', '="structuredContent":{"n":1},"content":[{"type":"text","text":"the same as text"},' +
    '{"type":"image","data":"AQID","mimeType":"image/png"}]');
  FBridge.AddTools(FAgent.Tools, '');
  FBridge.TakesImages := True;
  Assert.AreEqual('{"n":1}+Image image/png 010203', Run('t {}'));
end;

procedure TMCPMapContentsTest.TestBinaryIsNotGiven(const AContent, AType: string);
begin
  FServer.AddTool('t', AContent);
  FBridge.AddTools(FAgent.Tools, '');
  Assert.AreEqual(Format(NOT_GIVEN, [AType]), Run('t {}'));
end;

procedure TMCPMapContentsTest.TestImageTaken(const AContent, AExpected: string);
begin
  FServer.AddTool('t', AContent);
  FBridge.AddTools(FAgent.Tools, '');
  FBridge.TakesImages := True;
  Assert.AreEqual(AExpected, Run('t {}'));
end;

procedure TMCPMapContentsTest.TestImagesTakenButNotThis(const AContent, AType: string);
begin
  FBridge.TakesImages := True;
  TestBinaryIsNotGiven(AContent, AType);
end;

{ TMCPToolBridgeTest }

procedure TBridgeTestBase.Refuse(Sender: TObject; AContext: TAIToolContext);
begin
  if AContext.ToolName = FRefused then
    AContext.Output.AddText('The user has refused this call.');
end;

procedure TMCPToolBridgeTest.CancelAgent(Sender: TObject; AContext: TAIToolContext);
begin
  (Sender as TAICustomAgent).Cancel;
end;

procedure TMCPToolBridgeTest.ExecuteWithoutBridge(Sender: TObject; AContext: TAIToolContext);
begin
  AContext.Output.AddText('without the bridge');
end;

procedure TBridgeTestBase.RunAndCancel(const ACall: string);
var
  LThread: TThread;
begin
  LThread := TThread.CreateAnonymousThread(
    procedure
    begin
      FServer.Hanging.WaitFor(TFakeServer.MAX_HANG);
      FAgent.Cancel;
    end);
  LThread.FreeOnTerminate := False;
  try
    LThread.Start;
    FAgent.Execute(ACall);
    LThread.WaitFor;
  finally
    LThread.Free;
  end;
end;

procedure TMCPToolBridgeTest.TestTools;
begin
  FServer.AddTool('a.b', '');
  FServer.AddTool('page', '', '"inputSchema":{"type":"object"},"_meta":{"ui":{"visibility":["app"]}}');
  FServer.AddTool('c', '', '"description":"Does c","inputSchema":{"type":"object"}');
  AddOwn(FAgent.Tools);

  Assert.AreEqual(2, FBridge.AddTools(FAgent.Tools, 'mcp'), 'The one for an app is not for a model');
  Assert.AreEqual('own,mcp_a_b,mcp_c', Names(FAgent));
  Assert.AreEqual('Does c', FAgent.Tools.FindTool('mcp_c').Description);
  Assert.AreEqual('mcp', FBridge.Prefix);
end;

procedure TMCPToolBridgeTest.TestSchemas;
begin
  FServer.AddTool('a', '', '"inputSchema":{"type":"object","properties":{"n":{"type":"integer"}}}');
  FServer.AddTool('b', '', '"inputSchema":{}');
  FBridge.AddTools(FAgent.Tools, '');
  Run('a {}');
  Assert.AreEqual('{"type":"object","properties":{"n":{"type":"integer"}}},{"type":"object"}', FSentSchemas);
end;

procedure TMCPToolBridgeTest.TestTwoServers;
var
  LServer: TFakeServer;
  LTransport: IJRPCStreamingTransport;
  LBridge: TMCPToolBridge;
begin
  FServer.AddTool('who', '{"type":"text","text":"first"}');
  FBridge.AddTools(FAgent.Tools, 'one');

  LServer := TFakeServer.Create;
  LTransport := LServer;
  LServer.AddTool('who', '{"type":"text","text":"second"}');
  LBridge := TMCPToolBridge.Create(nil, TMCPClient.Create(LTransport));
  try
    LBridge.AddTools(FAgent.Tools, 'two');
    Assert.AreEqual('second;first', Run('two_who {}'#10'one_who {}'));

    // One is disconnected, the other goes on
    LBridge.RemoveTools(FAgent.Tools);
  finally
    LBridge.Free;
  end;
  Assert.AreEqual('one_who', Names(FAgent));
  Assert.AreEqual('first', Run('one_who {}'));
end;

procedure TMCPToolBridgeTest.TestPrefixInUseAddsNothing(const APrefix: string);
var
  LServer: TFakeServer;
  LTransport: IJRPCStreamingTransport;
  LBridge: TMCPToolBridge;
begin
  FServer.AddTool('b', '');
  FBridge.AddTools(FAgent.Tools, 'mcp');

  // The first one is free
  LServer := TFakeServer.Create;
  LTransport := LServer;
  LServer.AddTool('a', '');
  LServer.AddTool('b', '');
  LBridge := TMCPToolBridge.Create(nil, TMCPClient.Create(LTransport));
  try
    Assert.WillRaise(
      procedure
      begin
        LBridge.AddTools(FAgent.Tools, APrefix);
      end, EMCPToolBridgeError);
    Assert.AreEqual('mcp_b', Names(FAgent));

    // And it leaves alone those of the other
    LBridge.RemoveTools(FAgent.Tools);
    Assert.AreEqual('mcp_b', Names(FAgent));
  finally
    LBridge.Free;
  end;
end;

procedure TMCPToolBridgeTest.TestWrongPrefixAddsNothing;
begin
  FServer.AddTool('a', '');
  Assert.WillRaise(
    procedure
    begin
      FBridge.AddTools(FAgent.Tools, 'a b');
    end, EMCPModelToolsError);
  Assert.AreEqual('', Names(FAgent));
end;

procedure TMCPToolBridgeTest.TestRemoveTools;
begin
  FServer.AddTool('a', '');
  FServer.AddTool('b', '');
  FBridge.AddTools(FAgent.Tools, 'mcp');
  AddOwn(FAgent.Tools);

  FBridge.RemoveTools(FAgent.Tools);
  Assert.AreEqual('own', Names(FAgent));
  Assert.AreEqual('own', Run('own {}'));

  // As after a new connection
  FBridge.AddTools(FAgent.Tools, 'mcp');
  Assert.AreEqual('own,mcp_a,mcp_b', Names(FAgent));
end;

procedure TMCPToolBridgeTest.TestTwoAgents;
var
  LAgent: TAIChatAgent;
begin
  FServer.AddTool('a', '{"type":"text","text":"ok"}');
  LAgent := NewAgent;
  try
    FBridge.AddTools(FAgent.Tools, 'mcp');
    FBridge.AddTools(LAgent.Tools, 'mcp');
    FBridge.RemoveTools(LAgent.Tools);
    Assert.AreEqual('', Names(LAgent));
    Assert.AreEqual('ok', Run('mcp_a {}'));
  finally
    LAgent.Free;
  end;
end;

procedure TMCPToolBridgeTest.TestAgentFreedWithItsTools;
var
  LIndex: Integer;
  LName: string;
begin
  // No RemoveTools before the agent goes: the memory of its tools is soon that of others
  for LIndex := 1 to 20 do
    FServer.AddTool('t' + LIndex.ToString, '');
  FBridge.AddTools(FAgent.Tools, 'mcp');
  FreeAndNil(FAgent);

  FAgent := NewAgent;
  for LIndex := 1 to 20 do
  begin
    AddOwn(FAgent.Tools).Name := 'own' + LIndex.ToString;
    Assert.IsFalse(FBridge.TryGetMCPName(FAgent.Tools.Functions[LIndex - 1], LName), 'A tool of the application');
  end;
  FBridge.RemoveTools(FAgent.Tools);
  Assert.AreEqual<Integer>(20, FAgent.Tools.Functions.Count);

  // And the new agent can have those of the bridge
  FBridge.AddTools(FAgent.Tools, 'mcp');
  Assert.AreEqual<Integer>(40, FAgent.Tools.Functions.Count);
end;

procedure TMCPToolBridgeTest.TestBridgeFreedBeforeTheAgent;
begin
  // As when both belong to a form
  FServer.AddTool('a', '');
  FBridge.AddTools(FAgent.Tools, 'mcp');
  FreeAndNil(FBridge);
  Assert.WillNotRaise(
    procedure
    begin
      FreeAndNil(FAgent);
    end);
end;

procedure TMCPToolBridgeTest.TestFindTool;
var
  LName: string;
  LOwn: TAIFunctionTool;
begin
  FServer.AddTool('a.b', '');
  FBridge.AddTools(FAgent.Tools, 'mcp');
  LOwn := AddOwn(FAgent.Tools);

  Assert.IsTrue(FBridge.TryGetMCPName(FAgent.Tools.FindTool('mcp_a_b'), LName));
  Assert.AreEqual('a.b', LName);
  Assert.AreEqual('a.b', FBridge.FindTool(FAgent.Tools.FindTool('mcp_a_b')).Name);
  Assert.IsFalse(FBridge.TryGetMCPName(LOwn, LName));
  Assert.AreEqual('', LName);
  Assert.IsNull(FBridge.FindTool(nil));
end;

procedure TMCPToolBridgeTest.TestAgentToolsAlone;
var
  LList: TMCPTools;
  LModelTools: TMCPModelTools;
  LAgentTools: TMCPAgentTools;
begin
  FServer.AddTool('a.b', '');
  LModelTools := nil;
  LAgentTools := nil;
  LList := FBridge.Client.ListTools;
  try
    LModelTools := TMCPModelTools.Create;
    LModelTools.Load(LList, '');
    LAgentTools := TMCPAgentTools.Create;
    LAgentTools.Add(LModelTools, FAgent.Tools, ExecuteWithoutBridge);

    Assert.AreSame(LList[0], LAgentTools.FindTool(FAgent.Tools.FindTool('a_b')));
    Assert.IsTrue(LAgentTools.IsUsed(LList[0]));
    Assert.AreEqual('without the bridge', Run('a_b {}'));
    Assert.AreEqual('', FServer.Calls);

    LAgentTools.Remove(FAgent.Tools);
    Assert.AreEqual('', Names(FAgent));
    Assert.IsFalse(LAgentTools.IsUsed(LList[0]));
  finally
    LAgentTools.Free;
    LModelTools.Free;
    LList.Free;
  end;
end;

procedure TMCPToolBridgeTest.TestOwnToolsStayStrict;
begin
  FServer.AddTool('a', '');
  AddOwn(FAgent.Tools);
  FBridge.AddTools(FAgent.Tools, 'mcp');
  Run('own {}');
  Assert.AreEqual('own!,mcp_a', FSentTools);
end;

procedure TMCPToolBridgeTest.TestStrictInANamespace;
var
  LSkill: TAISkill;
  LLink: TAISkillLink;
begin
  FServer.AddTool('a', '{"type":"text","text":"ok"}');
  LSkill := TAISkill.Create(nil);
  try
    AddOwn(LSkill.Tools);
    FBridge.AddTools(LSkill.Tools, 'mcp');
    LLink := FAgent.Skills.Add;
    LLink.Skill := LSkill;
    LLink.Namespace := 'skill';

    Assert.AreEqual('ok', Run('skill.mcp_a {}'));
    Assert.AreEqual('skill.own!,skill.mcp_a', FSentTools);
  finally
    LSkill.Free;
  end;
end;

procedure TMCPToolBridgeTest.TestCall;
begin
  FServer.AddTool('a.b', '{"type":"text","text":"ok"}');
  FBridge.AddTools(FAgent.Tools, 'mcp');
  Assert.AreEqual('ok;ok', Run('mcp_a_b {"n":3.0,"x":1.5}'#10'mcp_a_b {}'));
  // A server may refuse 3.0 for an integer
  Assert.AreEqual('a.b {"n":3,"x":1.5};a.b', FServer.Calls);
  Assert.AreEqual('done', FAgent.OutputText);
end;

procedure TMCPToolBridgeTest.TestIsError;
begin
  FServer.AddTool('a', '="isError":true,"content":[{"type":"text","text":"No such file"}]');
  FBridge.AddTools(FAgent.Tools, '');
  Assert.AreEqual('{"error":{"type":"EMCPToolError","message":"No such file"}}', Run('a {}'));
  Assert.AreEqual('done', FAgent.OutputText, 'The model goes on');
end;

procedure TMCPToolBridgeTest.TestIsErrorWithoutText;
begin
  FServer.AddTool('a', '="isError":true,"content":[]');
  FBridge.AddTools(FAgent.Tools, '');
  Assert.AreEqual('{"error":{"type":"EMCPToolError","message":"The tool has failed without saying why"}}', Run('a {}'));
end;

procedure TMCPToolBridgeTest.TestErrorOfTheServer;
begin
  FServer.AddTool('a', '!Unknown tool');
  FBridge.AddTools(FAgent.Tools, '');
  Assert.Contains(Run('a {}'), 'Unknown tool');
  Assert.AreEqual('done', FAgent.OutputText, 'The model goes on');
end;

procedure TMCPToolBridgeTest.TestRefusedCall;
begin
  FServer.AddTool('delete', '{"type":"text","text":"deleted"}');
  FBridge.AddTools(FAgent.Tools, 'mcp');
  FRefused := 'mcp_delete';
  FAgent.OnToolCall := Refuse;
  Assert.AreEqual('The user has refused this call.', Run('mcp_delete {"id":1}'));
  Assert.AreEqual('', FServer.Calls, 'The server must not know');
  Assert.AreEqual('done', FAgent.OutputText, 'The model goes on');
end;

procedure TMCPToolBridgeTest.TestRefusedCallBesideAnAllowedOne;
begin
  FServer.AddTool('delete', '{"type":"text","text":"deleted"}');
  FServer.AddTool('list', '{"type":"text","text":"listed"}');
  FBridge.AddTools(FAgent.Tools, 'mcp');
  FRefused := 'mcp_delete';
  FAgent.OnToolCall := Refuse;
  Assert.AreEqual('The user has refused this call.;listed', Run('mcp_delete {}'#10'mcp_list {}'));
  Assert.AreEqual('list', FServer.Calls);
end;

procedure TMCPToolBridgeTest.TestCancelBeforeTheCall;
begin
  FServer.AddTool('a', '');
  FBridge.AddTools(FAgent.Tools, '');
  FAgent.OnToolCall := CancelAgent;
  FAgent.Execute('a {}');
  Assert.IsTrue(FAgent.State = TAIAgentState.Cancelled);
  Assert.AreEqual('', FServer.Calls);
end;

procedure TMCPToolBridgeTest.TestCancelDuringTheCall(AAbortsNeeded: Integer);
begin
  FServer.AddTool(TFakeServer.HANG, '{"type":"text","text":"late"}');
  FServer.AbortsNeeded := AAbortsNeeded;
  FBridge.AddTools(FAgent.Tools, '');
  RunAndCancel;
  Assert.IsTrue(FServer.Interrupted, 'The agent has waited for the server');
  Assert.IsTrue(FAgent.State = TAIAgentState.Cancelled);
  Assert.AreEqual('', Results(FAgent), 'A cancel is not an answer');
end;

procedure TMCPToolBridgeTest.TestCallAfterACancel;
var
  LThread: TThread;
begin
  FServer.AddTool(TFakeServer.HANG, '{"type":"text","text":"late"}');
  FBridge.AddTools(FAgent.Tools, '');
  RunAndCancel;

  // A cancel only reaches a call that is running, so this one lasts longer than the wait between two cancels
  FServer.HangAgain;
  LThread := TThread.CreateAnonymousThread(
    procedure
    begin
      FServer.Hanging.WaitFor(TFakeServer.MAX_HANG);
      Sleep(300);
      FServer.Release;
    end);
  LThread.FreeOnTerminate := False;
  try
    LThread.Start;
    Assert.AreEqual('late', Run('hang {}'));
    LThread.WaitFor;
  finally
    LThread.Free;
  end;
  Assert.AreEqual(0, FServer.Aborts, 'The cancel has not stopped');
end;

procedure TMCPToolBridgeTest.TestCancelOfAnotherAgent;
var
  LAgent: TAIChatAgent;
  LRunning, LWaiting: TThread;
begin
  FServer.AddTool(TFakeServer.HANG, '{"type":"text","text":"late"}');
  FServer.AddTool('a', '');
  FBridge.AddTools(FAgent.Tools, '');
  LRunning := nil;
  LWaiting := nil;
  LAgent := NewAgent;
  try
    FBridge.AddTools(LAgent.Tools, '');
    LRunning := TThread.CreateAnonymousThread(
      procedure
      begin
        FAgent.Execute('hang {}');
      end);
    LRunning.FreeOnTerminate := False;
    LRunning.Start;
    Assert.IsTrue(FServer.Hanging.WaitFor(TFakeServer.MAX_HANG) = wrSignaled);

    // This one waits for the call of the other: its cancel must not end it
    LWaiting := TThread.CreateAnonymousThread(
      procedure
      begin
        LAgent.Execute('a {}');
      end);
    LWaiting.FreeOnTerminate := False;
    LWaiting.Start;
    Sleep(100);
    LAgent.Cancel;
    Sleep(200);
    FServer.Release;
    LRunning.WaitFor;
    LWaiting.WaitFor;

    Assert.AreEqual(0, FServer.Aborts);
    Assert.AreEqual('late', Results(FAgent));
    Assert.IsTrue(LAgent.State = TAIAgentState.Cancelled);
    Assert.AreEqual('hang', FServer.Calls);
  finally
    // The threads end by themselves, also when an assertion has failed
    FServer.Release;
    LRunning.Free;
    LWaiting.Free;
    LAgent.Free;
  end;
end;

{ TMCPResourceToolsTest }

procedure TMCPResourceToolsTest.AddTools;
begin
  FBridge.ResourceTools := True;
  FBridge.AddTools(FAgent.Tools, 's');
end;

function TMCPResourceToolsTest.Read(const AUri: string): string;
begin
  Result := Run('s_read_resource {"uri":"' + AUri + '"}');
end;

procedure TMCPResourceToolsTest.TestOff;
begin
  FServer.AddTool('a', '');
  FServer.AddResource('a://b', '');
  Assert.AreEqual(1, FBridge.AddTools(FAgent.Tools, 's'));
  Assert.AreEqual('s_a', Names(FAgent));
end;

procedure TMCPResourceToolsTest.TestTools;
var
  LName: string;
  LRead: TAICustomTool;
begin
  FServer.AddTool('a', '{"type":"text","text":"ok"}');
  FBridge.ResourceTools := True;
  Assert.AreEqual(3, FBridge.AddTools(FAgent.Tools, 's'));
  Assert.AreEqual('s_a,s_list_resources,s_read_resource', Names(FAgent));

  LRead := FAgent.Tools.FindTool('s_read_resource');
  Assert.IsTrue(FBridge.TryGetMCPName(LRead, LName));
  Assert.AreEqual('read_resource', LName);
  Assert.IsTrue(FBridge.IsResourceTool(LRead));
  Assert.IsFalse(FBridge.IsResourceTool(FAgent.Tools.FindTool('s_a')));
  Assert.IsFalse(FBridge.IsResourceTool(AddOwn(FAgent.Tools)));

  Assert.AreEqual('ok', Run('s_a {}'));
  Assert.AreEqual('s_a,s_list_resources,s_read_resource,own!', FSentTools, 'Not strict');
  Assert.Contains(FSentSchemas, '"required":["uri"]');
end;

procedure TMCPResourceToolsTest.TestServerWithoutTools;
begin
  FServer.AddResource('a://b', '{"uri":"a://b","text":"one"}');
  AddTools;
  Assert.AreEqual('one', Read('a://b'));
end;

procedure TMCPResourceToolsTest.TestServerWithTheSameName;
var
  LOurs: string;
begin
  FServer.AddTool('read_resource', '{"type":"text","text":"of the server"}');
  FServer.AddResource('a://b', '{"uri":"a://b","text":"of the bridge"}');
  AddTools;
  LOurs := FAgent.Tools.Functions[2].Name;
  Assert.StartsWith('s_read_resource_', LOurs);
  Assert.IsFalse(FBridge.IsResourceTool(FAgent.Tools.FindTool('s_read_resource')));
  Assert.IsTrue(FBridge.IsResourceTool(FAgent.Tools.FindTool(LOurs)));
  Assert.AreEqual('of the server;of the bridge', Run('s_read_resource {}'#10 + LOurs + ' {"uri":"a://b"}'));
end;

procedure TMCPResourceToolsTest.TestPrefixInUseAddsNothing;
begin
  AddOwn(FAgent.Tools).Name := 's_read_resource';
  FServer.AddTool('a', '');
  Assert.WillRaise(AddTools, EMCPToolBridgeError);
  Assert.AreEqual('s_read_resource', Names(FAgent));
end;

procedure TMCPResourceToolsTest.TestRemoveTools;
begin
  FServer.AddTool('a', '');
  AddTools;
  AddOwn(FAgent.Tools);
  FBridge.RemoveTools(FAgent.Tools);
  Assert.AreEqual('own', Names(FAgent));

  FBridge.ResourceTools := False;
  FBridge.AddTools(FAgent.Tools, 's');
  Assert.AreEqual('own,s_a', Names(FAgent));
end;

procedure TMCPResourceToolsTest.TestList;
begin
  FServer.AddResource('a://b', '', ',"mimeType":"text/plain","description":"What it is"');
  FServer.AddResource('ui://page', '');
  FServer.AddResource('a://c', '');
  FServer.AddTemplate('a://{id}');
  FServer.AddTemplate('UI://{id}');
  AddTools;
  Assert.AreEqual('{"resources":[{"name":"r","uri":"a://b","mimeType":"text/plain","description":"What it is"},' +
    '{"name":"r","uri":"a://c"}],"templates":[{"name":"t","uriTemplate":"a://{id}"}]}',
    Run('s_list_resources {}').Replace('\/', '/'));
end;

procedure TMCPResourceToolsTest.TestListWithoutResources;
begin
  AddTools;
  Assert.AreEqual('{"resources":[],"templates":[]}', Run('s_list_resources {}'));
end;

procedure TMCPResourceToolsTest.TestListWithoutTemplates;
begin
  FServer.AddResource('a:b', '');
  AddTools;
  Assert.AreEqual('{"resources":[{"name":"r","uri":"a:b"}],"templates":[]}', Run('s_list_resources {}'));
end;

procedure TMCPResourceToolsTest.TestListOverTheLimit;
begin
  // The third one would have room, but the list has no holes
  FServer.AddResource('a:1', '');
  FServer.AddResource('a:2', '', ',"description":"' + StringOfChar('x', 50000) + '"');
  FServer.AddResource('a:3', '');
  FServer.AddTemplate('a:{id}');
  AddTools;
  Assert.AreEqual('{"resources":[{"name":"r","uri":"a:1"}],"templates":[],' +
    '"note":"The list is not complete: 3 more are left out, because there is no room for them"}', Run('s_list_resources {}'));
end;

procedure TMCPResourceToolsTest.TestListWithALowLimitForTheReads;
begin
  // Without the URIs the model would guess them
  FServer.AddResource('a:1', '');
  FBridge.MaxResourceText := 1;
  AddTools;
  Assert.AreEqual('{"resources":[{"name":"r","uri":"a:1"}],"templates":[]}', Run('s_list_resources {}'));
end;

procedure TMCPResourceToolsTest.TestText;
begin
  FServer.AddResource('a://b', '{"uri":"a://b","text":"one"}');
  AddTools;
  Assert.AreEqual('one', Read('a://b'));
  Assert.AreEqual('read a://b', FServer.Calls);
  Assert.AreEqual('done', FAgent.OutputText);
end;

procedure TMCPResourceToolsTest.TestMoreContents;
begin
  FServer.AddResource('a://b', '{"uri":"a://b","text":"one"},{"uri":"a://c","text":"two"}');
  AddTools;
  Assert.AreEqual('one+two', Read('a://b'));
end;

procedure TMCPResourceToolsTest.TestBinary;
begin
  FServer.AddResource('a://b', '{"uri":"a://b","mimeType":"image/png","blob":"AQID"},{"uri":"a://b","blob":"AQID"}');
  AddTools;
  Assert.AreEqual(Format(NOT_GIVEN, ['image/png']) + '+' + Format(NOT_GIVEN, ['unknown']), Read('a://b'));
end;

procedure TMCPResourceToolsTest.TestImage;
begin
  FServer.AddResource('a://b', '{"uri":"a://b","mimeType":"image/png","blob":"AQID"}');
  FBridge.TakesImages := True;
  // An image is not text
  FBridge.MaxResourceText := 1;
  AddTools;
  Assert.AreEqual('Image image/png 010203', Read('a://b'));
end;

procedure TMCPResourceToolsTest.TestEmpty(const AContents: string);
begin
  FServer.AddResource('a://b', AContents);
  AddTools;
  Assert.AreEqual('(the resource is empty)', Read('a://b'));
end;

procedure TMCPResourceToolsTest.TestUnknownUri;
begin
  AddTools;
  Assert.Contains(Read('a:gone'), 'There is no a:gone');
  Assert.AreEqual('done', FAgent.OutputText, 'The model goes on');
end;

procedure TMCPResourceToolsTest.TestNoUri(const AArguments: string);
begin
  AddTools;
  Assert.Contains(Run('s_read_resource ' + AArguments), 'EMCPToolError');
  Assert.AreEqual('', FServer.Calls);
end;

procedure TMCPResourceToolsTest.TestLimit(AMax: Integer; const AExpected: string);
begin
  FServer.AddResource('a://b', '{"uri":"a://b","text":"12345"}');
  FBridge.MaxResourceText := AMax;
  AddTools;
  // A comma would end the argument of the test case
  Assert.AreEqual(AExpected.Replace(';', ','), Read('a://b'));
end;

procedure TMCPResourceToolsTest.TestLimitOfMoreContents;
begin
  // One limit for all of them
  FServer.AddResource('a://b', '{"uri":"a://b","text":"123"},{"uri":"a://c","text":"456"},{"uri":"a://d","text":"789"}');
  FBridge.MaxResourceText := 5;
  AddTools;
  Assert.AreEqual('123+45+(cut here: these are the first 2 characters of 3, and you cannot be given the others)+' +
    '(the text of a://d, 3 characters, is left out: there is no room for it)', Read('a://b'));
end;

procedure TMCPResourceToolsTest.TestLimitInsideACharacter;
begin
  // The escape of a character made of two
  FServer.AddResource('a://b', '{"uri":"a://b","text":"1\uD83D\uDE002"}');
  FBridge.MaxResourceText := 2;
  AddTools;
  Assert.StartsWith('1+(cut here: these are the first 1 characters of 4', Read('a://b'));
end;

procedure TMCPResourceToolsTest.TestRefused;
begin
  FServer.AddResource('a://b', '{"uri":"a://b","text":"one"}');
  AddTools;
  FRefused := 's_read_resource';
  FAgent.OnToolCall := Refuse;
  Assert.AreEqual('The user has refused this call.', Read('a://b'));
  Assert.AreEqual('', FServer.Calls, 'The server must not know');
end;

procedure TMCPResourceToolsTest.TestCancel;
begin
  FServer.AddResource(TFakeServer.HANG, '{"uri":"hang","text":"late"}');
  AddTools;
  RunAndCancel('s_read_resource {"uri":"hang"}');
  Assert.IsTrue(FServer.Interrupted, 'The agent has waited for the server');
  Assert.IsTrue(FAgent.State = TAIAgentState.Cancelled);
  Assert.AreEqual('', Results(FAgent), 'A cancel is not an answer');
end;

{ TMCPAgentMessagesTest }

function TMCPAgentMessagesTest.Turn(const AText: string; AFromModel: Boolean): TMCPModelTurn;
begin
  Result := Default(TMCPModelTurn);
  Result.FromModel := AFromModel;
  Result.Add(TMCPModelPart.Create(AText));
end;

function TMCPAgentMessagesTest.Messages: string;
var
  LMessage: TAIMessage;
begin
  Result := '';
  if not Assigned(FAgent.Session) then
    Exit;
  for LMessage in FAgent.Session.Messages do
  begin
    if Result <> '' then
      Result := Result + ';';
    case LMessage.Role of
      TAIMessageRole.User: Result := Result + 'user:';
      TAIMessageRole.Assistant: Result := Result + 'assistant:';
    else
      Result := Result + 'other:';
    end;
    Result := Result + LMessage.GetText;
  end;
end;

procedure TMCPAgentMessagesTest.TestOneTurn;
begin
  AddOwn(FAgent.Tools);
  TMCPAgentMessages.Add(FAgent, [Turn('own {}')]);
  Assert.AreEqual('', Messages);
  FAgent.Execute('');
  // The model has done what the turn says
  Assert.AreEqual('user:own {};assistant:;other:own;assistant:done', Messages);
end;

procedure TMCPAgentMessagesTest.TestTurnsBeforeTheLast;
begin
  AddOwn(FAgent.Tools);
  TMCPAgentMessages.Add(FAgent, [Turn('Look'), Turn('Sure', True), Turn('own {}')]);
  FAgent.Execute('');
  Assert.AreEqual('user:Look;assistant:Sure;user:own {};assistant:;other:own;assistant:done', Messages);
end;

procedure TMCPAgentMessagesTest.TestInTheMiddleOfASession;
begin
  AddOwn(FAgent.Tools);
  FAgent.Execute('own {}');
  TMCPAgentMessages.Add(FAgent, [Turn('Look'), Turn('Sure', True), Turn('Go')]);
  Assert.AreEqual('user:own {};assistant:;other:own;assistant:done;user:Look;assistant:Sure', Messages);
end;

procedure TMCPAgentMessagesTest.TestInputsAreReplaced;
begin
  FAgent.Inputs.AddText('old');
  TMCPAgentMessages.Add(FAgent, [Turn('new')]);
  Assert.AreEqual(1, FAgent.Inputs.Count);
  Assert.AreEqual('new', FAgent.Inputs[0].Text);
end;

procedure TMCPAgentMessagesTest.TestImage;
var
  LTurn: TMCPModelTurn;
begin
  LTurn := Turn('Look');
  LTurn.Add(TMCPModelPart.Binary('IMAGE/PNG', 'AQID'));
  TMCPAgentMessages.Add(FAgent, [LTurn, Turn('Sure', True), LTurn]);
  Assert.AreEqual(2, FAgent.Inputs.Count);
  Assert.AreEqual(TAIContentKind.Image, FAgent.Inputs[1].Kind);
  Assert.AreEqual('image/png', FAgent.Inputs[1].MimeType);
  Assert.AreEqual<Int64>(3, FAgent.Inputs[1].Stream.Size);
  Assert.AreEqual(TAIContentKind.Image, FAgent.Session.Messages[0].Contents[1].Kind);
end;

procedure TMCPAgentMessagesTest.TestNoTurns;
begin
  Assert.WillRaise(
    procedure
    begin
      TMCPAgentMessages.Add(FAgent, []);
    end, EMCPAgentMessagesError);
end;

procedure TMCPAgentMessagesTest.TestLastTurnOfTheModel;
begin
  FAgent.Inputs.AddText('old');
  Assert.WillRaise(
    procedure
    begin
      TMCPAgentMessages.Add(FAgent, [Turn('Look'), Turn('Sure', True)]);
    end, EMCPAgentMessagesError);
  Assert.AreEqual('', Messages);
  Assert.AreEqual('old', FAgent.Inputs[0].Text);
end;

initialization
  TDUnitX.RegisterTestFixture(TMCPMapContentsTest);
  TDUnitX.RegisterTestFixture(TMCPToolBridgeTest);
  TDUnitX.RegisterTestFixture(TMCPResourceToolsTest);
  TDUnitX.RegisterTestFixture(TMCPAgentMessagesTest);

end.
