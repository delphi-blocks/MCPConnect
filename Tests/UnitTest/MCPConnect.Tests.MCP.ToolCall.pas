{******************************************************************************}
{                                                                              }
{  Delphi MCP Connect Library                                                  }
{                                                                              }
{  Copyright (c) Paolo Rossi <dev@paolorossi.net>                              }
{                Luca Minuti <code@lucaminuti.it>                              }
{  All rights reserved.                                                        }
{                                                                              }
{  https://github.com/delphi-blocks/MCPConnect                                 }
{                                                                              }
{  Licensed under the MIT license                                              }
{                                                                              }
{******************************************************************************}
unit MCPConnect.Tests.MCP.ToolCall;

{
  End-to-end tools/call tests through TMCPToolsApi:

  * structured (record / class) arguments must be bound with the same Neon
    configuration used to generate the inputSchema (camelCase by default), so
    that a client following the schema actually gets its values through;
  * array results must be returned as JSON text content, not as an embedded
    blob (MCP blobs are base64 data); with the "structured" tag the array is
    also the structuredContent;
  * a JSON-RPC error raised by the tool is its answer and goes out as it is,
    unless it comes from a client the tool uses.
}

interface

uses
  System.SysUtils, System.JSON,
  DUnitX.TestFramework,

  JRPC.Classes,
  JRPC.Core,
  MCPConnect.MCP.Server,
  MCPConnect.Configuration.MCP,
  MCPConnect.MCP.Attributes,
  MCPConnect.MCP.Server.Api,
  MCPConnect.MCP.Types.Base,
  MCPConnect.MCP.Types.Errors,
  MCPConnect.MCP.Types.Tool,
  MCPConnect.MCP.Types.Tools;

type
  /// <summary>
  ///   An error a tool raises on purpose, with data of its own.
  /// </summary>
  EToolCallRefused = class(EJRPCInvalidParamsError)
  public
    function CreateErrorData: TJSONObject; override;
  end;

  TToolCallPoint = record
    X: Double;
    Y: Double;
    Z: Double;
  end;

  TToolCallPerson = class
  private
    FFirstName: string;
    FBirthYear: Integer;
  public
    property FirstName: string read FFirstName write FFirstName;
    property BirthYear: Integer read FBirthYear write FBirthYear;
  end;

  TToolCallService = class
  public
    [McpTool('point_sum', 'Sum of the coordinates of a point')]
    function PointSum([McpParam('point', 'A point')] const APoint: TToolCallPoint): Double;

    [McpTool('points_count', 'Number of points and sum of their X')]
    function PointsCount([McpParam('points', 'Points')] const APoints: TArray<TToolCallPoint>): string;

    [McpTool('person_label', 'Label for a person')]
    function PersonLabel([McpParam('person', 'A person')] APerson: TToolCallPerson): string;

    [McpTool('numbers', 'An array result')]
    function Numbers: TArray<Integer>;

    [McpTool('structured_numbers', 'A structured array result', 'structured')]
    function StructuredNumbers: TArray<Integer>;

    [McpTool('raises', 'Raises the error it is asked for')]
    function Raises([McpParam('error', 'Which one')] const AError: string): string;
  end;

  [TestFixture]
  TMCPToolCallTest = class(TObject)
  private
    FServer: TMCPServer;
    FConfig: IMCPConfig;
    FApi: TMCPToolsApi;
    FContext: TJRPCContext;
    FGarbage: IGarbageCollector;

    function CallTool(const AName, AArgumentsJSON: string): TCallToolResult;
    function CallToolText(const AName, AArgumentsJSON: string): string;

    /// <summary>
    ///   What comes out of the call when the tool raises AError: the class, the code, the message and the data.
    /// </summary>
    function ErrorOf(const AError: string): string;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestRecordArgument_CamelCaseKeys_AreBound;
    [Test]
    procedure TestRecordArrayArgument_CamelCaseKeys_AreBound;
    [Test]
    procedure TestClassArgument_CamelCaseKeys_AreBound;
    [Test]
    procedure TestInputSchema_UsesCamelCaseMembers;
    [Test]
    procedure TestArrayResult_IsJSONTextContent;
    [Test]
    procedure TestStructuredArrayResult_IsTextAndStructuredContent;

    [Test]
    procedure TestErrorOfTheTool_KeepsItsCodeAndData;
    [Test]
    procedure TestErrorOfTheProtocol_KeepsItsCode;
    [Test]
    procedure TestCancellation_IsNotAnError;
    [Test]
    procedure TestErrorOfAnotherServer_IsNotOfThisOne;
    [Test]
    procedure TestErrorOfAClient_IsWrapped;
    [Test]
    procedure TestOtherException_IsWrapped;
  end;

implementation

{ EToolCallRefused }

function EToolCallRefused.CreateErrorData: TJSONObject;
begin
  Result := TJSONObject.Create;
  Result.AddPair('why', 'closed');
end;

{ TToolCallService }

function TToolCallService.Raises(const AError: string): string;
begin
  if AError = 'refused' then
    raise EToolCallRefused.Create('Not today');
  if AError = 'capability' then
    raise EMCPMissingRequiredClientCapabilityError.CreateForCapabilities([TMCPClientCapability.Sampling]);
  if AError = 'cancelled' then
    raise EMCPRequestCancelled.Create('Enough');
  if AError = 'remote' then
    raise EJRPCRemoteError.Create(-32022, 'Unsupported version', nil);
  if AError = 'client' then
    raise EJRPCClientError.Create('No answer');
  raise EArgumentException.Create('Not good');
end;

function TToolCallService.PointSum(const APoint: TToolCallPoint): Double;
begin
  Result := APoint.X + APoint.Y + APoint.Z;
end;

function TToolCallService.PointsCount(const APoints: TArray<TToolCallPoint>): string;
var
  LSum: Double;
  LPoint: TToolCallPoint;
begin
  LSum := 0;
  for LPoint in APoints do
    LSum := LSum + LPoint.X;
  Result := Format('%d:%d', [Length(APoints), Round(LSum)]);
end;

function TToolCallService.PersonLabel(APerson: TToolCallPerson): string;
begin
  Result := Format('%s-%d', [APerson.FirstName, APerson.BirthYear]);
end;

function TToolCallService.Numbers: TArray<Integer>;
begin
  Result := [1, 2, 3];
end;

function TToolCallService.StructuredNumbers: TArray<Integer>;
begin
  Result := [4, 5];
end;

{ TMCPToolCallTest }

procedure TMCPToolCallTest.Setup;
begin
  FServer := TMCPServer.Create(nil);
  FConfig := FServer.Plugin.Configure<IMCPConfig>;
  FConfig.Tools.RegisterClass(TToolCallService);

  FGarbage := TGarbageCollector.Create;
  FContext := TJRPCContext.Create;
  FContext.AddContent(TObject(FGarbage));
  FContext.AddContent(FServer.GetConfiguration<TMCPConfig>);

  FApi := TMCPToolsApi.Create;
  FContext.Inject(FApi);
end;

procedure TMCPToolCallTest.TearDown;
begin
  FApi.Free;
  FContext.Free;
  FGarbage := nil;
  FConfig := nil;
  FServer.Free;
end;

function TMCPToolCallTest.CallTool(const AName, AArgumentsJSON: string): TCallToolResult;
var
  LParams: TCallToolRequestParams;
  LResult: TBaseResult;
begin
  LParams := TCallToolRequestParams.Create;
  try
    LParams.Name := AName;
    LParams.Arguments.Free;
    LParams.Arguments := TJSONObject.ParseJSONValue(AArgumentsJSON) as TJSONObject;
    LResult := FApi.CallTool(LParams);
  finally
    LParams.Free;
  end;
  if not (LResult is TCallToolResult) then
  begin
    LResult.Free;
    Assert.Fail('Expected a TCallToolResult');
  end;
  Result := TCallToolResult(LResult);
end;

function TMCPToolCallTest.CallToolText(const AName, AArgumentsJSON: string): string;
var
  LResult: TCallToolResult;
begin
  LResult := CallTool(AName, AArgumentsJSON);
  try
    Assert.AreEqual(1, LResult.Content.Count);
    Assert.IsTrue(LResult.Content[0] is TTextContent,
      'Expected text content, got ' + LResult.Content[0].ClassName);
    Result := TTextContent(LResult.Content[0]).Text;
  finally
    LResult.Free;
  end;
end;

function TMCPToolCallTest.ErrorOf(const AError: string): string;
var
  LData: TJSONObject;
begin
  Result := 'no error';
  try
    CallTool('raises', Format('{"error":"%s"}', [AError])).Free;
  except
    on E: EJRPCException do
    begin
      Result := Format('%s %d %s', [E.ClassName, E.Code, E.Message]);
      LData := E.CreateErrorData;
      if Assigned(LData) then
        Result := Result + ' ' + LData.ToJSON;
      LData.Free;
    end;
  end;
end;

procedure TMCPToolCallTest.TestErrorOfTheTool_KeepsItsCodeAndData;
begin
  Assert.AreEqual('EToolCallRefused -32602 Not today {"why":"closed"}', ErrorOf('refused'));
end;

procedure TMCPToolCallTest.TestErrorOfTheProtocol_KeepsItsCode;
begin
  // The data tells the client what it has to declare: wrapped, it would be lost
  Assert.StartsWith('EMCPMissingRequiredClientCapabilityError -32021 ', ErrorOf('capability'));
  Assert.Contains(ErrorOf('capability'), '{"requiredCapabilities":{"sampling":');
end;

procedure TMCPToolCallTest.TestCancellation_IsNotAnError;
begin
  Assert.StartsWith('EMCPRequestCancelled ', ErrorOf('cancelled'));
end;

procedure TMCPToolCallTest.TestErrorOfAnotherServer_IsNotOfThisOne;
begin
  // -32022 would have the caller negotiate the version again, with a server that has nothing to do with it
  Assert.AreEqual('EJRPCException -32603 ' + Format(SMCPToolCallError, ['EJRPCRemoteError', 'Unsupported version']),
    ErrorOf('remote'));
end;

procedure TMCPToolCallTest.TestErrorOfAClient_IsWrapped;
begin
  Assert.AreEqual('EJRPCException -32603 ' + Format(SMCPToolCallError, ['EJRPCClientError', 'No answer']), ErrorOf('client'));
end;

procedure TMCPToolCallTest.TestOtherException_IsWrapped;
begin
  Assert.AreEqual('EJRPCException -32603 ' + Format(SMCPToolCallError, ['EArgumentException', 'Not good']), ErrorOf('other'));
end;

procedure TMCPToolCallTest.TestRecordArgument_CamelCaseKeys_AreBound;
begin
  // Before the fix the keys were matched case-sensitively against "X", "Y",
  // "Z": every coordinate silently stayed 0
  Assert.AreEqual('6', CallToolText('point_sum', '{"point": {"x": 1, "y": 2, "z": 3}}'));
end;

procedure TMCPToolCallTest.TestRecordArrayArgument_CamelCaseKeys_AreBound;
begin
  Assert.AreEqual('2:11', CallToolText('points_count',
    '{"points": [{"x": 1, "y": 0, "z": 0}, {"x": 10, "y": 0, "z": 0}]}'));
end;

procedure TMCPToolCallTest.TestClassArgument_CamelCaseKeys_AreBound;
begin
  Assert.AreEqual('Ada-1815', CallToolText('person_label',
    '{"person": {"firstName": "Ada", "birthYear": 1815}}'));
end;

procedure TMCPToolCallTest.TestInputSchema_UsesCamelCaseMembers;
var
  LTool: TMCPTool;
  LSchema: string;
begin
  LTool := FServer.GetConfiguration<TMCPConfig>.Tools.Registry['person_label'];
  LSchema := LTool.InputSchema.ToJSON;
  Assert.Contains(LSchema, '"firstName"');
  Assert.Contains(LSchema, '"birthYear"');
end;

procedure TMCPToolCallTest.TestArrayResult_IsJSONTextContent;
begin
  Assert.AreEqual('[1,2,3]', CallToolText('numbers', '{}'));
end;

procedure TMCPToolCallTest.TestStructuredArrayResult_IsTextAndStructuredContent;
var
  LResult: TCallToolResult;
begin
  LResult := CallTool('structured_numbers', '{}');
  try
    Assert.AreEqual(1, LResult.Content.Count);
    Assert.IsTrue(LResult.Content[0] is TTextContent,
      'Expected text content, got ' + LResult.Content[0].ClassName);
    Assert.AreEqual('[4,5]', TTextContent(LResult.Content[0]).Text);
    Assert.IsNotNull(LResult.StructuredContent);
    Assert.AreEqual('[4,5]', LResult.StructuredContent.ToJSON);
  finally
    LResult.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TMCPToolCallTest);

end.
