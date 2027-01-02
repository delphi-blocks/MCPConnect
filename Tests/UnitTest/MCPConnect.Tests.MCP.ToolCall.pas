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
    unless it comes from a client the tool uses. That one, and any other
    exception, is a result with isError;
  * the "optional" and "default" tags of a parameter, a required argument that
    is missing, and a disabled tool.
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

  TToolCallLevel = (Low, High);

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

    [McpTool('options', 'Parameters that can be left out')]
    function Options(
      [McpParam('name', 'Required')] const AName: string;
      [McpParam('other', 'Required too')] AOther: Integer;
      [McpParam('limit', 'A default', 'default=42')] ALimit: Integer;
      [McpParam('ratio', 'A default', 'default=1.5')] ARatio: Double;
      [McpParam('loud', 'A default', 'default=true')] ALoud: Boolean;
      [McpParam('level', 'A default', 'default=High')] ALevel: TToolCallLevel;
      [McpParam('list', 'A default', 'default="a,b"')] const AList: string;
      [McpParam('text', 'Optional', 'optional')] const AText: string;
      [McpParam('flag', 'Optional', 'optional')] AFlag: Boolean;
      [McpParam('points', 'Optional', 'optional')] const APoints: TArray<TToolCallPoint>;
      [McpParam('person', 'Optional', 'optional')] APerson: TToolCallPerson
    ): string;

    [McpTool('off', 'Not there', 'disabled')]
    function Off: string;

    function Bad(AValue: Integer): string;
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
    ///   What comes out of the call when the tool raises AError: the class, the code, the message and the data, or
    ///   "isError" and the text when it is a result.
    /// </summary>
    function ErrorOf(const AError: string): string;
    function ErrorOfCall(const AName, AArgumentsJSON: string): string;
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
    procedure TestErrorOfAClient_IsOfTheTool;
    [Test]
    procedure TestOtherException_IsOfTheTool;
    [Test]
    procedure TestAccessViolation_KeepsItsAddressesPrivate;

    [Test]
    procedure TestOptionalArguments_GetTheirDefaults;
    [Test]
    procedure TestOptionalArguments_NullIsTheDefault;
    [Test]
    procedure TestOptionalArguments_AreUsedWhenSent;
    [Test]
    procedure TestMissingRequiredArguments_AreAllNamed;
    [Test]
    procedure TestInputSchema_HasRequiredAndDefaults;
    [Test]
    procedure TestHandWrittenSchema_IsFollowed;
    [Test]
    procedure TestInvalidDefault_RaisesAtRegistration;

    [Test]
    procedure TestDisabledTool_IsNotFound;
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
  if AError = 'violation' then
    raise EAccessViolation.Create('Access violation at address 0092BE47');
  raise EArgumentException.Create('Not good');
end;

function TToolCallService.Options(const AName: string; AOther, ALimit: Integer; ARatio: Double;
  ALoud: Boolean; ALevel: TToolCallLevel; const AList, AText: string; AFlag: Boolean;
  const APoints: TArray<TToolCallPoint>; APerson: TToolCallPerson): string;
begin
  Result := Format('%s %d %d %s %s %d [%s] [%s] %s %d %s', [AName, AOther, ALimit,
    FloatToStr(ARatio, TFormatSettings.Invariant), BoolToStr(ALoud, True), Ord(ALevel), AList, AText,
    BoolToStr(AFlag, True), Length(APoints), BoolToStr(Assigned(APerson), True)]);
end;

function TToolCallService.Off: string;
begin
  Result := 'off';
end;

function TToolCallService.Bad(AValue: Integer): string;
begin
  Result := AValue.ToString;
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
begin
  Result := ErrorOfCall('raises', Format('{"error":"%s"}', [AError]));
end;

function TMCPToolCallTest.ErrorOfCall(const AName, AArgumentsJSON: string): string;
var
  LData: TJSONObject;
  LResult: TCallToolResult;
begin
  Result := 'no error';
  try
    LResult := CallTool(AName, AArgumentsJSON);
    try
      if LResult.IsError.GetValueOrDefault(False) then
        Result := 'isError ' + (LResult.Content[0] as TTextContent).Text;
    finally
      LResult.Free;
    end;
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
  Assert.AreEqual('isError Unsupported version', ErrorOf('remote'));
end;

procedure TMCPToolCallTest.TestErrorOfAClient_IsOfTheTool;
begin
  Assert.AreEqual('isError No answer', ErrorOf('client'));
end;

procedure TMCPToolCallTest.TestOtherException_IsOfTheTool;
begin
  Assert.AreEqual('isError Not good', ErrorOf('other'));
end;

procedure TMCPToolCallTest.TestAccessViolation_KeepsItsAddressesPrivate;
begin
  Assert.AreEqual('isError ' + SJRPCUnexpectedError, ErrorOf('violation'));
end;

procedure TMCPToolCallTest.TestOptionalArguments_GetTheirDefaults;
begin
  Assert.AreEqual('n 1 42 1.5 True 1 [a,b] [] False 0 False',
    CallToolText('options', '{"name":"n","other":1}'));
end;

procedure TMCPToolCallTest.TestOptionalArguments_NullIsTheDefault;
begin
  Assert.AreEqual('n 1 42 1.5 True 1 [a,b] [] False 0 False',
    CallToolText('options', '{"name":"n","other":1,"limit":null,"level":null,"list":null}'));
end;

procedure TMCPToolCallTest.TestOptionalArguments_AreUsedWhenSent;
begin
  Assert.AreEqual('n 1 0 2 False 0 [] [t] True 1 True',
    CallToolText('options', '{"name":"n","other":1,"limit":0,"ratio":2,"loud":false,"level":"low","list":"",' +
      '"text":"t","flag":true,"points":[{"x":1,"y":2,"z":3}],"person":{"firstName":"Ada","birthYear":1815}}'));
end;

procedure TMCPToolCallTest.TestMissingRequiredArguments_AreAllNamed;
begin
  Assert.AreEqual('isError ' + Format(SMCPMissingArgumentsFmt, ['name, other']), ErrorOfCall('options', '{"limit":1}'));
end;

procedure TMCPToolCallTest.TestInputSchema_HasRequiredAndDefaults;
var
  LSchema, LProps: TJSONObject;
begin
  LSchema := FConfig.Tools.Registry['options'].InputSchema;
  LProps := LSchema.GetValue('properties') as TJSONObject;

  Assert.AreEqual('["name","other"]', LSchema.GetValue('required').ToJSON);
  Assert.AreEqual('42', LProps.GetValue<TJSONObject>('limit').GetValue('default').ToJSON);
  Assert.AreEqual('1.5', LProps.GetValue<TJSONObject>('ratio').GetValue('default').ToJSON);
  Assert.AreEqual('true', LProps.GetValue<TJSONObject>('loud').GetValue('default').ToJSON);
  Assert.AreEqual('"high"', LProps.GetValue<TJSONObject>('level').GetValue('default').ToJSON);
  Assert.AreEqual('"a,b"', LProps.GetValue<TJSONObject>('list').GetValue('default').ToJSON);
  Assert.IsNull(LProps.GetValue<TJSONObject>('text').GetValue('default'));
end;

procedure TMCPToolCallTest.TestHandWrittenSchema_IsFollowed;
begin
  FConfig.Tools.Registry['person_label'].ExchangeInputSchema(TJSONObject.ParseJSONValue(
    '{"type":"object","properties":{"person":{"type":"object","default":{"firstName":"Bob","birthYear":1900}}}}') as TJSONObject);

  Assert.AreEqual('Bob-1900', CallToolText('person_label', '{}'));
end;

procedure TMCPToolCallTest.TestInvalidDefault_RaisesAtRegistration;
begin
  Assert.WillRaiseWithMessageRegex(
    procedure
    begin
      FConfig.Tools.RegisterTool(TToolCallService, 'Bad', 'bad', '')
        .WithParam('AValue', 'value', '', 'default=many').EndTool;
    end, EMCPException, 'many');
end;

procedure TMCPToolCallTest.TestDisabledTool_IsNotFound;
begin
  Assert.AreEqual('EJRPCInvalidParamsError -32602 ' + Format(SMCPToolNotFound, ['off']), ErrorOfCall('off', '{}'));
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
