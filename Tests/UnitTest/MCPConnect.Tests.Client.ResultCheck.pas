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
///   TMCPResultCheck: a result against the outputSchema of its tool, and what cannot be checked.
/// </summary>
unit MCPConnect.Tests.Client.ResultCheck;

interface

uses
  System.SysUtils, System.JSON,

  DUnitX.TestFramework,

  MCPConnect.Client.ResultCheck,
  MCPConnect.MCP.Types.Tool,
  MCPConnect.MCP.Types.Tools;

type
  [TestFixture]
  TMCPResultCheckTest = class
  private
    FTool: TMCPTool;
    FResult: TCallToolResult;

    /// <summary>
    ///   Checks AStructured, '' for none, against ASchema.
    /// </summary>
    function Check(const ASchema, AStructured: string): TMCPResultCheck;

    procedure CheckState(AExpected: TMCPResultCheckState; const ACheck: TMCPResultCheck);
    procedure CheckNotChecked(const ASchema, AStructured, AReason: string);
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestMatches;
    [Test]
    procedure TestEveryErrorIsReported;
    [Test]
    procedure TestErrorOfTheWholeValue;
    [Test]
    [TestCase('Array', '{"type":"array","items":{"type":"integer"}}|[1,2]', '|')]
    [TestCase('String', '{"type":"string"}|"a"', '|')]
    [TestCase('Number', '{"type":"number"}|1.5', '|')]
    [TestCase('Boolean', '{"type":"boolean"}|false', '|')]
    [TestCase('Null', '{"type":"null"}|null', '|')]
    procedure TestAnyJSONValue(const ASchema, AStructured: string);
    [Test]
    procedure TestNoStructuredContent;
    [Test]
    procedure TestNoSchema;
    [Test]
    procedure TestNilSchema;
    [Test]
    procedure TestIsErrorIsNotChecked;
    [Test]
    procedure TestIsErrorFalseIsChecked;
    [Test]
    procedure TestUnsupportedKeyword;
    [Test]
    procedure TestRemoteRef;
    [Test]
    procedure TestRefToNothing;
    [Test]
    procedure TestErrorsBeforeAnUnusableRefAreDropped;
    [Test]
    procedure TestNothingIsTakenOrChanged;
    [Test]
    procedure TestThroughTheClient;
  end;

implementation

uses
  JRPC.Connection,

  MCPConnect.Client,
  MCPConnect.Tests.Client.Listener;

const
  ITEM = '{"type":"object","properties":{"code":{"type":"string"},"quantity":{"type":"integer","minimum":0}},' +
    '"required":["code","quantity"]}';

{ TMCPResultCheckTest }

procedure TMCPResultCheckTest.Setup;
begin
  FTool := TMCPTool.Create;
  FResult := TCallToolResult.Create;
end;

procedure TMCPResultCheckTest.TearDown;
begin
  FResult.Free;
  FTool.Free;
end;

function TMCPResultCheckTest.Check(const ASchema, AStructured: string): TMCPResultCheck;
begin
  FTool.ExchangeOutputSchema(TJSONObject.ParseJSONValue(ASchema) as TJSONObject);
  FreeAndNil(FResult.StructuredContent);
  if AStructured <> '' then
    FResult.StructuredContent := TJSONObject.ParseJSONValue(AStructured);
  Result := TMCPResultCheck.Run(FTool, FResult);
end;

procedure TMCPResultCheckTest.CheckState(AExpected: TMCPResultCheckState; const ACheck: TMCPResultCheck);
begin
  Assert.AreEqual<TMCPResultCheckState>(AExpected, ACheck.State);
  Assert.AreEqual(AExpected = TMCPResultCheckState.Differs, Length(ACheck.Errors) > 0, 'Errors');
  Assert.AreEqual(AExpected = TMCPResultCheckState.NotChecked, ACheck.Reason <> '', 'Reason');
end;

procedure TMCPResultCheckTest.CheckNotChecked(const ASchema, AStructured, AReason: string);
var
  LCheck: TMCPResultCheck;
begin
  LCheck := Check(ASchema, AStructured);
  CheckState(TMCPResultCheckState.NotChecked, LCheck);
  Assert.Contains(LCheck.Reason, AReason);
end;

procedure TMCPResultCheckTest.TestMatches;
begin
  CheckState(TMCPResultCheckState.Matches, Check(ITEM, '{"code":"A","quantity":1}'));
end;

procedure TMCPResultCheckTest.TestEveryErrorIsReported;
var
  LCheck: TMCPResultCheck;
begin
  LCheck := Check('{"type":"array","items":' + ITEM + '}', '[{"code":1,"quantity":2},{"code":"B","quantity":-1}]');
  CheckState(TMCPResultCheckState.Differs, LCheck);
  Assert.AreEqual<Integer>(2, Length(LCheck.Errors));
  Assert.AreEqual('/0/code', LCheck.Errors[0].Path);
  Assert.AreEqual('type', LCheck.Errors[0].Keyword);
  Assert.AreEqual('/1/quantity', LCheck.Errors[1].Path);
  Assert.AreEqual('minimum', LCheck.Errors[1].Keyword);
end;

procedure TMCPResultCheckTest.TestErrorOfTheWholeValue;
var
  LCheck: TMCPResultCheck;
begin
  LCheck := Check(ITEM, '"text"');
  CheckState(TMCPResultCheckState.Differs, LCheck);
  Assert.AreEqual('', LCheck.Errors[0].Path);
  Assert.AreEqual('type', LCheck.Errors[0].Keyword);
end;

procedure TMCPResultCheckTest.TestAnyJSONValue(const ASchema, AStructured: string);
begin
  CheckState(TMCPResultCheckState.Matches, Check(ASchema, AStructured));
end;

procedure TMCPResultCheckTest.TestNoStructuredContent;
var
  LCheck: TMCPResultCheck;
begin
  LCheck := Check(ITEM, '');
  CheckState(TMCPResultCheckState.Differs, LCheck);
  Assert.AreEqual<Integer>(1, Length(LCheck.Errors));
  Assert.AreEqual('', LCheck.Errors[0].Keyword);
  Assert.AreEqual(SMCPResultNoStructuredContent, LCheck.Errors[0].Message);
end;

procedure TMCPResultCheckTest.TestNoSchema;
begin
  CheckState(TMCPResultCheckState.None, Check('{}', '{"code":1}'));
  CheckState(TMCPResultCheckState.None, Check('{}', ''));
end;

procedure TMCPResultCheckTest.TestNilSchema;
begin
  CheckState(TMCPResultCheckState.None, TMCPResultCheck.Run(TJSONObject(nil), FResult));
end;

procedure TMCPResultCheckTest.TestIsErrorIsNotChecked;
begin
  FResult.IsError := True;
  CheckState(TMCPResultCheckState.None, Check(ITEM, ''));
  CheckState(TMCPResultCheckState.None, Check(ITEM, '{"code":1}'));
end;

procedure TMCPResultCheckTest.TestIsErrorFalseIsChecked;
begin
  FResult.IsError := False;
  CheckState(TMCPResultCheckState.Differs, Check(ITEM, ''));
end;

procedure TMCPResultCheckTest.TestUnsupportedKeyword;
begin
  CheckNotChecked('{"type":"object","unevaluatedProperties":false}', '{}', 'unevaluatedProperties');
end;

procedure TMCPResultCheckTest.TestRemoteRef;
begin
  CheckNotChecked('{"$ref":"https://example.com/item.json"}', '{}', 'https://example.com/item.json');
end;

procedure TMCPResultCheckTest.TestRefToNothing;
begin
  CheckNotChecked('{"$ref":"#/$defs/item"}', '{}', '#/$defs/item');
end;

procedure TMCPResultCheckTest.TestErrorsBeforeAnUnusableRefAreDropped;
begin
  CheckNotChecked('{"properties":{"a":{"type":"string"},"b":{"$ref":"other.json"}}}', '{"a":1,"b":2}', 'other.json');
end;

procedure TMCPResultCheckTest.TestNothingIsTakenOrChanged;
begin
  Check(ITEM, '{"code":1}');
  Assert.AreEqual(ITEM, FTool.OutputSchema.ToJSON);
  Assert.AreEqual('{"code":1}', FResult.StructuredContent.ToJSON);
end;

procedure TMCPResultCheckTest.TestThroughTheClient;
var
  LTransport: IJRPCMessageTransport;
  LClient: TMCPClient;
  LTools: TMCPTools;
  LResult: TCallToolResult;
  LCheck: TMCPResultCheck;
begin
  LTransport := TTestMessageTransport.Create(
    function(const ARequest: TJSONObject): TArray<string>
    var
      LAnswer: string;
    begin
      if ARequest.GetValue<string>('method') = 'tools/list' then
        LAnswer := '{"resultType":"complete","tools":[{"name":"stock","inputSchema":{"type":"object"},"outputSchema":' +
          ITEM + '}]}'
      else
        LAnswer := '{"resultType":"complete","content":[],"structuredContent":{"code":"A","quantity":"twelve"}}';
      Result := TArray<string>.Create(
        Format('{"jsonrpc":"2.0","id":%s,"result":%s}', [ARequest.GetValue('id').ToJSON, LAnswer]));
    end);

  LTools := nil;
  LResult := nil;
  LClient := TMCPClient.Create(LTransport);
  try
    LClient.CallTimeout := 5000;
    LTools := LClient.ListTools;
    LResult := LClient.CallTool('stock');
    LCheck := TMCPResultCheck.Run(LTools[0], LResult);

    CheckState(TMCPResultCheckState.Differs, LCheck);
    Assert.AreEqual<Integer>(1, Length(LCheck.Errors));
    Assert.AreEqual('/quantity', LCheck.Errors[0].Path);
  finally
    LResult.Free;
    LTools.Free;
    LClient.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TMCPResultCheckTest);

end.
