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
///   TMCPModelTools: the names a model gets for the tools of a server, which tools it gets, and the arguments that come back.
///   Then TMCPTool.UI on a tool that comes from a server.
/// </summary>
unit MCPConnect.Tests.Client.ModelTools;

interface

uses
  System.SysUtils, System.JSON,

  DUnitX.TestFramework,

  MCPConnect.Client.ModelTools,
  MCPConnect.MCP.Types.Tool,
  MCPConnect.MCP.Types.Tools;

type
  [TestFixture]
  TMCPModelToolsTest = class
  private
    FList: TMCPTools;
    FTools: TMCPModelTools;

    /// <summary>
    ///   Adds a tool to FList, as read from the JSON of a server.
    /// </summary>
    /// <param name="AMeta">
    ///   The _meta of the tool as JSON; '' for none.
    /// </param>
    function AddTool(const AName: string; const AMeta: string = ''): TMCPTool;

    /// <summary>
    ///   The names after a Load of FList, with a comma between them.
    /// </summary>
    function Loaded(const APrefix: string = ''): string;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    // Names

    [Test]
    [TestCase('As it is', '|get_it-2|get_it-2', '|')]
    [TestCase('Dots and slashes', '|a.b/c|a_b_c', '|')]
    [TestCase('Space', '|get weather/now|get_weather_now', '|')]
    [TestCase('Prefix', 'files|read_file|files_read_file', '|')]
    [TestCase('Prefix and dots', 'files|fs.read.dir|files_fs_read_dir', '|')]
    [TestCase('Empty', '||_811c9dc5', '|')]
    [TestCase('Empty with a prefix', 'files||files_', '|')]
    procedure TestName(const APrefix, AName, AExpected: string);
    [Test]
    procedure TestNameNotASCII;
    [Test]
    procedure TestLongName;
    [Test]
    procedure TestLongNameForThePrefix;
    [Test]
    [TestCase('Same case', 'a.b,a_b')]
    [TestCase('Another case', 'A.b,a_B')]
    procedure TestTakenName(const AName, ATaken: string);
    [Test]
    procedure TestNameWithTheHashTaken;
    [Test]
    procedure TestLongestPrefix;
    [Test]
    [TestCase('Too long', 'a23456789012345678901234567890123')]
    [TestCase('Dot', 'a.b')]
    [TestCase('Space', 'a b')]
    procedure TestWrongPrefix(const APrefix: string);

    // Load and Find

    [Test]
    procedure TestLoad;
    [Test]
    procedure TestLoadNamesThatBecomeTheSame;
    [Test]
    procedure TestLoadLongNamesThatStartTheSame;
    [Test]
    procedure TestLoadAgain;
    [Test]
    procedure TestLoadNil;
    [Test]
    procedure TestLoadThatFailsChangesNothing;
    [Test]
    procedure TestClear;
    [Test]
    procedure TestAdd;
    [Test]
    procedure TestSameToolTwice;
    [Test]
    procedure TestSameNameInAnotherCaseIsAnotherTool;
    [Test]
    procedure TestToolForTheAppOnly;
    [Test]
    [TestCase('No meta', '|True', '|')]
    [TestCase('Null meta', 'null|True', '|')]
    [TestCase('Another meta', '{"a":1}|True', '|')]
    [TestCase('No visibility', '{"ui":{"resourceUri":"ui://app"}}|True', '|')]
    [TestCase('Both', '{"ui":{"visibility":["app","model"]}}|True', '|')]
    [TestCase('Model', '{"ui":{"visibility":["model"]}}|True', '|')]
    [TestCase('App', '{"ui":{"visibility":["app"]}}|False', '|')]
    [TestCase('Nobody', '{"ui":{"visibility":[]}}|False', '|')]
    [TestCase('Not a list', '{"ui":{"visibility":"app"}}|True', '|')]
    [TestCase('Not an object', '{"ui":"app"}|True', '|')]
    procedure TestIsForModel(const AMeta: string; AExpected: Boolean);

    // Arguments

    [Test]
    [TestCase('Whole', '{"a":3.0}|{"a":3}', '|')]
    [TestCase('Whole already', '{"a":3}|{"a":3}', '|')]
    [TestCase('Not whole', '{"a":3.5}|{"a":3.5}', '|')]
    [TestCase('Negative', '{"a":-2.0}|{"a":-2}', '|')]
    [TestCase('Exponent', '{"a":1.5e9}|{"a":1500000000}', '|')]
    [TestCase('Nested', '{"a":{"b":{"c":1.0}}}|{"a":{"b":{"c":1}}}', '|')]
    [TestCase('In an array', '{"a":[1.0,{"b":-2.0},[3.0]]}|{"a":[1,{"b":-2},[3]]}', '|')]
    [TestCase('Not a number', '{"a":"3.0","b":null,"c":true}|{"a":"3.0","b":null,"c":true}', '|')]
    [TestCase('The largest one', '{"a":9007199254740991.0}|{"a":9007199254740991}', '|')]
    [TestCase('Over 2^53', '{"a":9007199254740993.0}|{"a":9007199254740993.0}', '|')]
    [TestCase('Over 2^53, whole already', '{"a":9007199254740993}|{"a":9007199254740993}', '|')]
    [TestCase('Large', '{"a":1e300}|{"a":1e300}', '|')]
    [TestCase('Too large for a Double', '{"a":1e400}|{"a":1e400}', '|')]
    [TestCase('Empty', '{}|{}', '|')]
    [TestCase('Array', '[1.0]|{}', '|')]
    [TestCase('Null', 'null|{}', '|')]
    procedure TestArguments(const AText, AExpected: string);
    [Test]
    procedure TestArgumentsOfNil;
    [Test]
    procedure TestArgumentsAreACopy;

    // The page of a tool

    [Test]
    [TestCase('Page', '{"ui":{"resourceUri":"ui://app"}}|ui://app', '|')]
    [TestCase('Page and visibility', '{"ui":{"visibility":["app"],"resourceUri":"ui://app"}}|ui://app', '|')]
    procedure TestResourceUri(const AMeta, AExpected: string);
    [Test]
    [TestCase('No meta', '')]
    [TestCase('Null meta', 'null')]
    [TestCase('Another meta', '{"a":1}')]
    [TestCase('Only visibility', '{"ui":{"visibility":["app"]}}', '|')]
    [TestCase('Null page', '{"ui":{"resourceUri":null}}', '|')]
    [TestCase('Not a text', '{"ui":{"resourceUri":1}}', '|')]
    [TestCase('Not an object', '{"ui":"app"}', '|')]
    procedure TestNoResourceUri(const AMeta: string);
    [Test]
    procedure TestResourceUriIsWrittenInTheMetaOfTheTool;
  end;

implementation

uses
  Neon.Core.Persistence.JSON,

  MCPConnect.MCP.Types.Base;

function NothingTaken: TFunc<string, Boolean>;
begin
  Result :=
    function (AName: string): Boolean
    begin
      Result := False;
    end;
end;

function Taken(const ANames: TArray<string>): TFunc<string, Boolean>;
begin
  Result :=
    function (AName: string): Boolean
    var
      LName: string;
    begin
      Result := False;
      for LName in ANames do
        if SameText(LName, AName) then
          Exit(True);
    end;
end;

{ TMCPModelToolsTest }

procedure TMCPModelToolsTest.Setup;
begin
  FList := TMCPTools.Create;
  FTools := TMCPModelTools.Create;
end;

procedure TMCPModelToolsTest.TearDown;
begin
  FTools.Free;
  FList.Free;
end;

function TMCPModelToolsTest.AddTool(const AName, AMeta: string): TMCPTool;
var
  LJSON: string;
begin
  LJSON := '{"name":"' + AName + '","inputSchema":{"type":"object"}';
  if AMeta <> '' then
    LJSON := LJSON + ',"_meta":' + AMeta;
  Result := TNeon.JSONToObject<TMCPTool>(LJSON + '}', MCPNeonConfig);
  FList.Add(Result);
end;

function TMCPModelToolsTest.Loaded(const APrefix: string): string;
begin
  FTools.Load(FList, APrefix);
  Result := string.Join(',', FTools.Names);
end;

procedure TMCPModelToolsTest.TestName(const APrefix, AName, AExpected: string);
begin
  Assert.AreEqual(AExpected, TMCPModelTools.ModelName(APrefix, AName, NothingTaken()));
end;

procedure TMCPModelToolsTest.TestNameNotASCII;
begin
  // A letter, but not one that the providers take
  Assert.AreEqual('caff_', TMCPModelTools.ModelName('', 'caff' + #$00E8, NothingTaken()));
end;

procedure TMCPModelToolsTest.TestLongName;
var
  LName: string;
begin
  LName := StringOfChar('a', 64);
  Assert.AreEqual(LName, TMCPModelTools.ModelName('', LName, NothingTaken()));
  Assert.AreEqual(StringOfChar('a', 55) + '_63134544', TMCPModelTools.ModelName('', LName + 'a', NothingTaken()));
  Assert.AreEqual(StringOfChar('a', 55) + '_da24fe2d', TMCPModelTools.ModelName('', LName + 'aa', NothingTaken()));
end;

procedure TMCPModelToolsTest.TestLongNameForThePrefix;
var
  LName: string;
begin
  Assert.AreEqual(64, TMCPModelTools.ModelName('files', StringOfChar('a', 58), NothingTaken()).Length);
  LName := TMCPModelTools.ModelName('files', StringOfChar('a', 59), NothingTaken());
  Assert.AreEqual(64, LName.Length);
  Assert.StartsWith('files_' + StringOfChar('a', 49) + '_', LName);
end;

procedure TMCPModelToolsTest.TestTakenName(const AName, ATaken: string);
var
  LName: string;
begin
  LName := TMCPModelTools.ModelName('', AName, Taken([ATaken]));
  Assert.StartsWith(AName.Replace('.', '_') + '_', LName, False);
  Assert.AreEqual(12, LName.Length);
  // The hash is of the MCP name, so another one that becomes the same has another
  Assert.AreNotEqual(LName, TMCPModelTools.ModelName('', AName.Replace('.', '/'), Taken([ATaken])));
end;

procedure TMCPModelToolsTest.TestNameWithTheHashTaken;
begin
  Assert.WillRaise(
    procedure
    begin
      TMCPModelTools.ModelName('', 'A.b', Taken(['a_b', 'a_b_3e0e1c38']));
    end, EMCPModelToolsError);
end;

procedure TMCPModelToolsTest.TestLongestPrefix;
var
  LPrefix: string;
begin
  LPrefix := StringOfChar('p', TMCPModelTools.MAX_PREFIX_LENGTH);
  Assert.AreEqual(LPrefix + '_a', TMCPModelTools.ModelName(LPrefix, 'a', NothingTaken()));
end;

procedure TMCPModelToolsTest.TestWrongPrefix(const APrefix: string);
begin
  Assert.WillRaise(
    procedure
    begin
      TMCPModelTools.ModelName(APrefix, 'a', NothingTaken());
    end, EMCPModelToolsError);
  // Even with no tool to give the prefix to
  Assert.WillRaise(
    procedure
    begin
      FTools.Load(FList, APrefix);
    end, EMCPModelToolsError);
end;

procedure TMCPModelToolsTest.TestLoad;
begin
  AddTool('z.last');
  AddTool('Echo');
  Assert.AreEqual('srv_z_last,srv_Echo', Loaded('srv'));
  Assert.AreSame(FList[0], FTools.Find('srv_z_last'));
  Assert.AreSame(FList[1], FTools.Find('srv_Echo'));
  // Two names never differ only by the case, so a model that gets it wrong is understood
  Assert.AreSame(FList[1], FTools.Find('SRV_echo'));
  Assert.IsNull(FTools.Find('Echo'));
  Assert.IsNull(FTools.Find(''));
end;

procedure TMCPModelToolsTest.TestLoadNamesThatBecomeTheSame;
begin
  AddTool('fs.read.dir');
  AddTool('fs_read_dir');
  Assert.AreEqual('files_fs_read_dir,files_fs_read_dir_8b48a5f5', Loaded('files'));
  Assert.AreSame(FList[1], FTools.Find('files_fs_read_dir_8b48a5f5'));
end;

procedure TMCPModelToolsTest.TestLoadLongNamesThatStartTheSame;
const
  LONG_NAME = 'a_very_long_tool_name_that_goes_well_beyond_the_sixty_four_chars_limit_v';
  CUT = 'tasks_a_very_long_tool_name_that_goes_well_beyond_the_s';
begin
  AddTool(LONG_NAME + '1');
  AddTool(LONG_NAME + '2');
  Assert.AreEqual(CUT + '_f3fa733e,' + CUT + '_cdf7f8d5', Loaded('tasks'));
end;

procedure TMCPModelToolsTest.TestLoadAgain;
begin
  AddTool('one');
  Assert.AreEqual('one', Loaded);
  FList.Clear;
  AddTool('two');
  Assert.AreEqual('two', Loaded);
  Assert.IsNull(FTools.Find('one'));
end;

procedure TMCPModelToolsTest.TestLoadNil;
begin
  AddTool('one');
  Assert.AreEqual('one', Loaded);
  FTools.Load(nil);
  Assert.AreEqual<Integer>(0, Length(FTools.Names));
  Assert.IsNull(FTools.Find('one'));
end;

procedure TMCPModelToolsTest.TestLoadThatFailsChangesNothing;
var
  LOther: TMCPTools;
begin
  AddTool('one');
  Assert.AreEqual('one', Loaded);

  LOther := TMCPTools.Create(False);
  try
    // The third one gets the name of the second one, hash included
    LOther.Add(AddTool('a_b'));
    LOther.Add(AddTool('A_b_3e0e1c38'));
    LOther.Add(AddTool('A.b'));
    Assert.WillRaise(
      procedure
      begin
        FTools.Load(LOther);
      end, EMCPModelToolsError);
  finally
    LOther.Free;
  end;
  Assert.AreEqual('one', string.Join(',', FTools.Names));
  Assert.AreSame(FList[0], FTools.Find('one'));
  Assert.IsNull(FTools.Find('a_b'));
end;

procedure TMCPModelToolsTest.TestClear;
begin
  AddTool('one');
  Assert.AreEqual('one', Loaded);
  FTools.Clear;
  Assert.AreEqual<Integer>(0, Length(FTools.Names));
  Assert.IsNull(FTools.Find('one'));
end;

procedure TMCPModelToolsTest.TestSameToolTwice;
begin
  AddTool('one');
  AddTool('one');
  AddTool('two');
  AddTool('one');
  Assert.AreEqual('one,two', Loaded);
  Assert.AreSame(FList[0], FTools.Find('one'));
end;

procedure TMCPModelToolsTest.TestSameNameInAnotherCaseIsAnotherTool;
begin
  AddTool('READ_FILE');
  AddTool('read_file');
  Assert.AreEqual('READ_FILE,read_file_4f26fb16', Loaded);
  Assert.AreSame(FList[1], FTools.Find('read_file_4f26fb16'));
end;

procedure TMCPModelToolsTest.TestToolForTheAppOnly;
begin
  AddTool('a.b', '{"ui":{"visibility":["app"]}}');
  AddTool('a_b', '{"ui":{"visibility":["model","app"]}}');
  // The hidden one does not take the name
  Assert.AreEqual('a_b', Loaded);
  Assert.AreSame(FList[1], FTools.Find('a_b'));
end;

procedure TMCPModelToolsTest.TestIsForModel(const AMeta: string; AExpected: Boolean);
begin
  Assert.AreEqual(AExpected, TMCPModelTools.IsForModel(AddTool('one', AMeta)));
end;

procedure TMCPModelToolsTest.TestArguments(const AText, AExpected: string);
var
  LValue: TJSONValue;
  LArguments: TJSONObject;
begin
  LArguments := nil;
  LValue := TJSONObject.ParseJSONValue(AText);
  try
    Assert.IsNotNull(LValue, 'Not valid JSON: ' + AText);
    LArguments := TMCPModelTools.Arguments(LValue);
    Assert.AreEqual(AExpected, LArguments.ToJSON);
  finally
    LArguments.Free;
    LValue.Free;
  end;
end;

procedure TMCPModelToolsTest.TestArgumentsOfNil;
var
  LArguments: TJSONObject;
begin
  LArguments := TMCPModelTools.Arguments(nil);
  try
    Assert.AreEqual('{}', LArguments.ToJSON);
  finally
    LArguments.Free;
  end;
end;

procedure TMCPModelToolsTest.TestArgumentsAreACopy;
var
  LValue: TJSONValue;
  LArguments: TJSONObject;
begin
  LArguments := nil;
  LValue := TJSONObject.ParseJSONValue('{"a":[1.0,"b"]}');
  try
    LArguments := TMCPModelTools.Arguments(LValue);
    Assert.AreEqual('{"a":[1.0,"b"]}', LValue.ToJSON);
    FreeAndNil(LValue);
    Assert.AreEqual('{"a":[1,"b"]}', LArguments.ToJSON);
  finally
    LArguments.Free;
    LValue.Free;
  end;
end;

procedure TMCPModelToolsTest.TestResourceUri(const AMeta, AExpected: string);
begin
  Assert.AreEqual(AExpected, AddTool('one', AMeta).UI.ResourceUri.GetValueOrDefault('none'));
end;

procedure TMCPModelToolsTest.TestNoResourceUri(const AMeta: string);
begin
  Assert.IsFalse(AddTool('one', AMeta).UI.ResourceUri.HasValue);
end;

procedure TMCPModelToolsTest.TestResourceUriIsWrittenInTheMetaOfTheTool;
var
  LTool: TMCPTool;
begin
  // Reading the tool has replaced the _meta it was created with
  LTool := AddTool('one', '{"ui":{"visibility":["app"]}}');
  LTool.UI.ResourceUri := 'ui://app';
  Assert.AreEqual('{"ui":{"visibility":["app"],"resourceUri":"ui://app"}}', LTool.Meta.ToJSON.Replace('\/', '/'));
end;

procedure TMCPModelToolsTest.TestAdd;
var
  LFree, LTaken: TMCPTool;
begin
  AddTool('taken');
  Loaded('p');
  LFree := TMCPTool.Create;
  LTaken := TMCPTool.Create;
  try
    LFree.Name := 'free';
    LTaken.Name := 'Taken';
    FTools.Add(LFree, 'p');
    FTools.Add(LTaken, 'p');
    Assert.AreEqual<Integer>(3, Length(FTools.Names));
    Assert.AreSame(FList[0], FTools.Find('p_taken'), 'The one of the server keeps its name');
    Assert.AreSame(LFree, FTools.Find('p_free'));
    Assert.StartsWith('p_Taken_', FTools.Names[2]);
    Assert.AreSame(LTaken, FTools.Find(FTools.Names[2]));
  finally
    LFree.Free;
    LTaken.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TMCPModelToolsTest);

end.
