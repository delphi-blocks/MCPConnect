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
///   TMCPModelMessages: the resources and the prompts as turns of a conversation. A conversation is compared as a text, made by
///   Describe: U or A for who says a turn, with its parts in brackets; an image is its type and its size.
/// </summary>
unit MCPConnect.Tests.Client.ModelMessages;

interface

uses
  System.SysUtils,

  DUnitX.TestFramework,

  MCPConnect.Client.ModelMessages;

type
  [TestFixture]
  TMCPModelMessagesTest = class
  private
    FTurns: TArray<TMCPModelTurn>;

    /// <summary>
    ///   Adds to FTurns those of a resource, given as the JSON of its contents.
    /// </summary>
    procedure AddResource(const AContents: string);

    /// <summary>
    ///   Adds to FTurns those of a prompt, given as the JSON of its messages.
    /// </summary>
    procedure AddPrompt(const AMessages: string);

    /// <summary>
    ///   The conversation that FTurns and AText make.
    /// </summary>
    function Describe(const AText: string = ''; ATakesImages: Boolean = True): string;
  public
    [Setup]
    procedure Setup;

    [Test]
    [TestCase('Nothing', '|', '|')]
    [TestCase('Text', 'Hi|U[Hi]', '|')]
    [TestCase('Spaces', '  |', '|')]
    procedure TestTextOnly(const AText, AExpected: string);
    [Test]
    procedure TestResource;
    [Test]
    procedure TestResourceWithMoreContents;
    [Test]
    [TestCase('PNG', 'image/png|image/png', '|')]
    [TestCase('Another case', 'IMAGE/JPEG|image/jpeg', '|')]
    [TestCase('WebP', 'image/webp|image/webp', '|')]
    procedure TestImage(const AType, AExpected: string);
    [Test]
    procedure TestImageNotTaken;
    [Test]
    [TestCase('Zip', '"mimeType":"application/zip",| (application/zip)|application/zip', '|')]
    [TestCase('SVG', '"mimeType":"image/svg+xml",| (image/svg+xml)|image/svg+xml', '|')]
    [TestCase('No type', '||unknown', '|')]
    procedure TestOtherBinary(const AMember, ATitle, AType: string);
    [Test]
    procedure TestEmptyResource;
    [Test]
    procedure TestPrompt;
    [Test]
    procedure TestPromptWithAnAnswer;
    [Test]
    procedure TestPromptThatStartsWithAnAnswer;
    [Test]
    procedure TestPromptThatEndsWithAnAnswer;
    [Test]
    procedure TestImageOfAnAnswer;
    [Test]
    procedure TestImageOfAnAnswerAtTheStart;
    [Test]
    procedure TestPromptWithResources;
    [Test]
    procedure TestPromptWithAudio;
    [Test]
    procedure TestEmptyPrompt;
    [Test]
    procedure TestOrder;
    [Test]
    procedure TestTurnsAreNotChanged;
    [Test]
    procedure TestTurnWithoutParts;
    [Test]
    procedure TestAddDoesNotChangeACopy;
  end;

implementation

uses
  Neon.Core.Persistence.JSON,

  MCPConnect.MCP.Types.Base,
  MCPConnect.MCP.Types.Prompts,
  MCPConnect.MCP.Types.Resources;

const
  README = '{"uri":"a://readme","mimeType":"text/plain","text":"Read me"}';
  README_TEXT = 'Resource a://readme (text/plain):/Read me/(end of the resource)';
  PICTURE_TITLE = 'Resource a://picture (image/png):';
  PICTURE = '{"uri":"a://picture","mimeType":"image/png","blob":"AAAA"}';
  USER_TEXT = '{"role":"user","content":{"type":"text","text":"Look"}}';
  NOT_GIVEN = '(a content of type %s, about 3 bytes, that you cannot be given)';
  MODEL_TEXT = '{"role":"assistant","content":{"type":"text","text":"Sure"}}';
  MODEL_IMAGE = '{"role":"assistant","content":{"type":"image","mimeType":"image/png","data":"AAAA"}}';

procedure TMCPModelMessagesTest.Setup;
begin
  FTurns := nil;
end;

procedure TMCPModelMessagesTest.AddResource(const AContents: string);
var
  LResult: TReadResourceResult;
begin
  LResult := TNeon.JSONToObject<TReadResourceResult>('{"contents":[' + AContents + ']}', MCPNeonConfig);
  try
    FTurns := FTurns + TMCPModelMessages.FromResource(LResult);
  finally
    LResult.Free;
  end;
end;

procedure TMCPModelMessagesTest.AddPrompt(const AMessages: string);
var
  LResult: TGetPromptResult;
begin
  LResult := TNeon.JSONToObject<TGetPromptResult>('{"messages":[' + AMessages + ']}', MCPNeonConfig);
  try
    FTurns := FTurns + TMCPModelMessages.FromPrompt(LResult);
  finally
    LResult.Free;
  end;
end;

function TMCPModelMessagesTest.Describe(const AText: string; ATakesImages: Boolean): string;
var
  LTurn: TMCPModelTurn;
  LPart: TMCPModelPart;
begin
  Result := '';
  for LTurn in TMCPModelMessages.Conversation(FTurns, AText, ATakesImages) do
  begin
    if LTurn.FromModel then
      Result := Result + 'A'
    else
      Result := Result + 'U';
    for LPart in LTurn.Parts do
      if LPart.IsImage then
        Result := Result + Format('[%s %d]', [LPart.MimeType, Length(LPart.Data)])
      else
        Result := Result + '[' + LPart.Text.Replace(#10, '/') + ']';
  end;
end;

procedure TMCPModelMessagesTest.TestTextOnly(const AText, AExpected: string);
begin
  Assert.AreEqual(AExpected, Describe(AText));
end;

procedure TMCPModelMessagesTest.TestResource;
begin
  AddResource(README);
  Assert.AreEqual('U[' + README_TEXT + ']', Describe);
  Assert.AreEqual('U[' + README_TEXT + '//Hi]', Describe('Hi'));
end;

procedure TMCPModelMessagesTest.TestResourceWithMoreContents;
begin
  AddResource(README + ',{"uri":"a://b","text":"B"}');
  Assert.AreEqual('U[' + README_TEXT + '//Resource a://b:/B/(end of the resource)]', Describe);
end;

procedure TMCPModelMessagesTest.TestImage(const AType, AExpected: string);
begin
  AddResource('{"uri":"a://picture","mimeType":"' + AType + '","blob":"AAAA"}');
  Assert.AreEqual('U[Resource a://picture (' + AType + '):][' + AExpected + ' 3][Hi]', Describe('Hi'));
end;

procedure TMCPModelMessagesTest.TestImageNotTaken;
begin
  AddResource(PICTURE);
  Assert.AreEqual('U[' + PICTURE_TITLE + '//' + Format(NOT_GIVEN, ['image/png']) + '//Hi]', Describe('Hi', False));
end;

procedure TMCPModelMessagesTest.TestOtherBinary(const AMember, ATitle, AType: string);
begin
  AddResource('{"uri":"a://b",' + AMember + '"blob":"AAAA"}');
  Assert.AreEqual('U[Resource a://b' + ATitle + '://' + Format(NOT_GIVEN, [AType]) + ']', Describe);
end;

procedure TMCPModelMessagesTest.TestEmptyResource;
begin
  AddResource('');
  Assert.AreEqual<Integer>(0, Length(FTurns));
end;

procedure TMCPModelMessagesTest.TestPrompt;
begin
  AddPrompt(USER_TEXT);
  Assert.AreEqual('U[Look]', Describe);
  Assert.AreEqual('U[Look//Hi]', Describe('Hi'));
end;

procedure TMCPModelMessagesTest.TestPromptWithAnAnswer;
begin
  AddPrompt(USER_TEXT + ',' + MODEL_TEXT + ',' + USER_TEXT);
  Assert.AreEqual('U[Look]A[Sure]U[Look//Hi]', Describe('Hi'));
end;

procedure TMCPModelMessagesTest.TestPromptThatStartsWithAnAnswer;
begin
  AddPrompt(MODEL_TEXT + ',' + MODEL_TEXT + ',' + USER_TEXT);
  Assert.AreEqual('U[The assistant has said://Sure]A[Sure]U[Look]', Describe);
end;

procedure TMCPModelMessagesTest.TestPromptThatEndsWithAnAnswer;
begin
  AddPrompt(USER_TEXT + ',' + MODEL_TEXT);
  Assert.AreEqual('U[Look]A[Sure]', Describe);
  Assert.AreEqual('U[Look]A[Sure]U[Hi]', Describe('Hi'));
end;

procedure TMCPModelMessagesTest.TestImageOfAnAnswer;
begin
  AddPrompt(USER_TEXT + ',' + MODEL_IMAGE);
  Assert.AreEqual('U[Look]A[' + Format(NOT_GIVEN, ['image/png']) + ']', Describe);
end;

procedure TMCPModelMessagesTest.TestImageOfAnAnswerAtTheStart;
begin
  // The user tells it, and may show it
  AddPrompt(MODEL_IMAGE);
  Assert.AreEqual('U[The assistant has said:][image/png 3]', Describe);
end;

procedure TMCPModelMessagesTest.TestPromptWithResources;
begin
  AddPrompt('{"role":"user","content":{"type":"resource","resource":' + README + '}},' +
    '{"role":"user","content":{"type":"resource","resource":' + PICTURE + '}},' +
    '{"role":"user","content":{"type":"resource_link","name":"doc","uri":"a://doc"}}');
  Assert.AreEqual('U[' + README_TEXT + '//' + PICTURE_TITLE + '][image/png 3][Resource link: doc <a://doc>]', Describe);
end;

procedure TMCPModelMessagesTest.TestPromptWithAudio;
begin
  AddPrompt('{"role":"user","content":{"type":"audio","mimeType":"audio/wav","data":"AAAA"}}');
  Assert.AreEqual('U[' + Format(NOT_GIVEN, ['audio/wav']) + ']', Describe);
end;

procedure TMCPModelMessagesTest.TestEmptyPrompt;
begin
  AddPrompt('');
  AddPrompt('{"role":"user","content":{"type":"text","text":" "}}');
  Assert.AreEqual<Integer>(0, Length(FTurns));
  Assert.AreEqual('U[Hi]', Describe('Hi'));
end;

procedure TMCPModelMessagesTest.TestOrder;
begin
  AddPrompt(USER_TEXT + ',' + MODEL_TEXT);
  AddResource(README);
  AddPrompt(USER_TEXT);
  Assert.AreEqual('U[Look]A[Sure]U[' + README_TEXT + '//Look//Hi]', Describe('Hi'));
end;

procedure TMCPModelMessagesTest.TestTurnsAreNotChanged;
begin
  // An application may give the same turns again, with another text
  AddResource(README);
  Assert.AreEqual('U[' + README_TEXT + '//Hi]', Describe('Hi'));
  Assert.AreEqual('U[' + README_TEXT + ']', Describe);
end;

procedure TMCPModelMessagesTest.TestTurnWithoutParts;
begin
  FTurns := [Default(TMCPModelTurn), Default(TMCPModelTurn)];
  FTurns[1].FromModel := True;
  Assert.AreEqual('', Describe);
  Assert.AreEqual('U[Hi]', Describe('Hi'));
end;

procedure TMCPModelMessagesTest.TestAddDoesNotChangeACopy;
var
  LTurn, LCopy: TMCPModelTurn;
begin
  LTurn := Default(TMCPModelTurn);
  LTurn.Add(TMCPModelPart.Create('one'));
  LCopy := LTurn;
  LCopy.Add(TMCPModelPart.Create('two'));
  Assert.AreEqual('one', LTurn.Parts[0].Text);
  Assert.AreEqual('one'#10#10'two', LCopy.Parts[0].Text);
end;

initialization
  TDUnitX.RegisterTestFixture(TMCPModelMessagesTest);

end.
