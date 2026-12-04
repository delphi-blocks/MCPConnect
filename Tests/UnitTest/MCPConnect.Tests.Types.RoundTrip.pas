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

/// <summary>
///   A result written by Neon reads back into the same classes: the
///   polymorphic content lists through their item factories, and the list
///   results owning what a decode creates (TCachedResult.AdoptItems).
/// </summary>
unit MCPConnect.Tests.Types.RoundTrip;

interface

uses
  System.SysUtils, System.JSON, System.Generics.Collections,
  DUnitX.TestFramework,

  Neon.Core.Nullables,

  MCPConnect.MCP.Types.Base,
  MCPConnect.MCP.Types.Tool,
  MCPConnect.MCP.Types.Tools,
  MCPConnect.MCP.Types.Resources,
  MCPConnect.MCP.Types.Prompts,
  MCPConnect.MCP.Server.Api;

type
  [TestFixture]
  TResultRoundTripTest = class(TObject)
  private
    function ToolKey(AItem: TMCPTool): string;
    function NewTool(const AName: string): TMCPTool;
  public
    [Test]
    procedure ReadResourceKeepsTextAndBlob;
    [Test]
    procedure CallToolKeepsEveryContentShape;
    [Test]
    procedure PromptMessagesKeepTheirContent;
    [Test]
    procedure UnknownContentTypeIsKeptAsBaseContent;

    [Test]
    procedure AdoptItemsOwnsEveryListResult;

    [Test]
    procedure PaginateOverAnAdoptedListFreesDroppedItems;
    [Test]
    procedure PaginateOverALiveListFreesNothing;
  end;

implementation

uses
  Neon.Core.Persistence,
  Neon.Core.Persistence.JSON;

type
  /// <summary>
  ///   Reaches the protected Paginate.
  /// </summary>
  TMCPApiAccess = class(TMCPApi);

/// <summary>
///   Writes ASource with MCPNeonConfig and reads it back into ATarget, the
///   way a cache restore or a client decode does.
/// </summary>
procedure RoundTrip(ASource, ATarget: TObject);
var
  LConfig: INeonConfiguration;
  LJSON: TJSONValue;
begin
  LConfig := MCPNeonConfig;
  LJSON := TNeon.ObjectToJSON(ASource, LConfig);
  try
    TNeon.JSONToObject(ATarget, LJSON, LConfig);
  finally
    LJSON.Free;
  end;
end;

{ TResultRoundTripTest }

function TResultRoundTripTest.ToolKey(AItem: TMCPTool): string;
begin
  Result := AItem.Name;
end;

function TResultRoundTripTest.NewTool(const AName: string): TMCPTool;
begin
  Result := TMCPTool.Create;
  Result.Name := AName;
end;

procedure TResultRoundTripTest.ReadResourceKeepsTextAndBlob;
var
  LSource, LRead: TReadResourceResult;
begin
  LSource := TReadResourceResult.Create;
  LRead := TReadResourceResult.Create;
  try
    LSource.AddTextContent('file:///a.txt', 'text/plain', 'hello');
    LSource.AddBase64Content('file:///b.bin', 'application/octet-stream', 'AAEC');

    RoundTrip(LSource, LRead);

    Assert.AreEqual(2, LRead.Contents.Count);

    Assert.InheritsFrom(LRead.Contents[0].ClassType, TTextResourceContents);
    Assert.AreEqual('hello', TTextResourceContents(LRead.Contents[0]).Text);
    Assert.AreEqual('file:///a.txt', LRead.Contents[0].Uri);

    Assert.InheritsFrom(LRead.Contents[1].ClassType, TBlobResourceContents);
    Assert.AreEqual('AAEC', TBlobResourceContents(LRead.Contents[1]).Blob);
  finally
    LRead.Free;
    LSource.Free;
  end;
end;

procedure TResultRoundTripTest.CallToolKeepsEveryContentShape;
var
  LSource, LRead: TCallToolResult;
  LEmbedded: TEmbeddedResourceText;
begin
  LSource := TCallToolResult.Create;
  LRead := TCallToolResult.Create;
  try
    LSource.Content
      .AddText('some text')
      .AddImage('image/png', 'iVBO')
      .AddAudio('audio/wav', 'UklG')
      .AddLink('text/plain', 'file:///c.txt', 'a link')
      .AddBlob('application/octet-stream', 'AAEC');

    LEmbedded := TEmbeddedResourceText.Create;
    LEmbedded.Resource.Uri := 'file:///d.txt';
    LEmbedded.Resource.Text := 'embedded';
    LSource.Content.Add(LEmbedded);

    RoundTrip(LSource, LRead);

    Assert.AreEqual(6, LRead.Content.Count);

    Assert.IsTrue(LRead.Content[0].ClassType = TTextContent, LRead.Content[0].ClassName);
    Assert.AreEqual('some text', TTextContent(LRead.Content[0]).Text);

    Assert.IsTrue(LRead.Content[1].ClassType = TImageContent, LRead.Content[1].ClassName);
    Assert.AreEqual('iVBO', TImageContent(LRead.Content[1]).Data);
    Assert.AreEqual('image/png', TImageContent(LRead.Content[1]).MimeType);

    Assert.IsTrue(LRead.Content[2].ClassType = TAudioContent, LRead.Content[2].ClassName);
    Assert.AreEqual('UklG', TAudioContent(LRead.Content[2]).Data);

    Assert.IsTrue(LRead.Content[3].ClassType = TResourceLink, LRead.Content[3].ClassName);
    Assert.AreEqual('file:///c.txt', TResourceLink(LRead.Content[3]).Uri);

    Assert.IsTrue(LRead.Content[4].ClassType = TEmbeddedResourceBlob, LRead.Content[4].ClassName);
    Assert.AreEqual('AAEC', TEmbeddedResourceBlob(LRead.Content[4]).Resource.Blob);

    Assert.IsTrue(LRead.Content[5].ClassType = TEmbeddedResourceText, LRead.Content[5].ClassName);
    Assert.AreEqual('embedded', TEmbeddedResourceText(LRead.Content[5]).Resource.Text);
  finally
    LRead.Free;
    LSource.Free;
  end;
end;

procedure TResultRoundTripTest.PromptMessagesKeepTheirContent;
var
  LSource, LRead: TGetPromptResult;
begin
  LSource := TGetPromptResult.Create;
  LRead := TGetPromptResult.Create;
  try
    LSource.Messages.AddText(TRole.User, 'question');
    LSource.Messages.AddImage(TRole.Assistant, 'image/png', 'iVBO');
    LSource.Messages.AddBlob(TRole.User, 'application/octet-stream', 'AAEC');

    RoundTrip(LSource, LRead);

    Assert.AreEqual(3, LRead.Messages.Count);

    Assert.IsTrue(LRead.Messages[0].ClassType = TPromptMessage<TTextContent>, LRead.Messages[0].ClassName);
    Assert.AreEqual(TRole.User, LRead.Messages[0].Role);
    Assert.AreEqual('question', TPromptMessage<TTextContent>(LRead.Messages[0]).Content.Text);

    Assert.IsTrue(LRead.Messages[1].ClassType = TPromptMessage<TImageContent>, LRead.Messages[1].ClassName);
    Assert.AreEqual(TRole.Assistant, LRead.Messages[1].Role);
    Assert.AreEqual('iVBO', TPromptMessage<TImageContent>(LRead.Messages[1]).Content.Data);

    Assert.IsTrue(LRead.Messages[2].ClassType = TPromptMessage<TEmbeddedResourceBlob>, LRead.Messages[2].ClassName);
    Assert.AreEqual('AAEC',
      TPromptMessage<TEmbeddedResourceBlob>(LRead.Messages[2]).Content.Resource.Blob);
  finally
    LRead.Free;
    LSource.Free;
  end;
end;

procedure TResultRoundTripTest.UnknownContentTypeIsKeptAsBaseContent;
var
  LRead: TCallToolResult;
  LJSON: TJSONValue;
begin
  LRead := TCallToolResult.Create;
  LJSON := TJSONObject.ParseJSONValue(
    '{"content":[{"type":"hologram","depth":3},{"type":"text","text":"after"}]}');
  try
    TNeon.JSONToObject(LRead, LJSON, MCPNeonConfig);

    // The unknown item is kept as what can be said about it, and does not
    // cost the items after it
    Assert.AreEqual(2, LRead.Content.Count);
    Assert.IsTrue(LRead.Content[0].ClassType = TToolContent, LRead.Content[0].ClassName);
    Assert.AreEqual('hologram', LRead.Content[0].&Type);
    Assert.AreEqual('after', TTextContent(LRead.Content[1]).Text);
  finally
    LJSON.Free;
    LRead.Free;
  end;
end;

procedure TResultRoundTripTest.AdoptItemsOwnsEveryListResult;
var
  LTools: TListToolsResult;
  LResources: TListResourcesResult;
  LTemplates: TListResourceTemplatesResult;
  LPrompts: TListPromptsResult;
begin
  LTools := TListToolsResult.Create;
  LResources := TListResourcesResult.Create;
  LTemplates := TListResourceTemplatesResult.Create;
  LPrompts := TListPromptsResult.Create;
  try
    Assert.IsFalse(LTools.Tools.OwnsObjects, 'a live list borrows the registry''s items');
    Assert.IsFalse(LResources.Resources.OwnsObjects);
    Assert.IsFalse(LTemplates.ResourceTemplates.OwnsObjects);
    Assert.IsFalse(LPrompts.Prompts.OwnsObjects);

    LTools.AdoptItems;
    LResources.AdoptItems;
    LTemplates.AdoptItems;
    LPrompts.AdoptItems;

    Assert.IsTrue(LTools.Tools.OwnsObjects);
    Assert.IsTrue(LResources.Resources.OwnsObjects);
    Assert.IsTrue(LTemplates.ResourceTemplates.OwnsObjects);
    Assert.IsTrue(LPrompts.Prompts.OwnsObjects);

    // Owned now, so freeing the results frees these too: the leak check
    // is what proves it
    LTools.Tools.Add(NewTool('owned'));
  finally
    LPrompts.Free;
    LTemplates.Free;
    LResources.Free;
    LTools.Free;
  end;
end;

procedure TResultRoundTripTest.PaginateOverAnAdoptedListFreesDroppedItems;
var
  LApi: TMCPApiAccess;
  LResult: TListToolsResult;
  LCursor: NullString;
  LNext: NullString;
begin
  LApi := TMCPApiAccess.Create;
  LResult := TListToolsResult.Create;
  try
    LResult.AdoptItems;
    LResult.Tools.Add(NewTool('a'));
    LResult.Tools.Add(NewTool('b'));
    LResult.Tools.Add(NewTool('c'));

    // Resume after 'a', one per page: 'a' is dropped before the page and 'c'
    // after it. Both are owned and nobody else holds them, so Extract would
    // leak them; the leak check is the assertion that Delete freed them.
    LCursor := TMCPCursor.Encode(TMCPPageKind.Tools, 'a');
    LNext := LApi.Paginate<TMCPTool>(LResult.Tools, ToolKey, TMCPPageKind.Tools, LCursor, 1);

    Assert.AreEqual(1, LResult.Tools.Count);
    Assert.AreEqual('b', LResult.Tools[0].Name);
    Assert.IsTrue(LNext.HasValue, 'there is a page after b');
  finally
    LResult.Free;
    LApi.Free;
  end;
end;

procedure TResultRoundTripTest.PaginateOverALiveListFreesNothing;
var
  LApi: TMCPApiAccess;
  LRegistry: TObjectList<TMCPTool>;
  LResult: TListToolsResult;
  LTool: TMCPTool;
  LNoCursor: NullString;
begin
  LApi := TMCPApiAccess.Create;
  LRegistry := TObjectList<TMCPTool>.Create(True);
  LResult := TListToolsResult.Create;
  try
    LRegistry.Add(NewTool('a'));
    LRegistry.Add(NewTool('b'));
    LRegistry.Add(NewTool('c'));
    for LTool in LRegistry do
      LResult.Tools.Add(LTool);

    LApi.Paginate<TMCPTool>(LResult.Tools, ToolKey, TMCPPageKind.Tools, LNoCursor, 1);

    Assert.AreEqual(1, LResult.Tools.Count);

    // The registry's items are untouched: reading them would fault, or show
    // garbage, had Delete freed them
    Assert.AreEqual('a', LRegistry[0].Name);
    Assert.AreEqual('b', LRegistry[1].Name);
    Assert.AreEqual('c', LRegistry[2].Name);
  finally
    LResult.Free;
    LRegistry.Free;
    LApi.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TResultRoundTripTest);

end.
