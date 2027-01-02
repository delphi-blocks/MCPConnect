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
unit MCPConnect.Tests.MCP.Resources;

interface

uses
  System.SysUtils, System.IOUtils, System.JSON,
  DUnitX.TestFramework,

  Neon.Core.Persistence.JSON,

  JRPC.Classes,
  JRPC.Core,
  MCPConnect.MCP.Server,
  MCPConnect.MCP.Server.Api,
  MCPConnect.Configuration.MCP,
  MCPConnect.MCP.Attributes,
  MCPConnect.MCP.Types.Base,
  MCPConnect.MCP.Types.Resources;

type
  TTitledResources = class
  public
    [McpResource('report', 'res://report', 'text/plain', 'A report', 'title=Quarterly Report')]
    function Report: string;

    [McpResource('plain', 'res://plain', 'text/plain', 'No title tag')]
    function Plain: string;

    [McpResource('hidden', 'res://hidden', 'text/plain', 'Not listed', 'disabled')]
    function Hidden: string;

    [McpTemplate('file', 'file:///{path}', 'text/plain', 'A file', 'title=Any File')]
    function GetFile([McpParam('path', 'The path')] const path: string): string;

    function Manual: string;
  end;

  /// <summary>
  ///   Items with a name, a URI and nothing else.
  /// </summary>
  TBareResources = class
  public
    [McpResource('bare', 'res://bare', '')]
    function Bare: string;

    [McpAppUI('app', 'ui://app')]
    function App: string;

    [McpTemplate('any', 'any://{name}', '')]
    function Any([McpParam('name', '')] const AName: string): string;

    function Manual: string;

    function ManualAny(const AName: string): string;
  end;

  /// <summary>
  ///   Resource "title" and "size", the two fields 2026-07-28 adds to Resource.
  /// </summary>
  [TestFixture]
  TMCPResourceFieldsTest = class(TObject)
  private
    FServer: TMCPServer;
    FConfig: IMCPConfig;
    FBasePath: string;

    function ListResources: TJSONArray;
    function ListTemplates: TJSONArray;
    function FindByUri(AList: TJSONArray; const AUri: string): TJSONObject;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestTitleFromAttributeTag;
    [Test]
    procedure TestTitleAbsentWhenNotTagged;
    [Test]
    procedure TestTitleOnTemplateFromAttributeTag;
    [Test]
    procedure TestTitleFromProgrammaticRegistration;
    [Test]
    procedure TestDisabledTagWorksOnTheAttributePath;

    [Test]
    procedure TestStaticFileReportsItsSize;
    [Test]
    procedure TestSizeAbsentWhenUnknown;

    [Test]
    procedure TestTextsAbsentWhenNotGiven;
    [Test]
    procedure TestTextsAbsentWhenNotGivenOnTemplates;
  end;

  TTemplateService = class
  public
    [McpTemplate('note', 'note://{folder}/{id}{?lang,draft}', 'text/plain', 'A note')]
    function Note(
      [McpParam('folder', 'The folder')] const AFolder: string;
      [McpParam('id', 'The note')] const AId: string;
      [McpParam('lang', 'The language')] const ALang: string;
      [McpParam('draft', 'The draft')] const ADraft: string
    ): string;

    [McpTemplate('file', 'file:///{+path}', 'text/plain', 'A file in any folder')]
    function AnyFile([McpParam('path', 'The path')] const APath: string): string;

    [McpTemplate('wrong', 'wrong://{name}', 'text/plain', 'Its parameter is not in the template')]
    function Wrong([McpParam('other', 'Not there')] const AOther: string): string;
  end;

  TResourceRow = record
    FirstName: string;
  end;

  /// <summary>
  ///   Methods that build the contents themselves, one or a list.
  /// </summary>
  TContentsService = class
  public
    [McpResource('row', 'res://row', 'application/json')]
    function Row: TResourceRow;

    [McpTemplate('row_of', 'row://{id}', 'application/json')]
    function RowOf([McpParam('id', '')] const AId: string): TResourceRow;

    [McpResource('off', 'res://off', 'text/plain', '', 'disabled')]
    function Off: string;

    [McpTemplate('off_of', 'off://{id}', 'text/plain', '', 'disabled')]
    function OffOf([McpParam('id', '')] const AId: string): string;

    [McpResource('one', 'res://one', 'application/json')]
    function One: TTextResourceContents;

    [McpResource('base', 'res://base', 'application/json')]
    function Base: TResourceContents;

    [McpResource('blob', 'res://blob', 'application/json')]
    function Blob: TBlobResourceContents;

    [McpResource('list', 'res://list', 'application/json')]
    function List: TResourceContentsList;

    [McpTemplate('one_of', 'one://{id}', 'application/json')]
    function OneOf([McpParam('id', '')] const AId: string): TTextResourceContents;

    [McpTemplate('blob_of', 'blob://{id}', 'application/json')]
    function BlobOf([McpParam('id', '')] const AId: string): TBlobResourceContents;

    [McpTemplate('list_of', 'list://{id}', 'application/json')]
    function ListOf([McpParam('id', '')] const AId: string): TResourceContentsList;
  end;

  /// <summary>
  ///   resources/read of the URIs of a template, through TMCPResourcesApi.
  /// </summary>
  [TestFixture]
  TMCPTemplateReadTest = class(TObject)
  private
    FServer: TMCPServer;
    FApi: TMCPResourcesApi;
    FContext: TJRPCContext;
    FGarbage: IGarbageCollector;

    function Read(const AUri: string): string;
    function ReadContents(const AUri: string; out AMimeType: string): string;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    [TestCase('Only what has to be there', 'note://work/7|note work 7 [] []', '|')]
    [TestCase('One parameter', 'note://work/7?lang=it|note work 7 [it] []', '|')]
    [TestCase('In another order', 'note://work/7?draft=2&lang=it|note work 7 [it] [2]', '|')]
    [TestCase('Decoded', 'note://my%20work/a%2Fb?lang=x%26y|note my work a/b [x&y] []', '|')]
    [TestCase('Path', 'file:///docs/2026/plan.md|file docs/2026/plan.md', '|')]
    procedure TestRead(const AUri, AExpected: string);

    [Test]
    [TestCase('Parameter it does not have', 'note://work/7?other=1')]
    [TestCase('One part more', 'note://work/7/8')]
    [TestCase('One part less', 'note://work')]
    [TestCase('Disabled resource', 'res://off')]
    [TestCase('Disabled template', 'off://1')]
    procedure TestNotOfTheTemplate(const AUri: string);

    [Test]
    procedure TestParameterNotInTheTemplate;

    [Test]
    [TestCase('Resource', 'res://bare,bare')]
    [TestCase('Template', 'any://thing,any thing')]
    procedure TestReadWithoutMimeType(const AUri, AExpected: string);

    [Test]
    [TestCase('Resource, one', 'res://one|my://1 text/x-mine one', '|')]
    [TestCase('Resource, one as its base class', 'res://base|my://1 text/x-mine base', '|')]
    [TestCase('Resource, one blob', 'res://blob|my://1 image/x-mine blob:AAEC', '|')]
    [TestCase('Resource, a list', 'res://list|my://1 text/x-mine first;my://2 image/x-mine blob:AAEC', '|')]
    [TestCase('Template, one', 'one://7|my://1 text/x-mine 7', '|')]
    [TestCase('Template, one blob', 'blob://7|my://1 image/x-mine blob:AAEC', '|')]
    [TestCase('Template, a list', 'list://7|my://1 text/x-mine first;my://2 image/x-mine blob:AAEC', '|')]
    procedure TestContentsOfTheMethodAreUsedAsTheyAre(const AUri, AExpected: string);

    // The names of the members are those a tool gives to the same type
    [Test]
    [TestCase('Resource', 'res://row|{"firstName":"Ada"}', '|')]
    [TestCase('Template', 'row://Bob|{"firstName":"Bob"}', '|')]
    procedure TestObjectsAreCamelCase(const AUri, AExpected: string);
  end;

implementation

{ TTitledResources }

function TTitledResources.Report: string;
begin
  Result := 'r';
end;

function TTitledResources.Plain: string;
begin
  Result := 'p';
end;

function TTitledResources.Hidden: string;
begin
  Result := 'h';
end;

function TTitledResources.GetFile(const path: string): string;
begin
  Result := path;
end;

function TTitledResources.Manual: string;
begin
  Result := 'm';
end;

{ TBareResources }

function TBareResources.Bare: string;
begin
  Result := 'bare';
end;

function TBareResources.App: string;
begin
  Result := '<html></html>';
end;

function TBareResources.Any(const AName: string): string;
begin
  Result := 'any ' + AName;
end;

function TBareResources.Manual: string;
begin
  Result := 'manual';
end;

function TBareResources.ManualAny(const AName: string): string;
begin
  Result := 'manual ' + AName;
end;

{ TContentsService }

function TContentsService.Row: TResourceRow;
begin
  Result.FirstName := 'Ada';
end;

function TContentsService.RowOf(const AId: string): TResourceRow;
begin
  Result.FirstName := AId;
end;

function TContentsService.Off: string;
begin
  Result := 'off';
end;

function TContentsService.OffOf(const AId: string): string;
begin
  Result := AId;
end;

function TContentsService.One: TTextResourceContents;
begin
  Result := OneOf('one');
end;

function TContentsService.Base: TResourceContents;
begin
  Result := OneOf('base');
end;

function TContentsService.Blob: TBlobResourceContents;
begin
  Result := TBlobResourceContents.Create;
  Result.Uri := 'my://1';
  Result.MimeType := 'image/x-mine';
  Result.Blob := 'AAEC';
end;

function TContentsService.List: TResourceContentsList;
begin
  Result := TResourceContentsList.Create;
  Result
    .AddText('my://1', 'text/x-mine', 'first')
    .AddBlob('my://2', 'image/x-mine', 'AAEC');
end;

function TContentsService.OneOf(const AId: string): TTextResourceContents;
begin
  Result := TTextResourceContents.Create;
  Result.Uri := 'my://1';
  Result.MimeType := 'text/x-mine';
  Result.Text := AId;
end;

function TContentsService.BlobOf(const AId: string): TBlobResourceContents;
begin
  Result := Blob;
end;

function TContentsService.ListOf(const AId: string): TResourceContentsList;
begin
  Result := List;
end;

{ TMCPResourceFieldsTest }

procedure TMCPResourceFieldsTest.Setup;
begin
  FBasePath := TPath.Combine(TPath.GetTempPath, 'mcpconnect-restest');
  TDirectory.CreateDirectory(FBasePath);
  TFile.WriteAllText(TPath.Combine(FBasePath, 'readme.md'), 'hello');

  FServer := TMCPServer.Create(nil);
  FConfig := FServer.Plugin.Configure<IMCPConfig>;
  FConfig.Resources
    .SetBasePath(FBasePath)
    .RegisterClass(TTitledResources)
    .RegisterFile('readme.md', 'The readme')
    .RegisterResource(TTitledResources, 'Manual', 'manual', 'res://manual',
      'text/plain', 'The manual', 'title=User Manual');
end;

procedure TMCPResourceFieldsTest.TearDown;
begin
  FConfig := nil;
  FServer.Free;

  TFile.Delete(TPath.Combine(FBasePath, 'readme.md'));
  TDirectory.Delete(FBasePath);
end;

function TMCPResourceFieldsTest.ListResources: TJSONArray;
var
  LResult: TListResourcesResult;
  LJson: TJSONObject;
begin
  LResult := TListResourcesResult.Create;
  try
    FServer.GetConfiguration<TMCPConfig>.Resources.ResourceList(LResult);

    LJson := TNeon.ObjectToJSON(LResult, MCPNeonConfig) as TJSONObject;
    try
      Result := LJson.GetValue('resources').Clone as TJSONArray;
    finally
      LJson.Free;
    end;
  finally
    LResult.Free;
  end;
end;

function TMCPResourceFieldsTest.ListTemplates: TJSONArray;
var
  LResult: TListResourceTemplatesResult;
  LJson: TJSONObject;
begin
  LResult := TListResourceTemplatesResult.Create;
  try
    FServer.GetConfiguration<TMCPConfig>.Resources.TemplateList(LResult);

    LJson := TNeon.ObjectToJSON(LResult, MCPNeonConfig) as TJSONObject;
    try
      Result := LJson.GetValue('resourceTemplates').Clone as TJSONArray;
    finally
      LJson.Free;
    end;
  finally
    LResult.Free;
  end;
end;

function TMCPResourceFieldsTest.FindByUri(AList: TJSONArray; const AUri: string): TJSONObject;
var
  LItem: TJSONValue;
  LEntry: TJSONObject;
begin
  for LItem in AList do
  begin
    LEntry := LItem as TJSONObject;
    if (LEntry.GetValue<string>('uri', '') = AUri) or
       (LEntry.GetValue<string>('uriTemplate', '') = AUri) then
      Exit(LEntry);
  end;

  Result := nil;
end;

procedure TMCPResourceFieldsTest.TestTitleFromAttributeTag;
var
  LList: TJSONArray;
begin
  LList := ListResources;
  try
    Assert.AreEqual('Quarterly Report',
      FindByUri(LList, 'res://report').GetValue<string>('title'));
  finally
    LList.Free;
  end;
end;

procedure TMCPResourceFieldsTest.TestTitleAbsentWhenNotTagged;
var
  LList: TJSONArray;
begin
  LList := ListResources;
  try
    // An untagged resource must not emit an empty title: clients fall back to name
    Assert.IsNull(FindByUri(LList, 'res://plain').GetValue('title'));
  finally
    LList.Free;
  end;
end;

procedure TMCPResourceFieldsTest.TestTitleOnTemplateFromAttributeTag;
var
  LList: TJSONArray;
begin
  LList := ListTemplates;
  try
    Assert.AreEqual('Any File',
      FindByUri(LList, 'file:///{path}').GetValue<string>('title'));
  finally
    LList.Free;
  end;
end;

procedure TMCPResourceFieldsTest.TestTitleFromProgrammaticRegistration;
var
  LList: TJSONArray;
begin
  LList := ListResources;
  try
    Assert.AreEqual('User Manual',
      FindByUri(LList, 'res://manual').GetValue<string>('title'));
  finally
    LList.Free;
  end;
end;

procedure TMCPResourceFieldsTest.TestDisabledTagWorksOnTheAttributePath;
var
  LList: TJSONArray;
begin
  // The attribute path parsed no tags at all before, so "disabled" was ignored
  LList := ListResources;
  try
    Assert.IsNull(FindByUri(LList, 'res://hidden'), 'A disabled resource must not be listed');
  finally
    LList.Free;
  end;
end;

procedure TMCPResourceFieldsTest.TestStaticFileReportsItsSize;
var
  LList: TJSONArray;
  LEntry: TJSONObject;
begin
  LList := ListResources;
  try
    LEntry := FindByUri(LList, 'res://readme.md');
    Assert.IsNotNull(LEntry, 'The static file should be listed');
    Assert.AreEqual(5, LEntry.GetValue<Integer>('size'), 'readme.md holds "hello"');
  finally
    LList.Free;
  end;
end;

procedure TMCPResourceFieldsTest.TestSizeAbsentWhenUnknown;
var
  LList: TJSONArray;
begin
  LList := ListResources;
  try
    // A method-backed resource has no size until it is read, and 0 is a value
    // a client would read as "empty file"
    Assert.IsNull(FindByUri(LList, 'res://report').GetValue('size'));
  finally
    LList.Free;
  end;
end;

procedure TMCPResourceFieldsTest.TestTextsAbsentWhenNotGiven;
var
  LList: TJSONArray;
begin
  FConfig.Resources
    .RegisterClass(TBareResources)
    .RegisterResource(TBareResources, 'Manual', 'manual', 'res://bare-manual', '')
    .RegisterUI(TBareResources, 'Manual', 'manual', 'ui://bare-manual')
    .RegisterFile('bare.md', '');

  LList := ListResources;
  try
    // An empty text is one that was not given, not one to show
    Assert.AreEqual('{"uri":"res://bare","name":"bare"}', FindByUri(LList, 'res://bare').ToJSON);
    Assert.AreEqual('{"uri":"res://bare-manual","name":"manual"}', FindByUri(LList, 'res://bare-manual').ToJSON);
    Assert.IsNull(FindByUri(LList, 'ui://app').GetValue('description'));
    Assert.IsNull(FindByUri(LList, 'ui://bare-manual').GetValue('description'));
    Assert.IsNull(FindByUri(LList, 'res://bare.md').GetValue('description'));
  finally
    LList.Free;
  end;
end;

procedure TMCPResourceFieldsTest.TestTextsAbsentWhenNotGivenOnTemplates;
var
  LList: TJSONArray;
begin
  FConfig.Resources
    .RegisterClass(TBareResources)
    .RegisterTemplate(TBareResources, 'ManualAny', 'manual', 'manual://{name}', ['name'], '');

  LList := ListTemplates;
  try
    Assert.AreEqual('{"uriTemplate":"any://{name}","name":"any"}', FindByUri(LList, 'any://{name}').ToJSON);
    Assert.AreEqual('{"uriTemplate":"manual://{name}","name":"manual"}', FindByUri(LList, 'manual://{name}').ToJSON);
  finally
    LList.Free;
  end;
end;

{ TTemplateService }

function TTemplateService.Note(const AFolder, AId, ALang, ADraft: string): string;
begin
  Result := Format('note %s %s [%s] [%s]', [AFolder, AId, ALang, ADraft]);
end;

function TTemplateService.AnyFile(const APath: string): string;
begin
  Result := 'file ' + APath;
end;

function TTemplateService.Wrong(const AOther: string): string;
begin
  Result := AOther;
end;

{ TMCPTemplateReadTest }

procedure TMCPTemplateReadTest.Setup;
begin
  FServer := TMCPServer.Create(nil);
  FServer.Plugin.Configure<IMCPConfig>.Resources
    .RegisterClass(TTemplateService)
    .RegisterClass(TBareResources)
    .RegisterClass(TContentsService);

  FGarbage := TGarbageCollector.Create;
  FContext := TJRPCContext.Create;
  FContext.AddContent(TObject(FGarbage));
  FContext.AddContent(FServer.GetConfiguration<TMCPConfig>);

  FApi := TMCPResourcesApi.Create;
  FContext.Inject(FApi);
end;

procedure TMCPTemplateReadTest.TearDown;
begin
  FApi.Free;
  FContext.Free;
  FGarbage := nil;
  FServer.Free;
end;

function TMCPTemplateReadTest.Read(const AUri: string): string;
var
  LMimeType: string;
begin
  Result := ReadContents(AUri, LMimeType);
end;

function TMCPTemplateReadTest.ReadContents(const AUri: string; out AMimeType: string): string;
var
  LParams: TReadResourceParams;
  LResult: TBaseResult;
  LContents: TTextResourceContents;
begin
  LParams := TReadResourceParams.Create;
  try
    LParams.Uri := AUri;
    LResult := FApi.ReadResource(LParams);
  finally
    LParams.Free;
  end;
  try
    LContents := (LResult as TReadResourceResult).Contents[0] as TTextResourceContents;
    AMimeType := LContents.MimeType.GetValueOrDefault;
    Result := LContents.Text;
  finally
    LResult.Free;
  end;
end;

procedure TMCPTemplateReadTest.TestRead(const AUri, AExpected: string);
begin
  Assert.AreEqual(AExpected, Read(AUri));
end;

procedure TMCPTemplateReadTest.TestNotOfTheTemplate(const AUri: string);
begin
  Assert.WillRaiseWithMessage(
    procedure
    begin
      Read(AUri);
    end, EJRPCInvalidParamsError, Format(SMCPResourceNotFound, [AUri]));
end;

procedure TMCPTemplateReadTest.TestParameterNotInTheTemplate;
begin
  Assert.WillRaiseWithMessage(
    procedure
    begin
      Read('wrong://a');
    end, EMCPException, Format(STemplateParamNameNotInUriFmt, ['other']));
end;

procedure TMCPTemplateReadTest.TestReadWithoutMimeType(const AUri, AExpected: string);
var
  LMimeType: string;
begin
  Assert.AreEqual(AExpected, ReadContents(AUri, LMimeType));
  Assert.AreEqual('text/plain', LMimeType);
end;

procedure TMCPTemplateReadTest.TestObjectsAreCamelCase(const AUri, AExpected: string);
begin
  Assert.AreEqual(AExpected, Read(AUri));
end;

procedure TMCPTemplateReadTest.TestContentsOfTheMethodAreUsedAsTheyAre(const AUri, AExpected: string);
var
  LParams: TReadResourceParams;
  LResult: TBaseResult;
  LContent: TResourceContents;
  LActual: string;
begin
  LParams := TReadResourceParams.Create;
  try
    LParams.Uri := AUri;
    LResult := FApi.ReadResource(LParams);
    try
      LActual := '';
      for LContent in (LResult as TReadResourceResult).Contents do
      begin
        if LActual <> '' then
          LActual := LActual + ';';
        LActual := LActual + LContent.Uri + ' ' + LContent.MimeType.GetValueOrDefault + ' ';
        if LContent is TBlobResourceContents then
          LActual := LActual + 'blob:' + TBlobResourceContents(LContent).Blob
        else
          LActual := LActual + (LContent as TTextResourceContents).Text;
      end;
    finally
      LResult.Free;
    end;
  finally
    LParams.Free;
  end;

  Assert.AreEqual(AExpected, LActual);
end;

initialization
  TDUnitX.RegisterTestFixture(TMCPResourceFieldsTest);
  TDUnitX.RegisterTestFixture(TMCPTemplateReadTest);

end.
