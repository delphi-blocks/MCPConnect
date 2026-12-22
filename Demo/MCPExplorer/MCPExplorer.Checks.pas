unit MCPExplorer.Checks;

{
  Looks for mistakes in what a server declares: names no client accepts, schemas that contradict
  themselves, descriptions a model would miss. It reads the lists already loaded and asks the
  server for nothing: no tool is called. No VCL.
}

interface

{$SCOPEDENUMS ON}

uses
  System.SysUtils, System.JSON, System.Generics.Collections,

  MCPConnect.MCP.Types.Tool,
  MCPConnect.MCP.Types.Tools,
  MCPConnect.MCP.Types.Resources,
  MCPConnect.MCP.Types.Prompts,

  MCPExplorer.Connection;

type
  TCheckSeverity = (
    /// <summary>
    ///   Against the protocol: clients may refuse the item, or never reach it.
    /// </summary>
    Error,

    /// <summary>
    ///   Allowed, but likely a mistake, or something a model will stumble on.
    /// </summary>
    Warning,

    /// <summary>
    ///   Worth knowing.
    /// </summary>
    Info);

  TCheckFinding = record
    Severity: TCheckSeverity;

    /// <summary>
    ///   What kind of item it is about: "Server", "Tool", "Resource", "Template", "Prompt".
    /// </summary>
    Kind: string;

    /// <summary>
    ///   The name of the item, or its URI.
    /// </summary>
    Name: string;

    Text: string;

    /// <summary>
    ///   The tool, resource, template or prompt, owned by the connection. Nil when it is about the
    ///   server or a whole list.
    /// </summary>
    Item: TObject;
  end;

  TServerChecks = class
  private
    FFindings: TList<TCheckFinding>;

    // The item the checks are looking at
    FKind: string;
    FName: string;
    FItem: TObject;

    procedure Look(const AKind, AName: string; AItem: TObject);
    procedure Add(ASeverity: TCheckSeverity; const AText: string); overload;
    procedure Add(ASeverity: TCheckSeverity; const AFormat: string; const AArgs: array of const); overload;

    /// <summary>
    ///   Reports AValue when it is already among ASeen, and adds it otherwise.
    /// </summary>
    procedure CheckUnique(ASeen: TList<string>; const AWhat, AValue: string);

    procedure CheckTool(ATool: TMCPTool; ALegacy: Boolean);
    procedure CheckHints(ATool: TMCPTool);
    procedure CheckInputSchema(ASchema: TJSONObject);
    procedure CheckRequired(ASchema, AProperties: TJSONObject);
    procedure CheckHeaders(AProperties: TJSONObject; const APath: string; ASeen: TList<string>);
    procedure CheckTemplate(ATemplate: TMCPResourceTemplate);
  public
    constructor Create;
    destructor Destroy; override;

    /// <summary>
    ///   All the checks on what AConnection has loaded.
    /// </summary>
    class function Run(AConnection: TExplorerConnection): TArray<TCheckFinding>; static;

    procedure CheckServer(AConnection: TExplorerConnection);

    /// <param name="ATools">
    ///   The tools; nil when the server has none.
    /// </param>
    /// <param name="ALegacy">
    ///   True for a pre-2026 server, whose output schemas have to be objects.
    /// </param>
    procedure CheckTools(ATools: TMCPTools; ALegacy: Boolean);

    procedure CheckResources(AResources: TMCPResources);
    procedure CheckTemplates(ATemplates: TMCPTemplates);
    procedure CheckPrompts(APrompts: TMCPPrompts);

    /// <summary>
    ///   What was found so far, the most serious first, otherwise in the order of the lists.
    /// </summary>
    function Findings: TArray<TCheckFinding>;
  end;

implementation

uses
  System.RegularExpressions,

  Neon.Core.Nullables,

  MCPConnect.Client,
  MCPConnect.MCP.Types.Base,
  MCPConnect.MCP.Middleware.Headers;

function IsBlank(const AText: NullString): Boolean;
begin
  Result := AText.GetValueOrDefault('').Trim = '';
end;

function HasScheme(const AUri: string): Boolean;
begin
  Result := TRegEx.IsMatch(AUri, '^[A-Za-z][A-Za-z0-9+.\-]*:');
end;

/// <summary>
///   True when ASchema says something about the value, with or without a "type".
/// </summary>
function SaysWhat(ASchema: TJSONObject): Boolean;
const
  KEYWORDS: array[0..6] of string = ('type', '$ref', 'enum', 'const', 'anyOf', 'oneOf', 'allOf');
var
  LKeyword: string;
begin
  for LKeyword in KEYWORDS do
    if Assigned(ASchema.GetValue(LKeyword)) then
      Exit(True);
  Result := False;
end;

{ TServerChecks }

constructor TServerChecks.Create;
begin
  inherited Create;
  FFindings := TList<TCheckFinding>.Create;
end;

destructor TServerChecks.Destroy;
begin
  FFindings.Free;
  inherited;
end;

class function TServerChecks.Run(AConnection: TExplorerConnection): TArray<TCheckFinding>;
var
  LChecks: TServerChecks;
begin
  LChecks := TServerChecks.Create;
  try
    LChecks.CheckServer(AConnection);
    LChecks.CheckTools(AConnection.Tools, AConnection.Client.IsLegacy);
    LChecks.CheckResources(AConnection.Resources);
    LChecks.CheckTemplates(AConnection.Templates);
    LChecks.CheckPrompts(AConnection.Prompts);
    Result := LChecks.Findings;
  finally
    LChecks.Free;
  end;
end;

function TServerChecks.Findings: TArray<TCheckFinding>;
var
  LSeverity: TCheckSeverity;
  LFinding: TCheckFinding;
begin
  Result := [];
  for LSeverity := Low(TCheckSeverity) to High(TCheckSeverity) do
    for LFinding in FFindings do
      if LFinding.Severity = LSeverity then
        Result := Result + [LFinding];
end;

procedure TServerChecks.Look(const AKind, AName: string; AItem: TObject);
begin
  FKind := AKind;
  FName := AName;
  FItem := AItem;
end;

procedure TServerChecks.Add(ASeverity: TCheckSeverity; const AText: string);
var
  LFinding: TCheckFinding;
begin
  LFinding.Severity := ASeverity;
  LFinding.Kind := FKind;
  LFinding.Name := FName;
  LFinding.Item := FItem;
  LFinding.Text := AText;
  FFindings.Add(LFinding);
end;

procedure TServerChecks.Add(ASeverity: TCheckSeverity; const AFormat: string; const AArgs: array of const);
begin
  Add(ASeverity, Format(AFormat, AArgs));
end;

procedure TServerChecks.CheckUnique(ASeen: TList<string>; const AWhat, AValue: string);
begin
  if ASeen.Contains(AValue) then
    Add(TCheckSeverity.Error, 'The %s "%s" is declared more than once: only one of them can be reached', [AWhat, AValue])
  else
    ASeen.Add(AValue);
end;

procedure TServerChecks.CheckServer(AConnection: TExplorerConnection);
const
  SECTIONS: array[TExplorerSection] of string = ('tools', 'resources', 'resource templates', 'prompts');
var
  LClient: TMCPClient;
  LSection: TExplorerSection;

  procedure CheckListChanged(ASection: TExplorerSection; const AName: string; const AValue: NullBoolean);
  begin
    // Only a capability with a flag can be told from a missing one here: an empty object leaves no
    // trace in TServerCapabilities, so "listed but not declared" is not checked
    if AValue.HasValue and (AConnection.SectionState[ASection] = TExplorerSectionState.Unsupported) then
      Add(TCheckSeverity.Error, 'The "%s" capability is declared, but the server does not know %s/list', [AName, AName]);
  end;

begin
  LClient := AConnection.Client;
  Look('Server', LClient.ServerInfo.Name, nil);

  if LClient.ServerInfo.Name.Trim = '' then
    Add(TCheckSeverity.Error, 'The server does not state its name');
  if LClient.ServerInfo.Version.Trim = '' then
    Add(TCheckSeverity.Error, 'The server does not state its version');

  CheckListChanged(TExplorerSection.Tools, 'tools', LClient.Capabilities.Tools.ListChanged);
  CheckListChanged(TExplorerSection.Resources, 'resources', LClient.Capabilities.Resources.ListChanged);
  CheckListChanged(TExplorerSection.Prompts, 'prompts', LClient.Capabilities.Prompts.ListChanged);

  for LSection := Low(TExplorerSection) to High(TExplorerSection) do
    case AConnection.SectionState[LSection] of
      TExplorerSectionState.Failed:
        Add(TCheckSeverity.Error, 'The list of %s could not be read, so it was not checked: %s',
          [SECTIONS[LSection], AConnection.SectionError[LSection]]);
      TExplorerSectionState.Pending:
        Add(TCheckSeverity.Info, 'The list of %s was not loaded, so it was not checked', [SECTIONS[LSection]]);
    end;

  if LClient.IsLegacy then
    Add(TCheckSeverity.Info, 'The server speaks %s, a revision older than 2026-07-28', [LClient.ProtocolVersion]);
  if LClient.Instructions.Trim = '' then
    Add(TCheckSeverity.Info, 'There are no instructions to tell a model what the server is for');
end;

procedure TServerChecks.CheckTools(ATools: TMCPTools; ALegacy: Boolean);
var
  LTool: TMCPTool;
  LNames: TList<string>;
begin
  if not Assigned(ATools) then
    Exit;

  LNames := TList<string>.Create;
  try
    for LTool in ATools do
    begin
      Look('Tool', LTool.Name, LTool);
      CheckUnique(LNames, 'name', LTool.Name);
      CheckTool(LTool, ALegacy);
    end;
  finally
    LNames.Free;
  end;
end;

procedure TServerChecks.CheckTool(ATool: TMCPTool; ALegacy: Boolean);
var
  LApp: string;
begin
  if not IsValidToolName(ATool.Name) then
    Add(TCheckSeverity.Error, 'The name is not valid: it takes 1 to 128 letters, digits, "_", "-" and "."');

  if IsBlank(ATool.Description) then
    Add(TCheckSeverity.Warning, 'There is no description: a model has only the name to decide when to call it');

  CheckHints(ATool);
  CheckInputSchema(ATool.InputSchema);

  // Any schema will do since 2026-07-28; before, structuredContent was always an object
  if ALegacy and Assigned(ATool.OutputSchema) and (ATool.OutputSchema.Count > 0) and
    (SchemaJSONType(ATool.OutputSchema) <> 'object') then
    Add(TCheckSeverity.Error, 'The outputSchema is not of type "object", which this protocol revision requires');

  if Assigned(ATool.Meta) and ATool.Meta.TryGetValue<string>('ui.resourceUri', LApp) and
    not LApp.StartsWith('ui://', True) then
    Add(TCheckSeverity.Error, 'The app "%s" is not a ui:// resource', [LApp]);
end;

procedure TServerChecks.CheckHints(ATool: TMCPTool);
var
  LHints: TToolAnnotation;
begin
  LHints := ATool.Annotations;
  if not Assigned(LHints) or not (LHints.ReadOnlyHint.HasValue or LHints.DestructiveHint.HasValue) then
  begin
    Add(TCheckSeverity.Info, 'It does not say whether it is read only or destructive: clients should assume it is destructive');
    Exit;
  end;

  if LHints.ReadOnlyHint.GetValueOrDefault(False) and LHints.DestructiveHint.GetValueOrDefault(False) then
    Add(TCheckSeverity.Warning, 'It is declared both read only and destructive');
end;

procedure TServerChecks.CheckInputSchema(ASchema: TJSONObject);
var
  LValue: TJSONValue;
  LProperties: TJSONObject;
  LPair: TJSONPair;
  LSchema: TJSONObject;
  LUndescribed, LUntyped: string;
  LSeen: TList<string>;

  procedure Append(var AList: string; const AName: string);
  begin
    if AList <> '' then
      AList := AList + ', ';
    AList := AList + AName;
  end;

begin
  if not Assigned(ASchema) or (ASchema.Count = 0) then
  begin
    Add(TCheckSeverity.Error, 'There is no inputSchema: a tool with no parameters still needs {"type": "object"}');
    Exit;
  end;

  LValue := ASchema.GetValue('type');
  if not IsJSONString(LValue) or (LValue.Value <> 'object') then
    Add(TCheckSeverity.Error, 'The inputSchema is not of type "object"');

  LProperties := nil;
  LValue := ASchema.GetValue('properties');
  if LValue is TJSONObject then
    LProperties := TJSONObject(LValue)
  else if Assigned(LValue) then
    Add(TCheckSeverity.Error, 'The "properties" of the inputSchema are not an object');

  CheckRequired(ASchema, LProperties);
  if not Assigned(LProperties) then
    Exit;

  // One finding for all the parameters: a tool with ten of them has one problem, not ten
  LUndescribed := '';
  LUntyped := '';
  for LPair in LProperties do
  begin
    LSchema := nil;
    if LPair.JsonValue is TJSONObject then
      LSchema := TJSONObject(LPair.JsonValue);

    if not Assigned(LSchema) or not SaysWhat(LSchema) then
      Append(LUntyped, LPair.JsonString.Value);

    LValue := nil;
    if Assigned(LSchema) then
      LValue := LSchema.GetValue('description');
    if not IsJSONString(LValue) or (LValue.Value.Trim = '') then
      Append(LUndescribed, LPair.JsonString.Value);
  end;

  if LUndescribed <> '' then
    Add(TCheckSeverity.Warning, 'No description for: %s', [LUndescribed]);
  if LUntyped <> '' then
    Add(TCheckSeverity.Warning, 'The schema does not say what these are: %s', [LUntyped]);

  LSeen := TList<string>.Create;
  try
    CheckHeaders(LProperties, '', LSeen);
  finally
    LSeen.Free;
  end;
end;

procedure TServerChecks.CheckRequired(ASchema, AProperties: TJSONObject);
var
  LRequired, LName: TJSONValue;
begin
  LRequired := ASchema.GetValue('required');
  if not Assigned(LRequired) then
    Exit;

  if not (LRequired is TJSONArray) then
  begin
    Add(TCheckSeverity.Error, 'The "required" of the inputSchema is not an array');
    Exit;
  end;

  for LName in TJSONArray(LRequired) do
    if not IsJSONString(LName) then
      Add(TCheckSeverity.Error, 'The "required" of the inputSchema holds something other than a name: %s', [LName.ToJSON])
    // Values[] takes the name whole: a parameter may have a dot in it
    else if not Assigned(AProperties) or not Assigned(AProperties.Values[LName.Value]) then
      Add(TCheckSeverity.Warning, 'The parameter "%s" is required but is not among the properties', [LName.Value]);
end;

procedure TServerChecks.CheckHeaders(AProperties: TJSONObject; const APath: string; ASeen: TList<string>);
const
  // What a client does about any of these
  DROPPED = ': clients drop the whole tool';
var
  LPair: TJSONPair;
  LSchema: TJSONObject;
  LHeader, LNested: TJSONValue;
  LName, LType: string;
begin
  for LPair in AProperties do
  begin
    if not (LPair.JsonValue is TJSONObject) then
      Continue;
    LSchema := TJSONObject(LPair.JsonValue);
    LName := APath + LPair.JsonString.Value;

    LHeader := LSchema.GetValue(MCP_SCHEMA_HEADER_KEYWORD);
    if Assigned(LHeader) then
    begin
      if not IsJSONString(LHeader) or not IsValidHeaderParamName(LHeader.Value) then
        Add(TCheckSeverity.Error, 'The x-mcp-header of "%s" is not a valid header name' + DROPPED, [LName])
      else if ASeen.Contains(LHeader.Value.ToLower) then
        Add(TCheckSeverity.Error, 'The x-mcp-header "%s" of "%s" is already used by another parameter' + DROPPED,
          [LHeader.Value, LName])
      else
        ASeen.Add(LHeader.Value.ToLower);

      LType := SchemaJSONType(LSchema);
      if (LType <> 'integer') and (LType <> 'string') and (LType <> 'boolean') then
        Add(TCheckSeverity.Error, 'The x-mcp-header of "%s" is on neither an integer, a string nor a boolean' + DROPPED,
          [LName]);
    end;

    LNested := LSchema.GetValue('properties');
    if LNested is TJSONObject then
      CheckHeaders(TJSONObject(LNested), LName + '.', ASeen);
  end;
end;

procedure TServerChecks.CheckResources(AResources: TMCPResources);
var
  LResource: TMCPResource;
  LUris: TList<string>;
begin
  if not Assigned(AResources) then
    Exit;

  LUris := TList<string>.Create;
  try
    for LResource in AResources do
    begin
      Look('Resource', LResource.Name, LResource);
      if LResource.Name.Trim = '' then
      begin
        FName := LResource.Uri;
        Add(TCheckSeverity.Error, 'There is no name');
      end;

      if HasScheme(LResource.Uri) then
        CheckUnique(LUris, 'URI', LResource.Uri)
      else
        Add(TCheckSeverity.Error, 'The URI "%s" has no scheme', [LResource.Uri]);

      if IsBlank(LResource.Description) then
        Add(TCheckSeverity.Info, 'There is no description');
      if IsBlank(LResource.MimeType) then
        Add(TCheckSeverity.Info, 'There is no MIME type');
    end;
  finally
    LUris.Free;
  end;
end;

procedure TServerChecks.CheckTemplates(ATemplates: TMCPTemplates);
var
  LTemplate: TMCPResourceTemplate;
  LUris: TList<string>;
begin
  if not Assigned(ATemplates) then
    Exit;

  LUris := TList<string>.Create;
  try
    for LTemplate in ATemplates do
    begin
      Look('Template', LTemplate.Name, LTemplate);
      if LTemplate.Name.Trim = '' then
      begin
        FName := LTemplate.UriTemplate.GetValueOrDefault('');
        Add(TCheckSeverity.Error, 'There is no name');
      end;

      CheckTemplate(LTemplate);
      if not IsBlank(LTemplate.UriTemplate) then
        CheckUnique(LUris, 'URI template', LTemplate.UriTemplate.Value);

      if IsBlank(LTemplate.Description) then
        Add(TCheckSeverity.Info, 'There is no description');
    end;
  finally
    LUris.Free;
  end;
end;

procedure TServerChecks.CheckTemplate(ATemplate: TMCPResourceTemplate);
var
  LUri, LRest: string;
begin
  LUri := ATemplate.UriTemplate.GetValueOrDefault('');
  if LUri.Trim = '' then
  begin
    Add(TCheckSeverity.Error, 'There is no URI template');
    Exit;
  end;

  // An RFC 6570 expression is never empty and never nested; what is left must have no brace
  LRest := TRegEx.Replace(LUri, '\{[^{}]+\}', '');
  if LRest.IndexOfAny(['{', '}']) >= 0 then
    Add(TCheckSeverity.Error, 'The braces of the URI template "%s" do not match', [LUri])
  else if LRest = LUri then
    Add(TCheckSeverity.Warning, 'The URI template "%s" has no {placeholder}: it is a plain resource', [LUri]);

  // "{scheme}://..." is legal, if unusual: nothing to say about the scheme then
  if not LUri.StartsWith('{') and not HasScheme(LUri) then
    Add(TCheckSeverity.Error, 'The URI template "%s" has no scheme', [LUri]);
end;

procedure TServerChecks.CheckPrompts(APrompts: TMCPPrompts);
var
  LPrompt: TMCPPrompt;
  LArgument: TPromptArgument;
  LNames, LArguments: TList<string>;
  LUndescribed: string;
begin
  if not Assigned(APrompts) then
    Exit;

  LNames := TList<string>.Create;
  LArguments := TList<string>.Create;
  try
    for LPrompt in APrompts do
    begin
      Look('Prompt', LPrompt.Name, LPrompt);
      if LPrompt.Name.Trim = '' then
        Add(TCheckSeverity.Error, 'There is no name');
      CheckUnique(LNames, 'name', LPrompt.Name);
      if IsBlank(LPrompt.Description) then
        Add(TCheckSeverity.Warning, 'There is no description');

      LArguments.Clear;
      LUndescribed := '';
      for LArgument in LPrompt.Arguments do
      begin
        if LArgument.Name.Trim = '' then
        begin
          Add(TCheckSeverity.Error, 'An argument has no name');
          Continue;
        end;

        CheckUnique(LArguments, 'argument', LArgument.Name);
        if IsBlank(LArgument.Description) then
        begin
          if LUndescribed <> '' then
            LUndescribed := LUndescribed + ', ';
          LUndescribed := LUndescribed + LArgument.Name;
        end;
      end;
      if LUndescribed <> '' then
        Add(TCheckSeverity.Warning, 'No description for: %s', [LUndescribed]);
    end;
  finally
    LArguments.Free;
    LNames.Free;
  end;
end;

end.
