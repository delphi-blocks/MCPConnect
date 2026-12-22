unit MCPExplorer.Describe;

{
  Turns what the server listed into text for the detail panes. No state, no VCL.
}

interface

uses
  System.SysUtils, System.Classes, System.JSON,

  Neon.Core.Nullables,

  MCPConnect.MCP.Types.Base,
  MCPConnect.MCP.Types.Tool,
  MCPConnect.MCP.Types.Resources,
  MCPConnect.MCP.Types.Prompts;

type
  /// <summary>
  ///   One top-level property of a tool's inputSchema.
  /// </summary>
  TToolParameter = record
    Name: string;
    TypeName: string;
    Required: Boolean;
    Description: string;
  end;

  TDescribe = class
  private
    class procedure AddLine(ALines: TStrings; const ACaption, AValue: string); static;
    class procedure AddHint(ALines: TStrings; const ACaption: string; const AValue: Nullable<Boolean>); static;
    class function Summary(ALines: TStrings; const ADescription: string): string; static;
    class function SchemaTypeName(ASchema: TJSONObject): string; static;
  public
    class function Tool(ATool: TMCPTool): string; static;
    class function Resource(AResource: TMCPResource): string; static;
    class function Template(ATemplate: TMCPResourceTemplate): string; static;
    class function Prompt(APrompt: TMCPPrompt): string; static;

    /// <summary>
    ///   The parameters of ATool, in the order its schema declares them.
    /// </summary>
    class function ToolParameters(ATool: TMCPTool): TArray<TToolParameter>; static;

    /// <summary>
    ///   The definition as indented JSON, the way the protocol spells it.
    /// </summary>
    class function Definition(AItem: TObject): string; static;

    /// <summary>
    ///   The names of the members of AObject, comma separated; empty for nil.
    /// </summary>
    class function MemberNames(AObject: TJSONObject): string; static;

    class function YesNo(AValue: Boolean): string; static;
  end;

implementation

uses
  Neon.Core.Persistence.JSON;

{ TDescribe }

class function TDescribe.YesNo(AValue: Boolean): string;
begin
  if AValue then
    Result := 'yes'
  else
    Result := 'no';
end;

class procedure TDescribe.AddLine(ALines: TStrings; const ACaption, AValue: string);
begin
  if AValue <> '' then
    ALines.Add(ACaption + ': ' + AValue);
end;

class procedure TDescribe.AddHint(ALines: TStrings; const ACaption: string; const AValue: Nullable<Boolean>);
begin
  // A hint the server left out is not the same as "no"
  if AValue.HasValue then
    AddLine(ALines, ACaption, YesNo(AValue.Value));
end;

class function TDescribe.Summary(ALines: TStrings; const ADescription: string): string;
begin
  if ADescription <> '' then
  begin
    ALines.Add('');
    ALines.Add(ADescription);
  end;
  // Descriptions come with the line breaks of whoever wrote the server
  Result := AdjustLineBreaks(ALines.Text, tlbsCRLF).TrimRight;
end;

class function TDescribe.Tool(ATool: TMCPTool): string;
var
  LLines: TStringList;
  LApp: string;
begin
  LLines := TStringList.Create;
  try
    AddLine(LLines, 'Name', ATool.Name);
    AddLine(LLines, 'Title', ATool.Title.GetValueOrDefault(''));

    if Assigned(ATool.Annotations) then
    begin
      AddHint(LLines, 'Read only', ATool.Annotations.ReadOnlyHint);
      AddHint(LLines, 'Destructive', ATool.Annotations.DestructiveHint);
      AddHint(LLines, 'Idempotent', ATool.Annotations.IdempotentHint);
      AddHint(LLines, 'Open world', ATool.Annotations.OpenWorldHint);
    end;

    AddLine(LLines, 'Structured output', YesNo(Assigned(ATool.OutputSchema) and (ATool.OutputSchema.Count > 0)));

    // The MCP App that renders the result, when the tool has one
    if Assigned(ATool.Meta) and ATool.Meta.TryGetValue<string>('ui.resourceUri', LApp) then
      AddLine(LLines, 'App', LApp);

    Result := Summary(LLines, ATool.Description.GetValueOrDefault(''));
  finally
    LLines.Free;
  end;
end;

class function TDescribe.Resource(AResource: TMCPResource): string;
var
  LLines: TStringList;
begin
  LLines := TStringList.Create;
  try
    AddLine(LLines, 'Name', AResource.Name);
    AddLine(LLines, 'Title', AResource.Title.GetValueOrDefault(''));
    AddLine(LLines, 'URI', AResource.Uri);
    AddLine(LLines, 'MIME type', AResource.MimeType.GetValueOrDefault(''));
    if AResource.Size > 0 then
      AddLine(LLines, 'Size', Format('%d bytes', [AResource.Size]));
    Result := Summary(LLines, AResource.Description.GetValueOrDefault(''));
  finally
    LLines.Free;
  end;
end;

class function TDescribe.Template(ATemplate: TMCPResourceTemplate): string;
var
  LLines: TStringList;
begin
  LLines := TStringList.Create;
  try
    AddLine(LLines, 'Name', ATemplate.Name);
    AddLine(LLines, 'Title', ATemplate.Title.GetValueOrDefault(''));
    AddLine(LLines, 'URI template', ATemplate.UriTemplate.GetValueOrDefault(''));
    AddLine(LLines, 'MIME type', ATemplate.MimeType.GetValueOrDefault(''));
    Result := Summary(LLines, ATemplate.Description.GetValueOrDefault(''));
  finally
    LLines.Free;
  end;
end;

class function TDescribe.Prompt(APrompt: TMCPPrompt): string;
var
  LLines: TStringList;
begin
  LLines := TStringList.Create;
  try
    AddLine(LLines, 'Name', APrompt.Name);
    AddLine(LLines, 'Title', APrompt.Title.GetValueOrDefault(''));
    Result := Summary(LLines, APrompt.Description.GetValueOrDefault(''));
  finally
    LLines.Free;
  end;
end;

class function TDescribe.SchemaTypeName(ASchema: TJSONObject): string;
var
  LItems, LValue: TJSONValue;
begin
  Result := SchemaJSONType(ASchema);

  if Result = 'array' then
  begin
    LItems := ASchema.GetValue('items');
    if (LItems is TJSONObject) and (SchemaTypeName(TJSONObject(LItems)) <> '') then
      Result := 'array of ' + SchemaTypeName(TJSONObject(LItems));
  end;

  // A schema need not state a type: name what it uses instead
  LValue := ASchema.GetValue('$ref');
  if (Result = '') and IsJSONString(LValue) then
    Result := LValue.Value;
  if (Result = '') and Assigned(ASchema.GetValue('anyOf')) then
    Result := 'anyOf';
  if (Result = '') and Assigned(ASchema.GetValue('oneOf')) then
    Result := 'oneOf';

  LValue := ASchema.GetValue('enum');
  if LValue is TJSONArray then
    Result := Trim(Result + ' enum');
end;

class function TDescribe.ToolParameters(ATool: TMCPTool): TArray<TToolParameter>;
var
  LProperties, LRequired, LEntry: TJSONValue;
  LPair: TJSONPair;
  LParameter: TToolParameter;
begin
  Result := [];
  if not Assigned(ATool.InputSchema) then
    Exit;

  LProperties := ATool.InputSchema.GetValue('properties');
  if not (LProperties is TJSONObject) then
    Exit;
  LRequired := ATool.InputSchema.GetValue('required');

  for LPair in TJSONObject(LProperties) do
  begin
    LParameter := Default(TToolParameter);
    LParameter.Name := LPair.JsonString.Value;

    // "true" is a valid schema too: anything goes, and there is nothing to describe
    if LPair.JsonValue is TJSONObject then
    begin
      LParameter.TypeName := SchemaTypeName(TJSONObject(LPair.JsonValue));
      LEntry := TJSONObject(LPair.JsonValue).GetValue('description');
      if IsJSONString(LEntry) then
        LParameter.Description := LEntry.Value;
    end;

    if LRequired is TJSONArray then
      for LEntry in TJSONArray(LRequired) do
        if LEntry.Value = LParameter.Name then
          LParameter.Required := True;

    Result := Result + [LParameter];
  end;
end;

class function TDescribe.Definition(AItem: TObject): string;
var
  LJSON: TJSONValue;
begin
  LJSON := TNeon.ObjectToJSON(AItem, MCPNeonConfig);
  try
    Result := AdjustLineBreaks(LJSON.Format(2), tlbsCRLF);
  finally
    LJSON.Free;
  end;
end;

class function TDescribe.MemberNames(AObject: TJSONObject): string;
var
  LPair: TJSONPair;
begin
  Result := '';
  if not Assigned(AObject) then
    Exit;

  for LPair in AObject do
  begin
    if Result <> '' then
      Result := Result + ', ';
    Result := Result + LPair.JsonString.Value;
  end;
end;

end.
