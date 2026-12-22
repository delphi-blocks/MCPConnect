unit MCPExplorer.ToolCall;

{
  The two ends of a tool call as text: the JSON the arguments are typed in, and what came back.
  No state, no VCL.
}

interface

uses
  System.SysUtils, System.Classes, System.JSON, System.Generics.Collections,

  MCPConnect.MCP.Types.Tool,
  MCPConnect.MCP.Types.Tools;

type
  TToolCall = class
  private const
    /// <summary>
    ///   How deep a sample goes: a schema may refer to itself.
    /// </summary>
    MAX_DEPTH = 8;
  private
    class function Resolve(ASchema: TJSONValue; ARoot: TJSONObject): TJSONObject; static;
    class function IsRequired(ASchema: TJSONObject; const AName: string): Boolean; static;
    class function SampleObject(ASchema, ARoot: TJSONObject; ADepth: Integer): TJSONObject; static;
    class function SampleValue(ASchema: TJSONValue; ARoot: TJSONObject; ADepth: Integer): TJSONValue; static;
    class function Pretty(AValue: TJSONValue): string; static;
    class procedure AddSection(ALines: TStrings; const ATitle, AText: string); static;
    class procedure AddBinary(ALines: TStrings; const ATitle, AMimeType, ABase64: string); static;
  public
    /// <summary>
    ///   Arguments to start from: the required parameters, and the optional ones that have a
    ///   default, each with a value of the right type.
    /// </summary>
    class function Template(ATool: TMCPTool): string; static;

    /// <summary>
    ///   The parameters Template leaves out, as "name (type)", comma separated.
    /// </summary>
    class function LeftOut(ATool: TMCPTool): string; static;

    /// <summary>
    ///   The arguments in AText; blank stands for none. The caller owns the object.
    /// </summary>
    /// <exception cref="EJSONException">
    ///   AText is not JSON, or not an object. The message says where.
    /// </exception>
    class function Parse(const AText: string): TJSONObject; static;

    /// <summary>
    ///   What the tool answered: each content under a title of its own, then the structured content.
    /// </summary>
    class function Describe(AResult: TCallToolResult): string; static;

    /// <summary>
    ///   Why a call failed, with the data the server sent along.
    /// </summary>
    class function DescribeError(AError: Exception): string; static;

    /// <summary>
    ///   True when the tool ran and reported a failure, which is a result and not an exception.
    /// </summary>
    class function IsFailure(AResult: TCallToolResult): Boolean; static;
  end;

implementation

uses
  Neon.Core.Nullables,

  JRPC.Core,

  MCPConnect.Client,
  MCPConnect.MCP.Types.Base,

  MCPExplorer.Describe;

{ TToolCall }

class function TToolCall.Pretty(AValue: TJSONValue): string;
begin
  if (AValue is TJSONObject) or (AValue is TJSONArray) then
    Result := AValue.Format(2)
  else
    Result := AValue.ToJSON;
end;

class function TToolCall.Resolve(ASchema: TJSONValue; ARoot: TJSONObject): TJSONObject;
var
  LRef, LTarget: TJSONValue;
  LStep: string;
  LCount: Integer;
begin
  // Only what is inside the schema itself ("#/$defs/Task"): nothing is fetched. The count is for a
  // reference that leads back to itself.
  for LCount := 1 to MAX_DEPTH do
  begin
    if not (ASchema is TJSONObject) then
      Exit(nil);

    LRef := TJSONObject(ASchema).GetValue('$ref');
    if not IsJSONString(LRef) then
      Exit(TJSONObject(ASchema));
    if not LRef.Value.StartsWith('#') then
      Exit(nil);

    LTarget := ARoot;
    for LStep in LRef.Value.Substring(1).Split(['/'], TStringSplitOptions.ExcludeEmpty) do
    begin
      if not (LTarget is TJSONObject) then
        Exit(nil);
      // The escapes of a JSON pointer
      LTarget := TJSONObject(LTarget).Values[LStep.Replace('~1', '/').Replace('~0', '~')];
    end;
    ASchema := LTarget;
  end;
  Result := nil;
end;

class function TToolCall.IsRequired(ASchema: TJSONObject; const AName: string): Boolean;
var
  LRequired, LName: TJSONValue;
begin
  LRequired := ASchema.GetValue('required');
  if LRequired is TJSONArray then
    for LName in TJSONArray(LRequired) do
      if LName.Value = AName then
        Exit(True);
  Result := False;
end;

class function TToolCall.SampleObject(ASchema, ARoot: TJSONObject; ADepth: Integer): TJSONObject;
var
  LProperties: TJSONValue;
  LPair: TJSONPair;
  LSchema: TJSONObject;
begin
  Result := TJSONObject.Create;
  if not Assigned(ASchema) then
    Exit;

  LProperties := ASchema.GetValue('properties');
  if not (LProperties is TJSONObject) then
    Exit;

  for LPair in TJSONObject(LProperties) do
  begin
    LSchema := Resolve(LPair.JsonValue, ARoot);
    if IsRequired(ASchema, LPair.JsonString.Value) or
      (Assigned(LSchema) and Assigned(LSchema.GetValue('default'))) then
      Result.AddPair(LPair.JsonString.Value, SampleValue(LPair.JsonValue, ARoot, ADepth + 1));
  end;
end;

class function TToolCall.SampleValue(ASchema: TJSONValue; ARoot: TJSONObject; ADepth: Integer): TJSONValue;
const
  // The first one present wins
  GIVEN: array[0..1] of string = ('default', 'const');
  LISTS: array[0..1] of string = ('enum', 'examples');
  CHOICES: array[0..2] of string = ('anyOf', 'oneOf', 'allOf');
var
  LSchema: TJSONObject;
  LKeyword, LType: string;
  LValue, LChoice: TJSONValue;
begin
  LSchema := Resolve(ASchema, ARoot);
  if not Assigned(LSchema) or (ADepth > MAX_DEPTH) then
    Exit(TJSONNull.Create);

  for LKeyword in GIVEN do
  begin
    LValue := LSchema.GetValue(LKeyword);
    if Assigned(LValue) then
      Exit(LValue.Clone as TJSONValue);
  end;
  for LKeyword in LISTS do
  begin
    LValue := LSchema.GetValue(LKeyword);
    if (LValue is TJSONArray) and (TJSONArray(LValue).Count > 0) then
      Exit(TJSONArray(LValue).Items[0].Clone as TJSONValue);
  end;

  LType := SchemaJSONType(LSchema);
  if LType = 'string' then
    Exit(TJSONString.Create(''));
  if LType = 'boolean' then
    Exit(TJSONBool.Create(False));
  if LType = 'array' then
    Exit(TJSONArray.Create);
  if (LType = 'integer') or (LType = 'number') then
  begin
    LValue := LSchema.GetValue('minimum');
    if LValue is TJSONNumber then
      Exit(LValue.Clone as TJSONValue);
    Exit(TJSONNumber.Create(0));
  end;
  if (LType = 'object') or Assigned(LSchema.GetValue('properties')) then
    Exit(SampleObject(LSchema, ARoot, ADepth));

  // The first choice that is more than "or null"
  for LKeyword in CHOICES do
  begin
    LValue := LSchema.GetValue(LKeyword);
    if LValue is TJSONArray then
      for LChoice in TJSONArray(LValue) do
      begin
        Result := SampleValue(LChoice, ARoot, ADepth + 1);
        if not (Result is TJSONNull) then
          Exit;
        Result.Free;
      end;
  end;

  Result := TJSONNull.Create;
end;

class function TToolCall.Template(ATool: TMCPTool): string;
var
  LSample: TJSONObject;
begin
  LSample := SampleObject(ATool.InputSchema, ATool.InputSchema, 0);
  try
    if LSample.Count = 0 then
      Result := '{}'
    else
      Result := AdjustLineBreaks(LSample.Format(2), tlbsCRLF);
  finally
    LSample.Free;
  end;
end;

class function TToolCall.LeftOut(ATool: TMCPTool): string;
var
  LSample: TJSONObject;
  LParameter: TToolParameter;
begin
  Result := '';
  LSample := SampleObject(ATool.InputSchema, ATool.InputSchema, 0);
  try
    for LParameter in TDescribe.ToolParameters(ATool) do
    begin
      if Assigned(LSample.Values[LParameter.Name]) then
        Continue;

      if Result <> '' then
        Result := Result + ', ';
      Result := Result + LParameter.Name;
      if LParameter.TypeName <> '' then
        Result := Result + ' (' + LParameter.TypeName + ')';
    end;
  finally
    LSample.Free;
  end;
end;

class function TToolCall.Parse(const AText: string): TJSONObject;
var
  LValue: TJSONValue;
begin
  if AText.Trim = '' then
    Exit(TJSONObject.Create);

  LValue := TJSONObject.ParseJSONValue(AText, True, True);
  if not (LValue is TJSONObject) then
  begin
    LValue.Free;
    raise EJSONException.Create('The arguments have to be a JSON object: { "name": value, ... }');
  end;
  Result := TJSONObject(LValue);
end;

class function TToolCall.IsFailure(AResult: TCallToolResult): Boolean;
begin
  Result := AResult.IsError.GetValueOrDefault(False);
end;

class procedure TToolCall.AddSection(ALines: TStrings; const ATitle, AText: string);
begin
  if ALines.Count > 0 then
    ALines.Add('');
  ALines.Add('--- ' + ATitle + ' ---');
  if AText <> '' then
    ALines.Add(AText);
end;

class procedure TToolCall.AddBinary(ALines: TStrings; const ATitle, AMimeType, ABase64: string);
begin
  AddSection(ALines, ATitle, Format('%s, about %d bytes', [AMimeType, Int64(Length(ABase64)) * 3 div 4]));
end;

class function TToolCall.Describe(AResult: TCallToolResult): string;
var
  LLines: TStringList;
  LContent: TToolContent;
  LText: TTextResourceContents;
  LBlob: TBlobResourceContents;
begin
  LLines := TStringList.Create;
  try
    for LContent in AResult.Content do
      if LContent is TTextContent then
        AddSection(LLines, 'text', TTextContent(LContent).Text)
      else if LContent is TImageContent then
        AddBinary(LLines, 'image', TImageContent(LContent).MimeType, TImageContent(LContent).Data)
      else if LContent is TAudioContent then
        AddBinary(LLines, 'audio', TAudioContent(LContent).MimeType, TAudioContent(LContent).Data)
      else if LContent is TResourceLink then
        AddSection(LLines, 'resource link', TResourceLink(LContent).Uri)
      else if LContent is TEmbeddedResourceText then
      begin
        LText := TEmbeddedResourceText(LContent).Resource;
        AddSection(LLines, 'resource ' + LText.Uri, LText.Text);
      end
      else if LContent is TEmbeddedResourceBlob then
      begin
        LBlob := TEmbeddedResourceBlob(LContent).Resource;
        AddBinary(LLines, 'resource ' + LBlob.Uri, LBlob.MimeType.GetValueOrDefault('unknown type'), LBlob.Blob);
      end
      else
        AddSection(LLines, LContent.&Type, '');

    if Assigned(AResult.StructuredContent) then
      AddSection(LLines, 'structuredContent', Pretty(AResult.StructuredContent));

    if LLines.Count = 0 then
      LLines.Add('(the result is empty)');
    Result := AdjustLineBreaks(LLines.Text, tlbsCRLF).TrimRight;
  finally
    LLines.Free;
  end;
end;

class function TToolCall.DescribeError(AError: Exception): string;
var
  LRemote: EJRPCRemoteError;
begin
  if AError is EMCPClientInputRequiredError then
    Result := 'The tool asks for input before it answers, which the explorer cannot give:' + sLineBreak +
      Pretty(EMCPClientInputRequiredError(AError).Payload)
  else if AError is EJRPCRemoteError then
  begin
    LRemote := EJRPCRemoteError(AError);
    Result := Format('JSON-RPC error %d: %s', [LRemote.Code, LRemote.Message]);
    if Assigned(LRemote.ErrorData) then
      Result := Result + sLineBreak + Pretty(LRemote.ErrorData);
  end
  else
    Result := AError.Message;

  Result := AdjustLineBreaks(Result, tlbsCRLF);
end;

end.
