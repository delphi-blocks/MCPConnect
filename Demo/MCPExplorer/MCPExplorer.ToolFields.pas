unit MCPExplorer.ToolFields;

{
  What a form needs to know about the parameters of a tool: how each is edited, and how its value
  goes from JSON to text and back. No state, no VCL.
}

interface

{$SCOPEDENUMS ON}

uses
  System.SysUtils, System.Classes, System.JSON, System.Generics.Collections,

  MCPConnect.MCP.Types.Tool;

type
  TFieldKind = (
    /// <summary>
    ///   A string, typed as it is.
    /// </summary>
    Text,

    /// <summary>
    ///   A number without decimals.
    /// </summary>
    Integer,

    /// <summary>
    ///   Any number.
    /// </summary>
    Number,

    /// <summary>
    ///   One of a list: an enum or a boolean.
    /// </summary>
    Choice,

    /// <summary>
    ///   Everything else, typed as JSON: an object, an array, a schema with no single type.
    /// </summary>
    JSON);

  /// <summary>
  ///   One of the values of a Choice.
  /// </summary>
  TFieldChoice = record
    Caption: string;
    JSON: string;
  end;

  /// <summary>
  ///   A parameter of a tool. It keeps nothing of the schema, so it may outlive the tool.
  /// </summary>
  TToolField = record
    Name: string;
    TypeName: string;
    Description: string;
    Required: Boolean;
    Kind: TFieldKind;
    Choices: TArray<TFieldChoice>;
  end;

  TToolFields = class
  private
    class function Unwrap(ASchema: TJSONValue; ARoot: TJSONObject): TJSONObject; static;
    class procedure ReadKind(ASchema: TJSONObject; var AField: TToolField); static;
  public
    /// <summary>
    ///   The parameters of ATool, in the order its schema declares them.
    /// </summary>
    class function Read(ATool: TMCPTool): TArray<TToolField>; static;

    /// <summary>
    ///   AValue as it is edited; nil, a parameter left out, is blank.
    /// </summary>
    class function ToText(const AField: TToolField; AValue: TJSONValue): string; static;

    /// <summary>
    ///   The value AText stands for, owned by the caller; nil when the parameter is left out. That is
    ///   what blank means, except for a required string, where it is an empty one.
    /// </summary>
    /// <exception cref="EConvertError">
    ///   AText is not a value of the field's type.
    /// </exception>
    class function FromText(const AField: TToolField; const AText: string): TJSONValue; static;

    /// <summary>
    ///   The position of AValue among the choices, -1 when it is not one of them.
    /// </summary>
    class function ChoiceOf(const AField: TToolField; AValue: TJSONValue): Integer; static;
  end;

implementation

uses
  System.RegularExpressions,

  MCPConnect.MCP.Types.Base,

  MCPExplorer.Content,
  MCPExplorer.Describe,
  MCPExplorer.ToolCall;

{ TToolFields }

class function TToolFields.Unwrap(ASchema: TJSONValue; ARoot: TJSONObject): TJSONObject;
var
  LKeyword: string;
  LChoices, LChoice: TJSONValue;
  LSchema, LOnly: TJSONObject;
begin
  Result := TToolCall.Resolve(ASchema, ARoot);
  if not Assigned(Result) or (SchemaJSONType(Result) <> '') then
    Exit;

  // "This or null" is this: leaving the parameter out is the null
  for LKeyword in TArray<string>.Create('anyOf', 'oneOf') do
  begin
    LChoices := Result.GetValue(LKeyword);
    if not (LChoices is TJSONArray) then
      Continue;

    LOnly := nil;
    for LChoice in TJSONArray(LChoices) do
    begin
      LSchema := TToolCall.Resolve(LChoice, ARoot);
      if Assigned(LSchema) and IsJSONString(LSchema.GetValue('type')) and (LSchema.GetValue('type').Value = 'null') then
        Continue;
      if Assigned(LOnly) or not Assigned(LSchema) then
        Exit;
      LOnly := LSchema;
    end;
    if Assigned(LOnly) then
      Exit(LOnly);
  end;
end;

class procedure TToolFields.ReadKind(ASchema: TJSONObject; var AField: TToolField);
var
  LEnum, LValue: TJSONValue;
  LChoice: TFieldChoice;
  LType, LName: string;
begin
  AField.Kind := TFieldKind.JSON;
  if not Assigned(ASchema) then
    Exit;

  LEnum := ASchema.GetValue('enum');
  if LEnum is TJSONArray then
  begin
    AField.Kind := TFieldKind.Choice;
    for LValue in TJSONArray(LEnum) do
    begin
      LChoice.JSON := LValue.ToJSON;
      LChoice.Caption := LChoice.JSON;
      if IsJSONString(LValue) then
        LChoice.Caption := LValue.Value;
      AField.Choices := AField.Choices + [LChoice];
    end;
    Exit;
  end;

  LType := SchemaJSONType(ASchema);
  if LType = 'string' then
    AField.Kind := TFieldKind.Text
  else if LType = 'integer' then
    AField.Kind := TFieldKind.Integer
  else if LType = 'number' then
    AField.Kind := TFieldKind.Number
  else if LType = 'boolean' then
  begin
    AField.Kind := TFieldKind.Choice;
    for LName in TArray<string>.Create('true', 'false') do
    begin
      LChoice.JSON := LName;
      LChoice.Caption := LName;
      AField.Choices := AField.Choices + [LChoice];
    end;
  end;
end;

class function TToolFields.Read(ATool: TMCPTool): TArray<TToolField>;
var
  LParameter: TToolParameter;
  LField: TToolField;
  LProperties: TJSONObject;
  LSchema: TJSONObject;
begin
  Result := [];
  for LParameter in TDescribe.ToolParameters(ATool) do
  begin
    // There is one, so the schema has its properties
    LProperties := ATool.InputSchema.GetValue('properties') as TJSONObject;
    LSchema := Unwrap(LProperties.GetValue(LParameter.Name), ATool.InputSchema);

    LField := Default(TToolField);
    LField.Name := LParameter.Name;
    LField.TypeName := LParameter.TypeName;
    LField.Description := LParameter.Description;
    LField.Required := LParameter.Required;
    // Behind a reference or a choice: the type and, if there is no other, the description
    if (SchemaJSONType(LSchema) <> '') and (LSchema <> LProperties.GetValue(LParameter.Name)) then
      LField.TypeName := SchemaJSONType(LSchema);
    if (LField.Description = '') and Assigned(LSchema) and IsJSONString(LSchema.GetValue('description')) then
      LField.Description := LSchema.GetValue('description').Value;

    ReadKind(LSchema, LField);
    Result := Result + [LField];
  end;
end;

class function TToolFields.ChoiceOf(const AField: TToolField; AValue: TJSONValue): Integer;
begin
  if Assigned(AValue) then
    for Result := 0 to High(AField.Choices) do
      if AField.Choices[Result].JSON = AValue.ToJSON then
        Exit;
  Result := -1;
end;

class function TToolFields.ToText(const AField: TToolField; AValue: TJSONValue): string;
begin
  if not Assigned(AValue) then
    Result := ''
  else if (AField.Kind = TFieldKind.Text) and IsJSONString(AValue) then
    Result := AdjustLineBreaks(AValue.Value, tlbsCRLF)
  else
    Result := AdjustLineBreaks(TContentText.Pretty(AValue), tlbsCRLF);
end;

class function TToolFields.FromText(const AField: TToolField; const AText: string): TJSONValue;
const
  WHOLE = '^-?(0|[1-9][0-9]*)$';
  DECIMAL = '^-?(0|[1-9][0-9]*)(\.[0-9]+)?([eE][+-]?[0-9]+)?$';
begin
  Result := nil;

  if AField.Kind = TFieldKind.Text then
  begin
    if (AText <> '') or AField.Required then
      Result := TJSONString.Create(AdjustLineBreaks(AText, tlbsLF));
    Exit;
  end;

  if AText.Trim = '' then
    Exit;

  case AField.Kind of
    TFieldKind.Integer:
      begin
        if not TRegEx.IsMatch(AText.Trim, WHOLE) then
          raise EConvertError.CreateFmt('"%s" is not an integer', [AText.Trim]);
        Result := TJSONNumber.Create(AText.Trim);
      end;
    TFieldKind.Number:
      begin
        if not TRegEx.IsMatch(AText.Trim, DECIMAL) then
          raise EConvertError.CreateFmt('"%s" is not a number (the decimal separator is a point)', [AText.Trim]);
        Result := TJSONNumber.Create(AText.Trim);
      end;
  else
    try
      Result := TJSONObject.ParseJSONValue(AText, True, True);
    except
      on E: EJSONException do
        raise EConvertError.Create(E.Message);
    end;
  end;
end;

end.
