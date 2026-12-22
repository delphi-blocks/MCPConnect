unit MCPExplorer.ResultCheck;

{
  Whether a tool answered what it said it would: its structuredContent against its outputSchema.
  The validator is the one of Neon. No state, no VCL.
}

interface

{$SCOPEDENUMS ON}

uses
  MCPConnect.MCP.Types.Tool,
  MCPConnect.MCP.Types.Tools;

type
  TResultCheckState = (
    /// <summary>
    ///   Nothing to compare: the tool has no outputSchema, or reported a failure.
    /// </summary>
    None,

    Matches,

    /// <summary>
    ///   There is no structuredContent, or it is not what the schema says.
    /// </summary>
    Differs,

    /// <summary>
    ///   The schema is broken, or uses something the validator does not know.
    /// </summary>
    NotChecked);

  TResultCheck = record
  private const
    /// <summary>
    ///   Problems shown: a long list may have the same one in every row.
    /// </summary>
    MAX_PROBLEMS = 50;
  public
    State: TResultCheckState;

    /// <summary>
    ///   What to show under a title, one problem in each line; empty for None.
    /// </summary>
    Text: string;

    class function Run(ATool: TMCPTool; AResult: TCallToolResult): TResultCheck; static;
  end;

implementation

uses
  System.SysUtils, System.Classes, System.JSON, System.Math,

  Neon.Core.Persistence.JSON.Schema,

  MCPExplorer.ToolCall;

{ TResultCheck }

class function TResultCheck.Run(ATool: TMCPTool; AResult: TCallToolResult): TResultCheck;
var
  LValidator: TJSONSchemaValidator;
  LErrors: TArray<TJSONValidationError>;
  LLines: TStringList;
  LPath: string;
  LIndex: Integer;
begin
  Result := Default(TResultCheck);
  // A failure is told in the content, for the model: it need not have the shape of a success
  if not Assigned(ATool.OutputSchema) or (ATool.OutputSchema.Count = 0) or TToolCall.IsFailure(AResult) then
    Exit;

  if not Assigned(AResult.StructuredContent) then
  begin
    Result.State := TResultCheckState.Differs;
    Result.Text := 'The tool has an outputSchema, but the result has no structuredContent';
    Exit;
  end;

  try
    LValidator := TJSONSchemaValidator.Create(ATool.OutputSchema);
    try
      LErrors := LValidator.Validate(AResult.StructuredContent).Errors;
    finally
      LValidator.Free;
    end;
  except
    // The schema is the server's: whatever is wrong with it is worth showing, not an error of ours
    on E: Exception do
    begin
      Result.State := TResultCheckState.NotChecked;
      Result.Text := 'Not checked. ' + E.Message;
      Exit;
    end;
  end;

  if Length(LErrors) = 0 then
  begin
    Result.State := TResultCheckState.Matches;
    Result.Text := 'The structuredContent matches';
    Exit;
  end;

  Result.State := TResultCheckState.Differs;
  LLines := TStringList.Create;
  try
    LLines.Add(Format('Problems in the structuredContent: %d', [Length(LErrors)]));
    for LIndex := 0 to Min(Length(LErrors), MAX_PROBLEMS) - 1 do
    begin
      // An empty JSON pointer is the whole value
      LPath := LErrors[LIndex].Path;
      if LPath = '' then
        LPath := '(root)';
      LLines.Add(Format('%s: %s [%s]', [LPath, LErrors[LIndex].Message, LErrors[LIndex].Keyword]));
    end;
    if Length(LErrors) > MAX_PROBLEMS then
      LLines.Add(Format('(%d more)', [Length(LErrors) - MAX_PROBLEMS]));
    Result.Text := LLines.Text.TrimRight;
  finally
    LLines.Free;
  end;
end;

end.
