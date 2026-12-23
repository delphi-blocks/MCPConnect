unit MCPExplorer.ResultCheck;

{
  The outcome of TMCPResultCheck, the check of a result against the outputSchema, as text. No state, no VCL.
}

interface

{$SCOPEDENUMS ON}

uses
  MCPConnect.Client.ResultCheck;

type
  TResultCheckText = class
  private const
    /// <summary>
    ///   Problems shown: a long list may have the same one in every row.
    /// </summary>
    MAX_PROBLEMS = 50;
  private
    class function DescribeErrors(const ACheck: TMCPResultCheck): string; static;
  public
    /// <summary>
    ///   What to show under a title, one problem in each line; empty when there was nothing to compare.
    /// </summary>
    class function Describe(const ACheck: TMCPResultCheck): string; static;
  end;

implementation

uses
  System.SysUtils, System.Classes, System.Math;

{ TResultCheckText }

class function TResultCheckText.Describe(const ACheck: TMCPResultCheck): string;
begin
  case ACheck.State of
    TMCPResultCheckState.Matches: Result := 'The structuredContent matches';
    TMCPResultCheckState.Differs: Result := DescribeErrors(ACheck);
    TMCPResultCheckState.NotChecked: Result := 'Not checked. ' + ACheck.Reason;
  else
    Result := '';
  end;
end;

class function TResultCheckText.DescribeErrors(const ACheck: TMCPResultCheck): string;
var
  LLines: TStringList;
  LPath: string;
  LIndex: Integer;
begin
  // No keyword: there is no structuredContent, and the message says it all
  if (Length(ACheck.Errors) = 1) and (ACheck.Errors[0].Keyword = '') then
    Exit(ACheck.Errors[0].Message);

  LLines := TStringList.Create;
  try
    LLines.Add(Format('Problems in the structuredContent: %d', [Length(ACheck.Errors)]));
    for LIndex := 0 to Min(Length(ACheck.Errors), MAX_PROBLEMS) - 1 do
    begin
      // An empty JSON pointer is the whole value
      LPath := ACheck.Errors[LIndex].Path;
      if LPath = '' then
        LPath := '(root)';
      LLines.Add(Format('%s: %s [%s]', [LPath, ACheck.Errors[LIndex].Message, ACheck.Errors[LIndex].Keyword]));
    end;
    if Length(ACheck.Errors) > MAX_PROBLEMS then
      LLines.Add(Format('(%d more)', [Length(ACheck.Errors) - MAX_PROBLEMS]));
    Result := LLines.Text.TrimRight;
  finally
    LLines.Free;
  end;
end;

end.
