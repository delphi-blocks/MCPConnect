unit MCPExplorer.UriTemplate;

{
  Expands the URI template of a resource (RFC 6570), which TMCPClient leaves to its caller:
  resources/read takes the URI, not the template. No state, no VCL.
}

interface

uses
  System.SysUtils, System.Classes;

type
  TUriTemplate = class
  private
    class function Encode(const AText: string; AReserved: Boolean): string; static;
    class function ExpandExpression(const AExpression: string; AValues: TStrings): string; static;
  public
    /// <summary>
    ///   The placeholders of ATemplate, each once, in the order they appear.
    /// </summary>
    class function Names(const ATemplate: string): TArray<string>; static;

    /// <summary>
    ///   ATemplate with its placeholders replaced by AValues, which are Name=Value. A placeholder that
    ///   is missing or blank is undefined: it leaves nothing behind.
    /// </summary>
    class function Expand(const ATemplate: string; AValues: TStrings): string; static;
  end;

implementation

const
  OPERATORS = '+#./;?&';

/// <summary>
///   The name in "name", "name*" or "name:3", and in AMaxLength the 3 (0 when there is none).
/// </summary>
function VariableName(const AVariable: string; out AMaxLength: Integer): string;
var
  LColon: Integer;
begin
  AMaxLength := 0;
  Result := AVariable.Trim.TrimRight(['*']);
  LColon := Result.IndexOf(':');
  if LColon >= 0 then
  begin
    AMaxLength := StrToIntDef(Result.Substring(LColon + 1), 0);
    Result := Result.Substring(0, LColon);
  end;
end;

/// <summary>
///   The variables of an expression, without its operator.
/// </summary>
function Variables(const AExpression: string): TArray<string>;
begin
  Result := AExpression.TrimLeft(OPERATORS.ToCharArray).Split([',']);
end;

/// <summary>
///   Finds the next {expression} from AFrom on. ALiteral is the text before it, or the rest of the
///   template when there is no other.
/// </summary>
function NextExpression(const ATemplate: string; var AFrom: Integer; out ALiteral, AExpression: string): Boolean;
var
  LOpen, LClose: Integer;
begin
  LClose := -1;
  LOpen := ATemplate.IndexOf('{', AFrom);
  if LOpen >= 0 then
    LClose := ATemplate.IndexOf('}', LOpen);

  Result := LClose >= 0;
  if not Result then
  begin
    ALiteral := ATemplate.Substring(AFrom);
    AExpression := '';
    Exit;
  end;

  ALiteral := ATemplate.Substring(AFrom, LOpen - AFrom);
  AExpression := ATemplate.Substring(LOpen + 1, LClose - LOpen - 1);
  AFrom := LClose + 1;
end;

{ TUriTemplate }

class function TUriTemplate.Names(const ATemplate: string): TArray<string>;
var
  LFrom, LMaxLength: Integer;
  LLiteral, LExpression, LVariable, LName: string;
  LNames: TStringList;
begin
  LNames := TStringList.Create;
  try
    LNames.CaseSensitive := True;
    LFrom := 0;
    while NextExpression(ATemplate, LFrom, LLiteral, LExpression) do
      for LVariable in Variables(LExpression) do
      begin
        LName := VariableName(LVariable, LMaxLength);
        if (LName <> '') and (LNames.IndexOf(LName) < 0) then
          LNames.Add(LName);
      end;
    Result := LNames.ToStringArray;
  finally
    LNames.Free;
  end;
end;

class function TUriTemplate.Expand(const ATemplate: string; AValues: TStrings): string;
var
  LFrom: Integer;
  LLiteral, LExpression: string;
begin
  Result := '';
  LFrom := 0;
  while NextExpression(ATemplate, LFrom, LLiteral, LExpression) do
    Result := Result + LLiteral + ExpandExpression(LExpression, AValues);
  Result := Result + LLiteral;
end;

class function TUriTemplate.ExpandExpression(const AExpression: string; AValues: TStrings): string;
var
  LOperator: Char;
  LFirst, LSeparator, LVariable, LName, LValue: string;
  LMaxLength: Integer;
begin
  Result := '';

  LOperator := #0;
  if (AExpression <> '') and (OPERATORS.IndexOf(AExpression.Chars[0]) >= 0) then
    LOperator := AExpression.Chars[0];

  // What goes before the first value and between the others
  case LOperator of
    '#':
      begin
        LFirst := '#';
        LSeparator := ',';
      end;
    '.', '/', ';', '&':
      begin
        LFirst := LOperator;
        LSeparator := LOperator;
      end;
    '?':
      begin
        LFirst := '?';
        LSeparator := '&';
      end;
  else
    LFirst := '';
    LSeparator := ',';
  end;

  for LVariable in Variables(AExpression) do
  begin
    LName := VariableName(LVariable, LMaxLength);
    LValue := AValues.Values[LName];
    if LValue = '' then
      Continue;

    if LMaxLength > 0 then
      LValue := LValue.Substring(0, LMaxLength);
    LValue := Encode(LValue, CharInSet(LOperator, ['+', '#']));
    if CharInSet(LOperator, [';', '?', '&']) then
      LValue := LName + '=' + LValue;

    if Result = '' then
      Result := LFirst + LValue
    else
      Result := Result + LSeparator + LValue;
  end;
end;

class function TUriTemplate.Encode(const AText: string; AReserved: Boolean): string;
const
  UNRESERVED = ['A'..'Z', 'a'..'z', '0'..'9', '-', '.', '_', '~'];
  RESERVED = [':', '/', '?', '#', '[', ']', '@', '!', '$', '&', #39, '(', ')', '*', '+', ',', ';', '='];
var
  LByte: Byte;
  LChar: AnsiChar;
begin
  Result := '';
  for LByte in TEncoding.UTF8.GetBytes(AText) do
  begin
    LChar := AnsiChar(LByte);
    if (LChar in UNRESERVED) or (AReserved and (LChar in RESERVED)) then
      Result := Result + Char(LByte)
    else
      Result := Result + '%' + IntToHex(LByte, 2);
  end;
end;

end.
