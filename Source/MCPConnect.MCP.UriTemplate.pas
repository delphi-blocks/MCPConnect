{******************************************************************************}
{                                                                              }
{  Delphi MCP Connect Library                                                  }
{                                                                              }
{  Copyright (c) Paolo Rossi <dev@paolorossi.net>                              }
{                Luca Minuti <code@lucaminuti.it>                              }
{                                                                              }
{  All rights reserved.                                                        }
{                                                                              }
{  https://github.com/delphi-blocks/MCPConnect                                 }
{                                                                              }
{  Licensed under the MIT license                                              }
{                                                                              }
{******************************************************************************}
unit MCPConnect.MCP.UriTemplate;

interface

{$I MCPConnect.inc}
{$SCOPEDENUMS ON}

uses
  System.SysUtils, System.Classes, System.Generics.Collections;

type
  /// <summary>
  ///   The URI template of a resource (RFC 6570), in both directions. A client expands it, since
  ///   TMCPClient.ListResourceTemplates returns templates while TMCPClient.ReadResource takes a URI; a server matches it, to
  ///   know which of its templates a URI comes from and with which values.
  /// </summary>
  /// <remarks>
  ///   All the operators and the ":n" prefix. The values are strings: there are no lists or maps, so the "*" modifier is
  ///   accepted and changes nothing.
  ///
  ///   An expression that is not valid stays in the result as it is written, as the RFC suggests, and so does a brace with
  ///   no other half. Names are taken more loosely than the RFC does, since servers write "{user-id}".
  ///
  ///   The text outside the expressions is copied as it is. The RFC would percent-encode what a URI does not allow there,
  ///   such as an accented letter, but servers compare that text with the one of their template.
  /// </remarks>
  TMCPUriTemplate = class
  private type
    TVariable = record
      Name: string;

      /// <summary>
      ///   How many characters of the value are used, 0 for all.
      /// </summary>
      MaxLength: Integer;
    end;

    TExpression = record
      /// <summary>
      ///   #0 when there is none.
      /// </summary>
      Operator: Char;

      Variables: TArray<TVariable>;
    end;
  private const
    /// <summary>
    ///   The operators of the expressions that write "name=value".
    /// </summary>
    NAMED_OPERATORS = '?&;';
  private
    class function NextExpression(const ATemplate: string; var AFrom: Integer; out ALiteral, AText: string): Boolean; static;
    class function TryParse(const AText: string; out AExpression: TExpression): Boolean; static;
    class function TryParseVariable(const AText: string; out AVariable: TVariable): Boolean; static;
    class procedure GetDelimiters(AOperator: Char; out AFirst, ASeparator: string); static;
    class function ExpandExpression(const AExpression: TExpression; AValues: TDictionary<string, string>): string; static;
    class function LiteralPattern(const AText: string): string; static;
    class function ExpressionPattern(const AExpression: TExpression; const AEndOfValue: string): string; static;
    class function Prefix(const AText: string; ALength: Integer): string; static;
    class function Encode(const AText: string; AReserved: Boolean): string; static;
    class function Decode(const AText: string; APlusIsSpace: Boolean): string; static;
  public
    /// <summary>
    ///   The names of the variables of ATemplate, each once, in the order they appear. They are case sensitive.
    /// </summary>
    class function Names(const ATemplate: string): TArray<string>; static;

    /// <summary>
    ///   ATemplate with its expressions replaced by AValues, which stay the caller's.
    /// </summary>
    /// <remarks>
    ///   A variable that is not in AValues is undefined and leaves nothing behind. One that is there with an empty value
    ///   is not the same: "{?q}" gives "?q=" for it. A nil AValues defines none.
    /// </remarks>
    class function Expand(const ATemplate: string; AValues: TDictionary<string, string>): string; static;

    /// <summary>
    ///   Whether AUri comes from ATemplate. If it does, AValues, which stays the caller's, holds the values it was made with
    ///   and nothing else; a nil one only asks.
    /// </summary>
    /// <remarks>
    ///   The value of a variable ends at a slash, except for "{+name}" and "{#name}". The parameters of "{?a,b}", "{&amp;a,b}"
    ///   and "{;a,b}" may come in any order and each may be missing: it is then missing from AValues too. All the other
    ///   variables have to be there, and not empty. A parameter the template does not have makes the URI another one.
    ///
    ///   The names are case sensitive, the text outside the expressions is not. The values are decoded, and a "+" is a space
    ///   except in "{+name}" and "{#name}"; what cannot be decoded stays as it is written. A URI does not say more than what is
    ///   in it: "{name:3}" gives the three characters, and when a template has the same variable twice the last one counts.
    /// </remarks>
    class function Match(const ATemplate, AUri: string; AValues: TDictionary<string, string>): Boolean; static;
  end;

implementation

uses
  System.Character, System.NetEncoding, System.RegularExpressions;

{ TMCPUriTemplate }

class function TMCPUriTemplate.NextExpression(const ATemplate: string; var AFrom: Integer; out ALiteral, AText: string): Boolean;
var
  LOpen, LClose: Integer;
begin
  // ALiteral is the text before the expression, or the rest of the template when there is no other
  LClose := -1;
  LOpen := ATemplate.IndexOf('{', AFrom);
  if LOpen >= 0 then
    LClose := ATemplate.IndexOf('}', LOpen);

  Result := LClose >= 0;
  if not Result then
  begin
    ALiteral := ATemplate.Substring(AFrom);
    AText := '';
    Exit;
  end;

  ALiteral := ATemplate.Substring(AFrom, LOpen - AFrom);
  AText := ATemplate.Substring(LOpen + 1, LClose - LOpen - 1);
  AFrom := LClose + 1;
end;

class function TMCPUriTemplate.TryParse(const AText: string; out AExpression: TExpression): Boolean;
const
  OPERATORS = '+#./;?&';
  // Kept by the RFC for later: what they would do is not known
  RESERVED_OPERATORS = '=,!@|';
var
  LText, LPart: string;
  LVariable: TVariable;
begin
  AExpression := Default(TExpression);
  if (AText = '') or (RESERVED_OPERATORS.IndexOf(AText.Chars[0]) >= 0) then
    Exit(False);

  LText := AText;
  if OPERATORS.IndexOf(AText.Chars[0]) >= 0 then
  begin
    AExpression.Operator := AText.Chars[0];
    LText := AText.Substring(1);
  end;

  if LText = '' then
    Exit(False);

  for LPart in LText.Split([',']) do
  begin
    if not TryParseVariable(LPart, LVariable) then
      Exit(False);
    AExpression.Variables := AExpression.Variables + [LVariable];
  end;
  Result := True;
end;

class function TMCPUriTemplate.TryParseVariable(const AText: string; out AVariable: TVariable): Boolean;
var
  LColon: Integer;
begin
  // "name", "name*" or "name:3"
  AVariable := Default(TVariable);
  AVariable.Name := AText.Trim;

  LColon := AVariable.Name.IndexOf(':');
  if LColon >= 0 then
  begin
    AVariable.MaxLength := StrToIntDef(AVariable.Name.Substring(LColon + 1), 0);
    if (AVariable.MaxLength < 1) or (AVariable.MaxLength > 9999) then
      Exit(False);
    AVariable.Name := AVariable.Name.Substring(0, LColon);
  end
  else if AVariable.Name.EndsWith('*') then
    AVariable.Name := AVariable.Name.Substring(0, AVariable.Name.Length - 1);

  Result := (AVariable.Name <> '') and (AVariable.Name.IndexOfAny(['{', '*', ' ']) < 0);
end;

class function TMCPUriTemplate.Names(const ATemplate: string): TArray<string>;
var
  LFrom: Integer;
  LLiteral, LText: string;
  LExpression: TExpression;
  LVariable: TVariable;
  LNames: TList<string>;
begin
  LNames := TList<string>.Create;
  try
    LFrom := 0;
    while NextExpression(ATemplate, LFrom, LLiteral, LText) do
      if TryParse(LText, LExpression) then
        for LVariable in LExpression.Variables do
          if not LNames.Contains(LVariable.Name) then
            LNames.Add(LVariable.Name);
    Result := LNames.ToArray;
  finally
    LNames.Free;
  end;
end;

class function TMCPUriTemplate.Expand(const ATemplate: string; AValues: TDictionary<string, string>): string;
var
  LFrom: Integer;
  LLiteral, LText: string;
  LExpression: TExpression;
begin
  Result := '';
  LFrom := 0;
  while NextExpression(ATemplate, LFrom, LLiteral, LText) do
  begin
    Result := Result + LLiteral;
    if TryParse(LText, LExpression) then
      Result := Result + ExpandExpression(LExpression, AValues)
    else
      Result := Result + '{' + LText + '}';
  end;
  Result := Result + LLiteral;
end;

class function TMCPUriTemplate.Match(const ATemplate, AUri: string; AValues: TDictionary<string, string>): Boolean;
var
  LFrom, LGroup, LEqual: Integer;
  LLiteral, LText, LEndOfValue, LPattern, LFirst, LSeparator, LPart: string;
  LOperator: Char;
  LExpression: TExpression;
  LExpressions: TArray<TExpression>;
  LVariable: TVariable;
  LMatch: TMatch;
begin
  if Assigned(AValues) then
    AValues.Clear;

  // The parameters may be missing, so nothing else would tell that the value before them ends there
  LEndOfValue := '';
  for LOperator in NAMED_OPERATORS do
    if ATemplate.Contains('{' + LOperator) then
      LEndOfValue := LEndOfValue + LOperator;

  LPattern := '';
  LExpressions := [];
  LFrom := 0;
  while NextExpression(ATemplate, LFrom, LLiteral, LText) do
  begin
    LPattern := LPattern + LiteralPattern(LLiteral);
    if TryParse(LText, LExpression) then
    begin
      LPattern := LPattern + ExpressionPattern(LExpression, LEndOfValue);
      LExpressions := LExpressions + [LExpression];
    end
    else
      LPattern := LPattern + LiteralPattern('{' + LText + '}');
  end;
  LPattern := '^' + LPattern + LiteralPattern(LLiteral) + '\z';

  LMatch := TRegEx.Match(AUri, LPattern, []);
  Result := LMatch.Success;
  if not Result or not Assigned(AValues) then
    Exit;

  // The groups are those of ExpressionPattern: one for all the parameters, or one for each variable
  LGroup := 0;
  for LExpression in LExpressions do
    if NAMED_OPERATORS.Contains(LExpression.Operator) then
    begin
      Inc(LGroup);
      // The last groups are not in the collection when the URI does not have them
      if LGroup >= LMatch.Groups.Count then
        Continue;

      GetDelimiters(LExpression.Operator, LFirst, LSeparator);
      for LPart in LMatch.Groups[LGroup].Value.Split([LSeparator]) do
      begin
        LEqual := LPart.IndexOf('=');
        if LEqual >= 0 then
          AValues.AddOrSetValue(LPart.Substring(0, LEqual), Decode(LPart.Substring(LEqual + 1), True))
        else if LPart <> '' then
          AValues.AddOrSetValue(LPart, '');
      end;
    end
    else
      for LVariable in LExpression.Variables do
      begin
        Inc(LGroup);
        AValues.AddOrSetValue(LVariable.Name,
          Decode(LMatch.Groups[LGroup].Value, not CharInSet(LExpression.Operator, ['+', '#'])));
      end;
end;

class function TMCPUriTemplate.LiteralPattern(const AText: string): string;
begin
  Result := '';
  if AText <> '' then
    Result := '(?i:' + TRegEx.Escape(AText) + ')';
end;

class function TMCPUriTemplate.ExpressionPattern(const AExpression: TExpression; const AEndOfValue: string): string;
var
  LFirst, LSeparator, LValue, LItem: string;
  LVariable: TVariable;
begin
  Result := '';
  GetDelimiters(AExpression.Operator, LFirst, LSeparator);

  if NAMED_OPERATORS.Contains(AExpression.Operator) then
  begin
    // "a=1&b=2", with any of the names in any order, or nothing at all
    LItem := '';
    for LVariable in AExpression.Variables do
      LItem := LItem + '|' + TRegEx.Escape(LVariable.Name);
    // In a query a slash and a question mark are part of the value
    LValue := LSeparator;
    if AExpression.Operator = ';' then
      LValue := '/' + AEndOfValue;
    LItem := '(?:' + LItem.Substring(1) + ')(?:=[^' + LValue + ']*)?';
    Exit('(?:' + TRegEx.Escape(LFirst) + '(' + LItem + '(?:' + LSeparator + LItem + ')*))?');
  end;

  LValue := '/';
  if CharInSet(AExpression.Operator, ['+', '#']) then
    LValue := '\n';
  for LVariable in AExpression.Variables do
  begin
    Result := Result + TRegEx.Escape(LFirst) + '([^' + LValue + AEndOfValue + ']+)';
    LFirst := LSeparator;
  end;
end;

class procedure TMCPUriTemplate.GetDelimiters(AOperator: Char; out AFirst, ASeparator: string);
begin
  // What goes before the first value and between the others
  AFirst := '';
  ASeparator := ',';
  case AOperator of
    '#':
      AFirst := '#';
    '.', '/', ';', '&':
      begin
        AFirst := AOperator;
        ASeparator := AOperator;
      end;
    '?':
      begin
        AFirst := '?';
        ASeparator := '&';
      end;
  end;
end;

class function TMCPUriTemplate.ExpandExpression(const AExpression: TExpression; AValues: TDictionary<string, string>): string;
var
  LFirst, LSeparator, LValue: string;
  LVariable: TVariable;
  LEmpty: Boolean;
begin
  Result := '';
  if not Assigned(AValues) then
    Exit;

  GetDelimiters(AExpression.Operator, LFirst, LSeparator);
  LEmpty := True;
  for LVariable in AExpression.Variables do
  begin
    if not AValues.TryGetValue(LVariable.Name, LValue) then
      Continue;

    if LVariable.MaxLength > 0 then
      LValue := Prefix(LValue, LVariable.MaxLength);
    LValue := Encode(LValue, CharInSet(AExpression.Operator, ['+', '#']));

    case AExpression.Operator of
      '?', '&':
        LValue := LVariable.Name + '=' + LValue;
      ';':
        // The one with no "=" before an empty value
        if LValue = '' then
          LValue := LVariable.Name
        else
          LValue := LVariable.Name + '=' + LValue;
    end;

    if LEmpty then
      Result := LFirst + LValue
    else
      Result := Result + LSeparator + LValue;
    LEmpty := False;
  end;
end;

class function TMCPUriTemplate.Prefix(const AText: string; ALength: Integer): string;
var
  LIndex, LCount: Integer;
begin
  // Characters, not UTF-16 units: a surrogate pair is one, and half of it could not be encoded
  LIndex := 0;
  LCount := 0;
  while (LIndex < AText.Length) and (LCount < ALength) do
  begin
    if AText.Chars[LIndex].IsHighSurrogate and (LIndex + 1 < AText.Length) and AText.Chars[LIndex + 1].IsLowSurrogate then
      Inc(LIndex);
    Inc(LIndex);
    Inc(LCount);
  end;
  Result := AText.Substring(0, LIndex);
end;

class function TMCPUriTemplate.Encode(const AText: string; AReserved: Boolean): string;
const
  UNRESERVED = ['A'..'Z', 'a'..'z', '0'..'9', '-', '.', '_', '~'];
  RESERVED = [':', '/', '?', '#', '[', ']', '@', '!', '$', '&', #39, '(', ')', '*', '+', ',', ';', '='];
  HEX_DIGITS = ['0'..'9', 'A'..'F', 'a'..'f'];
var
  LBytes: TBytes;
  LIndex: Integer;
  LChar: AnsiChar;
  LKeep: Boolean;
begin
  Result := '';
  LBytes := TEncoding.UTF8.GetBytes(AText);
  for LIndex := 0 to High(LBytes) do
  begin
    LChar := AnsiChar(LBytes[LIndex]);
    LKeep := LChar in UNRESERVED;
    if not LKeep and AReserved then
      // With "+" and "#" what is already encoded is not encoded again
      LKeep := (LChar in RESERVED) or ((LChar = '%') and (LIndex + 2 <= High(LBytes)) and
        (AnsiChar(LBytes[LIndex + 1]) in HEX_DIGITS) and (AnsiChar(LBytes[LIndex + 2]) in HEX_DIGITS));

    if LKeep then
      Result := Result + Char(LBytes[LIndex])
    else
      Result := Result + '%' + IntToHex(LBytes[LIndex], 2);
  end;
end;

class function TMCPUriTemplate.Decode(const AText: string; APlusIsSpace: Boolean): string;
var
  LOptions: TURLEncoding.TDecodeOptions;
begin
  // What a client asks for is not always a valid URI, and that is no reason to raise. Decode without options would, for a "%"
  // with no code after it; this one does for a code that is not UTF-8
  LOptions := [];
  if APlusIsSpace then
    LOptions := [TURLEncoding.TDecodeOption.PlusAsSpaces];
  try
    Result := TNetEncoding.URL.Decode(AText, LOptions);
  except
    on EEncodingError do
      Result := AText;
  end;
end;

end.
