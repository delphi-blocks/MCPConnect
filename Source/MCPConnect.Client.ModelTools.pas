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

/// <summary>
///   The tools of a server as an AI model wants them: which ones, with which names, and the arguments that come back. It knows
///   no provider and no AI library, so it also serves an application that calls the REST API of a provider by itself.
/// </summary>
unit MCPConnect.Client.ModelTools;

interface

{$I MCPConnect.inc}

uses
  System.SysUtils, System.JSON, System.Generics.Collections,

  MCPConnect.MCP.Types.Tool,
  MCPConnect.MCP.Types.Tools;

type
  /// <summary>
  ///   A prefix that cannot be used, or a tool that cannot get a name of its own.
  /// </summary>
  EMCPModelToolsError = class(Exception);

  /// <summary>
  ///   The tools of one server that are for a model, by the name the model knows them with.
  /// </summary>
  TMCPModelTools = class
  public const
    /// <summary>
    ///   The longest tool name every provider accepts: OpenAI, Claude and Gemini all stop at 64, while a MCP name may have 128.
    /// </summary>
    MAX_NAME_LENGTH = 64;

    /// <summary>
    ///   The longest prefix: it leaves a shortened name room for at least 22 characters of the MCP name.
    /// </summary>
    MAX_PREFIX_LENGTH = 32;
  private
    // By the name in lower case
    FTools: TDictionary<string, TMCPTool>;
    FNames: TArray<string>;

    class procedure CheckPrefix(const APrefix: string); static;
  public
    constructor Create;
    destructor Destroy; override;

    /// <summary>
    ///   Takes the tools of AList that are for a model, in the place of those of the last Load. A tool that is in the list twice
    ///   is taken once, the first one. When it raises, the tools of the last Load are still there.
    /// </summary>
    /// <param name="AList">
    ///   It stays of the caller, and has to outlive this object, or its next Load or Clear. Nil for no tools.
    /// </param>
    /// <param name="APrefix">
    ///   Put before each name, with a "_", to keep apart the servers given to the same model. Up to MAX_PREFIX_LENGTH letters,
    ///   digits, "_" and "-", or EMCPModelToolsError is raised.
    /// </param>
    procedure Load(AList: TMCPTools; const APrefix: string = '');

    /// <summary>
    ///   Adds a tool of the application to those of the server, after a Load. When the server has one with the same name, that
    ///   keeps it, and this one gets the name with the hash.
    /// </summary>
    /// <param name="ATool">
    ///   It stays of the caller, as the list of Load.
    /// </param>
    /// <param name="APrefix">
    ///   The one given to Load.
    /// </param>
    /// <exception cref="EMCPModelToolsError">
    ///   The name with the hash is taken too, or APrefix is not valid.
    /// </exception>
    procedure Add(ATool: TMCPTool; const APrefix: string = '');

    /// <summary>
    ///   Forgets the tools, which may be about to go.
    /// </summary>
    procedure Clear;

    /// <summary>
    ///   The tool the model calls AModelName, whatever the case; nil when there is none, because a model can make a name up.
    /// </summary>
    function Find(const AModelName: string): TMCPTool;

    /// <summary>
    ///   The names for the model, in the order of the server.
    /// </summary>
    property Names: TArray<string> read FNames;

    /// <summary>
    ///   The name a model gets for the tool AMCPName: APrefix_AMCPName, with a "_" in the place of every character that is not a
    ///   letter, a digit, "_" or "-". When it is too long, or taken, it is cut and ends with the hash of the MCP name: the same
    ///   tool has the same name on every connection.
    /// </summary>
    /// <param name="ATaken">
    ///   Whether a name is used already. It should not look at the case: there are AI libraries that do not.
    /// </param>
    /// <exception cref="EMCPModelToolsError">
    ///   The name with the hash is taken too, or APrefix is not valid.
    /// </exception>
    class function ModelName(const APrefix, AMCPName: string; const ATaken: TFunc<string, Boolean>): string; static;

    /// <summary>
    ///   False for a tool that only the MCP App of the server may call: its _meta.ui.visibility does not have "model".
    /// </summary>
    class function IsForModel(ATool: TMCPTool): Boolean; static;

    /// <summary>
    ///   The arguments of a call, for the server: 3.0 becomes 3, because an AI library may read every number as a floating point
    ///   one, and a server may refuse that for an integer. The caller owns the result.
    /// </summary>
    /// <param name="AValue">
    ///   What the model gave, which stays of the caller. When it is nil, or not an object, the result is an empty object.
    /// </param>
    class function Arguments(AValue: TJSONValue): TJSONObject; static;
  end;

implementation

uses
  System.Hash;

const
  SPrefixTooLongFmt = 'The prefix "%s" is longer than %d characters';
  SPrefixInvalidFmt = 'The prefix "%s" may only have letters, digits, "_" and "-"';
  SNameTakenFmt = 'The MCP tool "%s" cannot be named "%s": there is another tool with that name';

function IsNameChar(AChar: Char): Boolean;
begin
  Result := CharInSet(AChar, ['a'..'z', 'A'..'Z', '0'..'9', '_', '-']);
end;

function WithWholeNumbers(AValue: TJSONValue): TJSONValue;
const
  // Under it every whole number has a Double of its own. From here on two of them may share one, and the digits would change
  WHOLE_LIMIT = 9007199254740992.0;
var
  LPair: TJSONPair;
  LItem: TJSONValue;
  LText: string;
  LNumber: Double;
begin
  if AValue is TJSONObject then
  begin
    Result := TJSONObject.Create;
    for LPair in TJSONObject(AValue) do
      TJSONObject(Result).AddPair(LPair.JsonString.Value, WithWholeNumbers(LPair.JsonValue));
    Exit;
  end;

  if AValue is TJSONArray then
  begin
    Result := TJSONArray.Create;
    for LItem in TJSONArray(AValue) do
      TJSONArray(Result).AddElement(WithWholeNumbers(LItem));
    Exit;
  end;

  if AValue is TJSONNumber then
  begin
    LText := TJSONNumber(AValue).Value;
    // One that is written as whole already is left alone, however large it is
    if (LText.IndexOfAny(['.', 'e', 'E']) >= 0) and TryStrToFloat(LText, LNumber, TFormatSettings.Invariant)
      and (Abs(LNumber) < WHOLE_LIMIT) and (Frac(LNumber) = 0) then
      Exit(TJSONNumber.Create(Trunc(LNumber)));
  end;

  Result := AValue.Clone as TJSONValue;
end;

{ TMCPModelTools }

constructor TMCPModelTools.Create;
begin
  inherited;
  FTools := TDictionary<string, TMCPTool>.Create;
end;

destructor TMCPModelTools.Destroy;
begin
  FTools.Free;
  inherited;
end;

class procedure TMCPModelTools.CheckPrefix(const APrefix: string);
var
  LChar: Char;
begin
  if Length(APrefix) > MAX_PREFIX_LENGTH then
    raise EMCPModelToolsError.CreateFmt(SPrefixTooLongFmt, [APrefix, MAX_PREFIX_LENGTH]);
  for LChar in APrefix do
    if not IsNameChar(LChar) then
      raise EMCPModelToolsError.CreateFmt(SPrefixInvalidFmt, [APrefix]);
end;

procedure TMCPModelTools.Add(ATool: TMCPTool; const APrefix: string);
var
  LName: string;
begin
  LName := ModelName(APrefix, ATool.Name,
    function (AName: string): Boolean
    begin
      Result := FTools.ContainsKey(AName.ToLower);
    end);
  FTools.Add(LName.ToLower, ATool);
  FNames := FNames + [LName];
end;

procedure TMCPModelTools.Clear;
begin
  FTools.Clear;
  FNames := [];
end;

function TMCPModelTools.Find(const AModelName: string): TMCPTool;
begin
  if not FTools.TryGetValue(AModelName.ToLower, Result) then
    Result := nil;
end;

procedure TMCPModelTools.Load(AList: TMCPTools; const APrefix: string);
var
  LTools: TDictionary<string, TMCPTool>;
  LSeen: TDictionary<string, Boolean>;
  LTaken: TFunc<string, Boolean>;
  LNames: TArray<string>;
  LName: string;
  LTool: TMCPTool;
begin
  CheckPrefix(APrefix);
  if not Assigned(AList) then
  begin
    Clear;
    Exit;
  end;

  LNames := [];
  LSeen := nil;
  LTools := TDictionary<string, TMCPTool>.Create;
  try
    LSeen := TDictionary<string, Boolean>.Create;
    LTaken :=
      function (AName: string): Boolean
      begin
        Result := LTools.ContainsKey(AName.ToLower);
      end;

    for LTool in AList do
    begin
      // By the MCP name, where the case counts: a call to the second one would reach the first one anyway
      if not IsForModel(LTool) or LSeen.ContainsKey(LTool.Name) then
        Continue;

      LSeen.Add(LTool.Name, True);
      LName := ModelName(APrefix, LTool.Name, LTaken);
      LTools.Add(LName.ToLower, LTool);
      LNames := LNames + [LName];
    end;

    FTools.Free;
    FTools := LTools;
    LTools := nil;
    FNames := LNames;
  finally
    LSeen.Free;
    LTools.Free;
  end;
end;

class function TMCPModelTools.ModelName(const APrefix, AMCPName: string; const ATaken: TFunc<string, Boolean>): string;
const
  // "_" and the 8 digits of the hash
  SUFFIX_LENGTH = 9;
var
  LFull: string;
  LIndex: Integer;
begin
  CheckPrefix(APrefix);

  LFull := AMCPName;
  for LIndex := 1 to Length(LFull) do
    if not IsNameChar(LFull[LIndex]) then
      LFull[LIndex] := '_';
  if APrefix <> '' then
    LFull := APrefix + '_' + LFull;

  if (LFull <> '') and (Length(LFull) <= MAX_NAME_LENGTH) and not ATaken(LFull) then
    Exit(LFull);

  // The hash of the MCP name as it was: "a.b" and "a_b" have become the same
  Result := Copy(LFull, 1, MAX_NAME_LENGTH - SUFFIX_LENGTH) + '_' +
    IntToHex(Cardinal(THashFNV1a32.GetHashValue(AMCPName)), 8).ToLower;
  if ATaken(Result) then
    raise EMCPModelToolsError.CreateFmt(SNameTakenFmt, [AMCPName, Result]);
end;

class function TMCPModelTools.IsForModel(ATool: TMCPTool): Boolean;
var
  LVisibility: TJSONValue;
  LItem: TJSONValue;
begin
  LVisibility := nil;
  if Assigned(ATool.Meta) then
    LVisibility := ATool.Meta.FindValue('ui.visibility');

  // Without it the tool is for both. TMCPTool.Visibility does not help: nothing fills it from the JSON of a server
  if not (LVisibility is TJSONArray) then
    Exit(True);

  Result := False;
  for LItem in TJSONArray(LVisibility) do
    if LItem.Value = 'model' then
      Exit(True);
end;

class function TMCPModelTools.Arguments(AValue: TJSONValue): TJSONObject;
begin
  if AValue is TJSONObject then
    Result := TJSONObject(WithWholeNumbers(AValue))
  else
    Result := TJSONObject.Create;
end;

end.
