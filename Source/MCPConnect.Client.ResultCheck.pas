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
unit MCPConnect.Client.ResultCheck;

interface

{$I MCPConnect.inc}
{$SCOPEDENUMS ON}

uses
  System.SysUtils, System.JSON,

  Neon.Core.Persistence.JSON.Schema,

  MCPConnect.MCP.Types.Tool,
  MCPConnect.MCP.Types.Tools;

resourcestring
  SMCPResultNoStructuredContent = 'The tool has an outputSchema, but the result has no structuredContent';

type
  TMCPResultCheckState = (
    /// <summary>
    ///   Nothing to compare: the tool has no outputSchema, or the result has isError.
    /// </summary>
    None,

    Matches,

    /// <summary>
    ///   There is no structuredContent, or it is not what the schema says.
    /// </summary>
    Differs,

    /// <summary>
    ///   The schema is broken, or uses something the validator does not support: the result may well be right.
    /// </summary>
    NotChecked);

  /// <summary>
  ///   Whether a tool answered what it declares: the structuredContent of a result against the outputSchema of the tool, as
  ///   the MCP specification asks of a client. TMCPClient does not do it by itself.
  /// </summary>
  /// <remarks>
  ///   The validator is TJSONSchemaValidator of Neon (JSON Schema 2020-12). It never reads a "$ref" to another document,
  ///   and it ignores "format".
  /// </remarks>
  TMCPResultCheck = record
  public
    State: TMCPResultCheckState;

    /// <summary>
    ///   Every problem found; empty unless State is Differs.
    /// </summary>
    /// <remarks>
    ///   Path is a JSON pointer into the structuredContent, empty for the whole of it. Keyword is the one of the schema that
    ///   failed, empty when there is no structuredContent at all.
    /// </remarks>
    Errors: TArray<TJSONValidationError>;

    /// <summary>
    ///   Why the result was not checked; empty unless State is NotChecked.
    /// </summary>
    Reason: string;

    /// <summary>
    ///   Checks AResult, an answer of ATool. Both stay the caller's.
    /// </summary>
    /// <remarks>
    ///   A schema that cannot be used is reported in the State, it does not raise. An empty outputSchema is the same as
    ///   none.
    /// </remarks>
    class function Run(ATool: TMCPTool; AResult: TCallToolResult): TMCPResultCheck; overload; static;

    /// <summary>
    ///   The same, for who keeps the schema and not the tool. AOutputSchema may be nil.
    /// </summary>
    class function Run(AOutputSchema: TJSONObject; AResult: TCallToolResult): TMCPResultCheck; overload; static;
  end;

implementation

uses
  Neon.Core.Nullables;

{ TMCPResultCheck }

class function TMCPResultCheck.Run(ATool: TMCPTool; AResult: TCallToolResult): TMCPResultCheck;
begin
  Result := Run(ATool.OutputSchema, AResult);
end;

class function TMCPResultCheck.Run(AOutputSchema: TJSONObject; AResult: TCallToolResult): TMCPResultCheck;
var
  LValidator: TJSONSchemaValidator;
begin
  Result := Default(TMCPResultCheck);
  // A failure is told in the content, for the model: it need not have the shape of a success
  if not Assigned(AOutputSchema) or (AOutputSchema.Count = 0) or AResult.IsError.GetValueOrDefault(False) then
    Exit;

  if not Assigned(AResult.StructuredContent) then
  begin
    Result.State := TMCPResultCheckState.Differs;
    Result.Errors := [TJSONValidationError.Create('', '', SMCPResultNoStructuredContent)];
    Exit;
  end;

  try
    LValidator := TJSONSchemaValidator.Create(AOutputSchema);
    try
      Result.Errors := LValidator.Validate(AResult.StructuredContent).Errors;
    finally
      LValidator.Free;
    end;
  except
    // The schema is the server's: what is wrong with it is an outcome of the check, not an error of the caller
    on E: Exception do
    begin
      Result.State := TMCPResultCheckState.NotChecked;
      Result.Reason := E.Message;
      Exit;
    end;
  end;

  if Length(Result.Errors) = 0 then
    Result.State := TMCPResultCheckState.Matches
  else
    Result.State := TMCPResultCheckState.Differs;
end;

end.
