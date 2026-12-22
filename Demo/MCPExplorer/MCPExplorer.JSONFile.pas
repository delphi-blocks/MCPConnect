unit MCPExplorer.JSONFile;

{
  A class that is a JSON file: Neon reads the file into its fields and writes them back.

  A descendant declares public fields and nothing else has to know about JSON. No VCL.
}

interface

uses
  System.SysUtils, System.Classes,

  Neon.Core.Persistence;

type
  /// <summary>
  ///   A file that cannot be read as what it should be.
  /// </summary>
  EJSONFileError = class(Exception);

  TJSONFile = class abstract
  private
    FWarnings: TArray<string>;
  protected
    /// <summary>
    ///   How the fields are spelled in the file: camelCase, unless a descendant says otherwise.
    /// </summary>
    function NeonConfig: INeonConfiguration; virtual;
  public
    /// <summary>
    ///   Reads AFileName into this object, which should be a new one: what the file does not mention is
    ///   left as it is.
    /// </summary>
    /// <remarks>
    ///   A member with a value of the wrong type does not stop the others: it is left out, and Warnings
    ///   says so.
    /// </remarks>
    /// <exception cref="EJSONFileError">
    ///   The file is not a JSON object.
    /// </exception>
    procedure LoadFromFile(const AFileName: string);

    /// <summary>
    ///   Writes the file, creating its folder when it is missing.
    /// </summary>
    /// <remarks>
    ///   The file is replaced only once the new one is complete, so an error leaves the old one there.
    ///   What the old one had and this class does not know is lost.
    /// </remarks>
    procedure SaveToFile(const AFileName: string);

    /// <summary>
    ///   What the last LoadFromFile left out, one line each.
    /// </summary>
    property Warnings: TArray<string> read FWarnings;
  end;

implementation

uses
  Winapi.Windows, System.JSON, System.IOUtils,

  Neon.Core.Types,
  Neon.Core.Persistence.JSON;

{ TJSONFile }

function TJSONFile.NeonConfig: INeonConfiguration;
begin
  Result := TNeonConfiguration.Camel
    .SetMembers([TNeonMembers.Fields])
    // Sorted: a dictionary has no order of its own, and the file would change at every save
    .SetMapSort(TNeonSort.Alpha);
end;

procedure TJSONFile.LoadFromFile(const AFileName: string);
var
  LText: string;
  LJSON: TJSONValue;
  LConfig: INeonConfiguration;
begin
  FWarnings := [];
  LText := TFile.ReadAllText(AFileName, TEncoding.UTF8);

  try
    LJSON := TJSONObject.ParseJSONValue(LText, True, True);
  except
    on E: EJSONException do
      raise EJSONFileError.CreateFmt('%s is not valid JSON. %s', [AFileName, E.Message]);
  end;

  try
    if not (LJSON is TJSONObject) then
      raise EJSONFileError.CreateFmt('%s is not a JSON object', [AFileName]);

    LConfig := NeonConfig
      .SetRaiseExceptions(False)
      .SetOnError(
        procedure(const AMessage: string; AOperation: TNeonOperation)
        begin
          FWarnings := FWarnings + [AMessage];
        end);
    TNeon.JSONToObject(Self, LJSON, LConfig);
    // The callback holds nothing past this call
    LConfig.SetOnError(nil);
  finally
    LJSON.Free;
  end;
end;

procedure TJSONFile.SaveToFile(const AFileName: string);
var
  LJSON: TJSONValue;
  LText, LFileName, LTemporary: string;
begin
  LJSON := TNeon.ObjectToJSON(Self, NeonConfig.SetRaiseExceptions(True));
  try
    LText := AdjustLineBreaks(LJSON.Format(2), tlbsCRLF) + sLineBreak;
  finally
    LJSON.Free;
  end;

  LFileName := TPath.GetFullPath(AFileName);
  ForceDirectories(TPath.GetDirectoryName(LFileName));

  LTemporary := LFileName + '.tmp';
  try
    // As bytes, so there is no BOM: not every reader of JSON accepts one
    TFile.WriteAllBytes(LTemporary, TEncoding.UTF8.GetBytes(LText));
    if not MoveFileEx(PChar(LTemporary), PChar(LFileName), MOVEFILE_REPLACE_EXISTING or MOVEFILE_WRITE_THROUGH) then
      RaiseLastOSError;
  except
    DeleteFile(PChar(LTemporary));
    raise;
  end;
end;

end.
