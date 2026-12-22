unit MCPExplorer.Definitions;

{
  Everything a server declares, as one JSON file: to keep, to send, or to compare with the one
  of another version. No VCL.
}

interface

uses
  System.SysUtils, System.Classes,

  Neon.Core.Attributes,
  Neon.Core.Persistence,

  MCPConnect.MCP.Types.Base,
  MCPConnect.MCP.Types.Tools,
  MCPConnect.MCP.Types.Resources,
  MCPConnect.MCP.Types.Prompts,

  MCPExplorer.Connection,
  MCPExplorer.JSONFile;

type
  /// <summary>
  ///   The definitions in the spelling of the protocol. It owns all it holds.
  /// </summary>
  /// <remarks>
  ///   A list the server does not have, or that failed, is empty here and missing from the file.
  /// </remarks>
  TDefinitionsFile = class(TJSONFile)
  private
    procedure Clone(ASource, ATarget: TObject);
  protected
    function NeonConfig: INeonConfiguration; override;
  public
    ServerInfo: TImplementation;
    ProtocolVersion: string;
    [NeonInclude(IncludeIf.NotEmpty)] Instructions: string;
    Capabilities: TServerCapabilities;
    [NeonInclude(IncludeIf.NotEmpty)] Tools: TMCPTools;
    [NeonInclude(IncludeIf.NotEmpty)] Resources: TMCPResources;
    [NeonInclude(IncludeIf.NotEmpty)] ResourceTemplates: TMCPTemplates;
    [NeonInclude(IncludeIf.NotEmpty)] Prompts: TMCPPrompts;

    constructor Create;
    destructor Destroy; override;

    /// <summary>
    ///   Copies what AConnection has loaded. Only while it is connected and no work is running.
    /// </summary>
    procedure Capture(AConnection: TExplorerConnection);
  end;

implementation

uses
  System.JSON,

  Neon.Core.Persistence.JSON;

{ TDefinitionsFile }

constructor TDefinitionsFile.Create;
begin
  inherited;
  ServerInfo := TImplementation.Create;
  Capabilities := TServerCapabilities.Create;
  Tools := TMCPTools.Create;
  Resources := TMCPResources.Create;
  ResourceTemplates := TMCPTemplates.Create;
  Prompts := TMCPPrompts.Create;
end;

destructor TDefinitionsFile.Destroy;
begin
  Prompts.Free;
  ResourceTemplates.Free;
  Resources.Free;
  Tools.Free;
  Capabilities.Free;
  ServerInfo.Free;
  inherited;
end;

function TDefinitionsFile.NeonConfig: INeonConfiguration;
begin
  // The one the protocol types are made for
  Result := MCPNeonConfig;
end;

procedure TDefinitionsFile.Clone(ASource, ATarget: TObject);
var
  LJSON: TJSONValue;
begin
  if not Assigned(ASource) then
    Exit;

  LJSON := TNeon.ObjectToJSON(ASource, NeonConfig);
  try
    TNeon.JSONToObject(ATarget, LJSON, NeonConfig);
  finally
    LJSON.Free;
  end;
end;

procedure TDefinitionsFile.Capture(AConnection: TExplorerConnection);
begin
  Clone(AConnection.Client.ServerInfo, ServerInfo);
  ProtocolVersion := AConnection.Client.ProtocolVersion;
  Instructions := AConnection.Client.Instructions;
  Capabilities.Assign(AConnection.Client.Capabilities);
  Clone(AConnection.Tools, Tools);
  Clone(AConnection.Resources, Resources);
  Clone(AConnection.Templates, ResourceTemplates);
  Clone(AConnection.Prompts, Prompts);
end;

end.
