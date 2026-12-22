unit MCPExplorer.Config;

{
  What the explorer remembers between two runs: the connection profiles. It is a class that Neon
  writes to MCPExplorer.json, in the application data folder of the user. No VCL.
}

interface

uses
  System.SysUtils, System.Classes, System.Generics.Collections,

  Neon.Core.Attributes,

  MCPExplorer.ClientConfig,
  MCPExplorer.Connection,
  MCPExplorer.JSONFile;

type
  /// <summary>
  ///   How to reach a server, under a name.
  /// </summary>
  TConnectionProfile = class
  public
    Name: string;

    /// <summary>
    ///   In the file its fields are next to the name. The secrets among them are encrypted.
    /// </summary>
    [NeonUnwrapped] Settings: TExplorerSettings;

    constructor Create;
  end;

  TExplorerConfig = class(TJSONFile)
  public
    /// <summary>
    ///   The name of the profile to show at start.
    /// </summary>
    [NeonInclude(IncludeIf.NotEmpty)] LastProfile: string;

    Profiles: TObjectList<TConnectionProfile>;

    constructor Create;
    destructor Destroy; override;

    /// <summary>
    ///   Where the configuration of this user is.
    /// </summary>
    class function DefaultFileName: string; static;

    /// <summary>
    ///   The profile called AName, whatever its case; nil when there is none.
    /// </summary>
    function Find(const AName: string): TConnectionProfile;

    /// <summary>
    ///   Keeps ASettings as AName, in place of the profile that had the name.
    /// </summary>
    procedure Put(const AName: string; const ASettings: TExplorerSettings);

    procedure Delete(const AName: string);

    /// <summary>
    ///   Adds a profile for each server of AClient. A name that is already here is left alone.
    /// </summary>
    /// <returns>
    ///   What happened to each server.
    /// </returns>
    function Import(AClient: TClientConfig): TImportedServers;
  end;

implementation

uses
  System.IOUtils;

{ TConnectionProfile }

constructor TConnectionProfile.Create;
begin
  inherited;
  Settings := TExplorerSettings.New;
end;

{ TExplorerConfig }

constructor TExplorerConfig.Create;
begin
  inherited;
  Profiles := TObjectList<TConnectionProfile>.Create;
end;

destructor TExplorerConfig.Destroy;
begin
  Profiles.Free;
  inherited;
end;

class function TExplorerConfig.DefaultFileName: string;
begin
  // GetHomePath is %APPDATA% on Windows
  Result := TPath.Combine(TPath.Combine(TPath.GetHomePath, 'MCPExplorer'), 'MCPExplorer.json');
end;

function TExplorerConfig.Find(const AName: string): TConnectionProfile;
begin
  for Result in Profiles do
    if SameText(Result.Name, AName) then
      Exit;
  Result := nil;
end;

procedure TExplorerConfig.Put(const AName: string; const ASettings: TExplorerSettings);
var
  LProfile: TConnectionProfile;
begin
  LProfile := Find(AName);
  if not Assigned(LProfile) then
  begin
    LProfile := TConnectionProfile.Create;
    Profiles.Add(LProfile);
  end;
  // The name too: its case may be another
  LProfile.Name := AName;
  LProfile.Settings := ASettings;
end;

procedure TExplorerConfig.Delete(const AName: string);
begin
  Profiles.Remove(Find(AName));
end;

function TExplorerConfig.Import(AClient: TClientConfig): TImportedServers;
var
  LServer: TNamedServer;
begin
  Result := Default(TImportedServers);
  for LServer in AClient.AllServers do
    if not LServer.Server.IsSupported then
      Result.Unsupported := Result.Unsupported + [LServer.Name]
    else if Assigned(Find(LServer.Name)) then
      Result.Present := Result.Present + [LServer.Name]
    else
    begin
      Put(LServer.Name, LServer.Server.ToSettings);
      Result.Added := Result.Added + [LServer.Name];
    end;
end;

end.
