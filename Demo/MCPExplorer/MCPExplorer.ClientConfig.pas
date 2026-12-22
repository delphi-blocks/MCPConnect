unit MCPExplorer.ClientConfig;

{
  The file where an MCP client keeps its servers: claude_desktop_config.json of Claude Desktop,
  .mcp.json of Claude Code, mcp.json of Cursor, LM Studio and VS Code. They all have the same
  shape, so a class for Neon to read is all it takes. No VCL.
}

interface

uses
  System.SysUtils, System.Classes, System.Generics.Collections,

  Neon.Core.Attributes,

  MCPExplorer.Connection,
  MCPExplorer.JSONFile;

type
  /// <summary>
  ///   One server: a command to launch, or a URL.
  /// </summary>
  TClientServer = class
  private
    class function Lines(AValues: TDictionary<string, string>): TArray<string>; static;
  public
    /// <summary>
    ///   "stdio", "http" or "sse". Many files leave it out: a server with a URL is an HTTP one.
    /// </summary>
    [NeonProperty('type'), NeonInclude(IncludeIf.NotEmpty)] Kind: string;

    [NeonInclude(IncludeIf.NotEmpty)] Command: string;
    [NeonInclude(IncludeIf.NotEmpty)] Args: TArray<string>;
    [NeonInclude(IncludeIf.NotEmpty)] Env: TDictionary<string, string>;
    [NeonInclude(IncludeIf.NotEmpty)] Cwd: string;

    [NeonInclude(IncludeIf.NotEmpty)] Url: string;
    [NeonInclude(IncludeIf.NotEmpty)] Headers: TDictionary<string, string>;

    constructor Create;
    destructor Destroy; override;

    /// <summary>
    ///   False for the HTTP+SSE transport of the first protocol revision, which the client does not
    ///   speak, and for an entry with neither a command nor a URL.
    /// </summary>
    function IsSupported: Boolean;

    /// <summary>
    ///   The same server as the explorer keeps it. A bearer token among the headers goes in its own
    ///   field.
    /// </summary>
    function ToSettings: TExplorerSettings;
  end;

  TClientServers = TObjectDictionary<string, TClientServer>;

  /// <summary>
  ///   A server with its name. The server is owned by the file it comes from.
  /// </summary>
  TNamedServer = record
    Name: string;
    Server: TClientServer;
  end;

  /// <summary>
  ///   What an import did, by the names of the servers.
  /// </summary>
  TImportedServers = record
    Added: TArray<string>;

    /// <summary>
    ///   Left out: there is a profile of that name already.
    /// </summary>
    Present: TArray<string>;

    /// <summary>
    ///   Left out: see TClientServer.IsSupported.
    /// </summary>
    Unsupported: TArray<string>;
  end;

  /// <summary>
  ///   The servers of a client. What else its file has is not read.
  /// </summary>
  TClientConfig = class(TJSONFile)
  public
    [NeonInclude(IncludeIf.NotEmpty)] McpServers: TClientServers;

    /// <summary>
    ///   The name VS Code gives to the same thing.
    /// </summary>
    [NeonInclude(IncludeIf.NotEmpty)] Servers: TClientServers;

    constructor Create;
    destructor Destroy; override;

    /// <summary>
    ///   All of them, sorted by name.
    /// </summary>
    function AllServers: TArray<TNamedServer>;
  end;

implementation

uses
  System.Generics.Defaults;

{ TClientServer }

constructor TClientServer.Create;
begin
  inherited;
  Env := TDictionary<string, string>.Create;
  Headers := TDictionary<string, string>.Create;
end;

destructor TClientServer.Destroy;
begin
  Headers.Free;
  Env.Free;
  inherited;
end;

class function TClientServer.Lines(AValues: TDictionary<string, string>): TArray<string>;
var
  LPair: TPair<string, string>;
begin
  Result := [];
  for LPair in AValues do
    Result := Result + [LPair.Key + '=' + LPair.Value];
  TArray.Sort<string>(Result);
end;

function TClientServer.IsSupported: Boolean;
begin
  Result := not SameText(Kind, 'sse') and ((Command <> '') or (Url <> ''));
end;

function TClientServer.ToSettings: TExplorerSettings;
const
  BEARER = 'Bearer ';
var
  LPair: TPair<string, string>;
  LHeaders: TDictionary<string, string>;
begin
  Result := TExplorerSettings.New;

  if Url = '' then
  begin
    Result.Transport := TExplorerTransport.Stdio;
    Result.Command := Command;
    Result.Arguments := Args;
    Result.Environment := Lines(Env);
    Result.WorkingDir := Cwd;
    Exit;
  end;

  Result.Transport := TExplorerTransport.HTTP;
  Result.URL := Url;
  LHeaders := TDictionary<string, string>.Create(Headers);
  try
    for LPair in Headers do
      if SameText(LPair.Key, 'Authorization') and LPair.Value.StartsWith(BEARER, True) then
      begin
        Result.Token := LPair.Value.Substring(Length(BEARER)).Trim;
        LHeaders.Remove(LPair.Key);
      end;
    Result.Headers := Lines(LHeaders);
  finally
    LHeaders.Free;
  end;
end;

{ TClientConfig }

constructor TClientConfig.Create;
begin
  inherited;
  McpServers := TClientServers.Create([doOwnsValues]);
  Servers := TClientServers.Create([doOwnsValues]);
end;

destructor TClientConfig.Destroy;
begin
  Servers.Free;
  McpServers.Free;
  inherited;
end;

function TClientConfig.AllServers: TArray<TNamedServer>;
var
  LServers: TClientServers;
  LPair: TPair<string, TClientServer>;
  LServer: TNamedServer;
begin
  Result := [];
  for LServers in TArray<TClientServers>.Create(McpServers, Servers) do
    for LPair in LServers do
      // A null is an entry with nothing in it
      if Assigned(LPair.Value) then
      begin
        LServer.Name := LPair.Key;
        LServer.Server := LPair.Value;
        Result := Result + [LServer];
      end;

  TArray.Sort<TNamedServer>(Result, TComparer<TNamedServer>.Construct(
    function(const ALeft, ARight: TNamedServer): Integer
    begin
      Result := CompareText(ALeft.Name, ARight.Name);
    end));
end;

end.
