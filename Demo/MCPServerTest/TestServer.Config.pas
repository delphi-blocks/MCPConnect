unit TestServer.Config;

{$SCOPEDENUMS ON}

interface

uses
  System.SysUtils,

  MCPConnect.MCP.Server;

type
  /// <summary>
  ///   What the command line turns on.
  /// </summary>
  TTestOptions = record
    /// <summary>
    ///   How many items a page of a list has; 0 sends the lists whole.
    /// </summary>
    PageSize: Integer;

    /// <summary>
    ///   The bearer token HTTP requests must carry; empty asks for none.
    /// </summary>
    Token: string;

    /// <summary>
    ///   Whether the initialize handshake of the revisions before 2026-07-28 is answered.
    /// </summary>
    Legacy: Boolean;

    class function FromCommandLine: TTestOptions; static;

    /// <summary>
    ///   The options as one line, without the token itself.
    /// </summary>
    function ToString: string;
  end;

  TServerConfigurator = class
  public
    class procedure ConfigureServer(AServer: TMCPServer; const AOptions: TTestOptions);
  end;

implementation

uses
  MCPConnect.Configuration.MCP,
  MCPConnect.Configuration.Auth,
  MCPConnect.Configuration.Legacy,

  TestServer.Features,
  TestServer.Tools,
  TestServer.Tools.Ask;

{ TTestOptions }

class function TTestOptions.FromCommandLine: TTestOptions;
var
  LValue: string;
begin
  Result := Default(TTestOptions);

  if FindCmdLineSwitch('page', LValue, True, [clstValueNextParam]) then
    if not TryStrToInt(LValue, Result.PageSize) or (Result.PageSize < 1) then
      raise EArgumentException.CreateFmt('-page %s: a number from 1 up is expected', [LValue]);

  if FindCmdLineSwitch('token', LValue, True, [clstValueNextParam]) then
    Result.Token := LValue;

  Result.Legacy := FindCmdLineSwitch('legacy', True);
end;

function TTestOptions.ToString: string;
begin
  if PageSize > 0 then
    Result := Format('pages of %d', [PageSize])
  else
    Result := 'whole lists';

  if not Token.IsEmpty then
    Result := Result + ', bearer token';

  if Legacy then
    Result := Result + ', older clients too';
end;

{ TServerConfigurator }

class procedure TServerConfigurator.ConfigureServer(AServer: TMCPServer; const AOptions: TTestOptions);
var
  LConfig: IMCPConfig;
begin
  LConfig := AServer.Plugin.Configure<IMCPConfig>;
  LConfig
    .Server
      .SetName('test-server')
      .SetVersion('1.0.0')
      .SetDescription('A server to test MCP clients with')
      .SetInstructions(
        'Every tool, resource and prompt here exists to exercise one feature of an MCP client. The prefix of a tool ' +
        'names the feature: slow, log, content, error, params, ask, change, sloppy.')
    .BackToMCP
    .Tools
      .RegisterClass(TSlowTools)
      .RegisterClass(TLogTools)
      .RegisterClass(TContentTools)
      .RegisterClass(TErrorTools)
      .RegisterClass(TParamTools)
      .RegisterClass(TAskTools)
      .RegisterClass(TChangeTools)
      .RegisterClass(TSloppyTools)
    .BackToMCP
    .Resources
      .RegisterClass(TTestResources)
    .BackToMCP
    .Prompts
      .RegisterClass(TTestPrompts)
    .BackToMCP
    .Completions
      .RegisterClass(TTestResources)
      .RegisterClass(TTestPrompts)
    .BackToMCP;

  TParamTools.WriteOptionalSchema(LConfig.Tools);
  TSloppyTools.WriteOutputSchemas(LConfig.Tools);

  if AOptions.PageSize > 0 then
    LConfig.Server.SetPageSize(AOptions.PageSize);

  LConfig.ApplyConfig;

  if not AOptions.Token.IsEmpty then
    AServer.Plugin.Configure<IAuthTokenConfig>
      .SetToken(AOptions.Token)
    .ApplyConfig;

  if AOptions.Legacy then
    AServer.Plugin.Configure<IMCPLegacyConfig>
      .SetEnabled(True)
    .ApplyConfig;
end;

end.
