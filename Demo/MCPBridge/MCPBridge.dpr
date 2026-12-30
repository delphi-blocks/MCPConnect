program MCPBridge;

{
  SmartCoreAI + MCPConnect: a SmartCoreAI chat agent calling the tools of a local MCP server.

  Every tool of the MCP server becomes a SmartCoreAI function tool (MCPConnect.SmartCoreAI.Bridge.pas); when the model
  calls one, the call goes to the server through TMCPClient, on this machine. The AI provider only sees the tool
  definitions and results.

  Needs RAD Studio 13 with SmartCoreAI 1.1, and the API key of the provider in its usual environment variable
  (ANTHROPIC_API_KEY for Claude, OPENAI_API_KEY, GEMINI_API_KEY; none for Ollama).

    MCPBridge.exe                                  the stdio demo server, Demo\MCPServerStdio.exe
    MCPBridge.exe --stdio "C:\Tools\server.exe"    any stdio server, by command line
    MCPBridge.exe --npx @modelcontextprotocol/server-everything
    MCPBridge.exe --url http://localhost:8080/mcp [--token secret]

    --driver Claude|OpenAI|Gemini|Ollama   default Claude
    --model <id>                           default: the driver's
    --prompt "<text>"                      one question and exit; otherwise an interactive loop
}

{$APPTYPE CONSOLE}

uses
  System.SysUtils,
  System.StrUtils,
  System.Classes,
  System.JSON,

  SmartCoreAI.Comp,
  SmartCoreAI.Driver.Claude,
  SmartCoreAI.Driver.OpenAI,
  SmartCoreAI.Driver.Gemini,
  SmartCoreAI.Driver.Ollama,

  JRPC.Client,
  JRPC.Connection,

  MCPConnect.Client,
  MCPConnect.Client.Transport.HTTP,
  MCPConnect.Client.Transport.Stdio,
  MCPConnect.SmartCoreAI.Bridge;

const
  OPENAI_DEFAULT_MODEL = 'gpt-5.4-mini';

type
  TOptions = record
    Stdio: string;
    Npx: string;
    URL: string;
    Token: string;
    Driver: string;
    Model: string;
    Prompt: string;
  end;

  /// <summary>
  ///   The agent's events: the bridge's OnConfigure, and a trace of every tool call.
  /// </summary>
  TAgentEvents = class
  private
    FBridge: TMCPToolBridge;
  public
    constructor Create(ABridge: TMCPToolBridge);

    procedure Configure(Sender: TObject; AContext: TAIAgentContext);

    procedure ToolCall(Sender: TObject; AContext: TAIToolContext);
  end;

{ TAgentEvents }

constructor TAgentEvents.Create(ABridge: TMCPToolBridge);
begin
  inherited Create;
  FBridge := ABridge;
end;

procedure TAgentEvents.Configure(Sender: TObject; AContext: TAIAgentContext);
begin
  FBridge.ConfigureContext(AContext);
end;

procedure TAgentEvents.ToolCall(Sender: TObject; AContext: TAIToolContext);
var
  LArgs: string;
begin
  if Assigned(AContext.Arguments) then
    LArgs := AContext.Arguments.ToJSON
  else
    LArgs := '{}';
  Writeln('  [tool] ', AContext.ToolName, ' ', LArgs);
end;

function ParseOptions: TOptions;
var
  LIndex: Integer;

  function Next: string;
  begin
    Inc(LIndex);
    if LIndex > ParamCount then
      raise Exception.CreateFmt('%s needs a value', [ParamStr(LIndex - 1)]);
    Result := ParamStr(LIndex);
  end;

begin
  Result := Default(TOptions);
  Result.Driver := 'Claude';
  LIndex := 1;
  while LIndex <= ParamCount do
  begin
    if SameText(ParamStr(LIndex), '--stdio') then
      Result.Stdio := Next
    else if SameText(ParamStr(LIndex), '--npx') then
      Result.Npx := Next
    else if SameText(ParamStr(LIndex), '--url') then
      Result.URL := Next
    else if SameText(ParamStr(LIndex), '--token') then
      Result.Token := Next
    else if SameText(ParamStr(LIndex), '--driver') then
      Result.Driver := Next
    else if SameText(ParamStr(LIndex), '--model') then
      Result.Model := Next
    else if SameText(ParamStr(LIndex), '--prompt') then
      Result.Prompt := Next
    else
      raise Exception.CreateFmt('Unknown option: %s', [ParamStr(LIndex)]);
    Inc(LIndex);
  end;

  // Default: the stdio demo server, built into Demo\, next to this program, by Demo\MCPServer\Stdio
  if (Result.Stdio = '') and (Result.Npx = '') and (Result.URL = '') then
    Result.Stdio := '"' + ExtractFilePath(ParamStr(0)) + 'MCPServerStdio.exe' + '"';
end;

function CreateClient(const AOptions: TOptions): TMCPClient;
var
  LMessage: IJRPCMessageTransport;
  LStreaming: IJRPCStreamingTransport;
begin
  if AOptions.URL <> '' then
  begin
    Writeln('MCP server: ', AOptions.URL);
    LStreaming := TMCPHTTPTransport.Create(AOptions.URL, AOptions.Token);
    Result := TMCPClient.Create(LStreaming);
  end
  else
  begin
    if AOptions.Npx <> '' then
    begin
      // npx is a batch file: the transport runs it through cmd /c
      Writeln('MCP server: npx -y ', AOptions.Npx);
      LMessage := TMCPStdioTransport.Create('npx', ['-y', AOptions.Npx]);
    end
    else
    begin
      Writeln('MCP server: ', AOptions.Stdio);
      LMessage := TMCPStdioTransport.Create(AOptions.Stdio);
    end;
    Result := TMCPClient.Create(LMessage);
  end;
  Result.CallTimeout := 120000;
end;

procedure Ask(AAgent: TAIChatAgent; const APrompt: string);
begin
  try
    AAgent.Execute(APrompt);
    if AAgent.LastErrorMessage <> '' then
      Writeln('ERROR: ', AAgent.LastErrorMessage)
    else
      Writeln('AI: ', AAgent.OutputText);
  except
    on E: Exception do
      Writeln('ERROR: ', E.ClassName, ': ', E.Message);
  end;
  Writeln;
end;

procedure Run;
var
  LOptions: TOptions;
  LConnection: TAIConnection;
  LAgent: TAIChatAgent;
  LBridge: TMCPToolBridge;
  LEvents: TAgentEvents;
  LLine: string;
begin
  LOptions := ParseOptions;

  LConnection := TAIConnection.Create(nil);
  LAgent := TAIChatAgent.Create(nil);
  LBridge := nil;
  LEvents := nil;
  try
    LBridge := TMCPToolBridge.Create(nil, CreateClient(LOptions));
    LBridge.Client.Connect;
    if LBridge.Client.IsLegacy then
      Writeln('  (pre-2026 server, legacy mode)');
    Writeln('  ', LBridge.AddTools(LAgent.Tools, 'mcp'), ' tools bridged');

    // A console has no message loop to synchronize the events with
    LConnection.SynchronizeEvents := False;
    LConnection.DriverName := LOptions.Driver;
    // The driver of Ollama ends the run with an error for an image in a tool result: its model gets a text instead
    LBridge.TakesImages := MatchText(LConnection.DriverName, ['Claude', 'OpenAI', 'Gemini']);
    if LOptions.Model <> '' then
      LAgent.Model := LOptions.Model
    else if SameText(LConnection.DriverName, 'OpenAI') then
      // The driver's default (gpt-5-nano) has been retired
      LAgent.Model := OPENAI_DEFAULT_MODEL
    else
      LAgent.Model := LConnection.Params.Model;
    Writeln('AI: ', LConnection.DriverName, ', ', LAgent.Model);

    LEvents := TAgentEvents.Create(LBridge);
    LAgent.Connection := LConnection;
    LAgent.AutoRegisterInvokables := False;
    LAgent.Instructions.Text := 'You are a helpful assistant. Use the tools when they can answer the question.';
    LAgent.OnConfigure := LEvents.Configure;
    LAgent.OnToolCall := LEvents.ToolCall;
    Writeln;

    if LOptions.Prompt <> '' then
    begin
      Writeln('You: ', LOptions.Prompt);
      Ask(LAgent, LOptions.Prompt);
      Exit;
    end;

    Writeln('Type /quit to exit.');
    while True do
    begin
      Write('You: ');
      Readln(LLine);
      if SameText(LLine.Trim, '/quit') then
        Break;
      if LLine.Trim <> '' then
        Ask(LAgent, LLine);
    end;
  finally
    // The agent first: it holds the tool items the bridge serves
    LAgent.Free;
    LConnection.Free;
    LBridge.Free;
    LEvents.Free;
  end;
end;

begin
  ReportMemoryLeaksOnShutdown := True;
  try
    Run;
  except
    on E: Exception do
    begin
      Writeln('FATAL: ', E.ClassName, ': ', E.Message);
      ExitCode := 1;
    end;
  end;
end.
