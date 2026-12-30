unit MCPBridge.Form.Main;

{
  SmartCoreAI + MCPConnect, VCL: a chat with an AI agent that calls the tools of local MCP servers.

  1. Pick an MCP server and press Connect: its tools are bridged to the agent (MCPConnect.SmartCoreAI.Bridge.pas)
     and listed. Connect as many servers as you like: each gets a bridge of its own, and a prefix that keeps its tool
     names apart.
     Disconnect removes the selected server and its tools only.
  2. Pick the AI provider; the API key comes from its environment variable unless one is typed.
  3. Ask. Every tool call is shown in the conversation; Cancel stops the run, the running tool included.

  AIConnection and AIChatAgent are the SmartCoreAI components on the form, with their events set in the designer;
  the bridged tools are added to AIChatAgent.Tools at run time. The agent runs on a thread of its own, and SmartCoreAI
  synchronizes its events with the main thread (AIConnection.SynchronizeEvents).
}

interface

uses
  System.SysUtils, System.Classes, System.Types, System.Generics.Collections,
  Vcl.Controls, Vcl.Forms, Vcl.StdCtrls, Vcl.ExtCtrls,

  SmartCoreAI.Types,
  SmartCoreAI.Comp,
  SmartCoreAI.Driver.Claude,
  SmartCoreAI.Driver.OpenAI,
  SmartCoreAI.Driver.Gemini,
  SmartCoreAI.Driver.Ollama,

  MCPConnect.SmartCoreAI.Bridge, System.JSON.Types, System.JSON, SmartCoreAI.Exceptions,
  SmartCoreAI.Mapping, SmartCoreAI.Driver.Models;

type
  TfrmMain = class(TForm)
    pnlTop: TPanel;
    lblServer: TLabel;
    cbServer: TComboBox;
    lblPrefix: TLabel;
    edPrefix: TEdit;
    lblToken: TLabel;
    edToken: TEdit;
    btnConnect: TButton;
    lblDriver: TLabel;
    cbDriver: TComboBox;
    lblModel: TLabel;
    edModel: TEdit;
    lblAPIKey: TLabel;
    edAPIKey: TEdit;
    pnlTools: TPanel;
    lblServers: TLabel;
    lbServers: TListBox;
    btnDisconnect: TButton;
    lblTools: TLabel;
    lbTools: TListBox;
    splTools: TSplitter;
    pnlChat: TPanel;
    mmHistory: TMemo;
    pnlPrompt: TPanel;
    mmPrompt: TMemo;
    pnlButtons: TPanel;
    btnSend: TButton;
    btnCancel: TButton;
    lblStatus: TLabel;
    AIConnection: TAIConnection;
    AIChatAgent: TAIChatAgent;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure btnConnectClick(Sender: TObject);
    procedure btnDisconnectClick(Sender: TObject);
    procedure lbServersClick(Sender: TObject);
    procedure cbDriverChange(Sender: TObject);
    procedure btnSendClick(Sender: TObject);
    procedure btnCancelClick(Sender: TObject);
    procedure mmPromptChange(Sender: TObject);
    procedure lbToolsClick(Sender: TObject);
    procedure AIChatAgentConfigure(Sender: TObject; AContext: TAIAgentContext);
    procedure AIChatAgentToolCall(Sender: TObject; AContext: TAIToolContext);
    procedure AIChatAgentStarted(Sender: TObject);
    procedure AIChatAgentPartial(Sender: TObject; const AText: string; AKind: TAIProgressKind);
    procedure AIChatAgentComplete(Sender: TObject; const AText: string; AKind: TAIProgressKind);
    procedure AIChatAgentError(Sender: TObject; AException: Exception);
    procedure AIChatAgentCancelled(Sender: TObject);
  private
    FBridges: TObjectList<TMCPToolBridge>;
    FAnswerStart: Integer;
    FClosing: Boolean;
    function DefaultPrefix(const AServer: string): string;
    procedure DisconnectAll;
    procedure ListTools;
    procedure AppendHistory(const AText: string);
    procedure SetCurrentAnswer(const AText: string);
    procedure EndTurn(const AText: string);
    procedure UpdateUI;
  end;

var
  frmMain: TfrmMain;

implementation

{$R *.dfm}

uses
  System.StrUtils,

  JRPC.Connection,

  MCPConnect.Client,
  MCPConnect.Client.Transport.HTTP,
  MCPConnect.Client.Transport.Stdio;

const
  NPX_PREFIX = 'npx ';
  OPENAI_DEFAULT_MODEL = 'gpt-5.4-mini';

function CreateClient(const AServer, AToken: string): TMCPClient;
var
  LMessage: IJRPCMessageTransport;
  LArgs: TArray<string>;
begin
  if AServer.StartsWith('http://', True) or AServer.StartsWith('https://', True) then
    Exit(TMCPClient.Create(TMCPHTTPTransport.Create(AServer, AToken)));

  if AServer.StartsWith(NPX_PREFIX, True) then
  begin
    // npx is a batch file: the transport runs it through cmd /c, with each argument quoted for it
    LArgs := AServer.Substring(Length(NPX_PREFIX)).Trim.Split([' '], TStringSplitOptions.ExcludeEmpty);
    LMessage := TMCPStdioTransport.Create('npx', LArgs);
  end
  else
    LMessage := TMCPStdioTransport.Create(AServer);

  Result := TMCPClient.Create(LMessage);
end;

{ TfrmMain }

procedure TfrmMain.FormCreate(Sender: TObject);
var
  LFileName: string;
begin
  FBridges := TObjectList<TMCPToolBridge>.Create(True);

  // The MCP Delphi demo server: Demo\MCPDelphi.exe, next to this program
  LFileName := ExtractFilePath(ParamStr(0)) + 'MCPDelphi.exe';
  if FileExists(LFileName) then
    cbServer.Items.Insert(0, '"' + LFileName + '"');

  // The stdio demo server: Demo\MCPServerStdio.exe, next to this program
  LFileName := ExtractFilePath(ParamStr(0)) + 'MCPServerStdio.exe';
  if FileExists(LFileName) then
    cbServer.Items.Insert(0, '"' + LFileName + '"');

  cbServer.ItemIndex := 0;

  // The provider set on AIConnection at design time
  cbDriver.ItemIndex := cbDriver.Items.IndexOf(AIConnection.DriverName);
  if cbDriver.ItemIndex < 0 then
    cbDriver.ItemIndex := 0;
  cbDriverChange(nil);
  UpdateUI;
end;

procedure TfrmMain.FormDestroy(Sender: TObject);
begin
  DisconnectAll;
  FBridges.Free;
end;

procedure TfrmMain.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  CanClose := AIChatAgent.IsReady;
  if not CanClose then
  begin
    // The run has to stop first; the form closes from its terminal event
    FClosing := True;
    AIChatAgent.Cancel;
  end;
end;

function TfrmMain.DefaultPrefix(const AServer: string): string;
var
  LName: string;
  LChar: Char;
  LBridge: TMCPToolBridge;
  LTaken: Boolean;
  LIndex: Integer;
  LWords: TArray<string>;
begin
  // A short name for the server: the host of a URL, the package of npx, the file name of a command
  LName := AServer.Trim;
  if LName.StartsWith('http://', True) or LName.StartsWith('https://', True) then
  begin
    LName := LName.Substring(LName.IndexOf('//') + 2);
    LName := LName.Split(['/', ':'])[0];
  end
  else if LName.StartsWith(NPX_PREFIX, True) then
  begin
    // The package, the first word that is no option, without its scope: "-y @scope/server-name" -> "server-name"
    LWords := LName.Substring(Length(NPX_PREFIX)).Split([' '], TStringSplitOptions.ExcludeEmpty);
    LName := '';
    for LIndex := 0 to High(LWords) do
      if not LWords[LIndex].StartsWith('-') then
      begin
        LName := LWords[LIndex];
        Break;
      end;
    LName := LName.Substring(LName.LastIndexOf('/') + 1);
  end
  else
  begin
    if LName.StartsWith('"') then
      LName := LName.Substring(1).Split(['"'])[0]
    else
      LName := LName.Split([' '])[0];
    LName := ChangeFileExt(ExtractFileName(LName), '');
  end;

  Result := '';
  for LChar in LName.ToLower do
    if CharInSet(LChar, ['a'..'z', '0'..'9']) then
      Result := Result + LChar
    else if not Result.EndsWith('_') then
      Result := Result + '_';
  Result := Copy(Result.Trim(['_']), 1, 16);
  if Result = '' then
    Result := 'mcp';

  // Unique among the connected servers: two servers on localhost become localhost and localhost2
  LName := Result;
  LIndex := 1;
  repeat
    LTaken := False;
    for LBridge in FBridges do
      if SameText(LBridge.Prefix, Result) then
        LTaken := True;
    if LTaken then
    begin
      Inc(LIndex);
      Result := LName + LIndex.ToString;
    end;
  until not LTaken;
end;

procedure TfrmMain.DisconnectAll;
var
  LBridge: TMCPToolBridge;
begin
  // The agent holds the tool items the bridges serve
  for LBridge in FBridges do
    LBridge.RemoveTools(AIChatAgent.Tools);
  FBridges.Clear;
  lbServers.Clear;
  ListTools;
end;

procedure TfrmMain.ListTools;
var
  LIndex: Integer;
  LTool: TAIFunctionTool;
  LServers: Integer;
begin
  lbTools.Items.BeginUpdate;
  try
    lbTools.Clear;
    for LIndex := 0 to AIChatAgent.Tools.Functions.Count - 1 do
    begin
      LTool := AIChatAgent.Tools.Functions[LIndex];
      lbTools.Items.AddObject(LTool.Name, LTool);
    end;
  finally
    lbTools.Items.EndUpdate;
  end;

  LServers := FBridges.Count;
  if LServers = 0 then
    lblStatus.Caption := 'Not connected'
  else
    lblStatus.Caption := Format('%d server(s), %d tools', [LServers, lbTools.Count]);
end;

procedure TfrmMain.btnConnectClick(Sender: TObject);
var
  LBridge: TMCPToolBridge;
  LServer: string;
  LPrefix: string;
  LCount: Integer;
  LNote: string;
begin
  LServer := Trim(cbServer.Text);
  LPrefix := Trim(edPrefix.Text);
  if LPrefix = '' then
    LPrefix := DefaultPrefix(LServer);
  // A shared prefix would work, but every clashing name would end in a hash: one prefix per server
  for LBridge in FBridges do
    if SameText(LBridge.Prefix, LPrefix) then
    begin
      AppendHistory(Format('[MCP] The prefix "%s" is already used by another server' + sLineBreak + sLineBreak, [LPrefix]));
      Exit;
    end;

  Screen.Cursor := crHourGlass;
  try
    LBridge := TMCPToolBridge.Create(nil, CreateClient(LServer, Trim(edToken.Text)));
    try
      LBridge.Client.Connect;
      // Raises, adding nothing, when a name clashes with the tools of the servers already connected
      LCount := LBridge.AddTools(AIChatAgent.Tools, LPrefix);
    except
      on E: Exception do
      begin
        LBridge.RemoveTools(AIChatAgent.Tools);
        LBridge.Free;
        AppendHistory('[MCP] ' + LServer + ': ' + E.Message + sLineBreak + sLineBreak);
        Exit;
      end;
    end;
    FBridges.Add(LBridge);
  finally
    Screen.Cursor := crDefault;
    UpdateUI;
  end;

  if LBridge.Client.IsLegacy then
    LNote := ', pre-2026 server'
  else
    LNote := '';
  lbServers.ItemIndex := lbServers.Items.AddObject(
    Format('%s: %s (%d tools%s)', [LPrefix, LServer, LCount, LNote]), LBridge);
  edPrefix.Clear;
  ListTools;
  UpdateUI;
end;

procedure TfrmMain.btnDisconnectClick(Sender: TObject);
var
  LIndex: Integer;
  LBridge: TMCPToolBridge;
begin
  LIndex := lbServers.ItemIndex;
  if LIndex < 0 then
    Exit;
  LBridge := lbServers.Items.Objects[LIndex] as TMCPToolBridge;
  // Its tools first: their OnExecute points at the bridge
  LBridge.RemoveTools(AIChatAgent.Tools);
  lbServers.Items.Delete(LIndex);
  FBridges.Remove(LBridge);
  ListTools;
  UpdateUI;
end;

procedure TfrmMain.lbServersClick(Sender: TObject);
begin
  UpdateUI;
end;

procedure TfrmMain.cbDriverChange(Sender: TObject);
begin
  AIConnection.DriverName := cbDriver.Text;
  // The driver's default model, but for OpenAI, whose default (gpt-5-nano) has been retired
  if SameText(cbDriver.Text, 'OpenAI') then
    edModel.Text := OPENAI_DEFAULT_MODEL
  else
    edModel.Text := AIConnection.Params.Model;
end;

procedure TfrmMain.lbToolsClick(Sender: TObject);
var
  LIndex: Integer;
  LTool: TAICustomTool;
  LBridge: TMCPToolBridge;
  LMCPName: string;
begin
  LIndex := lbTools.ItemIndex;
  if LIndex < 0 then
    Exit;
  LTool := lbTools.Items.Objects[LIndex] as TAICustomTool;
  lbTools.Hint := LTool.Description;
  // The name on the server: it differs when the bridge had to clean or shorten it
  for LBridge in FBridges do
    if LBridge.TryGetMCPName(LTool, LMCPName) then
      lbTools.Hint := Format('MCP tool "%s" of %s'#13#10'%s', [LMCPName, LBridge.Prefix, LTool.Description]);
end;

procedure TfrmMain.mmPromptChange(Sender: TObject);
begin
  UpdateUI;
end;

procedure TfrmMain.btnSendClick(Sender: TObject);
var
  LBridge: TMCPToolBridge;
begin
  AIConnection.DriverName := cbDriver.Text;
  // The driver of Ollama ends the run with an error for an image in a tool result: its model gets a text instead
  for LBridge in FBridges do
    LBridge.TakesImages := MatchText(AIConnection.DriverName, ['Claude', 'OpenAI', 'Gemini']);
  if Trim(edAPIKey.Text) <> '' then
    AIConnection.Params.APIKey := Trim(edAPIKey.Text);
  AIChatAgent.Model := Trim(edModel.Text);
  AIChatAgent.Prompt := mmPrompt.Text;

  if mmHistory.Lines.Count > 0 then
    AppendHistory(sLineBreak);
  AppendHistory('You:' + sLineBreak + AIChatAgent.Prompt + sLineBreak + sLineBreak + 'AI:' + sLineBreak);
  FAnswerStart := mmHistory.GetTextLen;
  mmPrompt.Clear;

  TThread.CreateAnonymousThread(
    procedure
    begin
      AIChatAgent.Execute;
    end).Start;
end;

procedure TfrmMain.btnCancelClick(Sender: TObject);
begin
  AIChatAgent.Cancel;
end;

procedure TfrmMain.AppendHistory(const AText: string);
begin
  mmHistory.SelStart := mmHistory.GetTextLen;
  mmHistory.SelLength := 0;
  mmHistory.SelText := AdjustLineBreaks(AText);
end;

procedure TfrmMain.SetCurrentAnswer(const AText: string);
begin
  mmHistory.SelStart := FAnswerStart;
  mmHistory.SelLength := mmHistory.GetTextLen - FAnswerStart;
  mmHistory.SelText := AdjustLineBreaks(AText);
end;

procedure TfrmMain.EndTurn(const AText: string);
begin
  SetCurrentAnswer(AText);
  AppendHistory(sLineBreak);
  UpdateUI;
  if FClosing then
    // Not from inside the agent's event: the run is still unwinding
    TThread.ForceQueue(nil,
      procedure
      begin
        Close;
      end)
  else
    mmPrompt.SetFocus;
end;

procedure TfrmMain.UpdateUI;
var
  LReady: Boolean;
begin
  LReady := AIChatAgent.IsReady;
  btnSend.Enabled := LReady and (FBridges.Count > 0) and (Trim(mmPrompt.Text) <> '');
  btnCancel.Enabled := not LReady;
  // The tool list changes only between runs
  btnConnect.Enabled := LReady;
  btnDisconnect.Enabled := LReady and (lbServers.ItemIndex >= 0);
  cbServer.Enabled := LReady;
  cbDriver.Enabled := LReady;
  edModel.Enabled := LReady;
end;

procedure TfrmMain.AIChatAgentConfigure(Sender: TObject; AContext: TAIAgentContext);
var
  LBridge: TMCPToolBridge;
begin
  // Each bridge turns off strict mode on its own tools only
  for LBridge in FBridges do
    LBridge.ConfigureContext(AContext);
end;

procedure TfrmMain.AIChatAgentToolCall(Sender: TObject; AContext: TAIToolContext);
var
  LLine: string;
begin
  if Assigned(AContext.Arguments) then
    LLine := AContext.Arguments.ToJSON
  else
    LLine := '{}';
  LLine := '  [tool] ' + AContext.ToolName + ' ' + LLine + sLineBreak;

  // Kept out of the answer, which SetCurrentAnswer rewrites at the end: the line goes just before it
  mmHistory.SelStart := FAnswerStart;
  mmHistory.SelLength := 0;
  mmHistory.SelText := LLine;
  Inc(FAnswerStart, Length(LLine));
end;

procedure TfrmMain.AIChatAgentStarted(Sender: TObject);
begin
  UpdateUI;
end;

procedure TfrmMain.AIChatAgentPartial(Sender: TObject; const AText: string; AKind: TAIProgressKind);
begin
  if AKind in [TAIProgressKind.ContentStarted, TAIProgressKind.Content] then
    AppendHistory(AText);
end;

procedure TfrmMain.AIChatAgentComplete(Sender: TObject; const AText: string; AKind: TAIProgressKind);
begin
  EndTurn(AText + sLineBreak);
end;

procedure TfrmMain.AIChatAgentError(Sender: TObject; AException: Exception);
begin
  EndTurn('[Error] ' + AException.Message + sLineBreak);
end;

procedure TfrmMain.AIChatAgentCancelled(Sender: TObject);
begin
  EndTurn('[Cancelled]' + sLineBreak);
end;

end.
