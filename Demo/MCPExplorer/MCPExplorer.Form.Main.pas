unit MCPExplorer.Form.Main;

{
  The explorer's only form. The controls are all in the .dfm; this unit fills them
  and never creates one.

  Everything that talks to the server goes through RunWork, which runs it on a
  worker thread and comes back to the main thread when it ends. One work runs at a
  time. One that replaces the connection's lists clears them on screen before it
  starts, so the form never looks at them meanwhile; a tool call leaves them alone.
}

interface

uses
  System.SysUtils, System.Classes, System.Actions, System.Generics.Collections,
  Vcl.Controls, Vcl.Forms, Vcl.StdCtrls, Vcl.ExtCtrls, Vcl.ComCtrls, Vcl.ActnList, Vcl.Dialogs,

  MCPConnect.Client,
  MCPConnect.MCP.Types.Tool,
  MCPConnect.MCP.Types.Tools,

  MCPExplorer.Connection,
  MCPExplorer.Traffic;

type
  /// <summary>
  ///   Called on the main thread when a work ends; AError is nil when it succeeded.
  /// </summary>
  TWorkDoneProc = reference to procedure(AError: Exception);

  TfrmMain = class(TForm)
    pnlConnection: TPanel;
    pcTransport: TPageControl;
    tsHTTP: TTabSheet;
    lblURL: TLabel;
    lblToken: TLabel;
    lblHeaders: TLabel;
    edtURL: TEdit;
    edtToken: TEdit;
    memHeaders: TMemo;
    tsStdio: TTabSheet;
    lblCommand: TLabel;
    lblWorkingDir: TLabel;
    lblArguments: TLabel;
    lblEnvironment: TLabel;
    edtCommand: TEdit;
    btnBrowse: TButton;
    edtWorkingDir: TEdit;
    memArguments: TMemo;
    memEnvironment: TMemo;
    pnlActions: TPanel;
    lblProtocol: TLabel;
    lblTimeout: TLabel;
    cbbProtocol: TComboBox;
    edtTimeout: TEdit;
    btnConnect: TButton;
    btnDisconnect: TButton;
    btnRefresh: TButton;
    btnCancel: TButton;
    pcMain: TPageControl;
    tsServer: TTabSheet;
    lvServer: TListView;
    splServer: TSplitter;
    pnlInstructions: TPanel;
    lblInstructions: TLabel;
    memInstructions: TMemo;
    tsTools: TTabSheet;
    lvTools: TListView;
    splTools: TSplitter;
    pnlTool: TPanel;
    memToolInfo: TMemo;
    splToolInfo: TSplitter;
    pcTool: TPageControl;
    tsToolParams: TTabSheet;
    lvToolParams: TListView;
    tsToolJSON: TTabSheet;
    memToolJSON: TMemo;
    tsToolCall: TTabSheet;
    memToolArguments: TMemo;
    splToolCall: TSplitter;
    pnlToolCall: TPanel;
    lblToolLeftOut: TLabel;
    btnToolCall: TButton;
    btnToolReset: TButton;
    memToolResult: TMemo;
    tsResources: TTabSheet;
    lvResources: TListView;
    splResources: TSplitter;
    pnlResource: TPanel;
    memResourceInfo: TMemo;
    splResourceInfo: TSplitter;
    pcResource: TPageControl;
    tsResourceJSON: TTabSheet;
    memResourceJSON: TMemo;
    tsPrompts: TTabSheet;
    lvPrompts: TListView;
    splPrompts: TSplitter;
    pnlPrompt: TPanel;
    memPromptInfo: TMemo;
    splPromptInfo: TSplitter;
    pcPrompt: TPageControl;
    tsPromptArgs: TTabSheet;
    lvPromptArgs: TListView;
    tsPromptJSON: TTabSheet;
    memPromptJSON: TMemo;
    tsChecks: TTabSheet;
    lvChecks: TListView;
    tsTraffic: TTabSheet;
    pnlTrafficBar: TPanel;
    lblTrafficFilter: TLabel;
    edtTrafficFilter: TEdit;
    chkTrafficFollow: TCheckBox;
    btnTrafficClear: TButton;
    btnTrafficSave: TButton;
    lvTraffic: TListView;
    splTraffic: TSplitter;
    memTraffic: TMemo;
    tsLog: TTabSheet;
    memLog: TMemo;
    sbStatus: TStatusBar;
    aclMain: TActionList;
    actConnect: TAction;
    actDisconnect: TAction;
    actRefresh: TAction;
    actCancel: TAction;
    actToolCall: TAction;
    actToolReset: TAction;
    actTrafficClear: TAction;
    actTrafficSave: TAction;
    dlgCommand: TOpenDialog;
    dlgTraffic: TSaveDialog;
    tmrCancel: TTimer;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure btnBrowseClick(Sender: TObject);
    procedure actConnectExecute(Sender: TObject);
    procedure actDisconnectExecute(Sender: TObject);
    procedure actRefreshExecute(Sender: TObject);
    procedure actCancelExecute(Sender: TObject);
    procedure tmrCancelTimer(Sender: TObject);
    procedure lvToolsSelectItem(Sender: TObject; Item: TListItem; Selected: Boolean);
    procedure memToolArgumentsChange(Sender: TObject);
    procedure actToolCallExecute(Sender: TObject);
    procedure actToolResetExecute(Sender: TObject);
    procedure lvResourcesSelectItem(Sender: TObject; Item: TListItem; Selected: Boolean);
    procedure lvPromptsSelectItem(Sender: TObject; Item: TListItem; Selected: Boolean);
    procedure lvChecksCustomDrawItem(Sender: TCustomListView; Item: TListItem; State: TCustomDrawState;
      var DefaultDraw: Boolean);
    procedure lvChecksDblClick(Sender: TObject);
    procedure lvTrafficData(Sender: TObject; Item: TListItem);
    procedure lvTrafficSelectItem(Sender: TObject; Item: TListItem; Selected: Boolean);
    procedure lvTrafficCustomDrawItem(Sender: TCustomListView; Item: TListItem; State: TCustomDrawState;
      var DefaultDraw: Boolean);
    procedure edtTrafficFilterChange(Sender: TObject);
    procedure actTrafficClearExecute(Sender: TObject);
    procedure actTrafficSaveExecute(Sender: TObject);
  private
    FConnection: TExplorerConnection;
    FWorker: TThread;
    FWorkDone: TWorkDoneProc;
    FBusy: Boolean;
    FClosing: Boolean;
    FTraffic: TTrafficLog;

    /// <summary>
    ///   The tool in the Call tab, nil when there is none. Owned by the connection.
    /// </summary>
    FCallTool: TMCPTool;

    /// <summary>
    ///   The arguments the user has edited, by tool name: they are there again when the tool is
    ///   selected again.
    /// </summary>
    FArguments: TDictionary<string, string>;

    /// <summary>
    ///   The number of the traffic entry in the details, 0 when there is none.
    /// </summary>
    FTrafficShown: Integer;

    procedure RunWork(const AStatus: string; const AWork: TProc; const ADone: TWorkDoneProc);
    procedure WorkTerminated(Sender: TObject);
    procedure StartCancel;

    function ReadSettings: TExplorerSettings;
    procedure UpdateControls;
    procedure SetStatus(const AText: string);
    procedure Log(const AMessage: string);
    procedure ReportError(const AAction: string; AError: Exception);

    procedure SetCallTool(ATool: TMCPTool);
    procedure ShowCallResult(const AName: string; AResult: TCallToolResult; AElapsedMs: Int64; AError: Exception);

    procedure Trace(const AEvent: TMCPTraceEvent);
    procedure ShowTraffic;
    procedure RestoreTrafficSelection;

    procedure ClearViews;
    procedure ShowConnection;
    procedure ShowServer;
    procedure ShowTools;
    procedure ShowResources;
    procedure ShowPrompts;
    procedure ShowChecks;
    function ShowSections(ATab: TTabSheet; AInfo: TMemo; const ATitle: string; const ASections: array of TExplorerSection;
      ACount: Integer): Boolean;
  end;

var
  frmMain: TfrmMain;

implementation

{$R *.dfm}

uses
  Winapi.Windows, Winapi.Messages, System.Diagnostics, System.JSON, Vcl.Graphics,

  Neon.Core.Nullables,

  MCPConnect.MCP.Types.Base,
  MCPConnect.MCP.Types.Resources,
  MCPConnect.MCP.Types.Prompts,

  MCPExplorer.Checks,
  MCPExplorer.Describe,
  MCPExplorer.ToolCall;

const
  NOT_DECLARED = 'not declared';

/// <summary>
///   Adds a row: the first value is the item's caption, the others its columns. AData is what the row
///   stands for, owned by the connection.
/// </summary>
procedure AddRow(AListView: TListView; const AValues: array of string; AData: TObject = nil);
var
  LItem: TListItem;
  LIndex: Integer;
begin
  LItem := AListView.Items.Add;
  LItem.Data := AData;
  LItem.Caption := AValues[0];
  for LIndex := 1 to High(AValues) do
    LItem.SubItems.Add(AValues[LIndex]);
end;

/// <summary>
///   AText on one line, for a list column.
/// </summary>
function OneLine(const AText: string): string;
begin
  Result := AText.Replace(#13, '').Replace(#10, ' ');
end;

/// <summary>
///   The lines of AMemo, without the blank ones.
/// </summary>
function MemoLines(AMemo: TMemo): TArray<string>;
var
  LLine: string;
begin
  Result := [];
  for LLine in AMemo.Lines do
    if LLine.Trim <> '' then
      Result := Result + [LLine.Trim];
end;

procedure SelectFirstItem(AListView: TListView);
begin
  if AListView.Items.Count > 0 then
    AListView.Items[0].Selected := True;
end;

{ TfrmMain }

procedure TfrmMain.FormCreate(Sender: TObject);
begin
  FTraffic := TTrafficLog.Create;
  FArguments := TDictionary<string, string>.Create;
  ShowTraffic;
  UpdateControls;
  SetStatus('Not connected');
end;

procedure TfrmMain.FormDestroy(Sender: TObject);
begin
  // FormCloseQuery has already ended the work and the connection
  FWorker.Free;
  FConnection.Free;
  FArguments.Free;
  FTraffic.Free;
end;

procedure TfrmMain.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  CanClose := not FBusy and not Assigned(FConnection);
  if CanClose then
    Exit;

  // The connection is ended in the background too, as a stdio server is given time to exit. Each
  // step that ends posts another WM_CLOSE (WorkTerminated), until nothing is left to end.
  FClosing := True;
  if FBusy then
    StartCancel
  else
    actDisconnectExecute(nil);
end;

procedure TfrmMain.RunWork(const AStatus: string; const AWork: TProc; const ADone: TWorkDoneProc);
begin
  // The previous one, which has ended
  FreeAndNil(FWorker);

  FBusy := True;
  FWorkDone := ADone;
  SetStatus(AStatus);
  UpdateControls;

  FWorker := TThread.CreateAnonymousThread(AWork);
  FWorker.FreeOnTerminate := False;
  FWorker.OnTerminate := WorkTerminated;
  FWorker.Start;
end;

procedure TfrmMain.WorkTerminated(Sender: TObject);
begin
  // On the main thread. The log lines the worker queued were delivered before this call.
  tmrCancel.Enabled := False;
  FBusy := False;
  try
    FWorkDone(FWorker.FatalException as Exception);
  finally
    FWorkDone := nil;
    UpdateControls;
    if FClosing then
      PostMessage(Handle, WM_CLOSE, 0, 0);
  end;
end;

procedure TfrmMain.StartCancel;
begin
  // Repeated until the work ends: see TExplorerConnection.Cancel
  tmrCancel.Enabled := True;
  SetStatus('Cancelling...');
  FConnection.Cancel;
end;

procedure TfrmMain.tmrCancelTimer(Sender: TObject);
begin
  if FBusy and Assigned(FConnection) then
    FConnection.Cancel;
end;

procedure TfrmMain.UpdateControls;
var
  LConnected, LIdle: Boolean;
begin
  LIdle := not FBusy and not FClosing;
  LConnected := Assigned(FConnection);

  actConnect.Enabled := LIdle and not LConnected;
  actDisconnect.Enabled := LIdle and LConnected;
  actRefresh.Enabled := LIdle and LConnected;
  actCancel.Enabled := FBusy and not FClosing;

  actToolCall.Enabled := LIdle and LConnected and Assigned(FCallTool);
  actToolReset.Enabled := Assigned(FCallTool);
  memToolArguments.ReadOnly := not Assigned(FCallTool);

  // What the connection was opened with stays readable, not editable
  pcTransport.Enabled := actConnect.Enabled;
  cbbProtocol.Enabled := actConnect.Enabled;
  edtTimeout.Enabled := actConnect.Enabled;
end;

procedure TfrmMain.SetStatus(const AText: string);
begin
  sbStatus.SimpleText := ' ' + AText;
end;

procedure TfrmMain.Log(const AMessage: string);
var
  LLine: string;
begin
  LLine := FormatDateTime('hh:nn:ss.zzz', Now) + '  ' + AdjustLineBreaks(AMessage, tlbsCRLF);

  // Called from the worker, or from the thread that reads a stdio server
  if TThread.CurrentThread.ThreadID = MainThreadID then
    memLog.Lines.Add(LLine)
  else
    TThread.Queue(nil,
      procedure
      begin
        memLog.Lines.Add(LLine);
      end);
end;

procedure TfrmMain.ReportError(const AAction: string; AError: Exception);
begin
  if AError is EMCPClientCancelledError then
  begin
    Log(AAction + ' cancelled');
    SetStatus(AAction + ' cancelled');
    Exit;
  end;

  Log(Format('%s failed: %s: %s', [AAction, AError.ClassName, AError.Message]));
  SetStatus(AAction + ' failed: see the log');
  pcMain.ActivePage := tsLog;
end;

function TfrmMain.ReadSettings: TExplorerSettings;
begin
  Result := Default(TExplorerSettings);

  if pcTransport.ActivePage = tsStdio then
    Result.Transport := TExplorerTransport.Stdio
  else
    Result.Transport := TExplorerTransport.HTTP;

  // The items are in the order of the enumeration
  Result.Protocol := TMCPClientProtocol(cbbProtocol.ItemIndex);
  Result.Timeout := StrToIntDef(edtTimeout.Text, 30) * 1000;

  Result.URL := Trim(edtURL.Text);
  Result.Token := Trim(edtToken.Text);
  Result.Headers := MemoLines(memHeaders);

  Result.Command := Trim(edtCommand.Text).DeQuotedString('"');
  Result.Arguments := MemoLines(memArguments);
  Result.Environment := MemoLines(memEnvironment);
  Result.WorkingDir := Trim(edtWorkingDir.Text);
end;

procedure TfrmMain.btnBrowseClick(Sender: TObject);
begin
  if dlgCommand.Execute then
    edtCommand.Text := dlgCommand.FileName;
end;

procedure TfrmMain.actConnectExecute(Sender: TObject);
begin
  ClearViews;
  // Another server may have a tool of the same name
  FArguments.Clear;
  FConnection := TExplorerConnection.Create(ReadSettings, Log, Trace);

  RunWork('Connecting...',
    procedure
    begin
      FConnection.Open;
    end,
    procedure(AError: Exception)
    begin
      if Assigned(AError) then
      begin
        FreeAndNil(FConnection);
        ReportError('Connection', AError);
      end
      else
        ShowConnection;
    end);
end;

procedure TfrmMain.actRefreshExecute(Sender: TObject);
begin
  ClearViews;

  RunWork('Loading...',
    procedure
    begin
      FConnection.Load;
    end,
    procedure(AError: Exception)
    begin
      // Still connected, with the lists loaded so far
      ShowConnection;
      if Assigned(AError) then
        ReportError('Refresh', AError);
    end);
end;

procedure TfrmMain.actDisconnectExecute(Sender: TObject);
begin
  ClearViews;

  RunWork('Disconnecting...',
    procedure
    begin
      FConnection.Close;
    end,
    procedure(AError: Exception)
    begin
      FreeAndNil(FConnection);
      Log('Disconnected');
      SetStatus('Not connected');
      if Assigned(AError) then
        ReportError('Disconnection', AError);
    end);
end;

procedure TfrmMain.actCancelExecute(Sender: TObject);
begin
  StartCancel;
end;

procedure TfrmMain.ClearViews;
begin
  lvServer.Items.Clear;
  memInstructions.Clear;

  // Clearing a list does not always tell that the selected item went away, so the details are
  // cleared here too
  lvTools.Items.Clear;
  memToolInfo.Clear;
  lvToolParams.Items.Clear;
  memToolJSON.Clear;
  SetCallTool(nil);

  lvResources.Items.Clear;
  memResourceInfo.Clear;
  memResourceJSON.Clear;

  lvPrompts.Items.Clear;
  memPromptInfo.Clear;
  lvPromptArgs.Items.Clear;
  memPromptJSON.Clear;

  tsTools.Caption := 'Tools';
  tsResources.Caption := 'Resources';
  tsPrompts.Caption := 'Prompts';

  lvChecks.Items.Clear;
  tsChecks.Caption := 'Checks';
end;

procedure TfrmMain.ShowConnection;
begin
  ShowServer;
  ShowTools;
  ShowResources;
  ShowPrompts;
  ShowChecks;

  SetStatus(Format('Connected to %s %s',
    [FConnection.Client.ServerInfo.Name, FConnection.Client.ServerInfo.Version]));
end;

procedure TfrmMain.ShowServer;

  procedure AddFlag(const AName: string; const AValue: NullBoolean);
  begin
    if AValue.HasValue then
      AddRow(lvServer, [AName, TDescribe.YesNo(AValue.Value)])
    else
      AddRow(lvServer, [AName, NOT_DECLARED]);
  end;

  procedure AddNames(const AName, ANames: string);
  begin
    if ANames <> '' then
      AddRow(lvServer, [AName, ANames])
    else
      AddRow(lvServer, [AName, NOT_DECLARED]);
  end;

var
  LClient: TMCPClient;
begin
  LClient := FConnection.Client;

  lvServer.Items.BeginUpdate;
  try
    AddRow(lvServer, ['Name', LClient.ServerInfo.Name]);
    AddRow(lvServer, ['Version', LClient.ServerInfo.Version]);
    AddRow(lvServer, ['Description', OneLine(LClient.ServerInfo.Description.GetValueOrDefault(''))]);

    AddRow(lvServer, ['Protocol version', LClient.ProtocolVersion]);
    if LClient.IsLegacy then
      AddRow(lvServer, ['Handshake', 'initialize (pre-2026)'])
    else
      AddRow(lvServer, ['Handshake', 'server/discover']);

    if FConnection.Settings.Transport = TExplorerTransport.Stdio then
      AddRow(lvServer, ['Transport', 'stdio: ' + FConnection.Settings.Command])
    else
      AddRow(lvServer, ['Transport', 'HTTP: ' + FConnection.Settings.URL]);

    AddFlag('tools.listChanged', LClient.Capabilities.Tools.ListChanged);
    AddFlag('resources.listChanged', LClient.Capabilities.Resources.ListChanged);
    AddFlag('resources.subscribe', LClient.Capabilities.Resources.Subscribe);
    AddFlag('prompts.listChanged', LClient.Capabilities.Prompts.ListChanged);
    if Assigned(LClient.Capabilities.Completions) then
      AddRow(lvServer, ['completions', 'yes'])
    else
      AddRow(lvServer, ['completions', NOT_DECLARED]);
    AddNames('extensions', TDescribe.MemberNames(LClient.Capabilities.Extensions));
    AddNames('experimental', TDescribe.MemberNames(LClient.Capabilities.Experimental));
  finally
    lvServer.Items.EndUpdate;
  end;

  memInstructions.Text := AdjustLineBreaks(LClient.Instructions, tlbsCRLF);
end;

function TfrmMain.ShowSections(ATab: TTabSheet; AInfo: TMemo; const ATitle: string;
  const ASections: array of TExplorerSection; ACount: Integer): Boolean;
var
  LSection: TExplorerSection;
  LFailed, LLoaded: Boolean;
begin
  LFailed := False;
  LLoaded := False;

  for LSection in ASections do
    case FConnection.SectionState[LSection] of
      TExplorerSectionState.Loaded:
        LLoaded := True;
      TExplorerSectionState.Failed:
      begin
        LFailed := True;
        AInfo.Lines.Add(AdjustLineBreaks(FConnection.SectionError[LSection], tlbsCRLF));
      end;
    end;

  if LFailed then
    ATab.Caption := ATitle + ' (error)'
  else if LLoaded then
    ATab.Caption := Format('%s (%d)', [ATitle, ACount])
  else
    ATab.Caption := ATitle + ' (n/a)';

  // An error stays on screen until an item is chosen
  Result := not LFailed;
end;

procedure TfrmMain.ShowTools;
var
  LTool: TMCPTool;
begin
  lvTools.Items.BeginUpdate;
  try
    if Assigned(FConnection.Tools) then
      for LTool in FConnection.Tools do
        AddRow(lvTools, [LTool.Name, OneLine(LTool.Description.GetValueOrDefault(''))], LTool);
  finally
    lvTools.Items.EndUpdate;
  end;

  if ShowSections(tsTools, memToolInfo, 'Tools', [TExplorerSection.Tools], lvTools.Items.Count) then
    SelectFirstItem(lvTools);
end;

procedure TfrmMain.ShowResources;
var
  LResource: TMCPResource;
  LTemplate: TMCPResourceTemplate;
begin
  lvResources.Items.BeginUpdate;
  try
    if Assigned(FConnection.Resources) then
      for LResource in FConnection.Resources do
        AddRow(lvResources, ['Resource', LResource.Name, LResource.Uri], LResource);

    if Assigned(FConnection.Templates) then
      for LTemplate in FConnection.Templates do
        AddRow(lvResources, ['Template', LTemplate.Name, LTemplate.UriTemplate.GetValueOrDefault('')], LTemplate);
  finally
    lvResources.Items.EndUpdate;
  end;

  if ShowSections(tsResources, memResourceInfo, 'Resources', [TExplorerSection.Resources, TExplorerSection.Templates],
    lvResources.Items.Count) then
    SelectFirstItem(lvResources);
end;

procedure TfrmMain.ShowPrompts;
var
  LPrompt: TMCPPrompt;
begin
  lvPrompts.Items.BeginUpdate;
  try
    if Assigned(FConnection.Prompts) then
      for LPrompt in FConnection.Prompts do
        AddRow(lvPrompts, [LPrompt.Name, OneLine(LPrompt.Description.GetValueOrDefault(''))], LPrompt);
  finally
    lvPrompts.Items.EndUpdate;
  end;

  if ShowSections(tsPrompts, memPromptInfo, 'Prompts', [TExplorerSection.Prompts], lvPrompts.Items.Count) then
    SelectFirstItem(lvPrompts);
end;

procedure TfrmMain.ShowChecks;
const
  SEVERITIES: array[TCheckSeverity] of string = ('Error', 'Warning', 'Info');
var
  LFinding: TCheckFinding;
  LProblems: Integer;
begin
  LProblems := 0;
  lvChecks.Items.BeginUpdate;
  try
    for LFinding in TServerChecks.Run(FConnection) do
    begin
      AddRow(lvChecks, [SEVERITIES[LFinding.Severity], LFinding.Kind, OneLine(LFinding.Name), OneLine(LFinding.Text)],
        LFinding.Item);
      if LFinding.Severity <> TCheckSeverity.Info then
        Inc(LProblems);
    end;
  finally
    lvChecks.Items.EndUpdate;
  end;

  // What is only worth knowing does not count as a problem
  tsChecks.Caption := Format('Checks (%d)', [LProblems]);
end;

procedure TfrmMain.lvChecksCustomDrawItem(Sender: TCustomListView; Item: TListItem; State: TCustomDrawState;
  var DefaultDraw: Boolean);
begin
  // The rows are the errors first, and the caption is the severity
  if Item.Caption = 'Error' then
    Sender.Canvas.Font.Color := clRed
  else if Item.Caption = 'Info' then
    Sender.Canvas.Font.Color := clGrayText;
end;

procedure TfrmMain.lvChecksDblClick(Sender: TObject);
var
  LList: TListView;
  LItem: TListItem;
begin
  // To the item the finding is about. One about the server or a whole list has none.
  if not Assigned(lvChecks.Selected) or not Assigned(lvChecks.Selected.Data) then
    Exit;

  for LList in TArray<TListView>.Create(lvTools, lvResources, lvPrompts) do
  begin
    LItem := LList.FindData(0, lvChecks.Selected.Data, True, False);
    if Assigned(LItem) then
    begin
      pcMain.ActivePage := LList.Parent as TTabSheet;
      LItem.Selected := True;
      LItem.MakeVisible(False);
      LList.SetFocus;
      Exit;
    end;
  end;
end;

procedure TfrmMain.lvToolsSelectItem(Sender: TObject; Item: TListItem; Selected: Boolean);
var
  LTool: TMCPTool;
  LParameter: TToolParameter;
begin
  if not Selected then
    Exit;

  LTool := TMCPTool(Item.Data);
  memToolInfo.Text := TDescribe.Tool(LTool);
  memToolJSON.Text := TDescribe.Definition(LTool);
  SetCallTool(LTool);

  lvToolParams.Items.BeginUpdate;
  try
    lvToolParams.Items.Clear;
    for LParameter in TDescribe.ToolParameters(LTool) do
      AddRow(lvToolParams, [LParameter.Name, LParameter.TypeName, TDescribe.YesNo(LParameter.Required),
        OneLine(LParameter.Description)]);
  finally
    lvToolParams.Items.EndUpdate;
  end;
end;

procedure TfrmMain.SetCallTool(ATool: TMCPTool);
var
  LText, LLeftOut: string;
begin
  LText := '';
  LLeftOut := '';
  if Assigned(ATool) then
  begin
    if not FArguments.TryGetValue(ATool.Name, LText) then
      LText := TToolCall.Template(ATool);
    LLeftOut := TToolCall.LeftOut(ATool);
    if LLeftOut <> '' then
      LLeftOut := 'Optional: ' + LLeftOut;
  end;

  // No tool while the text is replaced: that is not the user editing
  FCallTool := nil;
  memToolArguments.Text := LText;
  FCallTool := ATool;

  lblToolLeftOut.Caption := LLeftOut.Replace('&', '&&');
  lblToolLeftOut.Hint := LLeftOut;
  memToolResult.Clear;
  UpdateControls;
end;

procedure TfrmMain.memToolArgumentsChange(Sender: TObject);
begin
  if Assigned(FCallTool) then
    FArguments.AddOrSetValue(FCallTool.Name, memToolArguments.Text);
end;

procedure TfrmMain.actToolResetExecute(Sender: TObject);
begin
  FArguments.Remove(FCallTool.Name);
  SetCallTool(FCallTool);
end;

procedure TfrmMain.actToolCallExecute(Sender: TObject);
var
  LName: string;
  LArguments: TJSONObject;
  LResult: TCallToolResult;
  LWatch: TStopwatch;
begin
  LName := FCallTool.Name;
  try
    LArguments := TToolCall.Parse(memToolArguments.Text);
  except
    on E: EJSONException do
    begin
      memToolResult.Text := 'Not called. ' + AdjustLineBreaks(E.Message, tlbsCRLF);
      memToolArguments.SetFocus;
      Exit;
    end;
  end;

  memToolResult.Clear;
  LResult := nil;
  LWatch := TStopwatch.StartNew;

  RunWork(Format('Calling %s...', [LName]),
    procedure
    begin
      LResult := FConnection.CallTool(LName, LArguments);
    end,
    procedure(AError: Exception)
    begin
      try
        ShowCallResult(LName, LResult, LWatch.ElapsedMilliseconds, AError);
      finally
        LResult.Free;
        LArguments.Free;
      end;
    end);
end;

procedure TfrmMain.ShowCallResult(const AName: string; AResult: TCallToolResult; AElapsedMs: Int64; AError: Exception);
var
  LOutcome, LText: string;
begin
  LText := '';
  if AError is EMCPClientCancelledError then
    LOutcome := 'cancelled'
  else if Assigned(AError) then
  begin
    LOutcome := 'the call failed';
    LText := TToolCall.DescribeError(AError);
  end
  else
  begin
    LOutcome := 'success';
    if TToolCall.IsFailure(AResult) then
      LOutcome := 'the tool reported a failure (isError)';
    LText := TToolCall.Describe(AResult);
  end;

  // It names the tool: another one may have been selected meanwhile
  LOutcome := Format('%s: %s, %d ms', [AName, LOutcome, AElapsedMs]);
  memToolResult.Text := LOutcome + sLineBreak + sLineBreak + LText;
  Log(LOutcome);
  SetStatus(LOutcome);
end;

procedure TfrmMain.lvResourcesSelectItem(Sender: TObject; Item: TListItem; Selected: Boolean);
var
  LItem: TObject;
begin
  if not Selected then
    Exit;

  LItem := TObject(Item.Data);
  if LItem is TMCPResource then
    memResourceInfo.Text := TDescribe.Resource(TMCPResource(LItem))
  else
    memResourceInfo.Text := TDescribe.Template(LItem as TMCPResourceTemplate);
  memResourceJSON.Text := TDescribe.Definition(LItem);
end;

procedure TfrmMain.lvPromptsSelectItem(Sender: TObject; Item: TListItem; Selected: Boolean);
var
  LPrompt: TMCPPrompt;
  LArgument: TPromptArgument;
begin
  if not Selected then
    Exit;

  LPrompt := TMCPPrompt(Item.Data);
  memPromptInfo.Text := TDescribe.Prompt(LPrompt);
  memPromptJSON.Text := TDescribe.Definition(LPrompt);

  lvPromptArgs.Items.BeginUpdate;
  try
    lvPromptArgs.Items.Clear;
    for LArgument in LPrompt.Arguments do
      AddRow(lvPromptArgs, [LArgument.Name, TDescribe.YesNo(LArgument.Required.GetValueOrDefault(False)),
        OneLine(LArgument.Description.GetValueOrDefault(''))]);
  finally
    lvPromptArgs.Items.EndUpdate;
  end;
end;

procedure TfrmMain.Trace(const AEvent: TMCPTraceEvent);
var
  LEvent: TMCPTraceEvent;
  LTime: TDateTime;
  LStamp: Int64;
begin
  // Called from the worker and from the threads that read a stdio server. The time is taken here:
  // the main thread may get to it later.
  LEvent := AEvent;
  LTime := Now;
  LStamp := TStopwatch.GetTimeStamp;

  // Queue, not Synchronize: the traffic does not wait for the screen
  TThread.Queue(nil,
    procedure
    begin
      if FTraffic.Add(LEvent, LTime, LStamp) then
        RestoreTrafficSelection;
      ShowTraffic;
    end);
end;

procedure TfrmMain.ShowTraffic;
begin
  // The list is virtual: it is told how many rows there are and asks for the ones on screen
  lvTraffic.Items.Count := FTraffic.Visible.Count;
  lvTraffic.Invalidate;

  if chkTrafficFollow.Checked and (FTraffic.Visible.Count > 0) then
    lvTraffic.Items[FTraffic.Visible.Count - 1].MakeVisible(False);

  if FTraffic.Count = 0 then
    tsTraffic.Caption := 'Traffic'
  else
    tsTraffic.Caption := Format('Traffic (%d)', [FTraffic.Count]);

  actTrafficClear.Enabled := FTraffic.Count > 0;
  actTrafficSave.Enabled := FTraffic.Visible.Count > 0;
end;

procedure TfrmMain.RestoreTrafficSelection;
var
  LIndex: Integer;
begin
  // A virtual list selects a position, not an entry: once the rows moved it has to be told again
  LIndex := FTraffic.VisibleIndexOf(FTrafficShown);
  lvTraffic.Items.Count := FTraffic.Visible.Count;
  lvTraffic.ItemIndex := LIndex;
  if LIndex < 0 then
  begin
    FTrafficShown := 0;
    memTraffic.Clear;
  end;
end;

procedure TfrmMain.lvTrafficData(Sender: TObject; Item: TListItem);
var
  LEntry: TTrafficEntry;
begin
  if (Item.Index < 0) or (Item.Index >= FTraffic.Visible.Count) then
    Exit;

  LEntry := FTraffic.Visible[Item.Index];
  Item.Caption := FormatDateTime('hh:nn:ss.zzz', LEntry.Time);
  Item.SubItems.Add(LEntry.KindName);
  Item.SubItems.Add(LEntry.Title);
  Item.SubItems.Add(LEntry.Id);
  if LEntry.ElapsedMs >= 0 then
    Item.SubItems.Add(LEntry.ElapsedMs.ToString)
  else
    Item.SubItems.Add('');
  Item.SubItems.Add(LEntry.Size.ToString);
end;

procedure TfrmMain.lvTrafficCustomDrawItem(Sender: TCustomListView; Item: TListItem; State: TCustomDrawState;
  var DefaultDraw: Boolean);
begin
  if (Item.Index >= 0) and (Item.Index < FTraffic.Visible.Count) and FTraffic.Visible[Item.Index].IsError then
    Sender.Canvas.Font.Color := clRed;
end;

procedure TfrmMain.lvTrafficSelectItem(Sender: TObject; Item: TListItem; Selected: Boolean);
var
  LEntry: TTrafficEntry;
begin
  if not Selected or (Item.Index < 0) or (Item.Index >= FTraffic.Visible.Count) then
    Exit;

  LEntry := FTraffic.Visible[Item.Index];
  // Selected again after the rows moved: the details keep their scroll position
  if LEntry.Number = FTrafficShown then
    Exit;

  FTrafficShown := LEntry.Number;
  memTraffic.Text := LEntry.Details;
end;

procedure TfrmMain.edtTrafficFilterChange(Sender: TObject);
begin
  FTraffic.Filter := Trim(edtTrafficFilter.Text);
  RestoreTrafficSelection;
  ShowTraffic;
end;

procedure TfrmMain.actTrafficClearExecute(Sender: TObject);
begin
  FTraffic.Clear;
  RestoreTrafficSelection;
  ShowTraffic;
end;

procedure TfrmMain.actTrafficSaveExecute(Sender: TObject);
begin
  if dlgTraffic.Execute then
    FTraffic.SaveToFile(dlgTraffic.FileName);
end;

end.
