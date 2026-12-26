unit MCPExplorer.Form.Main;

{
  The explorer's only form. The controls are all in the .dfm; this unit fills them
  and never creates one. The form for the arguments of a tool is a frame, which adds
  a frame for each parameter.

  Everything that talks to the server goes through RunWork, which runs it on a
  worker thread and comes back to the main thread when it ends. One work runs at a
  time. One that replaces the connection's lists clears them on screen before it
  starts, so the form never looks at them meanwhile; calling a tool, reading a
  resource and getting a prompt leave them alone.
}

interface

uses
  System.SysUtils, System.Classes, System.Actions, System.Generics.Collections,
  Vcl.Controls, Vcl.Forms, Vcl.StdCtrls, Vcl.ExtCtrls, Vcl.ComCtrls, Vcl.ActnList, Vcl.Dialogs,
  Vcl.Grids, Vcl.ValEdit, Vcl.VirtualImage,

  MCPConnect.Client,
  MCPConnect.MCP.Types.Tool,
  MCPConnect.MCP.Types.Tools,
  MCPConnect.MCP.Types.Resources,
  MCPConnect.MCP.Types.Prompts,
  MCPConnect.MCP.Types.Notifications,

  MCPExplorer.CallEvents,
  MCPExplorer.Config,
  MCPExplorer.Connection,
  MCPExplorer.Frame.ToolForm,
  MCPExplorer.Traffic;

type
  /// <summary>
  ///   Called on the main thread when a work ends; AError is nil when it succeeded.
  /// </summary>
  TWorkDoneProc = reference to procedure(AError: Exception);

  TfrmMain = class(TForm)
    pcMain: TPageControl;
    tsServer: TTabSheet;
    lvServer: TListView;
    splServer: TSplitter;
    pnlInstructions: TPanel;
    lblInstructions: TLabel;
    memInstructions: TMemo;
    tsTools: TTabSheet;
    pnlTools: TPanel;
    edtToolFilter: TEdit;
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
    pcArguments: TPageControl;
    tsToolForm: TTabSheet;
    fraToolForm: TfraToolForm;
    tsToolArguments: TTabSheet;
    memToolArguments: TMemo;
    splToolCall: TSplitter;
    pnlToolCall: TPanel;
    lblToolLeftOut: TLabel;
    btnToolCall: TButton;
    btnToolReset: TButton;
    lblToolLogLevel: TLabel;
    cbbToolLogLevel: TComboBox;
    pnlToolProgress: TPanel;
    lblToolProgress: TLabel;
    pbTool: TProgressBar;
    memToolResult: TMemo;
    tsResources: TTabSheet;
    pnlResources: TPanel;
    edtResourceFilter: TEdit;
    lvResources: TListView;
    splResources: TSplitter;
    pnlResource: TPanel;
    memResourceInfo: TMemo;
    splResourceInfo: TSplitter;
    pcResource: TPageControl;
    tsResourceJSON: TTabSheet;
    memResourceJSON: TMemo;
    tsResourceRead: TTabSheet;
    vleTemplate: TValueListEditor;
    pnlResourceRead: TPanel;
    btnResourceRead: TButton;
    btnResourceSave: TButton;
    edtResourceUri: TEdit;
    memResourceResult: TMemo;
    imgResource: TImage;
    tsPrompts: TTabSheet;
    pnlPrompts: TPanel;
    edtPromptFilter: TEdit;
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
    tsPromptGet: TTabSheet;
    vlePrompt: TValueListEditor;
    pnlPromptGet: TPanel;
    lblPromptRequired: TLabel;
    btnPromptGet: TButton;
    memPromptResult: TMemo;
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
    actProfileSave: TAction;
    actProfileDelete: TAction;
    actProfileImport: TAction;
    actExport: TAction;
    actToolCall: TAction;
    actToolReset: TAction;
    actResourceRead: TAction;
    actResourceSave: TAction;
    actPromptGet: TAction;
    actTrafficClear: TAction;
    actTrafficSave: TAction;
    dlgCommand: TOpenDialog;
    dlgImport: TOpenDialog;
    dlgExport: TSaveDialog;
    dlgResource: TSaveDialog;
    dlgTraffic: TSaveDialog;
    tmrCancel: TTimer;
    pnlHeader: TPanel;
    pnlBuiltWith: TPanel;
    pnlConnection: TPanel;
    pnlProfile: TPanel;
    lblProfile: TLabel;
    cbbProfile: TComboBox;
    btnProfileSave: TButton;
    btnProfileDelete: TButton;
    btnProfileImport: TButton;
    btnExport: TButton;
    pcTransport: TPageControl;
    tsHTTP: TTabSheet;
    lblURL: TLabel;
    lblAuthorization: TLabel;
    cbbAuthorization: TComboBox;
    edtIssuer: TEdit;
    edtClientId: TEdit;
    btnLogout: TButton;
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
    imgExplorer: TVirtualImage;
    lblTitle: TLabel;
    lblBuiltWith: TLabel;
    imgMCPConnect: TVirtualImage;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure cbbProfileSelect(Sender: TObject);
    procedure actProfileSaveExecute(Sender: TObject);
    procedure actProfileDeleteExecute(Sender: TObject);
    procedure actProfileImportExecute(Sender: TObject);
    procedure actExportExecute(Sender: TObject);
    procedure btnBrowseClick(Sender: TObject);
    procedure cbbAuthorizationChange(Sender: TObject);
    procedure btnLogoutClick(Sender: TObject);
    procedure actConnectExecute(Sender: TObject);
    procedure actDisconnectExecute(Sender: TObject);
    procedure actRefreshExecute(Sender: TObject);
    procedure actCancelExecute(Sender: TObject);
    procedure tmrCancelTimer(Sender: TObject);
    procedure edtToolFilterChange(Sender: TObject);
    procedure lvToolsSelectItem(Sender: TObject; Item: TListItem; Selected: Boolean);
    procedure pcArgumentsChange(Sender: TObject);
    procedure memToolArgumentsChange(Sender: TObject);
    procedure actToolCallExecute(Sender: TObject);
    procedure actToolResetExecute(Sender: TObject);
    procedure edtResourceFilterChange(Sender: TObject);
    procedure lvResourcesSelectItem(Sender: TObject; Item: TListItem; Selected: Boolean);
    procedure vleTemplateStringsChange(Sender: TObject);
    procedure actResourceReadExecute(Sender: TObject);
    procedure actResourceSaveExecute(Sender: TObject);
    procedure edtPromptFilterChange(Sender: TObject);
    procedure lvPromptsSelectItem(Sender: TObject; Item: TListItem; Selected: Boolean);
    procedure vlePromptStringsChange(Sender: TObject);
    procedure actPromptGetExecute(Sender: TObject);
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
    FConfig: TExplorerConfig;

    /// <summary>
    ///   The lists of the connection are on screen: no work is replacing them, so a filter may read them.
    /// </summary>
    FListsShown: Boolean;

    /// <summary>
    ///   The tool in the Call tab, nil when there is none. Owned by the connection.
    /// </summary>
    FCallTool: TMCPTool;

    /// <summary>
    ///   What the server logged during the last call, up to MAX_CALL_LOG lines.
    /// </summary>
    FCallLog: TStringList;

    /// <summary>
    ///   How many messages it logged, the ones past MAX_CALL_LOG included.
    /// </summary>
    FCallLogCount: Integer;

    /// <summary>
    ///   The resource or the template in the Read tab, nil when there is none. Owned by the connection.
    /// </summary>
    FResource: TObject;

    /// <summary>
    ///   The contents in the Read tab, which Save writes; nil when there are none. Owned here.
    /// </summary>
    FContents: TReadResourceResult;

    /// <summary>
    ///   The prompt in the Get tab, nil when there is none. Owned by the connection.
    /// </summary>
    FPrompt: TMCPPrompt;

    /// <summary>
    ///   What the user has typed for a tool, a template or a prompt, by EditKey: it is there again when
    ///   the item is selected again.
    /// </summary>
    FArguments: TDictionary<string, string>;

    /// <summary>
    ///   The number of the traffic entry in the details, 0 when there is none.
    /// </summary>
    FTrafficShown: Integer;

    procedure RunWork(const AStatus: string; const AWork: TProc; const ADone: TWorkDoneProc);
    procedure WorkTerminated(Sender: TObject);
    procedure StartCancel;

    procedure LoadConfig;
    procedure SaveConfig;
    procedure ShowProfiles;
    function ReadSettings: TExplorerSettings;
    procedure ShowSettings(const ASettings: TExplorerSettings);

    /// <summary>
    ///   Shows the fields of the authorization that is selected.
    /// </summary>
    procedure ShowAuthorization;
    procedure UpdateControls;
    procedure SetStatus(const AText: string);
    procedure Log(const AMessage: string);
    procedure ReportError(const AAction: string; AError: Exception);

    procedure SetCallTool(ATool: TMCPTool);
    procedure ShowToolForm;
    procedure ToolFormChange(Sender: TObject);
    function CallListener(const AName: string): TMCPCallListener;
    procedure ShowCallProgress(const AName: string; const AProgress: TCallProgress);
    procedure AddCallMessage(ATime: TDateTime; const AMessage: TCallMessage);
    procedure ShowCallLog;
    procedure SetResource(AItem: TObject);
    procedure SetPrompt(APrompt: TMCPPrompt);
    procedure FillEditor(AEditor: TValueListEditor; const AKey: string; const ANames: TArray<string>);

    procedure ShowOutcome(AMemo: TMemo; const AName, AOutcome, AText: string; AElapsedMs: Int64; AError: Exception);
    procedure ShowContents(AContents: TReadResourceResult);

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
    procedure ShowErrors(AInfo: TMemo; const ASections: array of TExplorerSection);
    procedure ShowSections(ATab: TTabSheet; AList: TListView; const ATitle: string;
      const ASections: array of TExplorerSection; ATotal: Integer; ACurrent: TObject);
  end;

var
  frmMain: TfrmMain;

implementation

{$R *.dfm}

uses
  Winapi.Windows, Winapi.Messages, System.Diagnostics, System.JSON, System.Math, System.StrUtils, System.IOUtils,
  System.UITypes,
  Vcl.Graphics, Vcl.Imaging.pngimage, Vcl.Imaging.jpeg, Vcl.Imaging.GIFImg,

  Neon.Core.Nullables,

  MCPConnect.Client.ResultCheck,
  MCPConnect.Client.UriTemplate,
  MCPConnect.MCP.Types.Base,

  MCPExplorer.Checks,
  MCPExplorer.ClientConfig,
  MCPExplorer.Content,
  MCPExplorer.Definitions,
  MCPExplorer.Describe,
  MCPExplorer.Frame.Field,
  MCPExplorer.Images,
  MCPExplorer.ResultCheck,
  MCPExplorer.ToolCall;

const
  NOT_DECLARED = 'not declared';

  /// <summary>
  ///   Log messages shown for one call: the Traffic tab has the others.
  /// </summary>
  MAX_CALL_LOG = 1000;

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
///   Adds a row, unless AFilter is in none of its values, whatever the case. An empty one lets all in.
/// </summary>
procedure AddMatch(AListView: TListView; const AFilter: string; const AValues: array of string; AData: TObject);
var
  LValue: string;
begin
  for LValue in AValues do
    if (AFilter = '') or ContainsText(LValue, AFilter) then
    begin
      AddRow(AListView, AValues, AData);
      Exit;
    end;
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

/// <summary>
///   The key of AItem in what the user has typed: a tool and a prompt may share a name.
/// </summary>
function EditKey(AItem: TObject): string;
begin
  if AItem is TMCPTool then
    Result := 'tool ' + TMCPTool(AItem).Name
  else if AItem is TMCPPrompt then
    Result := 'prompt ' + TMCPPrompt(AItem).Name
  else
    Result := 'template ' + (AItem as TMCPResourceTemplate).UriTemplate.GetValueOrDefault('');
end;

{ TfrmMain }

procedure TfrmMain.FormCreate(Sender: TObject);
begin
  FTraffic := TTrafficLog.Create;
  FCallLog := TStringList.Create;
  FArguments := TDictionary<string, string>.Create;
  FConfig := TExplorerConfig.Create;
  fraToolForm.OnChange := ToolFormChange;
  LoadConfig;
  ShowTraffic;
  UpdateControls;
  SetStatus('Not connected');
end;

procedure TfrmMain.FormDestroy(Sender: TObject);
begin
  // FormCloseQuery has already ended the work and the connection
  FWorker.Free;
  FConnection.Free;
  FContents.Free;
  FArguments.Free;
  FCallLog.Free;
  FConfig.Free;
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
  // The level goes with each request from 2026-07-28 on; before, it was one for the whole session
  cbbToolLogLevel.Enabled := LIdle and LConnected and Assigned(FConnection.Client) and not FConnection.Client.IsLegacy;
  memToolArguments.ReadOnly := not Assigned(FCallTool);
  // The form shows them all
  lblToolLeftOut.Visible := pcArguments.ActivePage = tsToolArguments;

  actResourceRead.Enabled := LIdle and LConnected and Assigned(FResource);
  // One file for one content: a resource with several has no single file to be saved as
  actResourceSave.Enabled := Assigned(FContents) and (FContents.Contents.Count = 1);
  actPromptGet.Enabled := LIdle and LConnected and Assigned(FPrompt);

  // Saved while connected too: that is when one knows it works
  actProfileSave.Enabled := LIdle;
  actProfileDelete.Enabled := actConnect.Enabled and (cbbProfile.ItemIndex >= 0);
  actProfileImport.Enabled := actConnect.Enabled;
  cbbProfile.Enabled := actConnect.Enabled;
  actExport.Enabled := LIdle and LConnected;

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
  Result := TExplorerSettings.New;

  // The items are in the order of the enumeration
  Result.Protocol := TMCPClientProtocol(cbbProtocol.ItemIndex);
  Result.Timeout := Cardinal(StrToIntDef(edtTimeout.Text, Result.Timeout div 1000)) * 1000;

  if pcTransport.ActivePage = tsStdio then
  begin
    Result.Transport := TExplorerTransport.Stdio;
    Result.Command := Trim(edtCommand.Text).DeQuotedString('"');
    Result.Arguments := MemoLines(memArguments);
    Result.Environment := MemoLines(memEnvironment);
    Result.WorkingDir := Trim(edtWorkingDir.Text);
  end
  else
  begin
    Result.Transport := TExplorerTransport.HTTP;
    Result.URL := Trim(edtURL.Text);
    Result.Authorization := TExplorerAuthorization(cbbAuthorization.ItemIndex);
    Result.Token := Trim(edtToken.Text);
    Result.ClientId := Trim(edtClientId.Text);
    Result.Issuer := Trim(edtIssuer.Text);
    Result.Headers := MemoLines(memHeaders);
  end;
end;

procedure TfrmMain.ShowSettings(const ASettings: TExplorerSettings);
begin
  cbbProtocol.ItemIndex := Ord(ASettings.Protocol);
  edtTimeout.Text := (ASettings.Timeout div 1000).ToString;

  // The tab of the other transport stays as it is
  if ASettings.Transport = TExplorerTransport.Stdio then
  begin
    pcTransport.ActivePage := tsStdio;
    edtCommand.Text := ASettings.Command;
    memArguments.Text := string.Join(sLineBreak, ASettings.Arguments);
    memEnvironment.Text := string.Join(sLineBreak, ASettings.Environment);
    edtWorkingDir.Text := ASettings.WorkingDir;
  end
  else
  begin
    pcTransport.ActivePage := tsHTTP;
    edtURL.Text := ASettings.URL;
    cbbAuthorization.ItemIndex := Ord(ASettings.Authorization);
    edtToken.Text := ASettings.Token;
    edtClientId.Text := ASettings.ClientId;
    edtIssuer.Text := ASettings.Issuer;
    ShowAuthorization;
    memHeaders.Text := string.Join(sLineBreak, ASettings.Headers);
  end;
end;

procedure TfrmMain.ShowAuthorization;
var
  LOAuth: Boolean;
begin
  LOAuth := cbbAuthorization.ItemIndex = Ord(TExplorerAuthorization.OAuth);
  edtToken.Visible := not LOAuth;
  edtIssuer.Visible := LOAuth;
  edtClientId.Visible := LOAuth;
  btnLogout.Visible := LOAuth;
end;

procedure TfrmMain.cbbAuthorizationChange(Sender: TObject);
begin
  ShowAuthorization;
end;

procedure TfrmMain.btnLogoutClick(Sender: TObject);
begin
  TExplorerConnection.Logout(Trim(edtURL.Text));
  Log('Logged out of ' + Trim(edtURL.Text) + '. The browser may still be signed in');
end;

procedure TfrmMain.LoadConfig;
var
  LFileName, LWarning: string;
begin
  LFileName := TExplorerConfig.DefaultFileName;
  if not TFile.Exists(LFileName) then
    Exit;

  try
    FConfig.LoadFromFile(LFileName);
    for LWarning in FConfig.Warnings do
      Log('Profiles: ' + OneLine(LWarning));
  except
    on E: Exception do
    begin
      // The next save replaces the file: what is in it may be worth a repair
      CopyFile(PChar(LFileName), PChar(LFileName + '.bad'), False);
      Log(Format('The profiles were not loaded. %s. The file is kept as %s.bad', [E.Message, LFileName]));
    end;
  end;

  ShowProfiles;
  if cbbProfile.ItemIndex >= 0 then
    ShowSettings(FConfig.Find(cbbProfile.Text).Settings);
end;

procedure TfrmMain.SaveConfig;
begin
  FConfig.SaveToFile(TExplorerConfig.DefaultFileName);
end;

procedure TfrmMain.ShowProfiles;
var
  LProfile: TConnectionProfile;
begin
  cbbProfile.Items.Clear;
  for LProfile in FConfig.Profiles do
    cbbProfile.Items.Add(LProfile.Name);
  // -1, nothing selected, when there is no such profile
  cbbProfile.ItemIndex := cbbProfile.Items.IndexOf(FConfig.LastProfile);
  UpdateControls;
end;

procedure TfrmMain.cbbProfileSelect(Sender: TObject);
begin
  ShowSettings(FConfig.Find(cbbProfile.Text).Settings);
  UpdateControls;
  FConfig.LastProfile := cbbProfile.Text;
  SaveConfig;
end;

procedure TfrmMain.actProfileSaveExecute(Sender: TObject);
var
  LName: string;
begin
  // The name of the selected one saves over it, another makes a new one
  LName := cbbProfile.Text;
  if not InputQuery('Save profile', 'Name', LName) or (LName.Trim = '') then
    Exit;

  LName := LName.Trim;
  FConfig.Put(LName, ReadSettings);
  FConfig.LastProfile := LName;
  ShowProfiles;
  SaveConfig;
  SetStatus(Format('Profile %s saved', [LName]));
end;

procedure TfrmMain.actProfileDeleteExecute(Sender: TObject);
var
  LName: string;
begin
  LName := cbbProfile.Text;
  if MessageDlg(Format('Delete the profile %s?', [LName]), mtConfirmation, [mbYes, mbNo], 0) <> mrYes then
    Exit;

  FConfig.Delete(LName);
  FConfig.LastProfile := '';
  ShowProfiles;
  SaveConfig;
  SetStatus(Format('Profile %s deleted', [LName]));
end;

procedure TfrmMain.actProfileImportExecute(Sender: TObject);
var
  LClient: TClientConfig;
  LImported: TImportedServers;
  LWarning, LOutcome: string;
begin
  // Where Claude Desktop has its own
  if dlgImport.InitialDir = '' then
    dlgImport.InitialDir := TPath.Combine(TPath.GetHomePath, 'Claude');
  if not dlgImport.Execute then
    Exit;

  LClient := TClientConfig.Create;
  try
    LClient.LoadFromFile(dlgImport.FileName);
    for LWarning in LClient.Warnings do
      Log('Import: ' + OneLine(LWarning));
    LImported := FConfig.Import(LClient);
  finally
    LClient.Free;
  end;

  LOutcome := 'Nothing imported';
  if Length(LImported.Added) > 0 then
    LOutcome := 'Imported: ' + string.Join(', ', LImported.Added);
  if Length(LImported.Present) > 0 then
    LOutcome := LOutcome + '; already here: ' + string.Join(', ', LImported.Present);
  if Length(LImported.Unsupported) > 0 then
    LOutcome := LOutcome + '; not supported: ' + string.Join(', ', LImported.Unsupported);
  Log(LOutcome);
  SetStatus(LOutcome);

  if Length(LImported.Added) > 0 then
  begin
    FConfig.LastProfile := LImported.Added[0];
    ShowProfiles;
    ShowSettings(FConfig.Find(FConfig.LastProfile).Settings);
    SaveConfig;
  end;
end;

procedure TfrmMain.actExportExecute(Sender: TObject);
var
  LDefinitions: TDefinitionsFile;
  LName: string;
  LChar: Char;
begin
  // The server chose its name with no thought for file names
  LName := FConnection.Client.ServerInfo.Name;
  for LChar in TPath.GetInvalidFileNameChars do
    LName := LName.Replace(LChar, '_');
  dlgExport.FileName := LName + '.json';
  if not dlgExport.Execute then
    Exit;

  LDefinitions := TDefinitionsFile.Create;
  try
    LDefinitions.Capture(FConnection);
    LDefinitions.SaveToFile(dlgExport.FileName);
  finally
    LDefinitions.Free;
  end;
  SetStatus('Definitions exported to ' + dlgExport.FileName);
end;

procedure TfrmMain.btnBrowseClick(Sender: TObject);
begin
  if dlgCommand.Execute then
    edtCommand.Text := dlgCommand.FileName;
end;

procedure TfrmMain.actConnectExecute(Sender: TObject);
begin
  ClearViews;
  // Another server may have a tool or a prompt of the same name
  FArguments.Clear;
  edtToolFilter.Clear;
  edtResourceFilter.Clear;
  edtPromptFilter.Clear;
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
  FListsShown := False;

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
  SetResource(nil);

  lvPrompts.Items.Clear;
  memPromptInfo.Clear;
  lvPromptArgs.Items.Clear;
  memPromptJSON.Clear;
  SetPrompt(nil);

  tsTools.Caption := 'Tools';
  tsResources.Caption := 'Resources';
  tsPrompts.Caption := 'Prompts';

  lvChecks.Items.Clear;
  tsChecks.Caption := 'Checks';
end;

procedure TfrmMain.ShowConnection;
begin
  FListsShown := True;
  ShowErrors(memToolInfo, [TExplorerSection.Tools]);
  ShowErrors(memResourceInfo, [TExplorerSection.Resources, TExplorerSection.Templates]);
  ShowErrors(memPromptInfo, [TExplorerSection.Prompts]);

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

procedure TfrmMain.ShowErrors(AInfo: TMemo; const ASections: array of TExplorerSection);
var
  LSection: TExplorerSection;
begin
  for LSection in ASections do
    if FConnection.SectionState[LSection] = TExplorerSectionState.Failed then
      AInfo.Lines.Add(AdjustLineBreaks(FConnection.SectionError[LSection], tlbsCRLF));
end;

procedure TfrmMain.ShowSections(ATab: TTabSheet; AList: TListView; const ATitle: string;
  const ASections: array of TExplorerSection; ATotal: Integer; ACurrent: TObject);
var
  LSection: TExplorerSection;
  LFailed, LLoaded: Boolean;
  LItem: TListItem;
begin
  LFailed := False;
  LLoaded := False;
  for LSection in ASections do
    case FConnection.SectionState[LSection] of
      TExplorerSectionState.Loaded: LLoaded := True;
      TExplorerSectionState.Failed: LFailed := True;
    end;

  if LFailed then
    ATab.Caption := ATitle + ' (error)'
  else if not LLoaded then
    ATab.Caption := ATitle + ' (n/a)'
  else if AList.Items.Count < ATotal then
    ATab.Caption := Format('%s (%d of %d)', [ATitle, AList.Items.Count, ATotal])
  else
    ATab.Caption := Format('%s (%d)', [ATitle, ATotal]);

  if AList.Items.Count = 0 then
    Exit;

  LItem := nil;
  if Assigned(ACurrent) then
    // Not there when it is filtered out: its details stay, with no row selected
    LItem := AList.FindData(0, ACurrent, True, False)
  else if not LFailed then
    // An error stays on screen until an item is chosen
    LItem := AList.Items[0];

  if Assigned(LItem) then
  begin
    LItem.Selected := True;
    LItem.MakeVisible(False);
  end;
end;

procedure TfrmMain.ShowTools;
var
  LTool: TMCPTool;
  LTotal: Integer;
begin
  LTotal := 0;
  lvTools.Items.BeginUpdate;
  try
    lvTools.Items.Clear;
    if Assigned(FConnection.Tools) then
    begin
      LTotal := FConnection.Tools.Count;
      for LTool in FConnection.Tools do
        AddMatch(lvTools, Trim(edtToolFilter.Text), [LTool.Name, OneLine(LTool.Description.GetValueOrDefault(''))], LTool);
    end;
  finally
    lvTools.Items.EndUpdate;
  end;

  ShowSections(tsTools, lvTools, 'Tools', [TExplorerSection.Tools], LTotal, FCallTool);
end;

procedure TfrmMain.ShowResources;
var
  LResource: TMCPResource;
  LTemplate: TMCPResourceTemplate;
  LFilter: string;
  LTotal: Integer;
begin
  LTotal := 0;
  LFilter := Trim(edtResourceFilter.Text);
  lvResources.Items.BeginUpdate;
  try
    lvResources.Items.Clear;
    if Assigned(FConnection.Resources) then
    begin
      Inc(LTotal, FConnection.Resources.Count);
      for LResource in FConnection.Resources do
        AddMatch(lvResources, LFilter, ['Resource', LResource.Name, LResource.Uri], LResource);
    end;

    if Assigned(FConnection.Templates) then
    begin
      Inc(LTotal, FConnection.Templates.Count);
      for LTemplate in FConnection.Templates do
        AddMatch(lvResources, LFilter, ['Template', LTemplate.Name, LTemplate.UriTemplate.GetValueOrDefault('')], LTemplate);
    end;
  finally
    lvResources.Items.EndUpdate;
  end;

  ShowSections(tsResources, lvResources, 'Resources', [TExplorerSection.Resources, TExplorerSection.Templates], LTotal,
    FResource);
end;

procedure TfrmMain.ShowPrompts;
var
  LPrompt: TMCPPrompt;
  LTotal: Integer;
begin
  LTotal := 0;
  lvPrompts.Items.BeginUpdate;
  try
    lvPrompts.Items.Clear;
    if Assigned(FConnection.Prompts) then
    begin
      LTotal := FConnection.Prompts.Count;
      for LPrompt in FConnection.Prompts do
        AddMatch(lvPrompts, Trim(edtPromptFilter.Text), [LPrompt.Name, OneLine(LPrompt.Description.GetValueOrDefault(''))],
          LPrompt);
    end;
  finally
    lvPrompts.Items.EndUpdate;
  end;

  ShowSections(tsPrompts, lvPrompts, 'Prompts', [TExplorerSection.Prompts], LTotal, FPrompt);
end;

procedure TfrmMain.edtToolFilterChange(Sender: TObject);
begin
  if FListsShown then
    ShowTools;
end;

procedure TfrmMain.edtResourceFilterChange(Sender: TObject);
begin
  if FListsShown then
    ShowResources;
end;

procedure TfrmMain.edtPromptFilterChange(Sender: TObject);
begin
  if FListsShown then
    ShowPrompts;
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
  LData: TObject;
  LTab: TTabSheet;
  LList: TListView;
  LFilter: TEdit;
  LItem: TListItem;
begin
  // To the item the finding is about. One about the server or a whole list has none.
  if not Assigned(lvChecks.Selected) or not Assigned(lvChecks.Selected.Data) then
    Exit;

  LData := TObject(lvChecks.Selected.Data);
  if LData is TMCPTool then
  begin
    LTab := tsTools;
    LList := lvTools;
    LFilter := edtToolFilter;
  end
  else if LData is TMCPPrompt then
  begin
    LTab := tsPrompts;
    LList := lvPrompts;
    LFilter := edtPromptFilter;
  end
  else
  begin
    LTab := tsResources;
    LList := lvResources;
    LFilter := edtResourceFilter;
  end;

  LItem := LList.FindData(0, LData, True, False);
  if not Assigned(LItem) then
  begin
    // Filtered out
    LFilter.Clear;
    LItem := LList.FindData(0, LData, True, False);
  end;

  if Assigned(LItem) then
  begin
    pcMain.ActivePage := LTab;
    LItem.Selected := True;
    LItem.MakeVisible(False);
    LList.SetFocus;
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
  // Selected again after a filter: what is in the Call tab stays
  if LTool = FCallTool then
    Exit;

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
    if not FArguments.TryGetValue(EditKey(ATool), LText) then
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
  pnlToolProgress.Visible := False;
  ShowToolForm;
  UpdateControls;
end;

procedure TfrmMain.ShowToolForm;
var
  LArguments: TJSONObject;
begin
  if not Assigned(FCallTool) then
  begin
    fraToolForm.Clear;
    Exit;
  end;
  // Filled when it is opened: until then the JSON may change
  if pcArguments.ActivePage <> tsToolForm then
    Exit;

  try
    LArguments := TToolCall.Parse(memToolArguments.Text);
  except
    on E: EJSONException do
    begin
      pcArguments.ActivePage := tsToolArguments;
      memToolResult.Text := 'The form cannot show these arguments. ' + AdjustLineBreaks(E.Message, tlbsCRLF);
      Exit;
    end;
  end;

  try
    fraToolForm.ShowTool(FCallTool, LArguments);
  finally
    LArguments.Free;
  end;
end;

procedure TfrmMain.pcArgumentsChange(Sender: TObject);
begin
  ShowToolForm;
  UpdateControls;
end;

procedure TfrmMain.ToolFormChange(Sender: TObject);
begin
  // The JSON is what is kept and sent; the form only edits it
  memToolArguments.Text := fraToolForm.ArgumentsText;
end;

procedure TfrmMain.memToolArgumentsChange(Sender: TObject);
begin
  if Assigned(FCallTool) then
    FArguments.AddOrSetValue(EditKey(FCallTool), memToolArguments.Text);
end;

procedure TfrmMain.actToolResetExecute(Sender: TObject);
begin
  FArguments.Remove(EditKey(FCallTool));
  SetCallTool(FCallTool);
end;

procedure TfrmMain.actToolCallExecute(Sender: TObject);
var
  LName, LLogLevel: string;
  LTool: TMCPTool;
  LListener: TMCPCallListener;
  LInvalid: TfraField;
  LArguments: TJSONObject;
  LResult: TCallToolResult;
  LWatch: TStopwatch;
begin
  if pcArguments.ActivePage = tsToolForm then
  begin
    LInvalid := fraToolForm.FirstInvalid;
    if Assigned(LInvalid) then
    begin
      memToolResult.Text := Format('Not called. %s: %s', [LInvalid.Field.Name, LInvalid.Error]);
      LInvalid.FocusEditor;
      Exit;
    end;
  end;

  // Another one may be selected during the call; the connection keeps this one until it ends
  LTool := FCallTool;
  LName := LTool.Name;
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
  pnlToolProgress.Visible := False;
  FCallLog.Clear;
  FCallLogCount := 0;

  // The first item, "(none)", is no level
  LLogLevel := '';
  if cbbToolLogLevel.ItemIndex > 0 then
    LLogLevel := cbbToolLogLevel.Text;
  LListener := CallListener(LName);
  LResult := nil;
  LWatch := TStopwatch.StartNew;

  RunWork(Format('Calling %s...', [LName]),
    procedure
    begin
      LResult := FConnection.CallTool(LName, LArguments, LLogLevel, LListener);
    end,
    procedure(AError: Exception)
    var
      LOutcome, LText: string;
      LCheck: TMCPResultCheck;
    begin
      try
        LOutcome := 'success';
        LText := '';
        if Assigned(LResult) then
        begin
          if TToolCall.IsFailure(LResult) then
            LOutcome := 'the tool reported a failure (isError)';
          LText := TToolCall.Describe(LResult);

          LCheck := TMCPResultCheck.Run(LTool, LResult);
          if LCheck.State = TMCPResultCheckState.Differs then
            LOutcome := 'success, but the result is not what the outputSchema says';
          // First: the result may be long
          if LCheck.State <> TMCPResultCheckState.None then
            LText := '--- outputSchema check ---' + sLineBreak +
              AdjustLineBreaks(TResultCheckText.Describe(LCheck), tlbsCRLF) + sLineBreak + sLineBreak + LText;
        end;
        ShowOutcome(memToolResult, LName, LOutcome, LText, LWatch.ElapsedMilliseconds, AError);
        ShowCallLog;
      finally
        LResult.Free;
        LArguments.Free;
      end;
    end);
end;

function TfrmMain.CallListener(const AName: string): TMCPCallListener;
begin
  // Called from the worker, or from the thread that reads a stdio server. What they queue is
  // delivered before the end of the work.
  Result.OnProgress :=
    procedure(const AParams: TProgressNotificationParams)
    var
      LProgress: TCallProgress;
    begin
      LProgress := TCallProgress.From(AParams);
      TThread.Queue(nil,
        procedure
        begin
          ShowCallProgress(AName, LProgress);
        end);
    end;

  Result.OnMessage :=
    procedure(const AParams: TLoggingMessageNotificationParams)
    var
      LTime: TDateTime;
      LMessage: TCallMessage;
    begin
      LTime := Now;
      LMessage := TCallMessage.From(AParams);
      TThread.Queue(nil,
        procedure
        begin
          AddCallMessage(LTime, LMessage);
        end);
    end;
end;

procedure TfrmMain.ShowCallProgress(const AName: string; const AProgress: TCallProgress);
var
  LText: string;
begin
  // Without a total there is no telling how far it is, only that it goes on
  if AProgress.Fraction < 0 then
    pbTool.Style := pbstMarquee
  else
  begin
    pbTool.Style := pbstNormal;
    pbTool.Position := Round(AProgress.Fraction * pbTool.Max);
  end;

  // It names the tool: another one may have been selected meanwhile
  LText := AName + ': ' + AProgress.ToString;
  lblToolProgress.Caption := OneLine(LText).Replace('&', '&&');
  lblToolProgress.Hint := LText;

  if not pnlToolProgress.Visible then
  begin
    pnlToolProgress.Top := pnlToolCall.Top + pnlToolCall.Height;
    pnlToolProgress.Visible := True;
  end;
end;

procedure TfrmMain.AddCallMessage(ATime: TDateTime; const AMessage: TCallMessage);
begin
  Inc(FCallLogCount);
  if FCallLogCount > MAX_CALL_LOG then
    Exit;

  FCallLog.Add(FormatDateTime('hh:nn:ss.zzz', ATime) + '  ' + AMessage.ToString);
  // As it comes; the outcome takes its place when the call ends
  memToolResult.Lines.Add(AdjustLineBreaks(FCallLog[FCallLog.Count - 1], tlbsCRLF));
end;

procedure TfrmMain.ShowCallLog;
var
  LText: string;
begin
  // The last progress stays, but nothing goes on any more
  if pbTool.Style = pbstMarquee then
  begin
    pbTool.Style := pbstNormal;
    pbTool.Position := 0;
  end;

  if FCallLogCount = 0 then
    Exit;

  LText := Format('--- log (%d) ---', [FCallLogCount]) + sLineBreak + AdjustLineBreaks(FCallLog.Text, tlbsCRLF);
  if FCallLogCount > MAX_CALL_LOG then
    LText := LText + Format('(%d more in the Traffic tab)', [FCallLogCount - MAX_CALL_LOG]);
  memToolResult.Text := TrimRight(memToolResult.Text) + sLineBreak + sLineBreak + LText;
end;

procedure TfrmMain.ShowOutcome(AMemo: TMemo; const AName, AOutcome, AText: string; AElapsedMs: Int64;
  AError: Exception);
var
  LOutcome, LText: string;
begin
  LOutcome := AOutcome;
  LText := AText;
  if AError is EMCPClientCancelledError then
    LOutcome := 'cancelled'
  else if Assigned(AError) then
  begin
    LOutcome := 'the call failed';
    LText := TContentText.Error(AError);
  end;

  // It names the item: another one may have been selected meanwhile
  LOutcome := Format('%s: %s, %d ms', [AName, LOutcome, AElapsedMs]);
  AMemo.Text := LOutcome + sLineBreak + sLineBreak + LText;
  Log(LOutcome);
  SetStatus(LOutcome);
end;

procedure TfrmMain.FillEditor(AEditor: TValueListEditor; const AKey: string; const ANames: TArray<string>);
var
  LTyped: TStringList;
  LText, LName: string;
begin
  LTyped := TStringList.Create;
  try
    LTyped.CaseSensitive := True;
    if FArguments.TryGetValue(AKey, LText) then
      LTyped.Text := LText;

    AEditor.Strings.Clear;
    // By name: after a refresh they may not be the ones the values were typed for
    for LName in ANames do
      AEditor.Strings.Add(LName + '=' + LTyped.Values[LName]);
  finally
    LTyped.Free;
  end;

  // As high as its rows, up to six, and back on top of the panel when it was hidden
  AEditor.ClientHeight := (Min(Length(ANames), 6) + 1) * (AEditor.RowHeights[0] + AEditor.GridLineWidth) + 2;
  AEditor.Top := -1;
  AEditor.Visible := Length(ANames) > 0;
end;

procedure TfrmMain.lvResourcesSelectItem(Sender: TObject; Item: TListItem; Selected: Boolean);
var
  LItem: TObject;
begin
  if not Selected then
    Exit;

  LItem := TObject(Item.Data);
  if LItem = FResource then
    Exit;

  if LItem is TMCPResource then
    memResourceInfo.Text := TDescribe.Resource(TMCPResource(LItem))
  else
    memResourceInfo.Text := TDescribe.Template(LItem as TMCPResourceTemplate);
  memResourceJSON.Text := TDescribe.Definition(LItem);
  SetResource(LItem);
end;

procedure TfrmMain.SetResource(AItem: TObject);
begin
  // No resource while the editor is filled: that is not the user typing
  FResource := nil;
  if AItem is TMCPResourceTemplate then
    FillEditor(vleTemplate, EditKey(AItem),
      TMCPUriTemplate.Names(TMCPResourceTemplate(AItem).UriTemplate.GetValueOrDefault('')))
  else
    FillEditor(vleTemplate, '', []);
  FResource := AItem;

  if AItem is TMCPResource then
    edtResourceUri.Text := TMCPResource(AItem).Uri
  else if Assigned(AItem) then
    vleTemplateStringsChange(nil)
  else
    edtResourceUri.Clear;

  ShowContents(nil);
  memResourceResult.Clear;
end;

procedure TfrmMain.vleTemplateStringsChange(Sender: TObject);
var
  LValues: TDictionary<string, string>;
  LIndex: Integer;
begin
  if not (FResource is TMCPResourceTemplate) then
    Exit;

  LValues := TDictionary<string, string>.Create;
  try
    // A row left blank is a value not given, rather than an empty one
    for LIndex := 0 to vleTemplate.Strings.Count - 1 do
      if vleTemplate.Strings.ValueFromIndex[LIndex] <> '' then
        LValues.AddOrSetValue(vleTemplate.Strings.Names[LIndex], vleTemplate.Strings.ValueFromIndex[LIndex]);
    edtResourceUri.Text := TMCPUriTemplate.Expand(TMCPResourceTemplate(FResource).UriTemplate.GetValueOrDefault(''), LValues);
  finally
    LValues.Free;
  end;
  FArguments.AddOrSetValue(EditKey(FResource), vleTemplate.Strings.Text);
end;

procedure TfrmMain.actResourceReadExecute(Sender: TObject);
var
  LUri: string;
  LResult: TReadResourceResult;
  LWatch: TStopwatch;
begin
  LUri := edtResourceUri.Text;
  ShowContents(nil);
  memResourceResult.Clear;
  LResult := nil;
  LWatch := TStopwatch.StartNew;

  RunWork(Format('Reading %s...', [LUri]),
    procedure
    begin
      LResult := FConnection.ReadResource(LUri);
    end,
    procedure(AError: Exception)
    var
      LText: string;
    begin
      ShowContents(LResult);
      LText := '';
      if Assigned(LResult) then
        LText := TContentText.Resource(LResult);
      ShowOutcome(memResourceResult, LUri, 'success', LText, LWatch.ElapsedMilliseconds, AError);
    end);
end;

procedure TfrmMain.ShowContents(AContents: TReadResourceResult);
var
  LContents: TResourceContents;
  LStream: TBytesStream;
begin
  FContents.Free;
  FContents := AContents;
  imgResource.Visible := False;
  imgResource.Picture := nil;
  UpdateControls;
  if not Assigned(FContents) then
    Exit;

  // The first image among the contents, if the VCL knows its format
  for LContents in FContents.Contents do
  begin
    if not (LContents is TBlobResourceContents) or
      not LContents.MimeType.GetValueOrDefault('').StartsWith('image/', True) then
      Continue;

    LStream := TBytesStream.Create(TContentText.Bytes(LContents));
    try
      try
        imgResource.Picture.LoadFromStream(LStream);
        imgResource.Visible := True;
      except
        on E: Exception do
          Log(Format('No preview of %s: %s', [LContents.Uri, E.Message]));
      end;
    finally
      LStream.Free;
    end;
    Exit;
  end;
end;

procedure TfrmMain.actResourceSaveExecute(Sender: TObject);
begin
  dlgResource.FileName := TContentText.FileName(FContents.Contents[0]);
  if dlgResource.Execute then
    TFile.WriteAllBytes(dlgResource.FileName, TContentText.Bytes(FContents.Contents[0]));
end;

procedure TfrmMain.lvPromptsSelectItem(Sender: TObject; Item: TListItem; Selected: Boolean);
var
  LPrompt: TMCPPrompt;
  LArgument: TPromptArgument;
begin
  if not Selected then
    Exit;

  LPrompt := TMCPPrompt(Item.Data);
  if LPrompt = FPrompt then
    Exit;

  memPromptInfo.Text := TDescribe.Prompt(LPrompt);
  memPromptJSON.Text := TDescribe.Definition(LPrompt);
  SetPrompt(LPrompt);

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

procedure TfrmMain.SetPrompt(APrompt: TMCPPrompt);
var
  LArgument: TPromptArgument;
  LNames: TArray<string>;
  LRequired: string;
begin
  LNames := [];
  LRequired := '';
  if Assigned(APrompt) then
    for LArgument in APrompt.Arguments do
    begin
      LNames := LNames + [LArgument.Name];
      if LArgument.Required.GetValueOrDefault(False) then
        if LRequired = '' then
          LRequired := 'Required: ' + LArgument.Name
        else
          LRequired := LRequired + ', ' + LArgument.Name;
    end;

  // No prompt while the editor is filled: that is not the user typing
  FPrompt := nil;
  if Assigned(APrompt) then
    FillEditor(vlePrompt, EditKey(APrompt), LNames)
  else
    FillEditor(vlePrompt, '', []);
  FPrompt := APrompt;

  lblPromptRequired.Caption := LRequired.Replace('&', '&&');
  lblPromptRequired.Hint := LRequired;
  memPromptResult.Clear;
  UpdateControls;
end;

procedure TfrmMain.vlePromptStringsChange(Sender: TObject);
begin
  if Assigned(FPrompt) then
    FArguments.AddOrSetValue(EditKey(FPrompt), vlePrompt.Strings.Text);
end;

procedure TfrmMain.actPromptGetExecute(Sender: TObject);
var
  LName: string;
  LIndex: Integer;
  LArguments: TJSONObject;
  LResult: TGetPromptResult;
  LWatch: TStopwatch;
begin
  LName := FPrompt.Name;
  LArguments := TJSONObject.Create;
  // One left blank is not sent, even if required: what the server says to that is worth seeing
  for LIndex := 0 to vlePrompt.Strings.Count - 1 do
    if vlePrompt.Strings.ValueFromIndex[LIndex] <> '' then
      LArguments.AddPair(vlePrompt.Strings.Names[LIndex], vlePrompt.Strings.ValueFromIndex[LIndex]);

  memPromptResult.Clear;
  LResult := nil;
  LWatch := TStopwatch.StartNew;

  RunWork(Format('Getting %s...', [LName]),
    procedure
    begin
      LResult := FConnection.GetPrompt(LName, LArguments);
    end,
    procedure(AError: Exception)
    var
      LText: string;
    begin
      try
        LText := '';
        if Assigned(LResult) then
          LText := TContentText.Prompt(LResult);
        ShowOutcome(memPromptResult, LName, 'success', LText, LWatch.ElapsedMilliseconds, AError);
      finally
        LResult.Free;
        LArguments.Free;
      end;
    end);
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
