unit MCPExplorer.Form.Splash;

{
  The splash screen, shown alone: the main form is created behind the scenes and appears
  when the splash screen closes, by itself after a moment or at a click.
}

interface

uses
  System.Classes,
  Vcl.Controls, Vcl.Forms, Vcl.StdCtrls, Vcl.ExtCtrls, Vcl.VirtualImage;

type
  TfrmSplash = class(TForm)
    imgExplorer: TVirtualImage;
    lblTitle: TLabel;
    lblSubtitle: TLabel;
    lblBuiltWith: TLabel;
    imgMCPConnect: TVirtualImage;
    tmrClose: TTimer;
    procedure CloseRequested(Sender: TObject);
    procedure FormClose(Sender: TObject; var Action: TCloseAction);
  protected
    procedure CreateParams(var Params: TCreateParams); override;
  public
    /// <summary>
    ///   Shows the splash screen and returns at once. Call it before Application.Run, which then leaves the
    ///   main form hidden: the splash screen shows it when it closes, and frees itself.
    /// </summary>
    class procedure Display;
  end;

implementation

{$R *.dfm}

uses
  Winapi.Windows,

  MCPExplorer.Images;

class procedure TfrmSplash.Display;
var
  LSplash: TfrmSplash;
begin
  Application.ShowMainForm := False;
  // Not Application.CreateForm, which would make it the main form
  LSplash := TfrmSplash.Create(Application);
  LSplash.Show;
  // No message is processed until Application.Run: paint it now
  LSplash.Update;
end;

procedure TfrmSplash.CreateParams(var Params: TCreateParams);
begin
  inherited;
  Params.Style := Params.Style or WS_BORDER;
  Params.WindowClass.style := Params.WindowClass.style or CS_DROPSHADOW;
end;

procedure TfrmSplash.CloseRequested(Sender: TObject);
begin
  Close;
end;

procedure TfrmSplash.FormClose(Sender: TObject; var Action: TCloseAction);
begin
  tmrClose.Enabled := False;
  // Before this form goes, so that the application stays the active one
  if Assigned(Application.MainForm) then
    Application.MainForm.Show;
  Action := caFree;
end;

end.
