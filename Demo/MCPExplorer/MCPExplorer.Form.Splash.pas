unit MCPExplorer.Form.Splash;

{
  The splash screen. It delays nothing: the main form opens behind it, and it closes by
  itself after a moment, or at a click.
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
    ///   Shows the splash screen and returns at once. It frees itself when it closes.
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
  Action := caFree;
end;

end.
