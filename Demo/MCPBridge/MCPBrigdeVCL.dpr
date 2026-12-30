program MCPBrigdeVCL;

uses
  Vcl.Forms,
  MCPBridge.Form.Main in 'MCPBridge.Form.Main.pas' {frmMain};

{$R *.res}

begin
  ReportMemoryLeaksOnShutdown := True;
  Application.Initialize;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TfrmMain, frmMain);
  Application.Run;
end.
