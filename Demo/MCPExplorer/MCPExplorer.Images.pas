unit MCPExplorer.Images;

{
  The logos, for the splash screen and the main form. They are kept larger than they are
  shown, and TVirtualImage scales them, so they stay sharp on a high DPI monitor.

  The forms refer to icLogos in their .dfm: create this data module before them.
}

interface

uses
  System.Classes,
  Vcl.BaseImageCollection, Vcl.ImageCollection;

type
  TdmImages = class(TDataModule)
    icLogos: TImageCollection;
  end;

var
  dmImages: TdmImages;

implementation

{%CLASSGROUP 'Vcl.Controls.TControl'}

{$R *.dfm}

end.
