object fraToolForm: TfraToolForm
  Left = 0
  Top = 0
  Width = 555
  Height = 140
  TabOrder = 0
  object sbFields: TScrollBox
    Left = 0
    Top = 0
    Width = 555
    Height = 140
    HorzScrollBar.Visible = False
    VertScrollBar.Tracking = True
    Align = alClient
    BorderStyle = bsNone
    ParentBackground = True
    TabOrder = 0
    OnMouseWheel = sbFieldsMouseWheel
    object lblEmpty: TLabel
      Left = 6
      Top = 7
      Width = 145
      Height = 15
      Caption = 'The tool has no parameters'
      Visible = False
    end
  end
end
