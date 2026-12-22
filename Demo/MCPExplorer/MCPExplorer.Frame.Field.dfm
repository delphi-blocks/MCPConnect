object fraField: TfraField
  Left = 0
  Top = 0
  Width = 540
  Height = 50
  TabOrder = 0
  OnResize = FrameResize
  DesignSize = (
    540
    50)
  object lblName: TLabel
    Left = 6
    Top = 7
    Width = 134
    Height = 15
    AutoSize = False
    EllipsisPosition = epEndEllipsis
    ParentShowHint = False
    ShowHint = True
  end
  object lblInfo: TLabel
    Left = 146
    Top = 30
    Width = 386
    Height = 15
    Anchors = [akLeft, akTop, akRight]
    AutoSize = False
    EllipsisPosition = epEndEllipsis
    ParentShowHint = False
    ShowHint = True
  end
  object memValue: TMemo
    Left = 146
    Top = 4
    Width = 386
    Height = 23
    Anchors = [akLeft, akTop, akRight]
    TabOrder = 0
    Visible = False
    OnChange = memValueChange
  end
  object cbbValue: TComboBox
    Left = 146
    Top = 4
    Width = 386
    Height = 23
    Style = csDropDownList
    Anchors = [akLeft, akTop, akRight]
    TabOrder = 1
    Visible = False
    OnChange = cbbValueChange
  end
end
