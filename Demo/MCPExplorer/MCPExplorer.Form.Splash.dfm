object frmSplash: TfrmSplash
  Left = 0
  Top = 0
  BorderStyle = bsNone
  Caption = 'MCP Explorer'
  ClientHeight = 436
  ClientWidth = 292
  Color = clWhite
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clBlack
  Font.Height = -12
  Font.Name = 'Segoe UI'
  Font.Style = []
  FormStyle = fsStayOnTop
  Position = poScreenCenter
  OnClick = CloseRequested
  OnClose = FormClose
  TextHeight = 15
  object imgExplorer: TVirtualImage
    Left = 0
    Top = 0
    Width = 292
    Height = 246
    Align = alClient
    ImageCollection = dmImages.icLogos
    ImageWidth = 0
    ImageHeight = 0
    ImageIndex = 0
    ImageName = 'explorer'
    OnClick = CloseRequested
    ExplicitLeft = 68
    ExplicitTop = 20
    ExplicitWidth = 128
    ExplicitHeight = 128
  end
  object lblTitle: TLabel
    Left = 0
    Top = 246
    Width = 292
    Height = 40
    Align = alBottom
    Alignment = taCenter
    AutoSize = False
    Caption = 'MCP Explorer'
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clBlack
    Font.Height = -28
    Font.Name = 'Segoe UI'
    Font.Style = []
    ParentFont = False
    OnClick = CloseRequested
    ExplicitLeft = 8
    ExplicitTop = 168
    ExplicitWidth = 264
  end
  object lblSubtitle: TLabel
    Left = 0
    Top = 286
    Width = 292
    Height = 20
    Align = alBottom
    Alignment = taCenter
    AutoSize = False
    Caption = 'A client for MCP servers'
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clGray
    Font.Height = -13
    Font.Name = 'Segoe UI'
    Font.Style = []
    ParentFont = False
    OnClick = CloseRequested
    ExplicitLeft = 8
    ExplicitTop = 214
    ExplicitWidth = 264
  end
  object lblBuiltWith: TLabel
    Left = 0
    Top = 306
    Width = 292
    Height = 22
    Align = alBottom
    Alignment = taCenter
    AutoSize = False
    Caption = 'Built with'
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clGray
    Font.Height = -15
    Font.Name = 'Segoe UI'
    Font.Style = []
    ParentFont = False
    OnClick = CloseRequested
    ExplicitLeft = 8
    ExplicitTop = 240
    ExplicitWidth = 264
  end
  object imgMCPConnect: TVirtualImage
    Left = 0
    Top = 328
    Width = 292
    Height = 108
    Align = alBottom
    ImageCollection = dmImages.icLogos
    ImageWidth = 0
    ImageHeight = 0
    ImageIndex = 1
    ImageName = 'mcpconnect'
    OnClick = CloseRequested
  end
  object tmrClose: TTimer
    Interval = 2500
    OnTimer = CloseRequested
    Left = 24
    Top = 16
  end
end
