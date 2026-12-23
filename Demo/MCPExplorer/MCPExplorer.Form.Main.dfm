object frmMain: TfrmMain
  Left = 0
  Top = 0
  Caption = 'MCP Explorer'
  ClientHeight = 885
  ClientWidth = 1040
  Color = clBtnFace
  Constraints.MinHeight = 596
  Constraints.MinWidth = 1028
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -12
  Font.Name = 'Segoe UI'
  Font.Style = []
  Position = poScreenCenter
  OnCloseQuery = FormCloseQuery
  OnCreate = FormCreate
  OnDestroy = FormDestroy
  TextHeight = 15
  object pcMain: TPageControl
    AlignWithMargins = True
    Left = 8
    Top = 233
    Width = 1024
    Height = 625
    Margins.Left = 8
    Margins.Top = 8
    Margins.Right = 8
    Margins.Bottom = 8
    ActivePage = tsServer
    Align = alClient
    TabOrder = 0
    ExplicitLeft = 0
    ExplicitTop = 387
    ExplicitHeight = 485
    object tsServer: TTabSheet
      Caption = 'Server'
      object splServer: TSplitter
        Left = 500
        Top = 0
        Width = 5
        Height = 595
        ResizeStyle = rsUpdate
        ExplicitHeight = 455
      end
      object lvServer: TListView
        Left = 0
        Top = 0
        Width = 500
        Height = 595
        Align = alLeft
        Columns = <
          item
            Caption = 'Property'
            Width = 170
          end
          item
            Caption = 'Value'
            Width = 310
          end>
        HideSelection = False
        ReadOnly = True
        RowSelect = True
        TabOrder = 0
        ViewStyle = vsReport
        ExplicitLeft = 5
      end
      object pnlInstructions: TPanel
        Left = 505
        Top = 0
        Width = 511
        Height = 595
        Align = alClient
        BevelOuter = bvNone
        TabOrder = 1
        ExplicitHeight = 455
        object lblInstructions: TLabel
          AlignWithMargins = True
          Left = 3
          Top = 3
          Width = 505
          Height = 15
          Align = alTop
          Caption = 'Instructions'
          ExplicitWidth = 62
        end
        object memInstructions: TMemo
          Left = 0
          Top = 21
          Width = 511
          Height = 574
          Align = alClient
          ReadOnly = True
          ScrollBars = ssVertical
          TabOrder = 0
          ExplicitHeight = 434
        end
      end
    end
    object tsTools: TTabSheet
      Caption = 'Tools'
      ImageIndex = 1
      object splTools: TSplitter
        Left = 440
        Top = 0
        Width = 5
        Height = 595
        ResizeStyle = rsUpdate
        ExplicitHeight = 455
      end
      object pnlTools: TPanel
        Left = 0
        Top = 0
        Width = 440
        Height = 595
        Align = alLeft
        BevelOuter = bvNone
        TabOrder = 0
        ExplicitHeight = 455
        object edtToolFilter: TEdit
          AlignWithMargins = True
          Left = 3
          Top = 3
          Width = 434
          Height = 23
          Align = alTop
          TabOrder = 0
          TextHint = 'Filter'
          OnChange = edtToolFilterChange
        end
        object lvTools: TListView
          Left = 0
          Top = 29
          Width = 440
          Height = 566
          Align = alClient
          Columns = <
            item
              Caption = 'Name'
              Width = 190
            end
            item
              Caption = 'Description'
              Width = 225
            end>
          HideSelection = False
          ReadOnly = True
          RowSelect = True
          TabOrder = 1
          ViewStyle = vsReport
          OnSelectItem = lvToolsSelectItem
          ExplicitHeight = 426
        end
      end
      object pnlTool: TPanel
        Left = 445
        Top = 0
        Width = 571
        Height = 595
        Align = alClient
        BevelOuter = bvNone
        TabOrder = 1
        ExplicitHeight = 455
        object splToolInfo: TSplitter
          Left = 0
          Top = 100
          Width = 571
          Height = 5
          Cursor = crVSplit
          Align = alTop
          ResizeStyle = rsUpdate
        end
        object memToolInfo: TMemo
          Left = 0
          Top = 0
          Width = 571
          Height = 100
          Align = alTop
          ReadOnly = True
          ScrollBars = ssVertical
          TabOrder = 0
        end
        object pcTool: TPageControl
          Left = 0
          Top = 105
          Width = 571
          Height = 490
          ActivePage = tsToolParams
          Align = alClient
          TabOrder = 1
          ExplicitHeight = 350
          object tsToolParams: TTabSheet
            Caption = 'Parameters'
            object lvToolParams: TListView
              Left = 0
              Top = 0
              Width = 563
              Height = 460
              Align = alClient
              Columns = <
                item
                  Caption = 'Name'
                  Width = 120
                end
                item
                  Caption = 'Type'
                  Width = 110
                end
                item
                  Caption = 'Required'
                  Width = 65
                end
                item
                  Caption = 'Description'
                  Width = 245
                end>
              HideSelection = False
              ReadOnly = True
              RowSelect = True
              TabOrder = 0
              ViewStyle = vsReport
              ExplicitHeight = 320
            end
          end
          object tsToolJSON: TTabSheet
            Caption = 'Definition'
            ImageIndex = 1
            object memToolJSON: TMemo
              Left = 0
              Top = 0
              Width = 563
              Height = 460
              Align = alClient
              Font.Charset = DEFAULT_CHARSET
              Font.Color = clWindowText
              Font.Height = -13
              Font.Name = 'Consolas'
              Font.Style = []
              ParentFont = False
              ReadOnly = True
              ScrollBars = ssBoth
              TabOrder = 0
              WordWrap = False
              ExplicitHeight = 320
            end
          end
          object tsToolCall: TTabSheet
            Caption = 'Call'
            ImageIndex = 2
            object splToolCall: TSplitter
              Left = 0
              Top = 170
              Width = 563
              Height = 5
              Cursor = crVSplit
              Align = alTop
              ResizeStyle = rsUpdate
            end
            object pcArguments: TPageControl
              Left = 0
              Top = 0
              Width = 563
              Height = 170
              ActivePage = tsToolForm
              Align = alTop
              TabOrder = 0
              OnChange = pcArgumentsChange
              object tsToolForm: TTabSheet
                Caption = 'Form'
                inline fraToolForm: TfraToolForm
                  Left = 0
                  Top = 0
                  Width = 555
                  Height = 140
                  Align = alClient
                  TabOrder = 0
                end
              end
              object tsToolArguments: TTabSheet
                Caption = 'JSON'
                ImageIndex = 1
                object memToolArguments: TMemo
                  Left = 0
                  Top = 0
                  Width = 555
                  Height = 140
                  Align = alClient
                  Font.Charset = DEFAULT_CHARSET
                  Font.Color = clWindowText
                  Font.Height = -13
                  Font.Name = 'Consolas'
                  Font.Style = []
                  ParentFont = False
                  ReadOnly = True
                  ScrollBars = ssBoth
                  TabOrder = 0
                  WordWrap = False
                  OnChange = memToolArgumentsChange
                end
              end
            end
            object pnlToolCall: TPanel
              Left = 0
              Top = 175
              Width = 563
              Height = 35
              Align = alTop
              BevelOuter = bvNone
              TabOrder = 1
              DesignSize = (
                563
                35)
              object lblToolLogLevel: TLabel
                Left = 180
                Top = 10
                Width = 47
                Height = 15
                Caption = 'Log level'
              end
              object lblToolLeftOut: TLabel
                Left = 346
                Top = 10
                Width = 209
                Height = 15
                Anchors = [akLeft, akTop, akRight]
                AutoSize = False
                EllipsisPosition = epEndEllipsis
                ParentShowHint = False
                ShowHint = True
              end
              object btnToolCall: TButton
                Left = 4
                Top = 4
                Width = 80
                Height = 27
                Action = actToolCall
                TabOrder = 0
              end
              object btnToolReset: TButton
                Left = 88
                Top = 4
                Width = 80
                Height = 27
                Action = actToolReset
                TabOrder = 1
              end
              object cbbToolLogLevel: TComboBox
                Left = 236
                Top = 6
                Width = 100
                Height = 23
                Style = csDropDownList
                ItemIndex = 0
                TabOrder = 2
                Text = '(none)'
                Items.Strings = (
                  '(none)'
                  'debug'
                  'info'
                  'notice'
                  'warning'
                  'error'
                  'critical'
                  'alert'
                  'emergency')
              end
            end
            object pnlToolProgress: TPanel
              Left = 0
              Top = 210
              Width = 563
              Height = 24
              Align = alTop
              BevelOuter = bvNone
              TabOrder = 3
              Visible = False
              DesignSize = (
                563
                24)
              object lblToolProgress: TLabel
                Left = 180
                Top = 2
                Width = 375
                Height = 19
                Anchors = [akLeft, akTop, akRight]
                AutoSize = False
                EllipsisPosition = epEndEllipsis
                ParentShowHint = False
                ShowHint = True
              end
              object pbTool: TProgressBar
                Left = 5
                Top = 4
                Width = 162
                Height = 14
                Max = 1000
                TabOrder = 0
              end
            end
            object memToolResult: TMemo
              Left = 0
              Top = 234
              Width = 563
              Height = 226
              Align = alClient
              Font.Charset = DEFAULT_CHARSET
              Font.Color = clWindowText
              Font.Height = -13
              Font.Name = 'Consolas'
              Font.Style = []
              ParentFont = False
              ReadOnly = True
              ScrollBars = ssBoth
              TabOrder = 2
              WordWrap = False
              ExplicitHeight = 86
            end
          end
        end
      end
    end
    object tsResources: TTabSheet
      Caption = 'Resources'
      ImageIndex = 2
      object splResources: TSplitter
        Left = 440
        Top = 0
        Width = 5
        Height = 595
        ResizeStyle = rsUpdate
        ExplicitHeight = 455
      end
      object pnlResources: TPanel
        Left = 0
        Top = 0
        Width = 440
        Height = 595
        Align = alLeft
        BevelOuter = bvNone
        TabOrder = 0
        ExplicitHeight = 455
        object edtResourceFilter: TEdit
          AlignWithMargins = True
          Left = 3
          Top = 3
          Width = 434
          Height = 23
          Align = alTop
          TabOrder = 0
          TextHint = 'Filter'
          OnChange = edtResourceFilterChange
        end
        object lvResources: TListView
          Left = 0
          Top = 29
          Width = 440
          Height = 566
          Align = alClient
          Columns = <
            item
              Caption = 'Kind'
              Width = 70
            end
            item
              Caption = 'Name'
              Width = 140
            end
            item
              Caption = 'URI'
              Width = 205
            end>
          HideSelection = False
          ReadOnly = True
          RowSelect = True
          TabOrder = 1
          ViewStyle = vsReport
          OnSelectItem = lvResourcesSelectItem
          ExplicitHeight = 426
        end
      end
      object pnlResource: TPanel
        Left = 445
        Top = 0
        Width = 571
        Height = 595
        Align = alClient
        BevelOuter = bvNone
        TabOrder = 1
        ExplicitHeight = 455
        object splResourceInfo: TSplitter
          Left = 0
          Top = 170
          Width = 571
          Height = 5
          Cursor = crVSplit
          Align = alTop
          ResizeStyle = rsUpdate
        end
        object memResourceInfo: TMemo
          Left = 0
          Top = 0
          Width = 571
          Height = 170
          Align = alTop
          ReadOnly = True
          ScrollBars = ssVertical
          TabOrder = 0
        end
        object pcResource: TPageControl
          Left = 0
          Top = 175
          Width = 571
          Height = 420
          ActivePage = tsResourceJSON
          Align = alClient
          TabOrder = 1
          ExplicitHeight = 280
          object tsResourceJSON: TTabSheet
            Caption = 'Definition'
            object memResourceJSON: TMemo
              Left = 0
              Top = 0
              Width = 563
              Height = 390
              Align = alClient
              Font.Charset = DEFAULT_CHARSET
              Font.Color = clWindowText
              Font.Height = -13
              Font.Name = 'Consolas'
              Font.Style = []
              ParentFont = False
              ReadOnly = True
              ScrollBars = ssBoth
              TabOrder = 0
              WordWrap = False
              ExplicitHeight = 250
            end
          end
          object tsResourceRead: TTabSheet
            Caption = 'Read'
            ImageIndex = 1
            object imgResource: TImage
              Left = 0
              Top = 250
              Width = 563
              Height = 140
              Align = alBottom
              Center = True
              Proportional = True
              Visible = False
              ExplicitTop = 110
            end
            object vleTemplate: TValueListEditor
              Left = 0
              Top = 0
              Width = 563
              Height = 80
              Align = alTop
              ScrollBars = ssVertical
              TabOrder = 0
              TitleCaptions.Strings = (
                'Placeholder'
                'Value')
              Visible = False
              OnStringsChange = vleTemplateStringsChange
              ColWidths = (
                150
                407)
            end
            object pnlResourceRead: TPanel
              Left = 0
              Top = 80
              Width = 563
              Height = 35
              Align = alTop
              BevelOuter = bvNone
              TabOrder = 1
              DesignSize = (
                563
                35)
              object btnResourceRead: TButton
                Left = 4
                Top = 4
                Width = 80
                Height = 27
                Action = actResourceRead
                TabOrder = 0
              end
              object btnResourceSave: TButton
                Left = 88
                Top = 4
                Width = 80
                Height = 27
                Action = actResourceSave
                TabOrder = 1
              end
              object edtResourceUri: TEdit
                Left = 176
                Top = 6
                Width = 379
                Height = 23
                Anchors = [akLeft, akTop, akRight]
                ReadOnly = True
                TabOrder = 2
              end
            end
            object memResourceResult: TMemo
              Left = 0
              Top = 115
              Width = 563
              Height = 135
              Align = alClient
              Font.Charset = DEFAULT_CHARSET
              Font.Color = clWindowText
              Font.Height = -13
              Font.Name = 'Consolas'
              Font.Style = []
              ParentFont = False
              ReadOnly = True
              ScrollBars = ssBoth
              TabOrder = 2
              WordWrap = False
            end
          end
        end
      end
    end
    object tsPrompts: TTabSheet
      Caption = 'Prompts'
      ImageIndex = 3
      object splPrompts: TSplitter
        Left = 440
        Top = 0
        Width = 5
        Height = 595
        ResizeStyle = rsUpdate
        ExplicitHeight = 455
      end
      object pnlPrompts: TPanel
        Left = 0
        Top = 0
        Width = 440
        Height = 595
        Align = alLeft
        BevelOuter = bvNone
        TabOrder = 0
        ExplicitHeight = 455
        object edtPromptFilter: TEdit
          AlignWithMargins = True
          Left = 3
          Top = 3
          Width = 434
          Height = 23
          Align = alTop
          TabOrder = 0
          TextHint = 'Filter'
          OnChange = edtPromptFilterChange
        end
        object lvPrompts: TListView
          Left = 0
          Top = 29
          Width = 440
          Height = 566
          Align = alClient
          Columns = <
            item
              Caption = 'Name'
              Width = 190
            end
            item
              Caption = 'Description'
              Width = 225
            end>
          HideSelection = False
          ReadOnly = True
          RowSelect = True
          TabOrder = 1
          ViewStyle = vsReport
          OnSelectItem = lvPromptsSelectItem
          ExplicitHeight = 426
        end
      end
      object pnlPrompt: TPanel
        Left = 445
        Top = 0
        Width = 571
        Height = 595
        Align = alClient
        BevelOuter = bvNone
        TabOrder = 1
        ExplicitHeight = 455
        object splPromptInfo: TSplitter
          Left = 0
          Top = 170
          Width = 571
          Height = 5
          Cursor = crVSplit
          Align = alTop
          ResizeStyle = rsUpdate
        end
        object memPromptInfo: TMemo
          Left = 0
          Top = 0
          Width = 571
          Height = 170
          Align = alTop
          ReadOnly = True
          ScrollBars = ssVertical
          TabOrder = 0
        end
        object pcPrompt: TPageControl
          Left = 0
          Top = 175
          Width = 571
          Height = 420
          ActivePage = tsPromptArgs
          Align = alClient
          TabOrder = 1
          ExplicitHeight = 280
          object tsPromptArgs: TTabSheet
            Caption = 'Arguments'
            object lvPromptArgs: TListView
              Left = 0
              Top = 0
              Width = 563
              Height = 390
              Align = alClient
              Columns = <
                item
                  Caption = 'Name'
                  Width = 150
                end
                item
                  Caption = 'Required'
                  Width = 65
                end
                item
                  Caption = 'Description'
                  Width = 325
                end>
              HideSelection = False
              ReadOnly = True
              RowSelect = True
              TabOrder = 0
              ViewStyle = vsReport
              ExplicitHeight = 250
            end
          end
          object tsPromptJSON: TTabSheet
            Caption = 'Definition'
            ImageIndex = 1
            object memPromptJSON: TMemo
              Left = 0
              Top = 0
              Width = 563
              Height = 390
              Align = alClient
              Font.Charset = DEFAULT_CHARSET
              Font.Color = clWindowText
              Font.Height = -13
              Font.Name = 'Consolas'
              Font.Style = []
              ParentFont = False
              ReadOnly = True
              ScrollBars = ssBoth
              TabOrder = 0
              WordWrap = False
              ExplicitHeight = 250
            end
          end
          object tsPromptGet: TTabSheet
            Caption = 'Get'
            ImageIndex = 2
            object vlePrompt: TValueListEditor
              Left = 0
              Top = 0
              Width = 563
              Height = 80
              Align = alTop
              ScrollBars = ssVertical
              TabOrder = 0
              TitleCaptions.Strings = (
                'Argument'
                'Value')
              Visible = False
              OnStringsChange = vlePromptStringsChange
              ColWidths = (
                150
                407)
            end
            object pnlPromptGet: TPanel
              Left = 0
              Top = 80
              Width = 563
              Height = 35
              Align = alTop
              BevelOuter = bvNone
              TabOrder = 1
              DesignSize = (
                563
                35)
              object lblPromptRequired: TLabel
                Left = 92
                Top = 10
                Width = 463
                Height = 15
                Anchors = [akLeft, akTop, akRight]
                AutoSize = False
                EllipsisPosition = epEndEllipsis
                ParentShowHint = False
                ShowHint = True
              end
              object btnPromptGet: TButton
                Left = 4
                Top = 4
                Width = 80
                Height = 27
                Action = actPromptGet
                TabOrder = 0
              end
            end
            object memPromptResult: TMemo
              Left = 0
              Top = 115
              Width = 563
              Height = 275
              Align = alClient
              Font.Charset = DEFAULT_CHARSET
              Font.Color = clWindowText
              Font.Height = -13
              Font.Name = 'Consolas'
              Font.Style = []
              ParentFont = False
              ReadOnly = True
              ScrollBars = ssBoth
              TabOrder = 2
              WordWrap = False
              ExplicitHeight = 135
            end
          end
        end
      end
    end
    object tsChecks: TTabSheet
      Caption = 'Checks'
      ImageIndex = 4
      object lvChecks: TListView
        Left = 0
        Top = 0
        Width = 1016
        Height = 595
        Align = alClient
        Columns = <
          item
            Caption = 'Severity'
            Width = 80
          end
          item
            Caption = 'Kind'
            Width = 80
          end
          item
            Caption = 'Item'
            Width = 190
          end
          item
            Caption = 'Finding'
            Width = 640
          end>
        HideSelection = False
        ReadOnly = True
        RowSelect = True
        TabOrder = 0
        ViewStyle = vsReport
        OnCustomDrawItem = lvChecksCustomDrawItem
        OnDblClick = lvChecksDblClick
        ExplicitHeight = 455
      end
    end
    object tsTraffic: TTabSheet
      Caption = 'Traffic'
      ImageIndex = 5
      object splTraffic: TSplitter
        Left = 580
        Top = 37
        Width = 5
        Height = 558
        ResizeStyle = rsUpdate
        ExplicitHeight = 418
      end
      object pnlTrafficBar: TPanel
        Left = 0
        Top = 0
        Width = 1016
        Height = 37
        Align = alTop
        BevelOuter = bvNone
        TabOrder = 0
        object lblTrafficFilter: TLabel
          Left = 8
          Top = 11
          Width = 26
          Height = 15
          Caption = '&Filter'
          FocusControl = edtTrafficFilter
        end
        object edtTrafficFilter: TEdit
          Left = 44
          Top = 7
          Width = 260
          Height = 23
          TabOrder = 0
          TextHint = 'a method, stderr, any text'
          OnChange = edtTrafficFilterChange
        end
        object chkTrafficFollow: TCheckBox
          Left = 320
          Top = 10
          Width = 150
          Height = 17
          Caption = 'Scroll to the &newest'
          Checked = True
          State = cbChecked
          TabOrder = 1
        end
        object btnTrafficClear: TButton
          Left = 480
          Top = 5
          Width = 75
          Height = 27
          Action = actTrafficClear
          TabOrder = 2
        end
        object btnTrafficSave: TButton
          Left = 561
          Top = 5
          Width = 75
          Height = 27
          Action = actTrafficSave
          TabOrder = 3
        end
      end
      object lvTraffic: TListView
        Left = 0
        Top = 37
        Width = 580
        Height = 558
        Align = alLeft
        Columns = <
          item
            Caption = 'Time'
            Width = 90
          end
          item
            Caption = 'Event'
            Width = 70
          end
          item
            Caption = 'Message'
            Width = 230
          end
          item
            Caption = 'Id'
            Width = 45
          end
          item
            Alignment = taRightJustify
            Caption = 'ms'
          end
          item
            Alignment = taRightJustify
            Caption = 'Bytes'
            Width = 65
          end>
        DoubleBuffered = True
        HideSelection = False
        OwnerData = True
        ReadOnly = True
        RowSelect = True
        ParentDoubleBuffered = False
        TabOrder = 1
        ViewStyle = vsReport
        OnCustomDrawItem = lvTrafficCustomDrawItem
        OnData = lvTrafficData
        OnSelectItem = lvTrafficSelectItem
        ExplicitHeight = 418
      end
      object memTraffic: TMemo
        Left = 585
        Top = 37
        Width = 431
        Height = 558
        Align = alClient
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -13
        Font.Name = 'Consolas'
        Font.Style = []
        ParentFont = False
        ReadOnly = True
        ScrollBars = ssBoth
        TabOrder = 2
        WordWrap = False
        ExplicitHeight = 418
      end
    end
    object tsLog: TTabSheet
      Caption = 'Log'
      ImageIndex = 6
      object memLog: TMemo
        Left = 0
        Top = 0
        Width = 1016
        Height = 595
        Align = alClient
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -13
        Font.Name = 'Consolas'
        Font.Style = []
        ParentFont = False
        ReadOnly = True
        ScrollBars = ssBoth
        TabOrder = 0
        WordWrap = False
        ExplicitHeight = 455
      end
    end
  end
  object sbStatus: TStatusBar
    Left = 0
    Top = 866
    Width = 1040
    Height = 19
    Panels = <>
    SimplePanel = True
    ExplicitTop = 737
  end
  object pnlHeader: TPanel
    Left = 0
    Top = 0
    Width = 1040
    Height = 225
    Align = alTop
    TabOrder = 2
    object pnlBuiltWith: TPanel
      Left = 1
      Top = 1
      Width = 122
      Height = 223
      Align = alLeft
      BevelOuter = bvNone
      TabOrder = 0
      object imgExplorer: TVirtualImage
        Left = 0
        Top = 0
        Width = 122
        Height = 123
        Align = alClient
        ImageCollection = dmImages.icLogos
        ImageWidth = 0
        ImageHeight = 0
        ImageIndex = 0
        ImageName = 'explorer'
        ExplicitLeft = 68
        ExplicitTop = 20
        ExplicitWidth = 128
        ExplicitHeight = 128
      end
      object lblTitle: TLabel
        Left = 0
        Top = 123
        Width = 122
        Height = 23
        Align = alBottom
        Alignment = taCenter
        AutoSize = False
        Caption = 'MCP Explorer'
        Font.Charset = ANSI_CHARSET
        Font.Color = clBlack
        Font.Height = -19
        Font.Name = 'Segoe UI Semibold'
        Font.Style = [fsBold]
        ParentFont = False
        ExplicitTop = 70
        ExplicitWidth = 112
      end
      object lblBuiltWith: TLabel
        Left = 0
        Top = 146
        Width = 122
        Height = 22
        Align = alBottom
        Alignment = taCenter
        AutoSize = False
        Caption = 'Built with'
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clGray
        Font.Height = -13
        Font.Name = 'Segoe UI'
        Font.Style = []
        ParentFont = False
        ExplicitLeft = 8
        ExplicitTop = 240
        ExplicitWidth = 264
      end
      object imgMCPConnect: TVirtualImage
        Left = 0
        Top = 168
        Width = 122
        Height = 55
        Align = alBottom
        ImageCollection = dmImages.icLogos
        ImageWidth = 0
        ImageHeight = 0
        ImageIndex = 1
        ImageName = 'mcpconnect'
      end
    end
    object pnlConnection: TPanel
      Left = 123
      Top = 1
      Width = 916
      Height = 223
      Align = alClient
      BevelOuter = bvNone
      TabOrder = 1
      ExplicitLeft = 170
      ExplicitWidth = 870
      ExplicitHeight = 303
      object pnlProfile: TPanel
        Left = 0
        Top = 0
        Width = 916
        Height = 36
        Align = alTop
        BevelOuter = bvNone
        TabOrder = 0
        ExplicitWidth = 936
        DesignSize = (
          916
          36)
        object lblProfile: TLabel
          Left = 12
          Top = 11
          Width = 34
          Height = 15
          Caption = 'P&rofile'
          FocusControl = cbbProfile
        end
        object cbbProfile: TComboBox
          Left = 52
          Top = 11
          Width = 350
          Height = 23
          Style = csDropDownList
          TabOrder = 0
          OnSelect = cbbProfileSelect
        end
        object btnProfileSave: TButton
          Left = 414
          Top = 10
          Width = 81
          Height = 25
          Action = actProfileSave
          TabOrder = 1
        end
        object btnProfileDelete: TButton
          Left = 501
          Top = 10
          Width = 81
          Height = 25
          Action = actProfileDelete
          TabOrder = 2
        end
        object btnProfileImport: TButton
          Left = 588
          Top = 10
          Width = 81
          Height = 25
          Action = actProfileImport
          TabOrder = 3
        end
        object btnExport: TButton
          Left = 722
          Top = 10
          Width = 178
          Height = 25
          Action = actExport
          Anchors = [akTop, akRight]
          TabOrder = 4
          ExplicitLeft = 676
        end
      end
      object pcTransport: TPageControl
        AlignWithMargins = True
        Left = 8
        Top = 44
        Width = 698
        Height = 179
        Margins.Left = 8
        Margins.Top = 8
        Margins.Right = 0
        Margins.Bottom = 0
        ActivePage = tsHTTP
        Align = alClient
        TabOrder = 1
        ExplicitLeft = 512
        ExplicitTop = 66
        ExplicitWidth = 654
        ExplicitHeight = 192
        object tsHTTP: TTabSheet
          Caption = 'HTTP'
          DesignSize = (
            690
            149)
          object lblURL: TLabel
            Left = 12
            Top = 15
            Width = 21
            Height = 15
            Caption = '&URL'
            FocusControl = edtURL
          end
          object lblToken: TLabel
            Left = 12
            Top = 45
            Width = 66
            Height = 15
            Caption = '&Bearer token'
            FocusControl = edtToken
          end
          object lblHeaders: TLabel
            Left = 12
            Top = 75
            Width = 68
            Height = 30
            Caption = '&Headers'#13#10'Name=Value'
            FocusControl = memHeaders
          end
          object edtURL: TEdit
            Left = 96
            Top = 12
            Width = 582
            Height = 23
            Anchors = [akLeft, akTop, akRight]
            TabOrder = 0
            Text = 'http://localhost:8080/mcp'
            ExplicitWidth = 602
          end
          object edtToken: TEdit
            Left = 96
            Top = 42
            Width = 582
            Height = 23
            Anchors = [akLeft, akTop, akRight]
            PasswordChar = '*'
            TabOrder = 1
            ExplicitWidth = 602
          end
          object memHeaders: TMemo
            Left = 96
            Top = 72
            Width = 582
            Height = 65
            Anchors = [akLeft, akTop, akRight, akBottom]
            ScrollBars = ssVertical
            TabOrder = 2
            WordWrap = False
            ExplicitWidth = 602
            ExplicitHeight = 78
          end
        end
        object tsStdio: TTabSheet
          Caption = 'stdio'
          ImageIndex = 1
          DesignSize = (
            690
            149)
          object lblCommand: TLabel
            Left = 12
            Top = 15
            Width = 57
            Height = 15
            Caption = 'C&ommand'
            FocusControl = edtCommand
          end
          object lblWorkingDir: TLabel
            Left = 12
            Top = 45
            Width = 62
            Height = 15
            Caption = '&Working dir'
            FocusControl = edtWorkingDir
          end
          object lblArguments: TLabel
            Left = 12
            Top = 75
            Width = 62
            Height = 30
            Caption = '&Arguments'#13#10'one per line'
            FocusControl = memArguments
          end
          object lblEnvironment: TLabel
            Left = 320
            Top = 75
            Width = 70
            Height = 30
            Caption = '&Environment'#13#10'NAME=value'
            FocusControl = memEnvironment
          end
          object edtCommand: TEdit
            Left = 96
            Top = 12
            Width = 495
            Height = 23
            Anchors = [akLeft, akTop, akRight]
            TabOrder = 0
            Text = 'MCPServerStdio.exe'
            ExplicitWidth = 515
          end
          object btnBrowse: TButton
            Left = 597
            Top = 11
            Width = 81
            Height = 25
            Anchors = [akTop, akRight]
            Caption = 'Browse...'
            TabOrder = 1
            OnClick = btnBrowseClick
            ExplicitLeft = 617
          end
          object edtWorkingDir: TEdit
            Left = 96
            Top = 42
            Width = 582
            Height = 23
            Anchors = [akLeft, akTop, akRight]
            TabOrder = 2
            ExplicitWidth = 602
          end
          object memArguments: TMemo
            Left = 96
            Top = 72
            Width = 210
            Height = 65
            Anchors = [akLeft, akTop, akBottom]
            ScrollBars = ssVertical
            TabOrder = 3
            WordWrap = False
            ExplicitHeight = 78
          end
          object memEnvironment: TMemo
            Left = 402
            Top = 72
            Width = 276
            Height = 65
            Anchors = [akLeft, akTop, akRight, akBottom]
            ScrollBars = ssVertical
            TabOrder = 4
            WordWrap = False
            ExplicitWidth = 296
            ExplicitHeight = 78
          end
        end
      end
      object pnlActions: TPanel
        Left = 706
        Top = 36
        Width = 210
        Height = 187
        Align = alRight
        BevelOuter = bvNone
        TabOrder = 2
        ExplicitLeft = 662
        ExplicitHeight = 200
        object lblProtocol: TLabel
          Left = 16
          Top = 12
          Width = 45
          Height = 15
          Caption = '&Protocol'
          FocusControl = cbbProtocol
        end
        object lblTimeout: TLabel
          Left = 16
          Top = 60
          Width = 99
          Height = 15
          Caption = '&Timeout (seconds)'
          FocusControl = edtTimeout
        end
        object cbbProtocol: TComboBox
          Left = 16
          Top = 30
          Width = 178
          Height = 23
          Style = csDropDownList
          ItemIndex = 0
          TabOrder = 0
          Text = 'Auto'
          Items.Strings = (
            'Auto'
            '2026-07-28 only'
            'Legacy (initialize)')
        end
        object edtTimeout: TEdit
          Left = 16
          Top = 78
          Width = 178
          Height = 23
          MaxLength = 4
          NumbersOnly = True
          TabOrder = 1
          Text = '30'
        end
        object btnConnect: TButton
          Left = 16
          Top = 116
          Width = 86
          Height = 28
          Action = actConnect
          Default = True
          TabOrder = 2
        end
        object btnDisconnect: TButton
          Left = 108
          Top = 116
          Width = 86
          Height = 28
          Action = actDisconnect
          TabOrder = 3
        end
        object btnRefresh: TButton
          Left = 16
          Top = 150
          Width = 86
          Height = 28
          Action = actRefresh
          TabOrder = 4
        end
        object btnCancel: TButton
          Left = 108
          Top = 150
          Width = 86
          Height = 28
          Action = actCancel
          TabOrder = 5
        end
      end
    end
  end
  object aclMain: TActionList
    Left = 648
    Top = 304
    object actConnect: TAction
      Caption = 'Connect'
      OnExecute = actConnectExecute
    end
    object actDisconnect: TAction
      Caption = 'Disconnect'
      OnExecute = actDisconnectExecute
    end
    object actRefresh: TAction
      Caption = 'Refresh'
      ShortCut = 116
      OnExecute = actRefreshExecute
    end
    object actCancel: TAction
      Caption = 'Cancel'
      OnExecute = actCancelExecute
    end
    object actProfileSave: TAction
      Caption = 'Save...'
      OnExecute = actProfileSaveExecute
    end
    object actProfileDelete: TAction
      Caption = 'Delete'
      OnExecute = actProfileDeleteExecute
    end
    object actProfileImport: TAction
      Caption = 'Import...'
      OnExecute = actProfileImportExecute
    end
    object actExport: TAction
      Caption = 'Export definitions...'
      OnExecute = actExportExecute
    end
    object actToolCall: TAction
      Caption = 'Call'
      OnExecute = actToolCallExecute
    end
    object actToolReset: TAction
      Caption = 'Reset'
      OnExecute = actToolResetExecute
    end
    object actResourceRead: TAction
      Caption = 'Read'
      OnExecute = actResourceReadExecute
    end
    object actResourceSave: TAction
      Caption = 'Save...'
      OnExecute = actResourceSaveExecute
    end
    object actPromptGet: TAction
      Caption = 'Get'
      OnExecute = actPromptGetExecute
    end
    object actTrafficClear: TAction
      Caption = 'Clear'
      OnExecute = actTrafficClearExecute
    end
    object actTrafficSave: TAction
      Caption = 'Save...'
      OnExecute = actTrafficSaveExecute
    end
  end
  object dlgCommand: TOpenDialog
    Filter = 
      'Programs (*.exe;*.cmd;*.bat)|*.exe;*.cmd;*.bat|All files (*.*)|*' +
      '.*'
    Options = [ofHideReadOnly, ofPathMustExist, ofFileMustExist, ofEnableSizing]
    Left = 720
    Top = 304
  end
  object dlgImport: TOpenDialog
    Filter = 'MCP client configurations (*.json)|*.json|All files (*.*)|*.*'
    Options = [ofHideReadOnly, ofPathMustExist, ofFileMustExist, ofEnableSizing]
    Title = 'Import the servers of an MCP client'
    Left = 640
    Top = 432
  end
  object dlgExport: TSaveDialog
    DefaultExt = 'json'
    Filter = 'JSON (*.json)|*.json|All files (*.*)|*.*'
    Options = [ofOverwritePrompt, ofHideReadOnly, ofPathMustExist, ofEnableSizing]
    Left = 720
    Top = 432
  end
  object dlgResource: TSaveDialog
    Filter = 'All files (*.*)|*.*'
    Options = [ofOverwritePrompt, ofHideReadOnly, ofPathMustExist, ofEnableSizing]
    Left = 640
    Top = 368
  end
  object dlgTraffic: TSaveDialog
    DefaultExt = 'jsonl'
    Filter = 'JSON Lines (*.jsonl)|*.jsonl|All files (*.*)|*.*'
    Options = [ofOverwritePrompt, ofHideReadOnly, ofPathMustExist, ofEnableSizing]
    Left = 720
    Top = 368
  end
  object tmrCancel: TTimer
    Enabled = False
    Interval = 250
    OnTimer = tmrCancelTimer
    Left = 792
    Top = 304
  end
end
