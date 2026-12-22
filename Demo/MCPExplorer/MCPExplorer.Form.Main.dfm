object frmMain: TfrmMain
  Left = 0
  Top = 0
  Caption = 'MCP Explorer'
  ClientHeight = 756
  ClientWidth = 1040
  Color = clBtnFace
  Constraints.MinHeight = 596
  Constraints.MinWidth = 860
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
  object pnlConnection: TPanel
    Left = 0
    Top = 0
    Width = 1040
    Height = 236
    Align = alTop
    BevelOuter = bvNone
    TabOrder = 0
    object pnlProfile: TPanel
      Left = 0
      Top = 0
      Width = 1040
      Height = 36
      Align = alTop
      BevelOuter = bvNone
      TabOrder = 0
      DesignSize = (
        1040
        36)
      object lblProfile: TLabel
        Left = 24
        Top = 13
        Width = 34
        Height = 15
        Caption = 'P&rofile'
        FocusControl = cbbProfile
      end
      object cbbProfile: TComboBox
        Left = 108
        Top = 10
        Width = 300
        Height = 23
        Style = csDropDownList
        TabOrder = 0
        OnSelect = cbbProfileSelect
      end
      object btnProfileSave: TButton
        Left = 414
        Top = 9
        Width = 81
        Height = 25
        Action = actProfileSave
        TabOrder = 1
      end
      object btnProfileDelete: TButton
        Left = 501
        Top = 9
        Width = 81
        Height = 25
        Action = actProfileDelete
        TabOrder = 2
      end
      object btnProfileImport: TButton
        Left = 588
        Top = 9
        Width = 81
        Height = 25
        Action = actProfileImport
        TabOrder = 3
      end
      object btnExport: TButton
        Left = 846
        Top = 9
        Width = 178
        Height = 25
        Action = actExport
        Anchors = [akTop, akRight]
        TabOrder = 4
      end
    end
    object pcTransport: TPageControl
      AlignWithMargins = True
      Left = 8
      Top = 44
      Width = 822
      Height = 192
      Margins.Left = 8
      Margins.Top = 8
      Margins.Right = 0
      Margins.Bottom = 0
      ActivePage = tsHTTP
      Align = alClient
      TabOrder = 1
      object tsHTTP: TTabSheet
        Caption = 'HTTP'
        DesignSize = (
          814
          162)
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
          Width = 71
          Height = 15
          Caption = '&Bearer token'
          FocusControl = edtToken
        end
        object lblHeaders: TLabel
          Left = 12
          Top = 75
          Width = 66
          Height = 30
          Caption = '&Headers'#13#10'Name=Value'
          FocusControl = memHeaders
        end
        object edtURL: TEdit
          Left = 96
          Top = 12
          Width = 706
          Height = 23
          Anchors = [akLeft, akTop, akRight]
          TabOrder = 0
          Text = 'http://localhost:8080/mcp'
        end
        object edtToken: TEdit
          Left = 96
          Top = 42
          Width = 706
          Height = 23
          Anchors = [akLeft, akTop, akRight]
          PasswordChar = '*'
          TabOrder = 1
        end
        object memHeaders: TMemo
          Left = 96
          Top = 72
          Width = 706
          Height = 78
          Anchors = [akLeft, akTop, akRight, akBottom]
          ScrollBars = ssVertical
          TabOrder = 2
          WordWrap = False
        end
      end
      object tsStdio: TTabSheet
        Caption = 'stdio'
        ImageIndex = 1
        DesignSize = (
          814
          162)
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
          Width = 72
          Height = 15
          Caption = '&Working dir'
          FocusControl = edtWorkingDir
        end
        object lblArguments: TLabel
          Left = 12
          Top = 75
          Width = 63
          Height = 30
          Caption = '&Arguments'#13#10'one per line'
          FocusControl = memArguments
        end
        object lblEnvironment: TLabel
          Left = 412
          Top = 75
          Width = 68
          Height = 30
          Caption = '&Environment'#13#10'NAME=value'
          FocusControl = memEnvironment
        end
        object edtCommand: TEdit
          Left = 96
          Top = 12
          Width = 619
          Height = 23
          Anchors = [akLeft, akTop, akRight]
          TabOrder = 0
          Text = 'MCPServerStdio.exe'
        end
        object btnBrowse: TButton
          Left = 721
          Top = 11
          Width = 81
          Height = 25
          Anchors = [akTop, akRight]
          Caption = 'Browse...'
          TabOrder = 1
          OnClick = btnBrowseClick
        end
        object edtWorkingDir: TEdit
          Left = 96
          Top = 42
          Width = 706
          Height = 23
          Anchors = [akLeft, akTop, akRight]
          TabOrder = 2
        end
        object memArguments: TMemo
          Left = 96
          Top = 72
          Width = 300
          Height = 78
          Anchors = [akLeft, akTop, akBottom]
          ScrollBars = ssVertical
          TabOrder = 3
          WordWrap = False
        end
        object memEnvironment: TMemo
          Left = 496
          Top = 72
          Width = 306
          Height = 78
          Anchors = [akLeft, akTop, akRight, akBottom]
          ScrollBars = ssVertical
          TabOrder = 4
          WordWrap = False
        end
      end
    end
    object pnlActions: TPanel
      Left = 830
      Top = 36
      Width = 210
      Height = 200
      Align = alRight
      BevelOuter = bvNone
      TabOrder = 2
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
  object pcMain: TPageControl
    AlignWithMargins = True
    Left = 8
    Top = 244
    Width = 1024
    Height = 485
    Margins.Left = 8
    Margins.Top = 8
    Margins.Right = 8
    Margins.Bottom = 8
    ActivePage = tsServer
    Align = alClient
    TabOrder = 1
    object tsServer: TTabSheet
      Caption = 'Server'
      object lvServer: TListView
        Left = 0
        Top = 0
        Width = 500
        Height = 455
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
      end
      object splServer: TSplitter
        Left = 500
        Top = 0
        Width = 5
        Height = 455
        ResizeStyle = rsUpdate
      end
      object pnlInstructions: TPanel
        Left = 505
        Top = 0
        Width = 511
        Height = 455
        Align = alClient
        BevelOuter = bvNone
        TabOrder = 1
        object lblInstructions: TLabel
          AlignWithMargins = True
          Left = 3
          Top = 3
          Width = 505
          Height = 15
          Align = alTop
          Caption = 'Instructions'
        end
        object memInstructions: TMemo
          Left = 0
          Top = 21
          Width = 511
          Height = 434
          Align = alClient
          ReadOnly = True
          ScrollBars = ssVertical
          TabOrder = 0
        end
      end
    end
    object tsTools: TTabSheet
      Caption = 'Tools'
      ImageIndex = 1
      object pnlTools: TPanel
        Left = 0
        Top = 0
        Width = 440
        Height = 455
        Align = alLeft
        BevelOuter = bvNone
        TabOrder = 0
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
          Height = 426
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
        end
      end
      object splTools: TSplitter
        Left = 440
        Top = 0
        Width = 5
        Height = 455
        ResizeStyle = rsUpdate
      end
      object pnlTool: TPanel
        Left = 445
        Top = 0
        Width = 571
        Height = 455
        Align = alClient
        BevelOuter = bvNone
        TabOrder = 1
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
        object splToolInfo: TSplitter
          Left = 0
          Top = 100
          Width = 571
          Height = 5
          Cursor = crVSplit
          Align = alTop
          ResizeStyle = rsUpdate
        end
        object pcTool: TPageControl
          Left = 0
          Top = 105
          Width = 571
          Height = 350
          ActivePage = tsToolParams
          Align = alClient
          TabOrder = 1
          object tsToolParams: TTabSheet
            Caption = 'Parameters'
            object lvToolParams: TListView
              Left = 0
              Top = 0
              Width = 563
              Height = 320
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
            end
          end
          object tsToolJSON: TTabSheet
            Caption = 'Definition'
            ImageIndex = 1
            object memToolJSON: TMemo
              Left = 0
              Top = 0
              Width = 563
              Height = 320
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
            end
          end
          object tsToolCall: TTabSheet
            Caption = 'Call'
            ImageIndex = 2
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
            object splToolCall: TSplitter
              Left = 0
              Top = 170
              Width = 563
              Height = 5
              Cursor = crVSplit
              Align = alTop
              ResizeStyle = rsUpdate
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
                Width = 45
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
              Top = 210
              Width = 563
              Height = 110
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
    object tsResources: TTabSheet
      Caption = 'Resources'
      ImageIndex = 2
      object pnlResources: TPanel
        Left = 0
        Top = 0
        Width = 440
        Height = 455
        Align = alLeft
        BevelOuter = bvNone
        TabOrder = 0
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
          Height = 426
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
        end
      end
      object splResources: TSplitter
        Left = 440
        Top = 0
        Width = 5
        Height = 455
        ResizeStyle = rsUpdate
      end
      object pnlResource: TPanel
        Left = 445
        Top = 0
        Width = 571
        Height = 455
        Align = alClient
        BevelOuter = bvNone
        TabOrder = 1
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
        object splResourceInfo: TSplitter
          Left = 0
          Top = 170
          Width = 571
          Height = 5
          Cursor = crVSplit
          Align = alTop
          ResizeStyle = rsUpdate
        end
        object pcResource: TPageControl
          Left = 0
          Top = 175
          Width = 571
          Height = 280
          ActivePage = tsResourceJSON
          Align = alClient
          TabOrder = 1
          object tsResourceJSON: TTabSheet
            Caption = 'Definition'
            object memResourceJSON: TMemo
              Left = 0
              Top = 0
              Width = 563
              Height = 250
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
            end
          end
          object tsResourceRead: TTabSheet
            Caption = 'Read'
            ImageIndex = 1
            object imgResource: TImage
              Left = 0
              Top = 110
              Width = 563
              Height = 140
              Align = alBottom
              Center = True
              Proportional = True
              Visible = False
            end
            object vleTemplate: TValueListEditor
              Left = 0
              Top = 0
              Width = 563
              Height = 80
              Align = alTop
              KeyOptions = []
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
      object pnlPrompts: TPanel
        Left = 0
        Top = 0
        Width = 440
        Height = 455
        Align = alLeft
        BevelOuter = bvNone
        TabOrder = 0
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
          Height = 426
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
        end
      end
      object splPrompts: TSplitter
        Left = 440
        Top = 0
        Width = 5
        Height = 455
        ResizeStyle = rsUpdate
      end
      object pnlPrompt: TPanel
        Left = 445
        Top = 0
        Width = 571
        Height = 455
        Align = alClient
        BevelOuter = bvNone
        TabOrder = 1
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
        object splPromptInfo: TSplitter
          Left = 0
          Top = 170
          Width = 571
          Height = 5
          Cursor = crVSplit
          Align = alTop
          ResizeStyle = rsUpdate
        end
        object pcPrompt: TPageControl
          Left = 0
          Top = 175
          Width = 571
          Height = 280
          ActivePage = tsPromptArgs
          Align = alClient
          TabOrder = 1
          object tsPromptArgs: TTabSheet
            Caption = 'Arguments'
            object lvPromptArgs: TListView
              Left = 0
              Top = 0
              Width = 563
              Height = 250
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
            end
          end
          object tsPromptJSON: TTabSheet
            Caption = 'Definition'
            ImageIndex = 1
            object memPromptJSON: TMemo
              Left = 0
              Top = 0
              Width = 563
              Height = 250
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
              KeyOptions = []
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
    object tsChecks: TTabSheet
      Caption = 'Checks'
      ImageIndex = 4
      object lvChecks: TListView
        Left = 0
        Top = 0
        Width = 1016
        Height = 455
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
      end
    end
    object tsTraffic: TTabSheet
      Caption = 'Traffic'
      ImageIndex = 5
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
        Height = 418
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
            Width = 50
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
      end
      object splTraffic: TSplitter
        Left = 580
        Top = 37
        Width = 5
        Height = 418
        ResizeStyle = rsUpdate
      end
      object memTraffic: TMemo
        Left = 585
        Top = 37
        Width = 431
        Height = 418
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
    object tsLog: TTabSheet
      Caption = 'Log'
      ImageIndex = 6
      object memLog: TMemo
        Left = 0
        Top = 0
        Width = 1016
        Height = 455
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
      end
    end
  end
  object sbStatus: TStatusBar
    Left = 0
    Top = 737
    Width = 1040
    Height = 19
    Panels = <>
    SimplePanel = True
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
    Filter = 'Programs (*.exe;*.cmd;*.bat)|*.exe;*.cmd;*.bat|All files (*.*)|*.*'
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
