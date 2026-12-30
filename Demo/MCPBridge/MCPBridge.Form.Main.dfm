object frmMain: TfrmMain
  Left = 0
  Top = 0
  Caption = 'SmartCoreAI + MCPConnect - local MCP tools'
  ClientHeight = 620
  ClientWidth = 1063
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -12
  Font.Name = 'Segoe UI'
  Font.Style = []
  Position = poScreenCenter
  ShowHint = True
  OnCloseQuery = FormCloseQuery
  OnCreate = FormCreate
  OnDestroy = FormDestroy
  TextHeight = 15
  object splTools: TSplitter
    Left = 240
    Top = 76
    Width = 4
    Height = 544
  end
  object pnlTop: TPanel
    Left = 0
    Top = 0
    Width = 1063
    Height = 76
    Align = alTop
    BevelOuter = bvNone
    TabOrder = 0
    object lblServer: TLabel
      Left = 8
      Top = 12
      Width = 60
      Height = 15
      Caption = 'MCP server'
    end
    object lblPrefix: TLabel
      Left = 575
      Top = 12
      Width = 29
      Height = 15
      Caption = 'Prefix'
    end
    object lblToken: TLabel
      Left = 739
      Top = 12
      Width = 32
      Height = 15
      Caption = 'Token'
    end
    object lblDriver: TLabel
      Left = 8
      Top = 46
      Width = 44
      Height = 15
      Caption = 'Provider'
    end
    object lblModel: TLabel
      Left = 232
      Top = 46
      Width = 34
      Height = 15
      Caption = 'Model'
    end
    object lblAPIKey: TLabel
      Left = 480
      Top = 46
      Width = 39
      Height = 15
      Caption = 'API key'
    end
    object lblStatus: TLabel
      Left = 800
      Top = 46
      Width = 79
      Height = 15
      Caption = 'Not connected'
    end
    object cbServer: TComboBox
      Left = 80
      Top = 8
      Width = 475
      Height = 23
      Hint = 'A stdio command line, "npx <package> ..." or an http(s):// URL'
      TabOrder = 0
      Items.Strings = (
        'npx -y @modelcontextprotocol/server-everything'
        'http://localhost:8080/mcp')
    end
    object edPrefix: TEdit
      Left = 611
      Top = 8
      Width = 113
      Height = 23
      Hint = 
        'Put before the names of this server'#39's tools (prefix_tool). Empty' +
        ': derived from the server'
      MaxLength = 32
      TabOrder = 1
    end
    object edToken: TEdit
      Left = 779
      Top = 8
      Width = 160
      Height = 23
      Hint = 'Bearer token, HTTP only'
      PasswordChar = '*'
      TabOrder = 2
    end
    object btnConnect: TButton
      Left = 951
      Top = 7
      Width = 100
      Height = 25
      Hint = 
        'Adds the server: its tools join those of the servers already con' +
        'nected'
      Caption = 'Connect'
      TabOrder = 3
      OnClick = btnConnectClick
    end
    object cbDriver: TComboBox
      Left = 80
      Top = 42
      Width = 137
      Height = 23
      Style = csDropDownList
      TabOrder = 4
      OnChange = cbDriverChange
      Items.Strings = (
        'Claude'
        'OpenAI'
        'Gemini'
        'Ollama')
    end
    object edModel: TEdit
      Left = 272
      Top = 42
      Width = 193
      Height = 23
      TabOrder = 5
    end
    object edAPIKey: TEdit
      Left = 528
      Top = 42
      Width = 257
      Height = 23
      Hint = 
        'Empty: the provider'#39's environment variable (ANTHROPIC_API_KEY, .' +
        '..)'
      PasswordChar = '*'
      TabOrder = 6
    end
  end
  object pnlTools: TPanel
    Left = 0
    Top = 76
    Width = 240
    Height = 544
    Align = alLeft
    BevelOuter = bvNone
    TabOrder = 1
    object lblServers: TLabel
      AlignWithMargins = True
      Left = 8
      Top = 4
      Width = 229
      Height = 15
      Margins.Left = 8
      Margins.Top = 4
      Align = alTop
      Caption = 'MCP servers'
      ExplicitWidth = 65
    end
    object lblTools: TLabel
      AlignWithMargins = True
      Left = 8
      Top = 163
      Width = 229
      Height = 15
      Margins.Left = 8
      Margins.Top = 4
      Align = alTop
      Caption = 'Bridged tools'
      ExplicitWidth = 70
    end
    object lbServers: TListBox
      AlignWithMargins = True
      Left = 8
      Top = 25
      Width = 229
      Height = 100
      Margins.Left = 8
      Align = alTop
      ItemHeight = 15
      TabOrder = 0
      OnClick = lbServersClick
    end
    object btnDisconnect: TButton
      AlignWithMargins = True
      Left = 8
      Top = 131
      Width = 229
      Height = 25
      Hint = 'Removes the selected server and its tools'
      Margins.Left = 8
      Align = alTop
      Caption = 'Disconnect'
      TabOrder = 1
      OnClick = btnDisconnectClick
    end
    object lbTools: TListBox
      AlignWithMargins = True
      Left = 8
      Top = 184
      Width = 229
      Height = 352
      Margins.Left = 8
      Margins.Bottom = 8
      Align = alClient
      ItemHeight = 15
      TabOrder = 2
      OnClick = lbToolsClick
    end
  end
  object pnlChat: TPanel
    Left = 244
    Top = 76
    Width = 819
    Height = 544
    Align = alClient
    BevelOuter = bvNone
    TabOrder = 2
    object mmHistory: TMemo
      AlignWithMargins = True
      Left = 3
      Top = 3
      Width = 808
      Height = 418
      Margins.Right = 8
      Align = alClient
      ReadOnly = True
      ScrollBars = ssVertical
      TabOrder = 0
    end
    object pnlPrompt: TPanel
      Left = 0
      Top = 424
      Width = 819
      Height = 120
      Align = alBottom
      BevelOuter = bvNone
      TabOrder = 1
      object mmPrompt: TMemo
        AlignWithMargins = True
        Left = 3
        Top = 3
        Width = 693
        Height = 109
        Margins.Bottom = 8
        Align = alClient
        Lines.Strings = (
          
            'Which tools can you use? Call one that needs no arguments and te' +
            'll me what it returned.')
        ScrollBars = ssVertical
        TabOrder = 0
        OnChange = mmPromptChange
      end
      object pnlButtons: TPanel
        Left = 699
        Top = 0
        Width = 120
        Height = 120
        Align = alRight
        BevelOuter = bvNone
        TabOrder = 1
        object btnSend: TButton
          Left = 8
          Top = 3
          Width = 104
          Height = 30
          Caption = 'Send'
          Default = True
          TabOrder = 0
          OnClick = btnSendClick
        end
        object btnCancel: TButton
          Left = 8
          Top = 39
          Width = 104
          Height = 30
          Caption = 'Cancel'
          TabOrder = 1
          OnClick = btnCancelClick
        end
      end
    end
  end
  object AIConnection: TAIConnection
    DriverName = 'Claude'
    Left = 112
    Top = 168
  end
  object AIChatAgent: TAIChatAgent
    Connection = AIConnection
    Instructions.Strings = (
      'You are a helpful assistant.'
      'Use the tools when they can answer the question.')
    Tools.Functions = <>
    Tools.Agents = <>
    Tools.MCPServers = <>
    AutoRegisterInvokables = False
    Skills = <>
    Stream = True
    OnConfigure = AIChatAgentConfigure
    OnToolCall = AIChatAgentToolCall
    OnError = AIChatAgentError
    OnCancelled = AIChatAgentCancelled
    OnStarted = AIChatAgentStarted
    OnPartial = AIChatAgentPartial
    OnComplete = AIChatAgentComplete
    Left = 112
    Top = 232
  end
end
