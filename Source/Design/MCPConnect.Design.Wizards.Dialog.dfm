object FormMCPProjectWizard: TFormMCPProjectWizard
  Left = 0
  Top = 0
  BorderIcons = [biSystemMenu]
  BorderStyle = bsDialog
  Caption = 'New MCP Server Project'
  ClientHeight = 527
  ClientWidth = 751
  Color = clWindow
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -12
  Font.Name = 'Segoe UI'
  Font.Style = []
  Position = poScreenCenter
  OnCreate = FormCreate
  TextHeight = 15
  object PanelBanner: TPanel
    Left = 0
    Top = 56
    Width = 220
    Height = 423
    Align = alLeft
    BevelOuter = bvNone
    Color = 15921906
    ParentBackground = False
    TabOrder = 0
    object ImageBanner: TImage
      AlignWithMargins = True
      Left = 10
      Top = 10
      Width = 200
      Height = 403
      Margins.Left = 10
      Margins.Top = 10
      Margins.Right = 10
      Margins.Bottom = 10
      Align = alClient
      Proportional = True
      ExplicitLeft = -2
      ExplicitTop = 6
      ExplicitWidth = 180
      ExplicitHeight = 360
    end
  end
  object PanelButtons: TPanel
    Left = 0
    Top = 479
    Width = 751
    Height = 48
    Align = alBottom
    BevelEdges = [beTop]
    BevelKind = bkFlat
    BevelOuter = bvNone
    BevelWidth = 3
    TabOrder = 3
    DesignSize = (
      751
      46)
    object ButtonBack: TButton
      Left = 473
      Top = 9
      Width = 85
      Height = 27
      Anchors = [akRight, akBottom]
      Caption = '< &Back'
      TabOrder = 0
      OnClick = ButtonBackClick
    end
    object ButtonNext: TButton
      Left = 564
      Top = 9
      Width = 85
      Height = 27
      Anchors = [akRight, akBottom]
      Caption = '&Next >'
      Default = True
      TabOrder = 1
      OnClick = ButtonNextClick
    end
    object ButtonCancel: TButton
      Left = 657
      Top = 9
      Width = 85
      Height = 27
      Anchors = [akRight, akBottom]
      Cancel = True
      Caption = 'Cancel'
      ModalResult = 2
      TabOrder = 2
    end
  end
  object PanelHeader: TPanel
    Left = 0
    Top = 0
    Width = 751
    Height = 56
    Align = alTop
    BevelEdges = [beBottom]
    BevelKind = bkFlat
    BevelOuter = bvNone
    BevelWidth = 2
    Color = clWindow
    ParentBackground = False
    TabOrder = 1
    object LabelPageTitle: TLabel
      Left = 16
      Top = 10
      Width = 102
      Height = 17
      Caption = 'Application type'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clWindowText
      Font.Height = -13
      Font.Name = 'Segoe UI'
      Font.Style = [fsBold]
      ParentFont = False
    end
    object LabelPageHint: TLabel
      Left = 16
      Top = 31
      Width = 392
      Height = 15
      AutoSize = False
      Caption = 'Choose the kind of executable that will host the MCP server.'
    end
  end
  object PageControl: TPageControl
    Left = 220
    Top = 56
    Width = 531
    Height = 423
    ActivePage = TabSecurity
    Align = alClient
    Style = tsFlatButtons
    TabOrder = 2
    object TabAppKind: TTabSheet
      Caption = 'Application'
      DesignSize = (
        523
        390)
      object LabelAppKindHint: TLabel
        Left = 16
        Top = 148
        Width = 385
        Height = 60
        AutoSize = False
        Caption = 
          'A VCL application shows a small form with Start and Stop buttons' +
          ', handy while debugging. A console application is the leaner cho' +
          'ice, and the only one that can serve the STDIO transport. A Wind' +
          'ows service runs unattended and is installed with /install.'
        WordWrap = True
      end
      object RadioGroupAppKind: TRadioGroup
        Left = 16
        Top = 16
        Width = 488
        Height = 113
        Anchors = [akLeft, akTop, akRight]
        Caption = ' Host application '
        ItemIndex = 1
        Items.Strings = (
          'Console application'
          'VCL application (Start / Stop form)'
          'Windows service')
        TabOrder = 0
        OnClick = OptionChanged
      end
    end
    object TabTransport: TTabSheet
      Caption = 'Transport'
      ImageIndex = 1
      DesignSize = (
        523
        390)
      object LabelTransportHint: TLabel
        Left = 16
        Top = 152
        Width = 385
        Height = 60
        AutoSize = False
        Caption = 
          'STDIO is used by desktop MCP clients that spawn the server proce' +
          'ss. Indy embeds an HTTP server in the executable. WebBroker rout' +
          'es the requests through a TWebModule.'
        WordWrap = True
      end
      object RadioGroupTransport: TRadioGroup
        Left = 16
        Top = 16
        Width = 488
        Height = 113
        Anchors = [akLeft, akTop, akRight]
        Caption = ' Transport '
        ItemIndex = 1
        Items.Strings = (
          'STDIO (console only)'
          'HTTP with an embedded Indy server'
          'HTTP through a WebBroker WebModule')
        TabOrder = 0
        OnClick = OptionChanged
      end
    end
    object TabServer: TTabSheet
      Caption = 'Server'
      ImageIndex = 2
      object LabelServerName: TLabel
        Left = 16
        Top = 24
        Width = 65
        Height = 15
        Caption = 'Server name'
      end
      object LabelServerVersion: TLabel
        Left = 216
        Top = 24
        Width = 73
        Height = 15
        Caption = 'Server version'
      end
      object LabelServerPort: TLabel
        Left = 16
        Top = 80
        Width = 22
        Height = 15
        Caption = 'Port'
      end
      object LabelMcpPath: TLabel
        Left = 216
        Top = 80
        Width = 77
        Height = 15
        Caption = 'MCP path info'
      end
      object LabelServiceName: TLabel
        Left = 16
        Top = 136
        Width = 121
        Height = 15
        Caption = 'Windows service name'
        Visible = False
      end
      object EditServerName: TEdit
        Left = 16
        Top = 45
        Width = 185
        Height = 23
        TabOrder = 0
      end
      object EditServerVersion: TEdit
        Left = 216
        Top = 45
        Width = 185
        Height = 23
        TabOrder = 1
      end
      object EditServerPort: TEdit
        Left = 16
        Top = 101
        Width = 185
        Height = 23
        TabOrder = 2
      end
      object EditMcpPath: TEdit
        Left = 216
        Top = 101
        Width = 185
        Height = 23
        TabOrder = 3
      end
      object EditServiceName: TEdit
        Left = 16
        Top = 157
        Width = 185
        Height = 23
        TabOrder = 4
        Visible = False
      end
    end
    object TabSecurity: TTabSheet
      Caption = 'Security'
      ImageIndex = 3
      object GroupCORS: TGroupBox
        Left = 16
        Top = 8
        Width = 385
        Height = 113
        Caption = ' CORS '
        TabOrder = 0
        object LabelCORSMethods: TLabel
          Left = 16
          Top = 55
          Width = 93
          Height = 15
          Caption = 'Allowed methods'
        end
        object LabelCORSOrigins: TLabel
          Left = 200
          Top = 55
          Width = 82
          Height = 15
          Caption = 'Allowed origins'
        end
        object CheckCORS: TCheckBox
          Left = 16
          Top = 32
          Width = 353
          Height = 17
          Caption = 'Enable CORS'
          TabOrder = 0
          OnClick = OptionChanged
        end
        object EditCORSMethods: TEdit
          Left = 16
          Top = 74
          Width = 169
          Height = 23
          TabOrder = 1
        end
        object EditCORSOrigins: TEdit
          Left = 200
          Top = 74
          Width = 169
          Height = 23
          TabOrder = 2
          TextHint = 'empty = any origin'
        end
      end
      object RadioGroupAuth: TRadioGroup
        Left = 16
        Top = 127
        Width = 385
        Height = 58
        Caption = ' Authentication '
        Columns = 3
        ItemIndex = 0
        Items.Strings = (
          'None'
          'Static token'
          'OAuth 2.0')
        TabOrder = 1
        OnClick = OptionChanged
      end
      object PanelToken: TPanel
        Left = 16
        Top = 197
        Width = 385
        Height = 105
        BevelOuter = bvNone
        TabOrder = 2
        Visible = False
        object LabelTokenValue: TLabel
          Left = 0
          Top = 4
          Width = 32
          Height = 15
          Caption = 'Token'
        end
        object LabelTokenLocation: TLabel
          Left = 0
          Top = 52
          Width = 55
          Height = 15
          Caption = 'Read from'
        end
        object LabelTokenHeader: TLabel
          Left = 184
          Top = 52
          Width = 117
          Height = 15
          Caption = 'Header / cookie name'
        end
        object EditTokenValue: TEdit
          Left = 0
          Top = 23
          Width = 369
          Height = 23
          TabOrder = 0
          TextHint = 'my-secret-token'
        end
        object ComboTokenLocation: TComboBox
          Left = 0
          Top = 71
          Width = 169
          Height = 23
          Style = csDropDownList
          ItemIndex = 0
          TabOrder = 1
          Text = 'Authorization: Bearer'
          OnChange = OptionChanged
          Items.Strings = (
            'Authorization: Bearer'
            'Cookie'
            'Custom header')
        end
        object EditTokenHeader: TEdit
          Left = 184
          Top = 71
          Width = 185
          Height = 23
          TabOrder = 2
        end
      end
      object PanelOAuth: TPanel
        Left = 16
        Top = 197
        Width = 385
        Height = 153
        BevelOuter = bvNone
        TabOrder = 3
        Visible = False
        object LabelOAuthResource: TLabel
          Left = 0
          Top = 4
          Width = 114
          Height = 15
          Caption = 'Resource (server URL)'
        end
        object LabelOAuthAuthServer: TLabel
          Left = 184
          Top = 4
          Width = 106
          Height = 15
          Caption = 'Authorization server'
        end
        object LabelOAuthIssuer: TLabel
          Left = 0
          Top = 52
          Width = 72
          Height = 15
          Caption = 'Trusted issuer'
        end
        object LabelOAuthScopes: TLabel
          Left = 184
          Top = 52
          Width = 94
          Height = 15
          Caption = 'Supported scopes'
        end
        object EditOAuthResource: TEdit
          Left = 0
          Top = 23
          Width = 169
          Height = 23
          TabOrder = 0
          TextHint = 'https://localhost:8080'
        end
        object EditOAuthAuthServer: TEdit
          Left = 184
          Top = 23
          Width = 185
          Height = 23
          TabOrder = 1
          TextHint = 'https://login.example.com/v2.0'
        end
        object EditOAuthIssuer: TEdit
          Left = 0
          Top = 71
          Width = 169
          Height = 23
          TabOrder = 2
        end
        object EditOAuthScopes: TEdit
          Left = 184
          Top = 71
          Width = 185
          Height = 23
          TabOrder = 3
          TextHint = 'openid, email, profile'
        end
        object CheckOAuthVerifySignature: TCheckBox
          Left = 0
          Top = 106
          Width = 369
          Height = 17
          Hint = 
            'Uses TJoseTokenValidator: needs the Delphi JOSE library to build ' +
            'and the OpenSSL libraries at run time'
          Caption = 'Verify the token signature (JOSE, needs OpenSSL)'
          ParentShowHint = False
          ShowHint = True
          TabOrder = 4
        end
        object CheckOAuthMetadataProxy: TCheckBox
          Left = 0
          Top = 130
          Width = 369
          Height = 17
          Hint = 
            'Republishes the authorization server metadata locally, adding th' +
            'e PKCE method it does not advertise (e.g. Microsoft Entra ID)'
          Caption = 'Proxy the authorization server metadata (PKCE)'
          ParentShowHint = False
          ShowHint = True
          TabOrder = 5
        end
      end
    end
    object TabOptions: TTabSheet
      Caption = 'Options'
      ImageIndex = 4
      object GroupSamples: TGroupBox
        Left = 16
        Top = 11
        Width = 385
        Height = 90
        Caption = ' Sample code '
        TabOrder = 0
        object CheckSamples: TCheckBox
          Left = 16
          Top = 36
          Width = 353
          Height = 17
          Caption = 'Create a unit with a sample tool, resource and prompt'
          TabOrder = 0
          OnClick = OptionChanged
        end
      end
      object GroupCompatibility: TGroupBox
        Left = 16
        Top = 113
        Width = 385
        Height = 137
        Caption = ' Compatibility '
        TabOrder = 1
        object LabelLegacyWarning: TLabel
          Left = 34
          Top = 60
          Width = 335
          Height = 64
          AutoSize = False
          Caption = 
            'Older clients can connect, but only with a subset of the availab' +
            'le features: every result keeps the 2026-07-28 shape and the ' +
            'validation of the request headers and _meta is relaxed.'
          WordWrap = True
        end
        object CheckLegacy: TCheckBox
          Left = 16
          Top = 36
          Width = 353
          Height = 17
          Caption = 'Accept MCP 2025-06-18 / 2025-11-25 clients (legacy)'
          TabOrder = 0
          OnClick = OptionChanged
        end
      end
      object GroupInstall: TGroupBox
        Left = 16
        Top = 262
        Width = 385
        Height = 113
        Caption = ' Installation '
        TabOrder = 2
        object LabelInstallHint: TLabel
          Left = 34
          Top = 60
          Width = 335
          Height = 45
          AutoSize = False
          Caption =
            'Handles the /mcp:install, /mcp:uninstall and /mcp:status switch' +
            'es, which register the server in the MCP agents found on the mac' +
            'hine. Console applications only.'
          WordWrap = True
        end
        object CheckSelfInstall: TCheckBox
          Left = 16
          Top = 36
          Width = 353
          Height = 17
          Caption = 'Install the server in the MCP agents from the command line'
          TabOrder = 0
          OnClick = OptionChanged
        end
      end
    end
    object TabStorage: TTabSheet
      Caption = 'Storage'
      ImageIndex = 6
      DesignSize = (
        523
        390)
      object LabelStorageHint: TLabel
        Left = 16
        Top = 140
        Width = 385
        Height = 60
        AutoSize = False
        Caption = 
          'Tools reach the store with a [Context] TMCPStorage field. The fil' +
          'es go to a folder of its own next to the executable: a file stor' +
          'e must not share its folder, since destroying it deletes every f' +
          'older under it.'
        WordWrap = True
      end
      object LabelCachingHint: TLabel
        Left = 34
        Top = 244
        Width = 367
        Height = 45
        AutoSize = False
        Caption = 
          'server/discover and the tool, resource and prompt lists are answ' +
          'ered from the store for five minutes. Tool calls, resource reads' +
          ' and prompts are not cached.'
        WordWrap = True
      end
      object RadioGroupStorage: TRadioGroup
        Left = 16
        Top = 16
        Width = 488
        Height = 113
        Anchors = [akLeft, akTop, akRight]
        Caption = ' Key-value store '
        ItemIndex = 0
        Items.Strings = (
          'None'
          'In memory (lost on restart)'
          'Files, in a folder next to the executable')
        TabOrder = 0
        OnClick = OptionChanged
      end
      object CheckResponseCaching: TCheckBox
        Left = 16
        Top = 216
        Width = 385
        Height = 17
        Caption = 'Cache responses in the store'
        TabOrder = 1
        OnClick = OptionChanged
      end
    end
    object TabSummary: TTabSheet
      Caption = 'Summary'
      ImageIndex = 5
      DesignSize = (
        523
        390)
      object MemoSummary: TMemo
        Left = 16
        Top = 12
        Width = 488
        Height = 362
        Anchors = [akLeft, akTop, akRight, akBottom]
        BevelInner = bvNone
        BevelOuter = bvNone
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -12
        Font.Name = 'Consolas'
        Font.Style = []
        ParentFont = False
        ReadOnly = True
        ScrollBars = ssVertical
        TabOrder = 0
      end
    end
  end
end
