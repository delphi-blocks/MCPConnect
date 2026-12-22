unit MCPExplorer.Frame.Field;

{
  One parameter of a tool: its name, the editor its type calls for and, underneath, its description
  or what is wrong with the value.

  The frame has both editors at design time and shows one.
}

interface

uses
  System.SysUtils, System.Classes, System.JSON,
  Vcl.Controls, Vcl.Forms, Vcl.StdCtrls,

  MCPExplorer.ToolFields;

type
  TfraField = class(TFrame)
    lblName: TLabel;
    lblInfo: TLabel;
    memValue: TMemo;
    cbbValue: TComboBox;
    procedure FrameResize(Sender: TObject);
    procedure memValueChange(Sender: TObject);
    procedure cbbValueChange(Sender: TObject);
  private
    FField: TToolField;
    FValue: TJSONValue;
    FError: string;
    FLoading: Boolean;
    FOnChange: TNotifyEvent;
    procedure Edited(AValue: TJSONValue; const AError: string);
    procedure ShowInfo;
    procedure Arrange;
  public
    destructor Destroy; override;

    /// <summary>
    ///   Shows AField with AValue, which is copied; nil is a parameter left out. The frame must have
    ///   its parent already.
    /// </summary>
    procedure Load(const AField: TToolField; AValue: TJSONValue);

    procedure FocusEditor;

    property Field: TToolField read FField;

    /// <summary>
    ///   The value, nil when the parameter is left out or not valid. Until it is edited it is the one
    ///   loaded, even if of another type. Owned here.
    /// </summary>
    property Value: TJSONValue read FValue;

    /// <summary>
    ///   What is wrong with the text typed, empty when nothing is.
    /// </summary>
    property Error: string read FError;

    property OnChange: TNotifyEvent read FOnChange write FOnChange;
  end;

implementation

{$R *.dfm}

uses
  Winapi.Windows, Winapi.Messages, System.Math, Vcl.Graphics;

const
  /// <summary>
  ///   How many lines the editor grows to as they are typed.
  /// </summary>
  MAX_LINES = 8;

{ TfraField }

destructor TfraField.Destroy;
begin
  FValue.Free;
  inherited;
end;

procedure TfraField.Load(const AField: TToolField; AValue: TJSONValue);
var
  LChoice: TFieldChoice;
begin
  FLoading := True;
  try
    FField := AField;
    FreeAndNil(FValue);
    if Assigned(AValue) then
      FValue := AValue.Clone as TJSONValue;
    FError := '';

    lblName.Caption := AField.Name.Replace('&', '&&');
    if AField.Required then
      lblName.Caption := lblName.Caption + ' *';
    lblName.Hint := AField.Name;

    cbbValue.Visible := AField.Kind = TFieldKind.Choice;
    memValue.Visible := not cbbValue.Visible;
    if cbbValue.Visible then
    begin
      // The first one, blank, leaves the parameter out
      cbbValue.Items.Clear;
      cbbValue.Items.Add('');
      for LChoice in AField.Choices do
        cbbValue.Items.Add(LChoice.Caption);
      if Assigned(FValue) and (TToolFields.ChoiceOf(AField, FValue) < 0) then
        FError := FValue.ToJSON + ' is not one of the choices'
      else
        cbbValue.ItemIndex := TToolFields.ChoiceOf(AField, FValue) + 1;
    end
    else
    begin
      memValue.WantReturns := AField.Kind in [TFieldKind.Text, TFieldKind.JSON];
      memValue.Text := TToolFields.ToText(AField, FValue);
      // The JSON may hold a value of another type
      try
        TToolFields.FromText(AField, memValue.Text).Free;
      except
        on E: EConvertError do
          FError := E.Message;
      end;
    end;
  finally
    FLoading := False;
  end;

  ShowInfo;
  Arrange;
end;

procedure TfraField.FocusEditor;
begin
  if cbbValue.Visible then
    cbbValue.SetFocus
  else
    memValue.SetFocus;
end;

procedure TfraField.FrameResize(Sender: TObject);
begin
  // Narrower or wider, the text wraps differently
  if not FLoading then
    Arrange;
end;

procedure TfraField.memValueChange(Sender: TObject);
begin
  if FLoading then
    Exit;

  try
    Edited(TToolFields.FromText(FField, memValue.Text), '');
  except
    on E: EConvertError do
      Edited(nil, E.Message);
  end;
end;

procedure TfraField.cbbValueChange(Sender: TObject);
begin
  if cbbValue.ItemIndex <= 0 then
    Edited(nil, '')
  else
    Edited(TJSONObject.ParseJSONValue(FField.Choices[cbbValue.ItemIndex - 1].JSON, True), '');
end;

procedure TfraField.Edited(AValue: TJSONValue; const AError: string);
begin
  FValue.Free;
  FValue := AValue;
  FError := AError;
  ShowInfo;
  Arrange;
  if Assigned(FOnChange) then
    FOnChange(Self);
end;

procedure TfraField.ShowInfo;
var
  LInfo: string;
begin
  if FError <> '' then
  begin
    LInfo := FError;
    lblInfo.Font.Color := clRed;
  end
  else
  begin
    LInfo := FField.TypeName;
    if (LInfo <> '') and (FField.Description <> '') then
      LInfo := LInfo + ' - ';
    LInfo := LInfo + FField.Description;
    lblInfo.Font.Color := clGrayText;
  end;

  // On one line; the hint has it all
  lblInfo.Caption := LInfo.Replace(#13, '').Replace(#10, ' ').Replace('&', '&&');
  lblInfo.Hint := LInfo;
end;

procedure TfraField.Arrange;
var
  LEditor: TControl;
  LLines, LLineHeight: Integer;
begin
  // Measured, not scaled: the font does not grow exactly as the screen resolution does
  lblName.Canvas.Font := lblName.Font;
  LLineHeight := lblName.Canvas.TextHeight('Wg');
  lblName.Height := LLineHeight;
  lblInfo.Height := LLineHeight;

  LEditor := cbbValue;
  if memValue.Visible then
  begin
    LEditor := memValue;
    LLines := EnsureRange(memValue.Perform(EM_GETLINECOUNT, 0, 0), 1, MAX_LINES);
    memValue.Height := LLines * LLineHeight + ScaleValue(8);
  end;

  lblInfo.Top := LEditor.Top + LEditor.Height + ScaleValue(2);
  Height := lblInfo.Top + lblInfo.Height + ScaleValue(5);
end;

end.
