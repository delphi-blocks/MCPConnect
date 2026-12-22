unit MCPExplorer.Frame.ToolForm;

{
  The arguments of a tool as a form: a TfraField for each parameter, added when a tool is shown.

  It is a view of the JSON arguments. What it has no field for, a member the schema does not
  declare, stays as it was.
}

interface

uses
  System.SysUtils, System.Classes, System.Types, System.JSON, System.Generics.Collections,
  Vcl.Controls, Vcl.Forms, Vcl.StdCtrls,

  MCPConnect.MCP.Types.Tool,

  MCPExplorer.Frame.Field;

type
  TfraToolForm = class(TFrame)
    sbFields: TScrollBox;
    lblEmpty: TLabel;
    procedure sbFieldsMouseWheel(Sender: TObject; Shift: TShiftState; WheelDelta: Integer; MousePos: TPoint;
      var Handled: Boolean);
  private
    FFields: TObjectList<TfraField>;
    FOthers: TJSONObject;
    FOnChange: TNotifyEvent;
    procedure FieldChange(Sender: TObject);
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    /// <summary>
    ///   Shows the parameters of ATool with the values AArguments has for them. Neither is kept.
    /// </summary>
    procedure ShowTool(ATool: TMCPTool; AArguments: TJSONObject);

    procedure Clear;

    /// <summary>
    ///   The arguments as indented JSON, without the parameters left out or not valid.
    /// </summary>
    function ArgumentsText: string;

    /// <summary>
    ///   The first field with something wrong, nil when there is none.
    /// </summary>
    function FirstInvalid: TfraField;

    /// <summary>
    ///   The user has edited a field.
    /// </summary>
    property OnChange: TNotifyEvent read FOnChange write FOnChange;
  end;

implementation

{$R *.dfm}

uses
  MCPExplorer.ToolFields;

{ TfraToolForm }

constructor TfraToolForm.Create(AOwner: TComponent);
begin
  inherited;
  FFields := TObjectList<TfraField>.Create;
  FOthers := TJSONObject.Create;
end;

destructor TfraToolForm.Destroy;
begin
  FOthers.Free;
  FFields.Free;
  inherited;
end;

procedure TfraToolForm.Clear;
begin
  FFields.Clear;
  FreeAndNil(FOthers);
  FOthers := TJSONObject.Create;
  lblEmpty.Visible := False;
end;

procedure TfraToolForm.ShowTool(ATool: TMCPTool; AArguments: TJSONObject);
var
  LField: TToolField;
  LFrame: TfraField;
begin
  sbFields.DisableAlign;
  try
    Clear;
    sbFields.VertScrollBar.Position := 0;

    FOthers.Free;
    FOthers := AArguments.Clone as TJSONObject;

    for LField in TToolFields.Read(ATool) do
    begin
      LFrame := TfraField.Create(Self);
      FFields.Add(LFrame);
      // They are all of the same class, and an owner wants its names unique
      LFrame.Name := '';
      LFrame.Parent := sbFields;
      LFrame.Width := sbFields.ClientWidth;
      LFrame.Load(LField, AArguments.GetValue(LField.Name));
      if FFields.Count > 1 then
        LFrame.Top := FFields[FFields.Count - 2].Top + FFields[FFields.Count - 2].Height;
      LFrame.Align := alTop;
      LFrame.OnChange := FieldChange;

      FOthers.RemovePair(LField.Name).Free;
    end;
    lblEmpty.Visible := FFields.Count = 0;
  finally
    sbFields.EnableAlign;
  end;
end;

function TfraToolForm.ArgumentsText: string;
var
  LArguments: TJSONObject;
  LFrame: TfraField;
  LPair: TJSONPair;
begin
  LArguments := TJSONObject.Create;
  try
    for LFrame in FFields do
      if Assigned(LFrame.Value) then
        LArguments.AddPair(LFrame.Field.Name, LFrame.Value.Clone as TJSONValue);
    for LPair in FOthers do
      LArguments.AddPair(LPair.Clone as TJSONPair);

    if LArguments.Count = 0 then
      Result := '{}'
    else
      Result := AdjustLineBreaks(LArguments.Format(2), tlbsCRLF);
  finally
    LArguments.Free;
  end;
end;

function TfraToolForm.FirstInvalid: TfraField;
begin
  for Result in FFields do
    if Result.Error <> '' then
      Exit;
  Result := nil;
end;

procedure TfraToolForm.FieldChange(Sender: TObject);
begin
  if Assigned(FOnChange) then
    FOnChange(Self);
end;

procedure TfraToolForm.sbFieldsMouseWheel(Sender: TObject; Shift: TShiftState; WheelDelta: Integer; MousePos: TPoint;
  var Handled: Boolean);
begin
  // A scroll box does not do it by itself
  sbFields.VertScrollBar.Position := sbFields.VertScrollBar.Position - WheelDelta div 2;
  Handled := True;
end;

end.
