unit MCPExplorer.CallEvents;

{
  What a server says while it runs a call: how far it is and its log messages. It says so only when
  the request asks, with a progress token and a log level in its "_meta". No state, no VCL.
}

interface

uses
  System.SysUtils, System.JSON;

type
  /// <summary>
  ///   One notifications/progress.
  /// </summary>
  TCallProgress = record
    Progress: Double;

    /// <summary>
    ///   What Progress goes up to, 0 when the server does not say.
    /// </summary>
    Total: Double;

    Text: string;

    /// <summary>
    ///   Reads the params of the notification. False when they are not valid, or answer another token.
    /// </summary>
    class function TryRead(AParams: TJSONValue; AToken: Integer; out AProgress: TCallProgress): Boolean; static;

    /// <summary>
    ///   From 0 to 1, or -1 when there is no total.
    /// </summary>
    function Fraction: Double;

    function ToString: string;
  end;

  /// <summary>
  ///   One notifications/message.
  /// </summary>
  TCallMessage = record
    Level: string;
    Logger: string;
    Text: string;

    /// <summary>
    ///   Reads the params of the notification. False when they are not valid.
    /// </summary>
    class function TryRead(AParams: TJSONValue; out AMessage: TCallMessage): Boolean; static;

    function ToString: string;
  end;

  /// <summary>
  ///   Who listens to a call. The two are called from the thread that reads the server, which may not
  ///   be the one that made the call.
  /// </summary>
  TCallListener = record
    OnProgress: TProc<TCallProgress>;
    OnMessage: TProc<TCallMessage>;
  end;

implementation

uses
  MCPConnect.MCP.Types.Base;

{ TCallProgress }

class function TCallProgress.TryRead(AParams: TJSONValue; AToken: Integer; out AProgress: TCallProgress): Boolean;
var
  LToken, LValue: TJSONValue;
begin
  AProgress := Default(TCallProgress);
  if not (AParams is TJSONObject) then
    Exit(False);

  LToken := TJSONObject(AParams).GetValue('progressToken');
  if not (LToken is TJSONNumber) or (LToken.Value <> AToken.ToString) then
    Exit(False);

  LValue := TJSONObject(AParams).GetValue('progress');
  if not (LValue is TJSONNumber) then
    Exit(False);
  AProgress.Progress := TJSONNumber(LValue).AsDouble;

  LValue := TJSONObject(AParams).GetValue('total');
  if LValue is TJSONNumber then
    AProgress.Total := TJSONNumber(LValue).AsDouble;

  LValue := TJSONObject(AParams).GetValue('message');
  if IsJSONString(LValue) then
    AProgress.Text := LValue.Value;
  Result := True;
end;

function TCallProgress.Fraction: Double;
begin
  if Total <= 0 then
    Exit(-1);

  Result := Progress / Total;
  if Result < 0 then
    Result := 0
  else if Result > 1 then
    Result := 1;
end;

function TCallProgress.ToString: string;
begin
  Result := FloatToStr(Progress, TFormatSettings.Invariant);
  if Total > 0 then
    Result := Result + ' of ' + FloatToStr(Total, TFormatSettings.Invariant);
  if Text <> '' then
    Result := Result + ' - ' + Text;
end;

{ TCallMessage }

class function TCallMessage.TryRead(AParams: TJSONValue; out AMessage: TCallMessage): Boolean;
var
  LLevel, LLogger, LData: TJSONValue;
begin
  AMessage := Default(TCallMessage);
  if not (AParams is TJSONObject) then
    Exit(False);

  LLevel := TJSONObject(AParams).GetValue('level');
  LData := TJSONObject(AParams).GetValue('data');
  if not IsJSONString(LLevel) or not Assigned(LData) then
    Exit(False);

  AMessage.Level := LLevel.Value;
  LLogger := TJSONObject(AParams).GetValue('logger');
  if IsJSONString(LLogger) then
    AMessage.Logger := LLogger.Value;

  // The data may be any JSON; a string is its own text
  if IsJSONString(LData) then
    AMessage.Text := LData.Value
  else
    AMessage.Text := LData.ToJSON;
  Result := True;
end;

function TCallMessage.ToString: string;
begin
  Result := Level + ': ';
  if Logger <> '' then
    Result := Result + '[' + Logger + '] ';
  Result := Result + Text;
end;

end.
