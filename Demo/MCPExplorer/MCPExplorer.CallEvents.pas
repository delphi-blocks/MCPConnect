unit MCPExplorer.CallEvents;

{
  What a server says while it runs a call: how far it is and its log messages. TMCPClient tells it to
  the listener of the call, with objects that last as long as the callback: these are copies the form
  can queue, and their text. No state, no VCL.
}

interface

uses
  MCPConnect.MCP.Types.Notifications;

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

    class function From(AParams: TProgressNotificationParams): TCallProgress; static;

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

    class function From(AParams: TLoggingMessageNotificationParams): TCallMessage; static;

    function ToString: string;
  end;

implementation

uses
  System.SysUtils, System.TypInfo, System.JSON,

  MCPConnect.MCP.Types.Base;

{ TCallProgress }

class function TCallProgress.From(AParams: TProgressNotificationParams): TCallProgress;
begin
  Result := Default(TCallProgress);
  Result.Progress := AParams.Progress;
  if AParams.Total.HasValue then
    Result.Total := AParams.Total.Value;
  if AParams.Message.HasValue then
    Result.Text := AParams.Message.Value;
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

class function TCallMessage.From(AParams: TLoggingMessageNotificationParams): TCallMessage;
begin
  Result := Default(TCallMessage);
  Result.Level := GetEnumName(TypeInfo(TMCPLogLevel), Ord(AParams.Level)).ToLower;
  if AParams.Logger.HasValue then
    Result.Logger := AParams.Logger.Value;

  // The data may be any JSON; a string is its own text
  if IsJSONString(AParams.Data) then
    Result.Text := AParams.Data.Value
  else
    Result.Text := AParams.Data.ToJSON;
end;

function TCallMessage.ToString: string;
begin
  Result := Level + ': ';
  if Logger <> '' then
    Result := Result + '[' + Logger + '] ';
  Result := Result + Text;
end;

end.
