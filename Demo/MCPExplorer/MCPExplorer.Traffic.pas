unit MCPExplorer.Traffic;

{
  What the Traffic tab shows: the events of TMCPClient.OnTrace, with each answer paired to the
  request it belongs to. No VCL, and used on the main thread only.
}

interface

{$SCOPEDENUMS ON}

uses
  System.SysUtils, System.Classes, System.JSON, System.Generics.Collections,

  MCPConnect.Client;

type
  /// <summary>
  ///   One row of the traffic.
  /// </summary>
  TTrafficEntry = class
  private
    FNumber: Integer;
    FTime: TDateTime;
    FEvent: TMCPTraceEvent;
    FTitle: string;
    FId: string;
    FElapsedMs: Int64;
    FIsError: Boolean;
    function GetSize: Integer;
  public
    /// <summary>
    ///   What happened, in a word or two: "Sent", "HTTP 200", "stderr".
    /// </summary>
    function KindName: string;

    /// <summary>
    ///   The whole event: the HTTP request or status line and the headers when it has them, then the
    ///   text, indented when it is JSON.
    /// </summary>
    function Details: string;

    /// <summary>
    ///   True when AText is somewhere in the event, whatever its case. An empty AText matches all.
    /// </summary>
    function Matches(const AText: string): Boolean;

    /// <summary>
    ///   The entry as one JSON object. The caller owns it.
    /// </summary>
    function ToJSON: TJSONObject;

    /// <summary>
    ///   Counts from 1 and is never reused, so it still tells which entry this was once it is gone.
    /// </summary>
    property Number: Integer read FNumber;

    property Time: TDateTime read FTime;
    property Event: TMCPTraceEvent read FEvent;

    /// <summary>
    ///   The method a message is about, answers included, or the start of a text that is not JSON-RPC.
    /// </summary>
    property Title: string read FTitle;

    /// <summary>
    ///   The JSON-RPC id, empty when there is none.
    /// </summary>
    property Id: string read FId;

    /// <summary>
    ///   Milliseconds since the request this answers was sent, -1 when it answers none.
    /// </summary>
    property ElapsedMs: Int64 read FElapsedMs;

    /// <summary>
    ///   A JSON-RPC error, a tool that reported a failure, an HTTP status from 400 up or a transport
    ///   failure.
    /// </summary>
    property IsError: Boolean read FIsError;

    /// <summary>
    ///   The size of the text in bytes, as UTF-8.
    /// </summary>
    property Size: Integer read GetSize;
  end;

  /// <summary>
  ///   The entries, oldest first, and the ones the filter lets through.
  /// </summary>
  TTrafficLog = class
  private const
    /// <summary>
    ///   How many entries are kept. Past it the oldest go, TRIM_COUNT at a time.
    /// </summary>
    MAX_ENTRIES = 5000;

    TRIM_COUNT = 500;
  private type
    TPendingRequest = record
      Method: string;
      Stamp: Int64;
    end;
  private
    FEntries: TObjectList<TTrafficEntry>;
    FVisible: TList<TTrafficEntry>;
    FPending: TDictionary<string, TPendingRequest>;
    FExchanges: TDictionary<Integer, string>;
    FFilter: string;
    FLastNumber: Integer;

    procedure ReadMessage(AEntry: TTrafficEntry; AStamp: Int64);
    procedure Trim;
    procedure SetFilter(const AValue: string);
    function GetCount: Integer;
  public
    constructor Create;
    destructor Destroy; override;

    /// <summary>
    ///   Adds an event that happened at ATime. AStamp is TStopwatch.GetTimeStamp at that moment.
    /// </summary>
    /// <returns>
    ///   True when older entries were dropped to make room, so the visible ones moved.
    /// </returns>
    function Add(const AEvent: TMCPTraceEvent; ATime: TDateTime; AStamp: Int64): Boolean;

    procedure Clear;

    /// <summary>
    ///   Where the entry ANumber is among the visible ones, -1 when it is not.
    /// </summary>
    function VisibleIndexOf(ANumber: Integer): Integer;

    /// <summary>
    ///   Writes the visible entries to AFileName as JSON Lines, UTF-8.
    /// </summary>
    procedure SaveToFile(const AFileName: string);

    /// <summary>
    ///   All the entries, visible or not.
    /// </summary>
    property Count: Integer read GetCount;

    property Visible: TList<TTrafficEntry> read FVisible;

    /// <summary>
    ///   Only the entries that contain this text are visible; empty shows them all.
    /// </summary>
    property Filter: string read FFilter write SetFilter;
  end;

implementation

uses
  System.DateUtils, System.Diagnostics, System.StrUtils;

const
  // Enough to fill the column: the details have it whole
  TITLE_LENGTH = 200;

function StartOf(const AText: string): string;
begin
  Result := Copy(AText, 1, TITLE_LENGTH).Replace(#13, '').Replace(#10, ' ');
end;

{ TTrafficEntry }

function TTrafficEntry.GetSize: Integer;
begin
  Result := TEncoding.UTF8.GetByteCount(FEvent.Text);
end;

function TTrafficEntry.KindName: string;
begin
  case FEvent.Kind of
    TMCPTraceKind.Sent: Result := 'Sent';
    TMCPTraceKind.Response: Result := Format('HTTP %d', [FEvent.StatusCode]);
    TMCPTraceKind.Received: Result := 'Received';
    TMCPTraceKind.ServerOutput: Result := 'stderr';
  else
    Result := 'Failed';
  end;
end;

function TTrafficEntry.Matches(const AText: string): Boolean;
begin
  Result := (AText = '') or ContainsText(KindName, AText) or ContainsText(FTitle, AText) or
    ContainsText(FEvent.Text, AText);
end;

function TTrafficEntry.Details: string;
var
  LLines: TStringList;
  LHeader: TPair<string, string>;
  LJSON: TJSONValue;
  LText: string;
begin
  LLines := TStringList.Create;
  try
    if FEvent.Method <> '' then
      LLines.Add(FEvent.Method + ' ' + FEvent.URL)
    else if FEvent.Kind = TMCPTraceKind.Response then
      LLines.Add(KindName);

    for LHeader in FEvent.Headers do
      LLines.Add(LHeader.Key + ': ' + LHeader.Value);

    LText := FEvent.Text;
    LJSON := TJSONObject.ParseJSONValue(LText);
    try
      // A bare number or word in stderr parses too, and gains nothing from it
      if (LJSON is TJSONObject) or (LJSON is TJSONArray) then
        LText := LJSON.Format(2);
    finally
      LJSON.Free;
    end;

    if (LLines.Count > 0) and (LText <> '') then
      LLines.Add('');
    Result := AdjustLineBreaks(LLines.Text + LText, tlbsCRLF);
  finally
    LLines.Free;
  end;
end;

function TTrafficEntry.ToJSON: TJSONObject;
var
  LHeaders: TJSONArray;
  LHeader: TPair<string, string>;
begin
  Result := TJSONObject.Create;
  Result.AddPair('time', DateToISO8601(FTime, False));
  Result.AddPair('kind', KindName);
  if FEvent.Exchange > 0 then
    Result.AddPair('exchange', TJSONNumber.Create(FEvent.Exchange));
  if FElapsedMs >= 0 then
    Result.AddPair('elapsedMs', TJSONNumber.Create(FElapsedMs));
  if FEvent.Method <> '' then
  begin
    Result.AddPair('method', FEvent.Method);
    Result.AddPair('url', FEvent.URL);
  end;

  if Length(FEvent.Headers) > 0 then
  begin
    // An array of lines: a header may come more than once
    LHeaders := TJSONArray.Create;
    Result.AddPair('headers', LHeaders);
    for LHeader in FEvent.Headers do
      LHeaders.Add(LHeader.Key + ': ' + LHeader.Value);
  end;

  // A string, not the parsed message: what travelled, to the character
  Result.AddPair('text', FEvent.Text);
end;

{ TTrafficLog }

constructor TTrafficLog.Create;
begin
  inherited Create;
  FEntries := TObjectList<TTrafficEntry>.Create(True);
  FVisible := TList<TTrafficEntry>.Create;
  FPending := TDictionary<string, TPendingRequest>.Create;
  FExchanges := TDictionary<Integer, string>.Create;
end;

destructor TTrafficLog.Destroy;
begin
  FExchanges.Free;
  FPending.Free;
  FVisible.Free;
  FEntries.Free;
  inherited;
end;

function TTrafficLog.GetCount: Integer;
begin
  Result := FEntries.Count;
end;

procedure TTrafficLog.Clear;
begin
  // The requests still waiting are kept: their answers may be on the way
  FVisible.Clear;
  FEntries.Clear;
end;

procedure TTrafficLog.SetFilter(const AValue: string);
var
  LEntry: TTrafficEntry;
begin
  FFilter := AValue;
  FVisible.Clear;
  for LEntry in FEntries do
    if LEntry.Matches(FFilter) then
      FVisible.Add(LEntry);
end;

function TTrafficLog.VisibleIndexOf(ANumber: Integer): Integer;
begin
  for Result := 0 to FVisible.Count - 1 do
    if FVisible[Result].Number = ANumber then
      Exit;
  Result := -1;
end;

procedure TTrafficLog.Trim;
var
  LGone: Integer;
begin
  // Both lists are in the same order, so what goes is at the start of each
  LGone := 0;
  while (LGone < FVisible.Count) and (FVisible[LGone].Number <= FEntries[TRIM_COUNT - 1].Number) do
    Inc(LGone);
  FVisible.DeleteRange(0, LGone);
  FEntries.DeleteRange(0, TRIM_COUNT);
end;

function TTrafficLog.Add(const AEvent: TMCPTraceEvent; ATime: TDateTime; AStamp: Int64): Boolean;
var
  LEntry: TTrafficEntry;
  LMethod: string;
begin
  Result := FEntries.Count >= MAX_ENTRIES;
  if Result then
    Trim;

  LEntry := TTrafficEntry.Create;
  FEntries.Add(LEntry);
  Inc(FLastNumber);
  LEntry.FNumber := FLastNumber;
  LEntry.FTime := ATime;
  LEntry.FEvent := AEvent;
  LEntry.FElapsedMs := -1;
  // Over HTTP the transport has already measured it
  if (AEvent.Exchange > 0) and (AEvent.Kind <> TMCPTraceKind.Sent) then
    LEntry.FElapsedMs := AEvent.ElapsedMs;

  case AEvent.Kind of
    TMCPTraceKind.Sent, TMCPTraceKind.Received:
      ReadMessage(LEntry, AStamp);
    TMCPTraceKind.Response:
    begin
      LEntry.FIsError := AEvent.StatusCode >= 400;
      if FExchanges.TryGetValue(AEvent.Exchange, LMethod) then
        LEntry.FTitle := LMethod;
    end;
  else
    LEntry.FTitle := StartOf(AEvent.Text);
    LEntry.FIsError := AEvent.Kind = TMCPTraceKind.Failed;
  end;

  // The last event of an exchange, or nearly: a plain JSON answer comes after it, and has an id
  if AEvent.Kind in [TMCPTraceKind.Response, TMCPTraceKind.Failed] then
    FExchanges.Remove(AEvent.Exchange)
  else if (AEvent.Kind = TMCPTraceKind.Sent) and (AEvent.Exchange > 0) then
    FExchanges.AddOrSetValue(AEvent.Exchange, LEntry.FTitle);

  if LEntry.Matches(FFilter) then
    FVisible.Add(LEntry);
end;

procedure TTrafficLog.ReadMessage(AEntry: TTrafficEntry; AStamp: Int64);
const
  // Each side numbers its own requests, and a legacy server sends some too
  FROM_CLIENT = 'client ';
  FROM_SERVER = 'server ';
var
  LDocument, LValue: TJSONValue;
  LMessage: TJSONObject;
  LRequest: TPendingRequest;
  LSent, LFailed: Boolean;
  LKey: string;
begin
  LDocument := TJSONObject.ParseJSONValue(AEntry.FEvent.Text);
  try
    if not (LDocument is TJSONObject) then
    begin
      // The DELETE that ends a legacy session has no text at all
      AEntry.FTitle := StartOf(AEntry.FEvent.Text);
      if AEntry.FTitle = '' then
        AEntry.FTitle := AEntry.FEvent.Method;
      Exit;
    end;

    LMessage := TJSONObject(LDocument);
    LSent := AEntry.FEvent.Kind = TMCPTraceKind.Sent;

    LValue := LMessage.GetValue('id');
    if Assigned(LValue) and not (LValue is TJSONNull) then
      AEntry.FId := LValue.Value;

    LValue := LMessage.GetValue('method');
    if Assigned(LValue) then
    begin
      AEntry.FTitle := LValue.Value;
      if AEntry.FId <> '' then
      begin
        LRequest.Method := AEntry.FTitle;
        LRequest.Stamp := AStamp;
        FPending.AddOrSetValue(IfThen(LSent, FROM_CLIENT, FROM_SERVER) + AEntry.FId, LRequest);
      end;
      Exit;
    end;

    // An answer: to a request that went the other way
    LKey := IfThen(LSent, FROM_SERVER, FROM_CLIENT) + AEntry.FId;
    if FPending.TryGetValue(LKey, LRequest) then
    begin
      FPending.Remove(LKey);
      AEntry.FTitle := LRequest.Method + ' ';
      if AEntry.FElapsedMs < 0 then
        AEntry.FElapsedMs := (AStamp - LRequest.Stamp) * 1000 div TStopwatch.Frequency;
    end;

    LValue := LMessage.GetValue('error');
    if Assigned(LValue) then
    begin
      AEntry.FIsError := True;
      AEntry.FTitle := AEntry.FTitle + 'error';
      if LValue is TJSONObject then
        AEntry.FTitle := AEntry.FTitle + ' ' + TJSONObject(LValue).GetValue<string>('code', '');
      Exit;
    end;

    AEntry.FTitle := AEntry.FTitle + 'result';
    LValue := LMessage.GetValue('result');
    // A tool that failed says so in a result
    LFailed := False;
    if LValue is TJSONObject then
      TJSONObject(LValue).TryGetValue<Boolean>('isError', LFailed);
    AEntry.FIsError := LFailed;
  finally
    LDocument.Free;
  end;
end;

procedure TTrafficLog.SaveToFile(const AFileName: string);
var
  LLines: TStringList;
  LEntry: TTrafficEntry;
  LJSON: TJSONObject;
begin
  LLines := TStringList.Create;
  try
    LLines.WriteBOM := False;
    for LEntry in FVisible do
    begin
      LJSON := LEntry.ToJSON;
      try
        LLines.Add(LJSON.ToJSON);
      finally
        LJSON.Free;
      end;
    end;
    LLines.SaveToFile(AFileName, TEncoding.UTF8);
  finally
    LLines.Free;
  end;
end;

end.
