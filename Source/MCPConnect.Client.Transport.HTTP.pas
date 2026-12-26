{******************************************************************************}
{                                                                              }
{  Delphi MCP Connect Library                                                  }
{                                                                              }
{  Copyright (c) Paolo Rossi <dev@paolorossi.net>                              }
{                Luca Minuti <code@lucaminuti.it>                              }
{                                                                              }
{  All rights reserved.                                                        }
{                                                                              }
{  https://github.com/delphi-blocks/MCPConnect                                 }
{                                                                              }
{  Licensed under the MIT license                                              }
{                                                                              }
{******************************************************************************}
unit MCPConnect.Client.Transport.HTTP;

interface

{$SCOPEDENUMS ON}

uses
  System.SysUtils, System.Classes, System.SyncObjs, System.JSON,
  System.Generics.Collections, System.Diagnostics,
  System.Net.HttpClient, System.Net.URLClient,

  JRPC.Core,
  JRPC.Client,

  MCPConnect.MCP.Types.Base,
  MCPConnect.MCP.Types.Tools,
  MCPConnect.Client;

const
  /// <summary>The MCP methods that carry an Mcp-Name header.</summary>
  MCP_METHOD_TOOLS_CALL = 'tools/call';
  MCP_METHOD_RESOURCES_READ = 'resources/read';
  MCP_METHOD_PROMPTS_GET = 'prompts/get';

  /// <summary>
  ///   How many refusals of one request are handed to the authorizer before the caller sees one: enough to renew a
  ///   token, sign in and ask for more scopes, once each.
  /// </summary>
  MCP_HTTP_MAX_CHALLENGES = 3;

resourcestring
  SMCPHTTPTransportError = 'HTTP request to [%s] failed: %s';
  SMCPHTTPStatusError = 'HTTP %d from [%s]: %s';
  SMCPHTTPRedirectError = 'HTTP %d from [%s]: the server redirects to [%s], and redirects are not followed. If the address is right, use it as the URL';
  SMCPHTTPHeaderName = 'Custom header [%s] is not a valid HTTP header name';
  SMCPHTTPHeaderValue = 'Custom header [%s] has a line break or a control character in its value';
  SMCPHTTPHeaderReserved = 'Custom header [%s] is set by the transport itself and cannot be replaced';
  SMCPHTTPAborted = 'The request was aborted by the client';
  SMCPHTTPHeaderAuthorization = 'Custom header [Authorization] conflicts with Token or Authorizer: set only one';
  SMCPHTTPTokenAuthorizer = 'Token and Authorizer are both set: set one or the other';

type
  /// <summary>
  ///   One tool argument to mirror into a request header.
  /// </summary>
  TMCPParamHeader = record
    /// <summary>
    ///   The "x-mcp-header" value: the header is "Mcp-Param-" + Name.
    /// </summary>
    Name: string;

    /// <summary>
    ///   Where the argument sits in "arguments", one "properties" key per step.
    /// </summary>
    Path: TArray<string>;
  end;

  /// <summary>
  ///   Streamable HTTP transport for the MCP client: a POST per request, with
  ///   the Streamable HTTP request headers and an SSE reader for the answers
  ///   that stream.
  /// </summary>
  /// <remarks>
  ///   The body is consumed as it arrives, through a response content stream
  ///   that THTTPClient writes chunk by chunk (the same on Delphi 11 to 13), so
  ///   notifications reach the client while the call is still open. A body is
  ///   classified from its first non-whitespace byte: an object/array is a
  ///   single JSON answer, anything else is treated as SSE. That avoids
  ///   depending on the response Content-Type, which is not available while
  ///   the body is being read.
  ///
  ///   A status of 300 or more is never streamed: its body is emitted at the
  ///   end only when it is a JSON-RPC message (a -32020 HeaderMismatch, a
  ///   -32022 version refusal), and anything else becomes an HTTP status error.
  ///
  ///   A redirect is one of those errors: it is never followed. THTTPClient
  ///   would send the token, the custom headers and the body again to whatever
  ///   host the answer names.
  ///
  ///   With an Authorizer, a 401 - or a 403 for want of scopes - is handed to
  ///   it, and the request is sent again when it has a new token. The server
  ///   refuses before it runs anything and nothing has reached the caller by
  ///   then, so not even a tools/call can run twice.
  ///
  ///   Abort cancels the call in progress, ending even a read that is waiting
  ///   on a silent server; a transport is meant to serve one long-lived stream
  ///   at a time (a listen), while ordinary calls can share one.
  ///
  ///   A tools/call carries an Mcp-Param-* header for every argument the
  ///   tool's inputSchema annotates with "x-mcp-header". The annotations come
  ///   from the client (IMCPToolHeadersTransport), which hands over every
  ///   tools/list it reads.
  ///
  ///   For a pre-2026 server (IMCPLegacyTransport) the request headers are the
  ///   older ones - MCP-Protocol-Version once negotiated, and the Mcp-Session-Id
  ///   the server assigned at initialize - and a request the server sends on an
  ///   answer stream is answered with a POST of its own, while the stream goes on.
  /// </remarks>
  TMCPHTTPTransport = class(TInterfacedObject,
    IJRPCClientTransport,
    IJRPCStreamingTransport,
    IJRPCAbortableTransport,
    IMCPToolHeadersTransport,
    IMCPLegacyTransport,
    IMCPTraceableTransport)
  private
    FTracer: TMCPTracer;
    FLegacyLock: TCriticalSection;
    FLegacy: Boolean;
    FLegacyVersion: string;
    FSessionId: string;
    FPeerHandler: TMCPPeerRequestHandler;
    FHeaders: TStrings;

    procedure SetHeaders(const AValue: TStrings);
    function BuildCustomHeaders: TNetHeaders;
    function BuildLegacyHeaders(const AToken: string): TNetHeaders;
    function IsLegacy: Boolean;
    function PeerHandler: TMCPPeerRequestHandler;
    procedure TraceSent(const AMethod, AText: string; const AHeaders: TNetHeaders; out AExchange: Integer;
      out AWatch: TStopwatch);
    procedure TraceResponse(AExchange: Integer; const AWatch: TStopwatch; const AResponse: IHTTPResponse;
      const ABody: string);
    procedure TraceText(AKind: TMCPTraceKind; AExchange: Integer; const AWatch: TStopwatch; const AText: string);
    class function MaskedValue(const AHeader: TNameValuePair): string; static;
    procedure CaptureSession(const AResponse: IHTTPResponse);
    class function IsPeerRequest(const AJSON: string): Boolean; static;
  private
    FURL: string;
    FToken: string;
    FAuthorizer: IMCPAuthorizer;
    FTimeout: Cardinal;
    FAborted: Integer;
    FToolHeaders: TDictionary<string, TArray<TMCPParamHeader>>;
    FToolHeadersKnown: Boolean;
    FToolHeadersLock: TCriticalSection;
    FRequestLock: TCriticalSection;
    FRequest: IHTTPRequest;

    /// <summary>
    ///   The HTTP client of one request. Every request of the transport gets its client here, so that none follows a
    ///   redirect.
    /// </summary>
    class function CreateHTTPClient(ATimeout: Cardinal): THTTPClient; static;

    /// <summary>
    ///   Raises EMCPHTTPStatusError for a status of 300 or more.
    /// </summary>
    procedure CheckStatus(const AResponse: IHTTPResponse);
    procedure SetCurrentRequest(const ARequest: IHTTPRequest);
    procedure ClearCurrentRequest(const ARequest: IHTTPRequest);
    function BuildHeaders(const ARequest, AToken: string): TNetHeaders;

    /// <summary>
    ///   The token to send now: the authorizer's, or the fixed one.
    /// </summary>
    function CurrentToken(const ACancelled: TMCPCancelCheck): string;

    /// <summary>
    ///   Hands a refusal to the authorizer. True when the request is to be sent again.
    /// </summary>
    function Authorized(const AResponse: IHTTPResponse; const AToken: string; AInteractive: Boolean;
      const ACancelled: TMCPCancelCheck): Boolean;

    /// <summary>
    ///   One attempt of SendAndReceiveFrames. False when it was refused and the authorizer wants another; the answer has
    ///   been delivered, or an exception raised, in every other case.
    /// </summary>
    function PostFrames(const ARequest, AToken: string; const AOnFrame: TJRPCFrameProc; ALastAttempt: Boolean;
      const ACancelled: TMCPCancelCheck): Boolean;

    /// <summary>
    ///   One attempt of Send, with the same result.
    /// </summary>
    function PostMessage(const ARequest, AToken: string; ALastAttempt: Boolean;
      const ACancelled: TMCPCancelCheck): Boolean;
    function BuildParamHeaders(const ARequest: string): TNetHeaders;
    function ParamHeadersOf(const ATool: string): TArray<TMCPParamHeader>;
    class procedure CollectParamHeaders(ASchema: TJSONObject;
      const APath: TArray<string>; var AHeaders: TArray<TMCPParamHeader>); static;
    class function ArgumentAt(AArguments: TJSONObject;
      const APath: TArray<string>): TJSONValue; static;
    class function ParamHeaderValue(AValue: TJSONValue; out AText: string): Boolean; static;
    function ExtractField(const ARequest, AName: string): string;
    function ExtractParam(const ARequest, AName: string): string;
    function ExtractVersion(const ARequest: string): string;
    function ExtractName(const ARequest, AMethod: string): string;
  public
    /// <summary>
    ///   A transport for AURL. Timeout is in milliseconds; 0 means no
    ///   timeout, which is what a long-lived stream wants.
    /// </summary>
    constructor Create(const AURL: string; const AToken: string = ''; ATimeout: Cardinal = 30000);
    destructor Destroy; override;

    /// <summary>
    ///   The whole answer as one string. Not used by a streaming client; the
    ///   last frame is returned.
    /// </summary>
    function SendAndReceive(const ARequest: string): string;

    /// <summary>
    ///   Sends a notification and ignores the (empty) answer.
    /// </summary>
    procedure Send(const ARequest: string);

    /// <summary>
    ///   Posts ARequest and hands every JSON-RPC message of the answer to
    ///   AOnFrame as it arrives: SSE events live, a plain JSON body as one
    ///   frame at the end.
    /// </summary>
    procedure SendAndReceiveFrames(const ARequest: string; const AOnFrame: TJRPCFrameProc);

    /// <summary>
    ///   Interrupts the call in progress, from any thread.
    /// </summary>
    /// <remarks>
    ///   The request is cancelled, which closes its connection: a read waiting
    ///   on a server that sends nothing returns at once rather than at the
    ///   next chunk. A call that has not started yet stops before sending.
    /// </remarks>
    procedure Abort;

    /// <summary>
    ///   Replaces the known "x-mcp-header" annotations with those of ATools.
    ///   Thread safe; the list stays the caller's.
    /// </summary>
    procedure UpdateToolHeaders(ATools: TMCPTools);

    /// <summary>
    ///   True once UpdateToolHeaders has run.
    /// </summary>
    function ToolHeadersKnown: Boolean;

    /// <summary>
    ///   Switches between the pre-2026 headers and the 2026-07-28 ones, forgetting the session.
    /// </summary>
    procedure SetLegacy(AEnabled: Boolean);

    /// <summary>
    ///   The version a legacy handshake settled on, sent as MCP-Protocol-Version.
    /// </summary>
    procedure SetLegacyVersion(const AVersion: string);

    /// <summary>
    ///   The Mcp-Session-Id the server assigned, empty when none.
    /// </summary>
    function LegacySessionId: string;

    /// <summary>
    ///   Sends DELETE with the session id and forgets it. Never raises: a server may answer 405,
    ///   and one that is gone needs no telling.
    /// </summary>
    procedure EndLegacySession;

    /// <summary>
    ///   Who answers the requests a legacy server sends on an answer stream.
    /// </summary>
    procedure SetPeerRequestHandler(const AHandler: TMCPPeerRequestHandler);

    /// <summary>
    ///   Who is told about every request and answer; nil to stop. TMCPClient.OnTrace sets it.
    /// </summary>
    procedure SetTraceHandler(const AHandler: TMCPTraceHandler);

    property URL: string read FURL write FURL;

    /// <summary>
    ///   Sent as "Authorization: Bearer &lt;Token&gt;" on every request when not empty.
    /// </summary>
    property Token: string read FToken write FToken;

    /// <summary>
    ///   Where the bearer token comes from when it is not a fixed one, and who is asked when the server refuses it. An
    ///   alternative to Token: a request raises EJRPCClientError when both are set.
    /// </summary>
    /// <remarks>
    ///   Set it before the first request. Give the same authorizer to the transports TMCPClient.TransportFactory
    ///   creates, so that a subscription uses the token the client already has.
    /// </remarks>
    property Authorizer: IMCPAuthorizer read FAuthorizer write FAuthorizer;

    property Timeout: Cardinal read FTimeout write FTimeout;

    /// <summary>
    ///   Extra headers sent on every request, one "Name=Value" line each: an API key, a tenant,
    ///   a tracing header, what a gateway in front of the server asks for.
    /// </summary>
    /// <remarks>
    ///   Checked on every request, which raises EJRPCClientError for a name that is not an HTTP
    ///   token, a value with a line break or a control character, or a header the transport sets
    ///   itself: Content-Type, Accept, MCP-Protocol-Version, Mcp-Method, Mcp-Name, Mcp-Param-*,
    ///   Mcp-Session-Id and the ones that frame the message. Authorization is allowed when Token
    ///   is empty and there is no Authorizer, for a scheme other than Bearer. Blank lines are skipped.
    ///
    ///   Read at the start of every request: change it between calls, not during one. A
    ///   subscription opened on a transport of its own (TMCPClient.TransportFactory) needs the
    ///   headers set there too.
    /// </remarks>
    property Headers: TStrings read FHeaders write SetHeaders;
  end;

implementation

uses
  System.NetEncoding,

  MCPConnect.MCP.Types.Tool,
  MCPConnect.MCP.Middleware.Headers;

type
  TMCPHTTPMode = (Unknown, Json, SSE);

  /// <summary>
  ///   The receive side of one call: classifies the body, parses SSE events
  ///   and emits them as JSON-RPC frames.
  /// </summary>
  /// <remarks>
  ///   The bytes arrive through TMCPHTTPSink, the response content stream,
  ///   which THTTPClient writes chunk by chunk as it reads them. Progress is
  ///   THTTPClient's receive-data event: the RTL raises it only for a status
  ///   below 300, so it is also what says the body may be emitted live. Until
  ///   it has fired, the body is only collected, and Finish decides once the
  ///   status is known.
  /// </remarks>
  TMCPHTTPReceiver = class
  private
    FOnFrame: TJRPCFrameProc;
    FAborted: PInteger;
    FBuffer: TBytes;
    FMode: TMCPHTTPMode;
    FLive: Boolean;
    FStopped: Boolean;
    FEmitted: Boolean;
    procedure Append(const AChunk: Pointer; ACount: Cardinal);
    procedure Classify;
    procedure ExtractEvents;
    procedure Emit(const AJSON: string);
    function FindEventEnd(AStart: Integer; out ASeparator: Integer): Integer;
    function DataOf(const ABlock: TBytes): string;
    function BodyText: string;
    class function IsJsonRpcMessage(const AText: string): Boolean; static;
  public
    constructor Create(const AOnFrame: TJRPCFrameProc; AAborted: PInteger);

    /// <summary>
    ///   A chunk of the body, as the sink received it.
    /// </summary>
    procedure Write(AChunk: Pointer; ACount: Cardinal);

    /// <summary>
    ///   Drops what was collected: THTTPClient rewinds the content stream
    ///   before it retries a request (an authentication challenge).
    /// </summary>
    procedure Discard;

    /// <summary>
    ///   THTTPClient's OnReceiveData: switches to live emission and asks the
    ///   read to stop once the caller stopped or aborted.
    /// </summary>
    procedure Progress(const Sender: TObject; AContentLength, AReadCount: Int64;
      var AAbort: Boolean);

    /// <summary>
    ///   Ends the body. Below 300 a JSON body is emitted here, as are SSE
    ///   events never emitted live, and an unfinished SSE event is discarded
    ///   as the specification asks. From 300 up the body is emitted only when
    ///   it is a JSON-RPC message, which is how a server words a refusal; an
    ///   HTML page or a gateway's JSON is left for the status error.
    /// </summary>
    procedure Finish(AStatusCode: Integer);

    /// <summary>
    ///   The body collected so far when it is not a JSON-RPC message, for the trace of a refusal: Finish drops it.
    /// </summary>
    function RefusalText: string;

    property Stopped: Boolean read FStopped;
    property Emitted: Boolean read FEmitted;
  end;

  /// <summary>
  ///   The response content stream: hands every chunk THTTPClient writes to
  ///   the receiver instead of keeping it.
  /// </summary>
  /// <remarks>
  ///   This is what makes streaming work on Delphi 11 too: OnReceiveDataEx,
  ///   the event that carries the chunk, only exists from Delphi 12, while
  ///   every version writes the content stream as the data arrives.
  /// </remarks>
  TMCPHTTPSink = class(TStream)
  private
    FReceiver: TMCPHTTPReceiver;
    FPosition: Int64;
    FSize: Int64;
  protected
    procedure SetSize(const NewSize: Int64); overload; override;
  public
    constructor Create(AReceiver: TMCPHTTPReceiver);

    function Read(var Buffer; Count: Longint): Longint; overload; override;
    function Write(const Buffer; Count: Longint): Longint; overload; override;
    function Seek(const Offset: Int64; Origin: TSeekOrigin): Int64; overload; override;
  end;

{ TMCPHTTPSink }

constructor TMCPHTTPSink.Create(AReceiver: TMCPHTTPReceiver);
begin
  inherited Create;
  FReceiver := AReceiver;
end;

function TMCPHTTPSink.Read(var Buffer; Count: Longint): Longint;
begin
  // Nothing is kept: the body went to the receiver
  Result := 0;
end;

function TMCPHTTPSink.Write(const Buffer; Count: Longint): Longint;
begin
  if Count > 0 then
  begin
    FReceiver.Write(@Buffer, Count);
    Inc(FPosition, Count);
    if FPosition > FSize then
      FSize := FPosition;
  end;
  Result := Count;
end;

function TMCPHTTPSink.Seek(const Offset: Int64; Origin: TSeekOrigin): Int64;
begin
  case Origin of
    soBeginning: FPosition := Offset;
    soCurrent: FPosition := FPosition + Offset;
    soEnd: FPosition := FSize + Offset;
  end;
  Result := FPosition;
end;

procedure TMCPHTTPSink.SetSize(const NewSize: Int64);
begin
  // A shrink is THTTPClient rewinding for a retry: what the earlier answer
  // wrote belongs to a response that has been thrown away.
  if NewSize < FSize then
    FReceiver.Discard;

  FSize := NewSize;
  if FPosition > FSize then
    FPosition := FSize;
end;

{ TMCPHTTPReceiver }

constructor TMCPHTTPReceiver.Create(const AOnFrame: TJRPCFrameProc;
  AAborted: PInteger);
begin
  inherited Create;
  FOnFrame := AOnFrame;
  FAborted := AAborted;
  FMode := TMCPHTTPMode.Unknown;
end;

procedure TMCPHTTPReceiver.Append(const AChunk: Pointer; ACount: Cardinal);
var
  LOld: Integer;
begin
  if ACount = 0 then
    Exit;

  LOld := Length(FBuffer);
  SetLength(FBuffer, LOld + Integer(ACount));
  Move(AChunk^, FBuffer[LOld], ACount);
end;

procedure TMCPHTTPReceiver.Classify;
var
  LIndex: Integer;
  LByte: Byte;
begin
  if FMode <> TMCPHTTPMode.Unknown then
    Exit;

  LIndex := 0;

  // UTF-8 BOM, if the server sent one.
  if (Length(FBuffer) >= 3) and (FBuffer[0] = $EF) and (FBuffer[1] = $BB) and
    (FBuffer[2] = $BF) then
    LIndex := 3;

  while LIndex < Length(FBuffer) do
  begin
    LByte := FBuffer[LIndex];
    if (LByte = $20) or (LByte = $09) or (LByte = $0A) or (LByte = $0D) then
      Inc(LIndex)
    else
    begin
      if (LByte = Ord('{')) or (LByte = Ord('[')) then
        FMode := TMCPHTTPMode.Json
      else
        FMode := TMCPHTTPMode.SSE;
      Exit;
    end;
  end;
end;

procedure TMCPHTTPReceiver.Write(AChunk: Pointer; ACount: Cardinal);
begin
  if FStopped or (ACount = 0) then
    Exit;

  Append(AChunk, ACount);

  if FLive then
  begin
    Classify;
    if FMode = TMCPHTTPMode.SSE then
      ExtractEvents;
  end;
end;

procedure TMCPHTTPReceiver.Discard;
begin
  SetLength(FBuffer, 0);
  FMode := TMCPHTTPMode.Unknown;
  // The retried request has a status of its own
  FLive := False;
end;

procedure TMCPHTTPReceiver.Progress(const Sender: TObject;
  AContentLength, AReadCount: Int64; var AAbort: Boolean);
begin
  // Raised before the first chunk too, and only for a status below 300:
  // from here on the body is an answer to stream, not a refusal to judge.
  if not FLive then
  begin
    FLive := True;
    // Whatever arrived before the event fired is caught up with now
    Classify;
    if FMode = TMCPHTTPMode.SSE then
      ExtractEvents;
  end;

  AAbort := (FAborted^ <> 0) or FStopped;
end;

function TMCPHTTPReceiver.BodyText: string;
var
  LStart: Integer;
begin
  LStart := 0;
  // UTF-8 BOM, if the server sent one: it is not part of the JSON.
  if (Length(FBuffer) >= 3) and (FBuffer[0] = $EF) and (FBuffer[1] = $BB) and
    (FBuffer[2] = $BF) then
    LStart := 3;

  Result := TEncoding.UTF8.GetString(FBuffer, LStart, Length(FBuffer) - LStart);
end;

class function TMCPHTTPReceiver.IsJsonRpcMessage(const AText: string): Boolean;
var
  LValue: TJSONValue;
begin
  LValue := TJSONObject.ParseJSONValue(AText);
  try
    Result := (LValue is TJSONObject) and
      Assigned(TJSONObject(LValue).GetValue('jsonrpc'));
  finally
    LValue.Free;
  end;
end;

function TMCPHTTPReceiver.FindEventEnd(AStart: Integer; out ASeparator: Integer): Integer;
var
  LIndex: Integer;
begin
  ASeparator := 0;
  for LIndex := AStart to High(FBuffer) - 1 do
  begin
    if (FBuffer[LIndex] = $0A) and (FBuffer[LIndex + 1] = $0A) then
    begin
      Result := LIndex;
      ASeparator := 2;
      Exit;
    end;

    if (LIndex + 3 <= High(FBuffer)) and
      (FBuffer[LIndex] = $0D) and (FBuffer[LIndex + 1] = $0A) and
      (FBuffer[LIndex + 2] = $0D) and (FBuffer[LIndex + 3] = $0A) then
    begin
      Result := LIndex;
      ASeparator := 4;
      Exit;
    end;
  end;

  Result := -1;
end;

function TMCPHTTPReceiver.DataOf(const ABlock: TBytes): string;
var
  LLines, LData: TStringList;
  LText: string;
  LLine: string;
  LIndex: Integer;
begin
  Result := '';
  if Length(ABlock) = 0 then
    Exit;

  LText := TEncoding.UTF8.GetString(ABlock);
  LLines := TStringList.Create;
  LData := TStringList.Create;
  try
    LLines.Text := LText;

    for LIndex := 0 to LLines.Count - 1 do
    begin
      LLine := LLines[LIndex];
      // A comment (":") and the event/id/retry fields carry nothing the
      // client needs.
      if LLine.StartsWith('data:') then
        LData.Add(LLine.Substring(5).TrimLeft([' ']));
    end;

    for LIndex := 0 to LData.Count - 1 do
      if LIndex = 0 then
        Result := LData[LIndex]
      else
        Result := Result + #10 + LData[LIndex];
  finally
    LData.Free;
    LLines.Free;
  end;
end;

procedure TMCPHTTPReceiver.Emit(const AJSON: string);
begin
  if FStopped then
    Exit;

  if Assigned(FOnFrame) then
  begin
    FEmitted := True;
    if not FOnFrame(AJSON) then
      FStopped := True;
  end;
end;

procedure TMCPHTTPReceiver.ExtractEvents;
var
  LStart, LEnd, LSeparator, LRemaining: Integer;
  LBlock: TBytes;
  LData: string;
begin
  LStart := 0;

  while True do
  begin
    LEnd := FindEventEnd(LStart, LSeparator);
    if LEnd < 0 then
      Break;

    LBlock := Copy(FBuffer, LStart, LEnd - LStart);
    LData := DataOf(LBlock);
    LStart := LEnd + LSeparator;

    if LData <> '' then
    begin
      Emit(LData);
      if FStopped then
        Break;
    end;
  end;

  if LStart > 0 then
  begin
    LRemaining := Length(FBuffer) - LStart;
    if LRemaining > 0 then
      Move(FBuffer[LStart], FBuffer[0], LRemaining);

    SetLength(FBuffer, LRemaining);
  end;
end;

function TMCPHTTPReceiver.RefusalText: string;
begin
  try
    Result := BodyText.Trim;
    if IsJsonRpcMessage(Result) then
      Result := '';
  except
    // Not UTF-8: a page in some other encoding is not worth failing for
    Result := '';
  end;
end;

procedure TMCPHTTPReceiver.Finish(AStatusCode: Integer);
var
  LText: string;
begin
  if FStopped or (Length(FBuffer) = 0) then
    Exit;

  if AStatusCode >= 300 then
  begin
    // A refusal is answered as a document, never streamed. Only a JSON-RPC
    // message is the server speaking: anything else (a proxy's page, an OAuth
    // error object) would be misread as a malformed reply and hide the status.
    LText := BodyText.Trim;
    SetLength(FBuffer, 0);
    if IsJsonRpcMessage(LText) then
      Emit(LText);
    Exit;
  end;

  Classify;
  if FMode = TMCPHTTPMode.SSE then
  begin
    // The complete events not emitted live yet; an unfinished one is dropped
    ExtractEvents;
    Exit;
  end;

  LText := BodyText;
  SetLength(FBuffer, 0);

  if not LText.Trim.IsEmpty then
    Emit(LText);
end;

{ TMCPHTTPTransport }

constructor TMCPHTTPTransport.Create(const AURL: string; const AToken: string; ATimeout: Cardinal);
begin
  inherited Create;
  FURL := AURL;
  FToken := AToken;
  FTimeout := ATimeout;
  FAborted := 0;
  FToolHeaders := TDictionary<string, TArray<TMCPParamHeader>>.Create;
  FToolHeadersKnown := False;
  FToolHeadersLock := TCriticalSection.Create;
  FRequestLock := TCriticalSection.Create;
  FLegacyLock := TCriticalSection.Create;
  FHeaders := TStringList.Create;
  FTracer := TMCPTracer.Create;
end;

destructor TMCPHTTPTransport.Destroy;
begin
  FTracer.Free;
  FHeaders.Free;
  FPeerHandler := nil;
  FLegacyLock.Free;
  FRequest := nil;
  FRequestLock.Free;
  FToolHeadersLock.Free;
  FToolHeaders.Free;
  inherited;
end;

procedure TMCPHTTPTransport.SetTraceHandler(const AHandler: TMCPTraceHandler);
begin
  FTracer.Handler := AHandler;
end;

class function TMCPHTTPTransport.MaskedValue(const AHeader: TNameValuePair): string;
const
  MASK = '***';
  // What the transport itself sends and is no secret. Anything else in a request is the caller's: an API key, as likely
  // as not.
  PLAIN: array[0..4] of string = ('Content-Type', 'Accept', 'MCP-Protocol-Version', 'Mcp-Method', 'Mcp-Name');
var
  LName: string;
  LSpace: Integer;
begin
  for LName in PLAIN do
    if SameText(AHeader.Name, LName) then
      Exit(AHeader.Value);
  if AHeader.Name.StartsWith(MCP_HEADER_PARAM_PREFIX, True) then
    Exit(AHeader.Value);

  Result := MASK;
  if SameText(AHeader.Name, 'Authorization') then
  begin
    LSpace := AHeader.Value.IndexOf(' ');
    if LSpace > 0 then
      Result := AHeader.Value.Substring(0, LSpace + 1) + MASK;
  end;
end;

procedure TMCPHTTPTransport.TraceSent(const AMethod, AText: string; const AHeaders: TNetHeaders;
  out AExchange: Integer; out AWatch: TStopwatch);
var
  LEvent: TMCPTraceEvent;
  LHeader: TNameValuePair;
begin
  AExchange := TMCPTracer.NextExchange;
  AWatch := TStopwatch.StartNew;
  if not FTracer.Active then
    Exit;

  LEvent := Default(TMCPTraceEvent);
  LEvent.Kind := TMCPTraceKind.Sent;
  LEvent.Exchange := AExchange;
  LEvent.Text := AText;
  LEvent.Method := AMethod;
  LEvent.URL := FURL;
  for LHeader in AHeaders do
    LEvent.Headers := LEvent.Headers + [TPair<string, string>.Create(LHeader.Name, MaskedValue(LHeader))];
  FTracer.Emit(LEvent);
end;

procedure TMCPHTTPTransport.TraceResponse(AExchange: Integer; const AWatch: TStopwatch;
  const AResponse: IHTTPResponse; const ABody: string);
var
  LEvent: TMCPTraceEvent;
  LHeader: TNameValuePair;
  LValue: string;
begin
  if not FTracer.Active or not Assigned(AResponse) then
    Exit;

  LEvent := Default(TMCPTraceEvent);
  LEvent.Kind := TMCPTraceKind.Response;
  LEvent.Exchange := AExchange;
  LEvent.ElapsedMs := AWatch.ElapsedMilliseconds;
  LEvent.Text := ABody;
  LEvent.StatusCode := AResponse.StatusCode;
  for LHeader in AResponse.Headers do
  begin
    LValue := LHeader.Value;
    if SameText(LHeader.Name, 'Set-Cookie') or SameText(LHeader.Name, MCP_HEADER_SESSION_ID) then
      LValue := MaskedValue(LHeader);
    LEvent.Headers := LEvent.Headers + [TPair<string, string>.Create(LHeader.Name, LValue)];
  end;
  FTracer.Emit(LEvent);
end;

procedure TMCPHTTPTransport.TraceText(AKind: TMCPTraceKind; AExchange: Integer; const AWatch: TStopwatch;
  const AText: string);
var
  LEvent: TMCPTraceEvent;
begin
  LEvent := Default(TMCPTraceEvent);
  LEvent.Kind := AKind;
  LEvent.Exchange := AExchange;
  LEvent.ElapsedMs := AWatch.ElapsedMilliseconds;
  LEvent.Text := AText;
  FTracer.Emit(LEvent);
end;

class function TMCPHTTPTransport.CreateHTTPClient(ATimeout: Cardinal): THTTPClient;
begin
  Result := THTTPClient.Create;
  try
    Result.ConnectionTimeout := ATimeout;
    Result.ResponseTimeout := ATimeout;

    // The RTL puts the request headers back on the redirected request whatever its host is, so following one hands the
    // token and the API keys to a server the user never named. Off for the same origin too: THTTPClient.OnRedirect,
    // which could tell the two apart, does not exist on Delphi 11.
    Result.HandleRedirects := False;
  except
    Result.Free;
    raise;
  end;
end;

procedure TMCPHTTPTransport.CheckStatus(const AResponse: IHTTPResponse);
var
  LStatus: Integer;
  LLocation: string;
begin
  LStatus := AResponse.StatusCode;
  if LStatus < 300 then
    Exit;

  LLocation := AResponse.HeaderValue['Location'];
  if (LStatus < 400) and (LLocation <> '') then
    raise EMCPHTTPStatusError.Create(LStatus, Format(SMCPHTTPRedirectError, [LStatus, FURL, LLocation]));

  raise EMCPHTTPStatusError.Create(LStatus, Format(SMCPHTTPStatusError, [LStatus, FURL, AResponse.StatusText]));
end;

procedure TMCPHTTPTransport.SetCurrentRequest(const ARequest: IHTTPRequest);
begin
  FRequestLock.Enter;
  try
    FRequest := ARequest;
  finally
    FRequestLock.Leave;
  end;
end;

procedure TMCPHTTPTransport.ClearCurrentRequest(const ARequest: IHTTPRequest);
begin
  FRequestLock.Enter;
  try
    // Only our own: a call that started since has replaced it
    if FRequest = ARequest then
      FRequest := nil;
  finally
    FRequestLock.Leave;
  end;
end;

class procedure TMCPHTTPTransport.CollectParamHeaders(ASchema: TJSONObject;
  const APath: TArray<string>; var AHeaders: TArray<TMCPParamHeader>);
var
  LProperties: TJSONValue;
  LPair: TJSONPair;
  LAnnotation: TJSONValue;
  LHeader: TMCPParamHeader;
  LKnown: TMCPParamHeader;
  LDuplicate: Boolean;
begin
  if not Assigned(ASchema) then
    Exit;

  LProperties := ASchema.GetValue('properties');
  if not (LProperties is TJSONObject) then
    Exit;

  for LPair in TJSONObject(LProperties) do
  begin
    if not (LPair.JsonValue is TJSONObject) then
      Continue;

    LHeader.Path := APath + [LPair.JsonString.Value];

    LAnnotation := TJSONObject(LPair.JsonValue).GetValue(MCP_SCHEMA_HEADER_KEYWORD);
    if IsJSONString(LAnnotation) and (TJSONString(LAnnotation).Value <> '') then
    begin
      LHeader.Name := TJSONString(LAnnotation).Value;

      // Case-insensitively unique within one schema. The server keeps the
      // first of two and ignores the other, and so does the client, so both
      // sides agree on which argument the header speaks for.
      LDuplicate := False;
      for LKnown in AHeaders do
        if SameText(LKnown.Name, LHeader.Name) then
        begin
          LDuplicate := True;
          Break;
        end;

      if not LDuplicate then
        AHeaders := AHeaders + [LHeader];
    end;

    // Nested objects are reachable as long as every step is a "properties" key
    CollectParamHeaders(TJSONObject(LPair.JsonValue), LHeader.Path, AHeaders);
  end;
end;

procedure TMCPHTTPTransport.UpdateToolHeaders(ATools: TMCPTools);
var
  LTool: TMCPTool;
  LHeaders: TArray<TMCPParamHeader>;
begin
  FToolHeadersLock.Enter;
  try
    FToolHeaders.Clear;

    if Assigned(ATools) then
      for LTool in ATools do
      begin
        LHeaders := [];
        CollectParamHeaders(LTool.InputSchema, [], LHeaders);
        // Only the tools that annotate something: the rest need no lookup
        if Length(LHeaders) > 0 then
          FToolHeaders.AddOrSetValue(LTool.Name, LHeaders);
      end;

    FToolHeadersKnown := True;
  finally
    FToolHeadersLock.Leave;
  end;
end;

function TMCPHTTPTransport.ToolHeadersKnown: Boolean;
begin
  FToolHeadersLock.Enter;
  try
    Result := FToolHeadersKnown;
  finally
    FToolHeadersLock.Leave;
  end;
end;

function TMCPHTTPTransport.ParamHeadersOf(const ATool: string): TArray<TMCPParamHeader>;
begin
  FToolHeadersLock.Enter;
  try
    if not FToolHeaders.TryGetValue(ATool, Result) then
      Result := [];
  finally
    FToolHeadersLock.Leave;
  end;
end;

class function TMCPHTTPTransport.ArgumentAt(AArguments: TJSONObject;
  const APath: TArray<string>): TJSONValue;
var
  LIndex: Integer;
begin
  Result := AArguments;
  for LIndex := 0 to High(APath) do
  begin
    if not (Result is TJSONObject) then
      Exit(nil);
    // Values[] matches the key whole: a property name may contain dots
    Result := TJSONObject(Result).Values[APath[LIndex]];
  end;
end;

class function TMCPHTTPTransport.ParamHeaderValue(AValue: TJSONValue;
  out AText: string): Boolean;
begin
  AText := '';

  // Value is the number as the body spells it: the header mirrors the body
  // text, not a re-rendering. The server compares numbers numerically anyway.
  if AValue is TJSONNumber then
    AText := TJSONNumber(AValue).Value
  else if AValue is TJSONString then
    AText := TJSONString(AValue).Value
  else if AValue is TJSONBool then
    AText := BoolToStr(TJSONBool(AValue).AsBoolean, True).ToLower
  else
    // Absent and null mean no header; objects and arrays cannot be mirrored
    Exit(False);

  Result := True;
end;

function TMCPHTTPTransport.BuildParamHeaders(const ARequest: string): TNetHeaders;
var
  LDocument: TJSONValue;
  LParams, LName, LArguments, LValue: TJSONValue;
  LHeaders: TArray<TMCPParamHeader>;
  LHeader: TMCPParamHeader;
  LText: string;
begin
  Result := [];

  LDocument := TJSONObject.ParseJSONValue(ARequest);
  try
    if not (LDocument is TJSONObject) then
      Exit;

    LParams := TJSONObject(LDocument).GetValue('params');
    if not (LParams is TJSONObject) then
      Exit;

    LName := TJSONObject(LParams).GetValue('name');
    if not IsJSONString(LName) then
      Exit;

    LHeaders := ParamHeadersOf(TJSONString(LName).Value);
    if Length(LHeaders) = 0 then
      Exit;

    LArguments := TJSONObject(LParams).GetValue('arguments');
    if not (LArguments is TJSONObject) then
      Exit;

    for LHeader in LHeaders do
    begin
      LValue := ArgumentAt(TJSONObject(LArguments), LHeader.Path);
      if not ParamHeaderValue(LValue, LText) then
        Continue;

      if LText = '' then
        // An empty header is indistinguishable from an absent one: the empty
        // string travels in the Base64 sentinel, which decodes back to it.
        LText := MCP_HEADER_ENCODED_PREFIX + MCP_HEADER_ENCODED_SUFFIX
      else
        // Non-ASCII, or whitespace at either end, has to be wrapped
        LText := TMCPHeaderValue.Encode(LText);

      Result := Result + [TNameValuePair.Create(
        MCP_HEADER_PARAM_PREFIX + LHeader.Name, LText)];
    end;
  finally
    LDocument.Free;
  end;
end;

function TMCPHTTPTransport.ExtractField(const ARequest, AName: string): string;
var
  LValue: TJSONValue;
  LField: TJSONValue;
begin
  Result := '';

  LValue := TJSONObject.ParseJSONValue(ARequest);
  if not (LValue is TJSONObject) then
  begin
    LValue.Free;
    Exit;
  end;

  try
    LField := TJSONObject(LValue).GetValue(AName);
    if Assigned(LField) then
      Result := LField.Value;
  finally
    LValue.Free;
  end;
end;

function TMCPHTTPTransport.ExtractParam(const ARequest, AName: string): string;
var
  LValue: TJSONValue;
  LParams: TJSONValue;
  LParam: TJSONValue;
begin
  Result := '';

  LValue := TJSONObject.ParseJSONValue(ARequest);
  if not (LValue is TJSONObject) then
  begin
    LValue.Free;
    Exit;
  end;

  try
    LParams := TJSONObject(LValue).GetValue('params');
    if LParams is TJSONObject then
    begin
      LParam := TJSONObject(LParams).GetValue(AName);
      if Assigned(LParam) then
        Result := LParam.Value;
    end;
  finally
    LValue.Free;
  end;
end;

function TMCPHTTPTransport.ExtractVersion(const ARequest: string): string;
var
  LValue: TJSONValue;
  LParams, LMeta: TJSONValue;
  LVersion: TJSONValue;
begin
  Result := '';

  LValue := TJSONObject.ParseJSONValue(ARequest);
  if not (LValue is TJSONObject) then
  begin
    LValue.Free;
    Exit;
  end;

  try
    LParams := TJSONObject(LValue).GetValue('params');
    if LParams is TJSONObject then
    begin
      LMeta := TJSONObject(LParams).GetValue('_meta');
      if LMeta is TJSONObject then
      begin
        // The key contains dots: Values[] matches it whole, GetValue would
        // read it as a path.
        LVersion := TJSONObject(LMeta).Values[MCP_META_PROTOCOL_VERSION];
        if Assigned(LVersion) then
          Result := LVersion.Value;
      end;
    end;
  finally
    LValue.Free;
  end;
end;

function TMCPHTTPTransport.ExtractName(const ARequest, AMethod: string): string;
begin
  if (AMethod = MCP_METHOD_TOOLS_CALL) or (AMethod = MCP_METHOD_PROMPTS_GET) then
    Result := ExtractParam(ARequest, 'name')
  else if AMethod = MCP_METHOD_RESOURCES_READ then
    Result := ExtractParam(ARequest, 'uri')
  else
    Result := '';
end;

procedure TMCPHTTPTransport.SetLegacy(AEnabled: Boolean);
begin
  FLegacyLock.Enter;
  try
    FLegacy := AEnabled;
    FLegacyVersion := '';
    FSessionId := '';
  finally
    FLegacyLock.Leave;
  end;
end;

procedure TMCPHTTPTransport.SetLegacyVersion(const AVersion: string);
begin
  FLegacyLock.Enter;
  try
    FLegacyVersion := AVersion;
  finally
    FLegacyLock.Leave;
  end;
end;

function TMCPHTTPTransport.LegacySessionId: string;
begin
  FLegacyLock.Enter;
  try
    Result := FSessionId;
  finally
    FLegacyLock.Leave;
  end;
end;

function TMCPHTTPTransport.IsLegacy: Boolean;
begin
  FLegacyLock.Enter;
  try
    Result := FLegacy;
  finally
    FLegacyLock.Leave;
  end;
end;

procedure TMCPHTTPTransport.SetPeerRequestHandler(const AHandler: TMCPPeerRequestHandler);
begin
  FLegacyLock.Enter;
  try
    FPeerHandler := AHandler;
  finally
    FLegacyLock.Leave;
  end;
end;

function TMCPHTTPTransport.PeerHandler: TMCPPeerRequestHandler;
begin
  FLegacyLock.Enter;
  try
    Result := FPeerHandler;
  finally
    FLegacyLock.Leave;
  end;
end;

procedure TMCPHTTPTransport.CaptureSession(const AResponse: IHTTPResponse);
var
  LSession: string;
begin
  if not Assigned(AResponse) then
    Exit;

  LSession := AResponse.HeaderValue[MCP_HEADER_SESSION_ID];
  if LSession = '' then
    Exit;

  FLegacyLock.Enter;
  try
    // Assigned by the answer to initialize; kept for every request after it
    if FLegacy then
      FSessionId := LSession;
  finally
    FLegacyLock.Leave;
  end;
end;

procedure TMCPHTTPTransport.SetHeaders(const AValue: TStrings);
begin
  FHeaders.Assign(AValue);
end;

function TMCPHTTPTransport.BuildCustomHeaders: TNetHeaders;
const
  RESERVED: array[0..10] of string = ('Content-Type', 'Content-Length', 'Content-Encoding', 'Transfer-Encoding',
    'Connection', 'Host', 'Accept', 'MCP-Protocol-Version', 'Mcp-Method', 'Mcp-Name', MCP_HEADER_SESSION_ID);
var
  LIndex: Integer;
  LName, LValue, LReserved: string;
  LChar: Char;
begin
  Result := [];
  for LIndex := 0 to FHeaders.Count - 1 do
  begin
    if FHeaders[LIndex].Trim = '' then
      Continue;

    LName := FHeaders.Names[LIndex].Trim;
    LValue := FHeaders.ValueFromIndex[LIndex].Trim;

    // A token, so no separator, blank or line break can smuggle a second header in
    if not IsValidHeaderParamName(LName) then
      raise EJRPCClientError.CreateFmt(SMCPHTTPHeaderName, [FHeaders[LIndex]]);

    // RFC 9110 field values: visible characters, blanks and tabs
    for LChar in LValue do
      if (LChar < ' ') and (LChar <> #9) or (LChar = #127) then
        raise EJRPCClientError.CreateFmt(SMCPHTTPHeaderValue, [LName]);

    // What the protocol and the framing depend on stays the transport's
    for LReserved in RESERVED do
      if SameText(LName, LReserved) then
        raise EJRPCClientError.CreateFmt(SMCPHTTPHeaderReserved, [LName]);
    if LName.StartsWith(MCP_HEADER_PARAM_PREFIX, True) then
      raise EJRPCClientError.CreateFmt(SMCPHTTPHeaderReserved, [LName]);

    if SameText(LName, 'Authorization') and ((FToken <> '') or Assigned(FAuthorizer)) then
      raise EJRPCClientError.Create(SMCPHTTPHeaderAuthorization);

    Result := Result + [TNameValuePair.Create(LName, LValue)];
  end;
end;

function TMCPHTTPTransport.BuildLegacyHeaders(const AToken: string): TNetHeaders;
var
  LVersion, LSession: string;
begin
  FLegacyLock.Enter;
  try
    LVersion := FLegacyVersion;
    LSession := FSessionId;
  finally
    FLegacyLock.Leave;
  end;

  // No Mcp-Method, Mcp-Name or Mcp-Param-*: those are 2026 headers
  Result := [
    TNameValuePair.Create('Content-Type', 'application/json'),
    TNameValuePair.Create('Accept', 'application/json, text/event-stream')
  ];

  // Not on initialize itself: the version is what it negotiates
  if LVersion <> '' then
    Result := Result + [TNameValuePair.Create('MCP-Protocol-Version', LVersion)];

  if LSession <> '' then
    Result := Result + [TNameValuePair.Create(MCP_HEADER_SESSION_ID, LSession)];

  if AToken <> '' then
    Result := Result + [TNameValuePair.Create('Authorization', 'Bearer ' + AToken)];

  Result := Result + BuildCustomHeaders;
end;

class function TMCPHTTPTransport.IsPeerRequest(const AJSON: string): Boolean;
var
  LValue: TJSONValue;
begin
  // A request has a method and an id; a notification has no id, a response no method
  LValue := TJSONObject.ParseJSONValue(AJSON);
  try
    Result := (LValue is TJSONObject) and
      Assigned(TJSONObject(LValue).GetValue('method')) and
      Assigned(TJSONObject(LValue).GetValue('id'));
  finally
    LValue.Free;
  end;
end;

procedure TMCPHTTPTransport.EndLegacySession;
var
  LHTTP: THTTPClient;
  LHeaders: TNetHeaders;
  LSession: string;
  LTimeout: Cardinal;
  LResponse: IHTTPResponse;
  LExchange: Integer;
  LWatch: TStopwatch;
begin
  LSession := LegacySessionId;
  if LSession = '' then
    Exit;

  try
    try
      LHeaders := BuildLegacyHeaders(CurrentToken(
        function: Boolean
        begin
          Result := False;
        end));
    finally
      FLegacyLock.Enter;
      try
        FSessionId := '';
      finally
        FLegacyLock.Leave;
      end;
    end;
  except
    // No token to be had, a custom header that is not valid: the session is left to expire
    Exit;
  end;

  // A courtesy to the server, so a short wait: it runs on Connect and when the client goes
  LTimeout := FTimeout;
  if (LTimeout = 0) or (LTimeout > 5000) then
    LTimeout := 5000;

  TraceSent('DELETE', '', LHeaders, LExchange, LWatch);
  try
    LHTTP := CreateHTTPClient(LTimeout);
    try
      LResponse := LHTTP.Delete(FURL, nil, LHeaders);
      TraceResponse(LExchange, LWatch, LResponse, '');
    finally
      LHTTP.Free;
    end;
  except
    // 405 (the server does not let clients end sessions), a dead server: nothing to do either way
    on E: Exception do
      TraceText(TMCPTraceKind.Failed, LExchange, LWatch, E.Message);
  end;
end;

function TMCPHTTPTransport.BuildHeaders(const ARequest, AToken: string): TNetHeaders;
var
  LMethod, LVersion, LName: string;
begin
  if IsLegacy then
    Exit(BuildLegacyHeaders(AToken));

  LMethod := ExtractField(ARequest, 'method');
  LVersion := ExtractVersion(ARequest);
  if LVersion = '' then
    LVersion := MCP_LATEST_PROTOCOL_VERSION;
  LName := ExtractName(ARequest, LMethod);

  Result := [
    TNameValuePair.Create('Content-Type', 'application/json'),
    TNameValuePair.Create('Accept', 'application/json, text/event-stream'),
    TNameValuePair.Create('MCP-Protocol-Version', LVersion),
    TNameValuePair.Create('Mcp-Method', LMethod)
  ];

  // A resource URI or a prompt name may carry what a header cannot: non-ASCII
  // text (file:///docs/città.md), blanks at either end, or a value that looks
  // like the sentinel itself. Those go in the "=?base64?...?=" sentinel the
  // server decodes, the same rule as for Mcp-Param-*; anything else is sent
  // as it is.
  if LName <> '' then
    Result := Result + [TNameValuePair.Create('Mcp-Name', TMCPHeaderValue.Encode(LName))];

  if LMethod = MCP_METHOD_TOOLS_CALL then
    Result := Result + BuildParamHeaders(ARequest);

  if AToken <> '' then
    Result := Result + [TNameValuePair.Create('Authorization', 'Bearer ' + AToken)];

  Result := Result + BuildCustomHeaders;
end;

function TMCPHTTPTransport.CurrentToken(const ACancelled: TMCPCancelCheck): string;
begin
  if not Assigned(FAuthorizer) then
    Exit(FToken);

  if FToken <> '' then
    raise EJRPCClientError.Create(SMCPHTTPTokenAuthorizer);
  Result := FAuthorizer.AccessToken(FURL, ACancelled);
end;

function TMCPHTTPTransport.Authorized(const AResponse: IHTTPResponse; const AToken: string; AInteractive: Boolean;
  const ACancelled: TMCPCancelCheck): Boolean;
var
  LHeader: TNameValuePair;
  LValue: string;
  LChallenge: TMCPAuthChallenge;
begin
  Result := False;
  if not Assigned(FAuthorizer) or not Assigned(AResponse) then
    Exit;
  if (AResponse.StatusCode <> 401) and (AResponse.StatusCode <> 403) then
    Exit;

  // One header line per challenge is as valid as one line for all
  LValue := '';
  for LHeader in AResponse.Headers do
    if SameText(LHeader.Name, 'WWW-Authenticate') then
      LValue := LValue + LHeader.Value + ', ';

  LChallenge := TMCPAuthChallenge.Parse(LValue);
  // Any other 403 is final: a token is not what is missing
  if (AResponse.StatusCode = 403) and not LChallenge.IsInsufficientScope then
    Exit;

  LChallenge.StatusCode := AResponse.StatusCode;
  LChallenge.ResourceURL := FURL;
  LChallenge.Token := AToken;
  LChallenge.Interactive := AInteractive;
  Result := FAuthorizer.HandleChallenge(LChallenge, ACancelled);
end;

procedure TMCPHTTPTransport.SendAndReceiveFrames(const ARequest: string; const AOnFrame: TJRPCFrameProc);
var
  LAttempt: Integer;
  LToken: string;
  LCancelled: TMCPCancelCheck;
begin
  // A new call starts clean: Abort only speaks for the stream in progress. Once for all the attempts, or an Abort that
  // comes while the user signs in would be forgotten by the next one.
  TInterlocked.Exchange(FAborted, 0);

  LCancelled :=
    function: Boolean
    begin
      Result := FAborted <> 0;
    end;

  LAttempt := 0;
  repeat
    LToken := CurrentToken(LCancelled);
    if FAborted <> 0 then
      Exit;
    Inc(LAttempt);
  until PostFrames(ARequest, LToken, AOnFrame, LAttempt > MCP_HTTP_MAX_CHALLENGES, LCancelled);
end;

function TMCPHTTPTransport.PostFrames(const ARequest, AToken: string; const AOnFrame: TJRPCFrameProc;
  ALastAttempt: Boolean; const ACancelled: TMCPCancelCheck): Boolean;
var
  LHTTP: THTTPClient;
  LSource: TStringStream;
  LResponse: IHTTPResponse;
  LReceiver: TMCPHTTPReceiver;
  LSink: TMCPHTTPSink;
  LRequest: IHTTPRequest;
  LOnFrame: TJRPCFrameProc;
  LPeerHandler: TMCPPeerRequestHandler;
  LHeaders: TNetHeaders;
  LExchange: Integer;
  LWatch: TStopwatch;
  LBody: string;
begin
  // Every way out but one is final
  Result := True;

  LExchange := 0;
  LPeerHandler := PeerHandler();
  if not IsLegacy then
    LPeerHandler := nil;

  LOnFrame :=
    function(const AJSON: string): Boolean
    begin
      TraceText(TMCPTraceKind.Received, LExchange, LWatch, AJSON);

      // A legacy server asks for elicitation, sampling or roots in the middle of the answer: the
      // request is answered with a POST of its own, and the stream goes on to the real answer.
      if Assigned(LPeerHandler) and IsPeerRequest(AJSON) then
      begin
        Send(LPeerHandler(AJSON));
        Exit(True);
      end;

      Result := AOnFrame(AJSON);
    end;

  LReceiver := TMCPHTTPReceiver.Create(LOnFrame, @FAborted);
  LSink := TMCPHTTPSink.Create(LReceiver);
  LHTTP := CreateHTTPClient(FTimeout);
  try
    LHTTP.OnReceiveData := LReceiver.Progress;

    LSource := TStringStream.Create(ARequest, TEncoding.UTF8);
    try
      // Post would build the same request; building it here is what lets
      // Abort reach it and cancel a read that no chunk would ever end.
      LRequest := LHTTP.GetRequest('POST', FURL);
      LRequest.SourceStream := LSource;
      SetCurrentRequest(LRequest);
      try
        // Execute undoes a cancel that came before it started: an Abort that
        // already arrived is honoured here instead.
        if FAborted <> 0 then
          Exit;

        try
          LHeaders := BuildHeaders(ARequest, AToken);
          TraceSent('POST', ARequest, LHeaders, LExchange, LWatch);
          LResponse := LHTTP.Execute(LRequest, LSink, LHeaders);
        except
          // A frame callback that raised - a remote error, an id mismatch, an
          // unreadable frame - is not a transport failure: let it through as
          // the type it already has.
          on E: EJRPCException do
            raise;
          on E: Exception do
          begin
            // Aborting the read is not a failure: the caller asked for it.
            if (FAborted <> 0) or LReceiver.Stopped then
            begin
              if FAborted <> 0 then
                TraceText(TMCPTraceKind.Failed, LExchange, LWatch, SMCPHTTPAborted);
              Exit;
            end;
            TraceText(TMCPTraceKind.Failed, LExchange, LWatch, E.Message);
            raise EJRPCClientError.CreateFmt(SMCPHTTPTransportError,
              [FURL, E.Message]);
          end;
        end;
      finally
        ClearCurrentRequest(LRequest);
      end;
    finally
      LSource.Free;
    end;

    // A cancelled read can end without an exception: what it left half read
    // is not an answer.
    if FAborted <> 0 then
    begin
      TraceText(TMCPTraceKind.Failed, LExchange, LWatch, SMCPHTTPAborted);
      Exit;
    end;

    if Assigned(LResponse) then
    begin
      LBody := '';
      if FTracer.Active and (LResponse.StatusCode >= 300) then
        LBody := LReceiver.RefusalText;
      TraceResponse(LExchange, LWatch, LResponse, LBody);

      if LResponse.StatusCode < 300 then
        CaptureSession(LResponse);

      // Before Finish: a refusal may have a JSON-RPC body, which Finish would deliver as the answer
      if not ALastAttempt and Authorized(LResponse, AToken, True, ACancelled) then
        Exit(False);
      if FAborted <> 0 then
        Exit;

      try
        LReceiver.Finish(LResponse.StatusCode);
      except
        // A refusal whose JSON-RPC body the client could not take as the answer - an error under
        // an id of the server's own ("server-error"), say - is still a refusal with a status, and
        // the status is what the caller can act on.
        on E: EJRPCRemoteError do
          raise;
        on E: EJRPCClientError do
        begin
          if LResponse.StatusCode < 400 then
            raise;
          raise EMCPHTTPStatusError.Create(LResponse.StatusCode, Format(SMCPHTTPStatusError,
            [LResponse.StatusCode, FURL, E.Message]));
        end;
      end;
    end
    else
      LReceiver.Finish(0);

    if Assigned(LResponse) and not LReceiver.Emitted then
      CheckStatus(LResponse);
  finally
    LHTTP.Free;
    LSink.Free;
    LReceiver.Free;
  end;
end;

procedure TMCPHTTPTransport.Send(const ARequest: string);
var
  LAttempt: Integer;
  LCancelled: TMCPCancelCheck;
begin
  // Not Abort's to stop: it speaks for the stream, and the notice that a call was cancelled leaves after it
  LCancelled :=
    function: Boolean
    begin
      Result := False;
    end;

  LAttempt := 0;
  repeat
    Inc(LAttempt);
  until PostMessage(ARequest, CurrentToken(LCancelled), LAttempt > MCP_HTTP_MAX_CHALLENGES, LCancelled);
end;

function TMCPHTTPTransport.PostMessage(const ARequest, AToken: string; ALastAttempt: Boolean;
  const ACancelled: TMCPCancelCheck): Boolean;
var
  LHTTP: THTTPClient;
  LSource: TStringStream;
  LResponse: IHTTPResponse;
  LHeaders: TNetHeaders;
  LExchange: Integer;
  LWatch: TStopwatch;
  LBody: string;
begin
  // Every way out but one is final
  Result := True;

  LHeaders := BuildHeaders(ARequest, AToken);
  LHTTP := CreateHTTPClient(FTimeout);
  try
    LSource := TStringStream.Create(ARequest, TEncoding.UTF8);
    try
      TraceSent('POST', ARequest, LHeaders, LExchange, LWatch);
      try
        LResponse := LHTTP.Post(FURL, LSource, nil, LHeaders);
      except
        on E: Exception do
        begin
          TraceText(TMCPTraceKind.Failed, LExchange, LWatch, E.Message);
          raise EJRPCClientError.CreateFmt(SMCPHTTPTransportError,
            [FURL, E.Message]);
        end;
      end;

      if FTracer.Active and Assigned(LResponse) then
      begin
        LBody := '';
        if LResponse.StatusCode >= 300 then
        try
          LBody := LResponse.ContentAsString(TEncoding.UTF8);
        except
          // Unreadable: the status says enough
        end;
        TraceResponse(LExchange, LWatch, LResponse, LBody);
      end;
    finally
      LSource.Free;
    end;

    if not ALastAttempt and Authorized(LResponse, AToken, False, ACancelled) then
      Exit(False);

    if Assigned(LResponse) then
      CheckStatus(LResponse);
  finally
    LHTTP.Free;
  end;
end;

function TMCPHTTPTransport.SendAndReceive(const ARequest: string): string;
var
  LReply: string;
begin
  LReply := '';
  SendAndReceiveFrames(ARequest,
    function(const AJSON: string): Boolean
    begin
      LReply := AJSON;
      Result := True;
    end);
  Result := LReply;
end;

procedure TMCPHTTPTransport.Abort;
var
  LRequest: IHTTPRequest;
begin
  // The flag first: the call checks it before it starts, and between chunks.
  TInterlocked.Exchange(FAborted, 1);

  FRequestLock.Enter;
  try
    LRequest := FRequest;
  finally
    FRequestLock.Leave;
  end;

  // Cancelling closes the request's connection, which is what ends a read
  // blocked on a server that sends nothing (no keep-alive, a dead network).
  if Assigned(LRequest) then
    LRequest.Cancel;
end;

end.
