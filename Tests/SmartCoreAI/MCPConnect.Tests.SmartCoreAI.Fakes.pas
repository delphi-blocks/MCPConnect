{******************************************************************************}
{                                                                              }
{  Delphi MCP Connect Library                                                  }
{                                                                              }
{  Copyright (c) Paolo Rossi <dev@paolorossi.net>                              }
{  All rights reserved.                                                        }
{                                                                              }
{  https://github.com/delphi-blocks/MCPConnect                                 }
{                                                                              }
{******************************************************************************}

/// <summary>
///   What stands on the two sides of a bridge in the tests: a SmartCore AI driver whose model does what the prompt says, and a
///   MCP server in memory. The agent between them is the real one.
/// </summary>
unit MCPConnect.Tests.SmartCoreAI.Fakes;

interface

uses
  System.SysUtils, System.Classes, System.Types, System.SyncObjs, System.JSON, System.Generics.Collections,

  SmartCoreAI.Types,
  SmartCoreAI.Driver,
  SmartCoreAI.Driver.Models,

  JRPC.Client;

type
  /// <summary>
  ///   A provider without a network. To a prompt it answers with a tool call for each line, "name arguments"; to the results of
  ///   the tools it answers "done".
  /// </summary>
  /// <remarks>
  ///   The OnTurnBeforeRequest of the agent gets the TAIModelRequest.
  /// </remarks>
  TFakeDriver = class(TAIDriver)
  public const
    ID = 'MCPFake';
  public
    class function GetDriverId: string; override;
    function LoadModels(AClient: TAIRestClient): TAIModelIdArray; override;
    function ExecuteModelRequest(AClient: TAIRestClient; ARequest: TAIModelRequest;
      const ACallback: IAICallback): IAIFuture<TAIModelResponse>; override;
  end;

  /// <summary>
  ///   A MCP server in memory. Its tools and what they answer are JSON, as they come from the wire.
  /// </summary>
  TFakeServer = class(TInterfacedObject, IJRPCClientTransport, IJRPCStreamingTransport, IJRPCAbortableTransport)
  public const
    /// <summary>
    ///   A tool that does not answer until Release, or until AbortsNeeded aborts.
    /// </summary>
    HANG = 'hang';
    MAX_HANG = 5000;
  private
    FLock: TCriticalSection;
    FAnswers: TDictionary<string, string>;
    FTools: string;
    FCalls: string;
    FAborts: Integer;
    FAbortsNeeded: Integer;
    FInterrupted: Boolean;
    FHanging: TEvent;
    FFreed: TEvent;
    function GetCalls: string;
    procedure WaitHere;
  public
    constructor Create;
    destructor Destroy; override;

    function SendAndReceive(const ARequest: string): string;
    procedure Send(const ARequest: string);
    procedure SendAndReceiveFrames(const ARequest: string; const AOnFrame: TJRPCFrameProc);
    procedure Abort;

    /// <summary>
    ///   Adds a tool.
    /// </summary>
    /// <param name="AAnswer">
    ///   The items of its content; or, after a "=", the members of its result; or, after a "!", the message of the JSON-RPC
    ///   error it answers with.
    /// </param>
    /// <param name="AMembers">
    ///   The members of its definition beside the name.
    /// </param>
    procedure AddTool(const AName, AAnswer: string; const AMembers: string = '"inputSchema":{"type":"object"}');

    /// <summary>
    ///   Lets the tool that hangs answer.
    /// </summary>
    procedure Release;

    /// <summary>
    ///   Makes the tool that hangs do it again, after a Release or an abort.
    /// </summary>
    procedure HangAgain;

    /// <summary>
    ///   The calls that arrived, "name arguments", with a semicolon between them.
    /// </summary>
    property Calls: string read GetCalls;

    /// <summary>
    ///   Set when the tool that hangs has been called.
    /// </summary>
    property Hanging: TEvent read FHanging;

    /// <summary>
    ///   With 2 the first abort is lost, as when it comes before the request has left.
    /// </summary>
    property AbortsNeeded: Integer read FAbortsNeeded write FAbortsNeeded;

    property Aborts: Integer read FAborts;

    /// <summary>
    ///   True when it was an abort that ended the tool that hangs.
    /// </summary>
    property Interrupted: Boolean read FInterrupted;
  end;

implementation

type
  /// <summary>
  ///   An answer that is already there.
  /// </summary>
  TReadyFuture = class(TInterfacedObject, IAsyncResult, IAIAsyncResult, IAIFuture<TAIModelResponse>)
  private
    FResponse: TAIModelResponse;
  public
    constructor Create(AResponse: TAIModelResponse);
    destructor Destroy; override;

    // IAsyncResult
    function GetAsyncContext: TObject;
    function GetAsyncWaitEvent: TMultiWaitEvent;
    function GetCompletedSynchronously: Boolean;
    function GetIsCompleted: Boolean;
    function GetIsCancelled: Boolean;
    function Cancel: Boolean;

    // IAIAsyncResult
    procedure Release(AObj: TObject);
    function Wait(ATimeout: Cardinal = INFINITE): Boolean;

    // IAIFuture<T>
    function Value(AReleaseOwnership: Boolean = False): TAIModelResponse;
    function Convert(const AConverter: TAIFutureConverter<TAIModelResponse>): IAIFuture;
  end;

{ TReadyFuture }

constructor TReadyFuture.Create(AResponse: TAIModelResponse);
begin
  inherited Create;
  FResponse := AResponse;
end;

destructor TReadyFuture.Destroy;
begin
  FResponse.Free;
  inherited;
end;

function TReadyFuture.GetAsyncContext: TObject;
begin
  Result := nil;
end;

function TReadyFuture.GetAsyncWaitEvent: TMultiWaitEvent;
begin
  Result := nil;
end;

function TReadyFuture.GetCompletedSynchronously: Boolean;
begin
  Result := True;
end;

function TReadyFuture.GetIsCompleted: Boolean;
begin
  Result := True;
end;

function TReadyFuture.GetIsCancelled: Boolean;
begin
  Result := False;
end;

function TReadyFuture.Cancel: Boolean;
begin
  Result := False;
end;

procedure TReadyFuture.Release(AObj: TObject);
begin
  AObj.Free;
end;

function TReadyFuture.Wait(ATimeout: Cardinal): Boolean;
begin
  Result := True;
end;

function TReadyFuture.Value(AReleaseOwnership: Boolean): TAIModelResponse;
begin
  Result := FResponse;
  if AReleaseOwnership then
    FResponse := nil;
end;

function TReadyFuture.Convert(const AConverter: TAIFutureConverter<TAIModelResponse>): IAIFuture;
begin
  raise ENotSupportedException.Create('Convert');
end;

{ TFakeDriver }

class function TFakeDriver.GetDriverId: string;
begin
  Result := ID;
end;

function TFakeDriver.LoadModels(AClient: TAIRestClient): TAIModelIdArray;
begin
  Result := nil;
end;

function TFakeDriver.ExecuteModelRequest(AClient: TAIRestClient; ARequest: TAIModelRequest;
  const ACallback: IAICallback): IAIFuture<TAIModelResponse>;
var
  LResponse: TAIModelResponse;
  LCall: TAIToolCall;
  LLine: string;
  LSpace: Integer;
begin
  ACallback.DoBeforeRequest(ARequest);

  LResponse := TAIModelResponse.Create;
  Result := TReadyFuture.Create(LResponse);
  if ARequest.Messages.Last.Role = TAIMessageRole.Tool then
  begin
    LResponse.Status := TAIResponseStatus.Completed;
    LResponse.Message.AddText('done');
    Exit;
  end;

  LResponse.Status := TAIResponseStatus.RequiresTools;
  for LLine in ARequest.Messages.Last.GetText.Split([#10]) do
  begin
    LSpace := LLine.IndexOf(' ');
    LCall := TAIToolCall.Create;
    LResponse.Message.ToolCalls.Add(LCall);
    LCall.ID := 'call_' + LResponse.Message.ToolCalls.Count.ToString;
    LCall.Name := LLine.Substring(0, LSpace);
    LCall.Arguments := TJSONObject.ParseJSONValue(LLine.Substring(LSpace + 1));
  end;
end;

{ TFakeServer }

constructor TFakeServer.Create;
begin
  inherited;
  FLock := TCriticalSection.Create;
  FAnswers := TDictionary<string, string>.Create;
  FHanging := TEvent.Create;
  FFreed := TEvent.Create;
  FAbortsNeeded := 1;
end;

destructor TFakeServer.Destroy;
begin
  FFreed.Free;
  FHanging.Free;
  FAnswers.Free;
  FLock.Free;
  inherited;
end;

procedure TFakeServer.AddTool(const AName, AAnswer, AMembers: string);
begin
  if FTools <> '' then
    FTools := FTools + ',';
  FTools := FTools + Format('{"name":"%s",%s}', [AName, AMembers]);
  FAnswers.AddOrSetValue(AName, AAnswer);
end;

procedure TFakeServer.Release;
begin
  FFreed.SetEvent;
end;

procedure TFakeServer.HangAgain;
begin
  FAborts := 0;
  FInterrupted := False;
  FHanging.ResetEvent;
  FFreed.ResetEvent;
end;

function TFakeServer.GetCalls: string;
begin
  FLock.Enter;
  try
    Result := FCalls;
  finally
    FLock.Leave;
  end;
end;

procedure TFakeServer.Abort;
begin
  if TInterlocked.Increment(FAborts) = FAbortsNeeded then
  begin
    FInterrupted := True;
    FFreed.SetEvent;
  end;
end;

procedure TFakeServer.WaitHere;
begin
  FHanging.SetEvent;
  FFreed.WaitFor(MAX_HANG);
  if FInterrupted then
    raise EJRPCClientError.Create('The request was aborted');
end;

function TFakeServer.SendAndReceive(const ARequest: string): string;
var
  LRequest: TJSONValue;
  LArguments: TJSONValue;
  LName, LCall, LAnswer: string;
begin
  LRequest := TJSONObject.ParseJSONValue(ARequest);
  try
    if LRequest.GetValue<string>('method') = 'tools/list' then
      LAnswer := '"result":{"resultType":"complete","ttlMs":0,"cacheScope":"private","tools":[' + FTools + ']}'
    else
    begin
      LName := LRequest.GetValue<string>('params.name');
      LCall := LName;
      // The client leaves out the arguments when there are none
      LArguments := LRequest.FindValue('params.arguments');
      if Assigned(LArguments) then
        LCall := LCall + ' ' + LArguments.ToJSON;
      FLock.Enter;
      try
        if FCalls <> '' then
          FCalls := FCalls + ';';
        FCalls := FCalls + LCall;
      finally
        FLock.Leave;
      end;

      if LName = HANG then
        WaitHere;

      LAnswer := FAnswers[LName];
      if LAnswer.StartsWith('!') then
        LAnswer := '"error":{"code":-32602,"message":"' + LAnswer.Substring(1) + '"}'
      else if LAnswer.StartsWith('=') then
        LAnswer := '"result":{"resultType":"complete",' + LAnswer.Substring(1) + '}'
      else
        LAnswer := '"result":{"resultType":"complete","content":[' + LAnswer + ']}';
    end;
    Result := '{"jsonrpc":"2.0","id":' + LRequest.FindValue('id').ToJSON + ',' + LAnswer + '}';
  finally
    LRequest.Free;
  end;
end;

procedure TFakeServer.Send(const ARequest: string);
begin
end;

procedure TFakeServer.SendAndReceiveFrames(const ARequest: string; const AOnFrame: TJRPCFrameProc);
begin
  AOnFrame(SendAndReceive(ARequest));
end;

initialization
  TAIDriverRegistry.RegisterDriver(TFakeDriver);

finalization
  TAIDriverRegistry.UnregisterDriver(TFakeDriver);

end.
