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
///   TMCPClient.Cancel from another thread: over stdio (the server is told), over 2026 HTTP (the
///   stream is closed) and over a legacy HTTP session (closed, and the server is told).
/// </summary>
unit MCPConnect.Tests.Client.Cancel;

interface

uses
  System.SysUtils, System.Classes, System.SyncObjs,

  DUnitX.TestFramework,

  JRPC.Connection,

  MCPConnect.Client,
  MCPConnect.Client.Transport.HTTP,
  MCPConnect.Client.Transport.Stdio;

type
  /// <summary>
  ///   Runs one call on a thread of its own and keeps the class of what it raised.
  /// </summary>
  TBackgroundCall = class(TThread)
  private
    FProc: TProc;
    FErrorClass: string;
    FErrorMessage: string;
  protected
    procedure Execute; override;
  public
    constructor Create(const AProc: TProc);

    /// <summary>
    ///   True when the call ended within ATimeout ms.
    /// </summary>
    function Ended(ATimeout: Cardinal): Boolean;

    property ErrorClass: string read FErrorClass;
    property ErrorMessage: string read FErrorMessage;
  end;

  /// <summary>
  ///   A server that reads everything and never answers. Keeps what the client sent.
  /// </summary>
  TSilentTransport = class(TInterfacedObject, IJRPCMessageTransport)
  private
    FLock: TCriticalSection;
    FClosed: TEvent;
    FSent: string;
  public
    constructor Create;
    destructor Destroy; override;

    function Receive(out AText: string): Boolean;
    procedure Send(const AText: string);
    procedure Close;

    /// <summary>
    ///   True when a message for AMethod was sent.
    /// </summary>
    function WasSent(const AMethod: string): Boolean;
  end;

  [TestFixture]
  TMCPClientCancelTest = class
  private
    function WaitUntil(const ACondition: TFunc<Boolean>; ATimeout: Cardinal): Boolean;
    function ToolText(AClient: TMCPClient; const AName: string): string;
    procedure CancelWhenRunning(AClient: TMCPClient; ACall: TBackgroundCall);
  public
    [Test]
    procedure TestStdioCancelReachesTheServer;
    [Test]
    procedure TestStdioCancelWithNothingRunning;
    [Test]
    procedure TestCancelDuringAutoProbeStopsConnect;
    [Test]
    procedure TestHttpCancelClosesTheStream;
    [Test]
    procedure TestHttpCancelTypedCall;
    [Test]
    procedure TestLegacyHttpCancelTellsTheSession;
  end;

implementation

uses
  Winapi.Windows,

  JRPC.Core,

  MCPConnect.MCP.Types.Base,
  MCPConnect.MCP.Types.Tools,
  MCPConnect.Tests.Client,
  MCPConnect.Tests.Client.Legacy;

{ TBackgroundCall }

constructor TBackgroundCall.Create(const AProc: TProc);
begin
  inherited Create(True);
  FreeOnTerminate := False;
  FProc := AProc;
end;

procedure TBackgroundCall.Execute;
begin
  try
    FProc();
  except
    on E: Exception do
    begin
      FErrorClass := E.ClassName;
      FErrorMessage := E.Message;
    end;
  end;
end;

function TBackgroundCall.Ended(ATimeout: Cardinal): Boolean;
begin
  Result := WaitForSingleObject(Handle, ATimeout) = WAIT_OBJECT_0;
end;

{ TSilentTransport }

constructor TSilentTransport.Create;
begin
  inherited Create;
  FLock := TCriticalSection.Create;
  FClosed := TEvent.Create(nil, True, False, '');
end;

destructor TSilentTransport.Destroy;
begin
  FClosed.Free;
  FLock.Free;
  inherited;
end;

function TSilentTransport.Receive(out AText: string): Boolean;
begin
  AText := '';
  FClosed.WaitFor(INFINITE);
  Result := False;
end;

procedure TSilentTransport.Send(const AText: string);
begin
  FLock.Enter;
  try
    FSent := FSent + AText + sLineBreak;
  finally
    FLock.Leave;
  end;
end;

procedure TSilentTransport.Close;
begin
  FClosed.SetEvent;
end;

function TSilentTransport.WasSent(const AMethod: string): Boolean;
begin
  FLock.Enter;
  try
    Result := FSent.Replace('\/', '/').Contains('"' + AMethod + '"');
  finally
    FLock.Leave;
  end;
end;

{ TMCPClientCancelTest }

function TMCPClientCancelTest.WaitUntil(const ACondition: TFunc<Boolean>; ATimeout: Cardinal): Boolean;
var
  LStart: Cardinal;
begin
  LStart := GetTickCount;
  repeat
    if ACondition() then
      Exit(True);
    Sleep(50);
  until GetTickCount - LStart > ATimeout;
  Result := False;
end;

function TMCPClientCancelTest.ToolText(AClient: TMCPClient; const AName: string): string;
var
  LResult: TCallToolResult;
begin
  LResult := AClient.CallTool(AName);
  try
    Result := (LResult.Content[0] as TTextContent).Text;
  finally
    LResult.Free;
  end;
end;

procedure TMCPClientCancelTest.CancelWhenRunning(AClient: TMCPClient; ACall: TBackgroundCall);
begin
  ACall.Start;
  // Long enough for the request to have left; the server holds the answer for seconds
  Sleep(500);
  Assert.IsFalse(ACall.Ended(0), 'the call ended before Cancel: ' + ACall.ErrorMessage);

  AClient.Cancel;

  Assert.IsTrue(ACall.Ended(5000), 'Cancel did not stop the call');
  Assert.AreEqual(EMCPClientCancelledError.ClassName, ACall.ErrorClass, ACall.ErrorMessage);
end;

procedure TMCPClientCancelTest.TestStdioCancelReachesTheServer;
var
  LTransport: TMCPStdioTransport;
  LClient: TMCPClient;
  LCall: TBackgroundCall;
begin
  LTransport := TMCPStdioTransport.Create(Format('"%s" --stdio-server', [ParamStr(0)]));
  LClient := TMCPClient.Create(LTransport);
  try
    LClient.CallTimeout := 15000;
    LClient.Connect;

    LCall := TBackgroundCall.Create(
      procedure
      begin
        LClient.CallTool('stdiotest_slow').Free;
      end);
    try
      CancelWhenRunning(LClient, LCall);
    finally
      LCall.Free;
    end;

    // The connection multiplexes: the client is still usable, and the tool saw the cancel
    Assert.IsTrue(WaitUntil(
      function: Boolean
      begin
        Result := ToolText(LClient, 'stdiotest_slow_state') = 'cancelled';
      end, 5000), 'the server did not hear about the cancel');
  finally
    LClient.Free;
  end;
end;

procedure TMCPClientCancelTest.TestStdioCancelWithNothingRunning;
var
  LTransport: TMCPStdioTransport;
  LClient: TMCPClient;
begin
  LTransport := TMCPStdioTransport.Create(Format('"%s" --stdio-server', [ParamStr(0)]));
  LClient := TMCPClient.Create(LTransport);
  try
    LClient.CallTimeout := 15000;
    LClient.Connect;

    LClient.Cancel;

    // An earlier Cancel does not touch a call that starts after it
    Assert.AreEqual('echo', ToolText(LClient, 'clienttest_echo'));
  finally
    LClient.Free;
  end;
end;

procedure TMCPClientCancelTest.TestCancelDuringAutoProbeStopsConnect;
var
  LSilent: TSilentTransport;
  LTransport: IJRPCMessageTransport;
  LClient: TMCPClient;
  LCall: TBackgroundCall;
begin
  LSilent := TSilentTransport.Create;
  LTransport := LSilent;
  LClient := TMCPClient.Create(LTransport);
  try
    LClient.Protocol := TMCPClientProtocol.Auto;
    // Ends the handshake of a Connect that goes on after the cancel, so the test fails, not hangs
    LClient.CallTimeout := 8000;

    LCall := TBackgroundCall.Create(
      procedure
      begin
        LClient.Connect;
      end);
    try
      CancelWhenRunning(LClient, LCall);
    finally
      LCall.Free;
    end;

    Assert.IsTrue(LSilent.WasSent('server/discover'), 'the probe was not sent');
    // A cancelled probe says nothing about the server: it is no reason to try the older handshake
    Assert.IsFalse(LSilent.WasSent('initialize'), 'Connect went on to initialize after the cancel');
  finally
    LClient.Free;
  end;
end;

procedure TMCPClientCancelTest.TestHttpCancelClosesTheStream;
var
  LServer: TFixedAnswerServer;
  LClient: TMCPClient;
  LCall: TBackgroundCall;
begin
  // A stream that stays open with nothing on it for half a minute
  LServer := TFixedAnswerServer.Create(200, 'text/event-stream', '', 30000);
  try
    LClient := TMCPClient.Create(TMCPHTTPTransport.Create(LServer.URL, '', 0));
    try
      LCall := TBackgroundCall.Create(
        procedure
        var
          LParams: TRequestMetaParams;
        begin
          LParams := TRequestMetaParams.Create;
          try
            LClient.Call('tools/list', LParams).Free;
          finally
            LParams.Free;
          end;
        end);
      try
        CancelWhenRunning(LClient, LCall);
      finally
        LCall.Free;
      end;
    finally
      LClient.Free;
    end;
  finally
    LServer.Free;
  end;
end;

procedure TMCPClientCancelTest.TestHttpCancelTypedCall;
var
  LServer: TFixedAnswerServer;
  LClient: TMCPClient;
  LCall: TBackgroundCall;
begin
  LServer := TFixedAnswerServer.Create(200, 'text/event-stream', '', 30000);
  try
    LClient := TMCPClient.Create(TMCPHTTPTransport.Create(LServer.URL, '', 0));
    try
      // CallTool goes through ExecuteAs<T>, the other way a call leaves over HTTP
      LCall := TBackgroundCall.Create(
        procedure
        begin
          LClient.CallTool('anything').Free;
        end);
      try
        CancelWhenRunning(LClient, LCall);
      finally
        LCall.Free;
      end;
    finally
      LClient.Free;
    end;
  finally
    LServer.Free;
  end;
end;

procedure TMCPClientCancelTest.TestLegacyHttpCancelTellsTheSession;
var
  LServer: TLegacyHTTPServer;
  LClient: TMCPClient;
  LCall: TBackgroundCall;
begin
  LServer := TLegacyHTTPServer.Create;
  try
    LClient := TMCPClient.Create(TMCPHTTPTransport.Create(LServer.URL, '', 0));
    try
      LClient.Protocol := TMCPClientProtocol.Legacy;
      LClient.Connect;

      LCall := TBackgroundCall.Create(
        procedure
        begin
          LClient.CallTool('slow').Free;
        end);
      try
        CancelWhenRunning(LClient, LCall);
      finally
        LCall.Free;
      end;

      // Sent from a thread of its own, inside the session
      Assert.IsTrue(WaitUntil(
        function: Boolean
        begin
          Result := LServer.LastFor('notifications/cancelled') <> '';
        end, 3000), 'no notifications/cancelled reached the server');
      Assert.StartsWith(Format('notifications/cancelled|%s|', [LServer.SessionId]),
        LServer.LastFor('notifications/cancelled'));
    finally
      LClient.Free;
    end;
  finally
    LServer.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TMCPClientCancelTest);

end.
