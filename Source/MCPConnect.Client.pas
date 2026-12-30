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
unit MCPConnect.Client;

interface

{$I MCPConnect.inc}
{$SCOPEDENUMS ON}

uses
  System.SysUtils, System.Classes, System.JSON, System.Rtti, System.TypInfo,
  System.Generics.Collections, System.SyncObjs,

  Neon.Core.Persistence,
  Neon.Core.Persistence.JSON,
  Neon.Core.Utils,

  JRPC.Core,
  JRPC.Client,
  JRPC.Connection,

  MCPConnect.MCP.Types.Base,
  MCPConnect.MCP.Types.Tool,
  MCPConnect.MCP.Types.Tools,
  MCPConnect.MCP.Types.Resources,
  MCPConnect.MCP.Types.Prompts,
  MCPConnect.MCP.Types.Completion,
  MCPConnect.MCP.Types.Mrtr,
  MCPConnect.MCP.Types.Subscriptions,
  MCPConnect.MCP.Types.Notifications,
  MCPConnect.MCP.Types.Errors;

const
  /// <summary>
  ///   The name this client reports in the request "_meta" clientInfo.
  /// </summary>
  MCP_CLIENT_NAME = 'MCPConnect';

  /// <summary>
  ///   The version this client reports in the request "_meta" clientInfo.
  /// </summary>
  MCP_CLIENT_VERSION = '1.0';

  /// <summary>
  ///   How many input rounds one tool call may take before the client gives up.
  /// </summary>
  MCP_CLIENT_MAX_ROUNDS = 10;

  /// <summary>
  ///   How many pages one list call may follow before the client gives up.
  /// </summary>
  /// <remarks>
  ///   A guard against a server that never stops paging, not a size limit
  ///   anyone should reach: at a typical page size it is tens of thousands of
  ///   items.
  /// </remarks>
  MCP_CLIENT_MAX_PAGES = 1000;

  /// <summary>
  ///   The revision a legacy handshake asks for: the newest one before 2026-07-28.
  /// </summary>
  MCP_LEGACY_CLIENT_LATEST_VERSION = '2025-11-25';

  /// <summary>
  ///   The pre-2026 revisions the client accepts in an initialize result, newest first.
  /// </summary>
  /// <remarks>
  ///   All three share the handshake, the Streamable HTTP session and the shapes the client reads.
  ///   2024-11-05 is not among them: its HTTP transport is the older SSE one, a different protocol.
  /// </remarks>
  MCP_LEGACY_CLIENT_VERSIONS: array[0..2] of string = ('2025-11-25', '2025-06-18', '2025-03-26');

  /// <summary>
  ///   Milliseconds the automatic protocol detection waits for a server/discover answer over a
  ///   connection (stdio) before it tries the legacy handshake.
  /// </summary>
  MCP_CLIENT_PROBE_TIMEOUT = 10000;

  /// <summary>
  ///   The HTTP header a pre-2026 Streamable HTTP server names its session with.
  /// </summary>
  MCP_HEADER_SESSION_ID = 'Mcp-Session-Id';

resourcestring
  SMCPClientParamsRequired = 'The request params are required: they carry the per-request "_meta"';
  SMCPClientParamsSerialization = 'The request params could not be serialized to JSON';
  SMCPClientResultNotObject = 'The result is not a JSON object';
  SMCPClientUnknownContent = 'Unknown tool result content type [%s]';
  SMCPClientInputRequired = 'The server requires input this client cannot provide: no handler is configured for it';
  SMCPClientUnknownInputRequest = 'Unknown input request [%s]';
  SMCPClientInputHandlerNil = 'The input handler for [%s] returned no result';
  SMCPClientTooManyRounds = 'The tool call still requires input after %d rounds';
  SMCPClientCallTimedOut = 'The client stopped waiting after %d ms';
  SMCPClientCursorRepeated ='The server returned the %s cursor [%s] a second time: the list would never end';
  SMCPClientTooManyPages = 'The server is still paging %s after %d pages';
  SMCPClientInvalidPromptMessage = 'A prompt message is missing its content';
  SMCPListenOverConnection = 'subscriptions/listen is not implemented over a connection transport yet';
  SMCPListenNoTransport = 'No transport factory for subscriptions/listen';
  SMCPListenFilterRequired = 'A subscription filter is required';
  SMCPListenAckTimeout = 'The server did not acknowledge the subscription in time';
  SMCPListenEndedBeforeAck = 'The subscription stream ended before the server acknowledged it';
  SMCPListenInvalidFrame = 'The subscription stream carried an unreadable message';
  SMCPListenRefused = 'The subscription was refused: %s';
  SMCPListenLegacy = 'subscriptions/listen does not exist before 2026-07-28: a legacy server sends its ' +
    'change notifications without one';
  SMCPClientLegacyVersion = 'The server answered initialize with protocol version [%s], which this client does not speak';
  SMCPClientPeerMethodUnknown = 'The client does not answer [%s]';
  SMCPClientPeerNoHandler = 'The client has no handler for [%s]';
  SMCPClientCancelled = 'The call was cancelled by the client';
  SMCPClientServerOutput = '%s. The server wrote to stderr:' + sLineBreak + '%s';

type
  /// <summary>
  ///   Which revision of the protocol TMCPClient.Connect speaks.
  /// </summary>
  TMCPClientProtocol = (
    /// <summary>
    ///   2026-07-28 first; when the server does not understand server/discover, the pre-2026
    ///   initialize handshake.
    /// </summary>
    Auto,

    /// <summary>
    ///   2026-07-28 only: server/discover and the per-request "_meta".
    /// </summary>
    Modern,

    /// <summary>
    ///   The pre-2026 handshake only (2025-11-25, 2025-06-18, 2025-03-26).
    /// </summary>
    Legacy);

  /// <summary>
  ///   Raised by a call that TMCPClient.Cancel stopped before its answer arrived.
  /// </summary>
  EMCPClientCancelledError = class(EJRPCClientError);

  /// <summary>
  ///   An HTTP answer of 300 or more that carried no JSON-RPC message. A redirect is one: it is never followed.
  /// </summary>
  /// <remarks>
  ///   An EJRPCClientError like any other transport failure; the status is kept so the protocol
  ///   detection can tell a server that does not know the request (400, 404, 405) from one that
  ///   refuses the caller (401, 403).
  /// </remarks>
  EMCPHTTPStatusError = class(EJRPCClientError)
  private
    FStatusCode: Integer;
  public
    constructor Create(AStatusCode: Integer; const AMessage: string); reintroduce;

    /// <summary>
    ///   The HTTP status of the answer.
    /// </summary>
    property StatusCode: Integer read FStatusCode;
  end;

  /// <summary>
  ///   What a server says when it refuses a request for want of authorization: an HTTP 401, or a 403 that asks for more
  ///   scopes. The fields after Token come from the Bearer challenge of WWW-Authenticate (RFC 6750, RFC 9728).
  /// </summary>
  TMCPAuthChallenge = record
    /// <summary>
    ///   401 or 403. Look at Error rather than here: some servers send insufficient_scope with a 401.
    /// </summary>
    StatusCode: Integer;

    /// <summary>
    ///   The URL the request went to.
    /// </summary>
    ResourceURL: string;

    /// <summary>
    ///   The token that was refused, empty when none was sent. When it is no longer the current one, another call has
    ///   renewed it in the meantime, and trying again is enough.
    /// </summary>
    Token: string;

    /// <summary>
    ///   False when the request is a notification, or anything else that nobody is waiting for: renew the token if that
    ///   takes no one's help, but do not ask the user to sign in.
    /// </summary>
    Interactive: Boolean;

    /// <summary>
    ///   Whether the server sent a Bearer challenge at all. Without one the fields below are empty.
    /// </summary>
    HasBearer: Boolean;

    Realm: string;

    /// <summary>
    ///   The URL of the protected resource metadata. The server chose it: check it before use.
    /// </summary>
    ResourceMetadata: string;

    /// <summary>
    ///   The scopes the operation needs, separated by blanks as they travel.
    /// </summary>
    Scope: string;

    Error: string;
    ErrorDescription: string;

    /// <summary>
    ///   Reads the Bearer challenge of a WWW-Authenticate value, which may hold challenges of other schemes too. The
    ///   first Bearer one counts; what is malformed is skipped.
    /// </summary>
    class function Parse(const AHeader: string): TMCPAuthChallenge; static;

    /// <summary>
    ///   Scope as a list.
    /// </summary>
    function Scopes: TArray<string>;

    /// <summary>
    ///   The token is good but does not allow this operation.
    /// </summary>
    function IsInsufficientScope: Boolean;
  end;

  /// <summary>
  ///   True once the call has been cancelled: whatever is waiting on its behalf should give up.
  /// </summary>
  TMCPCancelCheck = reference to function: Boolean;

  /// <summary>
  ///   Where a transport gets the access tokens it sends, and who it turns to when the server refuses one.
  /// </summary>
  /// <remarks>
  ///   One authorizer may serve several transports (the client's and those of its subscriptions), so both methods can be
  ///   called from several threads at once. An exception raised by either ends the call and reaches the caller as it is;
  ///   an EJRPCClientError descendant is what callers expect.
  /// </remarks>
  IMCPAuthorizer = interface
  ['{D4B0C7E2-51A9-4E36-8F7D-3A62C9E1B805}']
    /// <summary>
    ///   The token for a request to AResourceURL, empty to send none. Called before every request. It may renew a token
    ///   that is about to expire, but never asks the user.
    /// </summary>
    function AccessToken(const AResourceURL: string; const ACancelled: TMCPCancelCheck): string;

    /// <summary>
    ///   The server refused the request. True when AccessToken now has a better answer, and the request is to be sent
    ///   again; False to let the refusal reach the caller.
    /// </summary>
    /// <remarks>
    ///   May take as long as a person needs to sign in. ACancelled has to be checked while waiting: nothing else tells
    ///   that the caller gave up.
    /// </remarks>
    function HandleChallenge(const AChallenge: TMCPAuthChallenge; const ACancelled: TMCPCancelCheck): Boolean;
  end;

  /// <summary>
  ///   Answers a request the server sent: takes the JSON-RPC request, returns the JSON-RPC
  ///   response or error to send back.
  /// </summary>
  TMCPPeerRequestHandler = reference to function(const ARequest: string): string;

  /// <summary>
  ///   What a transport does differently for a pre-2026 server: the Streamable HTTP session,
  ///   the request headers of the older revisions, and requests the server sends on the answer
  ///   stream.
  /// </summary>
  /// <remarks>
  ///   Optional: a transport without headers or sessions (stdio) does not implement it, and the
  ///   client then has nothing to tell it.
  /// </remarks>
  IMCPLegacyTransport = interface
  ['{8F2D6C41-3B7E-4A95-9E10-5C2A7D4B9F63}']
    /// <summary>
    ///   Switches to the pre-2026 headers (True) or back to the 2026-07-28 ones (False). Either
    ///   way the session and the version are forgotten.
    /// </summary>
    procedure SetLegacy(AEnabled: Boolean);

    /// <summary>
    ///   The version the handshake settled on, sent as MCP-Protocol-Version from then on.
    /// </summary>
    procedure SetLegacyVersion(const AVersion: string);

    /// <summary>
    ///   The session the server assigned at initialize, empty when it assigned none.
    /// </summary>
    function LegacySessionId: string;

    /// <summary>
    ///   Tells the server the session is over (HTTP DELETE) and forgets it. Best effort: never
    ///   raises.
    /// </summary>
    procedure EndLegacySession;

    /// <summary>
    ///   Who answers the requests a legacy server sends on an answer stream; nil to stop.
    /// </summary>
    procedure SetPeerRequestHandler(const AHandler: TMCPPeerRequestHandler);
  end;

  /// <summary>
  ///   A transport that can tell what the server wrote about its own failure: stderr, over stdio.
  /// </summary>
  /// <remarks>
  ///   Optional: TMCPClient adds the text to the error of a call that failed with the server gone.
  /// </remarks>
  IMCPServerOutputTransport = interface
  ['{B1E7A3D2-6C48-4F0B-9A57-2D8E41C6F395}']
    /// <summary>
    ///   The last the server wrote to stderr, when it ended on its own. Empty while it is running,
    ///   when it wrote nothing, and once the transport has been closed from this side.
    /// </summary>
    function FailureOutput: string;
  end;

  /// <summary>
  ///   What a TMCPTraceEvent reports.
  /// </summary>
  TMCPTraceKind = (
    /// <summary>
    ///   A message is about to leave: Text is the JSON, empty for the DELETE that ends a legacy session. Over HTTP,
    ///   Method, URL and Headers describe the request.
    /// </summary>
    Sent,

    /// <summary>
    ///   An HTTP answer: StatusCode and Headers. Text is the body of a refusal (300 or more) that is not a JSON-RPC
    ///   message, empty otherwise. The answer of an authorization server always has its body.
    /// </summary>
    /// <remarks>
    ///   The status is only known once the body has been read, so this follows the messages of an SSE answer and
    ///   precedes the one of a plain JSON answer. It is missing when the client refused a message of an SSE answer by
    ///   raising, a JSON-RPC error included: that ends the read before the status (always below 300) is known.
    /// </remarks>
    Response,

    /// <summary>
    ///   A message arrived: Text is what the server wrote, valid JSON or not.
    /// </summary>
    Received,

    /// <summary>
    ///   A line the server wrote to stderr (stdio only).
    /// </summary>
    ServerOutput,

    /// <summary>
    ///   The transport failed, the request was aborted, or a stdio server closed its output: Text says which.
    /// </summary>
    Failed);

  /// <summary>
  ///   One step of the traffic between the client and the server.
  /// </summary>
  TMCPTraceEvent = record
    Kind: TMCPTraceKind;

    /// <summary>
    ///   The HTTP request this event belongs to, unique in the process: it ties an answer to its request when several
    ///   run at once. 0 over stdio, where the JSON-RPC id does that.
    /// </summary>
    Exchange: Integer;

    /// <summary>
    ///   Milliseconds since the Sent event of the same exchange. 0 over stdio.
    /// </summary>
    ElapsedMs: Int64;

    /// <summary>
    ///   The message, as it travels. Never masked: arguments and results are shown whole.
    /// </summary>
    Text: string;

    /// <summary>
    ///   The HTTP method, POST or DELETE. Empty over stdio.
    /// </summary>
    Method: string;

    /// <summary>
    ///   The HTTP URL, as the transport was given it. Empty over stdio.
    /// </summary>
    URL: string;

    /// <summary>
    ///   The HTTP status, for Response only.
    /// </summary>
    StatusCode: Integer;

    /// <summary>
    ///   The HTTP headers, for Sent and Response. The values of credentials are replaced with "***": Authorization
    ///   (the scheme stays), the session id, cookies and every custom request header.
    /// </summary>
    Headers: TArray<TPair<string, string>>;
  end;

  /// <summary>
  ///   Called with each step of the traffic.
  /// </summary>
  /// <remarks>
  ///   Runs on the thread that sends or reads, several at once included, and holds the traffic up until it returns: keep
  ///   it short and thread safe. To reach the UI use TThread.Queue, never Synchronize, which deadlocks when the main
  ///   thread is the one closing the client. An exception it raises is ignored: a trace never breaks a call.
  /// </remarks>
  TMCPTraceHandler = reference to procedure(const AEvent: TMCPTraceEvent);

  /// <summary>
  ///   A transport that can report its traffic.
  /// </summary>
  /// <remarks>
  ///   Optional: over a transport that does not implement it, TMCPClient.OnTrace is never called. TMCPTracer is the
  ///   ready-made half of an implementation.
  /// </remarks>
  IMCPTraceableTransport = interface
  ['{D4A96F27-15BE-4C83-8E70-B93C52F1A6D8}']
    /// <summary>
    ///   Who is told about the traffic from now on; nil to stop. Any thread.
    /// </summary>
    procedure SetTraceHandler(const AHandler: TMCPTraceHandler);
  end;

  /// <summary>
  ///   Holds the trace handler of a transport and calls it safely. Thread safe.
  /// </summary>
  TMCPTracer = class
  private
    class var FLastExchange: Integer;
  private
    FLock: TCriticalSection;
    FHandler: TMCPTraceHandler;
    function GetHandler: TMCPTraceHandler;
    procedure SetHandler(const AValue: TMCPTraceHandler);
  public
    constructor Create;
    destructor Destroy; override;

    /// <summary>
    ///   A new TMCPTraceEvent.Exchange.
    /// </summary>
    class function NextExchange: Integer; static;

    /// <summary>
    ///   True when somebody listens: what is only needed to build an event can be skipped otherwise.
    /// </summary>
    function Active: Boolean;

    /// <summary>
    ///   Calls the handler, if there is one. Never raises.
    /// </summary>
    procedure Emit(const AEvent: TMCPTraceEvent); overload;

    /// <summary>
    ///   Emits an event that is only a text.
    /// </summary>
    procedure Emit(AKind: TMCPTraceKind; const AText: string); overload;

    property Handler: TMCPTraceHandler read GetHandler write SetHandler;
  end;

  /// <summary>
  ///   Called with an "elicitation/create" request from the server.
  /// </summary>
  /// <remarks>
  ///   Return a result the client takes ownership of. The request belongs to
  ///   the client and is valid only for the duration of the call.
  /// </remarks>
  TMCPElicitationHandler = reference to function(
    const ARequest: TElicitRequestParams): TElicitResult;

  /// <summary>
  ///   Called with a "sampling/createMessage" request from the server.
  /// </summary>
  TMCPSamplingHandler = reference to function(
    const ARequest: TCreateMessageRequestParams): TCreateMessageResult;

  /// <summary>
  ///   Called with a "roots/list" request from the server.
  /// </summary>
  TMCPRootsHandler = reference to function(
    const ARequest: TListRootsParams): TListRootsResult;

  /// <summary>
  ///   Called with the progress of one call. AProgress is valid only for the duration of the callback.
  /// </summary>
  TMCPCallProgressProc = reference to procedure(const AProgress: TProgressNotificationParams);

  /// <summary>
  ///   Called with a log message of one call. AMessage is valid only for the duration of the callback.
  /// </summary>
  TMCPCallMessageProc = reference to procedure(const AMessage: TLoggingMessageNotificationParams);

  /// <summary>
  ///   Who listens to one call of a tool: see TMCPClient.CallTool. Either callback may be nil.
  /// </summary>
  /// <remarks>
  ///   They run on the thread that reads the server: over HTTP the one that made the call, over stdio the reader thread
  ///   of the connection. There a callback must not call the client, which would wait for an answer only that thread can
  ///   read, and one already running when the call times out or is cancelled may end after CallTool has returned.
  /// </remarks>
  TMCPCallListener = record
    /// <summary>
    ///   Assigning it is what asks the server for progress.
    /// </summary>
    OnProgress: TMCPCallProgressProc;

    /// <summary>
    ///   The log messages. A 2026-07-28 server sends them only when the params set RequestMeta.LogLevel; an older one
    ///   decides by itself.
    /// </summary>
    OnMessage: TMCPCallMessageProc;
  end;

  /// <summary>
  ///   Called with a notification that arrived on a subscription stream.
  /// </summary>
  /// <remarks>
  ///   The object belongs to the stream and is valid only for the duration of
  ///   the callback.
  /// </remarks>
  TMCPSubscriptionNotification = reference to procedure(const ANotification: TJRPCNotification);

  /// <summary>
  ///   An open subscriptions/listen stream.
  /// </summary>
  /// <remarks>
  ///   Listen waits for the server's acknowledgement before returning one of
  ///   these, and raises when the server refuses the stream instead.
  ///   Blocking is a read on the stream's own thread; Close aborts it, and
  ///   Wait blocks until the stream has ended for any reason.
  /// </remarks>
  IMCPSubscription = interface
  ['{B4C5D6E7-F809-4A12-9BDE-3F4A5B6C7D8E}']
    /// <summary>
    ///   Stops the stream (aborting the read). Idempotent.
    /// </summary>
    procedure Close;

    /// <summary>
    ///   True once the stream has ended, locally or by the server.
    /// </summary>
    function Completed: Boolean;

    /// <summary>
    ///   Waits for the stream to end. False on timeout; 0 waits forever.
    /// </summary>
    function Wait(ATimeout: Cardinal): Boolean; overload;

    /// <summary>
    ///   Waits for the stream to end, with no timeout.
    /// </summary>
    function Wait: Boolean; overload;

    /// <summary>
    ///   True once the server acknowledged the subscription.
    /// </summary>
    function Acknowledged: Boolean;
  end;

  /// <summary>
  ///   A transport that mirrors tool arguments into Mcp-Param-* request
  ///   headers, as the "x-mcp-header" annotations of each tool's inputSchema
  ///   ask.
  /// </summary>
  /// <remarks>
  ///   Which arguments to mirror is only known from the tool definitions, so
  ///   the client hands them over: every ListTools replaces what the transport
  ///   knows, and the first CallTool lists the tools itself when nothing was
  ///   listed yet. A transport with no headers (stdio) does not implement it.
  /// </remarks>
  IMCPToolHeadersTransport = interface
  ['{6C8E1395-4DE0-445A-98F6-29C2FC9BB2AB}']
    /// <summary>
    ///   Replaces the header annotations known to the transport with those of
    ///   ATools. The list stays the caller's.
    /// </summary>
    procedure UpdateToolHeaders(ATools: TMCPTools);

    /// <summary>
    ///   True once UpdateToolHeaders has run at least once.
    /// </summary>
    function ToolHeadersKnown: Boolean;
  end;

  /// <summary>
  ///   Raised when tools/call answers "input_required" and the client has no
  ///   handler for one of the requests in it. The raw interim result is
  ///   carried so nothing the server sent is lost.
  /// </summary>
  EMCPClientInputRequiredError = class(EJRPCException)
  private
    FPayload: TJSONObject;
  public
    /// <summary>
    ///   Takes ownership of the "input_required" result object.
    /// </summary>
    constructor Create(APayload: TJSONObject);
    destructor Destroy; override;

    /// <summary>
    ///   The interim result, owned by the exception: inputRequests and
    ///   requestState are there for a caller that wants to continue by hand.
    /// </summary>
    property Payload: TJSONObject read FPayload;
  end;

  /// <summary>
  ///   Decodes the "data" payloads the MCP errors carry.
  /// </summary>
  /// <remarks>
  ///   The peer error stays an EJRPCRemoteError; these helpers only turn its
  ///   data into the types the specification defines for it.
  /// </remarks>
  TMCPClientErrors = class
  public
    /// <summary>
    ///   The -32022 payload: the requested version and the supported ones.
    ///   True only when E is that error and its data parses; the caller owns
    ///   the result.
    /// </summary>
    class function TryUnsupportedVersion(E: EJRPCRemoteError;
      out AData: TMCPUnsupportedVersionErrorData): Boolean;

    /// <summary>
    ///   The -32021 payload: the client capabilities the request required.
    /// </summary>
    class function TryRequiredCapabilities(E: EJRPCRemoteError;
      out ACapabilities: TMCPClientCapabilities): Boolean;
  end;

  /// <summary>
  ///   An MCP client over a streaming JSON-RPC transport: one request at a
  ///   time, with the protocol version, capabilities and "_meta" the
  ///   2026-07-28 revision requires.
  /// </summary>
  /// <remarks>
  ///   The transport owns the framing (HTTP/SSE today, stdio next) and the
  ///   JRPC client owns the envelope and the streaming dispatch. This class
  ///   owns the MCP half: the version negotiation of server/discover, the
  ///   "_meta" every request must carry, and the typed results.
  ///
  ///   CallTool parses a tools/call result into content of the right concrete
  ///   class, structuredContent and isError. An "input_required" answer is
  ///   fulfilled through OnElicitation / OnSampling / OnRoots and retried with
  ///   the answers and the requestState, up to MCP_CLIENT_MAX_ROUNDS times;
  ///   missing handlers raise EMCPClientInputRequiredError.
  /// </remarks>
  TMCPClient = class
  private
    FJRPC: TJRPCClient;
    FConnection: TJRPCConnection;
    FServerOutput: IMCPServerOutputTransport;
    FTraceable: IMCPTraceableTransport;
    FOnTrace: TMCPTraceHandler;
    FCallTimeout: Cardinal;
    FProtocolVersion: string;
    FServerInfo: TImplementation;
    FCapabilities: TServerCapabilities;
    FInstructions: string;
    FOnNotification: TJRPCNotificationProc;
    FOnError: TJRPCErrorProc;
    FOnElicitation: TMCPElicitationHandler;
    FOnSampling: TMCPSamplingHandler;
    FOnRoots: TMCPRootsHandler;
    FExtensions: TJSONObject;
    FTransportFactory: TFunc<IJRPCStreamingTransport>;
    FListenTimeout: Cardinal;
    FProtocol: TMCPClientProtocol;
    FLegacy: Boolean;
    FProbing: Boolean;
    FProbeTimeout: Cardinal;

  private type
    TInFlightCall = record
      Ticket: Int64;
      Id: TJRPCID;
      Call: IJRPCCall;
      ThreadId: TThreadID;

      /// <summary>
      ///   Whether the server may be told that the request is cancelled.
      /// </summary>
      Cancellable: Boolean;
    end;

    /// <summary>
    ///   A call that is being listened to, on the thread that made it.
    /// </summary>
    TListenedCall = record
      Token: string;
      ThreadId: TThreadID;
      Listener: TMCPCallListener;
    end;
  private
    FInFlightLock: TCriticalSection;
    FInFlight: TList<TInFlightCall>;
    FNextTicket: Int64;
    FCancelGeneration: Integer;

    /// <summary>
    ///   Guarded by FInFlightLock too.
    /// </summary>
    FListened: TList<TListenedCall>;
    FLastToken: Int64;

    function AddListener(const AListener: TMCPCallListener): string;
    procedure RemoveListener(const AToken: string);
    function FindProgressListener(AToken: TJSONValue; out AListener: TMCPCallListener): Boolean;
    function FindMessageListener(out AListener: TMCPCallListener): Boolean;
    function NotifyListener(const ANotification: TJRPCNotification): Boolean;
    class function ParseProgress(AValue: TJSONValue): TProgressNotificationParams; static;
    class function ParseMessage(AValue: TJSONValue): TLoggingMessageNotificationParams; static;

    /// <summary>
    ///   The number of Cancel calls so far. An operation reads it once, when it starts, and hands it to every request it
    ///   sends: a Cancel that lands between two of them - two pages, two rounds - then stops the next one.
    /// </summary>
    function CancelGeneration: Integer;

    /// <summary>
    ///   False when Cancel has run since AGeneration: the call is not tracked then, and must not go on.
    /// </summary>
    function TrackCall(ARequest: TJRPCRequest; const ACall: IJRPCCall; AGeneration: Integer; out ATicket: Int64): Boolean;

    procedure UntrackCall(ATicket: Int64);
    function CancelledSince(AGeneration: Integer): Boolean;
    procedure CheckCancelled(AGeneration: Integer);
    function CreateCancelledNotification(const AId: TJRPCID; const AReason: string): TJRPCNotification;

    procedure InitState;
    procedure ConnectModern(AGeneration: Integer);
    procedure ConnectLegacy(AGeneration: Integer);
    procedure ConnectAuto(AGeneration: Integer);
    function ShouldFallBack(E: Exception): Boolean;
    procedure AddServerOutput(E: Exception);
    procedure ResetProtocol;
    procedure ReadLegacyInitialize(AValue: TJSONObject);
    function CallRaw(const AMethod: string; AParams: TJSONObject; AGeneration: Integer): TJSONValue;
    procedure NotifyRaw(const AMethod: string);
    procedure StripModernMeta(AValue: TJSONObject);
    function LegacyTransport: IMCPLegacyTransport;
    function EffectiveTimeout: Cardinal;
    function ServePeerRequest(const AMethod: string; AParams: TJSONValue): TJSONObject;
    function AnswerPeerRequest(const ARequest: string): string;
    procedure HandleConnectionRequest(const ARequest: TJRPCRequest);
    procedure ForwardNotification(const ANotification: TJRPCNotification);
    procedure ForwardError(E: Exception);
    procedure ApplyMeta(AParams: TRequestMetaParams);
    procedure PatchCapabilities(AValue: TJSONObject);
    function BuildCapabilitiesJSON: TJSONObject;
    function BuildRequest(const AMethod: string; AParams: TRequestMetaParams): TJRPCRequest;
    function ExecuteRequest(ARequest: TJRPCRequest; AGeneration: Integer): TJSONValue;
    function CallIn(AGeneration: Integer; const AMethod: string; AParams: TRequestMetaParams): TJSONValue;
    function ExecuteIn<T>(AGeneration: Integer; const AMethod: string; AParams: TRequestMetaParams): T;
    procedure NotifyCancelled(const AId: TJRPCID; const AReason: string);

    /// <summary>
    ///   False for "initialize", which the older revisions forbid a client to cancel: this side stops waiting for it, and
    ///   the server is not told.
    /// </summary>
    class function IsCancellable(ARequest: TJRPCRequest): Boolean; static;
    function DeserializeResult<T>(AValue: TJSONValue): T;
    function Discover(AGeneration: Integer): TDiscoverResult;
    function TryNegotiateVersion(E: EJRPCRemoteError): Boolean;
    function ParseCallToolResult(AValue: TJSONObject): TCallToolResult;
    function ParseInputRequired(AValue: TJSONObject): TInputRequiredResult;
    function ExecuteMrtr(AGeneration: Integer; const AMethod: string; AParams: TInputRequestParams): TJSONObject;
    function Fulfill(AGeneration: Integer; AResult: TInputRequiredResult; out AResponses: TInputResponses): Boolean;
    class function ParseResourceContent(AValue: TJSONObject): TResourceContents; static;
    function ParseReadResourceResult(AValue: TJSONObject): TReadResourceResult;
    function ParseGetPromptResult(AValue: TJSONObject): TGetPromptResult;
    function ParsePromptMessage(AValue: TJSONObject): TPromptMessageBase;
    function NewPromptMessage<T: TToolContent, constructor>(ARole: TRole; AContent: TJSONObject): TPromptMessageBase;
    class function ParseContent(AValue: TJSONObject): TToolContent; static;
    class function IsInputRequired(AValue: TJSONObject): Boolean; static;
    class procedure CheckCursor(const AMethod, ACursor: string; var ASeen: TArray<string>); static;
    function ToolHeadersTransport: IMCPToolHeadersTransport;
    procedure EnsureToolHeaders(AGeneration: Integer);
    function FetchTools(AGeneration: Integer): TMCPTools;
    procedure SetOnTrace(const AValue: TMCPTraceHandler);
  public
    /// <summary>
    ///   A client over a streaming transport (Streamable HTTP): each call is
    ///   one request and its streamed answer.
    /// </summary>
    constructor Create(const ATransport: IJRPCStreamingTransport); overload;

    /// <summary>
    ///   A client over a bidirectional message transport (stdio): the client
    ///   owns a TJRPCConnection, whose reader thread multiplexes replies,
    ///   notifications and peer requests.
    /// </summary>
    constructor Create(const ATransport: IJRPCMessageTransport); overload;

    destructor Destroy; override;

    /// <summary>
    ///   Learns who the server is and which revision it speaks, and records the server identity
    ///   and capabilities.
    /// </summary>
    /// <remarks>
    ///   With Protocol = Modern this is server/discover: a server that answers -32022 is asked
    ///   again with a version both sides speak; when there is none, the peer's error is raised
    ///   unchanged.
    ///
    ///   With Protocol = Legacy it is the pre-2026 handshake: initialize, then
    ///   notifications/initialized. The capabilities are declared once, there, so OnElicitation,
    ///   OnSampling and OnRoots must be assigned before Connect.
    ///
    ///   With Protocol = Auto (the default) server/discover is tried first, and the handshake when
    ///   the server does not understand it: a JSON-RPC error other than -32022, an HTTP 400, 404 or
    ///   405, or - over stdio - no answer within ProbeTimeout. When initialize is unknown too, the
    ///   server/discover error is the one raised.
    ///
    ///   Calling Connect again starts over: a legacy session in progress is ended first.
    /// </remarks>
    procedure Connect;

    /// <summary>
    ///   Declares that the application supports an MCP extension, as MCP Apps ("io.modelcontextprotocol/ui"): it goes
    ///   among the client capabilities of every request, or of the initialize of a legacy server. A name declared
    ///   again replaces the settings it had.
    /// </summary>
    /// <param name="AName">
    ///   The identifier of the extension, with its prefix.
    /// </param>
    /// <param name="ASettings">
    ///   The settings of the extension, which the client owns from now on. Nil for one with no settings.
    /// </param>
    /// <remarks>
    ///   Call it before Connect: a legacy server is told only there, and it must not change while a call is running.
    ///   The client only declares the extension: what it asks for is up to the application.
    /// </remarks>
    procedure AddExtension(const AName: string; ASettings: TJSONObject = nil);

    /// <summary>
    ///   Stops every operation of this client in progress. Each one raises EMCPClientCancelledError in
    ///   its own thread. Callable from any thread, and returns at once.
    /// </summary>
    /// <remarks>
    ///   Over stdio the server is told with notifications/cancelled, so it stops working on the
    ///   request. Over HTTP the answer stream is closed, which is how 2026-07-28 cancels; a legacy
    ///   session is also sent notifications/cancelled, from a thread of its own. The "initialize" of
    ///   a legacy session is the exception: a client may not cancel it, so the server is not told.
    ///
    ///   An operation is one call of a method of this class, however many requests it takes: the
    ///   pages of a list, the rounds of an "input_required" answer, the attempts of Connect. A
    ///   Cancel that lands between two of them stops it before the next one. An operation started
    ///   after Cancel is not affected.
    ///
    ///   An operation whose last answer has already arrived returns it. So does one whose last HTTP
    ///   request was just about to leave when Cancel ran, once the server answers. A handler running
    ///   inside the call (OnElicitation waiting for the user, say) is not interrupted: the call stops
    ///   once it returns. Subscriptions are closed through IMCPSubscription, not here.
    /// </remarks>
    procedure Cancel;

    /// <summary>
    ///   The whole tools/list, following nextCursor until the list ends.
    ///   The caller owns the list and its tools.
    /// </summary>
    /// <remarks>
    ///   Over a transport that mirrors arguments into headers
    ///   (IMCPToolHeadersTransport) the list also refreshes which arguments
    ///   each tool asks to have mirrored.
    /// </remarks>
    function ListTools: TMCPTools;

    /// <summary>
    ///   The whole resources/list, following nextCursor until the list ends.
    ///   The caller owns the list and its resources.
    /// </summary>
    function ListResources: TMCPResources;

    /// <summary>
    ///   The whole resources/templates/list, following nextCursor. The caller
    ///   owns the list and its templates.
    /// </summary>
    function ListResourceTemplates: TMCPTemplates;

    /// <summary>
    ///   Reads a resource and returns its typed contents: each item is either
    ///   a TTextResourceContents or a TBlobResourceContents.
    /// </summary>
    /// <remarks>
    ///   resources/read may answer "input_required"; the client runs the MRTR
    ///   round trip with the same handlers tools/call uses.
    /// </remarks>
    function ReadResource(const AUri: string): TReadResourceResult;

    /// <summary>
    ///   The whole prompts/list, following nextCursor until the list ends.
    ///   The caller owns the list and its prompts.
    /// </summary>
    function ListPrompts: TMCPPrompts;

    /// <summary>
    ///   Gets a prompt with its arguments and returns the typed messages:
    ///   each is a TPromptMessage<T> with the concrete content class.
    /// </summary>
    /// <remarks>
    ///   prompts/get may answer "input_required"; the client runs the MRTR
    ///   round trip with the same handlers tools/call uses.
    /// </remarks>
    function GetPrompt(const AName: string; AArguments: TJSONObject = nil): TGetPromptResult; overload;

    /// <summary>
    ///   The same get with params the caller built. AParams stays the caller's.
    /// </summary>
    function GetPrompt(AParams: TGetPromptRequestParams): TGetPromptResult; overload;

    /// <summary>
    ///   Asks for completions with params the caller built. AParams stays the
    ///   caller's.
    /// </summary>
    function Complete(AParams: TCompleteRequestParams): TCompleteResult; overload;

    /// <summary>
    ///   Asks for completions of one argument of ARef, copying the reference's
    ///   fields into the request.
    /// </summary>
    function Complete(const ARef: TMCPCompletionReference; const AArgumentName, AArgumentValue: string): TCompleteResult; overload;

    /// <summary>
    ///   Sends AMethod with AParams and returns the raw "result" (caller
    ///   owns it). The per-request "_meta" is filled in here.
    /// </summary>
    /// <remarks>
    ///   AParams is required and owned by the caller: it is the carrier of the
    ///   progress token and log level the request asks for.
    /// </remarks>
    function Call(const AMethod: string; AParams: TRequestMetaParams): TJSONValue;

    /// <summary>
    ///   The same call, deserialized into T with the MCP Neon configuration.
    /// </summary>
    function ExecuteAs<T>(const AMethod: string; AParams: TRequestMetaParams): T;

    /// <summary>
    ///   Calls a tool and returns its typed result: content items of their
    ///   concrete class, structuredContent and isError.
    /// </summary>
    /// <remarks>
    ///   The arguments are cloned, so the caller keeps ownership of
    ///   AArguments. A tool failure (isError) is part of the result, not an
    ///   exception; an "input_required" answer raises
    ///   EMCPClientInputRequiredError.
    /// </remarks>
    function CallTool(const AName: string; AArguments: TJSONObject = nil): TCallToolResult; overload;

    /// <summary>
    ///   The same call with params the caller built, which is how a progress
    ///   token or a log level is attached to a typed call. AParams stays the
    ///   caller's.
    /// </summary>
    /// <remarks>
    ///   The object is the carrier of the round trip: the client writes the
    ///   answers it receives into InputResponses and the server's
    ///   RequestState into it before retrying. Both are put back as the
    ///   caller left them when the call ends, however it ends, so the same
    ///   object can be reused for another call.
    /// </remarks>
    function CallTool(AParams: TCallToolRequestParams): TCallToolResult; overload;

    /// <summary>
    ///   The same call, telling AListener of its progress and of its log messages while it runs.
    /// </summary>
    /// <remarks>
    ///   With an OnProgress the client gives the request a progress token of its own, for this call only: one the caller
    ///   had set is put back when the call ends. Set AParams.RequestMeta.LogLevel to ask for the messages.
    ///
    ///   A log message names no request. Over HTTP it arrives on the answer of its call, so it is always told to the
    ///   right listener. Over stdio everything shares one stream: it is told to the listener only while no other thread
    ///   has a call running.
    ///
    ///   What a listener is told does not reach OnNotification; everything else does, such as a message that could be
    ///   of two calls, or a progress that comes after its call has ended.
    /// </remarks>
    function CallTool(AParams: TCallToolRequestParams; const AListener: TMCPCallListener): TCallToolResult; overload;

    /// <summary>
    ///   Opens a subscriptions/listen stream and returns once the server has
    ///   acknowledged it.
    /// </summary>
    /// <remarks>
    ///   Each listen needs a transport of its own because the stream stays
    ///   open: assign TransportFactory (a new HTTP transport with no read
    ///   timeout) before listening while other calls are in flight. Without a
    ///   factory the client's own transport is reused, which is only safe when
    ///   nothing else is called until the subscription closes.
    ///
    ///   Over a connection transport (stdio) listen is not implemented yet and
    ///   raises EJRPCClientError, and so it does on a legacy server, which has no
    ///   such method: over stdio its notifications reach OnNotification as they come.
    /// </remarks>
    function Listen(const AFilter: TSubscriptionFilter; const AOnNotification: TMCPSubscriptionNotification): IMCPSubscription;

    /// <summary>
    ///   The version negotiated by Connect: 2026-07-28, or one of MCP_LEGACY_CLIENT_VERSIONS.
    /// </summary>
    property ProtocolVersion: string read FProtocolVersion;

    /// <summary>
    ///   Which revision Connect speaks. Default Auto.
    /// </summary>
    property Protocol: TMCPClientProtocol read FProtocol write FProtocol;

    /// <summary>
    ///   True once Connect has settled on the pre-2026 handshake.
    /// </summary>
    /// <remarks>
    ///   What changes then: requests carry no 2026 "_meta" (only a progress token); over HTTP
    ///   they carry the session the server assigned; the server asks for elicitation, sampling and
    ///   roots with requests of its own, which the same handlers answer; and Listen is not
    ///   available.
    /// </remarks>
    property IsLegacy: Boolean read FLegacy;

    /// <summary>
    ///   Milliseconds Protocol = Auto waits for server/discover over a connection (stdio) before
    ///   it tries the legacy handshake. Default MCP_CLIENT_PROBE_TIMEOUT; 0 waits as CallTimeout
    ///   does.
    /// </summary>
    /// <remarks>
    ///   A pre-2026 stdio server may ignore a request that comes before initialize instead of
    ///   refusing it. Over HTTP the transport's own timeout applies.
    /// </remarks>
    property ProbeTimeout: Cardinal read FProbeTimeout write FProbeTimeout;

    /// <summary>
    ///   Milliseconds Call waits for an answer on a connection transport; 0
    ///   waits forever. The HTTP transport has its own timeouts.
    /// </summary>
    /// <remarks>
    ///   A call that times out is cancelled on the server too: the client
    ///   sends "notifications/cancelled" for it, which a stdio server routes
    ///   to the running request, before raising EJRPCClientError. Not for the
    ///   "initialize" of a legacy session, which a client may not cancel.
    /// </remarks>
    property CallTimeout: Cardinal read FCallTimeout write FCallTimeout;

    /// <summary>
    ///   Milliseconds Listen waits for the server's acknowledgement; 0 waits
    ///   forever. Default 10000.
    /// </summary>
    /// <remarks>
    ///   A stream that ends before the acknowledgement - an empty body, a 202,
    ///   a page that is not SSE - is not waited out: Listen raises as soon as
    ///   the stream is over, whatever the timeout.
    /// </remarks>
    property ListenTimeout: Cardinal read FListenTimeout write FListenTimeout;

    /// <summary>
    ///   Creates the transport a subscription stream runs on. Each listen
    ///   needs its own transport (one long-lived HTTP request), so set this
    ///   before listening while other calls are in flight.
    /// </summary>
    property TransportFactory: TFunc<IJRPCStreamingTransport> read FTransportFactory write FTransportFactory;

    /// <summary>The server identity reported in server/discover.</summary>
    property ServerInfo: TImplementation read FServerInfo;

    /// <summary>The capabilities reported in server/discover.</summary>
    property Capabilities: TServerCapabilities read FCapabilities;

    /// <summary>The instructions reported in server/discover, empty when none.</summary>
    property Instructions: string read FInstructions;

    /// <summary>
    ///   Notifications that arrive while a call streams: progress and log
    ///   messages, in the order the server sent them. Not the ones told to
    ///   the listener of a call.
    /// </summary>
    property OnNotification: TJRPCNotificationProc read FOnNotification write FOnNotification;

    /// <summary>
    ///   Answers "elicitation/create" requests the server embeds in an interim
    ///   tool result. Assigning it also declares the elicitation/form client
    ///   capability in every request.
    /// </summary>
    /// <remarks>
    ///   A legacy server sends the same request as a JSON-RPC request of its own, answered by the
    ///   same handler - over stdio on the connection's reader thread, over HTTP on the thread of
    ///   the call whose answer stream carried it. The three handlers must then be assigned before
    ///   Connect, which is where a legacy client declares its capabilities.
    /// </remarks>
    property OnElicitation: TMCPElicitationHandler
      read FOnElicitation write FOnElicitation;

    /// <summary>
    ///   Answers "sampling/createMessage" requests. Assigning it declares the
    ///   sampling capability.
    /// </summary>
    property OnSampling: TMCPSamplingHandler read FOnSampling write FOnSampling;

    /// <summary>
    ///   Answers "roots/list" requests. Assigning it declares the roots
    ///   capability.
    /// </summary>
    property OnRoots: TMCPRootsHandler read FOnRoots write FOnRoots;

    /// <summary>
    ///   A failure of the call itself, reported once per call.
    /// </summary>
    property OnError: TJRPCErrorProc read FOnError write FOnError;

    /// <summary>
    ///   Every message sent and received as it travels, with the HTTP status and headers or the server's stderr: what a
    ///   traffic log or a debugger shows. Assign it before Connect to see the handshake; nil stops it.
    /// </summary>
    /// <remarks>
    ///   See TMCPTraceHandler for the threads it runs on. It replaces the handler of the transport the client was created
    ///   with. A Listen hands it to the transport of its own as well, with the value it has at that moment, and that one
    ///   keeps it until the subscription ends.
    /// </remarks>
    property OnTrace: TMCPTraceHandler read FOnTrace write SetOnTrace;
  end;

implementation

uses
  System.StrUtils,

  Neon.Core.Nullables;

type
  /// <summary>
  ///   What the stream thread reaches: the frame handler of a listen.
  /// </summary>
  IMCPListenState = interface
  ['{0E7A4C52-9B1D-4F38-A6E2-5C1D8B3F7A90}']
    function HandleFrame(const AJSON: string): Boolean;
  end;

  /// <summary>
  ///   Everything of a listen that its stream thread touches: the JRPC client
  ///   the stream runs on (owned), the frame and error handlers, and the state
  ///   they report into.
  /// </summary>
  /// <remarks>
  ///   Reference counted, and referenced by the frame proc the stream holds,
  ///   so it lives as long as the stream does - and the stream lives until
  ///   its thread has finished. Releasing the subscription can therefore
  ///   never free something the thread is still using, however long its read
  ///   takes to end.
  /// </remarks>
  TMCPListenState = class(TInterfacedObject, IMCPListenState)
  private
    FClient: TJRPCClient;
    FOnNotification: TMCPSubscriptionNotification;
    FWake: TEvent;
    FAcknowledged: Boolean;
    FCompleted: Boolean;
    FErrorMessage: string;
    FClosed: Integer;
  public
    /// <summary>
    ///   Takes ownership of AClient.
    /// </summary>
    constructor Create(AClient: TJRPCClient; const AOnNotification: TMCPSubscriptionNotification);
    destructor Destroy; override;

    function HandleFrame(const AJSON: string): Boolean;
    procedure HandleError(E: Exception);
    procedure Fail(const AMessage: string);

    property Client: TJRPCClient read FClient;
  end;

  /// <summary>
  ///   The stream behind IMCPSubscription: frames arrive on the JRPC stream
  ///   thread, the acknowledgement wakes Listen, and Wait polls the stream's
  ///   completion.
  /// </summary>
  TMCPSubscription = class(TInterfacedObject, IMCPSubscription)
  private
    FState: TMCPListenState;
    FStateRef: IMCPListenState;
    FStream: IJRPCStream;
  public
    constructor Create(AState: TMCPListenState);
    destructor Destroy; override;

    procedure Attach(const AStream: IJRPCStream);
    function WaitForAck(ATimeout: Cardinal): Boolean;

    procedure Close;
    function Completed: Boolean;
    function Wait(ATimeout: Cardinal): Boolean; overload;
    function Wait: Boolean; overload;
    function Acknowledged: Boolean;
  end;

{ TMCPTracer }

constructor TMCPTracer.Create;
begin
  inherited Create;
  FLock := TCriticalSection.Create;
end;

destructor TMCPTracer.Destroy;
begin
  FLock.Free;
  inherited;
end;

class function TMCPTracer.NextExchange: Integer;
begin
  Result := TInterlocked.Increment(FLastExchange);
end;

function TMCPTracer.GetHandler: TMCPTraceHandler;
begin
  FLock.Enter;
  try
    Result := FHandler;
  finally
    FLock.Leave;
  end;
end;

procedure TMCPTracer.SetHandler(const AValue: TMCPTraceHandler);
begin
  FLock.Enter;
  try
    FHandler := AValue;
  finally
    FLock.Leave;
  end;
end;

function TMCPTracer.Active: Boolean;
begin
  FLock.Enter;
  try
    Result := Assigned(FHandler);
  finally
    FLock.Leave;
  end;
end;

procedure TMCPTracer.Emit(const AEvent: TMCPTraceEvent);
var
  LHandler: TMCPTraceHandler;
begin
  // Called outside the lock, on a reference of its own: the handler may be replaced meanwhile
  LHandler := GetHandler();
  if not Assigned(LHandler) then
    Exit;

  try
    LHandler(AEvent);
  except
    // Watching the traffic must not change it
  end;
end;

procedure TMCPTracer.Emit(AKind: TMCPTraceKind; const AText: string);
var
  LEvent: TMCPTraceEvent;
begin
  LEvent := Default(TMCPTraceEvent);
  LEvent.Kind := AKind;
  LEvent.Text := AText;
  Emit(LEvent);
end;

{ TMCPClient }

procedure TMCPClient.InitState;
begin
  FProtocolVersion := MCP_LATEST_PROTOCOL_VERSION;
  FServerInfo := TImplementation.Create;
  FCapabilities := TServerCapabilities.Create;
  FExtensions := TJSONObject.Create;
  FCallTimeout := 0;
  FListenTimeout := 10000;
  FProtocol := TMCPClientProtocol.Auto;
  FProbeTimeout := MCP_CLIENT_PROBE_TIMEOUT;
  FInFlightLock := TCriticalSection.Create;
  FInFlight := TList<TInFlightCall>.Create;
  FListened := TList<TListenedCall>.Create;
end;

constructor TMCPClient.Create(const ATransport: IJRPCStreamingTransport);
var
  LLegacy: IMCPLegacyTransport;
begin
  inherited Create;
  InitState;

  FJRPC := TJRPCClient.Create(nil);
  FJRPC.Transport := ATransport;
  // The MCP type model is made of fields written in camel case.
  FJRPC.NeonConfig := MCPNeonConfig;
  FJRPC.OnNotification := ForwardNotification;
  FJRPC.OnError := ForwardError;

  // A legacy server asks for input with requests of its own, on the answer stream of the call
  // that needs it: the transport hands them over to be answered.
  if Supports(ATransport, IMCPLegacyTransport, LLegacy) then
    LLegacy.SetPeerRequestHandler(AnswerPeerRequest);

  if not Supports(ATransport, IMCPTraceableTransport, FTraceable) then
    FTraceable := nil;
end;

constructor TMCPClient.Create(const ATransport: IJRPCMessageTransport);
begin
  inherited Create;
  InitState;

  if not Supports(ATransport, IMCPServerOutputTransport, FServerOutput) then
    FServerOutput := nil;
  if not Supports(ATransport, IMCPTraceableTransport, FTraceable) then
    FTraceable := nil;

  FConnection := TJRPCConnection.Create(ATransport);
  FConnection.OnNotification := ForwardNotification;
  FConnection.OnError := ForwardError;
  // Only a legacy server sends requests; a 2026 one asks through input_required results.
  FConnection.OnRequest := HandleConnectionRequest;
  FConnection.Open;
end;

destructor TMCPClient.Destroy;
var
  LLegacy: IMCPLegacyTransport;
begin
  // The transport may outlive the client (the caller holds it too): it must not call back
  // into a freed object, and a legacy HTTP session is ended rather than left to expire.
  LLegacy := LegacyTransport;
  if Assigned(LLegacy) then
  begin
    LLegacy.SetPeerRequestHandler(nil);
    if FLegacy then
      LLegacy.EndLegacySession;
  end;
  LLegacy := nil;

  FConnection.Free;

  // Last, so the end of the connection is traced too. Only a handler of ours: one the caller set on the transport stays.
  if Assigned(FTraceable) and Assigned(FOnTrace) then
    FTraceable.SetTraceHandler(nil);

  FListened.Free;
  FInFlight.Free;
  FInFlightLock.Free;
  FJRPC.Free;
  FExtensions.Free;
  FCapabilities.Free;
  FServerInfo.Free;
  inherited;
end;

procedure TMCPClient.SetOnTrace(const AValue: TMCPTraceHandler);
begin
  FOnTrace := AValue;
  if Assigned(FTraceable) then
    FTraceable.SetTraceHandler(AValue);
end;

function TMCPClient.AddListener(const AListener: TMCPCallListener): string;
var
  LCall: TListenedCall;
begin
  FInFlightLock.Enter;
  try
    // Another one for each call: a progress that comes late is not taken for that of the next. A string, so it is
    // not mistaken for a number the caller gave to a call of their own.
    Inc(FLastToken);
    Result := Format('%s-%d', [MCP_CLIENT_NAME, FLastToken]);

    LCall.Token := Result;
    LCall.ThreadId := TThread.CurrentThread.ThreadID;
    LCall.Listener := AListener;
    FListened.Add(LCall);
  finally
    FInFlightLock.Leave;
  end;
end;

procedure TMCPClient.RemoveListener(const AToken: string);
var
  LIndex: Integer;
begin
  FInFlightLock.Enter;
  try
    for LIndex := FListened.Count - 1 downto 0 do
      if FListened[LIndex].Token = AToken then
      begin
        FListened.Delete(LIndex);
        Break;
      end;
  finally
    FInFlightLock.Leave;
  end;
end;

function TMCPClient.FindProgressListener(AToken: TJSONValue; out AListener: TMCPCallListener): Boolean;
var
  LCall: TListenedCall;
begin
  Result := False;
  if not IsJSONString(AToken) then
    Exit;

  FInFlightLock.Enter;
  try
    for LCall in FListened do
      if LCall.Token = AToken.Value then
      begin
        AListener := LCall.Listener;
        Exit(Assigned(AListener.OnProgress));
      end;
  finally
    FInFlightLock.Leave;
  end;
end;

function TMCPClient.FindMessageListener(out AListener: TMCPCallListener): Boolean;
var
  LThreadId: TThreadID;
  LCall: TListenedCall;
  LEntry: TInFlightCall;
  LIndex: Integer;
begin
  Result := False;

  FInFlightLock.Enter;
  try
    if FListened.Count = 0 then
      Exit;

    if Assigned(FConnection) then
    begin
      // One stream for every call: with calls of two threads running there is no telling whose message it is
      LThreadId := FListened.Last.ThreadId;
      for LCall in FListened do
        if LCall.ThreadId <> LThreadId then
          Exit;
      for LEntry in FInFlight do
        if LEntry.ThreadId <> LThreadId then
          Exit;
    end
    else
      // The message is on the answer of its call, which is read by the thread that made it
      LThreadId := TThread.CurrentThread.ThreadID;

    // The last one: a call made by a handler runs inside another
    for LIndex := FListened.Count - 1 downto 0 do
      if FListened[LIndex].ThreadId = LThreadId then
      begin
        AListener := FListened[LIndex].Listener;
        Exit(Assigned(AListener.OnMessage));
      end;
  finally
    FInFlightLock.Leave;
  end;
end;

class function TMCPClient.ParseProgress(AValue: TJSONValue): TProgressNotificationParams;
var
  LProgress, LTotal, LMessage, LMeta: TJSONValue;
begin
  // Nil when a required member is missing or of another type
  if not (AValue is TJSONObject) then
    Exit(nil);

  LProgress := TJSONObject(AValue).GetValue('progress');
  if not (LProgress is TJSONNumber) then
    Exit(nil);

  Result := TProgressNotificationParams.Create;
  try
    Result.SetProgressToken(TJSONObject(AValue).GetValue('progressToken'));
    Result.Progress := TJSONNumber(LProgress).AsDouble;

    LTotal := TJSONObject(AValue).GetValue('total');
    if LTotal is TJSONNumber then
      Result.Total := TJSONNumber(LTotal).AsDouble;

    LMessage := TJSONObject(AValue).GetValue('message');
    if IsJSONString(LMessage) then
      Result.Message := LMessage.Value;

    LMeta := TJSONObject(AValue).GetValue('_meta');
    if LMeta is TJSONObject then
      TNeon.JSONToObject(Result.NotificationMeta, TJSONObject(LMeta), MCPNeonConfig);
  except
    Result.Free;
    raise;
  end;
end;

class function TMCPClient.ParseMessage(AValue: TJSONValue): TLoggingMessageNotificationParams;
var
  LLevelName, LLogger, LData, LMeta: TJSONValue;
  LLevel: TMCPLogLevel;
begin
  // Nil when a required member is missing, or the level is not one of the protocol
  if not (AValue is TJSONObject) then
    Exit(nil);

  LLevelName := TJSONObject(AValue).GetValue('level');
  LData := TJSONObject(AValue).GetValue('data');
  if not IsJSONString(LLevelName) or not Assigned(LData) or not MCPLogLevelFromName(LLevelName.Value, LLevel) then
    Exit(nil);

  Result := TLoggingMessageNotificationParams.Create;
  try
    Result.Level := LLevel;
    Result.SetData(LData.Clone as TJSONValue);

    LLogger := TJSONObject(AValue).GetValue('logger');
    if IsJSONString(LLogger) then
      Result.Logger := LLogger.Value;

    LMeta := TJSONObject(AValue).GetValue('_meta');
    if LMeta is TJSONObject then
      TNeon.JSONToObject(Result.NotificationMeta, TJSONObject(LMeta), MCPNeonConfig);
  except
    Result.Free;
    raise;
  end;
end;

function TMCPClient.NotifyListener(const ANotification: TJRPCNotification): Boolean;
var
  LListener: TMCPCallListener;
  LProgress: TProgressNotificationParams;
  LMessage: TLoggingMessageNotificationParams;
begin
  Result := False;

  // The callbacks run outside the lock, which Cancel takes too
  if ANotification.Method = MCP_NOTIFY_PROGRESS then
  begin
    LProgress := ParseProgress(ANotification.Params);
    try
      if Assigned(LProgress) and FindProgressListener(LProgress.ProgressToken, LListener) then
      begin
        LListener.OnProgress(LProgress);
        Result := True;
      end;
    finally
      LProgress.Free;
    end;
  end
  else if (ANotification.Method = MCP_NOTIFY_MESSAGE) and FindMessageListener(LListener) then
  begin
    LMessage := ParseMessage(ANotification.Params);
    if Assigned(LMessage) then
    try
      LListener.OnMessage(LMessage);
      Result := True;
    finally
      LMessage.Free;
    end;
  end;
end;

procedure TMCPClient.ForwardNotification(const ANotification: TJRPCNotification);
begin
  if NotifyListener(ANotification) then
    Exit;

  if Assigned(FOnNotification) then
    FOnNotification(ANotification);
end;

procedure TMCPClient.ForwardError(E: Exception);
begin
  if Assigned(FOnError) then
    FOnError(E);
end;

procedure TMCPClient.ApplyMeta(AParams: TRequestMetaParams);
begin
  if not Assigned(AParams) then
    raise EJRPCClientError.Create(SMCPClientParamsRequired);

  AParams.RequestMeta.ProtocolVersion := FProtocolVersion;
  AParams.RequestMeta.ClientInfo.Name := MCP_CLIENT_NAME;
  AParams.RequestMeta.ClientInfo.Version := MCP_CLIENT_VERSION;

  // Capabilities and the progress token are the caller's: a request that asks
  // for progress or logging must be able to say so before it is sent.
end;

function TMCPClient.BuildRequest(const AMethod: string; AParams: TRequestMetaParams): TJRPCRequest;
var
  LParamsJSON: TJSONValue;
begin
  ApplyMeta(AParams);

  LParamsJSON := TJSONObject.ParseJSONValue(
    TNeon.ObjectToJSONString(AParams, MCPNeonConfig));
  if not (LParamsJSON is TJSONObject) then
  begin
    LParamsJSON.Free;
    raise EJRPCClientError.Create(SMCPClientParamsSerialization);
  end;

  if FLegacy then
    // The older revisions have no per-request version or capabilities: they were stated once,
    // at initialize. What stays is theirs too, such as a progress token.
    StripModernMeta(TJSONObject(LParamsJSON))
  else
    // Declare only the capabilities the configured handlers actually provide.
    PatchCapabilities(TJSONObject(LParamsJSON));

  Result := TJRPCRequest.Create;
  try
    Result.Method := AMethod;
    // SetParams takes ownership: the request frees the params with itself.
    Result.Params := LParamsJSON;
  except
    Result.Free;
    raise;
  end;
end;

procedure TMCPClient.PatchCapabilities(AValue: TJSONObject);
var
  LMeta: TJSONValue;
  LOld: TJSONPair;
  LCaps: TJSONObject;
begin
  LMeta := AValue.GetValue('_meta');
  if not (LMeta is TJSONObject) then
    Exit;

  LCaps := BuildCapabilitiesJSON;
  try
    LOld := TJSONObject(LMeta).RemovePair(MCP_META_CLIENT_CAPABILITIES);
    LOld.Free;
    TJSONObject(LMeta).AddPair(MCP_META_CLIENT_CAPABILITIES, LCaps);
    // The meta object owns it now.
    LCaps := nil;
  finally
    LCaps.Free;
  end;
end;

procedure TMCPClient.StripModernMeta(AValue: TJSONObject);
var
  LMeta: TJSONValue;
  LIndex: Integer;
  LName: string;
begin
  LMeta := AValue.GetValue('_meta');
  if not (LMeta is TJSONObject) then
    Exit;

  // Every key under the 2026 prefix: version, capabilities, client info, log level.
  for LIndex := TJSONObject(LMeta).Count - 1 downto 0 do
  begin
    LName := TJSONObject(LMeta).Pairs[LIndex].JsonString.Value;
    if LName.StartsWith('io.modelcontextprotocol/') then
      TJSONObject(LMeta).RemovePair(LName).Free;
  end;

  if TJSONObject(LMeta).Count = 0 then
    AValue.RemovePair('_meta').Free;
end;

function TMCPClient.BuildCapabilitiesJSON: TJSONObject;
var
  LElicitation: TJSONObject;
begin
  Result := TJSONObject.Create;

  if Assigned(FOnElicitation) then
  begin
    // The form mode only: url elicitation is not implemented.
    LElicitation := TJSONObject.Create;
    LElicitation.AddPair('form', TJSONObject.Create);
    Result.AddPair('elicitation', LElicitation);
  end;

  if Assigned(FOnSampling) then
    Result.AddPair('sampling', TJSONObject.Create);

  if Assigned(FOnRoots) then
    Result.AddPair('roots', TJSONObject.Create);

  if FExtensions.Count > 0 then
    Result.AddPair('extensions', FExtensions.Clone as TJSONObject);
end;

procedure TMCPClient.AddExtension(const AName: string; ASettings: TJSONObject);
begin
  if not Assigned(ASettings) then
    ASettings := TJSONObject.Create;

  // AddPair alone would create a duplicate key
  FExtensions.RemovePair(AName).Free;
  FExtensions.AddPair(AName, ASettings);
end;

function TMCPClient.Discover(AGeneration: Integer): TDiscoverResult;
var
  LParams: TRequestMetaParams;
begin
  LParams := TRequestMetaParams.Create;
  try
    Result := ExecuteIn<TDiscoverResult>(AGeneration, 'server/discover', LParams);
  finally
    LParams.Free;
  end;
end;

function TMCPClient.TryNegotiateVersion(E: EJRPCRemoteError): Boolean;
var
  LData: TMCPUnsupportedVersionErrorData;
  LVersion: string;
  LCandidate: string;
begin
  Result := False;

  if not TMCPClientErrors.TryUnsupportedVersion(E, LData) then
    Exit;

  try
    for LVersion in LData.Supported do
      for LCandidate in MCP_PROTOCOL_SUPPORTED_VERSIONS do
        if LVersion = LCandidate then
        begin
          FProtocolVersion := LVersion;
          Exit(True);
        end;
  finally
    LData.Free;
  end;
end;

procedure TMCPClient.Connect;
var
  LGeneration: Integer;
begin
  LGeneration := CancelGeneration;

  // A second Connect starts over: the session of the first one is ended, and the transport goes
  // back to the 2026 headers until the handshake says otherwise.
  ResetProtocol;
  FInstructions := '';

  case FProtocol of
    TMCPClientProtocol.Modern: ConnectModern(LGeneration);
    TMCPClientProtocol.Legacy: ConnectLegacy(LGeneration);
  else
    ConnectAuto(LGeneration);
  end;
end;

procedure TMCPClient.ConnectAuto(AGeneration: Integer);
var
  LProbeError: Exception;
  LError: Exception;
begin
  LProbeError := nil;

  FProbing := True;
  try
    try
      ConnectModern(AGeneration);
    except
      on E: Exception do
      begin
        if not ShouldFallBack(E) then
          raise;

        // Kept: when the server does not know initialize either, this is the error worth reporting
        LProbeError := Exception(AcquireExceptionObject);
      end;
    end;
  finally
    FProbing := False;
  end;

  if not Assigned(LProbeError) then
    Exit;

  try
    try
      ConnectLegacy(AGeneration);
    except
      on E: EJRPCRemoteError do
      begin
        // initialize unknown as well: a 2026 server that refused server/discover for a reason of
        // its own, which is what the caller has to see.
        if E.Code <> JRPC_METHOD_NOT_FOUND then
          raise;

        LError := LProbeError;
        LProbeError := nil;
        raise LError;
      end;
    end;
  finally
    LProbeError.Free;
  end;
end;

function TMCPClient.ShouldFallBack(E: Exception): Boolean;
begin
  // Cancel stopped the probe: the caller wants Connect to end, not to try the other handshake
  if E is EMCPClientCancelledError then
    Exit(False);

  // A refusal in JSON-RPC: Method Not Found from a server that only knows initialize, or the
  // "not initialized" error some SDKs answer instead. -32022 is a 2026 server talking.
  if E is EJRPCRemoteError then
    Exit(EJRPCRemoteError(E).Code <> MCP_UNSUPPORTED_PROTOCOL_VERSION);

  // An HTTP refusal with no JSON-RPC body: a pre-2026 server that wants a session first (400),
  // or an endpoint that does not route the request (404, 405). 401 and 403 are about the caller,
  // and the handshake would only be refused the same way.
  if E is EMCPHTTPStatusError then
    case EMCPHTTPStatusError(E).StatusCode of
      400, 404, 405: Exit(True);
    else
      Exit(False);
    end;

  // Over stdio: no answer within ProbeTimeout. A pre-2026 server may drop a request that comes
  // before initialize. One that ended has nobody left to shake hands with: its error is the one to
  // see, not the "connection is closed" initialize would get.
  Result := Assigned(FConnection) and not FConnection.Closed and (E is EJRPCClientError);
end;

procedure TMCPClient.AddServerOutput(E: Exception);
var
  LOutput: string;
begin
  // An error the server answered with speaks for itself
  if not Assigned(FServerOutput) or not (E is EJRPCClientError) then
    Exit;

  LOutput := FServerOutput.FailureOutput;
  if LOutput <> '' then
    E.Message := Format(SMCPClientServerOutput, [E.Message, LOutput]);
end;

procedure TMCPClient.ResetProtocol;
var
  LLegacy: IMCPLegacyTransport;
begin
  LLegacy := LegacyTransport;
  if Assigned(LLegacy) then
  begin
    if FLegacy then
      LLegacy.EndLegacySession;
    LLegacy.SetLegacy(False);
  end;

  FLegacy := False;
  FProtocolVersion := MCP_LATEST_PROTOCOL_VERSION;
end;

function TMCPClient.LegacyTransport: IMCPLegacyTransport;
begin
  Result := nil;
  if Assigned(FJRPC) then
    Supports(FJRPC.Transport, IMCPLegacyTransport, Result);
end;

function TMCPClient.EffectiveTimeout: Cardinal;
begin
  Result := FCallTimeout;

  // The probe gives up sooner than an ordinary call: the answer may never come.
  if FProbing and (FProbeTimeout > 0) and ((Result = 0) or (FProbeTimeout < Result)) then
    Result := FProbeTimeout;
end;

function TMCPClient.CallRaw(const AMethod: string; AParams: TJSONObject; AGeneration: Integer): TJSONValue;
var
  LRequest: TJRPCRequest;
begin
  LRequest := TJRPCRequest.Create;
  try
    LRequest.Method := AMethod;
    // The request owns the params from here
    LRequest.Params := AParams;
    Result := ExecuteRequest(LRequest, AGeneration);
  finally
    LRequest.Free;
  end;
end;

procedure TMCPClient.NotifyRaw(const AMethod: string);
var
  LNotification: TJRPCNotification;
begin
  LNotification := TJRPCNotification.Create;
  try
    LNotification.Method := AMethod;
    // No params at all: a null "params" is left out of the message, as the older revisions expect
    if Assigned(FConnection) then
      FConnection.Notify(LNotification)
    else
      FJRPC.Execute(LNotification);
  finally
    LNotification.Free;
  end;
end;

procedure TMCPClient.ConnectLegacy(AGeneration: Integer);
var
  LLegacy: IMCPLegacyTransport;
  LParams, LClientInfo: TJSONObject;
  LValue: TJSONValue;
  LVersion: string;
begin
  LLegacy := LegacyTransport;
  if Assigned(LLegacy) then
    LLegacy.SetLegacy(True);

  FLegacy := True;
  FProtocolVersion := MCP_LEGACY_CLIENT_LATEST_VERSION;

  try
    LParams := TJSONObject.Create;
    try
      LParams.AddPair('protocolVersion', MCP_LEGACY_CLIENT_LATEST_VERSION);
      // Declared once, for the whole session: the handlers assigned now are the ones that count
      LParams.AddPair('capabilities', BuildCapabilitiesJSON);

      LClientInfo := TJSONObject.Create;
      LParams.AddPair('clientInfo', LClientInfo);
      LClientInfo.AddPair('name', MCP_CLIENT_NAME);
      LClientInfo.AddPair('version', MCP_CLIENT_VERSION);
    except
      LParams.Free;
      raise;
    end;

    LValue := CallRaw('initialize', LParams, AGeneration);
    try
      if not (LValue is TJSONObject) then
        raise EJRPCClientError.Create(SMCPClientResultNotObject);

      // The server answers with the version it will speak, which need not be the one asked for
      LVersion := TJSONObject(LValue).GetValue<string>('protocolVersion', '');
      if not MatchStr(LVersion, MCP_LEGACY_CLIENT_VERSIONS) then
        raise EJRPCClientError.CreateFmt(SMCPClientLegacyVersion, [LVersion]);

      FProtocolVersion := LVersion;
      ReadLegacyInitialize(TJSONObject(LValue));
    finally
      LValue.Free;
    end;

    if Assigned(LLegacy) then
      LLegacy.SetLegacyVersion(LVersion);

    CheckCancelled(AGeneration);
    NotifyRaw('notifications/initialized');
  except
    // A half-made session is no session: end it and go back to the 2026 headers
    ResetProtocol;
    raise;
  end;
end;

procedure TMCPClient.ReadLegacyInitialize(AValue: TJSONObject);
var
  LCapabilities, LServerInfo, LInstructions: TJSONValue;
  LParsed: TServerCapabilities;
begin
  // The same shape a 2026 server reports its capabilities in, so the same class reads it
  LCapabilities := AValue.GetValue('capabilities');
  LParsed := TServerCapabilities.Create;
  try
    if LCapabilities is TJSONObject then
      TNeon.JSONToObject(LParsed, TJSONObject(LCapabilities), MCPNeonConfig);
    FCapabilities.Assign(LParsed);
  finally
    LParsed.Free;
  end;

  LServerInfo := AValue.GetValue('serverInfo');
  if LServerInfo is TJSONObject then
  begin
    FServerInfo.Name := TJSONObject(LServerInfo).GetValue<string>('name', '');
    FServerInfo.Version := TJSONObject(LServerInfo).GetValue<string>('version', '');
    // 2025-11-25 added a description; the older revisions leave it out
    if IsJSONString(TJSONObject(LServerInfo).GetValue('description')) then
      FServerInfo.Description := TJSONObject(LServerInfo).GetValue<string>('description', '');
  end;

  LInstructions := AValue.GetValue('instructions');
  if IsJSONString(LInstructions) then
    FInstructions := LInstructions.Value;
end;

function TMCPClient.ServePeerRequest(const AMethod: string; AParams: TJSONValue): TJSONObject;
var
  LRequest: TInputRequest;
  LRaw: TJSONObject;
  LAnswer: TObject;
begin
  if AMethod = 'ping' then
    Exit(TJSONObject.Create);

  // A legacy server request has the shape of a 2026 input request - a method and its params - so
  // the same class decodes it, and the same handlers answer it.
  LRequest := TInputRequest.Create;
  try
    LRaw := TJSONObject.Create;
    LRequest.Raw := LRaw;
    LRaw.AddPair('method', AMethod);
    if Assigned(AParams) and not (AParams is TJSONNull) then
      LRaw.AddPair('params', AParams.Clone as TJSONValue);

    if not LRequest.Resolve then
      raise EJRPCMethodNotFoundError.CreateFmt(SMCPClientPeerMethodUnknown, [AMethod]);

    LAnswer := nil;
    if LRequest.Method = MCP_INPUT_ELICITATION then
    begin
      if Assigned(FOnElicitation) then
        LAnswer := FOnElicitation(LRequest.AsElicitation);
    end
    else if LRequest.Method = MCP_INPUT_SAMPLING then
    begin
      if Assigned(FOnSampling) then
        LAnswer := FOnSampling(LRequest.AsSampling);
    end
    else if Assigned(FOnRoots) then
      LAnswer := FOnRoots(LRequest.AsRoots);

    if not Assigned(LAnswer) then
    begin
      // No handler means the capability was never declared: the server should not have asked
      if ((LRequest.Method = MCP_INPUT_ELICITATION) and not Assigned(FOnElicitation)) or
        ((LRequest.Method = MCP_INPUT_SAMPLING) and not Assigned(FOnSampling)) or
        ((LRequest.Method = MCP_INPUT_ROOTS) and not Assigned(FOnRoots)) then
        raise EJRPCMethodNotFoundError.CreateFmt(SMCPClientPeerNoHandler, [AMethod]);

      raise EJRPCException.CreateFmt(SMCPClientInputHandlerNil, [AMethod]);
    end;

    try
      Result := TJSONObject.ParseJSONValue(TNeon.ObjectToJSONString(LAnswer, MCPNeonConfig)) as TJSONObject;
    finally
      LAnswer.Free;
    end;
  finally
    LRequest.Free;
  end;
end;

function TMCPClient.AnswerPeerRequest(const ARequest: string): string;
var
  LRequest: TJRPCRequest;
  LResponse: TJRPCResponse;
  LError: TJRPCError;
begin
  LRequest := TJRPCRequest.CreateFromJson(ARequest);
  try
    try
      LResponse := TJRPCResponse.Create;
      try
        LResponse.Id := LRequest.Id;
        LResponse.Result := ServePeerRequest(LRequest.Method, LRequest.Params);
        Result := LResponse.ToJson;
      finally
        LResponse.Free;
      end;
    except
      on E: Exception do
      begin
        // The server is waiting for an answer under this id, whatever went wrong: an
        // EJRPCException with its own code, anything else as an internal error.
        LError := TJRPCError.CreateFromException(E, LRequest.Id);
        try
          Result := LError.ToJson;
        finally
          LError.Free;
        end;
      end;
    end;
  finally
    LRequest.Free;
  end;
end;

procedure TMCPClient.HandleConnectionRequest(const ARequest: TJRPCRequest);
var
  LResponse: TJRPCResponse;
begin
  // An exception goes back to the connection, which answers it under the request's id
  LResponse := TJRPCResponse.Create;
  try
    LResponse.Id := ARequest.Id;
    LResponse.Result := ServePeerRequest(ARequest.Method, ARequest.Params);
    FConnection.Respond(LResponse);
  finally
    LResponse.Free;
  end;
end;

procedure TMCPClient.ConnectModern(AGeneration: Integer);
var
  LResult: TDiscoverResult;
begin
  FProtocolVersion := MCP_LATEST_PROTOCOL_VERSION;

  try
    LResult := Discover(AGeneration);
  except
    on E: EJRPCRemoteError do
    begin
      if not TryNegotiateVersion(E) then
        raise;

      LResult := Discover(AGeneration);
    end;
  end;

  try
    FCapabilities.Assign(LResult.Capabilities);

    if Assigned(LResult.ResultMeta.ServerInfo) then
    begin
      FServerInfo.Name := LResult.ResultMeta.ServerInfo.Name;
      FServerInfo.Version := LResult.ResultMeta.ServerInfo.Version;
      FServerInfo.Description := LResult.ResultMeta.ServerInfo.Description;
    end;

    if LResult.Instructions.HasValue then
      FInstructions := LResult.Instructions.Value;
  finally
    LResult.Free;
  end;
end;

function TMCPClient.ListTools: TMCPTools;
begin
  Result := FetchTools(CancelGeneration);
end;

function TMCPClient.FetchTools(AGeneration: Integer): TMCPTools;
var
  LParams: TPaginatedRequestParams;
  LResult: TListToolsResult;
  LCursor: string;
  LSeen: TArray<string>;
  LTool: TMCPTool;
  LHeaders: IMCPToolHeadersTransport;
begin
  Result := TMCPTools.Create(True);

  try
    LCursor := '';
    LSeen := [];
    repeat
      LParams := TPaginatedRequestParams.Create;
      try
        if LCursor <> '' then
          LParams.Cursor := LCursor;

        LResult := ExecuteIn<TListToolsResult>(AGeneration, 'tools/list', LParams);
        try
          for LTool in LResult.Tools do
            Result.Add(LTool);

          // The tools moved to the caller's list; the result must not free
          // them when it goes.
          LResult.Tools.OwnsObjects := False;

          if LResult.NextCursor.HasValue then
            LCursor := LResult.NextCursor.Value
          else
            LCursor := '';

          // A server that hands back a cursor it already gave, or never stops
          // paging, would keep this loop going until memory runs out.
          CheckCursor('tools/list', LCursor, LSeen);
        finally
          LResult.Free;
        end;
      finally
        LParams.Free;
      end;
    until LCursor = '';

    // The definitions are what says which arguments travel as Mcp-Param-*
    // headers: a fresh list replaces what the transport knew.
    LHeaders := ToolHeadersTransport;
    if Assigned(LHeaders) then
      LHeaders.UpdateToolHeaders(Result);
  except
    Result.Free;
    raise;
  end;
end;

class procedure TMCPClient.CheckCursor(const AMethod, ACursor: string; var ASeen: TArray<string>);
var
  LSeen: string;
begin
  // The last page: nothing more to follow
  if ACursor = '' then
    Exit;

  // A cursor names a position, so the same one twice means the server has
  // gone round in a circle: following it would only repeat what came before.
  for LSeen in ASeen do
    if LSeen = ACursor then
      raise EJRPCClientError.CreateFmt(SMCPClientCursorRepeated, [AMethod, ACursor]);

  // Fresh cursors forever are a loop too, just one a set cannot see
  if Length(ASeen) >= MCP_CLIENT_MAX_PAGES then
    raise EJRPCClientError.CreateFmt(SMCPClientTooManyPages, [AMethod, MCP_CLIENT_MAX_PAGES]);

  ASeen := ASeen + [ACursor];
end;

function TMCPClient.ToolHeadersTransport: IMCPToolHeadersTransport;
begin
  Result := nil;
  if Assigned(FJRPC) then
    Supports(FJRPC.Transport, IMCPToolHeadersTransport, Result);
end;

procedure TMCPClient.EnsureToolHeaders(AGeneration: Integer);
var
  LHeaders: IMCPToolHeadersTransport;
begin
  // The older revisions have no Mcp-Param-* headers: nothing to learn the annotations for
  if FLegacy then
    Exit;

  LHeaders := ToolHeadersTransport;
  if not Assigned(LHeaders) or LHeaders.ToolHeadersKnown then
    Exit;

  // A tool that annotates a parameter with x-mcp-header must be called with
  // the matching Mcp-Param-* header, and the annotation is only in its
  // definition: list the tools once, which hands them to the transport.
  try
    FetchTools(AGeneration).Free;
  except
    // A cancel is for the whole call, not only this preliminary listing
    on EMCPClientCancelledError do
      raise;
    on EJRPCException do
      // The call goes ahead without the headers. A server that requires them
      // refuses it with a HeaderMismatch of its own, which says more than a
      // failed tools/list would.
      ;
  end;
end;

function TMCPClient.ExecuteRequest(ARequest: TJRPCRequest; AGeneration: Integer): TJSONValue;
var
  LCall: IJRPCCall;
  LError: Exception;
  LResponse: TJRPCResponse;
  LTimeout: Cardinal;
  LTicket: Int64;
begin
  if not Assigned(FConnection) then
  begin
    // The id the JRPC client would give it, given now: Cancel may have to name the request
    if ARequest.Id.IsNull then
      ARequest.Id := TJRPCClient.NewId;
    if not TrackCall(ARequest, nil, AGeneration, LTicket) then
      raise EMCPClientCancelledError.Create(SMCPClientCancelled);
    try
      try
        Exit(FJRPC.ExecuteAsJSONValue(ARequest));
      except
        // What an aborted stream leaves behind - a read cut short, no reply - is the cancel
        if CancelledSince(AGeneration) then
          raise EMCPClientCancelledError.Create(SMCPClientCancelled);
        raise;
      end;
    finally
      UntrackCall(LTicket);
    end;
  end;

  CheckCancelled(AGeneration);

  // TJRPCConnection.Call, with one step it cannot take: on a timeout the
  // server is told. Giving up locally only stops this side waiting - the
  // server would run the request to the end, for an answer that is dropped.
  try
    LCall := FConnection.CallAsync(ARequest);
  except
    on E: Exception do
    begin
      AddServerOutput(E);
      raise;
    end;
  end;

  if not TrackCall(ARequest, LCall, AGeneration, LTicket) then
  begin
    // Cancel ran while the request was being sent, too early to find it in flight
    LCall.Cancel;
    if IsCancellable(ARequest) then
      NotifyCancelled(ARequest.Id, SMCPClientCancelled);
    raise EMCPClientCancelledError.Create(SMCPClientCancelled);
  end;

  try
    LTimeout := EffectiveTimeout;
    if LTimeout = 0 then
      LCall.Wait
    else if not LCall.Wait(LTimeout) then
    begin
      LCall.Cancel;
      if IsCancellable(ARequest) then
        NotifyCancelled(ARequest.Id, Format(SMCPClientCallTimedOut, [LTimeout]));
      raise EJRPCClientError.CreateFmt(SJRPCConnectionTimeout, [LTimeout]);
    end;
  finally
    UntrackCall(LTicket);
  end;

  LError := LCall.TakeError;
  if Assigned(LError) then
  begin
    // Cancel completed the call with an error of the connection's own: the caller sees why
    if CancelledSince(AGeneration) then
    begin
      LError.Free;
      raise EMCPClientCancelledError.Create(SMCPClientCancelled);
    end;
    AddServerOutput(LError);
    raise LError;
  end;

  LResponse := LCall.TakeResponse;
  if not Assigned(LResponse) then
    raise EJRPCClientError.Create(SJRPCConnectionNoResponse);

  try
    Result := LResponse.Result.Clone as TJSONValue;
  finally
    LResponse.Free;
  end;
end;

function TMCPClient.CreateCancelledNotification(const AId: TJRPCID; const AReason: string): TJRPCNotification;
begin
  if AId.IsString then
    Result := TMCPNotification.Cancelled(AId.AsString, AReason)
  else
    Result := TMCPNotification.Cancelled(StrToInt64(AId.AsString), AReason);
end;

function TMCPClient.CancelGeneration: Integer;
begin
  FInFlightLock.Enter;
  try
    Result := FCancelGeneration;
  finally
    FInFlightLock.Leave;
  end;
end;

class function TMCPClient.IsCancellable(ARequest: TJRPCRequest): Boolean;
begin
  Result := ARequest.Method <> 'initialize';
end;

function TMCPClient.TrackCall(ARequest: TJRPCRequest; const ACall: IJRPCCall; AGeneration: Integer; out ATicket: Int64): Boolean;
var
  LEntry: TInFlightCall;
begin
  ATicket := 0;
  FInFlightLock.Enter;
  try
    // Under the same lock as Cancel: it either finds the call in the list or is seen here
    if FCancelGeneration <> AGeneration then
      Exit(False);

    Inc(FNextTicket);
    LEntry.Ticket := FNextTicket;
    LEntry.Id := ARequest.Id;
    LEntry.Cancellable := IsCancellable(ARequest);
    LEntry.Call := ACall;
    LEntry.ThreadId := TThread.CurrentThread.ThreadID;
    FInFlight.Add(LEntry);
    ATicket := LEntry.Ticket;
    Result := True;
  finally
    FInFlightLock.Leave;
  end;
end;

procedure TMCPClient.UntrackCall(ATicket: Int64);
var
  LIndex: Integer;
begin
  FInFlightLock.Enter;
  try
    for LIndex := FInFlight.Count - 1 downto 0 do
      if FInFlight[LIndex].Ticket = ATicket then
      begin
        FInFlight.Delete(LIndex);
        Break;
      end;
  finally
    FInFlightLock.Leave;
  end;
end;

function TMCPClient.CancelledSince(AGeneration: Integer): Boolean;
begin
  FInFlightLock.Enter;
  try
    Result := FCancelGeneration <> AGeneration;
  finally
    FInFlightLock.Leave;
  end;
end;

procedure TMCPClient.CheckCancelled(AGeneration: Integer);
begin
  if CancelledSince(AGeneration) then
    raise EMCPClientCancelledError.Create(SMCPClientCancelled);
end;

procedure SendInBackground(const ATransport: IJRPCClientTransport; const AMessage: string);
begin
  // Its own thread: Cancel must not wait on a POST. The interface keeps the transport alive.
  TThread.CreateAnonymousThread(
    procedure
    begin
      try
        ATransport.Send(AMessage);
      except
        // Best effort: the stream is already closed, which is what cancels the call
      end;
    end).Start;
end;

procedure TMCPClient.Cancel;
var
  LCalls: TArray<TInFlightCall>;
  LEntry: TInFlightCall;
  LAbort: IJRPCAbortableTransport;
  LTransport: IJRPCClientTransport;
  LNotification: TJRPCNotification;
  LHTTP: Boolean;
begin
  FInFlightLock.Enter;
  try
    Inc(FCancelGeneration);
    LCalls := FInFlight.ToArray;
  finally
    FInFlightLock.Leave;
  end;

  LHTTP := False;
  for LEntry in LCalls do
  begin
    if Assigned(LEntry.Call) then
    begin
      // The waiting thread wakes with the call completed; the server stops working on it
      LEntry.Call.Cancel;
      if LEntry.Cancellable then
        NotifyCancelled(LEntry.Id, SMCPClientCancelled);
    end
    else
      LHTTP := True;
  end;

  if not LHTTP or not Assigned(FJRPC) then
    Exit;

  // Closing the answer stream is the cancellation for 2026-07-28
  if Supports(FJRPC.Transport, IJRPCAbortableTransport, LAbort) then
    LAbort.Abort;

  // A pre-2026 server ties notifications/cancelled to the request through the session
  if FLegacy and Supports(FJRPC.Transport, IJRPCClientTransport, LTransport) then
    for LEntry in LCalls do
      if not Assigned(LEntry.Call) and LEntry.Cancellable then
      begin
        LNotification := CreateCancelledNotification(LEntry.Id, SMCPClientCancelled);
        try
          SendInBackground(LTransport, LNotification.ToJson);
        finally
          LNotification.Free;
        end;
      end;
end;

procedure TMCPClient.NotifyCancelled(const AId: TJRPCID; const AReason: string);
var
  LNotification: TJRPCNotification;
begin
  LNotification := CreateCancelledNotification(AId, AReason);

  try
    try
      FConnection.Notify(LNotification);
    except
      // Best effort: the connection may be gone, and the caller is about to
      // get the timeout either way. The failure still reaches OnError.
      on E: Exception do
        ForwardError(E);
    end;
  finally
    LNotification.Free;
  end;
end;

function TMCPClient.DeserializeResult<T>(AValue: TJSONValue): T;
var
  LType: TRttiType;
  LObject: TObject;
  LResult: TValue;
begin
  LType := TRttiUtils.Context.GetType(TypeInfo(T));
  if not Assigned(LType) then
    raise EJRPCClientError.Create(SJRPCClientUnknownResultType);

  // The same split the JRPC client uses: a class goes through JSONToObject
  // and is created here, anything else through JSONToValue.
  if LType.IsInstance then
  begin
    LObject := TNeon.JSONToObject(LType, AValue, MCPNeonConfig);
    TValue.Make(@LObject, LType.Handle, LResult);
    Result := LResult.AsType<T>;
  end
  else
    Result := TNeon.JSONToValue<T>(AValue, MCPNeonConfig);
end;

function TMCPClient.Call(const AMethod: string; AParams: TRequestMetaParams): TJSONValue;
begin
  Result := CallIn(CancelGeneration, AMethod, AParams);
end;

function TMCPClient.CallIn(AGeneration: Integer; const AMethod: string; AParams: TRequestMetaParams): TJSONValue;
var
  LRequest: TJRPCRequest;
begin
  LRequest := BuildRequest(AMethod, AParams);
  try
    Result := ExecuteRequest(LRequest, AGeneration);
  finally
    LRequest.Free;
  end;
end;

function TMCPClient.ExecuteAs<T>(const AMethod: string; AParams: TRequestMetaParams): T;
begin
  Result := ExecuteIn<T>(CancelGeneration, AMethod, AParams);
end;

function TMCPClient.ExecuteIn<T>(AGeneration: Integer; const AMethod: string; AParams: TRequestMetaParams): T;
var
  LRequest: TJRPCRequest;
  LValue: TJSONValue;
  LTicket: Int64;
begin
  LRequest := BuildRequest(AMethod, AParams);
  try
    if Assigned(FConnection) then
    begin
      LValue := ExecuteRequest(LRequest, AGeneration);
      try
        Result := DeserializeResult<T>(LValue);
      finally
        LValue.Free;
      end;
    end
    else
    begin
      if LRequest.Id.IsNull then
        LRequest.Id := TJRPCClient.NewId;
      if not TrackCall(LRequest, nil, AGeneration, LTicket) then
        raise EMCPClientCancelledError.Create(SMCPClientCancelled);
      try
        try
          Result := FJRPC.ExecuteAs<T>(LRequest);
        except
          CheckCancelled(AGeneration);
          raise;
        end;
      finally
        UntrackCall(LTicket);
      end;
    end;
  finally
    LRequest.Free;
  end;
end;

function TMCPClient.CallTool(const AName: string; AArguments: TJSONObject): TCallToolResult;
var
  LParams: TCallToolRequestParams;
begin
  LParams := TCallToolRequestParams.Create;
  try
    LParams.Name := AName;
    if Assigned(AArguments) then
    begin
      // The params constructor already made an empty Arguments object; release
      // it before taking the clone, or it leaks with the params.
      LParams.Arguments.Free;
      LParams.Arguments := AArguments.Clone as TJSONObject;
    end;

    Result := CallTool(LParams);
  finally
    LParams.Free;
  end;
end;

function TMCPClient.ExecuteMrtr(AGeneration: Integer; const AMethod: string; AParams: TInputRequestParams): TJSONObject;
var
  LValue: TJSONValue;
  LInput: TInputRequiredResult;
  LRounds: Integer;
  LAnswers: TInputResponses;
  LCallerResponses: TInputResponses;
  LCallerState: NullString;
  LRoundResponses: TInputResponses;
begin
  LRounds := 0;

  // The params are the caller's, and only borrowed for the rounds. What the
  // caller put in them (nothing, or a continuation made by hand) is set aside
  // and put back on the way out, so the next call made with the same object
  // does not go out carrying this call's answers and requestState - which a
  // server would take for a retry of this one.
  LCallerResponses := AParams.InputResponses;
  LCallerState := AParams.RequestState;
  LRoundResponses := nil;
  try
    while True do
    begin
      LValue := CallIn(AGeneration, AMethod, AParams);
      try
        if not (LValue is TJSONObject) then
          raise EJRPCClientError.Create(SMCPClientResultNotObject);

        if not IsInputRequired(TJSONObject(LValue)) then
        begin
          // Hand the result to the caller; the finally must not free it.
          Result := TJSONObject(LValue);
          LValue := nil;
          Exit;
        end;

        Inc(LRounds);
        if LRounds > MCP_CLIENT_MAX_ROUNDS then
          raise EJRPCClientError.CreateFmt(SMCPClientTooManyRounds,
            [MCP_CLIENT_MAX_ROUNDS]);

        LInput := ParseInputRequired(TJSONObject(LValue));
        try
          if not Fulfill(AGeneration, LInput, LAnswers) then
            // Nobody configured for this kind: the interim result is kept
            // whole so the caller can continue by hand or report precisely.
            raise EMCPClientInputRequiredError.Create(
              TJSONObject(LValue).Clone as TJSONObject);

          // The next round carries these answers and the server's
          // continuation token. The previous round's answers are this call's
          // own, never the caller's.
          AParams.InputResponses := LAnswers;
          LRoundResponses.Free;
          LRoundResponses := LAnswers;
          AParams.RequestState := LInput.RequestState;
        finally
          LInput.Free;
        end;
      finally
        LValue.Free;
      end;
    end;
  finally
    AParams.InputResponses := LCallerResponses;
    AParams.RequestState := LCallerState;
    LRoundResponses.Free;
  end;
end;

function TMCPClient.CallTool(AParams: TCallToolRequestParams): TCallToolResult;
var
  LValue: TJSONObject;
  LGeneration: Integer;
begin
  LGeneration := CancelGeneration;
  EnsureToolHeaders(LGeneration);

  LValue := ExecuteMrtr(LGeneration, 'tools/call', AParams);
  try
    Result := ParseCallToolResult(LValue);
  finally
    LValue.Free;
  end;
end;

function TMCPClient.CallTool(AParams: TCallToolRequestParams; const AListener: TMCPCallListener): TCallToolResult;
var
  LToken: string;
  LMeta: TRequestMetaObject;
  LCallerToken: TJSONValue;
begin
  LMeta := AParams.RequestMeta;
  LCallerToken := LMeta.ProgressToken;

  LToken := AddListener(AListener);
  try
    if Assigned(AListener.OnProgress) then
    begin
      // Set aside, not freed: it is put back below
      LMeta.ProgressToken := nil;
      LMeta.SetProgressToken(LToken);
    end;

    Result := CallTool(AParams);
  finally
    RemoveListener(LToken);
    if LMeta.ProgressToken <> LCallerToken then
    begin
      LMeta.ProgressToken.Free;
      LMeta.ProgressToken := LCallerToken;
    end;
  end;
end;

function TMCPClient.ListResources: TMCPResources;
var
  LParams: TPaginatedRequestParams;
  LPage: TListResourcesResult;
  LResource: TMCPResource;
  LCursor: string;
  LSeen: TArray<string>;
  LGeneration: Integer;
begin
  LGeneration := CancelGeneration;
  Result := TMCPResources.Create(True);
  try
    LCursor := '';
    LSeen := [];
    repeat
      LParams := TPaginatedRequestParams.Create;
      try
        if LCursor <> '' then
          LParams.Cursor := LCursor;

        LPage := ExecuteIn<TListResourcesResult>(LGeneration, 'resources/list', LParams);
        try
          // The page gives its items up to the caller's list.
          LPage.Resources.OwnsObjects := False;
          for LResource in LPage.Resources do
            Result.Add(LResource);

          if LPage.NextCursor.HasValue then
            LCursor := LPage.NextCursor.Value
          else
            LCursor := '';

          // A server that hands back a cursor it already gave, or never stops
          // paging, would keep this loop going until memory runs out.
          CheckCursor('resources/list', LCursor, LSeen);
        finally
          LPage.Free;
        end;
      finally
        LParams.Free;
      end;
    until LCursor = '';
  except
    Result.Free;
    raise;
  end;
end;

function TMCPClient.ListResourceTemplates: TMCPTemplates;
var
  LParams: TPaginatedRequestParams;
  LPage: TListResourceTemplatesResult;
  LTemplate: TMCPResourceTemplate;
  LCursor: string;
  LSeen: TArray<string>;
  LGeneration: Integer;
begin
  LGeneration := CancelGeneration;
  Result := TMCPTemplates.Create(True);
  try
    LCursor := '';
    LSeen := [];
    repeat
      LParams := TPaginatedRequestParams.Create;
      try
        if LCursor <> '' then
          LParams.Cursor := LCursor;

        LPage := ExecuteIn<TListResourceTemplatesResult>(LGeneration, 'resources/templates/list', LParams);
        try
          LPage.ResourceTemplates.OwnsObjects := False;
          for LTemplate in LPage.ResourceTemplates do
            Result.Add(LTemplate);

          if LPage.NextCursor.HasValue then
            LCursor := LPage.NextCursor.Value
          else
            LCursor := '';

          // A server that hands back a cursor it already gave, or never stops
          // paging, would keep this loop going until memory runs out.
          CheckCursor('resources/templates/list', LCursor, LSeen);
        finally
          LPage.Free;
        end;
      finally
        LParams.Free;
      end;
    until LCursor = '';
  except
    Result.Free;
    raise;
  end;
end;

function TMCPClient.ReadResource(const AUri: string): TReadResourceResult;
var
  LParams: TReadResourceParams;
  LValue: TJSONObject;
begin
  LParams := TReadResourceParams.Create;
  try
    LParams.Uri := AUri;

    LValue := ExecuteMrtr(CancelGeneration, 'resources/read', LParams);
    try
      Result := ParseReadResourceResult(LValue);
    finally
      LValue.Free;
    end;
  finally
    LParams.Free;
  end;
end;

function TMCPClient.ListPrompts: TMCPPrompts;
var
  LParams: TPaginatedRequestParams;
  LPage: TListPromptsResult;
  LPrompt: TMCPPrompt;
  LCursor: string;
  LSeen: TArray<string>;
  LGeneration: Integer;
begin
  LGeneration := CancelGeneration;
  Result := TMCPPrompts.Create(True);
  try
    LCursor := '';
    LSeen := [];
    repeat
      LParams := TPaginatedRequestParams.Create;
      try
        if LCursor <> '' then
          LParams.Cursor := LCursor;

        LPage := ExecuteIn<TListPromptsResult>(LGeneration, 'prompts/list', LParams);
        try
          LPage.Prompts.OwnsObjects := False;
          for LPrompt in LPage.Prompts do
            Result.Add(LPrompt);

          if LPage.NextCursor.HasValue then
            LCursor := LPage.NextCursor.Value
          else
            LCursor := '';

          // A server that hands back a cursor it already gave, or never stops
          // paging, would keep this loop going until memory runs out.
          CheckCursor('prompts/list', LCursor, LSeen);
        finally
          LPage.Free;
        end;
      finally
        LParams.Free;
      end;
    until LCursor = '';
  except
    Result.Free;
    raise;
  end;
end;

function TMCPClient.GetPrompt(const AName: string; AArguments: TJSONObject): TGetPromptResult;
var
  LParams: TGetPromptRequestParams;
begin
  LParams := TGetPromptRequestParams.Create;
  try
    LParams.Name := AName;

    if Assigned(AArguments) then
    begin
      LParams.Arguments.Free;
      LParams.Arguments := AArguments.Clone as TJSONObject;
    end;

    Result := GetPrompt(LParams);
  finally
    LParams.Free;
  end;
end;

function TMCPClient.GetPrompt(AParams: TGetPromptRequestParams): TGetPromptResult;
var
  LValue: TJSONObject;
begin
  LValue := ExecuteMrtr(CancelGeneration, 'prompts/get', AParams);
  try
    Result := ParseGetPromptResult(LValue);
  finally
    LValue.Free;
  end;
end;

function TMCPClient.Complete(AParams: TCompleteRequestParams): TCompleteResult;
begin
  Result := ExecuteAs<TCompleteResult>('completion/complete', AParams);
end;

function TMCPClient.Complete(const ARef: TMCPCompletionReference; const AArgumentName, AArgumentValue: string): TCompleteResult;
var
  LParams: TCompleteRequestParams;
begin
  LParams := TCompleteRequestParams.Create;
  try
    LParams.Ref.&Type := ARef.&Type;
    LParams.Ref.Name := ARef.Name;
    LParams.Ref.Title := ARef.Title;
    LParams.Ref.Uri := ARef.Uri;

    LParams.Argument.Name := AArgumentName;
    LParams.Argument.Value := AArgumentValue;

    Result := Complete(LParams);
  finally
    LParams.Free;
  end;
end;

class function TMCPClient.ParseResourceContent(AValue: TJSONObject): TResourceContents;
begin
  // The discriminator TReadResourceResult.Contents decodes with
  if TResourceContentsFactory.IsBlob(AValue) then
    Result := TBlobResourceContents.Create
  else
    Result := TTextResourceContents.Create;

  try
    // The concrete class is known now, so Neon binds "text" or "blob"
    // instead of dropping it on the base TResourceContents.
    TNeon.JSONToObject(Result, AValue, MCPNeonConfig);
  except
    Result.Free;
    raise;
  end;
end;

function TMCPClient.ParseReadResourceResult(AValue: TJSONObject): TReadResourceResult;
var
  LContents, LMeta, LTtl, LScope, LItem: TJSONValue;
begin
  Result := TReadResourceResult.Create;
  try
    LMeta := AValue.GetValue('_meta');
    if LMeta is TJSONObject then
      TNeon.JSONToObject(Result.ResultMeta, TJSONObject(LMeta), MCPNeonConfig);

    LTtl := AValue.GetValue('ttlMs');
    if LTtl is TJSONNumber then
      Result.TtlMs := UInt64(TJSONNumber(LTtl).AsInt64);

    LScope := AValue.GetValue('cacheScope');
    if IsJSONString(LScope) then
    begin
      if SameText(LScope.Value, 'public') then
        Result.CacheScope := TCacheScope.ScopePublic
      else if SameText(LScope.Value, 'private') then
        Result.CacheScope := TCacheScope.ScopePrivate;
    end;

    LContents := AValue.GetValue('contents');
    if LContents is TJSONArray then
      for LItem in TJSONArray(LContents) do
        if LItem is TJSONObject then
          Result.AddContent(ParseResourceContent(TJSONObject(LItem)));
  except
    Result.Free;
    raise;
  end;
end;

function TMCPClient.ParseGetPromptResult(AValue: TJSONObject): TGetPromptResult;
var
  LMessages, LMeta, LDescription, LItem: TJSONValue;
begin
  Result := TGetPromptResult.Create;
  try
    LMeta := AValue.GetValue('_meta');
    if LMeta is TJSONObject then
      TNeon.JSONToObject(Result.ResultMeta, TJSONObject(LMeta), MCPNeonConfig);

    LDescription := AValue.GetValue('description');
    if IsJSONString(LDescription) then
      Result.Description := TJSONString(LDescription).Value;

    LMessages := AValue.GetValue('messages');
    if LMessages is TJSONArray then
      for LItem in TJSONArray(LMessages) do
        if LItem is TJSONObject then
          Result.Messages.Add(ParsePromptMessage(TJSONObject(LItem)));
  except
    Result.Free;
    raise;
  end;
end;

function TMCPClient.ParsePromptMessage(AValue: TJSONObject): TPromptMessageBase;
var
  LRole: TRole;
  LRoleValue, LContentValue, LTypeValue, LResource, LBlob: TJSONValue;
  LType: string;
begin
  LRole := TRole.Assistant;
  LRoleValue := AValue.GetValue('role');
  if IsJSONString(LRoleValue) and SameText(LRoleValue.Value, 'user') then
    LRole := TRole.User;

  LContentValue := AValue.GetValue('content');
  if not (LContentValue is TJSONObject) then
    raise EJRPCClientError.Create(SMCPClientInvalidPromptMessage);

  LTypeValue := TJSONObject(LContentValue).GetValue('type');
  if Assigned(LTypeValue) then
    LType := LTypeValue.Value
  else
    LType := '';

  if LType = MCP_CONTENT_TEXT then
    Result := NewPromptMessage<TTextContent>(LRole, TJSONObject(LContentValue))
  else if LType = MCP_CONTENT_IMAGE then
    Result := NewPromptMessage<TImageContent>(LRole, TJSONObject(LContentValue))
  else if LType = MCP_CONTENT_AUDIO then
    Result := NewPromptMessage<TAudioContent>(LRole, TJSONObject(LContentValue))
  else if LType = 'resource_link' then
    Result := NewPromptMessage<TResourceLink>(LRole, TJSONObject(LContentValue))
  else if LType = 'resource' then
  begin
    // An embedded resource is text or blob, discriminated inside "resource".
    LResource := TJSONObject(LContentValue).GetValue('resource');
    if LResource is TJSONObject then
      LBlob := TJSONObject(LResource).GetValue('blob')
    else
      LBlob := nil;

    if Assigned(LBlob) then
      Result := NewPromptMessage<TEmbeddedResourceBlob>(LRole,
        TJSONObject(LContentValue))
    else
      Result := NewPromptMessage<TEmbeddedResourceText>(LRole,
        TJSONObject(LContentValue));
  end
  else
    raise EJRPCClientError.CreateFmt(SMCPClientUnknownContent, [LType]);
end;

function TMCPClient.NewPromptMessage<T>(ARole: TRole; AContent: TJSONObject): TPromptMessageBase;
var
  LMessage: TPromptMessage<T>;
begin
  LMessage := TPromptMessage<T>.Create(ARole);
  try
    TNeon.JSONToObject(LMessage.Content, AContent, MCPNeonConfig);
  except
    LMessage.Free;
    raise;
  end;

  Result := LMessage;
end;

function TMCPClient.ParseInputRequired(AValue: TJSONObject): TInputRequiredResult;
begin
  Result := TInputRequiredResult.Create;
  try
    TNeon.JSONToObject(Result, AValue, MCPNeonConfig);
  except
    Result.Free;
    raise;
  end;
end;

function TMCPClient.Fulfill(AGeneration: Integer; AResult: TInputRequiredResult; out AResponses: TInputResponses): Boolean;
var
  LPair: TPair<string, TInputRequest>;
  LRequest: TInputRequest;
  LResponses: TInputResponses;
  LAnswer: TObject;
begin
  Result := False;
  AResponses := nil;
  LResponses := TInputResponses.Create([doOwnsValues]);
  try
    for LPair in AResult.InputRequests do
    begin
      // Nobody should be asked the next question of a call they have just cancelled
      CheckCancelled(AGeneration);

      LRequest := LPair.Value;
      if not LRequest.Resolve then
        raise EJRPCClientError.CreateFmt(SMCPClientUnknownInputRequest, [LPair.Key]);

      if LRequest.Method = MCP_INPUT_ELICITATION then
      begin
        if not Assigned(FOnElicitation) then
          Exit;
        LAnswer := FOnElicitation(LRequest.AsElicitation);
      end
      else if LRequest.Method = MCP_INPUT_SAMPLING then
      begin
        if not Assigned(FOnSampling) then
          Exit;
        LAnswer := FOnSampling(LRequest.AsSampling);
      end
      else if LRequest.Method = MCP_INPUT_ROOTS then
      begin
        if not Assigned(FOnRoots) then
          Exit;
        LAnswer := FOnRoots(LRequest.AsRoots);
      end
      else
        raise EJRPCClientError.CreateFmt(SMCPClientUnknownInputRequest, [LPair.Key]);

      if not Assigned(LAnswer) then
        raise EJRPCClientError.CreateFmt(SMCPClientInputHandlerNil, [LPair.Key]);

      if LRequest.Method = MCP_INPUT_ELICITATION then
        LResponses.AddElicitation(LPair.Key, TElicitResult(LAnswer))
      else if LRequest.Method = MCP_INPUT_SAMPLING then
        LResponses.AddSampling(LPair.Key, TCreateMessageResult(LAnswer))
      else
        LResponses.AddRoots(LPair.Key, TListRootsResult(LAnswer));
    end;

    // Handed to ExecuteMrtr, which installs them for the next round
    AResponses := LResponses;
    LResponses := nil;

    Result := True;
  finally
    LResponses.Free;
  end;
end;

function TMCPClient.Listen(const AFilter: TSubscriptionFilter; const AOnNotification: TMCPSubscriptionNotification): IMCPSubscription;
var
  LTransport: IJRPCStreamingTransport;
  LTraceable: IMCPTraceableTransport;
  LJRPC: TJRPCClient;
  LState: TMCPListenState;
  LStateRef: IMCPListenState;
  LSub: TMCPSubscription;
  LRequest: TJRPCRequest;
  LParams: TSubscriptionsListenRequestParams;
  LReturned: Boolean;
begin
  if FLegacy then
    raise EJRPCClientError.Create(SMCPListenLegacy);

  if Assigned(FConnection) then
    raise EJRPCClientError.Create(SMCPListenOverConnection);

  if not Assigned(AFilter) then
    raise EJRPCClientError.Create(SMCPListenFilterRequired);

  if Assigned(FTransportFactory) then
    LTransport := FTransportFactory()
  else if Assigned(FJRPC) then
  begin
    // The client's own transport: safe only while nothing else is called. A
    // transport without streaming support cannot hold a listen stream.
    if not Supports(FJRPC.Transport, IJRPCStreamingTransport, LTransport) then
      LTransport := nil;
  end
  else
    LTransport := nil;

  if not Assigned(LTransport) then
    raise EJRPCClientError.Create(SMCPListenNoTransport);

  if Assigned(FOnTrace) and Supports(LTransport, IMCPTraceableTransport, LTraceable) then
    LTraceable.SetTraceHandler(FOnTrace);

  LSub := nil;
  LJRPC := nil;
  LState := nil;
  LRequest := nil;
  LReturned := False;
  try
    LJRPC := TJRPCClient.Create(nil);

    LParams := TSubscriptionsListenRequestParams.Create;
    try
      AFilter.AssignTo(LParams.Notifications);
      LRequest := BuildRequest('subscriptions/listen', LParams);
    finally
      LParams.Free;
    end;

    LJRPC.Transport := LTransport;
    LJRPC.NeonConfig := MCPNeonConfig;

    // From here the state owns LJRPC, and goes when its last reference does
    LState := TMCPListenState.Create(LJRPC, AOnNotification);
    LStateRef := LState;

    LSub := TMCPSubscription.Create(LState);

    // The frame proc holds the state, not the subscription: the stream keeps
    // its frame proc until the stream thread is done, so the state and the
    // client it runs on outlive the thread whenever the subscription goes.
    LSub.Attach(LJRPC.ExecuteStream(LRequest,
      function(const AJSON: string): Boolean
      begin
        Result := LStateRef.HandleFrame(AJSON);
      end));

    if not LSub.WaitForAck(FListenTimeout) then
    begin
      LSub.Close;
      raise EJRPCClientError.Create(SMCPListenAckTimeout);
    end;

    Result := LSub;
    LReturned := True;
  finally
    LRequest.Free;

    if LReturned then
      // The caller owns LSub; the state goes with the last of LSub and the
      // stream.
    else if Assigned(LSub) then
      // Never handed out, so nothing holds a reference to it
      LSub.Free
    else if not Assigned(LState) then
      LJRPC.Free;
  end;
end;

function TMCPClient.ParseCallToolResult(AValue: TJSONObject): TCallToolResult;
var
  LContent, LMeta, LStructured, LIsError, LItem: TJSONValue;
begin
  Result := TCallToolResult.Create;
  try
    LMeta := AValue.GetValue('_meta');
    if LMeta is TJSONObject then
      TNeon.JSONToObject(Result.ResultMeta, TJSONObject(LMeta), MCPNeonConfig);

    LContent := AValue.GetValue('content');
    if LContent is TJSONArray then
      for LItem in TJSONArray(LContent) do
        if LItem is TJSONObject then
          Result.Content.Add(ParseContent(TJSONObject(LItem)));

    LStructured := AValue.GetValue('structuredContent');
    if Assigned(LStructured) then
      Result.StructuredContent := LStructured.Clone as TJSONValue;

    LIsError := AValue.GetValue('isError');
    if LIsError is TJSONBool then
      Result.IsError := TJSONBool(LIsError).AsBoolean;
  except
    Result.Free;
    raise;
  end;
end;

class function TMCPClient.ParseContent(AValue: TJSONObject): TToolContent;
var
  LClass: TToolContentClass;
begin
  // The discriminator TCallToolResult.Content decodes with; the client is
  // stricter than the factory and refuses a type it does not know
  LClass := TToolContentFactory.ClassFor(AValue);
  if not Assigned(LClass) then
    raise EJRPCClientError.CreateFmt(SMCPClientUnknownContent, [AValue.GetValue<string>('type', '')]);

  Result := LClass.Create;
  try
    // The concrete class is known now, so Neon binds its own fields instead
    // of dropping the members of a base TToolContent.
    TNeon.JSONToObject(Result, AValue, MCPNeonConfig);
  except
    Result.Free;
    raise;
  end;
end;

class function TMCPClient.IsInputRequired(AValue: TJSONObject): Boolean;
var
  LType: TJSONValue;
begin
  LType := AValue.GetValue('resultType');
  Result := Assigned(LType) and (LType.Value = 'input_required');
end;

{ EMCPHTTPStatusError }

constructor EMCPHTTPStatusError.Create(AStatusCode: Integer; const AMessage: string);
begin
  inherited Create(AMessage);
  FStatusCode := AStatusCode;
end;

{ TMCPAuthChallenge }

class function TMCPAuthChallenge.Parse(const AHeader: string): TMCPAuthChallenge;
const
  // RFC 9110: token characters, and the ones token68 has besides
  TOKEN_CHARS = ['A'..'Z', 'a'..'z', '0'..'9', '!', '#', '$', '%', '&', '''', '*', '+', '-', '.', '^', '_', '`', '|', '~'];
  TOKEN68_CHARS = ['A'..'Z', 'a'..'z', '0'..'9', '-', '.', '_', '~', '+', '/'];
var
  LPos: Integer;
  LName, LValue: string;
  LInBearer: Boolean;

  function Peek: Char;
  begin
    if LPos < AHeader.Length then
      Result := AHeader.Chars[LPos]
    else
      Result := #0;
  end;

  procedure SkipBlanks;
  begin
    while CharInSet(Peek, [' ', #9]) do
      Inc(LPos);
  end;

  function ReadToken: string;
  var
    LStart: Integer;
  begin
    LStart := LPos;
    while CharInSet(Peek, TOKEN_CHARS) do
      Inc(LPos);
    Result := AHeader.Substring(LStart, LPos - LStart);
  end;

  function ReadValue: string;
  begin
    if Peek <> '"' then
      Exit(ReadToken);

    Result := '';
    Inc(LPos);
    while LPos < AHeader.Length do
    begin
      if Peek = '"' then
      begin
        Inc(LPos);
        Break;
      end;
      // A backslash quotes the character after it
      if (Peek = '\') and (LPos + 1 < AHeader.Length) then
        Inc(LPos);
      Result := Result + Peek;
      Inc(LPos);
    end;
  end;

  // "Negotiate YII...==": the credentials some schemes have instead of parameters. The "=" that end it would be read
  // as the one of a parameter.
  procedure SkipToken68;
  var
    LStart: Integer;
  begin
    LStart := LPos;
    while CharInSet(Peek, TOKEN68_CHARS) do
      Inc(LPos);
    if LPos = LStart then
      Exit;
    while Peek = '=' do
      Inc(LPos);
    SkipBlanks;
    if not CharInSet(Peek, [',', #0]) then
      LPos := LStart;
  end;

  procedure Assign(var AField: string);
  begin
    // A parameter given twice is an error of the server's; the first one stands
    if AField = '' then
      AField := LValue;
  end;

begin
  Result := Default(TMCPAuthChallenge);
  LPos := 0;
  LInBearer := False;

  while LPos < AHeader.Length do
  begin
    if not CharInSet(Peek, TOKEN_CHARS) then
    begin
      if Peek = '"' then
        // A string that belongs to nothing: skipped whole, or its text would be read as parameters
        ReadValue
      else
        Inc(LPos);
      Continue;
    end;

    LName := ReadToken;
    SkipBlanks;

    if Peek <> '=' then
    begin
      // No "=" after it: the name of a scheme, and what follows is its own
      if LInBearer then
        Exit;
      LInBearer := SameText(LName, 'Bearer');
      Result.HasBearer := LInBearer;
      SkipToken68;
      Continue;
    end;

    Inc(LPos);
    SkipBlanks;
    LValue := ReadValue;
    if not LInBearer then
      Continue;

    if SameText(LName, 'realm') then
      Assign(Result.Realm)
    else if SameText(LName, 'resource_metadata') then
      Assign(Result.ResourceMetadata)
    else if SameText(LName, 'scope') then
      Assign(Result.Scope)
    else if SameText(LName, 'error') then
      Assign(Result.Error)
    else if SameText(LName, 'error_description') then
      Assign(Result.ErrorDescription);
  end;
end;

function TMCPAuthChallenge.Scopes: TArray<string>;
begin
  Result := Scope.Split([' '], TStringSplitOptions.ExcludeEmpty);
end;

function TMCPAuthChallenge.IsInsufficientScope: Boolean;
begin
  Result := Error = 'insufficient_scope';
end;

{ EMCPClientInputRequiredError }

constructor EMCPClientInputRequiredError.Create(APayload: TJSONObject);
begin
  inherited Create(SMCPClientInputRequired);
  FPayload := APayload;
end;

destructor EMCPClientInputRequiredError.Destroy;
begin
  FPayload.Free;
  inherited;
end;

{ TMCPClientErrors }

class function TMCPClientErrors.TryUnsupportedVersion(E: EJRPCRemoteError; out AData: TMCPUnsupportedVersionErrorData): Boolean;
begin
  AData := nil;
  Result := False;

  if (E.Code <> MCP_UNSUPPORTED_PROTOCOL_VERSION) or
    (not (E.ErrorData is TJSONObject)) then
    Exit;

  try
    AData := TNeon.JSONToObject<TMCPUnsupportedVersionErrorData>(
      E.ErrorData as TJSONObject, MCPNeonConfig);
  except
    AData := nil;
  end;

  Result := Assigned(AData);
end;

class function TMCPClientErrors.TryRequiredCapabilities(E: EJRPCRemoteError; out ACapabilities: TMCPClientCapabilities): Boolean;
var
  LValue: TJSONValue;
begin
  ACapabilities := [];
  Result := False;

  if (E.Code <> MCP_MISSING_REQUIRED_CLIENT_CAPABILITY) or
    (not (E.ErrorData is TJSONObject)) then
    Exit;

  LValue := TJSONObject(E.ErrorData).GetValue('requiredCapabilities');
  if LValue is TJSONObject then
  begin
    ACapabilities := MCPClientCapabilitiesFromJSON(TJSONObject(LValue));
    Result := True;
  end;
end;

{ TMCPListenState }

constructor TMCPListenState.Create(AClient: TJRPCClient; const AOnNotification: TMCPSubscriptionNotification);
begin
  inherited Create;
  FClient := AClient;
  FOnNotification := AOnNotification;
  FWake := TEvent.Create(nil, True, False, '');

  // Wired here, not in Listen: OnError is an anonymous method type, and a
  // method assigned to it inside Listen is wrapped in Listen's closure frame -
  // the frame that holds the state, which would then hold itself through its
  // own client.
  FClient.OnError := HandleError;
end;

destructor TMCPListenState.Destroy;
begin
  // Reached only once the stream has released its frame proc, i.e. after its
  // thread has finished: nothing can be using the client any more.
  FClient.Free;
  FWake.Free;
  inherited;
end;

procedure TMCPListenState.Fail(const AMessage: string);
begin
  if FErrorMessage = '' then
    FErrorMessage := AMessage;
  FCompleted := True;
  FWake.SetEvent;
end;

procedure TMCPListenState.HandleError(E: Exception);
begin
  Fail(E.Message);
end;

function TMCPListenState.HandleFrame(const AJSON: string): Boolean;
var
  LDocument: TJSONValue;
  LMessages: TJRPCMessages;
  LMessage: TJRPCMessage;
  LNotification: TJRPCNotification;
begin
  Result := FClosed = 0;
  if not Result then
    Exit;

  LDocument := TJSONObject.ParseJSONValue(AJSON);
  if not Assigned(LDocument) then
  begin
    Fail(SMCPListenInvalidFrame);
    Exit(False);
  end;

  try
    LMessages := TJRPCMessages.CreateFromJson(LDocument);
    try
      if LMessages.Count <> 1 then
      begin
        Fail(SMCPListenInvalidFrame);
        Exit(False);
      end;

      LMessage := LMessages.List[0];

      if LMessage is TJRPCNotification then
      begin
        LNotification := LMessage as TJRPCNotification;

        if LNotification.Method = MCP_NOTIFY_SUBSCRIPTIONS_ACKNOWLEDGED then
        begin
          FAcknowledged := True;
          FWake.SetEvent;
        end
        else if Assigned(FOnNotification) then
          FOnNotification(LNotification);
      end
      else if LMessage is TJRPCResponse then
      begin
        // The server closed the stream gracefully: the listen result.
        FCompleted := True;
        FWake.SetEvent;
        Result := False;
      end
      else if LMessage is TJRPCError then
      begin
        Fail(Format(SMCPListenRefused,
          [(LMessage as TJRPCError).Error.Message.Value]));
        Result := False;
      end
      else
      begin
        Fail(SMCPListenInvalidFrame);
        Result := False;
      end;
    finally
      LMessages.Free;
    end;
  finally
    LDocument.Free;
  end;

  if FClosed <> 0 then
    Result := False;
end;


{ TMCPSubscription }

constructor TMCPSubscription.Create(AState: TMCPListenState);
begin
  inherited Create;
  FState := AState;
  FStateRef := AState;
end;

destructor TMCPSubscription.Destroy;
begin
  // The contract is Close and Wait before releasing. A caller that drops the
  // interface still gets a clean shutdown: Close cancels the read, so the
  // wait is short. The wait is a courtesy, not what keeps this safe: the
  // client the stream runs on belongs to the state, which outlives the
  // stream thread however long it takes to end.
  if Assigned(FStream) then
  begin
    Close;
    if not FStream.Completed then
      FStream.Wait(5000);
  end;

  FStream := nil;
  FStateRef := nil;
  inherited;
end;

procedure TMCPSubscription.Attach(const AStream: IJRPCStream);
begin
  FStream := AStream;
end;

function TMCPSubscription.WaitForAck(ATimeout: Cardinal): Boolean;
const
  // How often the wait looks at the stream: the end of a stream that carried
  // no frame raises no event of its own.
  POLL_MS = 50;
var
  LStart, LElapsed: UInt64;
  LSlice: Cardinal;
begin
  LStart := TThread.GetTickCount64;

  while True do
  begin
    LSlice := POLL_MS;
    if ATimeout <> 0 then
    begin
      LElapsed := TThread.GetTickCount64 - LStart;
      if LElapsed >= ATimeout then
        Exit(False);
      if ATimeout - LElapsed < LSlice then
        LSlice := ATimeout - LElapsed;
    end;

    // A frame (the ack, a refusal), a transport error or Close
    if FState.FWake.WaitFor(LSlice) = wrSignaled then
      Break;

    // An empty 2xx, a 202 or a body that is not SSE ends the stream without
    // a single frame: nothing will ever wake the wait, so it is over now.
    if Assigned(FStream) and FStream.Completed then
    begin
      // Frames are handled before the stream completes: an ack that came
      // with the end has already set the event.
      if FState.FWake.WaitFor(0) <> wrSignaled then
        FState.Fail(SMCPListenEndedBeforeAck);
      Break;
    end;
  end;

  if FState.FErrorMessage <> '' then
    raise EJRPCClientError.Create(FState.FErrorMessage);

  Result := FState.FAcknowledged;
end;

procedure TMCPSubscription.Close;
begin
  if TInterlocked.Exchange(FState.FClosed, 1) = 0 then
  begin
    if Assigned(FStream) then
      FStream.Close;
    FState.FWake.SetEvent;
  end;
end;

function TMCPSubscription.Completed: Boolean;
begin
  if FState.FCompleted then
    Exit(True);

  if Assigned(FStream) and FStream.Completed then
  begin
    FState.FCompleted := True;
    Exit(True);
  end;

  Result := False;
end;

function TMCPSubscription.Wait(ATimeout: Cardinal): Boolean;
var
  LStart: UInt64;
begin
  LStart := TThread.GetTickCount64;

  while not Completed do
  begin
    if (ATimeout <> 0) and
      (TThread.GetTickCount64 - LStart >= UInt64(ATimeout)) then
      Exit(False);
    Sleep(20);
  end;

  Result := True;
end;

function TMCPSubscription.Wait: Boolean;
begin
  Result := Wait(0);
end;

function TMCPSubscription.Acknowledged: Boolean;
begin
  Result := FState.FAcknowledged;
end;

end.
