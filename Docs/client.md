# The MCP Client

MCPConnect is mostly about *serving* MCP, but it also ships a client: a Delphi application can connect to any MCP server that speaks the 2026-07-28 revision — or, through the legacy mode, one of the 2025 revisions — over Streamable HTTP or stdio, list and call its tools, read its resources, get its prompts, answer the questions a server asks back (MRTR), and listen for change notifications.

Everything lives in eight units under `Source/`:

| Unit | What it holds |
|---|---|
| `MCPConnect.Client` | `TMCPClient`, the handler types, `IMCPSubscription`, `EMCPClientInputRequiredError`, `EMCPHTTPStatusError`, `TMCPClientErrors`, `IMCPLegacyTransport` |
| `MCPConnect.Client.Transport.HTTP` | `TMCPHTTPTransport`: Streamable HTTP (POST + SSE), bearer token, custom headers, `Mcp-Param-*` headers |
| `MCPConnect.Client.Transport.Stdio` | `TMCPStdioTransport`: launches a server process and speaks to it over stdin/stdout (Windows) |
| `MCPConnect.Client.Auth` | `TMCPOAuthAuthorizer`: the OAuth login; `EMCPAuthorizationError`, `IMCPLoginAgent` |
| `MCPConnect.Client.Auth.Loopback` | `TMCPLoopbackLogin`: the login page in the system browser, the answer on loopback |
| `MCPConnect.Client.Auth.Store` | `TMCPProtectedFileStore`: the logins in an encrypted file (Windows) |
| `MCPConnect.Client.UriTemplate` | `TMCPUriTemplate`: from a resource template to a URI |
| `MCPConnect.Client.ResultCheck` | `TMCPResultCheck`: a tool result against the `outputSchema` |

The JSON-RPC half — the envelope, the streaming dispatch, the multiplexed connection — comes from `JRPC.Client` and `JRPC.Connection` in `Libs/JRPC/Source`.

The reference program is `Demo/MCPClient` (`MCPClient.dpr`), a console client that walks every feature described here against the demo servers.

::: warning Provisional
This feature is under development on the `feature/mcp-2026-07-28` branch. Names and signatures may still change before release.
:::

## Feature Overview

| Feature | MCP method | API |
|---|---|---|
| Discovery and version negotiation | `server/discover` | `Connect`, `ServerInfo`, `Capabilities`, `Instructions`, `ProtocolVersion` |
| Pre-2026 servers | `initialize`, `notifications/initialized` | `Protocol`, `IsLegacy`, `ProbeTimeout` |
| List tools (all pages) | `tools/list` | `ListTools` |
| Call a tool, typed result | `tools/call` | `CallTool` |
| Check a result against the `outputSchema` | — | `TMCPResultCheck` |
| List resources / templates (all pages) | `resources/list`, `resources/templates/list` | `ListResources`, `ListResourceTemplates` |
| Read a resource, typed contents | `resources/read` | `ReadResource` |
| Expand a resource template | — | `TMCPUriTemplate` |
| List prompts (all pages) | `prompts/list` | `ListPrompts` |
| Get a prompt, typed messages | `prompts/get` | `GetPrompt` |
| Argument completion | `completion/complete` | `Complete` |
| Answer server questions (MRTR) | `elicitation/create`, `sampling/createMessage`, `roots/list` | `OnElicitation`, `OnSampling`, `OnRoots` |
| Progress and log notifications | `notifications/progress`, `notifications/message` | `CallTool` with a `TMCPCallListener`, `OnNotification` |
| Change notifications | `subscriptions/listen` | `Listen`, `IMCPSubscription` (HTTP only) |
| Cancellation on timeout | `notifications/cancelled` | `CallTimeout` (stdio) |
| Cancel calls in progress | stream close / `notifications/cancelled` | `Cancel` (any thread) |
| Header mirroring | `x-mcp-header` → `Mcp-Param-*` | automatic over HTTP |
| Trace the traffic | — | `OnTrace` |
| Any other method | — | `Call`, `ExecuteAs<T>` |

## Setup

The client units are part of `MCPConnect.dpk`; they can also be compiled from source, as the demo does. The search path needs `Source/`, `Libs/JRPC/Source/` and `Libs/Neon/Source/`.

```pascal
uses
  System.JSON,
  JRPC.Core, JRPC.Client, JRPC.Connection,
  MCPConnect.Client,
  MCPConnect.Client.Transport.HTTP,    // for HTTP
  MCPConnect.Client.Transport.Stdio,   // for stdio
  MCPConnect.MCP.Types.Base,
  MCPConnect.MCP.Types.Tool,
  MCPConnect.MCP.Types.Tools,
  MCPConnect.MCP.Types.Resources,
  MCPConnect.MCP.Types.Prompts,
  MCPConnect.MCP.Types.Mrtr,
  MCPConnect.MCP.Types.Subscriptions;
```

## Connecting

A client is a transport plus a `TMCPClient`. `Connect` must be called first: it sends `server/discover` (or, for a pre-2026 server, `initialize` — see [Pre-2026 Servers](#pre-2026-servers-legacy-mode)) and records what the server said about itself.

### Over HTTP

```pascal
var
  LTransport: IJRPCStreamingTransport;
  LClient: TMCPClient;
begin
  // URL, optional bearer token, timeout in ms (default 30000; 0 = none)
  LTransport := TMCPHTTPTransport.Create('http://localhost:8080/mcp', 'my-token');
  LClient := TMCPClient.Create(LTransport);
  try
    LClient.Connect;
    Writeln(LClient.ServerInfo.Name, ' ', LClient.ServerInfo.Version);
    Writeln('Protocol: ', LClient.ProtocolVersion);
    // ...
  finally
    LClient.Free;
  end;
end;
```

`TMCPHTTPTransport` posts one request per call, with the Streamable HTTP headers (`MCP-Protocol-Version`, `Mcp-Method`, `Mcp-Name` for `tools/call`, `resources/read` and `prompts/get`) and `Authorization: Bearer <token>` when a token is given. The answer is read as it arrives: an SSE body is dispatched event by event, so progress and log notifications reach the client while the call is still running; a plain JSON body is one frame at the end. `URL`, `Token` and `Timeout` are properties and can be changed later.

Extra headers a server or a gateway in front of it asks for (an API key, a tenant, a tracing id) go in `Headers`, one `Name=Value` line each, and are sent on every request, notifications and legacy session requests included:

```pascal
LTransport.Headers.Add('X-Api-Key=abc123');
LTransport.Headers.Add('X-Tenant=acme');
```

A header the transport sets itself (`Content-Type`, `Accept`, `MCP-Protocol-Version`, `Mcp-Method`, `Mcp-Name`, `Mcp-Param-*`, `Mcp-Session-Id`, the framing ones) cannot be replaced, a name must be a valid HTTP token, and a value must hold no line break: any of those raises `EJRPCClientError` before the request goes out. `Authorization` is allowed when `Token` is empty and there is no `Authorizer`, for a scheme other than Bearer (`Authorization=Basic ...`). A listen transport built by `TransportFactory` needs its own `Headers`.

An error status (300 or more) is never streamed: if its body is a JSON-RPC error (a `-32020` header mismatch, a `-32022` version refusal) it is raised as that error, otherwise as an HTTP status error.

A redirect is never followed, not even within the same server: `THTTPClient` would send the token, the custom headers and the body again to whatever host the answer names. It raises `EMCPHTTPStatusError` with the target in the message; when the target is right, use it as the `URL`.

#### Tokens that change

A token that expires, or that the application only obtains when the server asks for it, comes from an authorizer instead of `Token`:

```pascal
type
  TMyAuthorizer = class(TInterfacedObject, IMCPAuthorizer)
  public
    // Before every request: the token to send, '' for none. Never asks the user.
    function AccessToken(const AResourceURL: string; const ACancelled: TMCPCancelCheck): string;
    // The server refused: get another token and return True to send the request again
    function HandleChallenge(const AChallenge: TMCPAuthChallenge; const ACancelled: TMCPCancelCheck): Boolean;
  end;

LTransport.Authorizer := LAuthorizer;    // an IMCPAuthorizer variable: it is reference counted
```

- `HandleChallenge` is called for a `401`, and for a `403` whose challenge says `insufficient_scope`. `TMCPAuthChallenge` has what the server sent in `WWW-Authenticate` (`Scope`, `ResourceMetadata`, `Error`...) and the token that was refused. Any other `403` is raised at once.
- The request is sent again up to three times (`MCP_HTTP_MAX_CHALLENGES`); then, or when `HandleChallenge` returns `False`, the refusal is raised as usual. The server refuses before it runs anything, so a tool never runs twice.
- `Interactive` is `False` for notifications: renew the token if that needs nobody, but do not open a login window.
- `HandleChallenge` may take as long as a person needs. Check `ACancelled` while waiting: it turns `True` when `TMCPClient.Cancel` stops the call.
- One authorizer can serve several transports, from several threads. Give the one of the client to those `TransportFactory` creates.
- `Token` and `Authorizer` together raise `EJRPCClientError`.

#### Signing in with OAuth

`TMCPOAuthAuthorizer` is an authorizer that signs the user in when the server asks for it: it finds the authorization server, opens the login page in the browser, and gets the token.

```pascal
uses
  MCPConnect.Client.Auth, MCPConnect.Client.Auth.Loopback;

var
  LAuth: TMCPOAuthAuthorizer;
  LAuthorizer: IMCPAuthorizer;
begin
  LAuth := TMCPOAuthAuthorizer.Create(TMCPLoopbackLogin.Create);
  LAuthorizer := LAuth;    // the interface owns it
  // The client id the application was registered with at that authorization server, if it was
  LAuth.AddClient('https://auth.example.com', 'my-client-id');

  LTransport := TMCPHTTPTransport.Create('https://mcp.example.com/mcp');
  LTransport.Authorizer := LAuthorizer;
```

- **The client id** comes from the first of these that applies:
  1. `AddClient`, for an application registered by hand as a public (native) client. The id is used with that authorization server only.
  2. `ClientMetadataURL`, the `https` address of a [Client ID Metadata Document](#client-id-metadata-document) the application publishes, when the authorization server supports it.
  3. Dynamic registration, when the authorization server has it: the client registers itself as `ClientName`. Without a `Store` each run makes a new registration.
- **The redirect URI** is `http://127.0.0.1/callback` with a port. `TMCPLoopbackLogin` takes any free port; set its `Port` for an authorization server that compares the port, and `Host` for one that wants `localhost`.
- **Call from a worker thread** in an application with a UI: the call that is refused waits until the user has signed in, up to `LoginTimeout` (3 minutes). `TMCPClient.Cancel` ends the wait.
- **Connect before `Listen`**, with the same authorizer: `ListenTimeout` is too short for a person to sign in.
- **Failures** raise `EMCPAuthorizationError`. `Stage` says where (`Discovery`, `Registration`, `Login`, `Token`), and `OAuthError` has the code of the authorization server, such as `access_denied`.
- **What is refused**: an authorization server without PKCE (`S256`), as the specification demands; any URL that is not `https`, except between services on loopback; metadata that speaks for another resource or issuer; an answer whose `state` or `iss` does not match.
- **`OnOpenBrowser`** opens the page some other way. On platforms other than Windows it is required.
- **Renewal** needs nobody, as long as the authorization server gives refresh tokens: the token is renewed shortly before it expires, and when the server refuses it. The user signs in again only when the refresh token is no longer accepted. When the authorization server cannot be reached, the call raises `EMCPAuthorizationError` and the next one tries again.
- **More scopes**: when the server answers `insufficient_scope`, the user is asked for the scopes it names, on top of those asked for before. If they do not grant them, the call raises and the token they had goes on being used. If the server still wants a scope the user has already signed in for, the call raises without opening the browser; `Logout` starts over.
- **`Interactive := False`** renews tokens but never opens the browser, for a service or when nobody is at the screen: the call raises `EMCPHTTPStatusError` with the server's 401 or 403.
- **`LoginInterval`** (60 seconds): a token refused that soon after a login raises instead of opening the browser again, because the configuration is wrong - usually the audience or the issuer.
- **`Logout`** forgets the token of a server, in the `Store` too.
- **`OnTrace`** reports the requests to the authorization server as [`TMCPClient.OnTrace`](#tracing-the-traffic) does the others, and takes the same handler. Tokens, codes and secrets are masked.

##### Keeping the login

Tokens and registrations are in memory, so the user signs in at each run. A store keeps them:

```pascal
uses
  MCPConnect.Client.Auth.Store;

LAuth.Store := TMCPProtectedFileStore.Create(TPath.Combine(TPath.GetHomePath, 'MyApp\logins.dat'));
```

- **The file is encrypted** with the Windows account of the user (DPAPI). Another user, or another computer, cannot read it; another program of the same user can.
- **Several processes** can share the file: one that finds its refresh token spent takes the token the other got.
- **A store that fails** does not stop the login, which goes on in memory; `OnTrace` gets a `Failed` event. `Logout` is the exception: it raises, since the login would still be there.
- **On other platforms**, or to keep the logins elsewhere, implement `IMCPTokenStore`: `Load`, `Save` and `Delete` of a string under a key. The strings are secrets. Never write them in clear.

##### Client ID Metadata Document

A JSON file on a web site of yours, that any authorization server can read. Its address is the client id:

```json
{
  "client_id": "https://example.com/mcp/client.json",
  "client_name": "My Application",
  "redirect_uris": ["http://127.0.0.1/callback"],
  "grant_types": ["authorization_code", "refresh_token"],
  "response_types": ["code"],
  "token_endpoint_auth_method": "none"
}
```

`client_id` has to be the address of the file, to the letter. An authorization server that compares the port of the redirect URI needs a fixed one: `http://127.0.0.1:8765/callback` here, and `Port := 8765` in `TMCPLoopbackLogin`.

### Over stdio

```pascal
var
  LTransport: IJRPCMessageTransport;
  LClient: TMCPClient;
begin
  // The command line goes to CreateProcess as is: quote paths with spaces
  LTransport := TMCPStdioTransport.Create('"C:\Servers\MCPServerStdio.exe"');
  LClient := TMCPClient.Create(LTransport);
  try
    LClient.CallTimeout := 60000;   // ms; 0 (default) waits forever
    LClient.Connect;
    // ...
  finally
    LClient.Free;
  end;
end;
```

`TMCPStdioTransport` starts the server as a child process, one UTF-8 JSON message per line. An optional second argument sets the child's working directory.

Most servers are configured as a command, a list of arguments and some environment variables, the shape of every MCP client config. The second constructor takes exactly that:

```pascal
var
  LEnv: TStringList;
begin
  LEnv := TStringList.Create;
  try
    LEnv.Add('GITHUB_PERSONAL_ACCESS_TOKEN=ghp_...');   // NAME=value sets, a bare NAME removes
    LTransport := TMCPStdioTransport.Create('npx',
      ['-y', '@modelcontextprotocol/server-github'], LEnv, 'C:\Work');
  finally
    LEnv.Free;   // copied into the child's environment block
  end;
end;
```

- **Arguments** are quoted for you, one argument each, whatever spaces, quotes or backslashes they hold (`TMCPStdioTransport.QuoteArgument`, the C runtime rules).
- **The environment** is this process's own with `AEnv` laid over it; names are case-insensitive, as on Windows. Without `AEnv` the child inherits everything as it is. The values never appear on the command line.
- **Batch launchers** — `npx`, `uvx`, any `.cmd` or `.bat`, or a name with no extension that resolves to no `.exe` but to one of those — run through `cmd /d /s /c`, since `CreateProcess` cannot start them. Their arguments are quoted for `cmd` (`QuoteBatchArgument`): `%` is never expanded, and `& | < > ( ) ^` stay literal. Two things are refused with `EArgumentException` rather than passed on wrong: a line break, and a backslash right before a double quote, which C runtimes read back differently once it has gone through `cmd`.
- The name is resolved with this process's `PATH`, not the one `AEnv` may give the child. `BuildCommandLine` shows the command line that will run.

Details worth knowing:

- The child runs in a **job object** of its own, so whatever it starts (the real server behind `cmd /c` or `npx`) goes with it. Closing the transport closes the child's stdin, waits `CloseTimeout` ms (default 5000) for it to exit, then terminates the whole tree. The job is kill-on-close, so the tree dies even if your process crashes.
- The child's **stderr is drained** — stdout is the protocol channel, and a full stderr pipe would block the child. Its last 4 KB are kept: when the server ends on its own, `TMCPClient` adds them to the error of the call that failed (`TMCPStdioTransport.FailureOutput`), so a server that could not start says why.
- `ProcessId` returns the child's PID.
- The client owns a `TJRPCConnection` whose reader thread multiplexes replies, notifications and peer requests.

### What Connect does

With `Protocol = Modern`, or with the default `Auto` against a 2026 server:

- Sends `server/discover` with the latest protocol version the client knows.
- If the server answers `-32022 UnsupportedProtocolVersion`, picks the first version both sides support and asks again; if there is none, the server's error is raised unchanged.
- Fills `ProtocolVersion`, `ServerInfo` (name, version, description), `Capabilities` (`TServerCapabilities`) and `Instructions`.

From then on every request carries the `_meta` the 2026-07-28 revision requires: protocol version, `clientInfo` (`MCPConnect` / `1.0`, see `MCP_CLIENT_NAME` / `MCP_CLIENT_VERSION`) and the client capabilities — which are derived from the handlers you assign (see [MRTR](#answering-the-server-mrtr)).

Calling `Connect` again starts over (a legacy session in progress is ended first).

### Pre-2026 servers (legacy mode)

Most MCP servers in the wild still speak a 2025 revision: they expect an `initialize` handshake, and over HTTP a session. The client speaks that too. `Protocol` chooses:

| `Protocol` | What `Connect` does |
|---|---|
| `Auto` (default) | `server/discover` first; the handshake when the server does not understand it |
| `Modern` | `server/discover` only |
| `Legacy` | the handshake only |

`Auto` falls back to the handshake when `server/discover` is answered with a JSON-RPC error other than `-32022`, with HTTP `400`, `404` or `405` and no JSON-RPC body (`EMCPHTTPStatusError`), or — over stdio — not at all within `ProbeTimeout` ms (default 10000), since some older servers ignore a request that comes before `initialize`. A `401`, `403`, a `5xx` or a connection failure, a stdio server that ended included, is raised as is. When the server does not know `initialize` either, the `server/discover` error is the one raised.

The handshake sends `initialize` asking for `2025-11-25`, accepts `2025-11-25`, `2025-06-18` or `2025-03-26` in the answer (`MCP_LEGACY_CLIENT_VERSIONS`; anything else raises), fills `ProtocolVersion`, `ServerInfo`, `Capabilities` and `Instructions` from the result, then sends `notifications/initialized`. `IsLegacy` is then `True`, and:

- **Requests carry no 2026 `_meta`**: the `io.modelcontextprotocol/*` keys are stripped, a progress token stays.
- **Over HTTP, the session**: the `Mcp-Session-Id` the server assigned and the negotiated `MCP-Protocol-Version` go on every request; `Mcp-Method`, `Mcp-Name` and `Mcp-Param-*` are not sent. Freeing the client (or calling `Connect` again) ends the session with an HTTP `DELETE`, best effort. A server that drops the session answers `404`: call `Connect` again.
- **The server asks with requests of its own.** Elicitation, sampling and roots arrive as JSON-RPC requests (`elicitation/create`, `sampling/createMessage`, `roots/list`) instead of `input_required` results; the same `OnElicitation`, `OnSampling` and `OnRoots` handlers answer them, `ping` is answered automatically, and a request with no handler is refused with `-32601`. Over HTTP the request comes on the answer stream of the running call and the client answers it with a POST of its own; over stdio it is answered on the reader thread.
- **Capabilities are declared once, at `initialize`**: assign the handlers *before* `Connect`.
- **No `subscriptions/listen`**: `Listen` raises. Over stdio a legacy server's change notifications reach `OnNotification` as they come.

```pascal
LClient := TMCPClient.Create(TMCPStdioTransport.Create('npx -y @modelcontextprotocol/server-everything'));
LClient.OnElicitation := AskTheUser;   // before Connect
LClient.Connect;                       // Auto: falls back to initialize
if LClient.IsLegacy then
  Writeln('Speaking ', LClient.ProtocolVersion, ' to ', LClient.ServerInfo.Name);
```

Not covered: `logging/setLevel`, `resources/subscribe`, the standalone `GET` stream for server notifications over HTTP, and the 2024-11-05 HTTP+SSE transport.

## Tools

### Listing

```pascal
var
  LTools: TMCPTools;
  LTool: TMCPTool;
begin
  LTools := LClient.ListTools;   // caller owns the list and the tools
  try
    for LTool in LTools do
      if LTool.Description.HasValue then
        Writeln(LTool.Name, ' - ', LTool.Description.Value)
      else
        Writeln(LTool.Name);
  finally
    LTools.Free;
  end;
end;
```

Every `List*` method returns the **whole** list: it follows `nextCursor` page after page. Two guards stop a misbehaving server from looping forever: a cursor seen twice raises, and so does paging past `MCP_CLIENT_MAX_PAGES` (1000) pages. `TMCPTool` exposes `Name`, `Description`, `InputSchema`, `OutputSchema`, `Annotations` and the rest of the tool definition.

### Calling

```pascal
var
  LArgs: TJSONObject;
  LResult: TCallToolResult;
  LContent: TToolContent;
begin
  LArgs := TJSONObject.ParseJSONValue('{"title":"Buy milk"}') as TJSONObject;
  try
    LResult := LClient.CallTool('add_task', LArgs);   // arguments are cloned: LArgs stays yours
    try
      if LResult.IsError.HasValue and LResult.IsError.Value then
        Writeln('The tool reported a failure');

      for LContent in LResult.Content do
        if LContent is TTextContent then
          Writeln(TTextContent(LContent).Text)
        else if LContent is TImageContent then
          Writeln('image, ', TImageContent(LContent).MimeType)
        else if LContent is TAudioContent then
          Writeln('audio')
        else if LContent is TResourceLink then
          Writeln('link: ', TResourceLink(LContent).Uri);

      if Assigned(LResult.StructuredContent) then
        Writeln('structured: ', LResult.StructuredContent.ToJSON);
    finally
      LResult.Free;
    end;
  finally
    LArgs.Free;
  end;
end;
```

The result is **typed**: each content item is created as its concrete class (`TTextContent`, `TImageContent`, `TAudioContent`, `TResourceLink`, `TEmbeddedResourceText`, `TEmbeddedResourceBlob`), so `is`/casts work. A content type the client does not know raises rather than being dropped. `StructuredContent` is any JSON value (an object, an array, a scalar), owned by the result.

A tool failure (`isError: true`) is **part of the result**, not an exception. Exceptions are reserved for protocol errors: an unknown tool, invalid params, a transport failure (`EJRPCRemoteError`, `EJRPCClientError`).

Pass `nil` (or omit the argument) for a tool that takes no arguments.

### Calling with full control

The overload that takes `TCallToolRequestParams` is how a progress token or a log level is attached to a call:

```pascal
var
  LParams: TCallToolRequestParams;
  LResult: TCallToolResult;
begin
  LParams := TCallToolRequestParams.Create;
  try
    LParams.Name := 'import_tasks';
    LParams.Arguments.AddPair('file', 'tasks.csv');
    LParams.RequestMeta.SetProgressToken('import-1');          // ask for notifications/progress
    LParams.RequestMeta.LogLevel := TMCPLogLevel.Info;          // ask for notifications/message

    LResult := LClient.CallTool(LParams);    // LParams stays yours
    try
      // ...
    finally
      LResult.Free;
    end;
  finally
    LParams.Free;
  end;
end;
```

During an MRTR round trip the client writes the answers and `requestState` into these params; it puts them back as you left them when the call ends, however it ends, so the same object can be reused.

### Checking the result against the `outputSchema`

The specification says a client should validate `structuredContent` against the tool's `outputSchema`. The client does not do it by itself: `TMCPResultCheck` (`MCPConnect.Client.ResultCheck`) does, when you ask.

```pascal
LCheck := TMCPResultCheck.Run(LTool, LResult);     // or the outputSchema in place of the tool
case LCheck.State of
  TMCPResultCheckState.Differs:
    for LError in LCheck.Errors do
      Writeln(LError.Path, ': ', LError.Message, ' [', LError.Keyword, ']');   // /quantity: ... [type]
  TMCPResultCheckState.NotChecked:
    Writeln('Not checked: ', LCheck.Reason);
end;
```

| State | Meaning |
|---|---|
| `None` | nothing to compare: the tool has no `outputSchema` (or an empty one), or the result has `isError` |
| `Matches` | the `structuredContent` is what the schema says |
| `Differs` | it is not, or it is missing: `Errors` has every problem |
| `NotChecked` | the schema cannot be used, and `Reason` says why; the result may well be right |

The validator is Neon's `TJSONSchemaValidator` (JSON Schema 2020-12). It ignores `format`, does not support `unevaluatedProperties`, `unevaluatedItems` and `$dynamicRef`, and never fetches a `$ref` to another document.

### Header mirroring (`x-mcp-header`)

A tool can annotate a parameter with `x-mcp-header` in its `inputSchema`, asking the client to copy that argument into an `Mcp-Param-<Name>` HTTP header. Over HTTP this is **automatic**:

- every `ListTools` hands the definitions to the transport, which records which arguments to mirror;
- the first `CallTool` lists the tools itself when nothing has been listed yet;
- `tools/call` then carries one `Mcp-Param-*` header per annotated argument present (nested paths included).

If listing fails, the call still goes out without the headers; a server that requires them refuses with a `-32020 HeaderMismatch`, which is the more useful error. Stdio has no headers and skips all of this.

## Resources

```pascal
var
  LResources: TMCPResources;
  LTemplates: TMCPTemplates;
  LResult: TReadResourceResult;
  LContent: TResourceContents;
begin
  LResources := LClient.ListResources;            // all pages, caller owns
  LTemplates := LClient.ListResourceTemplates;    // all pages, caller owns
  try
    for var LRes in LResources do
      Writeln(LRes.Uri, ' - ', LRes.Name);
    for var LTpl in LTemplates do
      Writeln(LTpl.UriTemplate.Value);
  finally
    LTemplates.Free;
    LResources.Free;
  end;

  LResult := LClient.ReadResource('text://todo/summary');
  try
    for LContent in LResult.Contents do
      if LContent is TTextResourceContents then
        Writeln(TTextResourceContents(LContent).Text)
      else if LContent is TBlobResourceContents then
        Writeln(Length(TBlobResourceContents(LContent).Blob), ' base64 chars');
  finally
    LResult.Free;
  end;
end;
```

Each content item is a `TTextResourceContents` or a `TBlobResourceContents`. The result also carries the server's cache hints, `TtlMs` and `CacheScope`, and its `ResultMeta`.

`ReadResource` takes a URI, not a template. `TMCPUriTemplate` (`MCPConnect.Client.UriTemplate`) goes from one to the other, following RFC 6570:

```pascal
LValues := TDictionary<string, string>.Create;
try
  LValues.Add('id', '42');
  LResult := LClient.ReadResource(TMCPUriTemplate.Expand('todo://items/{id}{?lang}', LValues));   // todo://items/42
finally
  LValues.Free;
end;
```

- `Names(ATemplate)` lists the variables, for a form or a check.
- A variable that is not in the dictionary leaves nothing behind; one with an empty value is there: `{?lang}` gives `?lang=`.
- All the operators and the `:n` prefix work. Values are strings only, so the `*` modifier changes nothing.
- An expression that is not valid stays as it is written, and the text outside the expressions is never encoded: servers compare it with that of their template.
- `Match(ATemplate, AUri, AValues)` is the way back, from a URI to the values. It is what an MCPConnect server finds the template of a `resources/read` with, so there the parameters of `{?lang}` may be missing and `{+path}` takes the slashes too.

`resources/read` may answer `input_required`: the client runs the [MRTR](#answering-the-server-mrtr) round trip with the same handlers `CallTool` uses.

## Prompts

```pascal
var
  LPrompts: TMCPPrompts;
  LArgs: TJSONObject;
  LResult: TGetPromptResult;
  LMessage: TPromptMessageBase;
begin
  LPrompts := LClient.ListPrompts;    // all pages, caller owns
  LPrompts.Free;

  LArgs := TJSONObject.Create;
  try
    LArgs.AddPair('focus_area', 'work');
    LResult := LClient.GetPrompt('weekly-review', LArgs);   // LArgs is cloned
    try
      for LMessage in LResult.Messages do
        if LMessage is TPromptMessage<TTextContent> then
        begin
          if LMessage.Role = TRole.User then Write('user: ') else Write('assistant: ');
          Writeln(TPromptMessage<TTextContent>(LMessage).Content.Text);
        end;
    finally
      LResult.Free;
    end;
  finally
    LArgs.Free;
  end;
end;
```

Each message is a `TPromptMessage<T>` with the concrete content class (`TTextContent`, `TImageContent`, `TAudioContent`, `TResourceLink`, `TEmbeddedResourceText`, `TEmbeddedResourceBlob`) and a `Role`. A `GetPrompt(TGetPromptRequestParams)` overload exists for params you build yourself. `prompts/get` also supports MRTR.

## Completion

`completion/complete` asks the server for suggested values of a prompt argument or a resource-template placeholder:

```pascal
var
  LRef: TMCPCompletionReference;
  LResult: TCompleteResult;
  LValue: string;
begin
  LRef := TMCPCompletionReference.Create;
  try
    LRef.&Type := MCP_REF_PROMPT;      // or MCP_REF_RESOURCE, with Uri instead of Name
    LRef.Name := 'weekly-review';

    LResult := LClient.Complete(LRef, 'focus_area', 'wo');   // argument name, value typed so far
    try
      for LValue in LResult.Completion.Values do
        Writeln(LValue);
      // LResult.Completion.Total and .HasMore are nullable
    finally
      LResult.Free;
    end;
  finally
    LRef.Free;
  end;
end;
```

The `Complete(TCompleteRequestParams)` overload takes params you build yourself (for example with a `context` of already-filled arguments).

## Answering the Server (MRTR)

In 2026-07-28 a server cannot call the client back. Instead, `tools/call`, `resources/read` and `prompts/get` may answer with an `input_required` result: a set of requests for the client — ask the user (elicitation), run an LLM (sampling), list the workspace roots — plus an opaque `requestState`. The client fulfils them and retries the call with the answers. See [response.md](response.md) for the server side.

`TMCPClient` runs this loop for you. Assign a handler for each kind you can answer:

```pascal
LClient.OnElicitation :=
  function(const ARequest: TElicitRequestParams): TElicitResult
  begin
    // ARequest.Message: the question; ARequest.RequestedSchema: the form (JSON Schema)
    Result := TElicitResult.Create;
    Result.Action := TElicitAction.Accept;          // or Decline, Cancel
    Result.Content := TJSONObject.Create;
    Result.Content.AddPair('confirm', TJSONBool.Create(True));
  end;

LClient.OnSampling :=
  function(const ARequest: TCreateMessageRequestParams): TCreateMessageResult
  begin
    // ARequest.Messages, ARequest.MaxTokens, ARequest.SystemPrompt, ...
    Result := TCreateMessageResult.Create;
    Result.Role := TRole.Assistant;
    Result.Model := 'my-llm';
    Result.StopReason := 'endTurn';
    Result.AddText('...the model''s answer...');
  end;

LClient.OnRoots :=
  function(const ARequest: TListRootsParams): TListRootsResult
  begin
    Result := TListRootsResult.Create;
    Result.Roots.Add(TRoot.Create);
    Result.Roots[0].Uri := 'file:///C:/Work/project';
    Result.Roots[0].Name := 'Project';
  end;
```

Rules:

- **Assigning a handler declares the capability.** Every request's `_meta` carries client capabilities built from the handlers present: `elicitation.form` for `OnElicitation`, `sampling` for `OnSampling`, `roots` for `OnRoots`. A server that needs a capability you did not declare refuses with `-32021`; `TMCPClientErrors.TryRequiredCapabilities` decodes which ones. Only the *form* mode of elicitation is supported, not the URL mode.
- **An extension is declared with `AddExtension`**, before `Connect`: `LClient.AddExtension('io.modelcontextprotocol/ui', LSettings)`. It goes in the `extensions` of the same capabilities, and the client owns the settings. It is only a declaration: what the extension asks of a client is up to the application.
- **The client owns what a handler returns.** The request object passed in is valid only during the call.
- A handler must return an object: `nil` raises.
- The loop retries up to `MCP_CLIENT_MAX_ROUNDS` (10) times, then raises.
- **No handler for a request kind** raises `EMCPClientInputRequiredError`. Its `Payload` is the full `input_required` result (`inputRequests`, `requestState`), so you can report it precisely or continue by hand with the `TCallToolRequestParams` overload (fill `InputResponses` and `RequestState`).

## Notifications During a Call

The simplest way to follow one call is to give it a listener. The client creates the progress token, matches it and hands over typed params (`MCPConnect.MCP.Types.Notifications`):

```pascal
var
  LListener: TMCPCallListener;
begin
  LListener := Default(TMCPCallListener);
  LListener.OnProgress :=                                       // asks for notifications/progress
    procedure(const AProgress: TProgressNotificationParams)
    begin
      Writeln('progress: ', AProgress.Progress:0:0);
    end;
  LListener.OnMessage :=
    procedure(const AMessage: TLoggingMessageNotificationParams)
    begin
      Writeln('log: ', AMessage.Data.ToJSON);
    end;

  LParams.RequestMeta.LogLevel := TMCPLogLevel.Info;            // asks for notifications/message
  LResult := LClient.CallTool(LParams, LListener);
```

- The params belong to the client and are valid only during the callback: copy what you keep.
- A progress token you had set yourself is replaced for this call, and put back when it ends.
- A log message names no request. Over HTTP it arrives on the answer of its call, so it always reaches the right listener. Over stdio all calls share one stream, so it reaches the listener only while no other thread has a call running.
- What a listener is told does not reach `OnNotification`. Everything else does: a message that could be of two calls, progress that comes after its call ended, params that are not valid.
- A legacy server is asked for progress too. It has no log level per request, so it decides by itself which messages to send.
- Over stdio the callbacks run on the reader thread: do not call the client from there. One already running when the call times out or is cancelled may end after `CallTool` returned.

Without a listener, progress and log notifications the server sends while a call is running arrive on `OnNotification`, in order:

```pascal
LClient.OnNotification :=
  procedure(const ANotification: TJRPCNotification)
  begin
    if ANotification.Method = 'notifications/progress' then
      Writeln('progress: ', ANotification.Params.ToJSON)
    else if ANotification.Method = 'notifications/message' then
      Writeln('log: ', ANotification.Params.ToJSON);
  end;
```

A server only sends them when the request asked: set a progress token and/or a log level on the request params (see [Calling with full control](#calling-with-full-control)). Over HTTP they arrive only if the server streams the answer as SSE. The callback runs on the thread that reads the answer (the reader thread over stdio), so marshal to the main thread before touching UI.

`OnError` reports a failure of the call itself, once per call.

## Listening for Changes (`subscriptions/listen`)

List changes and resource updates travel on a long-lived `subscriptions/listen` stream. `Listen` opens one and returns once the server acknowledges it:

```pascal
var
  LFilter: TSubscriptionFilter;
  LSub: IMCPSubscription;
begin
  // A listen holds an HTTP request open: give it a transport of its own, with no timeout
  LClient.TransportFactory :=
    function: IJRPCStreamingTransport
    begin
      Result := TMCPHTTPTransport.Create('http://localhost:8080/mcp', 'my-token', 0);
    end;

  LFilter := TSubscriptionFilter.Create;
  try
    LFilter.ToolsListChanged := True;
    LFilter.PromptsListChanged := True;
    LFilter.ResourcesListChanged := True;
    LFilter.ResourceSubscriptions := ['text://todo/summary'];

    LSub := LClient.Listen(LFilter,
      procedure(const ANotification: TJRPCNotification)
      begin
        // notifications/tools/list_changed, notifications/resources/updated, ...
        Writeln('changed: ', ANotification.Method);
      end);
  finally
    LFilter.Free;    // the filter is copied into the request
  end;

  // ... other calls keep working on the client's own transport ...

  LSub.Close;        // stop the stream (idempotent)
  LSub.Wait(5000);   // wait for it to end
  LSub := nil;
end;
```

- `Listen` blocks until the server's `notifications/subscriptions/acknowledged`, up to `ListenTimeout` ms (default 10000; 0 waits forever). A refusal, a timeout or a stream that ends before the acknowledgement (an empty body, a `202`, a non-SSE page) raises `EJRPCClientError`.
- The callback runs on the stream's own thread; the notification object is valid only during the call.
- `IMCPSubscription`: `Close`, `Completed`, `Wait`/`Wait(ATimeout)`, `Acknowledged`. The stream ends when you close it, when the server closes it, or on a transport error.
- Without a `TransportFactory` the client reuses its own transport, which is safe only if nothing else is called until the subscription closes.
- **HTTP only for now**: over stdio `Listen` raises `EJRPCClientError`.

## Timeouts and Cancellation

| Setting | Applies to | Default |
|---|---|---|
| `TMCPHTTPTransport.Create(..., ATimeout)` / `.Timeout` | each HTTP call | 30000 ms (0 = none) |
| `TMCPClient.CallTimeout` | each call over stdio | 0 (wait forever) |
| `TMCPClient.ListenTimeout` | the wait for a listen acknowledgement | 10000 ms |
| `TMCPClient.ProbeTimeout` | the `Auto` probe over stdio, before falling back to `initialize` | 10000 ms |
| `TMCPStdioTransport.CloseTimeout` | the child's grace period on close | 5000 ms |

When a stdio call times out the client does more than stop waiting: it sends `notifications/cancelled` for the request, so the server stops working on an answer nobody will read, then raises `EJRPCClientError`.

`Cancel` stops every operation of the client in progress, from any thread, and returns at once; each of them raises `EMCPClientCancelledError` (an `EJRPCClientError`) in its own thread:

```pascal
// A "Stop" button, while a worker thread is inside LClient.CallTool(...)
procedure TMainForm.StopClick(Sender: TObject);
begin
  FClient.Cancel;
end;
```

- **stdio**: the call is completed at once and the server gets `notifications/cancelled`, so the tool stops working. The connection stays usable, other calls included.
- **HTTP (2026-07-28)**: the answer stream is closed, which is how this revision cancels; a server sees the disconnect at its next write. No notification is sent: a stateless server could not tie it to the request.
- **HTTP, legacy session**: the stream is closed and `notifications/cancelled` is also sent inside the session, from a thread of its own.
- **`initialize`** of a legacy session: the older revisions forbid a client to cancel it, so `Connect` stops waiting, after a `Cancel` or a timeout, and the server is not told.
- An operation is one call of a client method, however many requests it takes: the pages of a list, the rounds of an `input_required` answer, the attempts of `Connect`. A `Cancel` that lands between two of them stops it before the next one.
- An operation whose last answer already arrived returns it, and so does one whose last HTTP request was just about to leave when `Cancel` ran. A handler running inside the call (`OnElicitation` waiting for the user) is not interrupted: the call stops once it returns. A call started after `Cancel` is not affected. Subscriptions are closed through `IMCPSubscription.Close`.

## Errors

| Situation | What you get |
|---|---|
| The tool ran and failed | `TCallToolResult.IsError = True` — no exception |
| The server answered a JSON-RPC error | `EJRPCRemoteError` with `Code`, `Message` and `ErrorData` |
| Unsupported protocol version (`-32022`) | handled by `Connect`; otherwise `TMCPClientErrors.TryUnsupportedVersion(E, LData)` decodes the requested and supported versions |
| Missing client capability (`-32021`) | `TMCPClientErrors.TryRequiredCapabilities(E, LCaps)` |
| `input_required` with no handler | `EMCPClientInputRequiredError` with the raw `Payload` |
| HTTP error status (a redirect included) with no JSON-RPC body | `EMCPHTTPStatusError` (an `EJRPCClientError`) with `StatusCode` |
| The OAuth login failed | `EMCPAuthorizationError` (an `EJRPCClientError`) with `Stage` and `OAuthError` |
| Legacy server answers an unknown protocol version | `EJRPCClientError` |
| The call was stopped by `Cancel` | `EMCPClientCancelledError` (an `EJRPCClientError`) |
| Transport, timeout, malformed answer, endless paging | `EJRPCClientError` |

```pascal
try
  LResult := LClient.CallTool('delete_task', LArgs);
except
  on E: EMCPClientInputRequiredError do
    Writeln('Needs input: ', E.Payload.ToJSON);
  on E: EJRPCRemoteError do
    Writeln('Server error ', E.Code, ': ', E.Message);
end;
```

## Calling Other Methods

For a method without a typed wrapper, `Call` returns the raw `result` and `ExecuteAs<T>` deserializes it with the MCP Neon configuration. Both fill in the per-request `_meta`, so the params must be a `TRequestMetaParams` (or descendant) — they are required, and stay yours:

```pascal
var
  LParams: TRequestMetaParams;
  LRaw: TJSONValue;
begin
  LParams := TRequestMetaParams.Create;
  try
    LRaw := LClient.Call('server/discover', LParams);   // caller owns LRaw
    try
      Writeln(LRaw.ToJSON);
    finally
      LRaw.Free;
    end;
  finally
    LParams.Free;
  end;
end;
```

## Tracing the Traffic

`OnTrace` reports every message as it travels, with what the transport knows around it: enough for a traffic log or a debugger. Assign it before `Connect` to see the handshake too.

```pascal
LClient.OnTrace :=
  procedure(const AEvent: TMCPTraceEvent)
  begin
    case AEvent.Kind of
      TMCPTraceKind.Sent:         Log('--> ' + AEvent.Text);
      TMCPTraceKind.Received:     Log('<-- ' + AEvent.Text);
      TMCPTraceKind.Response:     Log(Format('HTTP %d, %d ms', [AEvent.StatusCode, AEvent.ElapsedMs]));
      TMCPTraceKind.ServerOutput: Log('stderr: ' + AEvent.Text);
      TMCPTraceKind.Failed:       Log('failed: ' + AEvent.Text);
    end;
  end;
```

| Kind | Transport | What it carries |
|---|---|---|
| `Sent` | both | the JSON; over HTTP also `Method`, `URL` and `Headers` |
| `Received` | both | one message, exactly as the server wrote it (over stdio even a line that is not JSON) |
| `Response` | HTTP | `StatusCode`, `Headers`, and the body of a refusal that is not JSON-RPC |
| `ServerOutput` | stdio | one line of the server's stderr, live |
| `Failed` | both | a transport failure, an aborted request, a stdio server that closed its output |

- **`Exchange`** numbers the HTTP requests, so that events of requests running together can be told apart. Over stdio it is 0: match on the JSON-RPC `id`.
- **`Response` comes when the body has been read**: after the messages of an SSE answer, before the message of a plain JSON one. It is missing when the client raised on a message of an SSE answer, a JSON-RPC error included.
- **Credentials in headers are masked** (`***`): `Authorization` (the scheme stays), `Mcp-Session-Id`, `Set-Cookie`, and every custom request header. The messages, the URL and stderr are **not**: a secret passed as an argument or in the query string shows.
- **Threads**: the handler runs on the thread that sends or reads, possibly several at once, and holds the traffic up while it runs. Use `TThread.Queue` to reach the UI, never `Synchronize`: it deadlocks when the main thread is closing the client. An exception it raises is ignored.
- **`Listen`** passes the current handler to the transport `TransportFactory` built, which keeps it until the subscription ends.
- **A transport of your own** takes part by implementing `IMCPTraceableTransport`; `TMCPTracer` holds and calls the handler for it. Without it `OnTrace` is simply never called.

## Ownership at a Glance

- Results (`TCallToolResult`, `TReadResourceResult`, `TGetPromptResult`, `TCompleteResult`) and lists (`TMCPTools`, `TMCPResources`, `TMCPTemplates`, `TMCPPrompts`) belong to the **caller**: free them.
- Arguments and params passed in stay the **caller's**: they are cloned or borrowed, never taken.
- Objects returned by MRTR handlers belong to the **client**.
- Objects passed to callbacks (handler requests, notifications) are valid **only during the callback**.
- Transports are reference counted: hold them through an interface variable.

## Limitations

- One request at a time per client over HTTP; use another `TMCPClient` (or the listen `TransportFactory`) for parallel work.
- `subscriptions/listen` is not implemented over stdio, and does not exist for a pre-2026 server.
- Elicitation supports the form mode only (no URL elicitation).
- `TMCPStdioTransport` is Windows-only (process, pipes and job objects through `Winapi.Windows`).
- Legacy mode covers the 2025 revisions only partly: see [what is not covered](#pre-2026-servers-legacy-mode).

## See Also

- [smartcoreai.md](smartcoreai.md) — giving the tools, the resources and the prompts of a server to an AI model
- `Demo/MCPClient` — the console client demo and its README
- `Demo/MCPExplorer` — a VCL client that shows what a server exposes
- [response.md](response.md) — the server side of MRTR
- [notifications.md](notifications.md) — the server side of notifications and `subscriptions/listen`
- [oauth.md](oauth.md) — the server's side of OAuth: protecting a server, and the metadata this client reads
