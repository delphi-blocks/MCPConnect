# MCP Servers and AI Models (SmartCore AI)

A Delphi application can talk to an AI model with **SmartCore AI**, the agents and provider drivers that come with RAD Studio 13, and to MCP servers with [the MCP client](client.md) of this library. The bridge puts the two together: the tools of a server become tools of an agent, and its resources and prompts become messages.

The **application** calls the server, not the provider. So the server can be a local process over stdio, or a machine that only your network reaches, and the provider sees nothing but the definitions of the tools and their results.

| Unit | Package | What it holds |
|---|---|---|
| `MCPConnect.SmartCoreAI.Bridge` | `Packages/13AndLater/MCPConnectSmartCoreAI.dpk` | `TMCPToolBridge`: the tools of one server for one or more agents, and the calls. `TMCPAgentMessages`: resources and prompts for an agent. `TMCPAgentTools`: only the mapping, for an application that makes the calls itself |
| `MCPConnect.Client.ModelTools` | `MCPConnect.dpk` | `TMCPModelTools`: which tools are for a model, their names, the arguments. It knows no AI library |
| `MCPConnect.Client.ModelMessages` | `MCPConnect.dpk` | `TMCPModelMessages`: resources and prompts as turns of a conversation. It knows no AI library |

**Requirements:** the bridge needs Delphi 13 with SmartCore AI 1.1. The other two units compile on Delphi 11 and newer, and also serve an application that calls the REST API of a provider by itself.

## Quick Start

```pascal
program AskTheServer;

{$APPTYPE CONSOLE}

uses
  System.SysUtils, System.Classes,
  SmartCoreAI.Comp, SmartCoreAI.Driver.OpenAI,
  JRPC.Client, JRPC.Connection,
  MCPConnect.Client, MCPConnect.Client.Transport.Stdio, MCPConnect.SmartCoreAI.Bridge;

type
  TEvents = class
    Bridge: TMCPToolBridge;
    procedure Configure(Sender: TObject; AContext: TAIAgentContext);
  end;

procedure TEvents.Configure(Sender: TObject; AContext: TAIAgentContext);
begin
  Bridge.ConfigureContext(AContext);
end;

var
  LTransport: IJRPCMessageTransport;
  LConnection: TAIConnection;
  LAgent: TAIChatAgent;
  LEvents: TEvents;
begin
  LConnection := TAIConnection.Create(nil);
  LAgent := TAIChatAgent.Create(nil);
  LEvents := TEvents.Create;
  try
    // 1. The server. The bridge owns the client
    LTransport := TMCPStdioTransport.Create('C:\Tools\server.exe');
    LEvents.Bridge := TMCPToolBridge.Create(nil, TMCPClient.Create(LTransport));
    LEvents.Bridge.Client.Connect;

    // 2. The model. The key of the API is in OPENAI_API_KEY
    LConnection.SynchronizeEvents := False;    // a console has no message loop
    LConnection.DriverName := 'OpenAI';
    LAgent.Connection := LConnection;
    LAgent.Model := 'gpt-5.4-mini';
    LAgent.OnConfigure := LEvents.Configure;

    // 3. The tools of the server, for the agent
    LEvents.Bridge.TakesImages := True;
    LEvents.Bridge.AddTools(LAgent.Tools, 'todo');

    LAgent.Execute('What do I have to do today?');
    Writeln(LAgent.OutputText);
  finally
    // The agent first: its tools call the bridge
    LAgent.Free;
    LEvents.Bridge.Free;
    LEvents.Free;
    LConnection.Free;
  end;
end.
```

- **`OnConfigure` has to call `ConfigureContext`.** SmartCore AI marks every function tool as strict, and the strict mode of the providers refuses most of the schemas of MCP, for example those with an optional parameter. The call sends the tools of the bridge as not strict, and leaves the others of the agent as they are.
- **The unit of the driver has to be in the `uses`**, here `SmartCoreAI.Driver.OpenAI`.
- `Execute` waits for the answer of the model and for every call it makes. In an application with a window run it in a thread; SmartCore AI raises the events in the main thread, unless `SynchronizeEvents` is False.
- `Cancel` of the agent, from another thread, also ends the call to the server that is running.

`Demo/MCPBridge` has the same as a console program with options and as a VCL chat window.

## The Tools

`AddTools` asks the server for its tools once and returns how many it has added. Those that are only for an MCP App (`_meta.ui.visibility` without `model`) are left out.

**Names.** A tool is `<prefix>_<name>`, with a `_` in the place of every character that is not a letter, a digit, `_` or `-`: a MCP name may have dots, a provider's may not. A name over 64 characters, or one that another tool of the server has already taken, is cut and ends with a hash of the MCP name, so it is the same on every connection. A prefix has up to 32 characters. `TryGetMCPName` gives the name on the server, and `FindTool` the whole `TMCPTool`.

**When the tools of the server change**, the agent keeps the old ones. Call `RemoveTools` and `AddTools` again, between two runs: never while the agent is running.

### Several servers

A bridge for each server, each with its own prefix:

```pascal
FTodo.AddTools(Agent.Tools, 'todo');
FMail.AddTools(Agent.Tools, 'mail');
```

```pascal
procedure TMainForm.AgentConfigure(Sender: TObject; AContext: TAIAgentContext);
begin
  FTodo.ConfigureContext(AContext);
  FMail.ConfigureContext(AContext);
end;
```

- If a name is already used by a tool of the agent, `AddTools` raises `EMCPToolBridgeError` and adds nothing: the prefix is taken.
- To disconnect one server, call its `RemoveTools` and then free its bridge. The tools of the others stay. A bridge that is freed without `RemoveTools` leaves the agent with tools that call something that is gone.
- One bridge can also serve several agents, with an `AddTools` for each. Its calls run one at a time.

### What the model gets

| In the result | For the model |
|---|---|
| `structuredContent` | JSON. The texts beside it are left out, because they say the same |
| Text, or a resource with a text | The text |
| PNG, JPEG or WebP image | The image if `TakesImages` is True, otherwise a text that says there was one |
| Any other binary content | A text that says what it was |
| Resource link | Its name and URI. With [`ResourceTools`](#letting-the-model-choose) the model can read it |
| `isError` | An error with the text of the result, and the model goes on. The rest of the content is lost: it is a limit of SmartCore AI 1.1 |

**`TakesImages` is False by default.** Set it to True for OpenAI, Claude and Gemini. The driver of Ollama ends the run with an error when the result of a tool has an image. For the same reason a conversation that already has one cannot go on with Ollama.

## Asking the User Before a Call

`OnToolCall` of the agent comes before each call. If the handler writes in `AContext.Output`, that is the answer for the model, and **the server is not called**:

```pascal
procedure TMainForm.AgentToolCall(Sender: TObject; AContext: TAIToolContext);
var
  LTool: TMCPTool;
begin
  LTool := FTodo.FindTool(AContext.Tool);
  // Not a tool of this server, or one that says it changes nothing
  if not Assigned(LTool) or LTool.Annotations.ReadOnlyHint.GetValueOrDefault(False) then
    Exit;

  if MessageDlg(Format('Call %s with %s?', [LTool.Name, AContext.Arguments.ToJSON]), TMsgDlgType.mtConfirmation,
    [TMsgDlgBtn.mbYes, TMsgDlgBtn.mbNo], 0) <> mrYes then
    AContext.Output.AddText('The user has refused this call.');
end;
```

With `SynchronizeEvents` on, as it is by default, the handler runs in the main thread and may show a dialog, as long as the agent runs in another one.

`readOnlyHint` is what the server says of itself. Trust it only if you trust the server.

## Resources and Prompts

### Chosen by the application or the user

`TMCPModelMessages` turns what the client has read into turns of a conversation, and `TMCPAgentMessages.Add` gives them to the agent:

```pascal
procedure TMainForm.AskAbout(const AUri, AQuestion: string);
var
  LResource: TReadResourceResult;
  LTurns: TArray<TMCPModelTurn>;
begin
  LResource := FTodo.Client.ReadResource(AUri);
  try
    LTurns := TMCPModelMessages.FromResource(LResource);
  finally
    LResource.Free;
  end;

  TMCPAgentMessages.Add(Agent, TMCPModelMessages.Conversation(LTurns, AQuestion, FTodo.TakesImages));
  try
    // Empty: the question is already in the turns
    Agent.Execute('');
  finally
    // Or the next Execute sends them again
    Agent.Inputs.Clear;
  end;
end;
```

For a prompt it is the same, with `FTodo.Client.GetPrompt` and `TMCPModelMessages.FromPrompt`. To give more than one, put their turns one after the other: `LTurns + TMCPModelMessages.FromPrompt(LPrompt)`.

- A resource goes with its URI in front and its end marked, so that the model can tell it from the words of the user.
- `Conversation` puts the turns in the order the providers want: two of the same side become one, and the first is of the user.
- **The last turn has to be of the user.** With a prompt that ends with the assistant and no text, `Add` raises `EMCPAgentMessagesError` and adds nothing.
- Nothing limits the size here: the application has chosen the resource.

### Letting the model choose

```pascal
FTodo.ResourceTools := True;
FTodo.AddTools(Agent.Tools, 'todo');
```

`AddTools` then adds two tools more, which the bridge serves itself:

- `todo_list_resources` gives names, URIs, types and descriptions, and the templates. The `ui://` pages of the MCP Apps are not in it.
- `todo_read_resource` reads one, by its `uri`.

It is **off by default**, because the model can read whatever the server exposes. `OnToolCall` can refuse a read as any other call. `IsResourceTool` tells these two from the tools of the server.

`MaxResourceText` is how many characters of text one read may give, 50000 unless you change it and 0 for no limit. What is over is cut, and the model is told. A large file is paid for again at each request, because it stays in the conversation.

## What Goes to the Provider

- **At each request:** the name, the description and the schema of every tool of the agent. Many tools cost tokens also when none is called.
- **After a call:** its arguments, which the model wrote, and its whole result. They stay in the session, and go again with each request after it.
- **When a call fails:** the message of the exception, also when it comes from the transport, so it may name a host or a path.
- **Never:** the address of the server, the bearer token, the headers, and what you keep in `TMCPClient`, unless a result or an error message has them.

What comes back from a server is a text that the model reads, and may contain instructions of someone else. If the agent has tools that delete, send or pay, ask the user before those calls.

## Without SmartCore AI

An application that calls a provider by itself can use the two neutral units:

```pascal
procedure ShowTools(AClient: TMCPClient);
var
  LList: TMCPTools;
  LTools: TMCPModelTools;
  LName: string;
begin
  LTools := nil;
  LList := AClient.ListTools;
  try
    LTools := TMCPModelTools.Create;
    LTools.Load(LList, 'todo');
    // For the request: the name for the model, and the schema
    for LName in LTools.Names do
      Writeln(LName, ' ', LTools.Find(LName).InputSchema.ToJSON);
  finally
    LTools.Free;
    LList.Free;
  end;
end;
```

When the model calls a tool, `Find` gives the `TMCPTool` for the name it used, or nil if it made it up, and `TMCPModelTools.Arguments` prepares the arguments: some JSON readers turn `3` into `3.0`, which a server may refuse for an integer.

With SmartCore AI but with your own way to call the servers, use `TMCPAgentTools`: `Add` with an event that makes the call, and `MapContents` for the result.

## When the Provider Calls the Server: Tunnels

There is another way, without the bridge: the provider itself connects to the server, with `mcp_servers` in the API of Claude or the `mcp` tool in that of OpenAI. The server then has to be reachable from the internet. For a private one, both have a tunnel: a program inside your network opens a connection to the outside, and no port has to be opened.

| | [MCP tunnels](https://platform.claude.com/docs/en/agents-and-tools/mcp-tunnels/claude-platform/overview) of Claude | [Secure MCP Tunnel](https://developers.openai.com/api/docs/guides/secure-mcp-tunnels) of OpenAI |
|---|---|---|
| Inside your network | `cloudflared` and a proxy of Anthropic, with Docker Compose or Kubernetes | `tunnel-client` |
| The server speaks | HTTP | HTTP or stdio |
| In the request | the host name of the tunnel, in the `url` of `mcp_servers` | the `tunnel_id`, in the `mcp` tool |
| State, on 2026-12-30 | on the API a research preview, on request | documented, with no release stage on the page |

**Neither has been tried with a MCPConnect server.** These are the settings to look at first, because the requests come through a proxy and from a client that is not yours:

- `.Security.SetOriginPolicy` and `.SetAllowedOrigins`: a request with an `Origin` that is not of the server is refused with a `403`. One without an `Origin` passes.
- [`IMCPLegacyConfig`](legacy.md): a client of a revision before 2026-07-28 is refused without it. Neither page says which one the provider speaks.
- [OAuth](oauth.md), or the token of `IAuthTokenConfig`: the tunnel of Claude does not authenticate to the server, so the server has to ask for a token of its own.

With a tunnel the application does not see the calls: there is no `OnToolCall` of the agent to refuse one.

## Limits

- The tools are read once, by `AddTools`: `notifications/tools/list_changed` is not followed.
- The calls of one bridge run one at a time. When an agent is cancelled during a call, everything that `Client` is doing is cancelled.
- MCP Apps are not shown: a tool with a page is called as any other, and the model gets its normal result.

## See Also

- `Demo/MCPBridge` — the console and VCL demos, and their README
- [client.md](client.md) — connecting, authentication, and calling a server from Delphi
- `Tests/SmartCoreAI` — the tests of the bridge, with a fake model and a fake server
