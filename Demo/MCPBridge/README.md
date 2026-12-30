# MCPBridge: the tools of MCP servers for an AI agent

Two demos of `TMCPToolBridge`, the class of the library that gives the tools of a MCP server to an agent of SmartCore AI.
When the model asks for a tool, the demo calls the server from this machine, so the server can be a local program: the AI
provider only sees the definitions of the tools and their results.

| Project | What it is |
|---|---|
| `MCPBridge.dproj` | A console program, for one server: `MCPBridge.dpr` |
| `MCPBrigdeVCL.dproj` | A chat window, for several servers together: `MCPBridge.Form.Main.pas` |

This page is about the demos. How the bridge works, and how to use it in your own application, is in
[Docs/smartcoreai.md](../../Docs/smartcoreai.md).

## Building

Open `ProjectGroup.groupproj`. The demos need **Delphi 13 with SmartCore AI 1.1**, so they are not in
`Demo/DemoGroup.groupproj`, whose projects also build on Delphi 11.

The library and the bridge are compiled from `Source` and `Libs`, with no package of MCPConnect to install. The form of
the VCL demo has components of SmartCore AI on it, so their design-time package has to be installed to open it.

The programs go in `Demo`. Build `Demo/MCPServer/Stdio` too: its `MCPServerStdio.exe`, in the same folder, is the server
that both demos start with.

The key of the provider goes in its usual environment variable: `ANTHROPIC_API_KEY`, `OPENAI_API_KEY` or
`GEMINI_API_KEY`. Ollama needs none.

## The Console Demo

```
MCPBridge.exe                                  the demo server, MCPServerStdio.exe
MCPBridge.exe --stdio "C:\Tools\server.exe"    any stdio server, by its command line
MCPBridge.exe --npx @modelcontextprotocol/server-everything
MCPBridge.exe --url http://localhost:8080/mcp [--token secret]

  --driver Claude|OpenAI|Gemini|Ollama   default Claude
  --model <id>                           default: the one of the driver (gpt-5.4-mini for OpenAI)
  --prompt "<text>"                      one question and exit; otherwise it asks until /quit
```

The names of the tools start with `mcp_`. Each call is written as `[tool] <name> <arguments>`.

## The VCL Demo

1. **Connect a server.** In **MCP server** write a command line, `npx <package>`, or an `http(s)://` URL, with a **Token**
   if the server wants one. The list already has the demo server, when it has been built. **Prefix** goes before the names
   of its tools; when it is empty it comes from the server: the host of the URL, the npx package or the name of the program.
2. **Connect more**, if you want: the model gets the tools of all of them. Each server has a prefix of its own.
   **Disconnect** removes the selected server and its tools.
3. **Pick the provider and the model.** An empty **API key** means the environment variable.
4. **Ask something** and press **Send**. The answer comes in as it is written, with the calls above it. **Cancel** stops the
   run, and the call to the server that is in progress. Closing the window during a run cancels it first.

Click a tool in the list, and its hint has the name on the server and the description.

The questions of one session are one conversation, also when you change provider in between.

## Where to Look in the Code

| What | Console | VCL |
|---|---|---|
| Making the client: HTTP, stdio, npx | `CreateClient` | `CreateClient` |
| Connecting, and adding the tools | `Run` | `btnConnectClick` |
| `ConfigureContext`, without which the providers refuse most MCP tools | `TAgentEvents.Configure` | `AIChatAgentConfigure`, for every bridge |
| Tracing the calls | `TAgentEvents.ToolCall` | `AIChatAgentToolCall` |
| Images in the results: `TakesImages` | `Run` | `btnSendClick` |
| Removing a server | | `btnDisconnectClick` |
| Running the agent in a thread | | `btnSendClick` |

In the VCL demo `AIConnection` and `AIChatAgent` are on the form, with their events: change there the default provider and
the instructions. Only the tools are added at run time.

## What the Demos Do Not Do

- **They do not ask before a call.** The model can call any tool of the servers you connect, also one that deletes
  something. An application should ask, from `OnToolCall`: see
  [Asking the User Before a Call](../../Docs/smartcoreai.md#asking-the-user-before-a-call).
- They give the model only the tools, not the resources and the prompts of the servers. `ResourceTools` of the bridge is
  off.
- They do not notice when the tools of a server change. In the VCL demo, disconnect the server and connect it again.

## If Something Goes Wrong

- **The model of the driver is not found.** Providers retire their models: choose another one, with `--model` or in
  **Model**. The demos do it already for OpenAI, whose default in SmartCore AI, `gpt-5-nano`, is gone.
- **Ollama fails after an image.** Its driver takes no image in the result of a tool. The demos send it a text instead, but
  an image that another provider has already received stays in the conversation: start the demo again.
- **`The prefix "..." is already used by another server`**, or **`The agent already has a tool named "..."`**: write a
  different **Prefix**. The server has not been added.
