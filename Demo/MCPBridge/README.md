# SmartCoreAI + MCPConnect: local MCP tools for an AI agent

A SmartCoreAI `TAIChatAgent` that calls the tools of **local** MCP servers. Every tool of the server becomes a
SmartCoreAI function tool; when the model calls one, `TMCPClient` runs it on this machine. The AI provider only sees the
tool definitions and the results.

The bridge between the two is a unit of the library, `Source/MCPConnect.SmartCoreAI.Bridge.pas` (package
`Packages/13AndLater/MCPConnectSmartCoreAI.dpk`). The demos compile it from `Source`, so they need no package.

Requires **RAD Studio 13 with SmartCoreAI**, so it is not part of `Demo/DemoGroup.groupproj` (whose projects also build
on Delphi 11).

## Files

- `MCPBridge.dpr`: the console demo
- `MCPBrigdeVCL.dpr`: the same as a VCL chat window (`Demo.Form.Main.pas`), built on the SmartCoreAI design-time
  components

## Running

The provider's API key goes in its usual environment variable: `ANTHROPIC_API_KEY`, `OPENAI_API_KEY`, `GEMINI_API_KEY`
(none for Ollama).

```
MCPBridge.exe                                  the stdio demo server, Demo\MCPServerStdio.exe
MCPBridge.exe --stdio "C:\Tools\server.exe"    any stdio server, by command line
MCPBridge.exe --npx @modelcontextprotocol/server-everything
MCPBridge.exe --url http://localhost:8080/mcp [--token secret]

  --driver Claude|OpenAI|Gemini|Ollama   default Claude
  --model <id>                           default: the driver's (gpt-5.4-mini for OpenAI)
  --prompt "<text>"                      one question and exit; otherwise an interactive loop
```

Each tool call is traced as `[tool] <name> <arguments>`.

### The VCL demo

1. Pick the MCP server and press **Connect**. The combo box takes a stdio command line (the first entry is
   `Demo\MCPServerStdio.exe`), `npx <package> ...`, or an `http(s)://` URL with an optional bearer token. **Prefix** goes
   before the names of the server's tools; left empty, it is derived from the server (the URL's host, the npx package,
   the executable's name). Connect more servers the same way: each gets its own bridge and must have its own prefix.
   The servers and the bridged tools appear on the left; clicking a tool shows its MCP name and description as a hint.
   **Disconnect** removes the selected server and only its tools.
2. Pick the provider. The model box shows the driver's default model, except for OpenAI, whose default (`gpt-5-nano`) has been retired: the demos use `gpt-5.4-mini` there. Type another one if the provider retires it.
   Leave the API key empty to use the environment variable.
3. Type a question and press **Send**. The answer streams in, with each tool call shown above it. **Cancel** stops the
   run, the running MCP tool included. Closing the window during a run cancels the run first.

`AIConnection` (`TAIConnection`) and `AIChatAgent` (`TAIChatAgent`) sit on the form, configured and with their events
set in the designer: change the default provider in `AIConnection.DriverName`, the instructions in
`AIChatAgent.Instructions`. Only the bridged tools are added at run time, to `AIChatAgent.Tools`. The agent runs on a
thread of its own; SmartCoreAI raises its events on the main thread.

## What the bridge does

- Names each tool `<prefix>_<name>`, every character outside `[a-zA-Z0-9_-]` (an MCP name may carry dots) becoming `_`.
  The console demo uses the prefix `mcp`.
- Keeps every name within 64 characters, the limit shared by OpenAI, Claude and Gemini. No SmartCoreAI driver checks
  the length, and only Claude's maps a dot to `_` (OpenAI splits the name at the first dot, Gemini sends it as is). A longer name is cut to 55 characters and ends with `_` and the
  8-hex-digit FNV-1a hash of the MCP name, e.g. `tasks_a_very_long_tool_name_that_goes_well_beyond_the_s_f3fa733e`:
  the same tool gets the same name on every connection, and two long names sharing their first 55 characters stay
  apart. The same suffix keeps apart two tools of one server that clean to the same name, compared
  case-insensitively as SmartCoreAI does (`fs.read.dir` and `fs_read_dir`). A name already on the agent, from another
  bridge or the application's own tools, means the prefix is in use: `AddTools` raises before adding anything. The
  prefix itself is limited to 32 characters, so a cut name keeps at least 22 of the MCP name.
- One bridge per server: several bridges can add their tools to the same `TAITools`. Call each one's
  `ConfigureContext` from `OnConfigure`, and `RemoveTools` before freeing a bridge whose agent lives on (the tool
  items' `OnExecute` points at the bridge).
- `ConfigureContext`, called from the agent's `OnConfigure`, sends the bridged tools as non-strict: SmartCoreAI marks
  every function tool strict, and the strict mode of OpenAI and Claude refuses most MCP schemas.
- Leaves out the tools that are only for an MCP App (`_meta.ui.visibility` without `model`).
- Sends a whole number as such: a driver may read `3` as `3.0`, which a server may refuse for an integer.
- Maps the result: `structuredContent` as JSON (the mirrored text items are skipped), text as text, a resource link as
  text with its URI. A PNG, JPEG or WebP image is given as an image when `TakesImages` is True; any other binary content
  becomes a text that says what it was.
- Forwards the agent's `Cancel` to `TMCPClient.Cancel`, which tells the server.

`TakesImages` is False by default. The demos set it for Claude, OpenAI and Gemini: the Ollama driver ends the run with an
error for an image in a tool result. For the same reason, a conversation that already has an image cannot go on with
Ollama.

To ask the user before a call, write in `AContext.Output` from the agent's `OnToolCall`: that is the answer for the
model, and the server is not called. The demos only trace the calls.

## Limits

- A tool result with `isError` becomes an exception, `EMCPToolError`: SmartCoreAI's `SetError` replaces the content with
  the message.
- No refresh on `list_changed`; the tool list is read once, by `AddTools`.
- Calls through one bridge run one at a time.
