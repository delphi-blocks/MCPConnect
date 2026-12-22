# MCPServerTest - a server to test clients with

Nothing here is useful by itself. Every tool, resource and prompt makes a client do
one thing - draw a progress bar, show a log, cancel a call, preview an image, ask the
user a question - and its description says what to expect. It was made for
`Demo/MCPExplorer`, but any MCP client will do.

## Run

Open `MCPTestServer.dproj` (it is also in `Demo/DemoGroup.groupproj`), or build it from
this folder. The executable lands in `Demo`, next to the other servers.

```
MCPTestServer [-port 8080] [options]      HTTP, on http://localhost:8080/mcp
MCPTestServer -stdio [options]            stdio, launched by the client
```

| Option | What it is for |
|---|---|
| `-page N` | the lists come in pages of N items: does the client ask for them all? |
| `-token X` | HTTP only: a request without `Authorization: Bearer X` gets a 401 |
| `-legacy` | the `initialize` handshake of the older clients is answered too |

In MCPExplorer, over stdio: `MCPTestServer.exe` as the command, `-stdio` as the first
argument, and the options after it, one per line.

## Tools

The prefix names the feature.

| Tool | What it does |
|---|---|
| `slow_call` | waits in silence; stops at once when cancelled |
| `slow_progress` | reports steps with a total and a message |
| `slow_progress_no_total` | reports steps without a total |
| `slow_uncancellable` | ignores a cancel: the client has to go on by itself |
| `log_levels` | one message for each of the eight severities |
| `log_steps` | messages and progress, interleaved |
| `log_burst` | up to 100000 messages, as fast as they can be sent |
| `log_shapes` | an object, an array, several lines, a very long line, no logger |
| `log_stderr` | writes to the standard error of the server |
| `content_*` | `text`, `unicode`, `image`, `audio`, `binary`, `link`, `mixed`, `empty`, `large`, `structured`, `structured_list` |
| `error_tool` | a result with `isError` |
| `error_exception` | a JSON-RPC error, -32603 |
| `error_exit` | the server dies without answering |
| `params_none`, `params_all` | no parameters, or one of each type; the answer echoes them |
| `params_optional` | optional parameters, defaults, an enum and a range |
| `params_header` | a parameter that is also the HTTP header `Mcp-Param-Region` |
| `ask_*` | input from the client (MRTR): `confirm`, `form`, `choice`, `steps`, `url`, `model`, `roots` |
| `change_tools` | adds or removes the tool `change_extra` (`tools/list_changed`) |
| `change_counter` | adds one to `test://counter` (`resources/updated`) |
| `sloppy_tool` | declared badly on purpose, for the Checks tab |
| `sloppy_output_mismatch` | `structuredContent` with a wrong type, a value out of range and a missing member |
| `sloppy_output_missing` | an `outputSchema`, but no `structuredContent` |
| `sloppy_output_remote_ref` | an `outputSchema` that is a `$ref` to another document: it cannot be judged |
| `sloppy_output_unevaluated` | an `outputSchema` with `unevaluatedProperties`; the result is right |
| `sloppy_output_error` | an `outputSchema` and a result with `isError`: nothing to report |

Good to know:

- Log messages are sent only to a call that asks for a level, progress only to one that
  sends a token.
- An `ask_*` tool answers error -32021 to a client that has not declared the capability
  it needs. MCPExplorer declares none yet.
- For error -32602, read `test://greeting/xx/Ann` (an unknown language), or call
  `change_extra` after `change_tools` has removed it.
- `params_optional` has a schema written by hand: the one generated from a Delphi method
  asks for every parameter.

## Resources

| URI | What it is |
|---|---|
| `test://text`, `test://json`, `test://empty` | Markdown, JSON, a text with nothing in it |
| `test://image`, `test://binary` | a PNG, and bytes that are no known format |
| `test://several` | three contents in one resource |
| `test://counter` | the number `change_counter` moves |
| `test://slow` | takes five seconds, and can be cancelled |
| `test://error` | always fails |
| `test://greeting/{language}/{name}` | a template, with completion of the language |
| `test://picture/{width}/{height}` | a template that answers with a PNG of that size |

## Prompts

| Prompt | What it is |
|---|---|
| `simple` | one message, no arguments |
| `arguments` | a required and an optional argument; the values offered for `library` depend on `language` |
| `conversation` | messages of both roles, one of them an image |
| `many_values` | an argument with 250 values: a completion holds 100, and says there are more |
| `error` | always fails |

## Layout

| File | What it is |
|---|---|
| `MCPTestServer.dpr` | the console host: HTTP (Indy) by default, stdio with `-stdio` |
| `TestServer.Config.pas` | the command line and the server definition |
| `TestServer.Tools.pas` | the tools, one class for each prefix |
| `TestServer.Tools.Ask.pas` | the `ask_*` tools |
| `TestServer.Features.pas` | resources, prompts and completions |
| `TestServer.Samples.pas` | makes the PNG, the WAV and the other bytes |
