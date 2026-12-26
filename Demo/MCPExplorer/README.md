# MCPExplorer - VCL client demo

A VCL application built on the MCPConnect client units. It connects to any MCP
server, over Streamable HTTP or by launching a stdio one, and shows what the
server exposes:

| Tab | What it shows |
|---|---|
| Server | name, version, negotiated protocol, handshake, capabilities, extensions, instructions |
| Tools | every tool with its hints, its parameters and its definition as JSON, and a Call tab |
| Resources | resources and resource templates, with URI, MIME type and definition, and a Read tab |
| Prompts | every prompt with its arguments and its definition, and a Get tab |
| Checks | mistakes in what the server declares |
| Traffic | every message sent and received, with the HTTP status and headers or the server's stderr |
| Log | connections, errors and the notifications a server sends on its own |

A tool is called, a resource read and a prompt expanded only when you press Call,
Read or Get. For MRTR, subscriptions and completion see the console demo in
`Demo/MCPClient`.

## Build

Open `MCPExplorer.dproj` (it is also in `Demo/DemoGroup.groupproj`), or from this
folder, with Delphi 13 on the path:

```
msbuild MCPExplorer.dproj /t:Build /p:config=Release /p:platform=Win32
```

The executable lands in `Demo`, next to the demo servers. The project compiles
the client units straight from `..\..\Source`: there is nothing to install.

## Run

**HTTP**: start `MCPServerIndy.exe` and press Start there, then press Connect
here. **Authorization** is a bearer token,
optional, or an **OAuth login**: when the server asks for it, the browser opens and Connect goes
on once you have signed in. The client registers itself if the authorization server lets it;
otherwise type the client id you registered and the address of that server. The login is kept in
`%APPDATA%\MCPExplorer\logins.dat`, encrypted with your Windows account, until **Log out**. Extra
headers go one `Name=Value` per line.

**stdio**: the default command, `MCPServerStdio.exe`, is the demo server in the
same folder. Any other server is a command plus its arguments, one per line and
without quotes, the same three fields an MCP client configuration has:

```
Command      npx
Arguments    -y
             @modelcontextprotocol/server-everything
Environment  NAME=value
```

**Protocol** chooses what the client speaks: `Auto` tries 2026-07-28 first and
falls back to the `initialize` handshake of the older servers.

Above each list, **Filter** keeps the rows that contain what you type, in any column; the
caption then says `Tools (3 of 37)`. The item you were working on stays open.

A tab caption tells how its list went: `Tools (8)`, `Tools (n/a)` when the
server does not implement it, `Tools (error)` when the call failed. One failing
list does not stop the others.

## Profiles

**Save** keeps the connection fields under a name, also while connected; the same name saves
over the old one. Choosing a profile fills the fields, and the last one used is there again at
the next start.

They are in `%APPDATA%\MCPExplorer\MCPExplorer.json`. The bearer token and the values of the
headers and of the environment are encrypted with your Windows account (DPAPI): on another
computer, or for another user, they are blank and have to be typed again. The arguments of a
command are **not** encrypted, so give a secret in the environment. A file that cannot be read
is kept as `MCPExplorer.json.bad`, and the Log tab says what was wrong.

**Import** adds a profile for each server in the configuration of another MCP client:
`claude_desktop_config.json`, `.mcp.json`, or the `mcp.json` of Cursor, LM Studio and VS Code.
A name you already have is left alone, and so is a server of type `sse`, which the client does
not speak. References such as `${API_KEY}` are copied as they are, not replaced; comments in
the file are not accepted.

**Export definitions** writes all that the server declares to one JSON file, spelled as in the
protocol: its info, capabilities and instructions, the tools, resources, templates and prompts.
It is a file to keep or to compare with that of another version. A list that failed is not in it.

## Calling a tool

Select a tool and open its **Call** tab. The arguments can be edited in two ways, and
start from the `inputSchema`: the required parameters, and the optional ones that have
a default.

- **Form** has a field for each parameter: a list for an enum or a boolean, a text box
  for the rest, where an object or an array is typed as JSON. A required one has a `*`.
  A field left blank is not sent, except a required string, which is sent empty.
- **JSON** is the object that is sent. It can hold what the form refuses, such as a value
  of the wrong type; the optional parameters it lacks are named next to the buttons.

They are two views of the same arguments: what you change in one is in the other. Your
changes are kept for each tool until you disconnect; **Reset** starts over.

**Call** runs the tool for real, whatever its hints say. The result shows each content
under its own title, then the `structuredContent`; images and other binaries only as
type and size. A tool that reports a failure (`isError`) is told apart from a call that
failed. **Cancel** stops a call in progress, and the Traffic tab has it all as it
travelled.

When the tool has an `outputSchema`, the `structuredContent` is checked against it (JSON
Schema 2020-12), and the result starts with what does not match, each problem with its path
and the keyword that failed. A missing `structuredContent` is a problem too; a result with
`isError` is not checked. The `format` keyword is ignored. A schema that uses
`unevaluatedProperties` or `$dynamicRef`, or that needs a `$ref` to another document for this
result, is reported as not checked.

Every call asks for progress: when the server reports it, a bar and its message appear
under the buttons, and stay at the last step when the call ends. **Log level** asks the
server for its log messages too, of that severity and up. They show as the tool runs,
and stay below its result: the first 1000, the Traffic tab has the others.
`Demo/MCPServerTest` has tools that do both, and a test for the other features too.

Both are asked for in the `_meta` of the request. An older server is asked for the progress
only: it has no log level for a single request, so the level is off.

The explorer declares no capability to answer a tool that asks for input (MRTR). Such
a tool refuses the call, or does without the answer: one that would ask for a
confirmation may go ahead with none.

## Reading a resource

Select a resource and open its **Read** tab. A template has a row for each
placeholder, and the URI next to the buttons follows as you type; a placeholder left
blank leaves nothing behind (RFC 6570). Each content is shown under its URI, with the
time it may be cached for when the server gives one. Binaries are shown as type and
size, and PNG, JPEG, GIF and BMP images as a preview too.

**Save** writes the content to a file: a binary one decoded, a text one as UTF-8. It
is off for a resource with several contents, which has no single file.

## Getting a prompt

Select a prompt, open its **Get** tab, type the arguments and press **Get**: the
messages come under the role that says each. An argument left blank is not sent, not
even a required one, so you can see how the server refuses it.

What you type is kept for each template and prompt until you disconnect.

## Checks

They run after every connection and refresh, on the lists already loaded: the server
is asked for nothing more. The tab caption counts errors and warnings; double-click a
row to go to the tool, resource or prompt it is about.

| Severity | Examples |
|---|---|
| Error | invalid or duplicate tool name, `inputSchema` missing or not an object, invalid `x-mcp-header`, URI without a scheme, template braces that do not match, a list that failed |
| Warning | no description for a tool, a prompt or a parameter, a required parameter that is not among the properties, a tool both read only and destructive |
| Info | no read-only or destructive hint, no instructions, no MIME type, an older protocol revision |

Whether a tool answers what its `outputSchema` says takes calling it: see
[Calling a tool](#calling-a-tool).

## Traffic

Each row is one event of `TMCPClient.OnTrace`, from the handshake on; the details
show it whole, JSON indented. An answer carries the method it answers and how long
it took. Errors are in red: a JSON-RPC error, a failed tool, an HTTP status from 400
up, a transport failure.

- **Filter** searches the method, the event and the whole text.
- **Save** writes the rows shown as JSON Lines. Credentials in the headers are
  masked, the messages, the URL and stderr are not: look before you share the file.
- The requests of an OAuth login are there too, with the tokens, codes and secrets masked.
- The rows stay after a disconnection, or a connection that failed, until Clear. The
  newest 5000 are kept.

## Where to look

| Unit | What it holds |
|---|---|
| `MCPExplorer.Connection.pas` | the MCP half, with no VCL: `TMCPClient`, the two transports, the four lists, cancellation |
| `MCPExplorer.Form.Main.pas/.dfm` | the UI. Every control is on the form at design time, none is created in code |
| `MCPExplorer.Form.Splash.pas/.dfm` | the splash screen: the main form appears when it closes, by itself or at a click |
| `MCPExplorer.Images.pas/.dfm` | the logos, in a `TImageCollection` that both forms use |
| `MCPExplorer.Frame.ToolForm.pas/.dfm` | the form for the arguments of a tool: it adds a `TfraField` for each parameter |
| `MCPExplorer.Frame.Field.pas/.dfm` | one parameter, designed with its editors: open it to change how every field looks |
| `MCPExplorer.ToolFields.pas` | how each parameter is edited and converted, with no VCL |
| `MCPExplorer.JSONFile.pas` | a class that is a JSON file: Neon reads and writes its fields, with no VCL |
| `MCPExplorer.Config.pas` | the profiles, a `TJSONFile` |
| `MCPExplorer.ClientConfig.pas` | the servers of another MCP client, a `TJSONFile` |
| `MCPExplorer.Definitions.pas` | the exported definitions, a `TJSONFile` |
| `MCPExplorer.Secrets.pas` | a Neon custom serializer that encrypts a member with DPAPI (`TMCPDataProtection`) |
| `MCPExplorer.Describe.pas` | turns a tool, a resource or a prompt into text |
| `MCPExplorer.CallEvents.pas` | the progress and the log messages of a call as text, with no VCL |
| `MCPExplorer.Content.pas` | turns contents, prompt messages and errors into text, with no VCL |
| `MCPExplorer.ToolCall.pas` | the arguments and the result of a tool call as text, with no VCL |
| `MCPExplorer.ResultCheck.pas` | what `TMCPResultCheck` found in a result, as text, with no VCL |
| `MCPExplorer.Checks.pas` | the checks, with no VCL: one method per kind of item |
| `MCPExplorer.Traffic.pas` | the traffic log, with no VCL: pairs answers to requests, filters, saves |

Calls to the server block, so the form runs them on a worker thread (`RunWork`)
and touches the lists only when no work is running. Cancel stops the call in
progress with `TMCPClient.Cancel`. The trace arrives on the threads that send and
read, and reaches the form with `TThread.Queue`.
