# MCPExplorer - VCL client demo

A VCL application built on the MCPConnect client units. It connects to any MCP
server, over Streamable HTTP or by launching a stdio one, and shows what the
server exposes:

| Tab | What it shows |
|---|---|
| Server | name, version, negotiated protocol, handshake, capabilities, extensions, instructions |
| Tools | every tool with its hints, its parameters and its definition as JSON |
| Resources | resources and resource templates, with URI, MIME type and definition |
| Prompts | every prompt with its arguments and its definition |
| Log | connections, errors and the notifications a server sends on its own |

It only discovers and lists: no tool is called, no resource is read. For those,
and for MRTR and subscriptions, see the console demo in `Demo/MCPClient`.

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
here. The bearer token is optional; extra headers go one `Name=Value` per line.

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

A tab caption tells how its list went: `Tools (8)`, `Tools (n/a)` when the
server does not implement it, `Tools (error)` when the call failed. One failing
list does not stop the others.

## Where to look

| Unit | What it holds |
|---|---|
| `MCPExplorer.Connection.pas` | the MCP half, with no VCL: `TMCPClient`, the two transports, the four lists, cancellation |
| `MCPExplorer.Form.Main.pas/.dfm` | the UI. Every control is on the form at design time, none is created in code |
| `MCPExplorer.Describe.pas` | turns a tool, a resource or a prompt into text |

Calls to the server block, so the form runs them on a worker thread (`RunWork`)
and touches the lists only when no work is running. Cancel stops the call in
progress with `TMCPClient.Cancel`.
