# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What this is

MCPConnect is a Delphi (Object Pascal) library for building MCP (Model Context Protocol) servers. Plain Delphi classes become MCP tools, resources, templates and prompts through attributes (`[McpTool]`, `[McpParam]`, `[McpResource]`, `[McpTemplate]`, `[McpAppUI]`, `[McpPrompt]`, `[McpScope]`, `[Context]`). Public docs: https://mcpconnect.delphiblocks.dev/. Notes in this repo: `Docs/oauth.md`, `Docs/webmcp.md`, `Docs/webmcp-vs-rest.md`. The official MCP JSON schemas, one per spec version, are in `Docs/mcp-schemas/`. Support for spec 2026-07-28 is being built on the `feature/mcp-2026-07-28` branch.

## Dependencies

Third-party libraries are cloned into `Libs/` and are git-ignored (see `Libs/README.md`):

- `Libs/Neon`: JSON serialization (delphi-neon). All JSON goes through it.
- `Libs/Logify`: logging.
- `Libs/JWT`: delphi-jose-jwt. Only `MCPConnect.Security.Token.JOSE` needs it. Remove `{$DEFINE DELPHI_JOSE_JWT}` from `Source/MCPConnect.inc` to build without it.

Projects add `..\..\Source;..\..\Libs\Neon\Source;..\..\Libs\Logify\Source;..\..\Libs\JWT\Source\JOSE;..\..\Libs\JWT\Source\Common` to their search path. `Libs/JRPC` and `Libs/WalKey` are separate libraries with their own CLAUDE.md files. MCPConnect does not use them.

## Build and test

Use the `delphi-tools` MCP tools (`compile`, `run_tests`, `get_project_info`, `list_group_projects`) rather than msbuild or dcc from a shell. Delphi 12 and Delphi 13 are the targets. Version-dependent features are switched on by `HAS_*` defines in `Source/MCPConnect.inc` (for example `HAS_WEBBROKER_REQUEST_HEADERS` from 13.0 and `HAS_WEBBROKER_SSE` from 13.1).

- Packages: `Packages/11AndLater/MCPConnectGroup.groupproj` builds `MCPConnect` (runtime), `MCPConnectVCL` (VCL content writers) and `MCPConnectDesign` (IDE wizards, under `Source/Design`).
- Unit tests (DUnitX): `Tests/UnitTest/MCPConnect.Tests.Framework.dproj`.
  - From a shell: `Tests/UnitTest/MCPConnect.Tests.Build.130.bat` (Delphi 13) or `...Build.120.bat` (Delphi 12). These run msbuild with `DCC_Define=CI` in Release/Win32 and then run the exe.
  - In the **Debug** config the runner opens the DUnitX VCL GUI instead of the console. Use Release, or define `CI`, for non-interactive runs.
  - To run one fixture or test, pass the DUnitX option to the exe: `MCPConnect.Tests.Framework.exe --run:MCPConnect.Tests.MCP.Tools` (a unit, fixture or full test name).
  - A new test unit must be added to the `uses` clause of `MCPConnect.Tests.Framework.dpr`, or its fixtures are never registered. `MCPConnect.Tests.MCP.Invoker.pas` is on disk but is not in the runner right now.
- Other test apps are in `Tests/MCPTestGroup.groupproj`: a console Indy server, a VCL JRPC server and test forms.
- Demos are in `Demo/DemoGroup.groupproj`. One server definition (`Demo/MCPServerSimple/MCPServer.*.pas`) is hosted over Stdio, Indy, WebBroker and as a Windows service. There are also session, OAuth, WebMCP and C++Builder demos.

## Architecture

The library has two layers. A generic JSON-RPC engine (`MCPConnect.JRPC.*`) sits at the bottom, and MCP is implemented as JSON-RPC API classes on top of it.

**JSON-RPC core** (`MCPConnect.JRPC.Core`, `.Invoker`, `.Server`, `.Classes`)
- Classes carrying `[JRPC('name')]` are registered in the `TJRPCRegistry.Instance` singleton, usually in a unit's `initialization` section. A method's name is the class prefix plus the method attribute, so `[JRPC('tools')]` with `[JRPC('call')]` gives `tools/call`. `[JRPCNotification]` marks a notification.
- `TJRPCInvoker` creates the API instance for each request, deserializes params with Neon, and injects fields marked `[Context]` from `TJRPCContext`. Injected values include `TJRPCContext`, `TMCPConfig`/`IMCPConfig`, the session and `IGarbageCollector`.
- `TJRPCServer` (a `TComponent`) is the application object the transports dispatch to.

**Configuration** (`MCPConnect.Configuration.*`)
- Configuration is a fluent "plugin" model: `AServer.Plugin.Configure<IMCPConfig>.Server...BackToMCP.Tools.RegisterClass(...).BackToMCP.ApplyConfig`. Each config interface (`IMCPConfig`, `IAuthTokenConfig`, the session and Neon configs) has a `TJRPCConfiguration` implementation, looked up by GUID in `TJRPCConfigClassRegistry`.
- `Configuration.MCP` is the largest unit. It holds the tool, resource, template and prompt registries and the server, security (CORS, origins), writer and WebMCP settings. Registering a class scans it with RTTI for the MCP attributes.

**MCP layer** (`MCPConnect.MCP.*`)
- `MCP.Server.Api` contains the protocol endpoints as JRPC classes: `initialize`, `tools/*`, `resources/*`, `prompts/*`, `notifications/*`, `logging`, `ping`. Capabilities in `initialize` are derived from which registries are non-empty.
- `MCP.Invoker` (`TMCPToolInvoker`, resource, template and prompt invokers) calls the user's attributed methods. It maps JSON arguments onto `[McpParam]` parameters, or onto a whole record or class argument, and turns return values into MCP content.
- `MCP.Types` contains the protocol DTOs, serialized by Neon. `MCP.Tools`, `.Resources` and `.Prompts` handle input-schema generation and metadata. `MCP.Authorization` handles `[McpScope]` checks.
- `Content.Writers` (with RTL and VCL variants) is a pluggable registry that converts arbitrary return types (streams, string lists, images) into MCP content. Writers are registered through `.Server.RegisterWriter(...)`.

**Transports** (`MCPConnect.Transport.*`)
- `Transport.Base` holds the shared HTTP logic for all hosts in `TMCPTransportHandler`: Streamable HTTP, SSE, Accept/media-type negotiation, CORS and origin checks, the OAuth 2.1 bearer gate, protected-resource metadata, and the metadata proxy cache. The hosts are thin adapters that map their request and response onto `TMCPTransportRequest`/`TMCPTransportResponse`:
  - `TJRPCIndyServer` (Indy)
  - `TJRPCDispatcher` (WebBroker, an `IWebDispatch` component on a web module)
  - `TJRPCStdioServer` (one JSON message per line on stdin/stdout, no auth). On Stdio, anything written to stdout that is not protocol corrupts the stream. Write diagnostics to `ErrOutput` or to Logify.
- A transport-specific change normally belongs in `Transport.Base` so that every host gets it.

**Sessions and security**
- `Session.Core` handles stateful sessions (`Mcp-Session-Id`), custom session data, expiry and cleanup, and server-to-client notifications.
- `Security.Token` (token validators, `TMCPAccessToken` identity), `Security.Jwks` (JWKS fetching and caching) and `Security.Token.JOSE` (signature verification) back `Configuration.Auth` (`IAuthTokenConfig`, OAuth settings).

**WebMCP** (`MCPConnect.WebMCP`)
- Tools tagged `webmcp` can be offered to the browser's built-in agent on pages the server renders. Calls go back through the `/mcp` endpoint with the visitor's session. See `Docs/webmcp.md`.

## Conventions

- Units are named `MCPConnect.<Area>.<Name>.pas` and include `MCPConnect.inc`. Each starts with the standard MIT header block (authors Paolo Rossi and Luca Minuti).
- Sources mix UTF-8 with BOM and other encodings. Check a file's encoding with `delphi-tools` `check_encoding` before editing it, and keep that encoding.
- A new source unit has to be added to `Packages/11AndLater/MCPConnect.dpk`/`.dproj` and, if tests use it, to the test `.dpr`/`.dproj`. Demos and tests reference units by relative path (`in '..\..\Source\...'`), not through the package.
- Release notes go in `RELEASE-NOTES-<version>.md` at the repo root. `Articles/` contains article drafts and is not code.
