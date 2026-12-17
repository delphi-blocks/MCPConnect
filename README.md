<p align="center">
  <img src="logo-white.png" alt="MCPConnect" width="400" height="400" />
</p>

# 🔌 MCPConnect: A Delphi MCP Server Library

**A powerful, attribute-driven framework for building Model Context Protocol (MCP) Servers in Delphi.**

> [!NOTE]
> Support for the MCP specification version **2026-07-28** is under development in the [`feature/mcp-2026-07-28`](https://github.com/delphi-blocks/MCPConnect/tree/feature/mcp-2026-07-28) branch. The protocol entity layer is complete there — discovery, completion, elicitation schemas, subscriptions, notifications, MRTR and the new error codes. Over Streamable HTTP, `subscriptions/listen` now holds its SSE stream open and delivers list-changed and resource-updated notifications as they happen; stdio streaming is still to follow. That revision is stateless: the `initialize` handshake and `Mcp-Session-Id` sessions have been removed from that branch, along with SSE resumption over HTTP GET.

## Getting Started

MCPConnect requires **Delphi 11 Alexandria or newer** (tested on 11, 12 and 13) and five dependencies: [Delphi-JRPC](https://github.com/delphi-blocks/Delphi-JRPC) (JSON-RPC 2.0 layer), [Neon](https://github.com/paolo-rossi/delphi-neon) (serialization), [Logify](https://github.com/delphi-blocks/Logify) (logging), [JOSE-JWT](https://github.com/paolo-rossi/delphi-jose-jwt) (JWT validation) and [WalKey](https://github.com/delphi-blocks/WalKey) (key-value storage).

### Manual installation

The dependencies live in the `Libs` folder of the MCPConnect repository, each in its own subfolder:

```
MCPConnect
└── Libs
    ├── Logify	  (Logify)
    ├── JRPC      (Delphi-JRPC)
    ├── Neon	  (delphi-neon)
    ├── JWT       (delphi-jose-jwt)
    └── WalKey    (WalKey)
```

Clone MCPConnect, then clone the dependencies into `Libs` using exactly these folder names:

```bash
git clone https://github.com/delphi-blocks/MCPConnect
git clone https://github.com/delphi-blocks/Logify ./MCPConnect/Libs/Logify
git clone https://github.com/delphi-blocks/Delphi-JRPC ./MCPConnect/Libs/JRPC
git clone https://github.com/paolo-rossi/delphi-neon ./MCPConnect/Libs/Neon
git clone https://github.com/paolo-rossi/delphi-jose-jwt ./MCPConnect/Libs/JWT
git clone https://github.com/delphi-blocks/WalKey ./MCPConnect/Libs/WalKey
```

### Installation with Blocks

MCPConnect is also available through [Blocks](https://blocks.delphiblocks.dev/), the Delphi package manager, which downloads and wires up the dependencies for you:

```bash
winget install DelphiBlocks.Blocks
blocks init
blocks install delphi-blocks.mcpconnect
```

For the detailed instructions (package installation, search paths, IDE setup) please follow the documentation at [mcpconnect.delphiblocks.dev](https://mcpconnect.delphiblocks.dev/)!

-----

## ✨ What is MCP?

The Model Context Protocol (MCP) is an open standard for connecting large language models (LLMs) to external tools and data.

It enables AI models to go beyond their training data by accessing new information, performing actions, and interacting with tools and databases.

With MCP servers you can:
* Provide functionality through `Tools` (used to execute code or otherwise produce a side effect)
* Expose data through `Resources` (used to load information into the LLM’s context)
* Define interaction through `Prompts` (reusable templates for LLM interactions)

## ⚡ Highlights

**Delphi MCP Connect (MCPConnect)** is a lightweight yet robust framework designed to drastically simplify the creation of **Model Context Protocol (MCP) Servers** using Embarcadero Delphi. By leveraging the power of **Attributes**, the framework allows developers to re-use existing business logic and standard Delphi classes, turning them into protocol-aware server components with minimal boilerplate code.
MCPConnect handles the serialization, routing, and context management required for the server-side implementation of the MCP protocol.

- 🛡️**Type safety** - Define your tool arguments as native delphi class or records, have mcp-connect handle the rest.
- 🚛 **Transports** - Built-in HTTP (WebBroker, Indy) and STDIO transports for both stateless and persistent connections.
- 🔐 **OAuth 2.1** — Built-in support for OAuth 2.1 bearer-token authentication following the MCP Authorization specification, with pluggable token validators, JWKS key management, and a metadata proxy for providers that don't fully advertise PKCE support.
- ⚡ **Low boilerplate** - mcp-connect generates all the MCP endpoints for you apart from your tools, prompts and resources.
- 🗄️ **Storage and response caching** — one key-value store (in memory, on disk, or any [WalKey](https://github.com/delphi-blocks/WalKey) store such as NATS) shared by the library and your tools. A tool keeps Delphi records in it through a `[Context] TMCPStorage` field, and the server can answer `server/discover` and the tool, resource and prompt lists straight from it. See [Docs/storage.md](Docs/storage.md).
- 🙋 **Ask the user mid-call** — a tool, resource or prompt can answer with a question instead of a result (MCP's multi round-trip requests). Declare a Delphi record, ask for it, and read the answer back into the same record when the client retries: the form the user sees is generated from its RTTI. See [Docs/response.md](Docs/response.md).

-----

## 💡 Usage Example

Creating an MCP-enabled service is as simple as adding the required attributes to a standard Delphi class and methods.

Register the class (the **Model**) and use the **`[McpTool]`** attribute for the methods (the **Tools** or actions).

```delphi
unit Demo.HelpDeskService;

interface

uses
  System.SysUtils, 
  MCPConnect.MCP.Attributes;

type
  THelpDeskService = class
  public
    // This method is published as an MCP tool
    [McpTool('doclist', 'List all the available documents')]
    function ListDocument(
      [McpParam('category', 'Document Category')] const ACategory: string
    ): TContentList;
    
    // This method is NOT exposed because it lacks the [McpTool] attribute
    procedure InternalStuff;
  end;
```

A tool usually answers with a plain value, but sometimes it has to say something else: that the arguments were wrong, or that it needs the user to confirm first. Declare the return type as **`TMCPResponse<T>`** and the method keeps saying what it normally answers, while each path picks what to send:

```delphi
uses
  MCPConnect.MCP.Types.Tools,  // TCallToolRequestParams
  MCPConnect.MCP.Response;     // TMCPResponse, TMCPInput, TCallToolReply

type
  THelpDeskService = class
  private
    // The request's params, where the user's answers arrive on the retry
    [Context] FParams: TCallToolRequestParams;
  public
    [McpTool('delete_doc', 'Delete a document', 'destructive')]
    function DeleteDocument([McpParam('id', 'Document ID')] const AId: Integer): TMCPResponse<string>;
  end;

function THelpDeskService.DeleteDocument(const AId: Integer): TMCPResponse<string>;
begin
  if not DocumentExists(AId) then
    // A tool error the model reads (isError: true), not a protocol error
    Exit(TMCPResponse<string>.Ready(TCallToolReply.Fail('No such document')));

  if not FParams.InputResponses.Confirmed('delete') then
    // Ask the user, and come back when the client retries with the answer
    Exit(TMCPResponse<string>.Needs(
      TMCPInput.New.Confirm('delete', Format('Delete document #%d?', [AId]))));

  RemoveDocument(AId);
  Result := TMCPResponse<string>.Ok('Document deleted');  // the normal answer
end;
```

The box never reaches the client: the server opens it as soon as the method returns. `TCallToolReply` also builds one-item answers (`Text`, `Image`, `Audio`, `Blob`, `Link`), and [Docs/response.md](Docs/response.md) covers the whole unit — forms generated from a Delphi record, reading the answers back, and carrying state between the two calls. A real destructive tool should also carry the document id in the `requestState` and check it on the retry, so that a "yes" given for one document cannot delete another: `Demo/MCPServer/MCPServer.Tools.Mrtr.pas` (`delete_task`) shows how.

Give the server a store, and a cache on top of it, in one more configuration section:

```delphi
uses
  MCPConnect.Configuration.Storage;

FServer.Plugin.Configure<IStorageConfig>
  .UseFileTree(ChangeFileExt(ParamStr(0), '.storage'))  // a folder of its own
  .EnableResponseCaching
.ApplyConfig;
```

-----

## 🤖 Claude Code Plugin

A [Claude Code](https://claude.com/claude-code) plugin for MCPConnect is available from the [delphi-blocks/claude-plugins](https://github.com/delphi-blocks/claude-plugins) marketplace. Installing it teaches Claude Code how MCPConnect actually works — transports, attributes, the fluent configuration, notifications and OAuth — so it can scaffold a new server or add tools, resources and prompts to an existing one without you pasting the API in every time.

```
/plugin marketplace add delphi-blocks/claude-plugins
/plugin install mcpconnect@delphi-blocks
```

The skill activates on its own whenever you are working with MCPConnect.

-----

## 🤝 Contributing

We welcome contributions\! If you have suggestions, bug reports, or want to contribute code, please:

1.  Fork the repository.
2.  Create a new branch (`git checkout -b feature/AmazingFeature`).
3.  Commit your changes (`git commit -m 'Add some AmazingFeature'`).
4.  Push to the branch (`git push origin feature/AmazingFeature`).
5.  Open a **Pull Request**.

-----

## 📄 License

Distributed under the **MIT License**. See `LICENSE` for more information.
