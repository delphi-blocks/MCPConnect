# WebMCP in MCPConnect

How a tool offered to the browser's agent through WebMCP reaches the Delphi MCP server, and how the
page learns what the agent did.

## How a tool call reaches the server

WebMCP is a browser API with no wire protocol: nothing reaches the server unless the page's JavaScript
sends it. In MCPConnect's bridge (`MCPConnect.WebMCP`, script served as `/webmcp.js`), each registered
tool's `execute` sends an ordinary MCP `tools/call` to the site's own `/mcp` endpoint.

```
browser agent
  └─ document.modelContext.executeTool(tool, args)       (browser, WebMCP API)
       └─ tool.execute(args)  — /webmcp.js, in the page
            └─ fetch POST /mcp  {jsonrpc, method:"tools/call", params:{name, arguments}}
               same origin, credentials: "same-origin"  → page cookies travel with it
                 └─ transport (WebBroker / Indy)
                      └─ TJRPCServer → auth / origin / session checks → tools/call → invoker
                           └─ your [McpTool] Delphi method
            ← JSON-RPC result (content, isError) — returned as is to the agent
```

On the 2026-07-28 branch the script also sends the stateless request contract (`_meta`, `Mcp-Method`,
`Mcp-Name`). On `main` (2025 protocol) it sends `MCP-Protocol-Version`, and performs `initialize` +
`notifications/initialized` by itself only if the server answers 400/404 because it wants a session.

### Why reuse `/mcp` rather than a separate API

- **One tool model.** The same `[McpTool]` serves Claude Desktop, any other MCP client, and the
  browser agent.
- **Everything on the endpoint applies.** Authorization, header validation, sessions, middleware and
  metrics all run, with no second code path to secure.
- **The tool list in the page is advisory.** Hiding a tool from a page does not stop anyone who can
  reach `/mcp`. Access control belongs on `tools/call`.

### Design consequences

1. **Same origin is assumed.** Page and `/mcp` share a host, so there is no CORS and the default
   origin check passes. A page on another domain would need CORS with credentials, which is
   deliberately not the default.
2. **The caller is identified by what the browser sends automatically: cookies.** The DelphiDay demo
   uses a cookie (`dd_visitor`; an MCP session on `main`). A `/mcp` protected only by OAuth bearer
   tokens will not work from the bridge, because the page has no token to attach: use cookie-based
   auth (`TAuthTokenLocation.Cookie`), or have the bridge obtain a token from the page.
   `TMCPTransportRequest.GetCookie` must find a cookie wherever it is in the header (fixed: a browser
   holding several cookies for the host sends `a=1; name=value`).
3. **Some tools do not need the server.** A tool such as "fill this form" can be pure page JavaScript
   registered with `registerTool`. The bridge only covers server tools; a page can mix both.
4. **The agent can trigger anything a tool can do, prompt-injected or not.** Treat destructive tools
   as needing a human step (in the demo, `place_order` only prepares the order; the visitor presses
   *Confirm purchase*).

### Gaps in the current bridge

- **Elicitation.** A tool can't ask the user for input partway through a call made from the page
  (on the 2026-07-28 branch, an MRTR `input_required` result is rejected). The natural mapping is
  WebMCP's user-interaction hook: the browser asks the user and the script sends the answer back.
- **Streaming.** Progress, logs and cancellation are not forwarded. The script asks for plain JSON;
  on `main` it reads only the last message of an event stream.

## Events: telling the page what a tool did

After every tool call `/webmcp.js` dispatches one event on `document`:

| Event | When | `event.detail` |
|---|---|---|
| `mcp:toolresult` | the server answered, including a tool that reported a failure | `name`, `arguments`, `result` (the MCP result as is), `isError` |
| `mcp:toolerror` | the call itself failed (network, HTTP or JSON-RPC error) | `name`, `arguments`, `message` |

```js
document.addEventListener("mcp:toolresult", e => {
  if (!e.detail.isError) refreshCart();
});
```

The result returned to the agent is unchanged, and a listener that throws is reported by the browser,
never seen by the agent.

The DelphiDay demo's layout uses `mcp:toolresult` instead of polling: it re-fetches the page and swaps
in `#live`. A refresh waits while the visitor is typing in a field, and calls in quick succession are
merged (an event during a refresh triggers one more at the end).

### Verified in Chrome (real WebMCP), both branches

| Check | `main` | `feature/mcp-2026-07-28` |
|---|---|---|
| Requests in 6 s idle | 0 | 0 |
| Successful call | `mcp:toolresult`, `isError: false` | same |
| Refused call | `isError: true` ("already in the schedule") | `isError: true` (overlap) |
| Page requests per call | 1 refresh | 1 refresh |
