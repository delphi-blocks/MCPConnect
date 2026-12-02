# WebMCP + MCP server vs a REST server

Why a site built with MCPConnect and WebStencils, offering its tools through WebMCP and `/mcp`, makes
sense compared to a REST server.

The key is who uses the interface. A REST API is written for developers, who read the docs and write
client code. An MCP endpoint is written for agents, which find the tools and call them while running,
with no client code at all. Your site has three kinds of user, and two of them are agents.

## One implementation, three kinds of user

```
                          ┌─ human ─────────── WebStencils HTML pages
Delphi app                │
(WebStencils + MCPConnect)├─ browser agent ── WebMCP → /webmcp.js → POST /mcp
                          │
                          └─ external agent ── Claude Desktop / any MCP client → /mcp
```

Each `[McpTool]` method is written once. It serves Claude Desktop and the agent inside the visitor's
browser, and the WebStencils pages show the same data to the human.

Here's what the REST version of that needs:

- **The REST endpoints.**
- **An MCP layer for external agents.** Someone has to write it, either by hand or by converting
  OpenAPI, and that conversion loses detail.
- **Page JavaScript that wraps each endpoint as a WebMCP tool.** The names, descriptions and JSON
  schemas get copied by hand into JS.

That's three places to describe the same operation and three code paths to secure. They will drift
apart.

## Why it matters for WebMCP

WebMCP lets the browser's agent call **structured tools** instead of reading the page and clicking
around in it. Nothing in WebMCP reaches the server unless page JS sends it. With MCPConnect,
`/webmcp.js` builds the tool list from `tools/list` and turns every `execute` into a normal
`tools/call` to the site's own `/mcp`. That gives you:

- **No duplicated schemas.** Schemas, descriptions and annotations come from your Delphi types through
  Neon.
- **The agent acts as the visitor.** The call goes to the same origin with
  `credentials: "same-origin"`, so the visitor's cookies identify them. There's no separate token
  handling and no CORS.
- **The human sees what the agent did.** `mcp:toolresult` fires and the WebStencils fragment
  re-renders from the server's state. Because the pages are server-rendered, there's no SPA whose
  client-side state you'd have to keep in sync with the backend.

## What MCP gives you that REST would have to reinvent

- **Discovery:** `server/discover` and `tools/list`, with descriptions written for an LLM.
- **Hints to the agent:** annotations such as `readonly`, `destructive` and `idempotent` affect how
  careful the agent is.
- **Typed results:** structured output with an `outputSchema`.
- **Asking the user mid-call:** MRTR/elicitation lets a tool ask for missing input partway through
  ("which date?").
- **Long-running calls:** progress, logs and cancellation.
- **One security path:** OAuth or cookie auth, header and `_meta` validation, the middleware chain and
  metrics all apply once, on one endpoint.

REST could carry all of this, but only as your own conventions, which no agent knows about.

## The point that also holds for REST

The tool list shown in the page is only advisory. Hiding a tool from a page doesn't stop anyone who
can reach `/mcp`, so access control belongs on `tools/call`, exactly as it would on a REST endpoint.
Destructive tools still need a human step. In the demo, `place_order` only prepares the order and the
visitor presses *Confirm purchase*.

## Security: tokens, cookies and what the agent can do

Short version: for the browser agent, use HttpOnly cookies. For external agents, use bearer tokens or
OAuth. The real decision is whether those two share one `/mcp` endpoint or get one each.

### Who is calling: cookies in the browser, tokens outside

**Browser agent (WebMCP):** the agent calls a tool through `/webmcp.js`, which does
`fetch("/mcp", { credentials: "same-origin" })`. The agent never sees or holds a credential. It acts as
whoever is logged in to the page, so it can do exactly what the visitor can do and nothing more. That's
the right model: the agent is the visitor's assistant, not a separate principal.

- The cookie should be **HttpOnly** so page JS, including an injected script, can't read it.
  `TMCPTransportResponse.SetCookie` already writes `HttpOnly; SameSite=Strict` (plus `Secure` unless
  turned off), and the demo's `dd_visitor` uses `HttpOnly; SameSite=Lax`.
- Server side, `IAuthTokenConfig` with `TAuthTokenLocation.Cookie` reads it, or a tool reads it
  directly as DelphiDay does with `FRequest.GetCookie(VISITOR_COOKIE)`.
- **Don't put a bearer token in the page** (localStorage, a JS variable) just to make the bridge work.
  Any XSS can steal it and use it from anywhere, for its full lifetime. A stolen HttpOnly cookie can't
  be carried off that way.

**External agents (Claude Desktop, MCP clients):** these have no browser and no cookies. They use
`Authorization: Bearer`, either a static token (`IAuthTokenConfig`) or OAuth 2.1 (`IOAuthConfig`, with
the asymmetric-only and issuer-match rules from `OAuth-Review.md`). That's the normal MCP path.

### The catch: OAuth and cookies don't mix on one endpoint

With `IOAuthConfig` enabled, the OAuth middleware answers **401 to any request without a bearer
token** (`MCPConnect.MCP.Middleware.OAuth.pas`). It doesn't look at cookies, so the browser bridge
stops working. `IAuthTokenConfig` also takes **one** location: Bearer, Cookie or Header.

| Option | How | When |
|---|---|---|
| **A. Two endpoints, one set of tools** | `/mcp` with OAuth for external agents; a second `TMCPServer` at e.g. `/webmcp` with cookie auth for the page. Both register the same tool classes. | Recommended when external agents need real OAuth. Each endpoint has one clear auth rule. |
| **B. Cookie only** | One `/mcp`, cookie auth | The site is only used from the browser |
| **C. Custom middleware** | Accept a bearer token *or* a valid session cookie | Possible, but it's new security code to write and maintain |

### CSRF: the real risk with cookies

Cookies are sent automatically, so the question is whether **another site** can make the visitor's
browser call your `/mcp`. Three layers stop it, and all three are already there:

1. **Origin check:** `SetOriginPolicy(SameOrigin)` is the default. A cross-site `fetch` or form POST
   carries the attacker's `Origin` and gets **403** (`TCORSMiddleware`). Same origin and loopback pass,
   and so do requests with no `Origin` header, which only non-browser clients send.
2. **Required custom headers:** with `SetHeaderValidation(Strict)` (the default), a `tools/call` must
   carry `Mcp-Method`/`Mcp-Name`. A plain HTML form can't set custom headers. `fetch` can, but only
   after a CORS preflight, which a cross-origin caller won't pass.
3. **SameSite:** `Lax` or `Strict` cookies aren't sent on a cross-site POST in the first place.

**Don't weaken these for the WebMCP site.** Keep `SameOrigin`, don't add a wildcard
`SetAllowedOrigins`, and keep header validation at `Strict`. If you ever serve the page from a
different host than `/mcp`, you need CORS with credentials and an exact origin allowlist. That's
deliberately not the default.

One small hardening point: the server doesn't check the request's `Content-Type`. That's covered by the
two header checks above. Refusing anything that isn't `application/json` with 415 would just be belt
and braces.

### Prompt injection: the risk REST doesn't have

The page may contain content written by other people (comments, product descriptions, talk abstracts).
That text can steer the agent, and the agent then calls tools **with the visitor's cookie**. CSRF
defenses don't help here, because the request is genuinely same-origin. So:

- **Authorize on the server for every `tools/call`.** The tool list shown in the page is only advisory.
- **Destructive or costly actions need a human step outside the agent's reach.** DelphiDay does this
  with `place_order` → *Confirm purchase*. When the bridge supports MRTR/elicitation, the browser's
  user-interaction hook can do this in-band.
- **Mark tools honestly** as `readonly` or `destructive`, so agents know to ask before acting.
- **Use narrow tools.** A tool that does one specific thing is much safer to hand an agent than a
  general one like `execute_sql` or `update_any_field`.

### Compared with REST

None of this is easier with REST. A REST backend called from a browser has the same cookie-vs-token
decision and the same CSRF defenses. If you expose it to the browser agent, it has the same
prompt-injection exposure. The difference is that MCPConnect already has the defenses on by default
(Origin policy, required headers, HttpOnly/SameSite cookies, fail-closed OAuth), and they apply in one
place. With REST plus an MCP wrapper plus page JS, you'd configure them on every path separately.

## When REST is still the better choice

- **Clients that aren't agents:** mobile apps, B2B integrations, other systems. They expect REST or
  OpenAPI, and MCP's "describe yourself to an LLM" adds nothing for them.
- **HTTP caching and CDNs:** MCP sends everything as POST, while REST GETs cache naturally.
- **Maturity:** WebMCP is still an early browser API, and the current bridge doesn't support
  MRTR/elicitation or forward progress events (see `webmcp.md`, "Gaps in the current bridge").

It doesn't have to be one or the other. MCPConnect's tool classes are plain Delphi classes, so the
same business logic can sit behind a REST endpoint as well if a non-agent client needs one. The case
for the WebMCP + MCP site is that **agents are the main users**, and the agent in the browser and the
agents outside it then share one description, one endpoint and one security model.
