# MCPClient - console client demo

A console MCP client built on the MCPConnect client units. It connects to a
2026-07-28 server, walks the client API and prints what comes back:

- `server/discover` (server name, version, protocol, instructions)
- paged `tools/list`, `resources/list`, `resources/templates/list`, `prompts/list`
- a typed `tools/call` (`TCallToolResult`, with every content shape)
- `resources/read` (`TTextResourceContents` / `TBlobResourceContents`)
- `prompts/get` (`TPromptMessage<T>` messages)
- MRTR: `OnElicitation`, `OnSampling` and `OnRoots` answer the server's requests
- over HTTP, a `subscriptions/listen` stream (`IMCPSubscription`)
- OAuth: `TMCPOAuthAuthorizer` signs the user in with the browser

It replaces the earlier raw-RTL client that used to live in this folder: that
one showed the wire format with no MCPConnect units, this one shows the new
classes. `Demo/api` still has the raw requests.

## Build

From this folder, with Delphi 13 on the path:

```
msbuild MCPClient.dproj /t:Build /p:config=Release /p:platform=Win32
```

or open `MCPClient.dproj` in the IDE. The executable lands in
`Win32\Release\MCPClient.exe`. The project compiles the client units straight
from `..\..\Source`, so there is nothing to install.

## Run

Against the Indy demo server (it answers on every path, `/mcp` included):

```
MCPServerIndy.exe
MCPClient.exe
```

Against the stdio demo server:

```
MCPClient.exe --stdio "..\MCPServerStdio.exe"
```

The default is a tour: list everything, read the first resource, get the first
prompt, then call `list_tasks` (or the first tool that takes no required
arguments). Each section prints the typed result the client produced.

## Options

```
--http URL          MCP endpoint (default http://localhost:8080/mcp)
--stdio COMMAND     launch COMMAND and speak MCP on its stdin/stdout
--token TOKEN       bearer token for HTTP
--login             sign in with the browser when the server asks for it
--client-id ID      the client id registered by hand
--issuer URL        the authorization server --client-id belongs to
--client-secret S   its secret, if it has one
--client-metadata U https URL of a client metadata document
--store FILE        keep the login in FILE, encrypted for this Windows user
--redirect-host H   127.0.0.1 (default) or localhost
--redirect-port N   port of the redirect URI (default: any free one)
--list              only list tools/resources/prompts, then stop
--read URI          read a resource (default: the first one listed)
--call NAME         call a tool
--args JSON         arguments for --call
--args-file FILE    read the arguments from a JSON file (handy on the shell)
--prompt NAME       get a prompt (default: the first one listed)
--prompt-args JSON  arguments for --prompt
--listen SECONDS    open a subscriptions/listen stream and report
--help              usage
```

Examples:

```
MCPClient.exe --call add_task --args "{\"title\":\"Try the demo\"}"
MCPClient.exe --call add_task --args-file add.json
MCPClient.exe --prompt weekly-review --prompt-args "{\"focus_area\":\"work\"}"
MCPClient.exe --read "text://todo/summary"
MCPClient.exe --listen 10
```

## Signing in with OAuth

`CreateAuthorizer` in `MCPClient.dpr` is all the code it takes. To see it you
need a server protected with OAuth, such as `Demo/MCPServerOAuth`, and an
authorization server:

1. If the authorization server allows dynamic registration, there is nothing to
   do: the client registers itself, and `--login` alone is enough. Otherwise
   register a public (native) client with the redirect URI
   `http://127.0.0.1/callback`. If the authorization server compares the port,
   register one, e.g. `http://127.0.0.1:8765/callback`, and pass
   `--redirect-port 8765`. If it wants `localhost`, pass
   `--redirect-host localhost`.
2. Set up `MCPServerOAuth` with a `.env` file in its working directory:

   ```
   OIDC_MCP_SERVER=http://localhost:8080/mcp
   OIDC_AUTH_SERVER=https://auth.example.com
   OIDC_TOKEN_ISSUER=https://auth.example.com
   ```

   The client asks for the scopes this server advertises, which include
   `<OIDC_MCP_SERVER>/access_as_user`: the authorization server has to know
   them, or change the list in `MCPAuthServer.Config.pas`.
3. Run the client. `--http` has to match `OIDC_MCP_SERVER`:

   ```
   MCPClient.exe --http http://localhost:8080/mcp --login
   MCPClient.exe --http http://localhost:8080/mcp --login --issuer https://auth.example.com --client-id my-app
   ```

The server answers the first request with 401, the browser opens the login
page, and once you have signed in the tour goes on. Each run signs in
again, unless `--store login.dat` keeps the login; delete the file to log out. When something is wrong the demo prints the
stage that failed, e.g. `Not authorized (Discovery): ...`.

Microsoft Entra ID does not declare its PKCE support, which the client insists
on: turn on `EnableMetadataProxy` in the server (see `Docs/oauth.md`). `--issuer`
is then the authorization server the MCP server names in its metadata.

## MRTR

The handlers are always installed. The demo server in this repository has its
MRTR tools commented out; to see them, uncomment the registration in
`Demo/MCPServer/MCPServer.Config.pas`:

```pascal
.Tools
  .RegisterClass(TTodoMrtrTools)
  //.RegisterClass(TTodoTools)
```

Then, with the server restarted:

```
MCPClient.exe --call delete_task --args-file delete.json
```

where `delete.json` is `{"task_id":1}`. The client prints the form the server
sends, answers it with a plausible value per field, and retries with the
answer; the server returns the deletion result. `summarize_tasks` exercises
`OnSampling`, and `draft_day_plan` asks for both roots and sampling.

## Listening

`--listen` opens the stream, then adds a task so the demo server publishes
`notifications/resources/updated` for `text://todo/summary`; the notification
is printed and the stream is closed after the requested time. A server that
has no such resource (or publishes nothing for the filter) acknowledges the
stream but stays silent - the demo says so and still closes cleanly. Each
listen uses its own transport (`TMCPClient.TransportFactory`), so the client's
own transport remains free for the `add_task` call. Over stdio, `Listen` is
not implemented yet and the demo reports that instead of failing.
