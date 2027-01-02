{******************************************************************************}
{                                                                              }
{  Delphi MCP Connect Library                                                  }
{                                                                              }
{  Copyright (c) Paolo Rossi <dev@paolorossi.net>                              }
{                Luca Minuti <code@lucaminuti.it>                              }
{  All rights reserved.                                                        }
{                                                                              }
{  https://github.com/delphi-blocks/MCPConnect                                 }
{                                                                              }
{  Licensed under the MIT license                                              }
{                                                                              }
{******************************************************************************}
unit MCPConnect.Configuration.MCP;

interface

{$SCOPEDENUMS ON}

uses
  System.SysUtils,
  System.Generics.Defaults,
  System.Generics.Collections,
  System.Rtti,
  System.JSON,

  Neon.Core.Tags,
  Neon.Core.Nullables,
  Neon.Core.Persistence,
  Neon.Core.Persistence.JSON.Schema,

  JRPC.Core,
  JRPC.Classes,

  MCPConnect.MCP.Types.Base,
  MCPConnect.MCP.Types.Tool,
  MCPConnect.MCP.Types.Mrtr,
  MCPConnect.MCP.Types.Tools,
  MCPConnect.MCP.Types.Prompts,
  MCPConnect.MCP.Types.Resources,
  MCPConnect.MCP.Types.Completion,
  MCPConnect.MCP.Types.Notifications,
  MCPConnect.MCP.Types.Subscriptions,
  MCPConnect.MCP.Attributes,
  MCPConnect.MCP.Authorization,
  MCPConnect.MCP.Response,

  MCPConnect.Content.Writers,
  MCPConnect.Configuration.Core;

resourcestring
  SToolNameInvalidFmt = 'Tool name [%s] is not valid: it must be 1 to %d characters of A-Z, a-z, 0-9, underscore, hyphen or dot';
  SToolNotFoundFmt = 'Tool [%s] not found';
  SToolParamNotFoundFmt = 'Param [%s] for Tool [%s] not found';
  SMethodInClassNotFoundFmt = 'Method [%s] in class [%s] not found';
  SToolMustBeFunction = 'Tool must be a function';
  SToolResponseNeedsPayloadFmt = 'Tool [%s] asks for structured output but answers with a bare TMCPResponse: declare TMCPResponse<T>, so that the outputSchema has a type to describe';
  SToolSchemaFailedFmt = 'Tool [%s]: %s';
  SNonConfiguredParamsNotPermitted = 'Non-configured params are not permitted';
  SParamHasNoConfigurationFmt = 'The [%s] parameter has no configuration';
  SNonAnnotatedParamsNotPermitted = 'Non-annotated params are not permitted';
  SParamHeaderNameInvalidFmt = 'Tool [%s]: [%s] is not a valid header name for parameter [%s]: a header name is a non-empty RFC 9110 token';
  SParamHeaderNameDuplicateFmt = 'Tool [%s]: parameters [%s] and [%s] both ask for header [%s]: a header name must be case-insensitively unique in one inputSchema';
  SParamDefaultInvalidFmt = 'Tool [%s]: [%s] is not a valid default value for parameter [%s]';
  SParamHeaderTypeFmt = 'Tool [%s]: parameter [%s] is of JSON type [%s] and cannot be mirrored into a header: only integer, string and boolean can be';
  SConfigResourceNotFoundFmt = 'Resource [%s] not found';
  SStandardMethodNoParamsFmt = 'Standard method for resource [%s] cannot have parameters';
  SAppsUIUriScheme = 'Apps UI uri must use the "ui://" scheme';
  SResourceUriNoTemplateParams = 'Resource uri cannot have template parameters';
  SMethodNotFoundInClassFmt = 'Method [%s] not found in class [%s]';
  SResourceMethodNoParams = 'Resource''s method cannot have parameters';
  STemplateUriMustHaveParams = 'Template uri must have parameters: {}';
  STemplateMethodParamsMismatchFmt = 'Parameters for template method [%s] must match uri parameters';
  STemplateMethodParamsNeedAttribute = 'Template method parameters must have the [MCPParam] attribute';
  SParamTypeNotSupported = 'Parameter type is not supported';
  SAppMethodNoParams = 'App''s method cannot have parameters';
  SMimeTypeNotFoundFmt = 'No MIME type found for [%s] extension, please specify a MIME type';
  SNoFilenameForResourceFmt = 'No filename specified for static resource [%s]';
  SFileNotFoundForResourceFmt = 'File [%s] not found for resource [%s]';
  SPromptNotFoundFmt = 'Prompt [%s] not found';
  SResourceOrTemplateNotFoundFmt = 'Resource or template [%s] not found';
  SAuthorizerClassInvalidFmt = 'Class [%s] cannot be used as an MCP authorizer: ' +
    'it does not implement IMCPAuthorizer';
  SNonConfiguredTemplateParamsNotPermitted = 'Non-configured template params are not permitted';
  STemplateParamNameNotInUriFmt = 'Param name [%s] does not match any placeholder in the template uri';
  SPromptParamNotFoundFmt = 'Param [%s] for Prompt [%s] not found';
  SNonConfiguredPromptParamsNotPermitted = 'Non-configured prompt params are not permitted';
  STemplateNotFoundFmt = 'Template [%s] not found';
  SCompletionProviderNotFoundFmt = 'Completion provider for argument [%s] of [%s] not found';
  SCompletionProviderDuplicateFmt = 'A completion provider for argument [%s] of [%s] is already registered';
  SCompletionRefTargetEmpty = 'Completion reference must name a prompt or a uri';
  SCompletionMethodSignatureFmt = 'Completion method [%s] must take no parameter, a string, or a string and a TMCPCompletionContext';
  SCompletionResultTypeFmt = 'Completion method [%s] must return a TArray<string>, a TStrings or a TCompleteResult';

type
  /// <summary>
  ///   Represents a tools/resources/prompts class registration with its namespace.
  /// </summary>
  TMCPClassInfo = record
    Scope: string;
    MCPClass: TClass;
  end;

  TMCPBaseConfig = class;
  TMCPToolsConfig = class;
  TMCPPromptsConfig = class;
  TMCPResourcesConfig = class;
  TMCPServerConfig = class;
  TMCPSecurityConfig = class;
  TMCPMessageHandlingConfig = class;
  TMCPCompletionsConfig = class;
  TMCPSubscriptionsConfig = class;

  /// <summary>
  ///   Primary configuration interface for Model Context Protocol (MCP) servers.
  ///   Configures server metadata, tool classes, and custom content writers for
  ///   handling complex return types. This is the main entry point for setting
  ///   up an MCP server using the MCPConnect framework.
  /// </summary>
  /// <remarks>
  ///   This configuration is required for all MCP servers. At minimum, you must:
  ///   1. Set a tool class using SetToolClass (contains methods marked with [McpTool])
  ///   2. Optionally set server name/version for client identification
  ///   3. Register custom writers if returning complex types (images, streams, etc.)
  ///
  ///   The tool class contains all methods exposed as MCP tools via the [McpTool]
  ///   attribute. Methods are automatically discovered and registered via RTTI.
  ///
  ///   Custom writers handle conversion of complex Delphi types to MCP content
  ///   formats. Built-in writers exist for common types (TStream, TStringList),
  ///   and VCL-specific writers handle TPicture, TBitmap, TImage, etc.
  /// </remarks>
  /// <example>
  ///   <code>
  ///   // Basic MCP server configuration:
  ///   FJRPCServer.Plugin.Configure&lt;IMCPConfig&gt;
  ///     .SetServerName('my-mcp-server')
  ///     .SetServerVersion('1.0.0')
  ///     .SetToolClass(TMyMCPTools)
  ///     .ApplyConfig;
  ///
  ///   // With custom writers for VCL image types:
  ///   FJRPCServer.Plugin.Configure&lt;IMCPConfig&gt;
  ///     .SetServerName('image-processor')
  ///     .SetServerVersion('2.1.0')
  ///     .SetToolClass(TImageTools)
  ///     .RegisterWriter(TMCPPictureWriter)
  ///     .RegisterWriter(TMCPBitmapWriter)
  ///     .RegisterWriter(TMCPImageWriter)
  ///     .ApplyConfig;
  ///
  ///   // Now tool methods can return TPicture/TBitmap directly:
  ///   [McpTool('get_image', 'Returns an image')]
  ///   function GetImage: TPicture;  // Automatically converted to base64 PNG
  ///   </code>
  /// </example>
  IMCPConfig = interface(IJRPCConfiguration)
  ['{B8BBD257-2FE1-479A-8D63-5331164CF5E5}']

    /// <summary>
    ///   Server configuration
    /// </summary>
    function Server: TMCPServerConfig;

    /// <summary>
    ///   Handlers for inbound JSON-RPC messages from the client: the log level
    ///   a request asks the server to emit at, and whole namespaces a class of
    ///   its own takes over.
    /// </summary>
    function MessageHandling: TMCPMessageHandlingConfig;

    /// <summary>
    ///   Resolves the constructor proxy for an inbound JSON-RPC method name.
    ///   Looks first in the per-server registry populated via
    ///   MessageHandling.RegisterApi, then falls back to the global
    ///   TJRPCRegistry.Instance. Returns False if neither registry has a match.
    /// </summary>
    function GetConstructorProxy(const AName: string; out AProxy: TJRPCConstructorProxy): Boolean;

    /// <summary>
    ///   Security configuration
    /// </summary>
    function Security: TMCPSecurityConfig;

    /// <summary>
    ///   Tools configuration
    /// </summary>
    function Tools: TMCPToolsConfig;

    /// <summary>
    ///   Prompts configuration
    /// </summary>
    function Prompts: TMCPPromptsConfig;

    /// <summary>
    ///   Resources configuration
    /// </summary>
    function Resources: TMCPResourcesConfig;

    /// <summary>
    ///   Argument-completion configuration (the "completion/complete" request)
    /// </summary>
    function Completions: TMCPCompletionsConfig;

    /// <summary>
    ///   Notification-subscription state and publishers: the live
    ///   "subscriptions/listen" streams, and the four ways application code
    ///   raises a change for them.
    /// </summary>
    function Subscriptions: TMCPSubscriptionsConfig;
  end;

  /// <summary>
  ///   Base class for MCP configuration sections.
  /// </summary>
  TMCPBaseConfig = class
  protected
    FConfig: IMCPConfig;

    /// <summary>
    ///   Scopes required by [McpRequiredScope] on AClass and on AMethod (if any),
    ///   merged together.
    /// </summary>
    class function GetRequiredScopes(AClass: TClass; AMethod: TRttiMethod): TArray<string>; static;
  public
    constructor Create(AConfig: IMCPConfig);
    function SetIcon(const ASrc: string; var AIcon: TMCPIcon): Boolean;

    function BackToMCP: IMCPConfig; virtual;
  end;

  TMCPCapability = (Tools, Resources, Prompts, Logging, Completions);
  TMCPCapabilities = set of TMCPCapability;

  /// <summary>
  ///   Configuration for the MCP server details (name, version, etc.).
  /// </summary>
  TMCPServerConfig = class(TMCPBaseConfig)
  public
    IconFolder: string;
    ScopeSeparator: string;
    Name: string;
    Description: string;
    Version: string;

    /// <summary>
    ///   Natural-language guidance about this server, reported by
    ///   server/discover. Empty by default, and then absent from the result.
    /// </summary>
    Instructions: string;

    /// <summary>
    ///   Whether every result carries the server's name and version in its
    ///   "_meta". Default: True, which is what the specification asks for.
    ///   A server that was never named reports nothing either way.
    /// </summary>
    SendServerInfo: Boolean;

    /// <summary>
    ///   Whether inferred capabilities promise "listChanged" for the tools,
    ///   resources and prompts this server has. Default: True. See
    ///   SetListChanged.
    /// </summary>
    ListChanged: Boolean;

    /// <summary>
    ///   The caching hints every cacheable result carries, unless the section
    ///   that answered has hints of its own. Unset by default.
    /// </summary>
    CacheHints: TMCPCacheHints;

    /// <summary>
    ///   How large a page the four list endpoints answer with, unless the
    ///   section that answered has a size of its own. Unset by default, which
    ///   means no paging.
    /// </summary>
    Paging: TMCPPaging;
    Capabilities: TServerCapabilities;
    WriterRegistry: TMCPWriterRegistry;
  public
    constructor Create(AConfig: IMCPConfig);
    destructor Destroy; override;
  public

    function SetIconFolder(const AFolder: string): TMCPServerConfig;

    /// <summary>
    ///   Sets the separator character/string used between scope and tool name.
    ///   Default is '_' (underscore), resulting in names like "auth_login".
    /// </summary>
    /// <param name="ASeparator">
    ///   Separator string. It becomes part of the tool name, so it may only use
    ///   the characters a name may: a-zA-Z0-9, underscore, hyphen and dot.
    ///   Common values: '_' (default), '-', '.'
    /// </param>
    /// <returns>Self for fluent chaining</returns>
    /// <remarks>
    ///   Tool names must match ^[a-zA-Z0-9_.-]{1,128}$ and are checked when a
    ///   tool is registered, scope prefix included, so a separator such as ':'
    ///   raises there rather than being rejected later by the client.
    /// </remarks>
    function SetScopeSeparator(const ASeparator: string): TMCPServerConfig;

    /// <summary>
    ///   Sets the server name returned in the server info.
    ///   Identifies the server to MCP clients (Claude Desktop, etc.).
    /// </summary>
    /// <param name="AName">Human-readable server name (default: '')</param>
    /// <returns>Self for fluent chaining</returns>
    function SetName(const AName: string): TMCPServerConfig;

    /// <summary>
    ///   Sets the server description returned in the server info.
    /// </summary>
    /// <param name="ADescription">Description for the server (default: '')</param>
    /// <returns>Self for fluent chaining</returns>
    function SetDescription(const ADescription: string): TMCPServerConfig;

    /// <summary>
    ///   Sets the server version returned in the server info.
    ///   Helps clients identify server capabilities and compatibility.
    /// </summary>
    /// <param name="AVersion">Semantic version string (default: '')</param>
    /// <returns>Self for fluent chaining</returns>
    function SetVersion(const AVersion: string): TMCPServerConfig;

    /// <summary>
    ///   Sets the server capabilities explicitly. If never called, MCPConnect infers them
    ///   from the registered tools, resources and prompts.
    /// </summary>
    /// <remarks>
    ///   Takes ownership of the passed instance; it will be freed by the config.
    ///
    ///   What is set here is reported verbatim, "listChanged" included:
    ///   SetListChanged applies only to inferred capabilities. A server that
    ///   sets its own and sends list_changed notifications must say so itself -
    ///   Tools.ListChanged, Resources.ListChanged, Prompts.ListChanged - and
    ///   should know that the notifications travel only on a
    ///   "subscriptions/listen" stream, which a deployment that cannot stream
    ///   (WebBroker before 13.1, CGI) never holds open.
    /// </remarks>
    /// <returns>Self for fluent chaining</returns>
    function SetCapabilities(ACapabilities: TServerCapabilities): TMCPServerConfig; overload;

    /// <summary>
    ///   Convenience overload: builds a TServerCapabilities from a simple set of flags.
    /// </summary>
    /// <returns>Self for fluent chaining</returns>
    function SetCapabilities(ACapabilities: TMCPCapabilities): TMCPServerConfig; overload;

    /// <summary>
    ///   Convenience overload: creates a TServerCapabilities and lets the caller configure
    ///   it inline via an anonymous procedure.
    /// </summary>
    /// <returns>Self for fluent chaining</returns>
    function SetCapabilities(AProc: TProc<TServerCapabilities>): TMCPServerConfig; overload;

    /// <summary>
    ///   Whether every result reports the server's identity in its "_meta",
    ///   under "io.modelcontextprotocol/serverInfo".
    /// </summary>
    /// <param name="AEnable">
    ///   True (the default) puts the name and version set here into every
    ///   result; False leaves the member out, which the specification allows a
    ///   server that is "specifically configured not to" report it.
    /// </param>
    /// <returns>Self for fluent chaining</returns>
    /// <remarks>
    ///   The member is written only when there is something to write: a server
    ///   that never called SetName reports nothing rather than an empty name.
    ///   The value is self-reported and unverified by the protocol - for
    ///   display, logs and debugging - so a client must not make a decision on
    ///   it, and there is no reason to withhold it beyond preferring not to say
    ///   which build is running.
    /// </remarks>
    function SetSendServerInfo(AEnable: Boolean): TMCPServerConfig;

    /// <summary>
    ///   Whether inferred capabilities promise "listChanged" - that the server
    ///   will notify a client listening on "subscriptions/listen" when its
    ///   tools, resources or prompts change.
    /// </summary>
    /// <param name="AEnable">
    ///   True (the default) promises it for each kind the server has, on a
    ///   transport that can hold the listen stream open; False never promises
    ///   it, for a server whose lists do not change once it is running.
    /// </param>
    /// <returns>Self for fluent chaining</returns>
    /// <remarks>
    ///   Ignored once SetCapabilities has been called: explicit capabilities
    ///   are reported as they were set. The promise is kept by the registry -
    ///   Register*/Unregister*/ClearAll publish on their own, and
    ///   Subscriptions.ToolsChanged and its siblings cover a change the
    ///   registry cannot see.
    /// </remarks>
    function SetListChanged(AEnable: Boolean): TMCPServerConfig;

    /// <summary>
    ///   How long a client may consider this server's results fresh, and
    ///   whether a cached copy may be shared between callers.
    /// </summary>
    /// <param name="ATtlMs">
    ///   Freshness in milliseconds, zero for "re-fetch every time". It is a
    ///   hint: a list_changed notification invalidates a cached response
    ///   whatever the TTL said, so a server that sends those can afford a
    ///   generous one.
    /// </param>
    /// <param name="AScope">
    ///   ScopePublic for results that are the same for every caller,
    ///   ScopePrivate for anything that depends on who is asking. Public is
    ///   shareable even from an authenticated endpoint - one caller's cached
    ///   tools/list may be served to another - so it belongs only on results
    ///   that carry nothing user-specific.
    /// </param>
    /// <returns>Self for fluent chaining</returns>
    /// <remarks>
    ///   Applies to every cacheable result - server/discover, the four list
    ///   endpoints and resources/read - except where the answering section
    ///   overrides it with SetCacheHints of its own. Configuring nothing leaves
    ///   results immediately stale and private, which is the conservative pair
    ///   a library has to default to.
    ///
    ///   An interim "input_required" result carries no hints, and neither does
    ///   a resources/read answered from an MRTR retry: it depends on inputs
    ///   that are not part of the cache key.
    /// </remarks>
    function SetCacheHints(ATtlMs: UInt64;
      AScope: TCacheScope = TCacheScope.ScopePrivate): TMCPServerConfig;

    /// <summary>
    ///   Answers the four list endpoints - tools, resources, resource
    ///   templates and prompts - APageSize items at a time, each page carrying
    ///   the nextCursor that fetches the one after it. Zero or less turns
    ///   paging off again.
    /// </summary>
    /// <returns>Self for fluent chaining</returns>
    /// <remarks>
    ///   Off by default: paging is a MAY, and a client that does not follow
    ///   cursors would otherwise be handed a truncated list with no way to
    ///   tell. `.Tools`, `.Resources` and `.Prompts` each override this for
    ///   what they answer.
    ///
    ///   Every list is sorted by its own identity - tool and prompt name,
    ///   resource uri, template uri - whether paging is on or not, both
    ///   because the revision asks a list to be ordered deterministically and
    ///   because a cursor that names a position needs the positions to hold
    ///   still.
    /// </remarks>
    function SetPageSize(APageSize: Integer): TMCPServerConfig;

    /// <summary>
    ///   Natural-language guidance for the model about this server and what it
    ///   is for, reported by server/discover.
    /// </summary>
    /// <param name="AInstructions">
    ///   What helps a model use this server well - which tool to reach for
    ///   first, what the ids look like, what this server is not for. A client
    ///   may put it in a system prompt, so it should say what the tool
    ///   descriptions do not already say rather than repeat them.
    /// </param>
    /// <returns>Self for fluent chaining</returns>
    function SetInstructions(const AInstructions: string): TMCPServerConfig;

    /// <summary>
    ///   Registers a custom content writer for handling complex return types.
    ///   Writers convert Delphi types (TPicture, TStream, etc.) to MCP content
    ///   formats (base64 images, text, embedded resources).
    /// </summary>
    /// <param name="AClass">
    ///   Content writer class (must inherit from TMCPCustomWriter). Examples:
    ///   - TMCPPictureWriter (VCL TPicture -> base64 PNG)
    ///   - TMCPStreamWriter (TStream -> base64 or text)
    ///   - TMCPStringListWriter (TStringList -> text)
    /// </param>
    /// <returns>Self for fluent chaining</returns>
    /// <remarks>
    ///   Writers are checked in registration order. First matching writer handles
    ///   the conversion. Built-in writers for basic types are always available.
    /// </remarks>
    function RegisterWriter(AClass: TCustomWriterClass): TMCPServerConfig;
  end;

  /// <summary>
  ///   Configuration for handlers invoked when the server receives inbound
  ///   JSON-RPC messages from the client: the notifications it is sent
  ///   (fire-and-forget, e.g. notifications/cancelled), the per-request log
  ///   level it is asked to emit at, and whole namespaces a class of its own
  ///   takes over (RegisterApi).
  /// </summary>
  TMCPMessageHandlingConfig = class(TMCPBaseConfig)
  private
    FRegistry: TJRPCRegistry;
    FCancelledProc: TProc<TJRPCContext, TCancelledNotificationParams>;
    FSetLogLevelProc: TProc<TJRPCContext, TMCPLogLevel>;
  public
    constructor Create(AConfig: IMCPConfig);
    destructor Destroy; override;

    /// <summary>
    ///   Registers a class as an alternative implementation for one or more
    ///   inbound JSON-RPC handlers. The class is inspected via [JRPC]
    ///   attributes the same way the global registry does, but lookups for
    ///   the matching method names will prefer this registration over the
    ///   built-in classes defined in MCPConnect.MCP.Server.Api.
    /// </summary>
    /// <param name="AClass">
    ///   Class decorated with [JRPC('namespace')] and [JRPC('method')] attributes.
    /// </param>
    /// <returns>Self for fluent chaining</returns>
    function RegisterApi(AClass: TClass): TMCPMessageHandlingConfig;

    /// <summary>
    ///   Per-server registry used to override the global TJRPCRegistry on a
    ///   method-by-method basis. Exposed read-only; populate it via RegisterApi.
    /// </summary>
    property Registry: TJRPCRegistry read FRegistry;

    /// <summary>
    ///   Registers a handler for the log level a client asks the server to emit
    ///   at.
    /// </summary>
    /// <remarks>
    ///   2026-07-28 removed the "logging/setLevel" request: the level now
    ///   arrives per request, in "_meta.io.modelcontextprotocol/logLevel", and
    ///   a server that is sent no level MUST NOT emit log notifications for
    ///   that request.
    /// </remarks>
    /// <param name="AProc">
    ///   Callback receiving the requested log level (RFC-5424 severities).
    ///   Pass nil to unregister.
    /// </param>
    /// <returns>Self for fluent chaining</returns>
    function OnSetLogLevel(AProc: TProc<TJRPCContext, TMCPLogLevel>): TMCPMessageHandlingConfig;

    /// <summary>
    ///   Read-only access to the registered log-level handler. Called by
    ///   TMCPRequestMetaMiddleware for every request that states a level, and
    ///   not at all for one that states none - what MCPConnect itself does
    ///   with the level is gate the TMCPLog channel of the request, which needs
    ///   no hook.
    /// </summary>
    property SetLogLevelProc: TProc<TJRPCContext, TMCPLogLevel> read FSetLogLevelProc;

    /// <summary>
    ///   Registers a handler for the "notifications/cancelled" a client sends.
    /// </summary>
    /// <remarks>
    ///   Called for every cancellation the server receives, with the id of the
    ///   request it names and the optional reason - whether or not that request
    ///   is still running here, since the client may cancel one that already
    ///   finished. The request itself is cancelled by the transport, not by
    ///   this hook: a tool learns of it through its TMCPCancellation.
    ///
    ///   Over Streamable HTTP a cancellation rarely names anything still
    ///   running: with no sessions, a request is cancelled by closing its
    ///   stream, and the notification arrives on a request of its own. On stdio
    ///   it is the way to cancel. The params belong to the transport and are
    ///   freed when the hook returns.
    /// </remarks>
    /// <param name="AProc">
    ///   Callback receiving the request context and the notification's params.
    ///   Pass nil to unregister.
    /// </param>
    /// <returns>
    ///   Self for fluent chaining
    /// </returns>
    function OnCancelled(AProc: TProc<TJRPCContext, TCancelledNotificationParams>): TMCPMessageHandlingConfig;

    /// <summary>
    ///   Read-only access to the registered cancellation handler, called by the
    ///   transport.
    /// </summary>
    property CancelledProc: TProc<TJRPCContext, TCancelledNotificationParams> read FCancelledProc;
  end;

  /// <summary>
  ///   Configuration for security settings like CORS and the authorization of tools,
  ///   resources and prompts.
  /// </summary>
  TMCPSecurityConfig = class(TMCPBaseConfig)
  private
    FAuthorizer: TMCPAuthorizerFunc;
    FAuthorizerClass: TClass;
  public
    CORS: Boolean;
    AllowedMethods: TArray<string>;
    AllowedOrigins: TArray<string>;

    ExposeHeaders: TArray<string>;
    RequireOrigin: Boolean;

    /// <summary>
    ///   How much of the Streamable HTTP request-metadata header contract is
    ///   enforced. Default: Strict, the revision as written.
    /// </summary>
    HeaderValidation: TMCPValidationLevel;

    /// <summary>
    ///   How much of the per-request "_meta" contract is enforced.
    ///   Default: Strict, the revision as written.
    /// </summary>
    MetaValidation: TMCPValidationLevel;

    /// <summary>
    ///   What happens to a request whose Origin no allowlist speaks for.
    ///   Default: SameOrigin. Has no say once SetAllowedOrigins names anything.
    /// </summary>
    OriginPolicy: TMCPOriginPolicy;
  private
    /// <summary>
    ///   Puts TCORSMiddleware in the chain of the server, once: it is what
    ///   answers the CORS headers and refuses a request coming from an Origin
    ///   that is not allowed, so configuring any of that here is what registers
    ///   it. Removing it again, or moving it, is done on Server.Middleware like
    ///   for any other middleware.
    /// </summary>
    procedure EnsureCORSMiddleware;
  public
    constructor Create(AConfig: IMCPConfig);

    function SetCORS(AEnable: Boolean): TMCPSecurityConfig;
    function SetAllowedMethods(const AMethods: TArray<string>): TMCPSecurityConfig;
    function SetAllowedOrigins(const AOrigins: TArray<string>): TMCPSecurityConfig;
    function SetExposeHeaders(const AHeaders: TArray<string>): TMCPSecurityConfig;
    function SetRequireOrigin(AEnable: Boolean): TMCPSecurityConfig;

    /// <summary>
    ///   How much of the Streamable HTTP request-metadata header contract
    ///   (MCP-Protocol-Version, Mcp-Method, Mcp-Name, Mcp-Param-*) the server
    ///   enforces on every POST.
    /// </summary>
    /// <param name="AMode">
    ///   Strict (the default) refuses a request that is missing a required
    ///   header or whose headers contradict the body; Lenient checks only the
    ///   headers a request actually carries; Off keeps the check out of the
    ///   chain altogether.
    /// </param>
    /// <returns>Self for fluent chaining</returns>
    /// <remarks>
    ///   The headers are REQUIRED for compliance with MCP 2026-07-28, so this
    ///   is a relaxation and not a feature switch: a client that predates the
    ///   revision sends none of them and is refused by the default. See
    ///   TMCPRequestHeadersMiddleware.
    /// </remarks>
    function SetHeaderValidation(AMode: TMCPValidationLevel): TMCPSecurityConfig;

    /// <summary>
    ///   How much of the per-request "_meta" contract - the protocol version
    ///   and the client capabilities every 2026-07-28 request MUST carry - the
    ///   server enforces.
    /// </summary>
    /// <param name="AMode">
    ///   Strict (the default) refuses a request whose "_meta" is absent or
    ///   incomplete with Invalid Params (-32602); Lenient requires nothing but
    ///   still refuses a protocol version the server does not speak with
    ///   UnsupportedProtocolVersion (-32022); Off keeps the check out of the
    ///   chain altogether.
    /// </param>
    /// <returns>Self for fluent chaining</returns>
    /// <remarks>
    ///   Configured apart from SetHeaderValidation, and for a reason: an
    ///   intermediary may strip the headers a client sent, while nothing
    ///   rewrites the body. See TMCPRequestMetaMiddleware.
    /// </remarks>
    function SetMetaValidation(AMode: TMCPValidationLevel): TMCPSecurityConfig;

    /// <summary>
    ///   What to do with a request whose Origin no allowlist speaks for.
    /// </summary>
    /// <param name="APolicy">
    ///   SameOrigin (the default) lets through a request with no Origin at all
    ///   - every non-browser client - one carrying this server's own origin,
    ///   and one carrying a loopback address; anything else is refused with
    ///   403. Off looks at nothing, which is what the library did before the
    ///   check had a default.
    /// </param>
    /// <returns>Self for fluent chaining</returns>
    /// <remarks>
    ///   Validating the Origin of every connection is required of a Streamable
    ///   HTTP server, and it is the defence against DNS rebinding: without it a
    ///   page on any website can drive a local MCP server through the browser
    ///   of its user. Turn it off only for a deployment no browser can reach,
    ///   or behind an intermediary that rewrites the header.
    ///
    ///   It says nothing about a server that calls SetAllowedOrigins: an
    ///   explicit allowlist is the policy, and only what it names is let
    ///   through - loopback included, if the deployment wants it.
    /// </remarks>
    function SetOriginPolicy(APolicy: TMCPOriginPolicy): TMCPSecurityConfig;

    /// <summary>
    ///   Replaces the default authorizer (TMCPScopeAuthorizer, which checks the scopes
    ///   declared with [McpRequiredScope]) with a custom rule, and any authorizer class
    ///   registered before. Pass nil to go back to the default.
    /// </summary>
    /// <remarks>
    ///   The rule decides alone: call TMCPScopeAuthorizer.Check inside it to keep the
    ///   scope check as well.
    /// </remarks>
    /// <example>
    ///   <code>
    ///   .Security
    ///     .SetAuthorizer(
    ///       function (AContext: TJRPCContext; const AItem: TMCPAuthItem;
    ///         AIdentity: TMCPAccessToken): Boolean
    ///       begin
    ///         Result := TMCPScopeAuthorizer.Check(AItem, AIdentity) and
    ///           (not AItem.Tags.Exists('admin') or IsAdmin(AIdentity.Subject));
    ///       end)
    ///   .BackToMCP
    ///   </code>
    /// </example>
    function SetAuthorizer(const AAuthorizer: TMCPAuthorizerFunc): TMCPSecurityConfig;

    /// <summary>
    ///   Replaces the default authorizer with a class implementing IMCPAuthorizer, and
    ///   any authorizer function registered before. Pass nil to go back to the default.
    /// </summary>
    /// <exception cref="EMCPException">AClass does not implement IMCPAuthorizer.</exception>
    function SetAuthorizerClass(AClass: TClass): TMCPSecurityConfig;

    /// <summary>
    ///   The authorizer to use for one request: the function, an instance of the
    ///   class, or the default scope authorizer.
    /// </summary>
    function CreateAuthorizer: IMCPAuthorizer;

    property Authorizer: TMCPAuthorizerFunc read FAuthorizer;
    property AuthorizerClass: TClass read FAuthorizerClass;
  end;

  TMCPToolConfig = class(TMCPTool)
  private
    Parent: TMCPToolsConfig;
  public
    constructor Create(AParent: TMCPToolsConfig);
    destructor Destroy; override;

    function WithParam(const AParamName, AName, ADescription: string; const ATags: string = ''): TMCPToolConfig;

    /// <summary>
    ///   Adds scopes (separated by commas or semicolons) the caller's token must carry
    ///   to see and call the tool. Same as [McpRequiredScope].
    /// </summary>
    function RequireScope(const AScopes: string): TMCPToolConfig;

    function EndTool: TMCPToolsConfig;
  end;

  /// <summary>
  ///   Configuration for MCP tools registration and discovery.
  /// </summary>
  TMCPToolsConfig = class(TMCPBaseConfig)
  private
    Configs: TObjectList<TMCPToolConfig>;
    /// <summary>
    ///   Writes the tool's inputSchema with Neon's MethodParamsToSchema, the
    ///   names, descriptions and required list coming from the tool's
    ///   parameter configuration rather than from Neon's attributes.
    /// </summary>
    procedure WriteInputSchema(ATool: TMCPTool);

    /// <summary>
    ///   Writes the outputSchema of a structured tool: the type it answers
    ///   with (T for a TMCPResponse&lt;T&gt;), with the method's own Neon
    ///   attributes applied.
    /// </summary>
    procedure WriteOutputSchema(ATool: TMCPTool);

    /// <summary>
    ///   Writes the "x-mcp-header" annotations of every parameter that asks for
    ///   one into the properties of the finished input schema.
    /// </summary>
    procedure WriteParamHeaders(ATool: TMCPTool; ASchema: TJSONObject);

    /// <summary>
    ///   Writes the value of every "default=" tag into the properties of the
    ///   finished input schema, where the invoker reads it too.
    /// </summary>
    procedure WriteParamDefaults(ATool: TMCPTool; ASchema: TJSONObject);

    /// <summary>
    ///   Writes the "x-mcp-header" annotation a parameter's "header=" tag asks
    ///   for into ASchema, after checking it against the constraints the spec
    ///   puts on the value. AHeaders carries the names already claimed by the
    ///   other parameters of the same tool, lowercased.
    /// </summary>
    procedure WriteParamHeader(ATool: TMCPTool; AParam: TMCPToolParam;
      ASchema: TJSONObject; AHeaders: TDictionary<string, string>);

    procedure WriteTool(ATool: TMCPTool);

    /// <summary>
    ///   The body of RegisterClass, which runs inside a batch so that the class
    ///   is announced to the subscriptions once rather than once per method.
    /// </summary>
    procedure RegisterClassNow(AClass: TClass);

    procedure EndTool(AConfig: TMCPToolConfig);
  public
    Registry: TMCPToolRegistry;

    /// <summary>
    ///   The configuration tool results are serialized with. Always the Neon
    ///   configuration SchemaConfig wraps, so that the schemas describe what
    ///   the tools actually answer with.
    /// </summary>
    NeonConfig: INeonConfiguration;

    /// <summary>
    ///   The configuration the input and output schemas are generated with:
    ///   NeonConfig plus the settings that only concern a schema (closed
    ///   objects, draft version). Its ParamResolver is not used: the input
    ///   schema always takes names, descriptions and the required list from the
    ///   tool's own parameter configuration.
    /// </summary>
    SchemaConfig: INeonSchemaConfiguration;

    /// <summary>
    ///   The caching hints tools/list answers with. Unset by default, which
    ///   defers to IMCPConfig.Server.SetCacheHints.
    /// </summary>
    CacheHints: TMCPCacheHints;

    /// <summary>
    ///   The page size tools/list answers with. Unset by default, which defers
    ///   to IMCPConfig.Server.SetPageSize.
    /// </summary>
    Paging: TMCPPaging;
  public
    constructor Create(AConfig: IMCPConfig);
    destructor Destroy; override;

    function RegisterClass(AClass: TClass): TMCPToolsConfig;

    /// <summary>
    ///   What tools/list answers with, overriding the server-wide hints. A tool
    ///   list is often the same for every caller and rarely changes, which is
    ///   what ScopePublic and a generous TTL were written for - but only the
    ///   server knows whether its own list is filtered per caller.
    /// </summary>
    /// <returns>Self for fluent chaining</returns>
    function SetCacheHints(ATtlMs: UInt64;
      AScope: TCacheScope = TCacheScope.ScopePrivate): TMCPToolsConfig;

    /// <summary>
    ///   How large a page tools/list answers with, overriding the server-wide
    ///   size. Zero or less turns paging off for tools alone.
    /// </summary>
    /// <returns>Self for fluent chaining</returns>
    function SetPageSize(APageSize: Integer): TMCPToolsConfig;
    function RegisterTool(AClass: TClass; const AMethodName, AName, ADescription: string; const ATags: string = ''): TMCPToolConfig;

    /// <summary>
    ///   Unregisters a single tool by its MCP-facing name. Raises EMCPException if no
    ///   tool is registered under that name.
    /// </summary>
    function UnregisterTool(const AName: string): TMCPToolsConfig;

    /// <summary>
    ///   Unregisters every tool backed by AClass, regardless of whether they were
    ///   registered via [McpTool] (RegisterClass) or programmatically (RegisterTool).
    ///   A no-op if no tool is registered against AClass.
    /// </summary>
    function UnregisterClass(AClass: TClass): TMCPToolsConfig;

    /// <summary>
    ///   Unregisters every tool, clearing the registry entirely. A no-op if
    ///   nothing is registered.
    /// </summary>
    function ClearAll: TMCPToolsConfig;

    /// <summary>
    ///   Adds scopes (separated by commas or semicolons) the caller's token must carry
    ///   to see and call the tool AName, however it was registered. Raises
    ///   EMCPException if no tool is registered under that name.
    /// </summary>
    function RequireScope(const AName, AScopes: string): TMCPToolsConfig;

    /// <summary>
    ///   The Neon configuration the tool schemas are generated with and the
    ///   tool results serialized with, wrapped in a schema configuration with
    ///   the default schema settings.
    /// </summary>
    /// <returns>
    ///   Self for fluent chaining
    /// </returns>
    function SetSchemaNeonConfig(const ANeonConfig: INeonConfiguration): TMCPToolsConfig; overload;

    /// <summary>
    ///   As the overload taking an INeonConfiguration, with the schema settings
    ///   (SetClosedSchema, SetVersion) taken from ASchemaConfig as well. Its
    ///   Neon configuration is the one tool results are serialized with.
    /// </summary>
    /// <returns>
    ///   Self for fluent chaining
    /// </returns>
    function SetSchemaNeonConfig(const ASchemaConfig: INeonSchemaConfiguration): TMCPToolsConfig; overload;

    /// <summary>
    ///   Creates an instance of a class by namespace.
    ///   Used internally by the framework to instantiate tools.
    /// </summary>
    /// <param name="ANamespace">Namespace of the tool class to instantiate</param>
    /// <returns>New instance of the tool class</returns>
    /// <exception cref="EJRPCException">Raised if namespace not found</exception>
    function CreateInstance(const ATool: string): TObject;

    function ListComplete: TListToolsResult;

    /// <summary>
    ///   The tools not disabled and, when AFilter is given, accepted by it.
    /// </summary>
    function ListEnabled(const AFilter: TMCPToolFilterFunc = nil): TListToolsResult;

    procedure FilterList(AList: TListToolsResult; AFilter: TMCPToolFilterFunc);
    
    function BackToMCP: IMCPConfig; override;
  end;

  /// <summary>
  ///   A single argument mapping for a manually-registered prompt (registered without
  ///   [McpPrompt]/[McpArgument] attributes): maps a Delphi RTTI parameter to its
  ///   MCP-facing argument name, description, and required flag.
  /// </summary>
  TMCPPromptArgConfig = record
    ParamName: string;
    Name: string;
    Description: string;
    Required: Boolean;

    class function New(const AParamName, AName: string; const ADescription: string = '';
      ARequired: Boolean = False): TMCPPromptArgConfig; static;
  end;

  TMCPPromptsConfig = class(TMCPBaseConfig)
  private
    procedure WritePrompt(APrompt: TMCPPrompt);

    /// <summary>
    ///   The body of RegisterClass, run inside a batch. See TMCPToolsConfig.
    /// </summary>
    procedure RegisterClassNow(AClass: TClass);
  public
    Registry: TMCPPromptRegistry;

    /// <summary>
    ///   The caching hints prompts/list answers with. Unset by default, which
    ///   defers to IMCPConfig.Server.SetCacheHints.
    /// </summary>
    CacheHints: TMCPCacheHints;

    /// <summary>
    ///   The page size prompts/list answers with. Unset by default, which
    ///   defers to IMCPConfig.Server.SetPageSize.
    /// </summary>
    Paging: TMCPPaging;
  public
    constructor Create(AConfig: IMCPConfig);
    destructor Destroy; override;

    function RegisterClass(AClass: TClass): TMCPPromptsConfig;

    /// <summary>
    ///   What prompts/list answers with, overriding the server-wide hints.
    /// </summary>
    /// <returns>Self for fluent chaining</returns>
    function SetCacheHints(ATtlMs: UInt64;
      AScope: TCacheScope = TCacheScope.ScopePrivate): TMCPPromptsConfig;

    /// <summary>
    ///   How large a page prompts/list answers with, overriding the server-wide
    ///   size. Zero or less turns paging off for prompts alone.
    /// </summary>
    /// <returns>Self for fluent chaining</returns>
    function SetPageSize(APageSize: Integer): TMCPPromptsConfig;

    /// <summary>
    ///   Registers a single prompt-serving method directly, without needing [McpPrompt]/
    ///   [McpArgument] attributes. AArguments maps each RTTI parameter (by Delphi name) to
    ///   its MCP-facing argument name/description/required flag.
    /// </summary>
    function RegisterPrompt(AClass: TClass; const AMethodName, AName: string;
      const AArguments: TArray<TMCPPromptArgConfig>; const ATitle: string = '';
      const ADescription: string = ''; const ATags: string = ''): TMCPPromptsConfig;

    /// <summary>
    ///   Unregisters a single prompt by its MCP-facing name. Raises EMCPException if no
    ///   prompt is registered under that name.
    /// </summary>
    function UnregisterPrompt(const AName: string): TMCPPromptsConfig;

    /// <summary>
    ///   Unregisters every prompt backed by AClass, regardless of whether they were
    ///   registered via [McpPrompt] (RegisterClass) or programmatically (RegisterPrompt).
    ///   A no-op if no prompt is registered against AClass.
    /// </summary>
    function UnregisterClass(AClass: TClass): TMCPPromptsConfig;

    /// <summary>
    ///   Unregisters every prompt, clearing the registry entirely. A no-op if
    ///   nothing is registered.
    /// </summary>
    function ClearAll: TMCPPromptsConfig;

    /// <summary>
    ///   Adds scopes (separated by commas or semicolons) the caller's token must carry
    ///   to see and get the prompt AName, however it was registered. Raises
    ///   EMCPException if no prompt is registered under that name.
    /// </summary>
    function RequireScope(const AName, AScopes: string): TMCPPromptsConfig;

    /// <summary>
    ///   Creates an instance of a class by namespace.
    ///   Used internally by the framework to instantiate tools.
    /// </summary>
    /// <param name="ANamespace">Namespace of the tool class to instantiate</param>
    /// <returns>New instance of the tool class</returns>
    /// <exception cref="EJRPCException">Raised if namespace not found</exception>
    function CreateInstance(const APrompt: string): TObject;

    /// <summary>
    ///   All the prompts or, when AFilter is given, the ones it accepts.
    /// </summary>
    function ListComplete(const AFilter: TMCPPromptFilterFunc = nil): TListPromptsResult;
  end;

  /// <summary>
  ///   Helper class for serving static resources.
  /// </summary>
  TMCPStaticResource = class
  public
    class procedure GetResource(AConfig: IMCPConfig; AResource: TMCPResource; AResult: TReadResourceResult);
  end;

  /// <summary>
  ///   Configuration for MCP resources, templates, and UI.
  /// </summary>
  TMCPResourcesConfig = class(TMCPBaseConfig)
  private type
    TypeKindSet = set of TTypeKind;
  private const
    URI_REGEX = '[^{\}]+(?=})';
  public
    Registry: TMCPResourceRegistry;
    TemplateRegistry: TMCPTemplateRegistry;
    MimeTypes: TMCPMimeTypes;
    Schemes: TDictionary<string, string>;
    BasePath: string;

    /// <summary>
    ///   The caching hints resources/list, resources/templates/list and
    ///   resources/read answer with. Unset by default, which defers to
    ///   IMCPConfig.Server.SetCacheHints.
    /// </summary>
    CacheHints: TMCPCacheHints;

    /// <summary>
    ///   The page size resources/list and resources/templates/list answer
    ///   with - they page independently, but off the one size. Unset by
    ///   default, which defers to IMCPConfig.Server.SetPageSize.
    /// </summary>
    Paging: TMCPPaging;
  private
    function ParamIsType(AParam: TRttiParameter; ATypes: TypeKindSet): Boolean;
    function ValidUriResource(const AUri: string): Boolean;
    function FileNameToUri(const AFileName: string): string;

    /// <summary>
    ///   The size in bytes of the file behind a static resource, or 0 when it
    ///   cannot be read.
    /// </summary>
    function StaticResourceSize(AResource: TMCPResource): Int64;

    /// <summary>
    ///   Parses ATags onto AResource and applies the ones it understands:
    ///   "title=", "category=" and "disabled".
    /// </summary>
    procedure ApplyResourceTags(AResource: TMCPResourceBase; const ATags: string);

    procedure RegisterUIMethod(AClass: TClass; AMethod: TRttiMethod; AAttr: MCPAppUIAttribute);
    procedure RegisterResMethod(AClass: TClass; AMethod: TRttiMethod; AAttr: MCPResourceAttribute);
    procedure RegisterTplMethod(AClass: TClass; AMethod: TRttiMethod; AAttr: MCPTemplateAttribute);

    /// <summary>
    ///   The body of RegisterClass, run inside a batch. See TMCPToolsConfig.
    /// </summary>
    procedure RegisterClassNow(AClass: TClass);
  public
    constructor Create(AConfig: IMCPConfig);
    destructor Destroy; override;

    function AddMimeType(AEncoding: TMimeEncoding; const AMime: string; const AExt: string = ''): TMCPResourcesConfig;
    function SetBasePath(const APath: string): TMCPResourcesConfig;
    function RegisterScheme(const AScheme, APath: string): TMCPResourcesConfig;

    function RegisterClass(AClass: TClass): TMCPResourcesConfig;

    /// <summary>
    ///   What resources/list, resources/templates/list and resources/read
    ///   answer with, overriding the server-wide hints. The read is the one to
    ///   think about twice: it returns whatever the resource says today, and
    ///   often what it says depends on who asked.
    /// </summary>
    /// <returns>Self for fluent chaining</returns>
    function SetCacheHints(ATtlMs: UInt64;
      AScope: TCacheScope = TCacheScope.ScopePrivate): TMCPResourcesConfig;

    /// <summary>
    ///   How large a page resources/list and resources/templates/list answers with, overriding the server-wide
    ///   size. Zero or less turns paging off for resources alone.
    /// </summary>
    /// <returns>Self for fluent chaining</returns>
    function SetPageSize(APageSize: Integer): TMCPResourcesConfig;
    function RegisterFile(const AFileName, ADescription: string; const AMime: string = ''): TMCPResourcesConfig;

    /// <summary>
    ///   Registers a single resource-serving method directly, without needing an [McpResource] attribute.
    /// </summary>
    function RegisterResource(AClass: TClass; const AMethodName, AName, AUri: string;
      const AMime: string = ''; const ADescription: string = ''; const ATags: string = ''): TMCPResourcesConfig;

    /// <summary>
    ///   Registers a single resource-template method directly, without needing [McpTemplate]/[McpParam]
    ///   attributes. AParamNames maps the method's RTTI parameters, in declaration order, to the
    ///   uri template's {placeholder} names.
    /// </summary>
    function RegisterTemplate(AClass: TClass; const AMethodName, AName, AUriTemplate: string;
      const AParamNames: TArray<string>; const AMime: string = ''; const ADescription: string = '';
      const ATags: string = ''): TMCPResourcesConfig;

    /// <summary>
    ///   Registers a single MCP App UI method directly, without needing an [McpAppUI] attribute.
    ///   AUIConfig is an optional callback for CSP/permissions/domain configuration.
    /// </summary>
    function RegisterUI(AClass: TClass; const AMethodName, AName, AUri: string;
      const ADescription: string = ''; const ATags: string = '';
      AUIConfig: TMCPUIResourceConfigurator = nil): TMCPResourcesConfig;

    /// <summary>
    ///   Unregisters a single resource or App UI resource by its uri. Raises EMCPException
    ///   if no resource is registered under that uri.
    /// </summary>
    function UnregisterResource(const AUri: string): TMCPResourcesConfig;

    /// <summary>
    ///   Unregisters a single static file resource registered via RegisterFile, by the
    ///   same AFileName that was passed to RegisterFile (the uri is derived from it
    ///   internally). Raises EMCPException if no resource is registered for that file.
    /// </summary>
    function UnregisterFile(const AFileName: string): TMCPResourcesConfig;

    /// <summary>
    ///   Unregisters a single resource template by its uri template. Raises EMCPException
    ///   if no template is registered under that uri template.
    /// </summary>
    function UnregisterTemplate(const AUriTemplate: string): TMCPResourcesConfig;

    /// <summary>
    ///   Unregisters every resource, App UI resource, and resource template backed by
    ///   AClass, regardless of whether they were registered via attributes (RegisterClass)
    ///   or programmatically (RegisterResource/RegisterTemplate/RegisterUI). A no-op if
    ///   nothing is registered against AClass.
    /// </summary>
    function UnregisterClass(AClass: TClass): TMCPResourcesConfig;

    /// <summary>
    ///   Unregisters every resource, App UI resource, and resource template,
    ///   clearing both registries entirely. A no-op if nothing is registered.
    /// </summary>
    function ClearAll: TMCPResourcesConfig;

    /// <summary>
    ///   Adds scopes (separated by commas or semicolons) the caller's token must carry
    ///   to see and read the resource or App UI registered under AUri, or the template
    ///   registered under that uri template, however it was registered. Raises
    ///   EMCPException if neither is found.
    /// </summary>
    function RequireScope(const AUri, AScopes: string): TMCPResourcesConfig;

    function GetResource(const AUri: string): TMCPResource;
    function GetTemplate(const AUri: string): TMCPResourceTemplate;

    /// <summary>
    ///   True when at least one MCP App resource (a ui:// page, or a resource
    ///   published with the mcp-app content type) is registered
    /// </summary>
    function HasAppResources: Boolean;

    /// <summary>
    ///   Creates an instance of a class by namespace.
    ///   Used internally by the framework to instantiate tools.
    /// </summary>
    /// <param name="ANamespace">Namespace of the tool class to instantiate</param>
    /// <returns>New instance of the tool class</returns>
    /// <exception cref="EJRPCException">Raised if namespace not found</exception>
    function CreateInstance(const AUri: string): TObject;

    /// <summary>
    ///   Adds to AList the resources not disabled and, when AFilter is given,
    ///   accepted by it.
    /// </summary>
    procedure ResourceList(AList: TListResourcesResult; const AFilter: TMCPResourceFilterFunc = nil);

    /// <summary>
    ///   Adds to AList the templates not disabled and, when AFilter is given,
    ///   accepted by it.
    /// </summary>
    procedure TemplateList(AList: TListResourceTemplatesResult; const AFilter: TMCPTemplateFilterFunc = nil);
  end;

  /// <summary>
  ///   Configuration for argument completion: the providers backing the
  ///   "completion/complete" request.
  /// </summary>
  /// <remarks>
  ///   A provider answers for one argument of one prompt, or one placeholder of
  ///   one resource template. Its method may take no parameter, the value typed
  ///   so far, or that value plus the TMCPCompletionContext holding the
  ///   arguments the client has already resolved; it returns the candidates as
  ///   a TArray&lt;string&gt;, a TStrings, or a ready-made TCompleteResult.
  /// </remarks>
  /// <example>
  ///   <code>
  ///   [McpScope('demo')]
  ///   TMyPrompts = class
  ///     [McpPrompt('code_review', 'Code review', 'Reviews code')]
  ///     [McpArgument('language', 'Programming language')]
  ///     function CodeReview(const language: string): TMCPGetPromptResult;
  ///
  ///     [McpComplete('code_review', 'language')]
  ///     function CompleteLanguage(const AValue: string): TArray&lt;string&gt;;
  ///   end;
  ///
  ///   // .Completions.RegisterClass(TMyPrompts)
  ///   </code>
  /// </example>
  TMCPCompletionsConfig = class(TMCPBaseConfig)
  private
    function AddProvider(AClass: TClass; AMethod: TRttiMethod;
      ARefKind: TMCPCompletionRefKind; const ATarget, AArgument: string): TMCPCompletionProvider;
    function FindMethod(AClass: TClass; const AMethodName: string): TRttiMethod;
  public
    Registry: TMCPCompletionRegistry;
  public
    constructor Create(AConfig: IMCPConfig);
    destructor Destroy; override;

    /// <summary>
    ///   Registers every [McpComplete] / [McpCompleteTemplate] method of AClass.
    ///   [McpComplete] prompt names are scoped with [McpScope] exactly as the
    ///   prompts themselves are; [McpCompleteTemplate] uris never are.
    /// </summary>
    function RegisterClass(AClass: TClass): TMCPCompletionsConfig;

    /// <summary>
    ///   Registers a single prompt-argument completion method directly, without
    ///   needing an [McpComplete] attribute. APromptName is the MCP-facing name,
    ///   scope included.
    /// </summary>
    function RegisterCompletion(AClass: TClass; const AMethodName, APromptName,
      AArgument: string): TMCPCompletionsConfig;

    /// <summary>
    ///   Registers a single resource-template completion method directly,
    ///   without needing an [McpCompleteTemplate] attribute.
    /// </summary>
    function RegisterTemplateCompletion(AClass: TClass; const AMethodName,
      AUriTemplate, AArgument: string): TMCPCompletionsConfig;

    /// <summary>
    ///   Unregisters the provider for one argument of one prompt. Raises
    ///   EMCPException if nothing is registered for that pair.
    /// </summary>
    function UnregisterCompletion(const APromptName, AArgument: string): TMCPCompletionsConfig;

    /// <summary>
    ///   Unregisters the provider for one placeholder of one resource template.
    ///   Raises EMCPException if nothing is registered for that pair.
    /// </summary>
    function UnregisterTemplateCompletion(const AUriTemplate, AArgument: string): TMCPCompletionsConfig;

    /// <summary>
    ///   Unregisters every provider backed by AClass, however it was registered.
    ///   A no-op if none is.
    /// </summary>
    function UnregisterClass(AClass: TClass): TMCPCompletionsConfig;

    /// <summary>
    ///   Unregisters every provider, clearing the registry entirely.
    /// </summary>
    function ClearAll: TMCPCompletionsConfig;

    /// <summary>
    ///   The provider for a (reference, argument) pair, or nil when none is
    ///   registered or the one registered is disabled.
    /// </summary>
    function Find(ARefKind: TMCPCompletionRefKind; const ATarget,
      AArgument: string): TMCPCompletionProvider;

    /// <summary>
    ///   Whether any provider is registered, which is what makes the server
    ///   advertise the "completions" capability.
    /// </summary>
    function HasProviders: Boolean;
  end;

  /// <summary>
  ///   The notification subscription state of the server, and the four
  ///   notifications application code raises for it.
  /// </summary>
  /// <remarks>
  ///   One section, two jobs, because they are two ends of one pipeline: the
  ///   registry holds what is listening, the publishers are what speaks. What a
  ///   publisher sends is filtered by the filter each stream was acknowledged
  ///   with, so a caller never has to know whether anybody is listening - and
  ///   publishing to nobody costs nothing.
  ///
  ///   Everything here is callable from any thread: a tool, a file watcher, a
  ///   database trigger, or the registration methods of the Tools, Prompts and
  ///   Resources sections, which fire the matching list_changed on their own.
  ///
  ///   A note on what "changed" means for a resource: ResourceUpdated is for a
  ///   uri this server already serves, and one it does not is dropped rather
  ///   than announced - a subscription names concrete uris, and telling a client
  ///   about one it cannot then read is a worse answer than silence.
  /// </remarks>
  TMCPSubscriptionsConfig = class(TMCPBaseConfig)
  public type
    /// <summary>
    ///   The three list-changed notifications, as the sections that raise them
    ///   name them. Named "list" and not after the section: "Tools" and
    ///   "Resources" are already declared in this unit's scope.
    /// </summary>
    TMCPChangedKind = (ToolsList, PromptsList, ResourcesList);
  private
    FRegistry: TMCPSubscriptionRegistry;

    /// <summary>
    ///   The cap each subscription's queue is made with. MCP_SUBSCRIPTION_QUEUE_CAP
    ///   unless the server says otherwise.
    /// </summary>
    FQueueCap: Integer;

    /// <summary>
    ///   See KeepAliveInterval.
    /// </summary>
    FKeepAliveInterval: Integer;

    /// <summary>
    ///   How deep inside a registration batch this section is. See Batch.
    /// </summary>
    FBatchDepth: Integer;

    /// <summary>
    ///   The list_changed notifications a batch has earned so far but not yet
    ///   sent.
    /// </summary>
    FPending: set of TMCPChangedKind;

    /// <summary>
    ///   The server-side response cache, told about every change announced
    ///   here. nil unless IStorageConfig turned response caching on.
    /// </summary>
    /// <remarks>
    ///   Unsafe, so no reference is counted: the middleware list owns the
    ///   cache and frees it before this section at shutdown, and the cache
    ///   clears this field from its destructor.
    /// </remarks>
    [Unsafe] FCacheInvalidation: IMCPCacheInvalidation;

    function GetMaxSubscriptions: Integer;
    procedure SetMaxSubscriptions(const AValue: Integer);

    procedure Publish(ANotification: TJRPCNotification);

    /// <summary>
    ///   Sends what FPending holds, then clears it. Only the outermost batch
    ///   calls this, which is why it is not where KindDirty goes.
    /// </summary>
    procedure FlushPending;
  public
    constructor Create(AConfig: IMCPConfig);
    destructor Destroy; override;

    /// <summary>
    ///   The server's live subscriptions. Empty until a client opens one, and
    ///   emptied by the transport as each stream ends.
    /// </summary>
    property Registry: TMCPSubscriptionRegistry read FRegistry;

    /// <summary>
    ///   How many notifications one subscription's queue holds before it closes
    ///   and the stream is ended, the client told to reconnect.
    /// </summary>
    /// <remarks>
    ///   Read by the listen endpoint when it opens a subscription, which makes
    ///   its queue with this cap; changing it affects streams opened afterwards.
    ///   Default MCP_SUBSCRIPTION_QUEUE_CAP.
    /// </remarks>
    property QueueCap: Integer read FQueueCap write FQueueCap;

    /// <summary>
    ///   How many subscription streams the server holds at once; a listen over
    ///   the cap is refused with 400 + -32600. 0 for no cap. Default
    ///   MCP_SUBSCRIPTION_MAX.
    /// </summary>
    /// <remarks>
    ///   Deployment-wide, not per client: with no sessions the server has no
    ///   client to count against, only streams - and each stream holds a
    ///   connection, and on Indy or an ISAPI host a thread, for as long as it
    ///   is open. This is the number that bounds them.
    /// </remarks>
    property MaxSubscriptions: Integer read GetMaxSubscriptions write SetMaxSubscriptions;

    /// <summary>
    ///   How long, in milliseconds, a stream may stay silent before the
    ///   transport writes a keep-alive comment on it. Default
    ///   MCP_SUBSCRIPTION_KEEPALIVE_MS.
    /// </summary>
    /// <remarks>
    ///   The keep-alive is also how a dead client is found: a half-open TCP
    ///   connection reports itself connected until a write to it fails, so the
    ///   interval is also the longest a dead stream holds its thread.
    /// </remarks>
    property KeepAliveInterval: Integer read FKeepAliveInterval write FKeepAliveInterval;

    /// <summary>
    ///   The server-side response cache the four publishers below also
    ///   invalidate, so that one call keeps both the listening clients and the
    ///   cache right. nil, the default, invalidates nothing.
    /// </summary>
    /// <remarks>
    ///   Set by IStorageConfig when response caching is on, and cleared by the
    ///   cache itself when it is destroyed. Not reference counted (see the
    ///   field). Set it at startup only: it is not synchronised with requests
    ///   in flight.
    /// </remarks>
    property CacheInvalidation: IMCPCacheInvalidation read FCacheInvalidation write FCacheInvalidation;

    /// <summary>
    ///   Tells every subscription that does not want AUri to say so, and every
    ///   one that does that it should read it again.
    /// </summary>
    /// <remarks>
    ///   The call to make from wherever the resource's content actually changes
    ///   - the write that invalidates it, not the read that observes it. Sent
    ///   under the exact uri the client subscribed to; see
    ///   TSubscriptionFilter.WantsResource for why a sub-resource is not a
    ///   match.
    ///
    ///   The response cache (CacheInvalidation) is told first, whether or not
    ///   AUri is registered: a resource that was unregistered and then
    ///   announced must still stop being served from the cache.
    /// </remarks>
    procedure ResourceUpdated(const AUri: string);

    /// <summary>
    ///   Tells every subscription that asked about the tool list that it
    ///   changed.
    /// </summary>
    procedure ToolsChanged;

    /// <summary>
    ///   Tells every subscription that asked about the prompt list that it
    ///   changed.
    /// </summary>
    procedure PromptsChanged;

    /// <summary>
    ///   Tells every subscription that asked about the resource list that it
    ///   changed.
    /// </summary>
    procedure ResourcesChanged;

    /// <summary>
    ///   Marks a list_changed notification as owed, and raises it at the end of
    ///   the batch in progress.
    /// </summary>
    /// <remarks>
    ///   Not a millisecond-based debounce. What has to be coalesced is the
    ///   registration of one class, which registers its methods one at a time
    ///   and would otherwise announce a tool list it was still writing; that is
    ///   a batch, not an interval, and a batch needs no timer.
    /// </remarks>
    procedure KindDirty(AKind: TMCPChangedKind);

    /// <summary>
    ///   Runs ADo as one batch: the list_changed notifications the work earns
    ///   are sent once, when it ends, and not once per item registered.
    /// </summary>
    /// <remarks>
    ///   Batches nest, and only the outermost one sends. A body that raises
    ///   still flushes - the registrations it managed before failing are real,
    ///   and a client that has them but was never told is the worse half of the
    ///   two.
    /// </remarks>
    procedure Batch(ADo: TProc);
  end;

  /// <summary>
  ///   Main implementation of IMCPConfig, aggregating all configuration sections.
  /// </summary>
  [Implements(IMCPConfig)]
  TMCPConfig = class(TJRPCConfiguration, IMCPConfig)
  private
    FServer: TMCPServerConfig;
    FSecurity: TMCPSecurityConfig;
    FMessageHandling: TMCPMessageHandlingConfig;

    FTools: TMCPToolsConfig;
    FPrompts: TMCPPromptsConfig;
    FResources: TMCPResourcesConfig;
    FCompletions: TMCPCompletionsConfig;
    FSubscriptions: TMCPSubscriptionsConfig;

    /// <summary>
    ///   Puts the two middleware that enforce the per-request contracts of the
    ///   specification - TMCPRequestHeadersMiddleware and
    ///   TMCPRequestMetaMiddleware - in the chain of the server, once each.
    /// </summary>
    /// <remarks>
    ///   Unlike CORS or the static token, these are not registered by the call
    ///   that configures them: the request-metadata headers and the per-request
    ///   "_meta" are what MCP 2026-07-28 requires of every server, so they go in
    ///   whenever a configuration is applied. SetHeaderValidation(Off) and
    ///   SetMetaValidation(Off) are what keep them out - a server that wants
    ///   none of one pays nothing for it.
    /// </remarks>
    procedure EnsureProtocolMiddleware;
  public
    constructor Create(AApp: IJRPCApplication); override;
    destructor Destroy; override;

    function ApplyConfig: IJRPCApplication; override;

    { IMCPConfig }
    function Server: TMCPServerConfig;
    function Security: TMCPSecurityConfig;
    function Tools: TMCPToolsConfig;
    function Prompts: TMCPPromptsConfig;
    function Resources: TMCPResourcesConfig;
    function Completions: TMCPCompletionsConfig;
    function MessageHandling: TMCPMessageHandlingConfig;
    function Subscriptions: TMCPSubscriptionsConfig;
    function GetConstructorProxy(const AName: string; out AProxy: TJRPCConstructorProxy): Boolean;
  end;


implementation

uses
  System.TypInfo,
  System.IOUtils,
  System.RegularExpressions,
  Neon.Core.Types,
  Neon.Core.Utils,

  MCPConnect.JRPC.Middleware,
  MCPConnect.MCP.Middleware.Default,
  MCPConnect.MCP.Middleware.Headers,
  MCPConnect.MCP.Middleware.RequestMeta,
  MCPConnect.MCP.UriTemplate,
  // Linked for its initialization section, which registers the standard MCP methods (server/discover, tools/*,
  // resources/*, ...). Every MCP server configures IMCPConfig, so the methods can no longer go missing because the
  // application left this unit out of its uses clause (-32601 on every call).
  MCPConnect.MCP.Server.Api;

/// <summary>
///   A text to leave out when it is empty: a NullString takes an empty string as a value, which would emit "description": ""
///   for one that was not given.
/// </summary>
function OptionalText(const AText: string): NullString;
begin
  if AText.IsEmpty then
    Result := nil
  else
    Result := AText;
end;

constructor TMCPConfig.Create(AApp: IJRPCApplication);
begin
  inherited;
  FServer := TMCPServerConfig.Create(Self);
  FSecurity := TMCPSecurityConfig.Create(Self);
  FMessageHandling := TMCPMessageHandlingConfig.Create(Self);

  FTools := TMCPToolsConfig.Create(Self);
  FPrompts := TMCPPromptsConfig.Create(Self);
  FResources := TMCPResourcesConfig.Create(Self);
  FCompletions := TMCPCompletionsConfig.Create(Self);
  FSubscriptions := TMCPSubscriptionsConfig.Create(Self);
end;

procedure TMCPConfig.EnsureProtocolMiddleware;
var
  LMiddleware: TMiddlewareList;

  procedure EnsureOne(AClass: TMiddlewareClass; ALevel: TMCPValidationLevel);
  begin
    if (ALevel = TMCPValidationLevel.Off) or LMiddleware.Contains(AClass) then
      Exit;

    LMiddleware.Add(AClass);
  end;

begin
  if not Assigned(FApplication) then
    Exit;

  // FApplication, and not BackToApp: BackToApp is ApplyConfig, and this runs
  // from inside it.
  LMiddleware := FApplication.GetMiddlewareList as TMiddlewareList;
  if not Assigned(LMiddleware) then
    Exit;

  EnsureOne(TMCPRequestHeadersMiddleware, FSecurity.HeaderValidation);
  EnsureOne(TMCPRequestMetaMiddleware, FSecurity.MetaValidation);

  // TCORSMiddleware is also the Origin check, and that one is not opt-in
  // either: a server that says nothing about origins still refuses a request
  // from a page that has no business driving it. SetOriginPolicy(Off) is what
  // keeps it out, and SetCORS/SetAllowedOrigins put it in on their own.
  if FSecurity.OriginPolicy <> TMCPOriginPolicy.Off then
    if not LMiddleware.Contains(TCORSMiddleware) then
      LMiddleware.Add(TCORSMiddleware);
end;

function TMCPConfig.ApplyConfig: IJRPCApplication;
begin
  EnsureProtocolMiddleware;
  Result := inherited;
end;

destructor TMCPConfig.Destroy;
begin
  FSubscriptions.Free;
  FCompletions.Free;
  FPrompts.Free;
  FResources.Free;
  FTools.Free;

  FMessageHandling.Free;
  FSecurity.Free;
  FServer.Free;
  inherited;
end;

function TMCPConfig.GetConstructorProxy(const AName: string; out AProxy: TJRPCConstructorProxy): Boolean;
begin
  Result := FMessageHandling.Registry.GetConstructorProxy(AName, AProxy);
  if not Result then
    Result := TJRPCRegistry.Instance.GetConstructorProxy(AName, AProxy);
end;

function TMCPConfig.MessageHandling: TMCPMessageHandlingConfig;
begin
  Result := FMessageHandling;
end;

function TMCPConfig.Prompts: TMCPPromptsConfig;
begin
  Result := FPrompts;
end;

function TMCPConfig.Resources: TMCPResourcesConfig;
begin
  Result := FResources;
end;

function TMCPConfig.Subscriptions: TMCPSubscriptionsConfig;
begin
  Result := FSubscriptions;
end;

function TMCPConfig.Completions: TMCPCompletionsConfig;
begin
  Result := FCompletions;
end;

function TMCPConfig.Tools: TMCPToolsConfig;
begin
  Result := FTools;
end;

function TMCPConfig.Security: TMCPSecurityConfig;
begin
  Result := FSecurity;
end;

function TMCPConfig.Server: TMCPServerConfig;
begin
  Result := FServer;
end;

function TMCPToolsConfig.BackToMCP: IMCPConfig;
begin
  for var cfg in Configs do
    cfg.Free;
  Configs.Clear;
  Result := inherited;
end;

constructor TMCPToolsConfig.Create(AConfig: IMCPConfig);
begin
  inherited;
  Registry := TMCPToolRegistry.Create([doOwnsValues]);
  Configs := TObjectList<TMCPToolConfig>.Create(False);
  SetSchemaNeonConfig(TNeonConfiguration.Camel);
end;

destructor TMCPToolsConfig.Destroy;
begin
  Registry.Free;
  for var cfg in Configs do
    cfg.Free;
  Configs.Free;
  inherited;
end;

function TMCPToolsConfig.CreateInstance(const ATool: string): TObject;
var
  LTool: TMCPTool;
begin
  if not Registry.TryGetValue(ATool, LTool) then
    raise EMCPException.CreateFmt(SToolNotFoundFmt, [ATool]);

  Result := TRttiUtils.CreateInstance(LTool.ToolClass);
end;

procedure TMCPToolsConfig.EndTool(AConfig: TMCPToolConfig);
begin
  WriteTool(AConfig);
  WriteInputSchema(AConfig);

  if AConfig.Tags.Exists('structured') then
    WriteOutputSchema(AConfig);

  Registry.Add(AConfig.Name, AConfig);
  Configs.Remove(AConfig);

  // Committed, so it is now a fact a client should hear about. Outside a batch
  // this is the end of one RegisterTool(...).WithParam(...).EndTool chain; inside
  // one - RegisterClass - it waits for the class to finish registering.
  FConfig.Subscriptions.KindDirty(TMCPSubscriptionsConfig.TMCPChangedKind.ToolsList);
end;

function TMCPToolsConfig.ListEnabled(const AFilter: TMCPToolFilterFunc): TListToolsResult;
begin
  Result := TListToolsResult.Create;
  for var pair in Registry do
    if not pair.Value.Disabled and (not Assigned(AFilter) or AFilter(pair.Value)) then
      Result.Tools.Add(pair.Value);
end;

function TMCPToolsConfig.SetCacheHints(ATtlMs: UInt64;
  AScope: TCacheScope): TMCPToolsConfig;
begin
  CacheHints := TMCPCacheHints.Create(ATtlMs, AScope);
  Result := Self;
end;

function TMCPToolsConfig.SetPageSize(APageSize: Integer): TMCPToolsConfig;
begin
  Paging := TMCPPaging.Create(APageSize);
  Result := Self;
end;

function TMCPToolsConfig.RegisterClass(AClass: TClass): TMCPToolsConfig;
var
  LConfig: IMCPConfig;
begin
  // One class is one change to the list, however many tools it declares: the
  // batch is what keeps a twelve-tool class from announcing a tool list it is
  // still in the middle of writing.
  LConfig := FConfig;
  LConfig.Subscriptions.Batch(
    procedure
    begin
      RegisterClassNow(AClass);
    end);

  Result := Self;
end;

procedure TMCPToolsConfig.RegisterClassNow(AClass: TClass);
var
  LScope: string;
  LClassType: TRttiType;
  LAppAttr: MCPAppAttribute;
  LToolAttr: MCPToolAttribute;
  LScopeAttr: MCPScopeAttribute;
  LTool: TMCPTool;
begin
  LScope := '';
  LClassType := TRttiUtils.Context.GetType(AClass);
  LScopeAttr := TRttiUtils.FindAttribute<MCPScopeAttribute>(LClassType);
  if Assigned(LScopeAttr) then
    LScope := LScopeAttr.Name + FConfig.Server.ScopeSeparator;

  // Registers all the tools found in AClass
  for var LMethod in LClassType.GetMethods do
  begin
    LToolAttr := TRttiUtils.FindAttribute<MCPToolAttribute>(LMethod);
    if not Assigned(LToolAttr) then
      Continue;

    LTool := TMCPTool.Create;
    try
      LTool.Name := LScope + LToolAttr.Name;
      LTool.Description := OptionalText(LToolAttr.Description);
      LTool.ToolClass := AClass;
      LTool.Method := LMethod;
      LTool.RequiredScopes := GetRequiredScopes(AClass, LMethod);

      LAppAttr := TRttiUtils.FindAttribute<MCPAppAttribute>(LMethod);
      if Assigned(LAppAttr) then
        LToolAttr.Tags.TagMap.AddOrSetValue('app', LAppAttr.UI);

      for var tag in LToolAttr.Tags.TagMap do
        LTool.Tags.TagMap.Add(tag.Key, tag.Value);

      // The [McpApp] tags apply to the tool too. They go on the tool, not on the
      // attribute (RTTI caches attributes for the process lifetime); on a clash
      // the [McpTool] tags win, and 'app' always comes from the UI uri
      if Assigned(LAppAttr) then
        for var tag in LAppAttr.Tags.TagMap do
          if not LTool.Tags.TagMap.ContainsKey(tag.Key) then
            LTool.Tags.TagMap.Add(tag.Key, tag.Value);

      // Fill the tool's parameters
      for var par in LMethod.GetParameters do
      begin
        var attr := par.GetAttribute<MCPParamAttribute>;
          if not Assigned(attr) then
            raise EJRPCException.Create(SNonAnnotatedParamsNotPermitted);

        var toolPar := TMCPToolParam.Create;
        LTool.MethodParams.Add(toolPar);
        toolPar.Param := par;
        toolPar.ParamName := par.Name;
        toolPar.Name := attr.Name;
        toolPar.Description := attr.Description;
        for var tag in attr.Tags.TagMap do
          toolPar.Tags.TagMap.Add(tag.Key, tag.Value);
      end;

      WriteTool(LTool);
      WriteInputSchema(LTool);

      if LTool.Tags.Exists('structured') then
        WriteOutputSchema(LTool);

      Registry.Add(LTool.Name, LTool);
    except
      LTool.Free;
      raise;
    end;
  end;

  FConfig.Subscriptions.KindDirty(TMCPSubscriptionsConfig.TMCPChangedKind.ToolsList);
end;

function TMCPToolsConfig.RegisterTool(AClass: TClass;
  const AMethodName, AName, ADescription, ATags: string): TMCPToolConfig;
var
  LClassType: TRttiType;
  LMethod: TRttiMethod;
begin
  LClassType := TRttiUtils.Context.GetType(AClass);
  LMethod := LClassType.GetMethod(AMethodName);
  if not Assigned(LMethod) then
    raise EMCPException.CreateFmt(SMethodInClassNotFoundFmt, [AMethodName, AClass.ClassName]);

  Result := TMCPToolConfig.Create(Self);
  // Add the tool in the Configs list: to be moved on the EndTool call or collected at the end
  Configs.Add(Result);

  Result.ToolClass := AClass;
  Result.MethodName := AMethodName;
  Result.Method := LMethod;
  // Attributes are honored here too: leaving them out would open what they close
  Result.RequiredScopes := GetRequiredScopes(AClass, LMethod);

  Result.Name := AName;
  Result.Description := OptionalText(ADescription);
  Result.Tags.TagMap.Clear;
  Result.Tags.Parse(ATags);
end;

function TMCPToolsConfig.UnregisterTool(const AName: string): TMCPToolsConfig;
begin
  if not Registry.ContainsKey(AName) then
    raise EMCPException.CreateFmt(SToolNotFoundFmt, [AName]);

  Registry.Remove(AName);
  FConfig.Subscriptions.KindDirty(TMCPSubscriptionsConfig.TMCPChangedKind.ToolsList);
  Result := Self;
end;

function TMCPToolsConfig.UnregisterClass(AClass: TClass): TMCPToolsConfig;
var
  LNames: TArray<string>;
  LConfig: IMCPConfig;
begin
  LConfig := FConfig;
  LConfig.Subscriptions.Batch(
    procedure
    begin
      LNames := [];
      for var pair in Registry do
        if pair.Value.ToolClass = AClass then
          LNames := LNames + [pair.Key];

      for var name in LNames do
        Registry.Remove(name);

      if Length(LNames) > 0 then
        LConfig.Subscriptions.KindDirty(TMCPSubscriptionsConfig.TMCPChangedKind.ToolsList);
    end);

  Result := Self;
end;

function TMCPToolsConfig.ClearAll: TMCPToolsConfig;
var
  LWasEmpty: Boolean;
  LConfig: IMCPConfig;
begin
  LWasEmpty := Registry.Count = 0;
  LConfig := FConfig;
  LConfig.Subscriptions.Batch(
    procedure
    begin
      Registry.Clear;

      if not LWasEmpty then
        LConfig.Subscriptions.KindDirty(TMCPSubscriptionsConfig.TMCPChangedKind.ToolsList);
    end);

  Result := Self;
end;

function TMCPToolsConfig.RequireScope(const AName, AScopes: string): TMCPToolsConfig;
var
  LTool: TMCPTool;
begin
  if not Registry.TryGetValue(AName, LTool) then
    raise EMCPException.CreateFmt(SToolNotFoundFmt, [AName]);

  LTool.RequiredScopes := TMCPScopeList.Merge(LTool.RequiredScopes, TMCPScopeList.Parse(AScopes));
  Result := Self;
end;

function TMCPToolsConfig.ListComplete: TListToolsResult;
begin
  Result := TListToolsResult.Create;
  for var pair in Registry do
    Result.Tools.Add(pair.Value);
end;

procedure TMCPToolsConfig.FilterList(AList: TListToolsResult; AFilter: TMCPToolFilterFunc);
begin
  for var pair in Registry do
    if AFilter(pair.Value) then
      AList.Tools.Add(pair.Value);
end;

function TMCPToolsConfig.SetSchemaNeonConfig(const ANeonConfig: INeonConfiguration): TMCPToolsConfig;
begin
  Result := SetSchemaNeonConfig(TNeonSchemaConfiguration.Wrap(ANeonConfig));
end;

function TMCPToolsConfig.SetSchemaNeonConfig(const ASchemaConfig: INeonSchemaConfiguration): TMCPToolsConfig;
begin
  if Assigned(ASchemaConfig) then
    SchemaConfig := ASchemaConfig
  else
    SchemaConfig := TNeonSchemaConfiguration.Default;

  // Wrap substitutes Neon's default for a nil configuration, so this is never
  // nil: the invoker serializes results with it
  NeonConfig := SchemaConfig.Neon;
  Result := Self;
end;

procedure TMCPToolsConfig.WriteTool(ATool: TMCPTool);
var
  LIcon: TMCPIcon;
begin
  // Caught here, at registration, rather than left for the client to reject:
  // both the attribute and the programmatic path pass through WriteTool, and
  // the name checked is the scoped one the client actually sees
  if not IsValidToolName(ATool.Name) then
    raise EMCPException.CreateFmt(SToolNameInvalidFmt,
      [ATool.Name, MCP_TOOL_NAME_MAX_LENGTH]);

  if SetIcon(ATool.Tags.GetValueAs<string>('icon'), LIcon) then
    ATool.Icons := ATool.Icons + [LIcon];

  // Assigned only when present, as for a resource (see ApplyResourceTags)
  if ATool.Tags.Exists('title') then
    ATool.Title := ATool.Tags.GetValueAs<string>('title');

  ATool.Category := ATool.Tags.GetValueAs<string>('category');
  ATool.Disabled := ATool.Tags.GetBoolValue('disabled');

  if ATool.Tags.Exists('app') then
    ATool.UI.ResourceUri := ATool.Tags.GetValueAs<string>('app');

  if ATool.Tags.Exists('readonly') then
    ATool.Annotations.ReadOnlyHint := ATool.Tags.GetBoolValue('readonly');
  if ATool.Tags.Exists('destructive') then
    ATool.Annotations.DestructiveHint := ATool.Tags.GetBoolValue('destructive');
  if ATool.Tags.Exists('idempotent') then
    ATool.Annotations.IdempotentHint := ATool.Tags.GetBoolValue('idempotent');
  if ATool.Tags.Exists('openworld') then
    ATool.Annotations.OpenWorldHint := ATool.Tags.GetBoolValue('openworld');
end;

/// <summary>
///   The text of a "default=" tag as a value of the JSON type the schema asks
///   for, or nil when it is not one. Only a string, a number and a boolean can
///   be written in a tag.
/// </summary>
function ParamDefaultToJSON(ASchema: TJSONObject; const AText: string): TJSONValue;
var
  LType: string;
  LInteger: Int64;
  LNumber: Double;
  LEnum, LEntry: TJSONValue;
begin
  Result := nil;
  LType := SchemaJSONType(ASchema);

  if LType = 'string' then
  begin
    LEnum := ASchema.GetValue('enum');
    if LEnum is TJSONArray then
    begin
      // An enum: the tag may have the Delphi name, whatever the case the
      // schema writes it in
      for LEntry in TJSONArray(LEnum) do
        if SameText(LEntry.Value, AText) then
          Exit(TJSONString.Create(LEntry.Value));
      Exit;
    end;
    Result := TJSONString.Create(AText);
  end
  else if LType = 'integer' then
  begin
    if TryStrToInt64(AText, LInteger) then
      Result := TJSONNumber.Create(LInteger);
  end
  else if LType = 'number' then
  begin
    if TryStrToFloat(AText, LNumber, TFormatSettings.Invariant) then
      Result := TJSONNumber.Create(LNumber);
  end
  else if LType = 'boolean' then
  begin
    if SameText(AText, 'true') or SameText(AText, 'false') then
      Result := TJSONBool.Create(SameText(AText, 'true'));
  end;
end;

procedure TMCPToolsConfig.WriteInputSchema(ATool: TMCPTool);
var
  LInputSchema: TJSONObject;
  LSchemaConfig: INeonSchemaConfiguration;
begin
  if ATool.MethodParams.Count <> Length(ATool.Method.GetParameters) then
    raise EJRPCException.Create(SNonConfiguredParamsNotPermitted);

  // A configuration of its own for this tool, since the resolver captures it:
  // setting the resolver on the shared SchemaConfig would race with a tool
  // registered on another thread. The Neon configuration is shared, not copied
  LSchemaConfig := TNeonSchemaConfiguration.Wrap(SchemaConfig.Neon)
    .SetVersion(SchemaConfig.Version)
    .SetClosedSchema(SchemaConfig.ClosedSchema);

  // One generator for the whole method, so that a type several parameters
  // reference - or one that references itself - gets a single definition at
  // the root of the inputSchema, where its "$ref" points
  try
    LSchemaConfig.SetParamResolver(
      procedure (AParam: TRttiParameter; var AInfo: TNeonParamSchemaInfo)
      var
        LToolParam: TMCPToolParam;
      begin
        LToolParam := ATool.FindMCPParam(AParam.Name);
        if not Assigned(LToolParam) then
          raise EJRPCException.CreateFmt(SParamHasNoConfigurationFmt, [AParam.Name]);

        AInfo.Name := LToolParam.Name;
        // Empty keeps whatever a [JsonSchema('description=...')] wrote
        AInfo.Description := LToolParam.Description;
        // Asked for unless a tag says otherwise. Skip stays as Neon set it: a
        // pure "out" parameter (or one marked [NeonIgnore]) is not an input the
        // client can supply
        AInfo.Required := not (LToolParam.Tags.GetBoolValue(MCP_TOOL_PARAM_OPTIONAL_TAG) or
          LToolParam.Tags.Exists(MCP_TOOL_PARAM_DEFAULT_TAG));
      end);

    LInputSchema := TNeonSchemaGenerator.MethodParamsToSchema(ATool.Method, LSchemaConfig);
  except
    // Neon knows the parameters but not the tool they belong to, and during a
    // RegisterClass the tool is what tells the developer where to look
    on E: ENeonException do
      raise EMCPException.CreateFmt(SToolSchemaFailedFmt, [ATool.Name, E.Message]);
  end;

  try
    WriteParamHeaders(ATool, LInputSchema);
    WriteParamDefaults(ATool, LInputSchema);
  except
    LInputSchema.Free;
    raise;
  end;

  ATool.ExchangeInputSchema(LInputSchema);
end;

procedure TMCPToolsConfig.WriteOutputSchema(ATool: TMCPTool);
var
  LJSONObj: TJSONObject;
  LType: TRttiType;
  LPayload: TRttiType;
begin
  LType := ATool.Method.ReturnType;
  if not Assigned(LType) then
    raise EMCPException.Create(SToolMustBeFunction);

  // A tool answering through a TMCPResponse<T> describes T: the box is a
  // carrier the invoker opens, and never reaches the client. The bare
  // TMCPResponse says nothing about what it holds, so a tool that asks for a
  // schema while using it is asking for a schema of nothing
  if (LType.TypeKind = tkClass) and LType.AsInstance.MetaclassType.InheritsFrom(TMCPResponse) then
  begin
    LPayload := TMCPResponseClass(LType.AsInstance.MetaclassType).PayloadType;
    if not Assigned(LPayload) then
      raise EMCPException.CreateFmt(SToolResponseNeedsPayloadFmt, [ATool.Name]);
    LType := LPayload;
  end;

  // Any JSON Schema 2020-12 will do here since SEP-2106: an outputSchema
  // describes whatever the tool answers with, and that is no longer required to
  // be an object - a tool that returns a list of users describes a list. Only
  // the *input* schema still has a root type it must have, tool arguments being
  // JSON objects by definition (see WriteInputSchema).
  // The method's [JsonSchema] (description, ...) applies to the payload too:
  // Delphi has nowhere else to put an attribute about a result
  try
    LJSONObj := TNeonSchemaGenerator.MethodResultToSchema(ATool.Method, LType, SchemaConfig);
  except
    on E: ENeonException do
      raise EMCPException.CreateFmt(SToolSchemaFailedFmt, [ATool.Name, E.Message]);
  end;

  ATool.ExchangeOutputSchema(LJSONObj);
end;

procedure TMCPToolsConfig.WriteParamHeaders(ATool: TMCPTool; ASchema: TJSONObject);
var
  LProps: TJSONObject;
  LParamSchema: TJSONObject;
  LHeaders: TDictionary<string, string>;
begin
  LProps := ASchema.GetValue('properties') as TJSONObject;

  // Header name (lowercased) -> the parameter that claimed it, so that the
  // uniqueness rule can name both sides of a collision
  LHeaders := TDictionary<string, string>.Create;
  try
    // Declaration order, so that a collision is reported the same way round
    // whichever API registered the parameters
    for var LParam in ATool.Method.GetParameters do
    begin
      var par := ATool.FindMCPParam(LParam.Name);

      // A parameter the schema left out (an "out" one) is no input, and has
      // no value a client could mirror into a header
      LParamSchema := LProps.GetValue(par.Name) as TJSONObject;
      if not Assigned(LParamSchema) then
        Continue;

      WriteParamHeader(ATool, par, LParamSchema, LHeaders);
    end;
  finally
    LHeaders.Free;
  end;
end;

procedure TMCPToolsConfig.WriteParamDefaults(ATool: TMCPTool; ASchema: TJSONObject);
var
  LProps, LParamSchema: TJSONObject;
  LParam: TMCPToolParam;
  LText: string;
  LDefault: TJSONValue;
begin
  LProps := ASchema.GetValue('properties') as TJSONObject;

  for LParam in ATool.MethodParams do
  begin
    if not LParam.Tags.Exists(MCP_TOOL_PARAM_DEFAULT_TAG) then
      Continue;

    LParamSchema := LProps.GetValue(LParam.Name) as TJSONObject;
    if not Assigned(LParamSchema) then
      Continue;

    LText := LParam.Tags.GetValueAs<string>(MCP_TOOL_PARAM_DEFAULT_TAG);
    LDefault := ParamDefaultToJSON(LParamSchema, LText);
    if not Assigned(LDefault) then
      raise EMCPException.CreateFmt(SParamDefaultInvalidFmt, [ATool.Name, LText, LParam.Name]);

    // One that a [JsonSchema('default=...')] wrote
    LParamSchema.RemovePair('default').Free;
    LParamSchema.AddPair('default', LDefault);
  end;
end;

procedure TMCPToolsConfig.WriteParamHeader(ATool: TMCPTool; AParam: TMCPToolParam; 
  ASchema: TJSONObject; AHeaders: TDictionary<string, string>);
var
  LHeaderName, LOwner, LJSONType: string;
begin
  if not AParam.Tags.Exists(MCP_TOOL_PARAM_HEADER_TAG) then
    Exit;

  LHeaderName := AParam.Tags.GetValueAs<string>(MCP_TOOL_PARAM_HEADER_TAG);

  // All three are checked here rather than left to the client, because the
  // client's remedy for an annotation it rejects is to drop the whole tool from
  // tools/list: a typo in a routing hint would take the tool off the wire
  // without anybody being told which one, or why.
  if not IsValidHeaderParamName(LHeaderName) then
    raise EMCPException.CreateFmt(SParamHeaderNameInvalidFmt,
      [ATool.Name, LHeaderName, AParam.Name]);

  if AHeaders.TryGetValue(LHeaderName.ToLower, LOwner) then
    raise EMCPException.CreateFmt(SParamHeaderNameDuplicateFmt,
      [ATool.Name, LOwner, AParam.Name, LHeaderName]);

  // Only a primitive can be mirrored, and "number" is excluded even though it
  // is one: a header carries the decimal rendering of a value the body carries
  // as a double, and the two do not round-trip.
  LJSONType := SchemaJSONType(ASchema);
  if (LJSONType <> 'integer') and (LJSONType <> 'string') and
     (LJSONType <> 'boolean') then
    raise EMCPException.CreateFmt(SParamHeaderTypeFmt,
      [ATool.Name, AParam.Name, LJSONType]);

  AHeaders.Add(LHeaderName.ToLower, AParam.Name);
  ASchema.AddPair(MCP_SCHEMA_HEADER_KEYWORD, LHeaderName);
end;

constructor TMCPServerConfig.Create(AConfig: IMCPConfig);
begin
  inherited;
  WriterRegistry := TMCPWriterRegistry.Create;

  IconFolder := '';
  ScopeSeparator := '_';  // Default separator
  Capabilities := nil;

  // A server SHOULD say who it is in every result, so saying so is the default
  SendServerInfo := True;

  // The registry publishes every change it sees, so the promise is one this
  // server can keep
  ListChanged := True;
end;

function TMCPServerConfig.SetSendServerInfo(AEnable: Boolean): TMCPServerConfig;
begin
  SendServerInfo := AEnable;
  Result := Self;
end;

function TMCPServerConfig.SetListChanged(AEnable: Boolean): TMCPServerConfig;
begin
  ListChanged := AEnable;
  Result := Self;
end;

function TMCPServerConfig.SetCacheHints(ATtlMs: UInt64;
  AScope: TCacheScope): TMCPServerConfig;
begin
  CacheHints := TMCPCacheHints.Create(ATtlMs, AScope);
  Result := Self;
end;

function TMCPServerConfig.SetPageSize(APageSize: Integer): TMCPServerConfig;
begin
  Paging := TMCPPaging.Create(APageSize);
  Result := Self;
end;

function TMCPServerConfig.SetInstructions(const AInstructions: string): TMCPServerConfig;
begin
  Instructions := AInstructions;
  Result := Self;
end;

destructor TMCPServerConfig.Destroy;
begin
  Capabilities.Free;
  WriterRegistry.Free;
  inherited;
end;

function TMCPServerConfig.RegisterWriter(AClass: TCustomWriterClass): TMCPServerConfig;
begin
  WriterRegistry.RegisterWriter(AClass);
  Result := Self;
end;

function TMCPServerConfig.SetCapabilities(ACapabilities: TServerCapabilities): TMCPServerConfig;
begin
  if Assigned(Capabilities) then
    Capabilities.Free;
  Capabilities := ACapabilities;
  Result := Self;
end;

function TMCPServerConfig.SetCapabilities(ACapabilities: TMCPCapabilities): TMCPServerConfig;
begin
  if Assigned(Capabilities) then
    Capabilities.Free;
  Capabilities := TServerCapabilities.Create;

  if TMCPCapability.Tools in ACapabilities then
    Capabilities.Tools.ListChanged := False;

  if TMCPCapability.Resources in ACapabilities then
  begin
    Capabilities.Resources.ListChanged := False;
    Capabilities.Resources.Subscribe := False;
  end;

  if TMCPCapability.Prompts in ACapabilities then
    Capabilities.Prompts.ListChanged := False;

  if TMCPCapability.Logging in ACapabilities then
    Capabilities.EnableLogging;

  if TMCPCapability.Completions in ACapabilities then
    Capabilities.EnableCompletions;

  Result := Self;
end;

function TMCPServerConfig.SetDescription(const ADescription: string): TMCPServerConfig;
begin
  Description := ADescription;
  Result := Self;
end;

function TMCPServerConfig.SetIconFolder(const AFolder: string): TMCPServerConfig;
begin
  IconFolder := AFolder;
  Result := Self;
end;

function TMCPServerConfig.SetName(const AName: string): TMCPServerConfig;
begin
  Name := AName;
  Result := Self;
end;

function TMCPServerConfig.SetScopeSeparator(const ASeparator: string): TMCPServerConfig;
begin
  ScopeSeparator := ASeparator;
  Result := Self;
end;

function TMCPServerConfig.SetVersion(const AVersion: string): TMCPServerConfig;
begin
  Version := AVersion;
  Result := Self;
end;

{ TMCPBaseConfig }

class function TMCPBaseConfig.GetRequiredScopes(AClass: TClass; AMethod: TRttiMethod): TArray<string>;
var
  LAttr: McpRequiredScopeAttribute;
begin
  Result := [];

  LAttr := TRttiUtils.FindAttribute<McpRequiredScopeAttribute>(TRttiUtils.Context.GetType(AClass));
  if Assigned(LAttr) then
    Result := LAttr.Scopes;

  if not Assigned(AMethod) then
    Exit;

  LAttr := TRttiUtils.FindAttribute<McpRequiredScopeAttribute>(AMethod);
  if Assigned(LAttr) then
    Result := TMCPScopeList.Merge(Result, LAttr.Scopes);
end;

function TMCPBaseConfig.SetIcon(const ASrc: string; var AIcon: TMCPIcon): Boolean;
begin
  if ASrc.IsEmpty then
    Exit(False);

  if ASrc.Contains('://') then
  begin
    AIcon.Src := ASrc;
    Exit(True);
  end;

  if FConfig.Server.IconFolder.IsEmpty then
    Exit(False);

  AIcon.FromFile(TPath.Combine(FConfig.Server.IconFolder, ASrc));
  Exit(True);
end;

function TMCPBaseConfig.BackToMCP: IMCPConfig;
begin
  Result := FConfig;
end;

constructor TMCPBaseConfig.Create(AConfig: IMCPConfig);
begin
  inherited Create;
  FConfig := AConfig;
end;

{ TMCPResourcesConfig }

function TMCPResourcesConfig.AddMimeType(AEncoding: TMimeEncoding; const AMime: string; const AExt: string): TMCPResourcesConfig;
begin
  MimeTypes.AddMime(AEncoding, AMime, AExt);
  Result := Self;
end;

procedure TMCPResourcesConfig.ApplyResourceTags(AResource: TMCPResourceBase;
  const ATags: string);
begin
  AResource.Tags.Parse(ATags);

  // Assigned only when present: a NullString takes an empty string as a value,
  // which would emit "title": "" rather than leaving the member out
  if AResource.Tags.Exists('title') then
    AResource.Title := AResource.Tags.GetValueAs<string>('title');

  AResource.Category := AResource.Tags.GetValueAs<string>('category');
  AResource.Disabled := AResource.Tags.GetBoolValue('disabled');
end;

procedure TMCPResourcesConfig.ResourceList(AList: TListResourcesResult;
  const AFilter: TMCPResourceFilterFunc);
begin
  for var pair in Registry do
    if not pair.Value.Disabled and (not Assigned(AFilter) or AFilter(pair.Value)) then
    begin
      // A static file's size is known, and hosts use it to show file sizes and
      // estimate context usage. It is filled here rather than in RegisterFile
      // because BasePath may still be set after the file is registered.
      if pair.Value.FileName <> '' then
        pair.Value.Size := StaticResourceSize(pair.Value);

      AList.Resources.Add(pair.Value);
    end;
end;

function TMCPResourcesConfig.StaticResourceSize(AResource: TMCPResource): Int64;
var
  LFileName: string;
  LFile: TSearchRec;
begin
  Result := 0;

  LFileName := TPath.Combine(BasePath, AResource.FileName);
  if FindFirst(LFileName, faAnyFile, LFile) = 0 then
  try
    Result := LFile.Size;
  finally
    FindClose(LFile);
  end;
end;

procedure TMCPResourcesConfig.TemplateList(AList: TListResourceTemplatesResult;
  const AFilter: TMCPTemplateFilterFunc);
begin
  for var pair in TemplateRegistry do
    if not pair.Value.Disabled and (not Assigned(AFilter) or AFilter(pair.Value)) then
      AList.ResourceTemplates.Add(pair.Value);
end;

function TMCPResourcesConfig.RequireScope(const AUri, AScopes: string): TMCPResourcesConfig;
var
  LRes: TMCPResource;
  LTpl: TMCPResourceTemplate;
begin
  if Registry.TryGetValue(AUri, LRes) then
    LRes.RequiredScopes := TMCPScopeList.Merge(LRes.RequiredScopes, TMCPScopeList.Parse(AScopes))
  else if TemplateRegistry.TryGetValue(AUri, LTpl) then
    LTpl.RequiredScopes := TMCPScopeList.Merge(LTpl.RequiredScopes, TMCPScopeList.Parse(AScopes))
  else
    raise EMCPException.CreateFmt(SResourceOrTemplateNotFoundFmt, [AUri]);

  Result := Self;
end;

constructor TMCPResourcesConfig.Create(AConfig: IMCPConfig);
begin
  inherited;
  BasePath := GetCurrentDir;
  ForceDirectories(BasePath);
  MimeTypes := TMCPMimeTypes.Create;
  Registry := TMCPResourceRegistry.Create([doOwnsValues]);
  TemplateRegistry := TMCPTemplateRegistry.Create([doOwnsValues]);
end;

destructor TMCPResourcesConfig.Destroy;
begin
  MimeTypes.Free;
  Registry.Free;
  TemplateRegistry.Free;
  inherited;
end;

function TMCPResourcesConfig.FileNameToUri(const AFileName: string): string;
begin
  { TODO -opaolo -c : Customize the URI (URI Schemes?) 16/02/2026 13:01:25 }
  Result := 'res://' + StringReplace(AFileName, '\', '/', [rfReplaceAll]);
end;

function TMCPResourcesConfig.CreateInstance(const AUri: string): TObject;
var
  LResource: TMCPResource;
begin
  if not Registry.TryGetValue(AUri, LResource) then
    raise EMCPException.CreateFmt(SConfigResourceNotFoundFmt, [AUri]);

  Result := TRttiUtils.CreateInstance(LResource.ResourceClass);
end;

function TMCPResourcesConfig.GetResource(const AUri: string): TMCPResource;
begin
  if not Registry.TryGetValue(AUri, Result) then
    Exit(nil);
end;

function TMCPResourcesConfig.GetTemplate(const AUri: string): TMCPResourceTemplate;
begin
  Result := nil;
  for var pair in TemplateRegistry do
    if not pair.Value.Disabled and TMCPUriTemplate.Match(pair.Key, AUri, nil) then
      Exit(pair.Value);
end;

function TMCPResourcesConfig.HasAppResources: Boolean;
begin
  for var LPair in Registry do
    if LPair.Key.StartsWith('ui://') or
       SameText(LPair.Value.MimeType.GetValueOrDefault, MCP_APP_MIME_TYPE) then
      Exit(True);

  Result := False;
end;

function TMCPResourcesConfig.ParamIsType(AParam: TRttiParameter; ATypes: TypeKindSet): Boolean;
begin
  Result := AParam.ParamType.TypeKind in ATypes;
end;

procedure TMCPResourcesConfig.RegisterUIMethod(AClass: TClass; AMethod:
    TRttiMethod; AAttr: MCPAppUIAttribute);
var
  LRes: TMCPResource;
begin
  if Length(AMethod.GetParameters) > 0 then
    raise EMCPException.CreateFmt(SStandardMethodNoParamsFmt, [AAttr.Name]);

  if not AAttr.Uri.StartsWith('ui://') then
    raise EMCPException.Create(SAppsUIUriScheme);

  if not ValidUriResource(AAttr.Uri) then
    raise EMCPException.Create(SResourceUriNoTemplateParams);

  LRes := TMCPResource.Create;
  try
    LRes.Name := AAttr.Name;
    LRes.Uri := AAttr.Uri;
    LRes.MimeType := MCP_APP_MIME_TYPE;
    LRes.Description := OptionalText(AAttr.Description);
    LRes.ResourceClass := AClass;
    LRes.Method := AMethod;
    LRes.RequiredScopes := GetRequiredScopes(AClass, AMethod);
    ApplyResourceTags(LRes, AAttr.AdditionalTags);

    Registry.Add(LRes.Uri, LRes);
  except
    LRes.Free;
    raise;
  end;
end;

procedure TMCPResourcesConfig.RegisterResMethod(AClass: TClass; AMethod: TRttiMethod; AAttr: MCPResourceAttribute);
var
  LRes: TMCPResource;
begin
  if Length(AMethod.GetParameters) > 0 then
    raise EMCPException.CreateFmt(SStandardMethodNoParamsFmt, [AAttr.Name]);

  if not ValidUriResource(AAttr.Uri) then
    raise EMCPException.Create(SResourceUriNoTemplateParams);

  LRes := TMCPResource.Create;
  try
    LRes.Name := AAttr.Name;
    LRes.Uri := AAttr.Uri;
    LRes.MimeType := OptionalText(AAttr.MimeType);
    LRes.Description := OptionalText(AAttr.Description);
    LRes.ResourceClass := AClass;
    LRes.Method := AMethod;
    LRes.RequiredScopes := GetRequiredScopes(AClass, AMethod);
    ApplyResourceTags(LRes, AAttr.AdditionalTags);

    Registry.Add(LRes.Uri, LRes);
  except
    LRes.Free;
    raise;
  end;

end;

function TMCPResourcesConfig.SetCacheHints(ATtlMs: UInt64;
  AScope: TCacheScope): TMCPResourcesConfig;
begin
  CacheHints := TMCPCacheHints.Create(ATtlMs, AScope);
  Result := Self;
end;

function TMCPResourcesConfig.SetPageSize(APageSize: Integer): TMCPResourcesConfig;
begin
  Paging := TMCPPaging.Create(APageSize);
  Result := Self;
end;

function TMCPResourcesConfig.RegisterClass(AClass: TClass): TMCPResourcesConfig;
var
  LConfig: IMCPConfig;
begin
  // One class, one change to the list: see TMCPToolsConfig.RegisterClass
  LConfig := FConfig;
  LConfig.Subscriptions.Batch(
    procedure
    begin
      RegisterClassNow(AClass);
    end);

  Result := Self;
end;

procedure TMCPResourcesConfig.RegisterClassNow(AClass: TClass);
var
  LClassType: TRttiType;
  LAppAttr: MCPAppUIAttribute;
  LResAttr: MCPResourceAttribute;
  LTplAttr: MCPTemplateAttribute;
begin
  LClassType := TRttiUtils.Context.GetType(AClass);

  // Registers all the Resources and UIResources found in AClass
  for var LMethod in LClassType.GetMethods do
  begin
    LResAttr := TRttiUtils.FindAttribute<MCPResourceAttribute>(LMethod);
    if Assigned(LResAttr) then
    begin
      RegisterResMethod(AClass, LMethod, LResAttr);
      Continue;
    end;

    LTplAttr := TRttiUtils.FindAttribute<MCPTemplateAttribute>(LMethod);
    if Assigned(LTplAttr) then
    begin
      RegisterTplMethod(AClass, LMethod, LTplAttr);
      Continue;
    end;

    LAppAttr := TRttiUtils.FindAttribute<MCPAppUIAttribute>(LMethod);
    if Assigned(LAppAttr) then
    begin
      RegisterUIMethod(AClass, LMethod, LAppAttr);
      Continue;
    end;

  end;

  // Once for the class, inside the batch that wraps this: the three method
  // helpers above add to the registry without announcing anything, so that
  // registering a class is one change to the list and not one per method.
  FConfig.Subscriptions.KindDirty(TMCPSubscriptionsConfig.TMCPChangedKind.ResourcesList);
end;

function TMCPResourcesConfig.RegisterResource(AClass: TClass; const AMethodName, AName, AUri: string;
  const AMime: string; const ADescription: string; const ATags: string): TMCPResourcesConfig;
var
  LClassType: TRttiType;
  LMethod: TRttiMethod;
  LRes: TMCPResource;
begin
  LClassType := TRttiUtils.Context.GetType(AClass);
  LMethod := LClassType.GetMethod(AMethodName);
  if not Assigned(LMethod) then
    raise EMCPException.CreateFmt(SMethodNotFoundInClassFmt, [AMethodName, AClass.ClassName]);

  if Length(LMethod.GetParameters) > 0 then
    raise EMCPException.Create(SResourceMethodNoParams);

  if not ValidUriResource(AUri) then
    raise EMCPException.Create(SResourceUriNoTemplateParams);

  LRes := TMCPResource.Create;
  try
    LRes.ResourceClass := AClass;
    LRes.Method := LMethod;
    LRes.RequiredScopes := GetRequiredScopes(AClass, LMethod);
    LRes.Name := AName;
    LRes.Uri := AUri;
    LRes.MimeType := OptionalText(AMime);
    LRes.Description := OptionalText(ADescription);
    ApplyResourceTags(LRes, ATags);

    Registry.Add(AUri, LRes);
  except
    LRes.Free;
    raise;
  end;

  FConfig.Subscriptions.KindDirty(TMCPSubscriptionsConfig.TMCPChangedKind.ResourcesList);
  Result := Self;
end;

function TMCPResourcesConfig.RegisterScheme(const AScheme, APath: string): TMCPResourcesConfig;
begin
  Schemes.Add(AScheme, APath);
  Result := Self;
end;

function TMCPResourcesConfig.RegisterTemplate(AClass: TClass; const AMethodName, AName, AUriTemplate: string;
  const AParamNames: TArray<string>; const AMime: string; const ADescription: string;
  const ATags: string): TMCPResourcesConfig;
var
  LClassType: TRttiType;
  LMethod: TRttiMethod;
  LUriParams: TArray<string>;
  LParams: TArray<TRttiParameter>;
  LTpl: TMCPResourceTemplate;
  I: Integer;
begin
  LClassType := TRttiUtils.Context.GetType(AClass);
  LMethod := LClassType.GetMethod(AMethodName);
  if not Assigned(LMethod) then
    raise EMCPException.CreateFmt(SMethodNotFoundInClassFmt, [AMethodName, AClass.ClassName]);

  LUriParams := TMCPUriTemplate.Names(AUriTemplate);
  if Length(LUriParams) = 0 then
    raise EMCPException.Create(STemplateUriMustHaveParams);

  LParams := LMethod.GetParameters;
  if Length(LParams) <> Length(LUriParams) then
    raise EMCPException.CreateFmt(STemplateMethodParamsMismatchFmt, [LMethod.Name]);

  if Length(AParamNames) <> Length(LParams) then
    raise EMCPException.Create(SNonConfiguredTemplateParamsNotPermitted);

  for var par in LParams do
    if not ParamIsType(par, [tkChar, tkWChar, tkString, tkLString, tkWString, tkUString]) then
      raise EMCPException.Create(SParamTypeNotSupported);

  for var uriName in AParamNames do
  begin
    var found := False;
    for var uriParam in LUriParams do
      if SameText(uriParam, uriName) then
      begin
        found := True;
        Break;
      end;
    if not found then
      raise EMCPException.CreateFmt(STemplateParamNameNotInUriFmt, [uriName]);
  end;

  LTpl := TMCPResourceTemplate.Create;
  try
    LTpl.ResourceClass := AClass;
    LTpl.Method := LMethod;
    LTpl.RequiredScopes := GetRequiredScopes(AClass, LMethod);
    LTpl.Name := AName;
    LTpl.UriTemplate := AUriTemplate;
    LTpl.MimeType := OptionalText(AMime);
    LTpl.Description := OptionalText(ADescription);
    ApplyResourceTags(LTpl, ATags);

    for I := 0 to High(LParams) do
    begin
      var tplPar := TMCPResTemplateParam.Create;
      LTpl.MethodParams.Add(tplPar);
      tplPar.Param := LParams[I];
      tplPar.ParamName := LParams[I].Name;
      tplPar.Name := AParamNames[I];
    end;

    TemplateRegistry.Add(AUriTemplate, LTpl);
  except
    LTpl.Free;
    raise;
  end;

  FConfig.Subscriptions.KindDirty(TMCPSubscriptionsConfig.TMCPChangedKind.ResourcesList);
  Result := Self;
end;

procedure TMCPResourcesConfig.RegisterTplMethod(AClass: TClass; AMethod: TRttiMethod; AAttr: MCPTemplateAttribute);
var
  LTpl: TMCPResourceTemplate;
begin
  var uriParams := TMCPUriTemplate.Names(AAttr.UriTemplate);

  if Length(uriParams) = 0 then
    raise EMCPException.Create(STemplateUriMustHaveParams);

  if Length(AMethod.GetParameters) <> Length(uriParams) then
    raise EMCPException.CreateFmt(STemplateMethodParamsMismatchFmt, [AMethod.Name]);

  for var par in AMethod.GetParameters do
  begin
    if not par.HasAttribute<MCPParamAttribute> then
      raise EMCPException.Create(STemplateMethodParamsNeedAttribute);

    if not ParamIsType(par, [tkChar, tkWChar, tkString, tkLString, tkWString, tkUString]) then
      raise EMCPException.Create(SParamTypeNotSupported);
  end;

  LTpl := TMCPResourceTemplate.Create;
  try
    LTpl.Name := AAttr.Name;
    LTpl.UriTemplate := AAttr.UriTemplate;
    LTpl.MimeType := OptionalText(AAttr.MimeType);
    LTpl.Description := OptionalText(AAttr.Description);
    LTpl.ResourceClass := AClass;
    LTpl.Method := AMethod;
    LTpl.RequiredScopes := GetRequiredScopes(AClass, AMethod);
    ApplyResourceTags(LTpl, AAttr.AdditionalTags);

    for var par in AMethod.GetParameters do
    begin
      var attr := par.GetAttribute<MCPParamAttribute>;

      var tplPar := TMCPResTemplateParam.Create;
      LTpl.MethodParams.Add(tplPar);
      tplPar.Param := par;
      tplPar.ParamName := par.Name;
      tplPar.Name := attr.Name;
      tplPar.Description := attr.Description;
    end;

    TemplateRegistry.Add(LTpl.UriTemplate, LTpl);
  except
    LTpl.Free;
    raise;
  end;
end;

function TMCPResourcesConfig.RegisterUI(AClass: TClass; const AMethodName, AName, AUri: string;
  const ADescription: string; const ATags: string; AUIConfig: TMCPUIResourceConfigurator): TMCPResourcesConfig;
var
  LClassType: TRttiType;
  LMethod: TRttiMethod;
  LApp: TMCPResource;
  LUI: TUIResourceUI;
  LJSON: TJSONObject;
begin
  LClassType := TRttiUtils.Context.GetType(AClass);
  LMethod := LClassType.GetMethod(AMethodName);
  if not Assigned(LMethod) then
    raise EMCPException.CreateFmt(SMethodNotFoundInClassFmt, [AMethodName, AClass.ClassName]);

  if Length(LMethod.GetParameters) > 0 then
    raise EMCPException.Create(SAppMethodNoParams);

  if not AUri.StartsWith('ui://') then
    raise EMCPException.Create(SAppsUIUriScheme);

  if not ValidUriResource(AUri) then
    raise EMCPException.Create(SResourceUriNoTemplateParams);

  LApp := TMCPResource.Create;
  try
    LApp.ResourceClass := AClass;
    LApp.Method := LMethod;
    LApp.RequiredScopes := GetRequiredScopes(AClass, LMethod);
    LApp.Name := AName;
    LApp.Uri := AUri;
    LApp.MimeType := MCP_APP_MIME_TYPE;
    LApp.Description := OptionalText(ADescription);
    ApplyResourceTags(LApp, ATags);

    if Assigned(AUIConfig) then
    begin
      LUI := TUIResourceUI.Create;
      try
        AUIConfig(LApp, LUI);
        LJSON := LUI.ToJSON;
        if LJSON.Count > 0 then
          LApp.Meta.AddPair('ui', LJSON)
        else
          LJSON.Free;
      finally
        LUI.Free;
      end;
    end;

    Registry.Add(AUri, LApp);
  except
    LApp.Free;
    raise;
  end;

  FConfig.Subscriptions.KindDirty(TMCPSubscriptionsConfig.TMCPChangedKind.ResourcesList);
  Result := Self;
end;

function TMCPResourcesConfig.UnregisterResource(const AUri: string): TMCPResourcesConfig;
begin
  if not Registry.ContainsKey(AUri) then
    raise EMCPException.CreateFmt(SConfigResourceNotFoundFmt, [AUri]);

  Registry.Remove(AUri);
  FConfig.Subscriptions.KindDirty(TMCPSubscriptionsConfig.TMCPChangedKind.ResourcesList);
  Result := Self;
end;

function TMCPResourcesConfig.UnregisterFile(const AFileName: string): TMCPResourcesConfig;
begin
  Result := UnregisterResource(FileNameToUri(AFileName));
end;

function TMCPResourcesConfig.UnregisterTemplate(const AUriTemplate: string): TMCPResourcesConfig;
begin
  if not TemplateRegistry.ContainsKey(AUriTemplate) then
    raise EMCPException.CreateFmt(STemplateNotFoundFmt, [AUriTemplate]);

  TemplateRegistry.Remove(AUriTemplate);
  FConfig.Subscriptions.KindDirty(TMCPSubscriptionsConfig.TMCPChangedKind.ResourcesList);
  Result := Self;
end;

function TMCPResourcesConfig.UnregisterClass(AClass: TClass): TMCPResourcesConfig;
var
  LUris: TArray<string>;
  LConfig: IMCPConfig;
begin
  LConfig := FConfig;
  LConfig.Subscriptions.Batch(
    procedure
    begin
      LUris := [];
      for var pair in Registry do
        if pair.Value.ResourceClass = AClass then
          LUris := LUris + [pair.Key];

      for var uri in LUris do
        Registry.Remove(uri);

      LUris := [];
      for var pair in TemplateRegistry do
        if pair.Value.ResourceClass = AClass then
          LUris := LUris + [pair.Key];

      for var uri in LUris do
        TemplateRegistry.Remove(uri);

      LConfig.Subscriptions.KindDirty(TMCPSubscriptionsConfig.TMCPChangedKind.ResourcesList);
    end);

  Result := Self;
end;

function TMCPResourcesConfig.ClearAll: TMCPResourcesConfig;
var
  LWasEmpty: Boolean;
  LConfig: IMCPConfig;
begin
  LWasEmpty := (Registry.Count = 0) and (TemplateRegistry.Count = 0);
  LConfig := FConfig;
  LConfig.Subscriptions.Batch(
    procedure
    begin
      Registry.Clear;
      TemplateRegistry.Clear;

      if not LWasEmpty then
        LConfig.Subscriptions.KindDirty(TMCPSubscriptionsConfig.TMCPChangedKind.ResourcesList);
    end);

  Result := Self;
end;

function TMCPResourcesConfig.RegisterFile(const AFileName, ADescription: string;
  const AMime: string = ''): TMCPResourcesConfig;
const
  RES_CLASS: TClass = TMCPStaticResource;
  RES_METHOD = 'GetResource';
var
  LMime, LExt: string;
  LClassType: TRttiType;
  LRes: TMCPResource;
  LMethod: TRttiMethod;
begin
  LClassType := TRttiUtils.Context.GetType(RES_CLASS);
  LMethod := LClassType.GetMethod(RES_METHOD);
  if not Assigned(LMethod) then
    raise EMCPException.CreateFmt(SMethodNotFoundInClassFmt, [RES_METHOD, RES_CLASS.ClassName]);

  LMime := AMime;
  LExt := ExtractFileExt(AFileName);

  if LMime = '' then
    LMime := MimeTypes.MediaByExtension(LExt);
  if LMime = '' then
    raise EMCPException.CreateFmt(SMimeTypeNotFoundFmt, [LExt]);

  LRes := TMCPResource.Create;
  try
    LRes.FileName := AFileName;
    LRes.Name :=   ExtractFileName(AFileName);

    { TODO -opaolo -c : Customize the URI (URI Schemes?) 16/02/2026 13:01:25 }
    LRes.Uri := FileNameToUri(AFileName);
    LRes.MimeType := LMime;
    LRes.Description := OptionalText(ADescription);
    LRes.ResourceClass := RES_CLASS;
    LRes.Method := LMethod;

    Registry.Add(LRes.Uri, LRes);
  except
    LRes.Free;
    raise;
  end;

  FConfig.Subscriptions.KindDirty(TMCPSubscriptionsConfig.TMCPChangedKind.ResourcesList);
  Result := Self;
end;

function TMCPResourcesConfig.SetBasePath(const APath: string): TMCPResourcesConfig;
begin
  BasePath := APath;
  Result := Self;
end;

function TMCPResourcesConfig.ValidUriResource(const AUri: string): Boolean;
begin
  var matches := TRegEx.Matches(AUri, URI_REGEX);
  Result := matches.Count = 0;
end;

{ TMCPStaticResource }

class procedure TMCPStaticResource.GetResource(AConfig: IMCPConfig; AResource:
    TMCPResource; AResult: TReadResourceResult);
var
  LFileName: string;
  LEncoding: TMimeEncoding;
begin
  if AResource.FileName.IsEmpty then
    raise EMCPException.CreateFmt(SNoFilenameForResourceFmt, [AResource.Name]);

  LFileName := TPath.Combine(AConfig.Resources.BasePath, AResource.FileName);

  if not FileExists(LFileName) then
    raise EMCPException.CreateFmt(SFileNotFoundForResourceFmt, [LFileName, AResource.Name]);

  { TODO -opaolo -c : check the mime type and serve accordingly 16/02/2026 12:44:47 }
  LEncoding := AConfig.Resources.MimeTypes.EncodingByMedia(AResource.MimeType);

  if LEncoding = TMimeEncoding.Plain then
    AResult.AddTextContent(AResource.Uri, AResource.MimeType, TFile.ReadAllText(LFileName))
  else
    AResult.AddBlobContent(AResource.Uri, AResource.MimeType, TFile.ReadAllText(LFileName));

end;

{ TMCPPromptsConfig }

constructor TMCPPromptsConfig.Create(AConfig: IMCPConfig);
begin
  inherited;
  Registry := TMCPPromptRegistry.Create([doOwnsValues]);
end;

function TMCPPromptsConfig.CreateInstance(const APrompt: string): TObject;
var
  LPrompt: TMCPPrompt;
begin
  if not Registry.TryGetValue(APrompt, LPrompt) then
    raise EMCPException.CreateFmt(SPromptNotFoundFmt, [APrompt]);

  Result := TRttiUtils.CreateInstance(LPrompt.PromptClass);
end;

destructor TMCPPromptsConfig.Destroy;
begin
  Registry.Free;
  inherited;
end;

function TMCPPromptsConfig.ListComplete(const AFilter: TMCPPromptFilterFunc): TListPromptsResult;
begin
  Result := TListPromptsResult.Create;
  for var pair in Registry do
    if not Assigned(AFilter) or AFilter(pair.Value) then
      Result.Prompts.Add(pair.Value);
end;

function TMCPPromptsConfig.SetCacheHints(ATtlMs: UInt64;
  AScope: TCacheScope): TMCPPromptsConfig;
begin
  CacheHints := TMCPCacheHints.Create(ATtlMs, AScope);
  Result := Self;
end;

function TMCPPromptsConfig.SetPageSize(APageSize: Integer): TMCPPromptsConfig;
begin
  Paging := TMCPPaging.Create(APageSize);
  Result := Self;
end;

function TMCPPromptsConfig.RegisterClass(AClass: TClass): TMCPPromptsConfig;
var
  LConfig: IMCPConfig;
begin
  // One class, one change to the list: see TMCPToolsConfig.RegisterClass
  LConfig := FConfig;
  LConfig.Subscriptions.Batch(
    procedure
    begin
      RegisterClassNow(AClass);
    end);

  Result := Self;
end;

procedure TMCPPromptsConfig.RegisterClassNow(AClass: TClass);
var
  LScope: string;
  LClassType: TRttiType;
  LPromptAttr: MCPPromptAttribute;
  LScopeAttr: MCPScopeAttribute;
  LPrompt: TMCPPrompt;
begin
  LScope := '';
  LClassType := TRttiUtils.Context.GetType(AClass);
  LScopeAttr := TRttiUtils.FindAttribute<MCPScopeAttribute>(LClassType);
  if Assigned(LScopeAttr) then
    LScope := LScopeAttr.Name + FConfig.Server.ScopeSeparator;

  // Registers all the prompts found in AClass
  for var LMethod in LClassType.GetMethods do
  begin
    LPromptAttr := TRttiUtils.FindAttribute<MCPPromptAttribute>(LMethod);
    if not Assigned(LPromptAttr) then
      Continue;

    LPrompt := TMCPPrompt.Create;
    try
      LPrompt.Name := LScope + LPromptAttr.Name;
      LPrompt.Title := OptionalText(LPromptAttr.Title);
      LPrompt.Description := OptionalText(LPromptAttr.Description);
      LPrompt.PromptClass := AClass;
      LPrompt.Method := LMethod;
      LPrompt.RequiredScopes := GetRequiredScopes(AClass, LMethod);

      for var tag in LPromptAttr.Tags.TagMap do
        LPrompt.Tags.TagMap.Add(tag.Key, tag.Value);

      WritePrompt(LPrompt);

      for var LParam in LMethod.GetParameters do
      begin
        var LAttr := LParam.GetAttribute<MCPArgumentAttribute>;
          if not Assigned(LAttr) then
            raise EJRPCException.Create(SNonAnnotatedParamsNotPermitted);

        var LArg := TPromptArgument.New(LAttr.Name, LAttr.Description);
        if LAttr.Tags.Exists('required') then
          LArg.Required := LAttr.Tags.GetBoolValue('required');

        LPrompt.Arguments := LPrompt.Arguments + [LArg];

        var LPromptPar := TMCPPromptParam.Create;
        LPrompt.MethodParams.Add(LPromptPar);
        LPromptPar.Param := LParam;
        LPromptPar.ParamName := LParam.Name;
        LPromptPar.Name := LAttr.Name;
      end;

      Registry.Add(LPrompt.Name, LPrompt);
    except
      LPrompt.Free;
      raise;
    end;
  end;

  FConfig.Subscriptions.KindDirty(TMCPSubscriptionsConfig.TMCPChangedKind.PromptsList);
end;

function TMCPPromptsConfig.RegisterPrompt(AClass: TClass; const AMethodName, AName: string;
  const AArguments: TArray<TMCPPromptArgConfig>; const ATitle: string; const ADescription: string;
  const ATags: string): TMCPPromptsConfig;
var
  LClassType: TRttiType;
  LMethod: TRttiMethod;
  LPrompt: TMCPPrompt;
begin
  LClassType := TRttiUtils.Context.GetType(AClass);
  LMethod := LClassType.GetMethod(AMethodName);
  if not Assigned(LMethod) then
    raise EMCPException.CreateFmt(SMethodNotFoundInClassFmt, [AMethodName, AClass.ClassName]);

  if Length(AArguments) <> Length(LMethod.GetParameters) then
    raise EMCPException.Create(SNonConfiguredPromptParamsNotPermitted);

  LPrompt := TMCPPrompt.Create;
  try
    LPrompt.PromptClass := AClass;
    LPrompt.Method := LMethod;
    LPrompt.RequiredScopes := GetRequiredScopes(AClass, LMethod);
    LPrompt.Name := AName;
    LPrompt.Title := OptionalText(ATitle);
    LPrompt.Description := OptionalText(ADescription);
    LPrompt.Tags.Parse(ATags);

    WritePrompt(LPrompt);

    for var arg in AArguments do
    begin
      var par := LPrompt.FindRttiParam(arg.ParamName);
      if not Assigned(par) then
        raise EMCPException.CreateFmt(SPromptParamNotFoundFmt, [arg.ParamName, AName]);

      var LPromptPar := TMCPPromptParam.Create;
      LPrompt.MethodParams.Add(LPromptPar);
      LPromptPar.Param := par;
      LPromptPar.ParamName := arg.ParamName;
      LPromptPar.Name := arg.Name;

      var LArg := TPromptArgument.New(arg.Name, arg.Description);
      LArg.Required := arg.Required;
      LPrompt.Arguments := LPrompt.Arguments + [LArg];
    end;

    Registry.Add(LPrompt.Name, LPrompt);
  except
    LPrompt.Free;
    raise;
  end;

  FConfig.Subscriptions.KindDirty(TMCPSubscriptionsConfig.TMCPChangedKind.PromptsList);
  Result := Self;
end;

function TMCPPromptsConfig.RequireScope(const AName, AScopes: string): TMCPPromptsConfig;
var
  LPrompt: TMCPPrompt;
begin
  if not Registry.TryGetValue(AName, LPrompt) then
    raise EMCPException.CreateFmt(SPromptNotFoundFmt, [AName]);

  LPrompt.RequiredScopes := TMCPScopeList.Merge(LPrompt.RequiredScopes, TMCPScopeList.Parse(AScopes));
  Result := Self;
end;

function TMCPPromptsConfig.UnregisterPrompt(const AName: string): TMCPPromptsConfig;
begin
  if not Registry.ContainsKey(AName) then
    raise EMCPException.CreateFmt(SPromptNotFoundFmt, [AName]);

  Registry.Remove(AName);
  FConfig.Subscriptions.KindDirty(TMCPSubscriptionsConfig.TMCPChangedKind.PromptsList);
  Result := Self;
end;

function TMCPPromptsConfig.UnregisterClass(AClass: TClass): TMCPPromptsConfig;
var
  LNames: TArray<string>;
  LConfig: IMCPConfig;
begin
  LConfig := FConfig;
  LConfig.Subscriptions.Batch(
    procedure
    begin
      LNames := [];
      for var pair in Registry do
        if pair.Value.PromptClass = AClass then
          LNames := LNames + [pair.Key];

      for var name in LNames do
        Registry.Remove(name);

      if Length(LNames) > 0 then
        LConfig.Subscriptions.KindDirty(TMCPSubscriptionsConfig.TMCPChangedKind.PromptsList);
    end);

  Result := Self;
end;

function TMCPPromptsConfig.ClearAll: TMCPPromptsConfig;
var
  LWasEmpty: Boolean;
  LConfig: IMCPConfig;
begin
  LWasEmpty := Registry.Count = 0;
  LConfig := FConfig;
  LConfig.Subscriptions.Batch(
    procedure
    begin
      Registry.Clear;

      if not LWasEmpty then
        LConfig.Subscriptions.KindDirty(TMCPSubscriptionsConfig.TMCPChangedKind.PromptsList);
    end);

  Result := Self;
end;

procedure TMCPPromptsConfig.WritePrompt(APrompt: TMCPPrompt);
var
  LIcon: TMCPIcon;
begin
  if SetIcon(APrompt.Tags.GetValueAs<string>('icon'), LIcon) then
    APrompt.Icons := APrompt.Icons + [LIcon];

  APrompt.Category := APrompt.Tags.GetValueAs<string>('category');
  APrompt.Disabled := APrompt.Tags.GetBoolValue('disabled');
end;

{ TMCPPromptArgConfig }

class function TMCPPromptArgConfig.New(const AParamName, AName: string; const ADescription: string;
  ARequired: Boolean): TMCPPromptArgConfig;
begin
  Result.ParamName := AParamName;
  Result.Name := AName;
  Result.Description := ADescription;
  Result.Required := ARequired;
end;


{ TMCPSecurityConfig }

constructor TMCPSecurityConfig.Create(AConfig: IMCPConfig);
begin
  inherited Create(AConfig);
  AllowedMethods := ['POST'];

  // None of the three is opt-in: 2026-07-28 requires all of them of every
  // server, so the defaults are the specification and the Set... calls are
  // there to relax them, not to turn them on.
  HeaderValidation := TMCPValidationLevel.Strict;
  MetaValidation := TMCPValidationLevel.Strict;
  OriginPolicy := TMCPOriginPolicy.SameOrigin;
end;

function TMCPSecurityConfig.SetHeaderValidation(AMode: TMCPValidationLevel): TMCPSecurityConfig;
begin
  HeaderValidation := AMode;
  Result := Self;
end;

function TMCPSecurityConfig.SetMetaValidation(AMode: TMCPValidationLevel): TMCPSecurityConfig;
begin
  MetaValidation := AMode;
  Result := Self;
end;

function TMCPSecurityConfig.SetOriginPolicy(APolicy: TMCPOriginPolicy): TMCPSecurityConfig;
begin
  // No EnsureCORSMiddleware here, deliberately: registering is ApplyConfig's
  // job for this one, and it skips a policy of Off - so a server that turns the
  // check off pays nothing for it, as long as it asked for no CORS headers
  // either.
  OriginPolicy := APolicy;
  Result := Self;
end;

function TMCPSecurityConfig.SetAuthorizer(const AAuthorizer: TMCPAuthorizerFunc): TMCPSecurityConfig;
begin
  FAuthorizer := AAuthorizer;
  FAuthorizerClass := nil;
  Result := Self;
end;

function TMCPSecurityConfig.SetAuthorizerClass(AClass: TClass): TMCPSecurityConfig;
begin
  // Checked here, at configuration time, rather than on the first request
  if Assigned(AClass) and (AClass.GetInterfaceEntry(IMCPAuthorizer) = nil) then
    raise EMCPException.CreateFmt(SAuthorizerClassInvalidFmt, [AClass.ClassName]);

  FAuthorizerClass := AClass;
  FAuthorizer := nil;
  Result := Self;
end;

function TMCPSecurityConfig.CreateAuthorizer: IMCPAuthorizer;
var
  LInstance: TObject;
begin
  if Assigned(FAuthorizer) then
    Exit(TMCPFuncAuthorizer.Create(FAuthorizer));

  if not Assigned(FAuthorizerClass) then
    Exit(TMCPScopeAuthorizer.Create);

  LInstance := TRttiUtils.CreateInstance(FAuthorizerClass);
  if not Supports(LInstance, IMCPAuthorizer, Result) then
  begin
    LInstance.Free;
    raise EMCPException.CreateFmt(SAuthorizerClassInvalidFmt, [FAuthorizerClass.ClassName]);
  end;
end;

function TMCPSecurityConfig.SetAllowedMethods(const AMethods: TArray<string>): TMCPSecurityConfig;
begin
  AllowedMethods := AMethods;
  Result := Self;
end;

function TMCPSecurityConfig.SetAllowedOrigins(const AOrigins: TArray<string>): TMCPSecurityConfig;
begin
  AllowedOrigins := AOrigins;
  EnsureCORSMiddleware();
  Result := Self;
end;

function TMCPSecurityConfig.SetExposeHeaders(const AHeaders: TArray<string>): TMCPSecurityConfig;
begin
  ExposeHeaders := AHeaders;
  Result := Self;
end;

function TMCPSecurityConfig.SetRequireOrigin(AEnable: Boolean): TMCPSecurityConfig;
begin
  RequireOrigin := AEnable;
  EnsureCORSMiddleware();
  Result := Self;
end;

function TMCPSecurityConfig.SetCORS(AEnable: Boolean): TMCPSecurityConfig;
begin
  CORS := AEnable;
  EnsureCORSMiddleware();
  Result := Self;
end;

procedure TMCPSecurityConfig.EnsureCORSMiddleware;
var
  LMiddleware: TMiddlewareList;
begin
  // Registered even by SetCORS(False): the middleware is the origin check as
  // much as it is the headers, and the two are configured apart. What each of
  // them does is read from this configuration at request time, so a server
  // that turns CORS off keeps a middleware that only checks the Origin - which
  // is exactly what the transport did before the check became one.
  LMiddleware := FConfig.BackToApp.GetMiddlewareList as TMiddlewareList;
  if not Assigned(LMiddleware) or LMiddleware.Contains(TCORSMiddleware) then
    Exit;

  LMiddleware.Add(TCORSMiddleware);
end;

{ TMCPMessageHandlingConfig }

constructor TMCPMessageHandlingConfig.Create(AConfig: IMCPConfig);
begin
  inherited Create(AConfig);
  FRegistry := TJRPCRegistry.Create;
end;

destructor TMCPMessageHandlingConfig.Destroy;
begin
  FRegistry.Free;
  inherited;
end;

function TMCPMessageHandlingConfig.RegisterApi(AClass: TClass): TMCPMessageHandlingConfig;
begin
  FRegistry.RegisterClass(AClass, MCPNeonConfig);
  Result := Self;
end;

function TMCPMessageHandlingConfig.OnSetLogLevel(AProc: TProc<TJRPCContext, TMCPLogLevel>): TMCPMessageHandlingConfig;
begin
  FSetLogLevelProc := AProc;
  Result := Self;
end;

function TMCPMessageHandlingConfig.OnCancelled(
  AProc: TProc<TJRPCContext, TCancelledNotificationParams>): TMCPMessageHandlingConfig;
begin
  FCancelledProc := AProc;
  Result := Self;
end;

function TMCPServerConfig.SetCapabilities(
  AProc: TProc<TServerCapabilities>): TMCPServerConfig;
begin
  if Assigned(Capabilities) then
    Capabilities.Free;
  Capabilities := TServerCapabilities.Create;

  AProc(Capabilities);
  Result := Self;
end;

{ TMCPToolConfig }

constructor TMCPToolConfig.Create(AParent: TMCPToolsConfig);
begin
  inherited Create;
  Parent := AParent;
end;

destructor TMCPToolConfig.Destroy;
begin
  inherited;
end;

function TMCPToolConfig.EndTool: TMCPToolsConfig;
begin
  Parent.EndTool(Self);
  Result := Parent;
end;

function TMCPToolConfig.RequireScope(const AScopes: string): TMCPToolConfig;
begin
  RequiredScopes := TMCPScopeList.Merge(RequiredScopes, TMCPScopeList.Parse(AScopes));
  Result := Self;
end;

function TMCPToolConfig.WithParam(const AParamName, AName, ADescription: string;
  const ATags: string): TMCPToolConfig;
begin
  var par := FindRttiParam(AParamName);
  if not Assigned(par) then
    raise EMCPException.CreateFmt(SToolParamNotFoundFmt, [AParamName, Name]);

  var toolPar := TMCPToolParam.Create();
  toolPar.ParamName := AParamName;
  toolPar.Param := par;

  toolPar.Name := AName;
  toolPar.Description := ADescription;
  toolPar.Tags.Parse(ATags);
  MethodParams.Add(toolPar);

  Result := Self;
end;

{ TMCPCompletionsConfig }

constructor TMCPCompletionsConfig.Create(AConfig: IMCPConfig);
begin
  inherited;
  Registry := TMCPCompletionRegistry.Create([doOwnsValues]);
end;

destructor TMCPCompletionsConfig.Destroy;
begin
  Registry.Free;
  inherited;
end;

function TMCPCompletionsConfig.FindMethod(AClass: TClass; const AMethodName: string): TRttiMethod;
begin
  Result := TRttiUtils.Context.GetType(AClass).GetMethod(AMethodName);
  if not Assigned(Result) then
    raise EMCPException.CreateFmt(SMethodNotFoundInClassFmt, [AMethodName, AClass.ClassName]);
end;

function TMCPCompletionsConfig.AddProvider(AClass: TClass; AMethod: TRttiMethod;
  ARefKind: TMCPCompletionRefKind; const ATarget, AArgument: string): TMCPCompletionProvider;
var
  LKey: string;
begin
  if ATarget.IsEmpty then
    raise EMCPException.Create(SCompletionRefTargetEmpty);

  LKey := TMCPCompletionProvider.KeyFor(ARefKind, ATarget, AArgument);
  if Registry.ContainsKey(LKey) then
    raise EMCPException.CreateFmt(SCompletionProviderDuplicateFmt, [AArgument, ATarget]);

  Result := TMCPCompletionProvider.Create;
  try
    Result.ProviderClass := AClass;
    Result.Method := AMethod;
    Result.RefKind := ARefKind;
    Result.RefTarget := ATarget;
    Result.Argument := AArgument;

    Registry.Add(LKey, Result);
  except
    Result.Free;
    raise;
  end;
end;

function TMCPCompletionsConfig.RegisterClass(AClass: TClass): TMCPCompletionsConfig;
var
  LScope: string;
  LClassType: TRttiType;
  LScopeAttr: MCPScopeAttribute;
  LPromptAttr: MCPCompleteAttribute;
  LTemplateAttr: MCPCompleteTemplateAttribute;
begin
  LScope := '';
  LClassType := TRttiUtils.Context.GetType(AClass);
  LScopeAttr := TRttiUtils.FindAttribute<MCPScopeAttribute>(LClassType);
  if Assigned(LScopeAttr) then
    LScope := LScopeAttr.Name + FConfig.Server.ScopeSeparator;

  for var LMethod in LClassType.GetMethods do
  begin
    // A prompt reference names a prompt, so it carries the same scope prefix
    // the prompt itself was registered under
    LPromptAttr := TRttiUtils.FindAttribute<MCPCompleteAttribute>(LMethod);
    if Assigned(LPromptAttr) then
      AddProvider(AClass, LMethod, TMCPCompletionRefKind.Prompt,
        LScope + LPromptAttr.Name, LPromptAttr.Argument);

    // A resource reference is a uri, which is never scoped
    LTemplateAttr := TRttiUtils.FindAttribute<MCPCompleteTemplateAttribute>(LMethod);
    if Assigned(LTemplateAttr) then
      AddProvider(AClass, LMethod, TMCPCompletionRefKind.ResourceTemplate,
        LTemplateAttr.UriTemplate, LTemplateAttr.Argument);
  end;

  Result := Self;
end;

function TMCPCompletionsConfig.RegisterCompletion(AClass: TClass;
  const AMethodName, APromptName, AArgument: string): TMCPCompletionsConfig;
begin
  AddProvider(AClass, FindMethod(AClass, AMethodName),
    TMCPCompletionRefKind.Prompt, APromptName, AArgument);

  Result := Self;
end;

function TMCPCompletionsConfig.RegisterTemplateCompletion(AClass: TClass;
  const AMethodName, AUriTemplate, AArgument: string): TMCPCompletionsConfig;
begin
  AddProvider(AClass, FindMethod(AClass, AMethodName),
    TMCPCompletionRefKind.ResourceTemplate, AUriTemplate, AArgument);

  Result := Self;
end;

function TMCPCompletionsConfig.UnregisterCompletion(const APromptName,
  AArgument: string): TMCPCompletionsConfig;
var
  LKey: string;
begin
  LKey := TMCPCompletionProvider.KeyFor(TMCPCompletionRefKind.Prompt, APromptName, AArgument);
  if not Registry.ContainsKey(LKey) then
    raise EMCPException.CreateFmt(SCompletionProviderNotFoundFmt, [AArgument, APromptName]);

  Registry.Remove(LKey);
  Result := Self;
end;

function TMCPCompletionsConfig.UnregisterTemplateCompletion(const AUriTemplate,
  AArgument: string): TMCPCompletionsConfig;
var
  LKey: string;
begin
  LKey := TMCPCompletionProvider.KeyFor(TMCPCompletionRefKind.ResourceTemplate, AUriTemplate, AArgument);
  if not Registry.ContainsKey(LKey) then
    raise EMCPException.CreateFmt(SCompletionProviderNotFoundFmt, [AArgument, AUriTemplate]);

  Registry.Remove(LKey);
  Result := Self;
end;

function TMCPCompletionsConfig.UnregisterClass(AClass: TClass): TMCPCompletionsConfig;
var
  LKeys: TArray<string>;
begin
  LKeys := [];
  for var LPair in Registry do
    if LPair.Value.ProviderClass = AClass then
      LKeys := LKeys + [LPair.Key];

  // Collected first: removing while enumerating invalidates the enumerator
  for var LKey in LKeys do
    Registry.Remove(LKey);

  Result := Self;
end;

function TMCPCompletionsConfig.ClearAll: TMCPCompletionsConfig;
begin
  Registry.Clear;
  Result := Self;
end;

function TMCPCompletionsConfig.Find(ARefKind: TMCPCompletionRefKind;
  const ATarget, AArgument: string): TMCPCompletionProvider;
begin
  if not Registry.TryGetValue(TMCPCompletionProvider.KeyFor(ARefKind, ATarget, AArgument), Result) then
    Exit(nil);

  if Result.Disabled then
    Result := nil;
end;

function TMCPCompletionsConfig.HasProviders: Boolean;
begin
  for var LPair in Registry do
    if not LPair.Value.Disabled then
      Exit(True);

  Result := False;
end;

{ TMCPSubscriptionsConfig }

constructor TMCPSubscriptionsConfig.Create(AConfig: IMCPConfig);
begin
  inherited;
  FRegistry := TMCPSubscriptionRegistry.Create;
  FRegistry.MaxCount := MCP_SUBSCRIPTION_MAX;
  FQueueCap := MCP_SUBSCRIPTION_QUEUE_CAP;
  FKeepAliveInterval := MCP_SUBSCRIPTION_KEEPALIVE_MS;
end;

function TMCPSubscriptionsConfig.GetMaxSubscriptions: Integer;
begin
  Result := FRegistry.MaxCount;
end;

procedure TMCPSubscriptionsConfig.SetMaxSubscriptions(const AValue: Integer);
begin
  // Kept on the registry rather than here: Open is what enforces it, under the
  // lock that keeps two listens from both seeing room for one more
  FRegistry.MaxCount := AValue;
end;

destructor TMCPSubscriptionsConfig.Destroy;
begin
  FRegistry.Free;
  inherited;
end;

procedure TMCPSubscriptionsConfig.Publish(ANotification: TJRPCNotification);
begin
  // The notification is built by every caller, whether or not anybody is
  // listening: the registry is the only thing that knows who wants what, and
  // asking it first would mean asking it twice.
  FRegistry.Publish(ANotification);
  ANotification.Free;
end;

procedure TMCPSubscriptionsConfig.ResourceUpdated(const AUri: string);
begin
  if AUri.IsEmpty then
    Exit;

  // Before the guard below: that guard is about what may be *said* to a
  // client, and invalidating says nothing. A uri that is not registered (any
  // more, or served by a template) may still have reads in the cache.
  if Assigned(FCacheInvalidation) then
    FCacheInvalidation.ResourceChanged(AUri);

  // Only a uri this server serves can have changed. A subscription names
  // concrete uris, so one that is not registered was never subscribable, and
  // announcing it would tell a client about something it cannot read.
  if not Assigned(FConfig) or not Assigned(FConfig.Resources) then
    Exit;

  if not FConfig.Resources.Registry.ContainsKey(AUri) then
    Exit;

  Publish(TMCPNotification.ResourceUpdated(AUri));
end;

procedure TMCPSubscriptionsConfig.ToolsChanged;
begin
  // The cache first: a client told about the change re-fetches at once, and
  // must not be answered from what the change made stale
  if Assigned(FCacheInvalidation) then
    FCacheInvalidation.ToolsChanged;

  Publish(TMCPNotification.ToolListChanged);
end;

procedure TMCPSubscriptionsConfig.PromptsChanged;
begin
  if Assigned(FCacheInvalidation) then
    FCacheInvalidation.PromptsChanged;

  Publish(TMCPNotification.PromptListChanged);
end;

procedure TMCPSubscriptionsConfig.ResourcesChanged;
begin
  if Assigned(FCacheInvalidation) then
    FCacheInvalidation.ResourcesChanged;

  Publish(TMCPNotification.ResourceListChanged);
end;

procedure TMCPSubscriptionsConfig.KindDirty(AKind: TMCPChangedKind);
begin
  Include(FPending, AKind);

  // Inside a batch the notification waits for the batch to end; outside one it
  // goes out now, which is what makes a bare RegisterTool call on a running
  // server behave the way it reads.
  if FBatchDepth = 0 then
    FlushPending;
end;

procedure TMCPSubscriptionsConfig.Batch(ADo: TProc);
begin
  if not Assigned(ADo) then
    Exit;

  // No save-and-restore of FPending here: what the body marks is the point of
  // the batch, and the outermost Batch is what sends it. A nested batch only
  // moves the boundary further out.
  Inc(FBatchDepth);
  try
    ADo;
  finally
    Dec(FBatchDepth);

    // Raised or not, the registrations the body managed are real, and a client
    // holding them without having been told is the worse half of the two.
    if FBatchDepth = 0 then
      FlushPending;
  end;
end;

procedure TMCPSubscriptionsConfig.FlushPending;
var
  LPending: set of TMCPChangedKind;
begin
  LPending := FPending;
  FPending := [];

  if TMCPChangedKind.ToolsList in LPending then
    ToolsChanged;

  if TMCPChangedKind.PromptsList in LPending then
    PromptsChanged;

  if TMCPChangedKind.ResourcesList in LPending then
    ResourcesChanged;
end;

initialization
  TJRPCConfigClassRegistry.Instance.RegisterConfigClass(TMCPConfig);

end.
