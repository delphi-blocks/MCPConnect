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
unit MCPConnect.MCP.Types.Base;

interface

{$SCOPEDENUMS ON}

uses
  System.SysUtils, System.Classes, System.Generics.Collections, System.JSON, System.Rtti,

  Neon.Core.Tags,
  Neon.Core.Types,
  Neon.Core.Attributes,
  Neon.Core.Nullables,
  Neon.Core.Persistence,
  Neon.Core.Persistence.JSON,
  Neon.Core.Serializers.RTL;

const
  // Declared as TArray<string> rather than as an anonymous "array of string":
  // Delphi 11 treats the latter as a distinct dynamic-array type and refuses to
  // assign it to a TArray<string> field or parameter.
  MCP_PROTOCOL_SUPPORTED_VERSIONS: TArray<string> = ['2026-07-28'];
  MCP_PROTOCOL_VERSION_2026_07_28 = '2026-07-28';

  /// <summary>
  ///   The protocol version the server proposes when the client requests a version
  ///   the server does not support.
  /// </summary>
  MCP_LATEST_PROTOCOL_VERSION = MCP_PROTOCOL_VERSION_2026_07_28;

  /// <summary>
  ///   The "type" discriminator of the five content blocks a sampling message
  ///   may carry, as it appears on the wire. Named so that the classes which
  ///   set their own type and TSamplingMessage, which reads a block's type back
  ///   to decide what to materialize, cannot drift apart.
  /// </summary>
  MCP_CONTENT_TEXT = 'text';
  MCP_CONTENT_IMAGE = 'image';
  MCP_CONTENT_AUDIO = 'audio';
  MCP_CONTENT_TOOL_USE = 'tool_use';
  MCP_CONTENT_TOOL_RESULT = 'tool_result';

  /// <summary>
  ///   Protocol versions this server is able to speak, checked during the
  ///   handshake against the client-requested version.
  /// </summary>
  MCP_SUPPORTED_PROTOCOL_VERSIONS: array[0..0] of string = (
    MCP_PROTOCOL_VERSION_2026_07_28
  );

  /// <summary>
  ///   The request _meta key carrying the protocol version of a single request.
  ///   Mirrored into the "MCP-Protocol-Version" header by the Streamable HTTP
  ///   transport, which is why it is a constant rather than a literal in the
  ///   NeonProperty attribute alone.
  /// </summary>
  MCP_META_PROTOCOL_VERSION = 'io.modelcontextprotocol/protocolVersion';

  /// <summary>
  ///   The request _meta key carrying the capabilities the client declares for
  ///   a single request. Required on every request like the version above, and
  ///   a constant for the same reason: TMCPRequestMetaMiddleware has to look
  ///   the key up in the raw JSON, since an absent object and an empty one
  ///   deserialize alike.
  /// </summary>
  MCP_META_CLIENT_CAPABILITIES = 'io.modelcontextprotocol/clientCapabilities';

  /// <summary>
  ///   The result _meta key carrying the server's own name and version. A
  ///   server SHOULD put it in every result, so that a client can tell what
  ///   answered it without a handshake to have asked.
  /// </summary>
  MCP_META_SERVER_INFO = 'io.modelcontextprotocol/serverInfo';

  /// <summary>
  ///   MCP Apps extension identifier (SEP-1865). A server that serves ui://
  ///   resources advertises it in the extensions map of its capabilities.
  /// </summary>
  MCP_APP_EXTENSION = 'io.modelcontextprotocol/ui';

  /// <summary>
  ///   Content type of an MCP App UI resource, required by the specification.
  /// </summary>
  MCP_APP_MIME_TYPE = 'text/html;profile=mcp-app';

resourcestring
  // Localizable messages for the MCP layer (MCPConnect.MCP.Types/Invoker/Server.Api)

  // MCPConnect.MCP.Types
  SMCPMediaTypeNotFoundForExt = 'MediaType for extension [%s] not found';
  SMCPDataUriFileNotFound = 'Building data uri: file [%s] not found';

  // MCPConnect.MCP.Invoker
  SMCPTypeKindNotSupported = 'Type kind not supported';
  SMCPUriNotCompatibleWithTemplate = 'URI not compatible with the template';
  SMCPParamsCountMismatch = 'Parameters count from method and URI are different';

  // MCPConnect.MCP.Server.Api
  SMCPToolNotFound = 'Tool [%s] not found';
  SMCPResourceNotFound = 'Resource [%s] not found';
  SMCPPromptNotFound = 'Prompt [%s] not found';
  SMCPToolCallErrorLogFmt = 'Tool [%s] raised %s: %s';
  SMCPMissingArgumentsFmt = 'Missing required arguments: %s';
  SMCPCursorInvalid = 'The cursor is not one this server issued for [%s]';
  SMCPCursorUnpaged = 'This server does not page [%s], so it issues no cursor';

type
  EMCPException = class(Exception);

  /// <summary>
  ///   How much of a per-request contract of the specification a server
  ///   enforces. One level type for the two checks that carry the same three
  ///   facts on different channels: the request-metadata headers of the
  ///   Streamable HTTP transport (Security.SetHeaderValidation,
  ///   TMCPRequestHeadersMiddleware) and the per-request "_meta" of the body
  ///   (Security.SetMetaValidation, TMCPRequestMetaMiddleware).
  /// </summary>
  /// <remarks>
  ///   Strict is the revision as written, and the default for both: the headers
  ///   and the "_meta" fields alike are REQUIRED, and a request missing one is
  ///   refused - HeaderMismatch (-32020) for a header, Invalid Params (-32602)
  ///   for a "_meta" field, both answered with HTTP 400.
  ///
  ///   Lenient keeps what is a property of the request rather than of its
  ///   completeness: a header that contradicts the body is still refused, and a
  ///   protocol version the server does not speak is still an
  ///   UnsupportedProtocolVersion (-32022). What it tolerates is absence. It is
  ///   the setting for a deployment still talking to clients written against an
  ///   earlier revision, or sitting behind an intermediary that strips headers
  ///   it does not recognize.
  ///
  ///   Off keeps the middleware out of the chain entirely.
  ///
  ///   The two are configured apart on purpose: intermediaries rewrite headers
  ///   and nothing rewrites the body, so a server may well have to relax the
  ///   first while holding the second.
  /// </remarks>
  TMCPValidationLevel = (Off, Lenient, Strict);

  /// <summary>
  ///   What happens to a request whose Origin no allowlist speaks for.
  ///   Configured with IMCPConfig.Security.SetOriginPolicy and applied by
  ///   TCORSMiddleware.
  /// </summary>
  /// <remarks>
  ///   The Streamable HTTP transport requires a server to validate the Origin
  ///   of every incoming connection, and to answer 403 when it is present and
  ///   invalid: without it a page on any website can script requests to a local
  ///   MCP server through DNS rebinding, and the server cannot tell that
  ///   traffic from its own user's.
  ///
  ///   SameOrigin is the default. With no allowlist configured, a request is
  ///   let through when it carries no Origin at all - which is every non-browser
  ///   client, since only a browser sends one - or when the Origin is this
  ///   server's own, or a loopback address. Anything else is refused. That is
  ///   the rebinding case exactly: the attacker's page carries its own domain in
  ///   the Origin, whatever address that domain resolves to.
  ///
  ///   Off restores what the library did before the check had a default: with
  ///   no allowlist, nothing is looked at. For a deployment on a trusted network
  ///   with no browser anywhere near it, or behind an intermediary that rewrites
  ///   the header.
  ///
  ///   Neither value has any say once SetAllowedOrigins names something: an
  ///   explicit allowlist is the policy, and only what it names is let through.
  /// </remarks>
  TMCPOriginPolicy = (Off, SameOrigin);


  TStringPair = TPair<string, string>;
  TStringMap = TArray<TStringPair>;

  TAnyMap = class(TDictionary<string, TValue>);

  TAnyMapOwned = class(TDictionary<string, TValue>)
  public
    destructor Destroy; override;
  end;

  /// <summary>
  ///   Helpers for the lists of scopes an MCP tool, resource or prompt requires.
  /// </summary>
  TMCPScopeList = record
  public const
    Separators: array[0..1] of Char = (',', ';');
  public
    /// <summary>
    ///   Splits a list of scopes separated by commas or semicolons, trimming them and
    ///   dropping the empty ones and the duplicates.
    /// </summary>
    class function Parse(const AScopes: string): TArray<string>; static;

    /// <summary>Union of the two lists, without duplicates, keeping the order.</summary>
    class function Merge(const AScopes, AOther: TArray<string>): TArray<string>; static;

    /// <summary>Whether AScope is in AScopes (case-sensitive, as OAuth scopes are).</summary>
    class function Contains(const AScopes: TArray<string>; const AScope: string): Boolean; static;
  end;

  TOAuthProtectedResourceMetadata = class
  private
    FResource: string;
    FAuthorizationServers: TArray<string>;
    FScopesSupported: TArray<string>;
    FBearerMethodsSupported: TArray<string>;
    FResourceName: string;
    FResourceDocumentation: string;
  public

    /// <summary>
    /// REQUIRED - The URI of the protected resource (es. http://localhost:8080/mcp)
    /// </summary>
    property Resource: string read FResource write FResource;

    /// <summary>
    /// REQUIRED - Lista degli authorization server che possono emettere token per questa risorsa
    /// </summary>
    [NeonInclude(IncludeIf.NotEmpty)]
    property AuthorizationServers: TArray<string> read FAuthorizationServers write FAuthorizationServers;

    /// <summary>
    /// OPTIONAL - Scopes supportati dalla risorsa
    /// </summary>
    [NeonInclude(IncludeIf.NotEmpty)]
    property ScopesSupported: TArray<string> read FScopesSupported write FScopesSupported;

    /// <summary>
    /// OPTIONAL - Metodi Bearer supportati (es. 'header', 'body', 'query')
    /// </summary>
    [NeonInclude(IncludeIf.NotEmpty)]
    property BearerMethodsSupported: TArray<string> read FBearerMethodsSupported write FBearerMethodsSupported;

    /// <summary>
    /// OPTIONAL - Nome leggibile della risorsa
    /// </summary>
    [NeonInclude(IncludeIf.NotEmpty)]
    property ResourceName: string read FResourceName write FResourceName;

    /// <summary>
    /// OPTIONAL - URL alla documentazione della risorsa
    /// </summary>
    [NeonInclude(IncludeIf.NotEmpty)]
    property ResourceDocumentation: string read FResourceDocumentation write FResourceDocumentation;
  end;

  /// <summary>
  ///   Holds the decoded payload (claims) of the OAuth access token.
  ///   Always instantiated and injected into the request context.
  /// </summary>
  /// <remarks>
  ///   The setters let a validator that is not decoding a JWT (an API key validator,
  ///   typically) describe the caller in the same terms. Setting an empty string, an
  ///   empty array or a zero date removes the claim, which reads back as the default.
  /// </remarks>
  TMCPAccessToken = class
  public const
    ClaimSubject = 'sub';
    ClaimName = 'name';
    ClaimEMail = 'email';
    ClaimScope = 'scope';
    ClaimEntraScope = 'scp';
    ClaimEmailVerified = 'email_verified';
    ClaimPreferredUsername = 'preferred_username';
    ClaimGivenName = 'given_name';
    ClaimFamilyName = 'family_name';
    ClaimIssuer = 'iss';
    ClaimAudience = 'aud';
    ClaimClientId = 'client_id';
    ClaimAuthorizedParty = 'azp';
    ClaimExpiration = 'exp';
    ClaimIssuedAt = 'iat';
    ClaimNotBefore = 'nbf';
  private
    FPayload: TJSONObject;
    FAuthenticated: Boolean;
    function GetName: string;
    function GetEMail: string;
    function GetSubject: string;
    function GetScope: string;
    function GetScopes: TArray<string>;
    function GetEmailVerified: Boolean;
    function GetPreferredUsername: string;
    function GetGivenName: string;
    function GetFamilyName: string;
    function GetIssuer: string;
    function GetAudience: TArray<string>;
    function GetClientId: string;
    function GetExpiration: TDateTime;
    function GetIssuedAt: TDateTime;
    function GetNotBefore: TDateTime;
    procedure SetName(const AValue: string);
    procedure SetEMail(const AValue: string);
    procedure SetSubject(const AValue: string);
    procedure SetScope(const AValue: string);
    procedure SetEmailVerified(const AValue: Boolean);
    procedure SetPreferredUsername(const AValue: string);
    procedure SetGivenName(const AValue: string);
    procedure SetFamilyName(const AValue: string);
    procedure SetIssuer(const AValue: string);
    procedure SetAudience(const AValue: TArray<string>);
    procedure SetClientId(const AValue: string);
    procedure SetExpiration(const AValue: TDateTime);
    procedure SetIssuedAt(const AValue: TDateTime);
    procedure SetNotBefore(const AValue: TDateTime);

    /// <summary>
    ///   Replaces the claim AName with AValue (taking ownership of it), or removes it
    ///   when AValue is nil. TJSONObject.AddPair alone would add a duplicate key.
    /// </summary>
    procedure SetClaim(const AName: string; AValue: TJSONValue);
    procedure SetStringClaim(const AName, AValue: string);
    function GetDateClaim(const AName: string): TDateTime;
    procedure SetDateClaim(const AName: string; const AValue: TDateTime);
  public
    constructor Create;
    destructor Destroy; override;

    procedure FromString(const AJsonString :string);

    /// <summary>
    ///   Replaces this token's claims with a copy of ASource's.
    /// </summary>
    /// <remarks>
    ///   A validator builds the claims into a token of its own and hands them over only
    ///   once every check has passed. Copying the payload is what that hand-over is;
    ///   going through JSON and back would cost two passes over it and put whatever the
    ///   writer normalises between the claims that were checked and the claims a tool
    ///   is given.
    /// </remarks>
    procedure Assign(ASource: TMCPAccessToken);
    function ToString: string; override;

    /// <summary>Whether the token grants AScope (case-sensitive).</summary>
    function HasScope(const AScope: string): Boolean;

    /// <summary>
    ///   Whether the token grants every scope in AScopes. An empty list is always
    ///   satisfied.
    /// </summary>
    function HasScopes(const AScopes: TArray<string>): Boolean;

    /// <summary>The scopes in AScopes that the token does not grant.</summary>
    function MissingScopes(const AScopes: TArray<string>): TArray<string>;

    /// <summary>Raw decoded JWT payload (all claims), for direct access to non-wrapped claims.</summary>
    property Payload: TJSONObject read FPayload;

    /// <summary>Subject ("sub"): the unique identifier of the authenticated user/entity.</summary>
    property Subject: string read GetSubject write SetSubject;
    /// <summary>Display name of the user ("name").</summary>
    property Name: string read GetName write SetName;
    /// <summary>User's email address ("email").</summary>
    property EMail: string read GetEMail write SetEMail;
    /// <summary>
    ///   Space-delimited authorized scopes ("scope", falling back to Entra ID's "scp").
    ///   Written to "scope".
    /// </summary>
    property Scope: string read GetScope write SetScope;
    /// <summary>The authorized scopes (see Scope) split into a list.</summary>
    property Scopes: TArray<string> read GetScopes;
    /// <summary>Whether the user's email address has been verified ("email_verified").</summary>
    property EmailVerified: Boolean read GetEmailVerified write SetEmailVerified;
    /// <summary>Preferred username claim ("preferred_username").</summary>
    property PreferredUsername: string read GetPreferredUsername write SetPreferredUsername;
    /// <summary>User's given (first) name ("given_name").</summary>
    property GivenName: string read GetGivenName write SetGivenName;
    /// <summary>User's family (last) name ("family_name").</summary>
    property FamilyName: string read GetFamilyName write SetFamilyName;

    /// <summary>Token issuer ("iss"): must match the authorization server's issuer.</summary>
    property Issuer: string read GetIssuer write SetIssuer;
    /// <summary>
    ///   Token audience ("aud"): must include this resource server's canonical URI
    ///   (RFC 8707). Written as a JSON array.
    /// </summary>
    property Audience: TArray<string> read GetAudience write SetAudience;
    /// <summary>
    ///   Authorized client/party ("client_id", falling back to "azp"). Written to
    ///   "client_id".
    /// </summary>
    property ClientId: string read GetClientId write SetClientId;
    /// <summary>Expiration time ("exp", UTC); 0 if the claim is absent.</summary>
    property Expiration: TDateTime read GetExpiration write SetExpiration;
    /// <summary>Issued-at time ("iat", UTC); 0 if the claim is absent.</summary>
    property IssuedAt: TDateTime read GetIssuedAt write SetIssuedAt;
    /// <summary>Not-before time ("nbf", UTC); 0 if the claim is absent.</summary>
    property NotBefore: TDateTime read GetNotBefore write SetNotBefore;

    /// <summary>
    ///   Whether a validator that identifies the caller accepted this token:
    ///   an OAuth token validator, or an IAuthTokenConfig validator function
    ///   or class.
    /// </summary>
    /// <remarks>
    ///   Every request carries a token, empty when nobody authenticated, so
    ///   its presence says nothing. The static shared token of
    ///   IAuthTokenConfig.SetToken leaves this False: it is a gate, not an
    ///   identity, since everybody holding it is the same caller. A True
    ///   token may still carry no subject; code that needs one checks
    ///   Subject as well.
    /// </remarks>
    property Authenticated: Boolean read FAuthenticated write FAuthenticated;
  end;

  /// <summary>
  ///   The sender or recipient of messages and data in a conversation.
  /// </summary>
  TRole = (
    Assistant,
    User
  );

  TMime = class
  public const
    Text = 'text/plain';
    Json = 'application/json';
    Image = 'image';
    ImagePng = 'image/png';
    ImageJpg = 'image/jpg';
    OctectStream = 'application/octet-stream';
  end;

  TFlatMetaClass = class
  public
    [NeonIgnore] Tags: TAttributeTags;

    /// <summary>
    /// AdditionalData is a metadata object that is reserved by MCP for storing additional information
    /// </summary>
    [NeonUnwrapped, NeonInclude(IncludeIf.NotEmpty)]
    AdditionalData: TJSONObject;
  public
    constructor Create;
    destructor Destroy; override;
  end;


  TMetaClass = class
  public
    [NeonIgnore] Tags: TAttributeTags;

    /// <summary>
    /// Meta is a metadata object that is reserved by MCP for storing additional information
    /// </summary>
    [NeonProperty('_meta'), NeonInclude(IncludeIf.NotEmpty)] Meta: TJSONObject;
  public
    constructor Create;
    destructor Destroy; override;
  end;

  /// <summary>
  ///   Optional annotations for the client. The client can use annotations to inform how objects
  ///   are used or displayed
  /// </summary>
  TAnnotations = class

    /// <summary>
    ///   Describes who the intended customer of this object or data is.
    /// </summary>
    /// <remarks>
    ///   It can include multiple entries to indicate content useful for multiple audiences (e.g.,
    ///   `["user", "assistant"]`).
    /// </remarks>
    [NeonInclude(IncludeIf.NotEmpty)] Audience: TArray<string>;

    /// <summary>
    ///   The moment the resource was last modified, as an ISO 8601 formatted string.
    /// </summary>
    /// <example>
    ///   Last activity timestamp in an open file, timestamp when the resource was attached, etc.
    /// </example>
    LastModified: NullDateTime;

    /// <summary>
    ///   Describes how important this data is for operating the server. A value of 1 means "most
    ///   important," and indicates that the data is effectively required, while 0 means "least
    ///   important," and indicates that the data is entirely optional.
    /// </summary>
    Priority: Nullable<Currency>;
  end;

  /// <summary>
  ///   An optionally-sized icon that can be displayed in a user interface
  /// </summary>
  TMCPIcon = record
  private
    function ReadMWord(AStream: TFileStream): Word;
    procedure GetPNGSize(const AFileName: string; var AWidth, AHeight: Word);
    function GetPNGSizeString(const AFileName: string): string;
  public

    /// <summary>
    ///   A standard URI pointing to an icon resource. May be an HTTP/HTTPS URL or a data:
    ///   URI with Base64-encoded image data. <br />
    ///   <br />
    ///   Consumers SHOULD takes steps to ensure URLs serving icons are from the same domain as the
    ///   client/server or a trusted domain.
    /// </summary>
    /// <remarks>
    ///   Format: uri
    /// </remarks>
    Src: string;

    /// <summary>
    ///   Optional MIME type override if the source MIME type is missing or generic.
    /// </summary>
    /// <example>
    ///   "image/png", "image/jpeg", or "image/svg+xml"
    /// </example>
    MimeType: NullString;

    /// <summary>
    ///   Optional array of strings that specify sizes at which the icon can be used. Each string
    ///   should be in WxH format (e.g., "48x48", "96x96") or "any" for scalable formats like SVG
    /// </summary>
    /// <remarks>
    ///   If not provided, the client should assume that the icon can be used at any size
    /// </remarks>
    [NeonInclude(IncludeIf.NotEmpty)] Sizes: TArray<string>;

    /// <summary>
    ///   Optional specifier for the theme this icon is designed for. light indicates the icon is
    ///   designed to be used with a light background, and dark indicates the icon is designed to be
    ///   used with a dark background. If not provided, the client should assume the icon can be
    ///   used with any theme
    /// </summary>
    /// <remarks>
    ///   Valid values: dark, light
    /// </remarks>
    Theme: NullString;


    procedure FromFile(const AIcon: string);
  end;

  TMCPIconList = TArray<TMCPIcon>;


  /// <summary>
  ///   TImplementation describes the name and version of an MCP implementation.
  /// </summary>
  TImplementation = class

    /// <summary>
    ///   Name is the name of the implementation.
    /// </summary>
    Name: string;

    /// <summary>
    ///   Version is the version of the implementation.
    /// </summary>
    Version: string;

    /// <summary>
    ///   An optional human-readable description of what this implementation does. This can be used
    ///   by clients or servers to provide context about their purpose and capabilities. For
    ///   example, a server might describe the types of resources or tools it provides, while a
    ///   client might describe its intended use case.
    /// </summary>
    Description: NullString;

    /// <summary>
    ///   Intended for UI and end-user contexts - optimized to be human-readable and easily
    ///   understood, even by those unfamiliar with domain-specific terminology
    /// </summary>
    /// <remarks>
    ///   If not provided, the name should be used for display (except for Tool, where
    ///   annotations.title should be given precedence over using name, if present)
    /// </remarks>
    Title: NullString;

    /// <summary>
    ///   An optional URL of the website for this implementation
    /// </summary>
    /// <remarks>
    ///   Format: uri
    /// </remarks>
    WebsiteUrl: NullString;

    /// <summary>
    ///   Optional set of sized icons that the client can display in a user interface
    /// </summary>
    [NeonInclude(IncludeIf.NotEmpty)] Icons: TMCPIconList;
  end;

  /// <summary>
  ///   TRootsCapability is present if the client supports listing roots.
  /// </summary>
  TRootsCapability = record
    [NeonIgnore] Enabled: Boolean;
    procedure SetEnabled(AValue: Boolean);
  end;

  TMCPElicitation = class
  public
    [NeonInclude(IncludeIf.NotEmpty)] Form: TJSONObject;
    [NeonInclude(IncludeIf.NotEmpty)] Url: TJSONObject;
  public
    constructor Create;
    destructor Destroy; override;

    /// <summary>True when the client declared the form elicitation mode.</summary>
    function SupportsForm: Boolean;

    /// <summary>True when the client declared the url elicitation mode.</summary>
    function SupportsUrl: Boolean;
  end;

  /// <summary>
  ///   The sampling sub-capabilities a client may declare. 2026-07-28 turned
  ///   "sampling" from a bare marker object into a structured one.
  /// </summary>
  TMCPSampling = class
  public
    /// <summary>
    ///   Present if the client can include conversation context in a sampling
    ///   request (the "includeContext" parameter).
    /// </summary>
    [NeonInclude(IncludeIf.NotEmpty)] Context: TJSONObject;

    /// <summary>
    ///   Present if the client can pass tools to the model during sampling
    ///   (the "tools" and "toolChoice" parameters).
    /// </summary>
    [NeonInclude(IncludeIf.NotEmpty)] Tools: TJSONObject;
  public
    constructor Create;
    destructor Destroy; override;

    /// <summary>True when the client declared the context sub-capability.</summary>
    function SupportsContext: Boolean;

    /// <summary>True when the client declared the tools sub-capability.</summary>
    function SupportsTools: Boolean;
  end;

  /// <summary>
  ///   TClientCapabilities represents capabilities a client may support.
  /// </summary>
  TClientCapabilities = class

    /// <summary>
    ///   Present if the client supports elicitation from the server.
    /// </summary>
    [NeonInclude(IncludeIf.NotEmpty)] Elicitation: TMCPElicitation;

    /// <summary>
    ///   Experimental, non-standard capabilities that the client supports.
    /// </summary>
    [NeonProperty('experimental'), NeonInclude(IncludeIf.NotEmpty)] &Experimental: TJSONObject;

    /// <summary>
    ///   Present if the client supports listing roots.
    /// </summary>
    [NeonInclude(IncludeIf.NotNull)] Roots: Nullable<TRootsCapability>;

    /// <summary>
    ///   Present if the client supports sampling from an LLM, and which of the
    ///   sampling sub-capabilities it offers.
    /// </summary>
    [NeonInclude(IncludeIf.NotEmpty)] Sampling: TMCPSampling;

    /// <summary>
    ///   Optional MCP extensions that the client supports. Keys are extension
    ///   identifiers (e.g., "io.modelcontextprotocol/oauth-client-credentials"),
    ///   and values are per-extension settings objects. An empty object indicates
    ///   support with no settings.
    /// </summary>
    /// <remarks>
    ///   Keys MUST follow the _meta key naming rules, with a mandatory prefix.
    /// </remarks>
    [NeonInclude(IncludeIf.NotEmpty)] Extensions: TJSONObject;


  public
    constructor Create;
    destructor Destroy; override;

    procedure EnableRoots;
  end;


  /// <summary>
  /// T  ServerCapabilities represents capabilities that a server may support.
  /// </summary>
  TServerCapabilities = class

    /// <summary>
    /// T  PromptsCapability is present if the server offers any prompt templates.
    /// </summary>
    public type TPromptsCapability = record

      /// <summary>
      ///   Whether this server supports notifications for changes to the prompt list.
      /// </summary>
      ListChanged: NullBoolean;
    end;

    /// <summary>
    /// TResourcesCapability is present if the server offers any resources to read.
    /// </summary>
    public type TResourcesCapability = record

      /// <summary>
      ///   Whether this server supports subscribing to resource updates.
      /// </summary>
      Subscribe: NullBoolean;

      /// <summary>
      ///   Whether this server supports notifications for changes to the resource list.
      /// </summary>
      ListChanged: NullBoolean;
    end;

    /// <summary>
    /// TToolsCapability is present if the server offers any tools to call.
    /// </summary>
    public type TToolsCapability = record

      /// <summary>
      ///   Whether this server supports notifications for changes to the tool list.
      /// </summary>
      ListChanged: NullBoolean;
    end;
  public

    /// <summary>
    ///   Present if the server supports argument autocompletion suggestions
    /// </summary>
    /// <remarks>
    ///   Left nil until EnableCompletions is called, and included on NotNull
    ///   rather than NotEmpty: the capability is declared by an empty object,
    ///   which NotEmpty would drop.
    /// </remarks>
    [NeonInclude(IncludeIf.NotNull)] Completions: TJSONObject;

    /// <summary>
    ///   Experimental, non-standard capabilities that the server supports.
    /// </summary>
    [NeonProperty('experimental'), NeonInclude(IncludeIf.NotEmpty)] &Experimental: TJSONObject;


    /// <summary>
    ///   Optional MCP extensions that the server supports. Keys are extension
    ///   identifiers (e.g., "io.modelcontextprotocol/tasks"), and values are
    ///   per-extension settings objects. An empty object indicates support with
    ///   no settings.
    /// </summary>
    [NeonInclude(IncludeIf.NotEmpty)] Extensions: TJSONObject;

    /// <summary>
    ///   Present if the server supports sending log messages to the client.
    /// </summary>
    /// <remarks>
    ///   Left nil until EnableLogging is called, as Completions is and for the
    ///   same reason.
    /// </remarks>
    [NeonInclude(IncludeIf.NotNull)] Logging: TJSONObject;

    /// <summary>
    ///   Present if the server offers any prompt templates.
    /// </summary>
    [NeonInclude(IncludeIf.NotEmpty)] Prompts: TPromptsCapability;

    /// <summary>
    ///   Present if the server offers any resources to read.
    /// </summary>
    [NeonInclude(IncludeIf.NotEmpty)] Resources: TResourcesCapability;

    /// <summary>
    ///   Present if the server offers any tools to call.
    /// </summary>
    [NeonInclude(IncludeIf.NotEmpty)] Tools: TToolsCapability;

  public
    constructor Create;
    destructor Destroy; override;

    /// <summary>
    ///   Declares support for argument autocompletion (completion/complete).
    /// </summary>
    procedure EnableCompletions;

    /// <summary>
    ///   Declares that tools may send log messages (TMCPLog), which the
    ///   specification requires of a server that does.
    /// </summary>
    procedure EnableLogging;

    /// <summary>
    ///   Advertises an extension in the capabilities map, replacing the settings
    ///   if it was already there. The capabilities take ownership of ASettings.
    /// </summary>
    procedure AddExtension(const AName: string; const ASettings: TJSONObject);

    /// <summary>
    ///   Copies what ASource declares into this one, JSON members included.
    /// </summary>
    /// <remarks>
    ///   The capabilities a server is configured with belong to its
    ///   configuration and outlive any one request, while the ones in a
    ///   server/discover result are freed with the result: what travels between
    ///   the two is a copy.
    /// </remarks>
    procedure Assign(ASource: TServerCapabilities);
  end;

  /// <summary>
  ///   The severity of a log message. These map to the syslog severities of
  ///   RFC 5424 §6.2.1, and are named in lower case on the wire.
  /// </summary>
  [NeonEnumNames('alert,critical,debug,emergency,error,info,notice,warning')]
  TMCPLogLevel = (Alert, Critical, Debug, Emergency, Error, Info, Notice, Warning);

  TRequestMetaObject = class(TFlatMetaClass)

    /// <summary>
    ///   REQUIRED: The latest version of the Model Context Protocol that the client supports.
    /// </summary>
    [NeonProperty(MCP_META_PROTOCOL_VERSION)]
    ProtocolVersion: string;

    /// <summary>
    ///   REQUIRED: Client capabilities.
    /// </summary>
    [NeonProperty(MCP_META_CLIENT_CAPABILITIES)]
    Capabilities: TClientCapabilities;

    /// <summary>
    ///   Client implementation information.
    /// </summary>
    [NeonProperty('io.modelcontextprotocol/clientInfo'), NeonInclude(IncludeIf.NotEmpty)]
    ClientInfo: TImplementation;

    /// <summary>
    ///   The severity of a log message.
    /// </summary>
    [NeonProperty('io.modelcontextprotocol/logLevel')]
    LogLevel: Nullable<TMCPLogLevel>;

    /// <summary>
    ///   A progress token, used to associate progress notifications with the
    ///   original request. Present only when the client asked for out-of-band
    ///   progress; a server is not obliged to send any.
    /// </summary>
    /// <remarks>
    ///   A ProgressToken is a string or an integer, so it is carried as raw
    ///   JSON and owned here. Read it with HasProgressToken, and hand it to
    ///   TMCPNotification.Progress to answer on it.
    /// </remarks>
    [NeonInclude(IncludeIf.NotEmpty)] ProgressToken: TJSONValue;

  public
    constructor Create;
    destructor Destroy; override;

    /// <summary>
    ///   True when the client asked for progress notifications on this request.
    /// </summary>
    function HasProgressToken: Boolean;

    procedure SetProgressToken(const AToken: string); overload;
    procedure SetProgressToken(AToken: Int64); overload;
  end;

  /// <summary>
  ///   Common params of any request: the "_meta" every 2026-07-28 request must
  ///   carry, with the protocol version and the client's capabilities in it.
  /// </summary>
  TRequestMetaParams = class
    /// <remarks>
    ///   The Neon name is not optional here: without it the member binds as
    ///   "requestMeta" and the incoming "_meta" - protocol version, client
    ///   capabilities, log level - is silently dropped on every request.
    /// </remarks>
    [NeonProperty('_meta')] RequestMeta: TRequestMetaObject;

    constructor Create;
    destructor Destroy; override;
  end;


  TPaginatedRequestParams = class(TRequestMetaParams)

    /// <summary>
    ///   An opaque token representing the current pagination position. If provided, the server
    ///   should return results starting after this cursor.
    /// </summary>
    Cursor: NullString;
  end;

  /// <summary>
  ///   The four lists the specification allows a server to page, and what a
  ///   cursor is scoped to: one minted for tools/list means nothing to
  ///   prompts/list, and saying so is how a client's mistake is caught.
  /// </summary>
  TMCPPageKind = (Tools, Resources, Templates, Prompts);

  /// <summary>
  ///   The cursor MCPConnect mints and reads back: the list it belongs to and
  ///   the sort key of the last item already sent, Base64-encoded.
  /// </summary>
  /// <remarks>
  ///   Opaque is a promise made to the *client* - "don't parse it, don't
  ///   modify it, don't read anything into its value" - not an obligation on
  ///   the server to make it unreadable. It is not signed: a cursor selects a
  ///   position in a list the caller may already read whole, so there is
  ///   nothing in it to protect. Contrast MRTR's requestState, which can
  ///   influence authorization and therefore has to be signed by the
  ///   application (see the compliance report §4.4).
  ///
  ///   The position is a key and not an index, which is what makes it *stable*
  ///   in the sense the specification asks for: registering or unregistering a
  ///   feature between two pages shifts every index after it, while "everything
  ///   after this name" still means what it meant.
  /// </remarks>
  TMCPCursor = record
  private
    const Separator = '|';
  public
    /// <summary>
    ///   The list's name, as it appears inside a cursor and in the message of
    ///   the error that refuses a wrong one.
    /// </summary>
    class function KindNameOf(AKind: TMCPPageKind): string; static;

    /// <summary>
    ///   The cursor that resumes AKind's list after the item whose sort key is
    ///   AKey.
    /// </summary>
    class function Encode(AKind: TMCPPageKind; const AKey: string): string; static;

    /// <summary>
    ///   The key ACursor resumes after, or False when ACursor is not one of
    ///   this server's cursors for AKind - not Base64, or minted for another
    ///   list. An unknown key is *not* a failure: it names a position, and
    ///   "everything after it" is well defined even for an item that has since
    ///   been unregistered.
    /// </summary>
    class function TryDecode(AKind: TMCPPageKind; const ACursor: string; out AKey: string): Boolean; static;
  end;

  /// <summary>
  ///   How large a page the server answers a list request with.
  /// </summary>
  /// <remarks>
  ///   Unset means no paging at all: the whole list, and no nextCursor - which
  ///   is the only safe default, since paging is a MAY and a client that never
  ///   follows a cursor would otherwise silently see a truncated list. An
  ///   unset record is also how a section defers to the server, and the server
  ///   to that default, exactly as TMCPCacheHints does.
  /// </remarks>
  TMCPPaging = record
  private
    FAssigned: Boolean;
  public
    /// <summary>Items per page. Zero or less means no paging.</summary>
    PageSize: Integer;

    class function Create(APageSize: Integer): TMCPPaging; static;

    /// <summary>Whether paging was configured at this level at all.</summary>
    property IsAssigned: Boolean read FAssigned;
  end;

  /// <summary>
  ///   Extends MetaObject with additional result-specific fields. All key
  ///   naming rules from MetaObject apply.
  /// </summary>
  TResultMetaObject = class(TFlatMetaClass)
  public
    /// <summary>
    ///   Who answered: the server's name and version, which a server SHOULD
    ///   report in every result. Filled from IMCPConfig.Server by the api layer
    ///   (TMCPApi.Identify), so a tool has nothing to do about it.
    /// </summary>
    /// <remarks>
    ///   Written out only when it says something. The object is always there -
    ///   code that fills it in needs no nil check - but an unnamed server would
    ///   otherwise put {"name":"","version":""} in every reply, which is worse
    ///   than the absent member the specification allows: a client reading it
    ///   would believe the server had told it something.
    /// </remarks>
    [NeonProperty(MCP_META_SERVER_INFO), NeonInclude(IncludeIf.CustomFunction)]
    ServerInfo: TImplementation;
  public
    constructor Create;
    destructor Destroy; override;

    /// <summary>
    ///   Neon include hook for ServerInfo (see the NeonInclude attribute
    ///   above): a server that has not been named has nothing to report.
    /// </summary>
    function ShouldInclude(const AContext: TNeonIgnoreIfContext): Boolean;
  end;

  [NeonEnumNames('complete,input_required')]
  TResultType = (Complete, InputRequired);

  [NeonEnumNames('public,private')]
  TCacheScope = (ScopePublic, ScopePrivate);


  TBaseResult = class
    /// <summary>
    ///   Extends MetaObject with additional result-specific fields. All key
    ///   naming rules from MetaObject apply.
    /// </summary>
    [NeonProperty('_meta')]
    ResultMeta: TResultMetaObject;

    /// <summary>
    ///   Indicates the type of the result, which allows the client to determine
    ///   how to parse the result object.
    ///   Servers implementing this protocol version MUST include this field.
    /// </summary>
    ResultType: TResultType;

  public
    constructor Create;
    destructor Destroy; override;
  end;


  TCachedResult = class(TBaseResult)
  public
    /// <summary>
    ///   Indicates the intended scope of the cached response, analogous to HTTP
    ///   Cache-Control: public vs Cache-Control: private.
    /// </summary>
    CacheScope: TCacheScope;

    /// <summary>
    ///   A hint from the server indicating how long (in milliseconds) the
    ///   client MAY cache this response before re-fetching. Semantics are
    ///   analogous to HTTP Cache-Control max-age.
    /// </summary>
    TtlMs: UInt64;
  public
    constructor Create;

    /// <summary>
    ///   Makes the result own the items of its lists. A no-op here.
    /// </summary>
    /// <remarks>
    ///   The four list results are built over the registries' own items, so
    ///   their lists do not own them. A result decoded from JSON (a cache
    ///   hit, a client reading a reply) holds items nobody else owns; called
    ///   once after decoding, this hands them to the result, which frees them
    ///   with itself.
    /// </remarks>
    procedure AdoptItems; virtual;
  end;

  /// <summary>
  ///   How long a client may consider a result fresh, and who may share the
  ///   cached copy: the two hints every cacheable result carries. Configured
  ///   with SetCacheHints, on IMCPConfig.Server for the whole server and on the
  ///   Tools, Resources and Prompts sections for what each of them answers.
  /// </summary>
  /// <remarks>
  ///   A server that configures none keeps the conservative pair the results
  ///   are born with - immediately stale, and private to the caller - which is
  ///   what a library must default to: it cannot know whether a list is the
  ///   same for every user, and a wrong "public" is a cache shared across
  ///   authorization contexts.
  ///
  ///   The hints are a freshness *hint* and nothing more. They say how long a
  ///   client may reasonably avoid re-fetching, not how long the data is
  ///   guaranteed to stand; a list_changed notification invalidates a cached
  ///   response whatever its TTL says, and access control is never the
  ///   cacheScope's job.
  /// </remarks>
  TMCPCacheHints = record
  private
    FAssigned: Boolean;
  public
    /// <summary>Freshness in milliseconds. Zero means immediately stale.</summary>
    TtlMs: UInt64;

    /// <summary>
    ///   Public for a result that is the same for every caller, private for
    ///   one that is not. A cache is never shared across authorization
    ///   contexts when this is private.
    /// </summary>
    Scope: TCacheScope;

    class function Create(ATtlMs: UInt64; AScope: TCacheScope): TMCPCacheHints; static;

    /// <summary>
    ///   Writes the hints into a result. A result that is not cacheable - an
    ///   interim "input_required" one, which carries no hints at all - is left
    ///   alone.
    /// </summary>
    procedure ApplyTo(AResult: TBaseResult);

    /// <summary>
    ///   Whether these hints were configured. An unset record says nothing and
    ///   changes no result, which is how a section defers to the server and the
    ///   server to the defaults.
    /// </summary>
    property IsAssigned: Boolean read FAssigned;
  end;

  /// <summary>
  ///   What the server-side response cache is told when the application
  ///   announces a change through IMCPConfig.Subscriptions.
  /// </summary>
  /// <remarks>
  ///   Declared here, and not in the caching unit, so that the subscriptions
  ///   section can hold one without its unit (and every consumer of IMCPConfig)
  ///   compiling against the storage layer. Implemented by
  ///   TMCPResponseCaching (MCPConnect.MCP.Middleware.Caching), which does not
  ///   count references: the server's middleware list owns it.
  /// </remarks>
  IMCPCacheInvalidation = interface
    ['{61AA0B58-2973-4CBE-8150-CF5564885E6E}']

    /// <summary>
    ///   The tool list changed: cached tools/list, tools/call and
    ///   server/discover answers are stale.
    /// </summary>
    procedure ToolsChanged;

    /// <summary>
    ///   The resource list changed: cached resources/list, resources/read
    ///   and server/discover answers are stale.
    /// </summary>
    procedure ResourcesChanged;

    /// <summary>
    ///   The prompt list changed: cached prompts/list, prompts/get and
    ///   server/discover answers are stale.
    /// </summary>
    procedure PromptsChanged;

    /// <summary>
    ///   The content of one resource changed: cached reads of AUri are stale.
    /// </summary>
    /// <param name="AUri">
    ///   The uri as clients read it, registered or not.
    /// </param>
    procedure ResourceChanged(const AUri: string);
  end;


  /// <summary>
  ///   The result returned by the server for a server/discover request.
  /// </summary>
  TDiscoverResult = class(TCachedResult)
  public

    /// <summary>
    ///   MCP Protocol Versions this server supports. The client should choose a
    ///   version from this list for use in subsequent requests.
    /// </summary>
    SupportedVersions: TArray<string>;

    /// <summary>
    ///   Capabilities that a server may support. Known capabilities are defined
    ///   here, in this schema, but this is not a closed set: any server can
    ///   define its own, additional capabilities.
    /// </summary>
    Capabilities: TServerCapabilities;

    /// <summary>
    ///   <para>
    ///     Natural-language guidance describing the server and its features.
    ///   </para>
    ///   <para>
    ///     This can be used by clients to improve an LLM's understanding of
    ///     available tools (e.g., by including it in a system prompt). It
    ///     should focus on information that helps the model use the server
    ///     effectively and should not duplicate information already in tool
    ///     descriptions.
    ///   </para>
    /// </summary>
    Instructions: NullString;
  public
    constructor Create;
    destructor Destroy; override;
  end;

  /// <summary>
  ///   Parameters of an "elicitation/create" input request: the server asks the
  ///   client to collect information from the user, either by rendering a form
  ///   (mode "form", the default) or by opening a URL (mode "url").
  /// </summary>
  TElicitRequestParams = class(TMetaClass)
  public

    /// <summary>
    ///   The message to present to the user.
    /// </summary>
    Message: string;

    /// <summary>
    ///   The elicitation mode: "form" or "url". An absent value means "form".
    /// </summary>
    Mode: NullString;

    /// <summary>
    ///   [form mode] A restricted subset of JSON Schema describing the content
    ///   requested from the user: an object schema whose properties are all
    ///   PrimitiveSchemaDefinition values.
    /// </summary>
    /// <remarks>
    ///   Build it with TMCPElicitationSchema (MCPConnect.MCP.Types.Elicitation),
    ///   which types the PrimitiveSchemaDefinition family and renders it; the
    ///   raw object stays the carrier because the eight schema variants are a
    ///   union Neon cannot write polymorphically.
    /// </remarks>
    [NeonInclude(IncludeIf.NotEmpty)] RequestedSchema: TJSONObject;

    /// <summary>
    ///   [url mode] The URL the client must open to complete the interaction.
    /// </summary>
    Url: NullString;
  public
    constructor Create;
    destructor Destroy; override;
  end;

  TElicitAction = (Accept, Cancel, Decline);
  TElicitResult = class(TMetaClass)

    /// <summary>
    ///   The user action in response to the elicitation.
    /// </summary>
    Action: TElicitAction;

    /// <summary>
    ///   The values the user supplied, as a map of property name to value.
    ///   Present only when Action is Accept. Owned by the result.
    /// </summary>
    /// <remarks>
    ///   anyOf [Array&lt;string&gt;, string U integer U boolean]
    /// </remarks>
    Content: TJSONValue;
  public
    destructor Destroy; override;
  end;

  { ************ Contents ************ }

  TResultContentType = (Text, Audio, Image, Link, EmbeddedText, EmbeddedBlob);

  /// <summary>
  ///   Base class for the content(s)
  /// </summary>
  TBaseContent = class(TMetaClass)
  public
    /// <summary>
    ///   Optional annotations for the client. The client can use annotations to inform how objects
    ///   are used or displayed
    /// </summary>
    [NeonInclude(IncludeIf.NotEmpty)] Annotations: TAnnotations;
  public
    constructor Create; virtual;
    destructor Destroy; override;

    function DataFromStream(AStream: TStream): string;
  end;

  TToolContent = class(TBaseContent)
  public
    /// <summary>
    ///   Content type: can be text, image, audio, etc...
    /// </summary>
    [NeonProperty('type')] &Type: string;
  end;

  /// <summary>
  ///   Text provided to or from an LLM.
  /// </summary>
  TTextContent = class(TToolContent)
  public

    /// <summary>
    ///   The text content of the message.
    /// </summary>
    Text: string;
  public
    constructor Create; override;
    constructor CreateWithText(const AText: string);
  end;

  /// <summary>
  ///   An image provided to or from an LLM.
  /// </summary>
  TImageContent = class(TToolContent)
  public

    /// <summary>
    ///   The base64-encoded image data.
    /// </summary>
    /// <value>
    ///   Format: byte
    /// </value>
    Data: string;

    /// <summary>
    ///   The MIME type of the image. Different providers may support different image types.
    /// </summary>
    MimeType: string;

    constructor Create; override;
  end;

  /// <summary>
  ///   Audio provided to or from an LLM.
  /// </summary>
  TAudioContent = class(TToolContent)
  public

    /// <summary>
    ///   The base64-encoded audio data.
    /// </summary>
    /// <value>
    ///   Format: byte
    /// </value>
    Data: string;

    /// <summary>
    ///   The MIME type of the audio. Different providers may support different audio types.
    /// </summary>
    MimeType: string;

  public
    constructor Create; override;
  end;

  /// <summary>
  ///   A resource that the server is capable of reading, included in a prompt or tool call result.
  /// </summary>
  /// <remarks>
  ///   Note: resource links returned by tools are not guaranteed to appear in the results of
  ///   `resources/list` requests.
  /// </remarks>
  TResourceLink = class(TToolContent)
  public

    /// <summary>
    ///   The URI of this resource.
    /// </summary>
    /// <value>
    ///   Format: uri
    /// </value>
    Uri: string;

    /// <summary>
    ///   Intended for programmatic or logical use, but used as a display name in past specs or
    ///   fallback (if title isn't present).
    /// </summary>
    Name: string;

    /// <summary>
    ///   The size of the raw resource content, in bytes (i.e., before base64 encoding or any
    ///   tokenization), if known.
    /// </summary>
    /// <remarks>
    ///   This can be used by Hosts to display file sizes and estimate context window usage.
    /// </remarks>
    [NeonInclude(IncludeIf.NotDefault)] Size: Integer;

    /// <summary>
    ///   A description of what this resource represents. This can be used by clients to improve the
    ///   LLM's understanding of available resources. It can be thought of like a "hint" to the
    ///   model.
    /// </summary>
    [NeonInclude(IncludeIf.NotEmpty)] Description: string;

    /// <summary>
    ///   Intended for UI and end-user contexts, optimized to be human-readable and easily
    ///   understood, even by those unfamiliar with domain-specific terminology.
    /// </summary>
    [NeonInclude(IncludeIf.NotEmpty)] Title: string;

    /// <summary>
    ///   The MIME type of this resource, if known.
    /// </summary>
    [NeonInclude(IncludeIf.NotEmpty)] MimeType: string;

    /// <summary>
    ///   Optional set of sized icons that the client can display in a user
    ///   interface.
    /// </summary>
    [NeonInclude(IncludeIf.NotEmpty)] Icons: TMCPIconList;

    constructor Create; override;
  end;

  /// <summary>
  ///   The contents of a specific resource or sub-resource (TextResourceContents, BlobResourceContents)
  /// </summary>
  TResourceContents = class(TMetaClass)
  public

    /// <summary>
    /// The URI of this resource.
    /// </summary>
    Uri: string;

    /// <summary>
    /// The MIME type of this resource, if known.
    /// </summary>
    MimeType: NullString;
  end;

  /// <summary>
  /// Represents a text-based resource.
  /// </summary>
  TTextResourceContents = class(TResourceContents)
  public

    /// <summary>
    ///   The text of the item.
    /// </summary>
    /// <remarks>
    ///   This must only be set if the item can actually be represented as text (not binary data).
    /// </remarks>
    Text: string;
  end;

  /// <summary>
  /// Represents a binary-based resource.
  /// </summary>
  TBlobResourceContents = class(TResourceContents)
  public

    /// <summary>
    ///   A base64-encoded string representing the binary data of the item.
    /// </summary>
    /// <value>
    ///   Format: byte
    /// </value>
    Blob: string;
  end;

  /// <summary>
  ///   List of Resource Contents. Used in ReadResourceResult
  /// </summary>
  TResourceContentsList = class(TObjectList<TResourceContents>)
    function AddText(const AUri, AMime, AText: string): TResourceContentsList;
    function AddBlob(const AUri, AMime, ABase64: string): TResourceContentsList;
  end;

  /// <summary>
  ///   The contents of a resource, embedded into a prompt or tool call result. It is up to the
  ///   client how best to render embedded resources for the benefit of the LLM and/or the user.
  /// </summary>
  /// <remarks>
  ///   Defaults to TBlobResourceContents
  /// </remarks>
  TEmbeddedResourceBlob = class(TToolContent)
  public

    /// <summary>
    ///   The embedded (blob) resource
    /// </summary>
    Resource: TBlobResourceContents;
  public
    constructor Create; override;
    destructor Destroy; override;
  end;

  /// <summary>
  ///   The contents of a resource, embedded into a prompt or tool call result. It is up to the
  ///   client how best to render embedded resources for the benefit of the LLM and/or the user.
  /// </summary>
  /// <remarks>
  ///   Defaults to TTextResourceContents
  /// </remarks>
  TEmbeddedResourceText = class(TToolContent)
  public

    /// <summary>
    ///   The embedded (blob) resource
    /// </summary>
    Resource: TTextResourceContents;
  public
    constructor Create; override;
    destructor Destroy; override;
  end;

  /// <summary>
  ///   List of Contents. Used in CallToolResult
  /// </summary>
  TContentList = class(TObjectList<TToolContent>)
    function AddText(const AText: string): TContentList;

    function AddImage(const AMime, ABase64: string): TContentList; overload;
    function AddImage(const AMime: string; AImage: TStream): TContentList; overload;

    function AddAudio(const AMime, ABase64: string): TContentList; overload;
    function AddAudio(const AMime: string; AAudio: TStream): TContentList; overload;

    function AddLink(const AMime, AUri, ADescription: string): TContentList;

    function AddBlob(const AMime, ABase64: string): TContentList; overload;
    function AddBlob(const AMime: string; ABlob: TStream): TContentList; overload;
  end;

  TToolContentClass = class of TToolContent;

  /// <summary>
  ///   Builds the concrete TToolContent an item of a content list describes,
  ///   so that Neon reads "text", "data" or "resource" into a class that has
  ///   them. Neon has no type discriminator of its own: without this it
  ///   builds the declared TToolContent and drops every member but "type".
  /// </summary>
  /// <remarks>
  ///   Named by [NeonItemFactory] on the list member (TCallToolResult.Content),
  ///   not on the item class: Neon takes the item factory from the member.
  /// </remarks>
  TToolContentFactory = class(TCustomFactory)
  public
    /// <summary>
    ///   The class a content object's "type" (and, for an embedded resource,
    ///   the presence of "resource.blob") asks for.
    /// </summary>
    /// <returns>
    ///   nil for a type this library does not know.
    /// </returns>
    class function ClassFor(AValue: TJSONValue): TToolContentClass; static;

    /// <summary>
    ///   The ClassFor instance; a plain TToolContent for an unknown type, so
    ///   the read keeps what it can instead of failing the whole result.
    /// </summary>
    function Build(const AType: TRttiType; AValue: TJSONValue): TObject; override;
  end;

  /// <summary>
  ///   Builds TBlobResourceContents for an item carrying "blob", and
  ///   TTextResourceContents otherwise. Named by [NeonItemFactory] on
  ///   TReadResourceResult.Contents.
  /// </summary>
  TResourceContentsFactory = class(TCustomFactory)
  public
    /// <summary>
    ///   Whether a resource contents object is the blob shape.
    /// </summary>
    class function IsBlob(AValue: TJSONValue): Boolean; static;

    function Build(const AType: TRttiType; AValue: TJSONValue): TObject; override;
  end;

  TMimeList = (Standard, Complete);
  TMimeEncoding = (Plain, Base64);
  TMCPMimeTypes = class
  private type
    TMimeInfo = record
      Ext: string;
      Mime: string;
      Encoding: TMimeEncoding;
    end;
  private
    FList: TList<TMimeInfo>;
    function ExtExists(const AExtension, AList: string): Boolean;
  public
    constructor Create(AList: TMimeList = TMimeList.Standard);
    destructor Destroy; override;

    procedure SetStandard;
    procedure SetComplete;

    procedure AddMime(AEncoding: TMimeEncoding; const AMime: string; const AExt: string = '');
    function MediaByExtension(const AExtension: string): string;
    function EncodingByMedia(const AMime: string): Nullable<TMimeEncoding>;
    function DataUri(const AFileName: string): string; overload;
    function DataUri(const AFileName, AMimeType: string): string; overload;

    function Count: NativeInt;
  end;


function MCPNeonConfig: INeonConfiguration;

/// <summary>
///   The RFC 5424 §6.2.1 numeric severity of ALevel: 0 for emergency up to 7
///   for debug, so a *lower* number is a graver message.
/// </summary>
/// <remarks>
///   Deliberately not Ord(ALevel): TMCPLogLevel is declared in the alphabetical
///   order of its wire names, which is not the order of severity.
/// </remarks>
function MCPLogSeverity(ALevel: TMCPLogLevel): Integer;

/// <summary>
///   Whether a message of AMessageLevel may be emitted for a request that asked
///   for AMinimumLevel: it must be at least as grave as the minimum.
/// </summary>
function MCPLogLevelEmits(AMinimumLevel, AMessageLevel: TMCPLogLevel): Boolean;

/// <summary>
///   The level AName spells on the wire, or False when it names none. The
///   comparison is case-insensitive, which is laxer than the wire format: the
///   names are lower case there, and this only ever reads back what the server
///   itself wrote.
/// </summary>
function MCPLogLevelFromName(const AName: string; out ALevel: TMCPLogLevel): Boolean;

/// <summary>
///   True when AValue is a JSON string, and only a string. Up to Delphi 12 the
///   RTL declares TJSONNumber as a descendant of TJSONString, so a bare
///   "is TJSONString" also admits numbers there; Delphi 13 made the two
///   siblings. Use this wherever a number must not pass for a string, and test
///   TJSONNumber first wherever both are handled.
/// </summary>
function IsJSONString(AValue: TJSONValue): Boolean;


implementation

uses
  system.IOUtils,
  System.NetEncoding,
  System.DateUtils;


function MCPNeonConfig: INeonConfiguration;
begin
  Result := TNeonConfiguration.Camel
    .SetMembers([TNeonMembers.Fields]);

  Result.GetSerializers.RegisterSerializer(TJSONValueSerializer);
end;

function IsJSONString(AValue: TJSONValue): Boolean;
begin
  Result := (AValue is TJSONString) and not (AValue is TJSONNumber);
end;

function MCPLogSeverity(ALevel: TMCPLogLevel): Integer;
begin
  case ALevel of
    TMCPLogLevel.Emergency: Result := 0;
    TMCPLogLevel.Alert:     Result := 1;
    TMCPLogLevel.Critical:  Result := 2;
    TMCPLogLevel.Error:     Result := 3;
    TMCPLogLevel.Warning:   Result := 4;
    TMCPLogLevel.Notice:    Result := 5;
    TMCPLogLevel.Info:      Result := 6;
  else
    // Debug, the chattiest, and the safe answer for a level this function has
    // not been taught: a message is dropped rather than sent unasked
    Result := 7;
  end;
end;

function MCPLogLevelEmits(AMinimumLevel, AMessageLevel: TMCPLogLevel): Boolean;
begin
  // "The minimum log level the server should emit." Syslog counts severity
  // downwards, so a request that asked for warning wants warning and
  // everything graver, and nothing chattier.
  Result := MCPLogSeverity(AMessageLevel) <= MCPLogSeverity(AMinimumLevel);
end;

function MCPLogLevelFromName(const AName: string; out ALevel: TMCPLogLevel): Boolean;
const
  // In the declaration order of TMCPLogLevel, which is the order its
  // NeonEnumNames gives - the same list, in one place each
  LNames: array[TMCPLogLevel] of string = (
    'alert', 'critical', 'debug', 'emergency', 'error', 'info', 'notice', 'warning');
var
  LCandidate: TMCPLogLevel;
begin
  for LCandidate := Low(TMCPLogLevel) to High(TMCPLogLevel) do
    if SameText(LNames[LCandidate], AName) then
    begin
      ALevel := LCandidate;
      Exit(True);
    end;

  ALevel := TMCPLogLevel.Debug;
  Result := False;
end;


{ TClientCapabilities }

constructor TClientCapabilities.Create;
begin
  Elicitation := TMCPElicitation.Create;
  &Experimental := TJSONObject.Create;
  Sampling := TMCPSampling.Create;
  Extensions := TJSONObject.Create;
end;

destructor TClientCapabilities.Destroy;
begin
  Extensions.Free;
  Sampling.Free;
  &Experimental.Free;
  Elicitation.Free;
  inherited;
end;

procedure TClientCapabilities.EnableRoots;
var
  LRoots: TRootsCapability;
begin
  Roots := LRoots;
end;

{ TServerCapabilities }

constructor TServerCapabilities.Create;
begin
  &Experimental := TJSONObject.Create;
  Extensions := TJSONObject.Create;
end;

procedure TServerCapabilities.EnableCompletions;
begin
  if not Assigned(Completions) then
    Completions := TJSONObject.Create;
end;

procedure TServerCapabilities.EnableLogging;
begin
  if not Assigned(Logging) then
    Logging := TJSONObject.Create;
end;

procedure TServerCapabilities.AddExtension(const AName: string; const ASettings: TJSONObject);
begin
  // Assign leaves the map nil when the source had none
  if not Assigned(Extensions) then
    Extensions := TJSONObject.Create;

  // AddPair alone would create a duplicate key, and RemovePair hands the old
  // pair back rather than freeing it
  Extensions.RemovePair(AName).Free;
  Extensions.AddPair(AName, ASettings);
end;

procedure TServerCapabilities.Assign(ASource: TServerCapabilities);

  procedure CopyObject(var ADest: TJSONObject; ASourceObj: TJSONObject);
  begin
    FreeAndNil(ADest);
    if Assigned(ASourceObj) then
      ADest := ASourceObj.Clone as TJSONObject;
  end;

begin
  if not Assigned(ASource) then
    Exit;

  Prompts := ASource.Prompts;
  Resources := ASource.Resources;
  Tools := ASource.Tools;

  CopyObject(Completions, ASource.Completions);
  CopyObject(&Experimental, ASource.&Experimental);
  CopyObject(Extensions, ASource.Extensions);
  CopyObject(Logging, ASource.Logging);
end;

destructor TServerCapabilities.Destroy;
begin
  Logging.Free;
  &Experimental.Free;
  Extensions.Free;
  Completions.Free;
  inherited;
end;

{ TAnyMapOwned }

destructor TAnyMapOwned.Destroy;
var
  LPair: TPair<string, TValue>;
begin
  for LPair in Self do
  begin
    if LPair.Value.IsObject then
      LPair.Value.AsObject.Free;
  end;

  inherited;
end;

{ TBaseContent }

constructor TBaseContent.Create;
begin
  inherited;
  Annotations := TAnnotations.Create;
end;

function TBaseContent.DataFromStream(AStream: TStream): string;
var
  LBase64 :TBase64Encoding;
  LData :TStringStream;
begin
  Result := '';
  // No line breaks: the parameterless constructor is the MIME variant, which wraps at 76 characters
  LBase64 := TBase64Encoding.Create(0);
  LData := TStringStream.Create;
  try
    LBase64.Encode(AStream, LData);
    Result := LData.DataString;
  finally
    LBase64.Free;
    LData.Free;
  end;

end;

destructor TBaseContent.Destroy;
begin
  Annotations.Free;
  inherited;
end;

{ TEmbeddedResourceBlob }

constructor TEmbeddedResourceBlob.Create;
begin
  inherited Create;
  &Type := 'resource';
  Resource := TBlobResourceContents.Create;
end;

destructor TEmbeddedResourceBlob.Destroy;
begin
  Resource.Free;
  inherited;
end;

{ TMCPScopeList }

class function TMCPScopeList.Parse(const AScopes: string): TArray<string>;
var
  LScope: string;
begin
  Result := [];
  for LScope in AScopes.Split(Separators, TStringSplitOptions.ExcludeEmpty) do
    if not LScope.Trim.IsEmpty then
      Result := Merge(Result, [LScope.Trim]);
end;

class function TMCPScopeList.Merge(const AScopes, AOther: TArray<string>): TArray<string>;
var
  LScope: string;
begin
  Result := Copy(AScopes);
  for LScope in AOther do
    if not Contains(Result, LScope) then
      Result := Result + [LScope];
end;

class function TMCPScopeList.Contains(const AScopes: TArray<string>; const AScope: string): Boolean;
var
  LScope: string;
begin
  for LScope in AScopes do
    if LScope = AScope then
      Exit(True);

  Result := False;
end;

{ TMCPAccessToken }

constructor TMCPAccessToken.Create;
begin
  inherited Create;
  FPayload := TJSONObject.Create;
end;

destructor TMCPAccessToken.Destroy;
begin
  FPayload.Free;
  inherited;
end;

procedure TMCPAccessToken.FromString(const AJsonString: string);
begin
  var LPayload := TJSONObject.ParseJSONValue(AJsonString, True, True);
  try
    var LTempPayload := FPayload;
    FPayload := LPayload as TJSONObject;
    LPayload := LTempPayload;
  finally
    LPayload.Free;
  end;
end;

procedure TMCPAccessToken.Assign(ASource: TMCPAccessToken);
begin
  if not Assigned(ASource) or (ASource = Self) then
    Exit;

  // The same swap FromString does: the new payload is built before the old one is
  // let go, so a failure leaves the token holding what it held.
  var LPayload := ASource.Payload.Clone as TJSONObject;
  try
    var LTempPayload := FPayload;
    FPayload := LPayload;
    LPayload := LTempPayload;
  finally
    LPayload.Free;
  end;
  FAuthenticated := ASource.Authenticated;
end;

procedure TMCPAccessToken.SetClaim(const AName: string; AValue: TJSONValue);
begin
  FPayload.RemovePair(AName).Free;

  if Assigned(AValue) then
    FPayload.AddPair(AName, AValue);
end;

procedure TMCPAccessToken.SetStringClaim(const AName, AValue: string);
begin
  if AValue = '' then
    SetClaim(AName, nil)
  else
    SetClaim(AName, TJSONString.Create(AValue));
end;

function TMCPAccessToken.GetDateClaim(const AName: string): TDateTime;
var
  LSeconds: Int64;
begin
  LSeconds := FPayload.GetValue<Int64>(AName, 0);
  if LSeconds = 0 then
    Result := 0
  else
    Result := UnixToDateTime(LSeconds);
end;

procedure TMCPAccessToken.SetDateClaim(const AName: string; const AValue: TDateTime);
begin
  if AValue = 0 then
    SetClaim(AName, nil)
  else
    SetClaim(AName, TJSONNumber.Create(DateTimeToUnix(AValue)));
end;

function TMCPAccessToken.GetEMail: string;
begin
  Result := FPayload.GetValue<string>(ClaimEMail, '');
end;

function TMCPAccessToken.GetName: string;
begin
  Result := FPayload.GetValue<string>(ClaimName, '');
end;

function TMCPAccessToken.GetSubject: string;
begin
  Result := FPayload.GetValue<string>(ClaimSubject, '');
end;

function TMCPAccessToken.GetScope: string;
var
  LValue: TJSONValue;
  LItem: TJSONValue;
  LScopes: TArray<string>;
begin
  Result := FPayload.GetValue<string>(ClaimScope, '');
  if Result <> '' then
    Exit;

  // "scope" is what RFC 8693 and RFC 9068 name, and what most authorization servers
  // mint. Microsoft Entra ID uses "scp" instead - a space delimited string in a v2.0
  // token, an array in a v1.0 one - so a server reading only the first name refuses
  // its tokens for want of a scope the token is carrying. The value is not owned here.
  LValue := FPayload.FindValue(ClaimEntraScope);
  if not Assigned(LValue) then
    Exit;

  if LValue is TJSONArray then
  begin
    LScopes := [];
    for LItem in TJSONArray(LValue) do
      LScopes := LScopes + [LItem.Value];
    Result := string.Join(' ', LScopes);
  end
  else if IsJSONString(LValue) then
    Result := LValue.Value;
end;

function TMCPAccessToken.GetScopes: TArray<string>;
begin
  // RFC 6749 section 3.3: the scope is a list of space-delimited strings
  Result := GetScope.Split([' '], TStringSplitOptions.ExcludeEmpty);
end;

function TMCPAccessToken.HasScope(const AScope: string): Boolean;
begin
  Result := TMCPScopeList.Contains(GetScopes, AScope);
end;

function TMCPAccessToken.HasScopes(const AScopes: TArray<string>): Boolean;
begin
  Result := Length(MissingScopes(AScopes)) = 0;
end;

function TMCPAccessToken.MissingScopes(const AScopes: TArray<string>): TArray<string>;
var
  LGranted: TArray<string>;
  LScope: string;
begin
  Result := [];
  if Length(AScopes) = 0 then
    Exit;

  LGranted := GetScopes;
  for LScope in AScopes do
    if not TMCPScopeList.Contains(LGranted, LScope) then
      Result := Result + [LScope];
end;

function TMCPAccessToken.GetEmailVerified: Boolean;
begin
  Result := FPayload.GetValue<Boolean>(ClaimEmailVerified, False);
end;

function TMCPAccessToken.GetPreferredUsername: string;
begin
  Result := FPayload.GetValue<string>(ClaimPreferredUsername, '');
end;

function TMCPAccessToken.GetGivenName: string;
begin
  Result := FPayload.GetValue<string>(ClaimGivenName, '');
end;

function TMCPAccessToken.GetFamilyName: string;
begin
  Result := FPayload.GetValue<string>(ClaimFamilyName, '');
end;

function TMCPAccessToken.GetIssuer: string;
begin
  Result := FPayload.GetValue<string>(ClaimIssuer, '');
end;

function TMCPAccessToken.GetAudience: TArray<string>;
var
  LArray: TJSONArray;
  LValue: string;
begin
  // "aud" is either a single string or a JSON array of strings per the JWT spec
  if FPayload.TryGetValue<TJSONArray>(ClaimAudience, LArray) then
  begin
    SetLength(Result, LArray.Count);
    for var I := 0 to LArray.Count - 1 do
      Result[I] := LArray.Items[I].Value;
  end
  else
  begin
    LValue := FPayload.GetValue<string>(ClaimAudience, '');
    if LValue <> '' then
      Result := [LValue]
    else
      Result := [];
  end;
end;

function TMCPAccessToken.GetClientId: string;
begin
  Result := FPayload.GetValue<string>(ClaimClientId, '');
  if Result = '' then
    // Some IdPs (e.g. Keycloak, Auth0) put the client id in "azp" (authorized party) instead
    Result := FPayload.GetValue<string>(ClaimAuthorizedParty, '');
end;

function TMCPAccessToken.GetExpiration: TDateTime;
begin
  Result := GetDateClaim(ClaimExpiration);
end;

function TMCPAccessToken.GetIssuedAt: TDateTime;
begin
  Result := GetDateClaim(ClaimIssuedAt);
end;

function TMCPAccessToken.GetNotBefore: TDateTime;
begin
  Result := GetDateClaim(ClaimNotBefore);
end;

procedure TMCPAccessToken.SetSubject(const AValue: string);
begin
  SetStringClaim(ClaimSubject, AValue);
end;

procedure TMCPAccessToken.SetName(const AValue: string);
begin
  SetStringClaim(ClaimName, AValue);
end;

procedure TMCPAccessToken.SetEMail(const AValue: string);
begin
  SetStringClaim(ClaimEMail, AValue);
end;

procedure TMCPAccessToken.SetScope(const AValue: string);
begin
  // The getter falls back to "scp": a stale one must not resurface once "scope"
  // is cleared or replaced.
  SetClaim(ClaimEntraScope, nil);
  SetStringClaim(ClaimScope, AValue);
end;

procedure TMCPAccessToken.SetEmailVerified(const AValue: Boolean);
begin
  SetClaim(ClaimEmailVerified, TJSONBool.Create(AValue));
end;

procedure TMCPAccessToken.SetPreferredUsername(const AValue: string);
begin
  SetStringClaim(ClaimPreferredUsername, AValue);
end;

procedure TMCPAccessToken.SetGivenName(const AValue: string);
begin
  SetStringClaim(ClaimGivenName, AValue);
end;

procedure TMCPAccessToken.SetFamilyName(const AValue: string);
begin
  SetStringClaim(ClaimFamilyName, AValue);
end;

procedure TMCPAccessToken.SetIssuer(const AValue: string);
begin
  SetStringClaim(ClaimIssuer, AValue);
end;

procedure TMCPAccessToken.SetAudience(const AValue: TArray<string>);
var
  LArray: TJSONArray;
  LItem: string;
begin
  if Length(AValue) = 0 then
  begin
    SetClaim(ClaimAudience, nil);
    Exit;
  end;

  LArray := TJSONArray.Create;
  for LItem in AValue do
    LArray.Add(LItem);

  SetClaim(ClaimAudience, LArray);
end;

procedure TMCPAccessToken.SetClientId(const AValue: string);
begin
  // The getter falls back to "azp": a stale one must not resurface once
  // "client_id" is cleared or replaced.
  SetClaim(ClaimAuthorizedParty, nil);
  SetStringClaim(ClaimClientId, AValue);
end;

procedure TMCPAccessToken.SetExpiration(const AValue: TDateTime);
begin
  SetDateClaim(ClaimExpiration, AValue);
end;

procedure TMCPAccessToken.SetIssuedAt(const AValue: TDateTime);
begin
  SetDateClaim(ClaimIssuedAt, AValue);
end;

procedure TMCPAccessToken.SetNotBefore(const AValue: TDateTime);
begin
  SetDateClaim(ClaimNotBefore, AValue);
end;

function TMCPAccessToken.ToString: string;
begin
  Result := FPayload.ToJSON;
end;

{ TMetaClass }

constructor TMetaClass.Create;
begin
  Tags := TAttributeTags.Create();
  Meta := TJSONObject.Create;
end;

destructor TMetaClass.Destroy;
begin
  Meta.Free;
  Tags.Free;
  inherited;
end;

constructor TTextContent.Create;
begin
  inherited Create;
  &Type := MCP_CONTENT_TEXT;
end;

{ TImageContent }

constructor TImageContent.Create;
begin
  inherited Create;
  &Type := MCP_CONTENT_IMAGE;
end;

{ TAudioContent }

constructor TAudioContent.Create;
begin
  inherited Create;
  &Type := MCP_CONTENT_AUDIO;
end;

{ TResourceLink }

constructor TResourceLink.Create;
begin
  inherited Create;
  &Type := 'resource_link';
end;

{ TEmbeddedResourceText }

constructor TEmbeddedResourceText.Create;
begin
  inherited Create;
  &Type := 'resource';
  Resource := TTextResourceContents.Create;
end;

destructor TEmbeddedResourceText.Destroy;
begin
  Resource.Free;
  inherited;
end;

{ TMCPIcon }

procedure TMCPIcon.FromFile(const AIcon: string);
begin

  var mm := TMCPMimeTypes.Create;
  try
    var ext := TPath.GetExtension(AIcon);
    MimeType := mm.MediaByExtension(ext);
    if MimeType.Value.IsEmpty then
      raise EMCPException.CreateFmt(SMCPMediaTypeNotFoundForExt, [ext]);

    Src := mm.DataUri(AIcon, MimeType);
    if MimeType = 'image/png' then
      Sizes := Sizes + [GetPNGSizeString(AIcon)];

  finally
    mm.Free;
  end;

end;

procedure TMCPIcon.GetPNGSize(const AFileName: string; var AWidth, AHeight: Word);
type
  TPNGSig = array[0..7] of Byte;
const
  VALID_SIG: TPNGSig = (137, 80, 78, 71, 13, 10, 26, 10);
var
  LSig: TPNGSig;
  LStream: tFileStream;
  LIndex: integer;
begin
  FillChar(LSig, SizeOf(LSig), #0);
  LStream := TFileStream.Create(AFileName, fmOpenRead);
  try
    LStream.Read(LSig[0], SizeOf(LSig));

    for LIndex := Low(LSig) to High(LSig) do
      if LSig[LIndex] <> VALID_SIG[LIndex] then
        Exit;

      LStream.Seek(18, 0);
      AWidth := ReadMWord(LStream);
      LStream.Seek(22, 0);
      AHeight := ReadMWord(LStream);
  finally
    LStream.Free;
  end;
end;

function TMCPIcon.GetPNGSizeString(const AFileName: string): string;
begin
  var width, height: Word;
  GetPNGSize(AFileName, width, height);

  Result := width.ToString + 'x' + height.ToString;
end;

function TMCPIcon.ReadMWord(AStream: TFileStream): Word;

type
  TMotorolaWord = record
  case Byte of
    0: (Value: word);
    1: (Byte1, Byte2: byte);
  end;

var
  LWord: TMotorolaWord;
begin
  // It would probably be better to just read these two bytes in normally and
  // then do a small ASM routine to swap them. But we aren't talking about
  // reading entire files, so I doubt the performance gain would be worth the trouble.
  AStream.Read(LWord.Byte2, SizeOf(Byte));
  AStream.Read(LWord.Byte1, SizeOf(Byte));
  Result := LWord.Value;
end;

{ TMCPMimeTypes }

procedure TMCPMimeTypes.SetComplete;
begin
  AddMime(TMimeEncoding.Plain, 'text/calendar', '.ics,.ifb');
  AddMime(TMimeEncoding.Plain, 'text/css', '.css');
  AddMime(TMimeEncoding.Plain, 'text/csv', '.csv');
  AddMime(TMimeEncoding.Plain, 'text/html', '.htm,.html');
  AddMime(TMimeEncoding.Plain, 'text/javascript', '.js');
  AddMime(TMimeEncoding.Plain, 'text/markdown', '.md,.markdown,.mdown,.markdn');
  AddMime(TMimeEncoding.Plain, 'text/mathml', '.mathml,.mml');
  AddMime(TMimeEncoding.Plain, 'text/plain', '.txt,.text,.ini,.conf,.def,.diff,.list,.log');
  AddMime(TMimeEncoding.Plain, 'text/prs.lines.tag', '.dsc');
  AddMime(TMimeEncoding.Plain, 'text/richtext', '.rtx');
  AddMime(TMimeEncoding.Plain, 'text/sgml', '.sgm,.sgml');
  AddMime(TMimeEncoding.Plain, 'text/tab-separated-values', '.tsv');
  AddMime(TMimeEncoding.Plain, 'text/troff', '.man,.me,.ms,.roff,.t,.tr');
  AddMime(TMimeEncoding.Plain, 'text/uri-list', '.uri,.uris,.urls');
  AddMime(TMimeEncoding.Plain, 'text/vnd.curl', '.curl');
  AddMime(TMimeEncoding.Plain, 'text/vnd.graphviz', '.gv');
  AddMime(TMimeEncoding.Plain, 'text/vnd.wap.wml', '.wml');
  AddMime(TMimeEncoding.Plain, 'text/x-asm', '.asm,.s');
  AddMime(TMimeEncoding.Plain, 'text/x-c', '.c,.cc,.cpp,.cxx,.dic,.h,.hh');
  AddMime(TMimeEncoding.Plain, 'text/x-fortran', '.f,.f77,.f90,.for');
  AddMime(TMimeEncoding.Plain, 'text/x-java-source', '.java');
  AddMime(TMimeEncoding.Plain, 'text/x-pascal', '.p,.pas,.pp,.inc');
  AddMime(TMimeEncoding.Plain, 'text/x-python', '.py,.pyc,.pyo,.pyd,.whl');
  AddMime(TMimeEncoding.Plain, 'text/x-setext', '.etx');
  AddMime(TMimeEncoding.Plain, 'text/x-uuencode', '.uu');
  AddMime(TMimeEncoding.Plain, 'text/x-vcalendar', '.vcs');
  AddMime(TMimeEncoding.Plain, 'text/x-vcard', '.vcf');

  AddMime(TMimeEncoding.Plain, 'application/json', '.json');
  AddMime(TMimeEncoding.Plain, 'application/xml', '.xml');
  AddMime(TMimeEncoding.Plain, 'application/yaml', '.yaml,.yml');
  AddMime(TMimeEncoding.Plain, 'application/toml', '.toml');
  AddMime(TMimeEncoding.Plain, 'application/rss+xml', '.rss');
  AddMime(TMimeEncoding.Plain, 'application/x-shellscript', '.sh');
  AddMime(TMimeEncoding.Plain, 'application/xml', '.xml,.xpdl,.xsl');
  AddMime(TMimeEncoding.Plain, 'application/xml-dtd', '.dtd');
  AddMime(TMimeEncoding.Plain, 'application/xop+xml', '.xop');
  AddMime(TMimeEncoding.Plain, 'application/xslt+xml', '.xslt');
  AddMime(TMimeEncoding.Plain, 'application/xspf+xml', '.xspf');

  AddMime(TMimeEncoding.Base64, 'application/pdf', '.pdf');
  AddMime(TMimeEncoding.Base64, 'application/octet-stream', '.dat,.a,.bin,.bpk,.deploy,.dist,.dmg,.dms,.dump,.lha,.lrf,.lzh,.o,.obj,.pkg,.so');
  AddMime(TMimeEncoding.Base64, 'application/pgp-encrypted', '.pgp');
  AddMime(TMimeEncoding.Base64, 'application/pgp-signature', '.asc,.sig');
  AddMime(TMimeEncoding.Base64, 'application/pkcs10', '.p10');
  AddMime(TMimeEncoding.Base64, 'application/pkcs7-mime', '.p7c,.p7m');
  AddMime(TMimeEncoding.Base64, 'application/pkcs7-signature', '.p7s');
  AddMime(TMimeEncoding.Base64, 'application/postscript', '.ai,.eps,.ps');
  AddMime(TMimeEncoding.Base64, 'application/rtf', '.rtf');
  AddMime(TMimeEncoding.Base64, 'application/vnd.amazon.ebook', '.azw');
  AddMime(TMimeEncoding.Base64, 'application/vnd.android.package-archive', '.apk');
  AddMime(TMimeEncoding.Base64, 'application/vnd.lotus-1-2-3', '.123');
  AddMime(TMimeEncoding.Base64, 'application/vnd.ms-excel', '.xla,.xlb,.xlc,.xlm,.xls,.xlt,.xlw');
  AddMime(TMimeEncoding.Base64, 'application/vnd.ms-excel.addin.macroenabled.12', '.xlam');
  AddMime(TMimeEncoding.Base64, 'application/vnd.ms-excel.sheet.binary.macroenabled.12', '.xlsb');
  AddMime(TMimeEncoding.Base64, 'application/vnd.ms-excel.sheet.macroenabled.12', '.xlsm');
  AddMime(TMimeEncoding.Base64, 'application/vnd.ms-excel.template.macroenabled.12', '.xltm');
  AddMime(TMimeEncoding.Base64, 'application/vnd.ms-htmlhelp', '.chm');
  AddMime(TMimeEncoding.Base64, 'application/vnd.ms-powerpoint', '.pot,.ppa,.pps,.ppt,.pwz');
  AddMime(TMimeEncoding.Base64, 'application/vnd.ms-powerpoint.addin.macroenabled.12', '.ppam');
  AddMime(TMimeEncoding.Base64, 'application/vnd.ms-project', '.mpp,.mpt');
  AddMime(TMimeEncoding.Base64, 'application/vnd.oasis.opendocument.chart', '.odc');
  AddMime(TMimeEncoding.Base64, 'application/vnd.oasis.opendocument.chart-template', '.otc');
  AddMime(TMimeEncoding.Base64, 'application/vnd.oasis.opendocument.database', '.odb');
  AddMime(TMimeEncoding.Base64, 'application/vnd.oasis.opendocument.formula', '.odf');
  AddMime(TMimeEncoding.Base64, 'application/vnd.oasis.opendocument.formula-template', '.odft');
  AddMime(TMimeEncoding.Base64, 'application/vnd.oasis.opendocument.graphics', '.odg');
  AddMime(TMimeEncoding.Base64, 'application/vnd.oasis.opendocument.graphics-template', '.otg');
  AddMime(TMimeEncoding.Base64, 'application/vnd.oasis.opendocument.image', '.odi');
  AddMime(TMimeEncoding.Base64, 'application/vnd.oasis.opendocument.image-template', '.oti');
  AddMime(TMimeEncoding.Base64, 'application/vnd.oasis.opendocument.presentation', '.odp');
  AddMime(TMimeEncoding.Base64, 'application/vnd.oasis.opendocument.presentation-template', '.otp');
  AddMime(TMimeEncoding.Base64, 'application/vnd.oasis.opendocument.spreadsheet', '.ods');
  AddMime(TMimeEncoding.Base64, 'application/vnd.oasis.opendocument.spreadsheet-template', '.ots');
  AddMime(TMimeEncoding.Base64, 'application/vnd.oasis.opendocument.text', '.odt');
  AddMime(TMimeEncoding.Base64, 'application/vnd.oasis.opendocument.text-master', '.otm');
  AddMime(TMimeEncoding.Base64, 'application/vnd.oasis.opendocument.text-template', '.ott');
  AddMime(TMimeEncoding.Base64, 'application/vnd.oasis.opendocument.text-web', '.oth');
  AddMime(TMimeEncoding.Base64, 'application/vnd.openxmlformats-officedocument.presentationml.presentation', '.pptx');
  AddMime(TMimeEncoding.Base64, 'application/vnd.openxmlformats-officedocument.presentationml.slide', '.sldx');
  AddMime(TMimeEncoding.Base64, 'application/vnd.openxmlformats-officedocument.presentationml.slideshow', '.ppsx');
  AddMime(TMimeEncoding.Base64, 'application/vnd.openxmlformats-officedocument.presentationml.template', '.potx');
  AddMime(TMimeEncoding.Base64, 'application/vnd.openxmlformats-officedocument.spreadsheetml.sheet', '.xlsx');
  AddMime(TMimeEncoding.Base64, 'application/vnd.openxmlformats-officedocument.spreadsheetml.template', '.xltx');
  AddMime(TMimeEncoding.Base64, 'application/vnd.openxmlformats-officedocument.wordprocessingml.document', '.docx');
  AddMime(TMimeEncoding.Base64, 'application/vnd.openxmlformats-officedocument.wordprocessingml.template', '.dotx');
  AddMime(TMimeEncoding.Base64, 'application/vnd.sqlite3', '.db,.sqlite,.sqlite3,.db-wal,.sqlite-wal,.db-shm,.sqlite-shm');
  AddMime(TMimeEncoding.Base64, 'application/wasm', '.wasm');
  AddMime(TMimeEncoding.Base64, 'application/x-7z-compressed', '.7z');
  AddMime(TMimeEncoding.Base64, 'application/x-ace-compressed', '.ace');
  AddMime(TMimeEncoding.Base64, 'application/x-bittorrent', '.torrent');
  AddMime(TMimeEncoding.Base64, 'application/x-bzip', '.bz');
  AddMime(TMimeEncoding.Base64, 'application/x-bzip2', '.boz,.bz2');
  AddMime(TMimeEncoding.Base64, 'application/x-debian-package', '.deb,.udeb');
  AddMime(TMimeEncoding.Base64, 'application/x-font-bdf', '.bdf');
  AddMime(TMimeEncoding.Base64, 'application/x-font-ghostscript', '.gsf');
  AddMime(TMimeEncoding.Base64, 'application/x-font-linux-psf', '.psf');
  AddMime(TMimeEncoding.Base64, 'application/x-font-otf', '.otf');
  AddMime(TMimeEncoding.Base64, 'application/x-font-pcf', '.pcf');
  AddMime(TMimeEncoding.Base64, 'application/x-font-snf', '.snf');
  AddMime(TMimeEncoding.Base64, 'application/x-font-ttf', '.ttc,.ttf');
  AddMime(TMimeEncoding.Base64, 'application/x-font-type1', '.afm,.pfa,.pfb,.pfm');
  AddMime(TMimeEncoding.Base64, 'application/x-latex', '.latex');
  AddMime(TMimeEncoding.Base64, 'application/x-msaccess', '.mdb');
  AddMime(TMimeEncoding.Base64, 'application/x-mspublisher', '.pub');
  AddMime(TMimeEncoding.Base64, 'application/x-pkcs12', '.p12,.pfx');
  AddMime(TMimeEncoding.Base64, 'application/x-pkcs7-certificates', '.p7b,.spc');
  AddMime(TMimeEncoding.Base64, 'application/x-pkcs7-certreqresp', '.p7r');
  AddMime(TMimeEncoding.Base64, 'application/x-rar-compressed', '.rar');
  AddMime(TMimeEncoding.Base64, 'application/x-rpm', '.rpm');
  AddMime(TMimeEncoding.Base64, 'application/zip', '.zip');

  AddMime(TMimeEncoding.Base64, 'audio/3gpp2', '.3g2');
  AddMime(TMimeEncoding.Base64, 'audio/aac', '.aac,.m4a');
  AddMime(TMimeEncoding.Base64, 'audio/aacp', '.aacp');
  AddMime(TMimeEncoding.Base64, 'audio/adpcm', '.adp');
  AddMime(TMimeEncoding.Base64, 'audio/aiff', '.aiff,.aif,.aff');
  AddMime(TMimeEncoding.Base64, 'audio/basic', '.au,.snd');
  AddMime(TMimeEncoding.Base64, 'audio/flac', '.flac');
  AddMime(TMimeEncoding.Base64, 'audio/midi', '.kar,.mid,.midi,.rmi');
  AddMime(TMimeEncoding.Base64, 'audio/mp4', '.mp4,.m4a,.m4b,.m4p,.m4r,.m4v,.mp4v,.3gp,.3g2,.3ga,.3gpa,.3gpp,.3gpp2,.3gp2');
  AddMime(TMimeEncoding.Base64, 'audio/mpeg', '.m2a,.m3a,.mp2,.mp2a,.mp3,.mpga');
  AddMime(TMimeEncoding.Base64, 'audio/ogg', '.oga,.ogg,.spx');
  AddMime(TMimeEncoding.Base64, 'audio/vnd.wav', '.wav');
  AddMime(TMimeEncoding.Base64, 'audio/webm', '.weba');
  AddMime(TMimeEncoding.Base64, 'audio/x-matroska', '.mka');
  AddMime(TMimeEncoding.Base64, 'audio/x-mpegurl', '.m3u');
  AddMime(TMimeEncoding.Base64, 'audio/x-ms-wax', '.wax');
  AddMime(TMimeEncoding.Base64, 'audio/x-ms-wma', '.wma');
  AddMime(TMimeEncoding.Base64, 'font/otf', '.otf');
  AddMime(TMimeEncoding.Base64, 'font/woff', '.woff');
  AddMime(TMimeEncoding.Base64, 'font/woff2', '.woff2');
  AddMime(TMimeEncoding.Base64, 'image/avif', '.avif');
  AddMime(TMimeEncoding.Base64, 'image/bmp', '.bmp');
  AddMime(TMimeEncoding.Base64, 'image/cgm', '.cgm');
  AddMime(TMimeEncoding.Base64, 'image/gif', '.gif');
  AddMime(TMimeEncoding.Base64, 'image/jpeg', '.jpe,.jpeg,.jpg,.pjpg,.jfif,.jfif-tbnl,.jif');
  AddMime(TMimeEncoding.Base64, 'image/png', '.png');
  AddMime(TMimeEncoding.Base64, 'image/svg+xml', '.svg,.svgz');
  AddMime(TMimeEncoding.Base64, 'image/tiff', '.tif,.tiff');
  AddMime(TMimeEncoding.Base64, 'image/vnd.adobe.photoshop', '.psd');
  AddMime(TMimeEncoding.Base64, 'image/vnd.djvu', '.djv,.djvu');
  AddMime(TMimeEncoding.Base64, 'image/vnd.dwg', '.dwg');
  AddMime(TMimeEncoding.Base64, 'image/vnd.dxf', '.dxf');
  AddMime(TMimeEncoding.Base64, 'image/vnd.wap.wbmp', '.wbmp');
  AddMime(TMimeEncoding.Base64, 'image/vnd.xiff', '.xif');
  AddMime(TMimeEncoding.Base64, 'image/webp', '.webp');
  AddMime(TMimeEncoding.Base64, 'image/x-icns', '.icns');
  AddMime(TMimeEncoding.Base64, 'image/x-icon', '.ico');
  AddMime(TMimeEncoding.Base64, 'image/x-pcx', '.pcx');
  AddMime(TMimeEncoding.Base64, 'image/x-pict', '.pct,.pic');

  AddMime(TMimeEncoding.Base64, 'video/3gpp', '.3gp');
  AddMime(TMimeEncoding.Base64, 'video/3gpp2', '.3g2');
  AddMime(TMimeEncoding.Base64, 'video/h261', '.h261');
  AddMime(TMimeEncoding.Base64, 'video/h263', '.h263');
  AddMime(TMimeEncoding.Base64, 'video/h264', '.h264');
  AddMime(TMimeEncoding.Base64, 'video/jpeg', '.jpgv');
  AddMime(TMimeEncoding.Base64, 'video/jpm', '.jpgm,.jpm');
  AddMime(TMimeEncoding.Base64, 'video/mj2', '.mj2,.mjp2');
  AddMime(TMimeEncoding.Base64, 'video/mp4', '.mp4,.mp4v,.mpg4');
  AddMime(TMimeEncoding.Base64, 'video/mpeg', '.m1v,.m2v,.mpa,.mpe,.mpeg,.mpg');
  AddMime(TMimeEncoding.Base64, 'video/ogg', '.ogv');
  AddMime(TMimeEncoding.Base64, 'video/quicktime', '.mov,.qt');
  AddMime(TMimeEncoding.Base64, 'video/webm', '.webm');
  AddMime(TMimeEncoding.Base64, 'video/x-f4v', '.f4v');
  AddMime(TMimeEncoding.Base64, 'video/x-fli', '.fli');
  AddMime(TMimeEncoding.Base64, 'video/x-flv', '.flv');
  AddMime(TMimeEncoding.Base64, 'video/x-m4v', '.m4v');
  AddMime(TMimeEncoding.Base64, 'video/x-matroska', '.mkv');
  AddMime(TMimeEncoding.Base64, 'video/x-ms-asf', '.asf,.asx');
  AddMime(TMimeEncoding.Base64, 'video/x-ms-wm', '.wm');
  AddMime(TMimeEncoding.Base64, 'video/x-ms-wmv', '.wmv');
  AddMime(TMimeEncoding.Base64, 'video/x-ms-wmx', '.wmx');
  AddMime(TMimeEncoding.Base64, 'video/x-ms-wvx', '.wvx');
  AddMime(TMimeEncoding.Base64, 'video/x-msvideo', '.avi');
  AddMime(TMimeEncoding.Base64, 'video/x-sgi-movie', '.movie');
end;

function TMCPMimeTypes.Count: NativeInt;
begin
  Result := FList.Count;
end;

constructor TMCPMimeTypes.Create(AList: TMimeList = TMimeList.Standard);
begin
  FList := TList<TMimeInfo>.Create;
  case AList of
    TMimeList.Standard: SetStandard;
    TMimeList.Complete: SetComplete;
  end;
end;

function TMCPMimeTypes.DataUri(const AFileName: string): string;
begin
  var ext := TPath.GetExtension(AFileName);
  var mime := MediaByExtension(ext);
  if mime.IsEmpty then
    raise EMCPException.CreateFmt(SMCPMediaTypeNotFoundForExt, [ext]);

  Result := DataUri(AFileName, mime);
end;

function TMCPMimeTypes.DataUri(const AFileName, AMimeType: string): string;
begin
  if not TFile.Exists(AFileName) then
    raise EMCPException.CreateFmt(SMCPDataUriFileNotFound, [AFileName]);

  var input := TFileStream.Create(AFileName, fmOpenRead);
  var output := TStringStream.Create;
  try
    TNetEncoding.Base64.Encode(input, output);
    Result := 'data:' + AMimeType + ';base64,' + output.DataString;
  finally
    input.Free;
    output.Free;
  end;

end;

destructor TMCPMimeTypes.Destroy;
begin
  FList.Free;
  inherited;
end;

procedure TMCPMimeTypes.AddMime(AEncoding: TMimeEncoding; const AMime, AExt: string);
var
  LInfo: TMimeInfo;
begin
  LInfo.Encoding := AEncoding;
  LInfo.Mime := AMime;
  LInfo.Ext := AExt;

  FList.Add(LInfo);
end;

function TMCPMimeTypes.EncodingByMedia(const AMime: string): Nullable<TMimeEncoding>;
begin
  var LMime := AMime;
  var LMimeParts := LMime.Split([';']);
  if Length(LMimeParts) > 1 then
    LMime := LMimeParts[0];
  Result := TMimeEncoding.Base64;
  for var m in FList do
  begin
    if LMime = m.Mime then
      Exit(m.Encoding);
  end;
end;

function TMCPMimeTypes.ExtExists(const AExtension, AList: string): Boolean;
begin
  Result := False;
  var lst := AList.Split([',']);
  for var ext in lst do
    if SameText(AExtension, ext) then
      Exit(True);
end;

procedure TMCPMimeTypes.SetStandard;
begin
  FList.Clear;
  AddMime(TMimeEncoding.Plain, 'text/css', '.css');
  AddMime(TMimeEncoding.Plain, 'text/csv', '.csv');
  AddMime(TMimeEncoding.Plain, 'text/html', '.htm,.html');
  AddMime(TMimeEncoding.Plain, 'text/javascript', '.js');
  AddMime(TMimeEncoding.Plain, 'text/markdown', '.md,.markdown,.mdown,.markdn');
  AddMime(TMimeEncoding.Plain, 'text/plain', '.txt,.text,.ini,.conf,.def,.diff,.list,.log');

  AddMime(TMimeEncoding.Plain, 'application/json', '.json');
  AddMime(TMimeEncoding.Plain, 'application/xml', '.xml');
  AddMime(TMimeEncoding.Plain, 'application/yaml', '.yaml,.yml');
  AddMime(TMimeEncoding.Plain, 'application/toml', '.toml');
  AddMime(TMimeEncoding.Plain, 'application/rss+xml', '.rss');
  AddMime(TMimeEncoding.Plain, 'application/xml', '.xml,.xsl');
  AddMime(TMimeEncoding.Plain, 'application/xslt+xml', '.xslt');

  AddMime(TMimeEncoding.Base64, 'application/octet-stream', '.dat,.a,.bin,.bpk,.dist,.dmg,.dms,.dump,.o,.obj,.pkg,.so');
  AddMime(TMimeEncoding.Base64, 'application/pdf', '.pdf');
  AddMime(TMimeEncoding.Base64, 'application/rtf', '.rtf');
  AddMime(TMimeEncoding.Base64, 'application/x-msaccess', '.mdb');
  AddMime(TMimeEncoding.Base64, 'application/vnd.ms-excel', '.xla,.xlb,.xlc,.xlm,.xls,.xlt,.xlw');
  AddMime(TMimeEncoding.Base64, 'application/vnd.openxmlformats-officedocument.spreadsheetml.sheet', '.xlsx');
  AddMime(TMimeEncoding.Base64, 'application/vnd.openxmlformats-officedocument.wordprocessingml.document', '.docx');
  AddMime(TMimeEncoding.Base64, 'application/vnd.sqlite3', '.db,.sqlite,.sqlite3');
  AddMime(TMimeEncoding.Base64, 'application/x-7z-compressed', '.7z');
  AddMime(TMimeEncoding.Base64, 'application/x-rar-compressed', '.rar');
  AddMime(TMimeEncoding.Base64, 'application/zip', '.zip');

  AddMime(TMimeEncoding.Base64, 'audio/flac', '.flac');
  AddMime(TMimeEncoding.Base64, 'audio/mp4', '.mp4,.m4a,.m4b,.m4p,.m4r,.m4v,.mp4v,.3gp,.3g2,.3ga,.3gpa,.3gpp,.3gpp2,.3gp2');
  AddMime(TMimeEncoding.Base64, 'audio/mpeg', '.m2a,.m3a,.mp2,.mp2a,.mp3,.mpga');
  AddMime(TMimeEncoding.Base64, 'audio/ogg', '.oga,.ogg,.spx');
  AddMime(TMimeEncoding.Base64, 'audio/vnd.wav', '.wav');
  AddMime(TMimeEncoding.Base64, 'audio/webm', '.weba');
  AddMime(TMimeEncoding.Base64, 'audio/x-matroska', '.mka');

  AddMime(TMimeEncoding.Base64, 'image/avif', '.avif');
  AddMime(TMimeEncoding.Base64, 'image/bmp', '.bmp');
  AddMime(TMimeEncoding.Base64, 'image/cgm', '.cgm');
  AddMime(TMimeEncoding.Base64, 'image/gif', '.gif');
  AddMime(TMimeEncoding.Base64, 'image/jpeg', '.jpe,.jpeg,.jpg,.pjpg');
  AddMime(TMimeEncoding.Base64, 'image/png', '.png');
  AddMime(TMimeEncoding.Base64, 'image/svg+xml', '.svg,.svgz');
  AddMime(TMimeEncoding.Base64, 'image/tiff', '.tif,.tiff');
  AddMime(TMimeEncoding.Base64, 'image/vnd.adobe.photoshop', '.psd');
  AddMime(TMimeEncoding.Base64, 'image/vnd.djvu', '.djv,.djvu');
  AddMime(TMimeEncoding.Base64, 'image/vnd.dwg', '.dwg');
  AddMime(TMimeEncoding.Base64, 'image/vnd.dxf', '.dxf');
  AddMime(TMimeEncoding.Base64, 'image/vnd.wap.wbmp', '.wbmp');
  AddMime(TMimeEncoding.Base64, 'image/vnd.xiff', '.xif');
  AddMime(TMimeEncoding.Base64, 'image/webp', '.webp');
  AddMime(TMimeEncoding.Base64, 'image/x-icns', '.icns');
  AddMime(TMimeEncoding.Base64, 'image/x-icon', '.ico');
  AddMime(TMimeEncoding.Base64, 'image/x-pcx', '.pcx');
  AddMime(TMimeEncoding.Base64, 'image/x-pict', '.pct,.pic');

  AddMime(TMimeEncoding.Base64, 'video/mp4', '.mp4,.mp4v,.mpg4');
  AddMime(TMimeEncoding.Base64, 'video/mpeg', '.m1v,.m2v,.mpa,.mpe,.mpeg,.mpg');
  AddMime(TMimeEncoding.Base64, 'video/ogg', '.ogv');
  AddMime(TMimeEncoding.Base64, 'video/quicktime', '.mov,.qt');
  AddMime(TMimeEncoding.Base64, 'video/webm', '.webm');
  AddMime(TMimeEncoding.Base64, 'video/x-matroska', '.mkv');
  AddMime(TMimeEncoding.Base64, 'video/x-ms-wmv', '.wmv');
  AddMime(TMimeEncoding.Base64, 'video/x-msvideo', '.avi');
  AddMime(TMimeEncoding.Base64, 'video/x-sgi-movie', '.movie');
end;

function TMCPMimeTypes.MediaByExtension(const AExtension: string): string;
begin
  Result := '';
  for var m in FList do
  begin
    if ExtExists(AExtension, m.Ext) then
      Exit(m.Mime);
  end;
end;

{ TContentList }

function TContentList.AddAudio(const AMime: string; AAudio: TStream): TContentList;
var
  LContent: TAudioContent;
begin
  LContent := TAudioContent.Create;
  LContent.Data := LContent.DataFromStream(AAudio);
  LContent.MimeType := AMime;
  Self.Add(LContent);

  Result := Self;
end;

function TContentList.AddAudio(const AMime, ABase64: string): TContentList;
var
  LContent: TAudioContent;
begin
  LContent := TAudioContent.Create;
  LContent.Data := ABase64;
  LContent.MimeType := AMime;
  Self.Add(LContent);

  Result := Self;
end;

function TContentList.AddBlob(const AMime: string; ABlob: TStream): TContentList;
var
  LBlob: TBlobResourceContents;
  LContent: TEmbeddedResourceBlob;
begin
  LContent := TEmbeddedResourceBlob.Create;
  LBlob := LContent.Resource as TBlobResourceContents;
  LBlob.MimeType := AMime;
  LBlob.Blob := LContent.DataFromStream(ABlob);
  Self.Add(LContent);

  Result := Self;
end;

function TContentList.AddBlob(const AMime, ABase64: string): TContentList;
var
  LBlob: TBlobResourceContents;
  LContent: TEmbeddedResourceBlob;
begin
  LContent := TEmbeddedResourceBlob.Create;
  LBlob := LContent.Resource as TBlobResourceContents;
  LBlob.MimeType := AMime;
  LBlob.Blob := ABase64;
  Self.Add(LContent);

  Result := Self;
end;

function TContentList.AddImage(const AMime, ABase64: string): TContentList;
var
  LContent: TImageContent;
begin
  LContent := TImageContent.Create;
  LContent.Data := ABase64;
  LContent.MimeType := AMime;
  Self.Add(LContent);

  Result := Self;
end;

function TContentList.AddImage(const AMime: string; AImage: TStream): TContentList;
var
  LContent: TImageContent;
begin
  LContent := TImageContent.Create;
  LContent.Data := LContent.DataFromStream(AImage);
  LContent.MimeType := AMime;
  Self.Add(LContent);

  Result := Self;
end;

function TContentList.AddLink(const AMime, AUri, ADescription: string): TContentList;
var
  LResource: TResourceLink;
begin
  LResource := TResourceLink.Create;
  LResource.URI := AUri;
  LResource.MimeType := AMime;
  LResource.Description := ADescription;
  Self.Add(LResource);

  Result := Self;
end;

function TContentList.AddText(const AText: string): TContentList;
var
  LText: TTextContent;
begin
  LText := TTextContent.Create;
  LText.Text := AText;
  Self.Add(LText);

  Result := Self;
end;

{ TResourceContentsList }

function TResourceContentsList.AddBlob(const AUri, AMime, ABase64: string): TResourceContentsList;
var
  LContent: TBlobResourceContents;
begin
  LContent := TBlobResourceContents.Create;
  LContent.Blob := ABase64;
  LContent.Uri := AUri;
  LContent.MimeType := AMime;
  Self.Add(LContent);

  Result := Self;
end;

function TResourceContentsList.AddText(const AUri, AMime, AText: string): TResourceContentsList;
var
  LContent: TTextResourceContents;
begin
  LContent := TTextResourceContents.Create;
  LContent.Text := AText;
  LContent.Uri := AUri;
  LContent.MimeType := AMime;
  Self.Add(LContent);

  Result := Self;
end;

constructor TTextContent.CreateWithText(const AText: string);
begin
  Create;
  Text := AText;
end;

{ TRequestMetaObject }

constructor TRequestMetaObject.Create;
begin
  inherited;
  Capabilities := TClientCapabilities.Create;
  ClientInfo := TImplementation.Create;
end;

destructor TRequestMetaObject.Destroy;
begin
  ProgressToken.Free;
  Capabilities.Free;
  ClientInfo.Free;
  inherited;
end;

function TRequestMetaObject.HasProgressToken: Boolean;
begin
  Result := Assigned(ProgressToken);
end;

procedure TRequestMetaObject.SetProgressToken(const AToken: string);
begin
  ProgressToken.Free;
  ProgressToken := TJSONString.Create(AToken);
end;

procedure TRequestMetaObject.SetProgressToken(AToken: Int64);
begin
  ProgressToken.Free;
  ProgressToken := TJSONNumber.Create(AToken);
end;

{ TFlatMetaClass }

constructor TFlatMetaClass.Create;
begin
  Tags := TAttributeTags.Create();
  AdditionalData := TJSONObject.Create;
end;

destructor TFlatMetaClass.Destroy;
begin
  AdditionalData.Free;
  Tags.Free;
  inherited;
end;

{ TRequestMetaParams }

constructor TRequestMetaParams.Create;
begin
  RequestMeta := TRequestMetaObject.Create;
end;

destructor TRequestMetaParams.Destroy;
begin
  RequestMeta.Free;
  inherited;
end;

{ TMCPElicitation }

constructor TMCPElicitation.Create;
begin
  inherited;
  Form := TJSONObject.Create;
  Url := TJSONObject.Create;
end;

destructor TMCPElicitation.Destroy;
begin
  Url.Free;
  Form.Free;
  inherited;
end;

function TMCPElicitation.SupportsForm: Boolean;
begin
  Result := Assigned(Form);
end;

function TMCPElicitation.SupportsUrl: Boolean;
begin
  Result := Assigned(Url);
end;

{ TMCPSampling }

constructor TMCPSampling.Create;
begin
  inherited;
  Context := TJSONObject.Create;
  Tools := TJSONObject.Create;
end;

destructor TMCPSampling.Destroy;
begin
  Tools.Free;
  Context.Free;
  inherited;
end;

function TMCPSampling.SupportsContext: Boolean;
begin
  Result := Assigned(Context);
end;

function TMCPSampling.SupportsTools: Boolean;
begin
  Result := Assigned(Tools);
end;

{ TElicitRequestParams }

constructor TElicitRequestParams.Create;
begin
  inherited;
  RequestedSchema := TJSONObject.Create;
end;

destructor TElicitRequestParams.Destroy;
begin
  RequestedSchema.Free;
  inherited;
end;

{ TElicitResult }

destructor TElicitResult.Destroy;
begin
  Content.Free;
  inherited;
end;

{ TRootsCapability }

procedure TRootsCapability.SetEnabled(AValue: Boolean);
begin
  Enabled := AValue;
end;

{ TDiscoverResult }

constructor TDiscoverResult.Create;
begin
  inherited;
  Capabilities := TServerCapabilities.Create;
end;

destructor TDiscoverResult.Destroy;
begin
  Capabilities.Free;
  inherited;
end;

{ TResultMetaObject }

constructor TResultMetaObject.Create;
begin
  inherited;
  ServerInfo := TImplementation.Create;
end;

destructor TResultMetaObject.Destroy;
begin
  ServerInfo.Free;
  inherited;
end;

function TResultMetaObject.ShouldInclude(const AContext: TNeonIgnoreIfContext): Boolean;
begin
  Result := Assigned(ServerInfo) and not ServerInfo.Name.IsEmpty;
end;

{ TBaseResult }

constructor TBaseResult.Create;
begin
  inherited;
  ResultMeta := TResultMetaObject.Create;
end;

destructor TBaseResult.Destroy;
begin
  ResultMeta.Free;
  inherited;
end;

{ TCachedResult }

constructor TCachedResult.Create;
begin
  inherited;
  CacheScope := TCacheScope.ScopePrivate;
end;

procedure TCachedResult.AdoptItems;
begin
end;

{ TToolContentFactory }

class function TToolContentFactory.ClassFor(AValue: TJSONValue): TToolContentClass;
var
  LType: string;
  LResource: TJSONValue;
begin
  if not (AValue is TJSONObject) then
    Exit(nil);

  LType := TJSONObject(AValue).GetValue<string>('type', '');

  if LType = MCP_CONTENT_TEXT then
    Result := TTextContent
  else if LType = MCP_CONTENT_IMAGE then
    Result := TImageContent
  else if LType = MCP_CONTENT_AUDIO then
    Result := TAudioContent
  else if LType = 'resource_link' then
    Result := TResourceLink
  else if LType = 'resource' then
  begin
    // One content type with two shapes: the embedded resource is text or blob
    LResource := TJSONObject(AValue).GetValue('resource');
    if TResourceContentsFactory.IsBlob(LResource) then
      Result := TEmbeddedResourceBlob
    else
      Result := TEmbeddedResourceText;
  end
  else
    Result := nil;
end;

function TToolContentFactory.Build(const AType: TRttiType; AValue: TJSONValue): TObject;
var
  LClass: TToolContentClass;
begin
  LClass := ClassFor(AValue);
  if not Assigned(LClass) then
    LClass := TToolContent;
  Result := LClass.Create;
end;

{ TResourceContentsFactory }

class function TResourceContentsFactory.IsBlob(AValue: TJSONValue): Boolean;
begin
  Result := (AValue is TJSONObject) and
    IsJSONString(TJSONObject(AValue).GetValue('blob'));
end;

function TResourceContentsFactory.Build(const AType: TRttiType; AValue: TJSONValue): TObject;
begin
  if IsBlob(AValue) then
    Result := TBlobResourceContents.Create
  else
    Result := TTextResourceContents.Create;
end;

{ TMCPCacheHints }

class function TMCPCacheHints.Create(ATtlMs: UInt64; AScope: TCacheScope): TMCPCacheHints;
begin
  Result.TtlMs := ATtlMs;
  Result.Scope := AScope;
  Result.FAssigned := True;
end;

{ TMCPPaging }

class function TMCPPaging.Create(APageSize: Integer): TMCPPaging;
begin
  Result.PageSize := APageSize;
  Result.FAssigned := True;
end;

{ TMCPCursor }

class function TMCPCursor.KindNameOf(AKind: TMCPPageKind): string;
begin
  case AKind of
    TMCPPageKind.Tools:     Result := 'tools';
    TMCPPageKind.Resources: Result := 'resources';
    TMCPPageKind.Templates: Result := 'templates';
  else
    Result := 'prompts';
  end;
end;

class function TMCPCursor.Encode(AKind: TMCPPageKind; const AKey: string): string;
begin
  // Base64String and not Base64: the MIME variant breaks its output into lines
  // every 76 characters, and a cursor is one JSON string
  Result := TNetEncoding.Base64String.EncodeBytesToString(
    TEncoding.UTF8.GetBytes(KindNameOf(AKind) + Separator + AKey));
end;

class function TMCPCursor.TryDecode(AKind: TMCPPageKind; const ACursor: string; out AKey: string): Boolean;
var
  LPlain: string;
  LSeparator: Integer;
begin
  AKey := '';
  if ACursor.IsEmpty then
    Exit(False);

  try
    LPlain := TEncoding.UTF8.GetString(
      TNetEncoding.Base64String.DecodeStringToBytes(ACursor));
  except
    // Whatever the decoder makes of it, a cursor this server did not mint is
    // the caller's error and not this server's crash
    on E: Exception do
      Exit(False);
  end;

  LSeparator := LPlain.IndexOf(Separator);
  if LSeparator < 0 then
    Exit(False);

  // The key may contain the separator; only the first one counts
  if LPlain.Substring(0, LSeparator) <> KindNameOf(AKind) then
    Exit(False);

  AKey := LPlain.Substring(LSeparator + 1);
  Result := True;
end;

procedure TMCPCacheHints.ApplyTo(AResult: TBaseResult);
begin
  if not FAssigned or not (AResult is TCachedResult) then
    Exit;

  TCachedResult(AResult).TtlMs := TtlMs;
  TCachedResult(AResult).CacheScope := Scope;
end;

end.
