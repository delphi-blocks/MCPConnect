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
unit MCPConnect.Configuration.Auth;

interface

uses
  System.Classes, System.SysUtils, System.Net.URLClient,

  JRPC.Core,

  WalKey.Core,

  MCPConnect.Configuration.Core,
  MCPConnect.MCP.Types.Base,
  MCPConnect.Security.Jwks;

{$SCOPEDENUMS ON}

resourcestring
  SOAuthResourceNotSpecified = 'OAuth resource config not specified';
  SOAuthNoValidatorWarning = 'OAuth is enabled but no token validator is registered: ' +
    'every request carrying a bearer token will be rejected. ' +
    'Use IOAuthConfig.SetTokenValidatorClass to register one.';
  SOAuthDecodeOnlyValidatorWarning = 'A decode-only token validator is registered: ' +
    'access tokens are decoded but their signature, issuer, audience and expiration ' +
    'are not verified. Development use only.';
  SOAuthValidatorClassInvalidFmt = 'Class [%s] cannot be used as a token validator: ' +
    'it does not implement ITokenValidator';
  SOAuthUnverifiedSignatureWarningFmt = 'Token validator [%s] declares that it does not ' +
    'verify token signatures: every claim it checks - issuer, audience, expiration, ' +
    'scopes - is read from the token itself, so a forged token copying those values ' +
    'from a genuine one is accepted. Register TJoseTokenValidator, or override ' +
    'CheckSignature and have VerifiesSignature return True.';
  SOAuthKeyCacheTTLInvalidFmt = 'A key cache TTL of %d seconds cannot be used: a cached ' +
    'key set is expired once it is that old, so at zero or less it is expired the moment ' +
    'it is stored and every token validated refetches the JWKS. Pass a positive number ' +
    'of seconds.';
  SOAuthClockSkewInvalidFmt = 'A clock skew of %d seconds cannot be used: the tolerance ' +
    'on "exp" and "nbf" widens the window a token is accepted in, it cannot narrow it. ' +
    'Pass zero or more seconds.';
  SOAuthResourceInvalidFmt = 'The OAuth resource "%s" is not an absolute URL: %s. The ' +
    'protected resource metadata URL, the metadata proxy URL and the default audience are ' +
    'all built from it, so pass the full public URL clients connect to - scheme and host ' +
    'included.';
  SOAuthAuthServerInvalidFmt = 'The authorization server "%s" is not an absolute URL: %s. ' +
    'Its metadata could never be discovered, so no token it issued could be validated.';
  SOAuthScopeInvalidFmt = 'The scope "%s" is not a single scope token: RFC 6749 section 3.3 ' +
    'allows visible ASCII other than space, double quote and backslash. Call the method ' +
    'once per scope rather than passing a space-delimited list.';
  SOAuthResourceRequired = 'OAuth is enabled but no resource URL is configured: call ' +
    'IOAuthConfig.SetResource with the public URL clients connect to. Without it there is no ' +
    'metadata URL to advertise in a challenge and no default audience to validate tokens against.';
  SOAuthInsecureUrlWarningFmt = 'OAuth URL "%s" is not https. Access tokens and authorization ' +
    'codes are bearer credentials: over plain HTTP they are readable in transit. Acceptable on ' +
    'localhost while developing, never off it.';
  SOAuthNoAuthServerRequired = 'A resource URL or token validator is configured but no ' +
    'authorization server has been added: OAuth enforcement will not be active. ' +
    'Call IOAuthConfig.AddAuthorizationServer to enable it.';
  SOAuthMetadataProxyWarning = 'The authorization server metadata proxy is enabled. The ' +
    'republished document declares the local proxy URL as its "issuer", so a client that checks ' +
    'that against the URL it fetched the document from (RFC 8414 section 3.3) accepts it - while ' +
    'a client that checks the "iss" of the authorization response (RFC 9207) sees the upstream ' +
    'issuer instead and rejects it. A patch-only proxy cannot satisfy both; if your client fails ' +
    'with an issuer mismatch after the redirect, this is why.';

  SAuthTokenValidatorClassInvalidFmt = 'Class [%s] cannot be used as an auth token validator: ' +
    'it does not implement IAuthTokenValidator';
  SAuthTokenNameRequired = 'Token authentication reads the token from a cookie or a custom ' +
    'header, but no name was given for it: call IAuthTokenConfig.SetTokenCustomHeader.';
  SAuthTokenStaticIgnoredWarning = 'A token validator is registered: the token set with ' +
    'SetToken is ignored.';

type
  /// <summary>
  ///   Specifies where the authentication token should be extracted from
  ///   in incoming HTTP requests.
  /// </summary>
  TAuthTokenLocation = (
    /// <summary>HTTP Authorization header with Bearer scheme (e.g., "Authorization: Bearer token")</summary>
    Bearer,
    /// <summary>HTTP Cookie (requires SetTokenCustomHeader to specify cookie name)</summary>
    Cookie,
    /// <summary>Custom HTTP header (requires SetTokenCustomHeader to specify header name)</summary>
    Header
  );

  /// <summary>
  ///   Decides whether a token (an API key, typically) is accepted, and on success
  ///   describes who is calling.
  /// </summary>
  /// <param name="AContext">The context of the request.</param>
  /// <param name="AToken">The token sent by the client, never empty.</param>
  /// <param name="AIdentity">
  ///   The identity of the caller: fill it in (AIdentity.Subject, AIdentity.Scope, ...)
  ///   so that tools reading TMCPAccessToken through [Context] know who is calling.
  ///   It reaches the request context only when True is returned: whatever is written
  ///   into it before a refusal is thrown away.
  /// </param>
  /// <remarks>
  ///   Called concurrently from every request thread: whatever it captures must be
  ///   thread-safe. An exception is logged and treated as a rejected token.
  /// </remarks>
  TAuthTokenValidatorFunc = reference to function(AContext: TJRPCContext;
    const AToken: string; AIdentity: TMCPAccessToken): Boolean;

  /// <summary>
  ///   Class-based alternative to TAuthTokenValidatorFunc, for code that cannot pass an
  ///   anonymous method (e.g. C++Builder). Register it with
  ///   IAuthTokenConfig.SetTokenValidatorClass.
  /// </summary>
  /// <remarks>
  ///   One instance is built per request through RTTI and released at the end of it: the
  ///   class needs a parameterless constructor and must be reference counted (descending
  ///   from TInterfacedObject is the usual way).
  /// </remarks>
  IAuthTokenValidator = interface
  ['{8C3D6A51-2F47-4B9E-A0D2-7E15C94B3F86}']
    /// <summary>Same contract as TAuthTokenValidatorFunc.</summary>
    function Validate(AContext: TJRPCContext; const AToken: string;
      AIdentity: TMCPAccessToken): Boolean;
  end;

  /// <summary>
  ///   Configuration interface for token-based authentication in JSON-RPC servers.
  ///   Supports Bearer tokens, cookie-based authentication, and custom header tokens.
  ///   Inherits fluent API methods (ApplyConfig, BackToApp) from IJRPCConfiguration.
  /// </summary>
  /// <remarks>
  ///   Token authentication is checked before processing JSON-RPC requests.
  ///   If the token is not accepted, the request is rejected with 401 and a
  ///   WWW-Authenticate challenge. Tokens are accepted either by comparison with a
  ///   fixed one (SetToken) or by a validator (SetTokenValidator /
  ///   SetTokenValidatorClass), which takes precedence: use the latter to look keys
  ///   up in a database, to revoke them, or to tell callers apart. The check is
  ///   skipped on STDIO, which carries no headers.
  ///
  ///   SetToken, SetTokenValidator and SetTokenValidatorClass are what turn the check
  ///   on, and what register the middleware performing it (TAuthTokenMiddleware,
  ///   MCPConnect.MCP.Middleware.Default): the check can then be removed or moved on
  ///   Server.Middleware like any other. OAuth is a separate mechanism, see
  ///   IOAuthConfig.
  /// </remarks>
  /// <example>
  ///   <code>
  ///   // Bearer token authentication:
  ///   FJRPCServer.Plugin.Configure&lt;IAuthTokenConfig&gt;
  ///     .SetToken('my-secret-token-12345')
  ///     .SetTokenLocation(TAuthTokenLocation.Bearer)
  ///     .ApplyConfig;
  ///   // Client must send: Authorization: Bearer my-secret-token-12345
  ///
  ///   // Cookie-based authentication:
  ///   FJRPCServer.Plugin.Configure&lt;IAuthTokenConfig&gt;
  ///     .SetToken('session-value')
  ///     .SetTokenLocation(TAuthTokenLocation.Cookie)
  ///     .SetTokenCustomHeader('SessionId')
  ///     .ApplyConfig;
  ///   // Client must send: Cookie: SessionId=session-value
  ///
  ///   // Custom header authentication:
  ///   FJRPCServer.Plugin.Configure&lt;IAuthTokenConfig&gt;
  ///     .SetToken('api-key-xyz')
  ///     .SetTokenLocation(TAuthTokenLocation.Header)
  ///     .SetTokenCustomHeader('X-API-Key')
  ///     .ApplyConfig;
  ///   // Client must send: X-API-Key: api-key-xyz
  ///
  ///   // Keys validated by the application:
  ///   FJRPCServer.Plugin.Configure&lt;IAuthTokenConfig&gt;
  ///     .SetTokenLocation(TAuthTokenLocation.Header)
  ///     .SetTokenCustomHeader('X-API-Key')
  ///     .SetTokenValidator(
  ///       function (AContext: TJRPCContext; const AToken: string;
  ///         AIdentity: TMCPAccessToken): Boolean
  ///       begin
  ///         Result := MyKeyStore.IsValid(AToken);
  ///       end)
  ///     .ApplyConfig;
  ///   </code>
  /// </example>
  IAuthTokenConfig = interface(IJRPCConfiguration)
  ['{5E98537E-1A8F-44D9-8100-CB3CCC7C0BFC}']
    /// <summary>
    ///   Sets the authentication token that will be compared against incoming requests.
    /// </summary>
    /// <param name="AToken">The token string to match (case-sensitive comparison)</param>
    /// <returns>Self for fluent chaining</returns>
    function SetToken(const AToken: string): IAuthTokenConfig;

    /// <summary>
    ///   Delegates the decision to the application, replacing any validator class
    ///   registered before. While set, the token given to SetToken is ignored.
    /// </summary>
    function SetTokenValidator(const AValidator: TAuthTokenValidatorFunc): IAuthTokenConfig;

    /// <summary>
    ///   Delegates the decision to a class implementing IAuthTokenValidator, replacing
    ///   any validator function registered before. While set, the token given to
    ///   SetToken is ignored.
    /// </summary>
    /// <exception cref="EJRPCException">AClass does not implement IAuthTokenValidator.</exception>
    function SetTokenValidatorClass(AClass: TClass): IAuthTokenConfig;

    /// <summary>
    ///   Specifies where to extract the authentication token from HTTP requests.
    /// </summary>
    /// <param name="ALocation">Token location: Bearer (default), Cookie, or Header</param>
    /// <returns>Self for fluent chaining</returns>
    function SetTokenLocation(ALocation: TAuthTokenLocation): IAuthTokenConfig;

    /// <summary>
    ///   Sets the custom header or cookie name when using Cookie or Header locations.
    ///   Required when SetTokenLocation is Cookie or Header, ignored for Bearer.
    /// </summary>
    /// <param name="ACustomHeader">
    ///   For Cookie: the cookie name to extract
    ///   For Header: the HTTP header name to extract (e.g., 'X-API-Key')
    /// </param>
    /// <returns>Self for fluent chaining</returns>
    function SetTokenCustomHeader(const ACustomHeader: string): IAuthTokenConfig;
  end;

  IOAuthConfig =  interface(IJRPCConfiguration)
    ['{00A0F0C3-5865-43DF-A710-782815D3989E}']
    function SetRealm(const ARealm: string): IOAuthConfig;

    /// <summary>
    ///   The canonical, public URL clients connect to (the "resource" of RFC 8707).
    ///   ApplyConfig refuses a value that is not an absolute URL.
    /// </summary>
    function SetResource(const AUrl: string): IOAuthConfig;

    /// <summary>
    ///   Registers an authorization server whose tokens this resource accepts, and
    ///   turns OAuth enforcement on. Can be called multiple times.
    /// </summary>
    /// <remarks>
    ///   An empty or whitespace value is ignored rather than registered: it would
    ///   enable enforcement while naming a server that can never be discovered. A
    ///   non-empty value that is not an absolute URL raises.
    /// </remarks>
    function AddAuthorizationServer(const AAuthorizationServer: string): IOAuthConfig;

    /// <summary>
    ///   Advertises one supported OAuth scope in the protected resource metadata.
    ///   Can be called multiple times; one scope per call, and a value that is not a
    ///   single scope token raises.
    /// </summary>
    function AddScopesSupported(const AScopesSupported: string): IOAuthConfig;

    /// <summary>
    ///   Enables a local proxy for the authorization server's metadata document
    ///   (RFC 8414 / OIDC Discovery). The server will fetch the upstream document from
    ///   the first of the three well-known URLs the MCP authorization specification
    ///   prescribes that answers for AUpstreamIssuer, inject
    ///   "code_challenge_methods_supported": ["S256"] when the upstream document
    ///   does not advertise it, rewrite "issuer" to the local proxy URL, and
    ///   republish the result on a local well-known path. That local path is
    ///   registered as the authorization server instead of the upstream URL
    ///   (replaces a manual AddAuthorizationServer call).
    /// </summary>
    /// <remarks>
    ///   Useful for authorization servers (e.g. Microsoft Entra ID) that support
    ///   PKCE but do not advertise it in their discovery document, which some
    ///   strict MCP OAuth clients require. SetResource must be called first.
    ///   Everything other than those two members is passed through untouched, so the
    ///   authorization and token exchanges still happen directly against the upstream
    ///   server; only the discovery document is patched.
    ///   The "issuer" rewrite is a trade, not a free improvement. It exists so that a
    ///   client checking the document's "issuer" against the URL it was fetched from
    ///   (RFC 8414 3.3) accepts it - which is the whole point of serving it locally.
    ///   The cost is that the upstream server keeps minting its own issuer, so a client
    ///   checking the "iss" of the authorization response (RFC 9207) sees a mismatch.
    ///   A proxy that only patches the document cannot make both true, and which one
    ///   matters depends on the client. Access tokens are unaffected: they carry the
    ///   upstream "iss", and TrustedIssuers already expects exactly that.
    /// </remarks>
    function EnableMetadataProxy(const AUpstreamIssuer: string): IOAuthConfig;

    /// <summary>
    ///   Registers the class used to validate the bearer token of every incoming
    ///   request. One instance is built per request and asked for ITokenValidator;
    ///   everything it needs it reads from the request context.
    /// </summary>
    /// <param name="AClass">
    ///   Any class implementing ITokenValidator (MCPConnect.Security.Token) with a
    ///   parameterless constructor. It must be reference counted - descending from
    ///   TInterfacedObject is the usual way - because the transport holds it only
    ///   through the interface. Deriving from TTokenValidatorBase is convenient but
    ///   never required.
    /// </param>
    /// <exception cref="EJRPCException">
    ///   AClass does not implement ITokenValidator. Checked here, at configuration
    ///   time, because the class reference is untyped and the compiler cannot.
    /// </exception>
    /// <remarks>
    ///   Without a validator class the server is fail-closed: every request carrying a
    ///   bearer token is answered with 401. Register TDecodeOnlyTokenValidator
    ///   (MCPConnect.Security.Token) to reproduce the legacy "decode, do not verify"
    ///   behaviour - development only, it accepts forged tokens.
    /// </remarks>
    function SetTokenValidatorClass(AClass: TClass): IOAuthConfig;

    /// <summary>
    ///   Replaces the source of the authorization server metadata and public keys.
    ///   A default one is always in place, so this is only needed to plug in another
    ///   HTTP stack, a cache shared between servers, or a test double.
    /// </summary>
    /// <remarks>
    ///   A nil provider is ignored: validators must always find one.
    ///
    ///   A provider installed here is kept when storage is configured
    ///   (IStorageConfig): only the default one is replaced by one sharing its
    ///   caches through the store. A provider of your own that should use the
    ///   store is built with it, e.g. TOAuthMetadataProvider.Create(Storage.Store).
    /// </remarks>
    function SetMetadataProvider(const AProvider: IOAuthMetadataProvider): IOAuthConfig;

    /// <summary>
    ///   Declares an issuer whose tokens are accepted, on top of the ones derived from
    ///   the configured authorization servers. Empty values are ignored, and it can be
    ///   called multiple times.
    /// </summary>
    /// <remarks>
    ///   Needed whenever an authorization server mints an "iss" that is not the URL its
    ///   metadata was discovered from. Microsoft Entra ID is the common case: an API
    ///   left at the default "requestedAccessTokenVersion" receives v1.0 access tokens,
    ///   whose "iss" is "https://sts.windows.net/&lt;tenant&gt;/", while discovery happens
    ///   against "https://login.microsoftonline.com/&lt;tenant&gt;/v2.0". Signing keys are
    ///   still fetched from the configured authorization server - only the accepted
    ///   "iss" values are widened.
    /// </remarks>
    function AddTrustedIssuer(const AIssuer: string): IOAuthConfig;

    /// <summary>
    ///   Value the "aud" claim of the token must contain. Defaults to the resource URL
    ///   set with SetResource, which is what RFC 8707 resource indicators produce.
    ///   Replaces whatever was configured before; an empty value restores the default.
    /// </summary>
    function SetAudience(const AAudience: string): IOAuthConfig;

    /// <summary>
    ///   Adds another value the "aud" claim may contain, on top of the one SetAudience
    ///   set or the default. A token matching any of them is accepted.
    /// </summary>
    /// <remarks>
    ///   For a server reachable under more than one identifier - an internal hostname
    ///   beside the public one, an old URL kept alive through a migration - where the
    ///   audience a token carries depends on which one the client asked for. Empty
    ///   values are ignored, and it can be called multiple times.
    /// </remarks>
    function AddAudience(const AAudience: string): IOAuthConfig;

    /// <summary>
    ///   Adds a scope the token must carry. A token missing any of them is rejected
    ///   with "insufficient_scope". Can be called multiple times; one scope per call,
    ///   and a value that is not a single scope token raises.
    /// </summary>
    function AddRequiredScope(const AScope: string): IOAuthConfig;

    /// <summary>
    ///   Tolerance applied to the "exp" and "nbf" claims, in seconds (default 60),
    ///   to absorb the clock drift between this server and the authorization server.
    /// </summary>
    /// <remarks>
    ///   Zero means no tolerance at all, which is a choice. A negative value is not:
    ///   a tolerance can only widen the window a token is accepted in, so it raises.
    /// </remarks>
    function SetClockSkew(ASeconds: Integer): IOAuthConfig;

    /// <summary>
    ///   Lifetime of the cached JSON Web Key Set, in seconds (default 3600). A key
    ///   rotation is picked up before this expires, through a rate-limited refresh
    ///   triggered by an unknown key id.
    /// </summary>
    /// <remarks>
    ///   Belongs to the configuration rather than to whichever provider is installed
    ///   when it is called, so this and SetMetadataProvider work in either order: a
    ///   provider that arrives afterwards is told the same value. A provider that does
    ///   not cache - one that does not implement IOAuthCacheableMetadataProvider - has
    ///   nothing to be told and is left alone, and so is a provider installed by a
    ///   caller who never asked for a TTL.
    ///   Zero or less raises: an entry that old is already expired, so the key set
    ///   would be refetched for every token validated.
    /// </remarks>
    function SetKeyCacheTTL(ASeconds: Integer): IOAuthConfig;
  end;

  [Implements(IOAuthConfig)]
  TOAuthConfig = class(TJRPCConfiguration, IOAuthConfig)
  public const
    ProtectedResourcePath = '/.well-known/oauth-protected-resource';
    MetadataProxyPath = '/oauth-proxy';
    DefaultRealm = 'mcp';

    /// <summary>
    ///   Tolerance applied to the "exp" and "nbf" claims, in seconds, when none is
    ///   configured.
    /// </summary>
    DefaultClockSkew = 60;
  private
    FResource: string;
    FRealm: string;
    FAuthorizationServers: TArray<string>;
    FScopesSupported: TArray<string>;
    FMetadataProxyUpstream: string;
    FTokenValidatorClass: TClass;
    FExtraTrustedIssuers: TArray<string>;
    FAudiences: TArray<string>;
    FRequiredScopes: TArray<string>;
    FClockSkewSeconds: Integer;
    FKeyCacheTTL: Integer;
    FKeyCacheTTLConfigured: Boolean;
    FMetadataProvider: IOAuthMetadataProvider;

    /// <summary>
    ///   SetMetadataProvider installed FMetadataProvider: storage never replaces it.
    /// </summary>
    FMetadataProviderExplicit: Boolean;

    /// <summary>
    ///   Owned. Built in the constructor, like the provider, so that a request
    ///   reaching the middleware before ApplyConfig still finds one.
    /// </summary>
    FProxyCache: TOAuthMetadataProxyCache;

    /// <summary>
    ///   The store ConnectStore was given; nil until storage is connected.
    /// </summary>
    FStore: IKeyValue;
    procedure ApplyKeyCacheTTL;

    /// <summary>
    ///   Connects the store of an IStorageConfig that has already been applied:
    ///   the half of the wiring for storage applied first.
    /// </summary>
    procedure PullStore;
    function GetResourceMetadata: string;
    function GetResourcePath: string;
    function GetMetadataProxyUrl: string;
    function GetMetadataProxyEnabled: Boolean;
    function GetDiscoveryIssuers: TArray<string>;
    function GetTrustedIssuers: TArray<string>;
    function GetAudience: string;
    function GetAudiences: TArray<string>;
    function GetMetadataProvider: IOAuthMetadataProvider;
  public
    function SetRealm(const ARealm: string): IOAuthConfig;
    function SetResource(const AUrl: string): IOAuthConfig;
    function AddAuthorizationServer(const AAuthorizationServer: string): IOAuthConfig;
    function AddScopesSupported(const AScopesSupported: string): IOAuthConfig;
    function EnableMetadataProxy(const AUpstreamIssuer: string): IOAuthConfig;
    function SetTokenValidatorClass(AClass: TClass): IOAuthConfig;
    function SetMetadataProvider(const AProvider: IOAuthMetadataProvider): IOAuthConfig;
    function AddTrustedIssuer(const AIssuer: string): IOAuthConfig;
    function SetAudience(const AAudience: string): IOAuthConfig;
    function AddAudience(const AAudience: string): IOAuthConfig;
    function AddRequiredScope(const AScope: string): IOAuthConfig;
    function SetClockSkew(ASeconds: Integer): IOAuthConfig;
    function SetKeyCacheTTL(ASeconds: Integer): IOAuthConfig;

    function ApplyConfig: IJRPCApplication; override;

    /// <summary>
    ///   Moves the OAuth caches onto a store: the metadata proxy's documents, and
    ///   the metadata and keys of the default metadata provider, which is replaced
    ///   by one built over AStore with the same settings. A provider installed
    ///   with SetMetadataProvider is kept.
    /// </summary>
    /// <param name="AStore">
    ///   The namespaced store (TMCPStorage.Store). nil, or the store already
    ///   connected, changes nothing.
    /// </param>
    /// <remarks>
    ///   Called by the wiring, from whichever of IStorageConfig and IOAuthConfig is
    ///   applied second, so the two work in either order. At startup only: it
    ///   replaces objects that requests in flight may be using.
    /// </remarks>
    procedure ConnectStore(const AStore: IKeyValue);

    /// <summary>
    ///   Drops every cached upstream metadata document, so the next request for one
    ///   fetches it again. For a host that reconfigures its authorization servers
    ///   while running, and for tests. With a store, the shared entry goes too.
    /// </summary>
    procedure ClearProxyCache;

    /// <summary>
    ///   True when AUrl asks for this server's protected resource metadata.
    /// </summary>
    /// <remarks>
    ///   The path-insertion form of RFC 9728 §3.1 is what this server advertises
    ///   in its challenge, and what a client that builds the URL itself arrives
    ///   at. The bare well-known path answers too: clients fall back to it, and
    ///   it is the only form a resource that is just an origin has. Both are
    ///   derived from the configured resource rather than assuming the endpoint
    ///   is mounted at "/mcp".
    ///
    ///   The verb is not looked at here: only a GET asks for the document, and
    ///   that is the caller's to check.
    /// </remarks>
    function IsProtectedResourceMetadataUrl(const AUrl: string): Boolean;

    /// <summary>
    ///   True when AUrl asks for the local authorization server metadata proxy,
    ///   in any of the three forms a client may look for it under.
    /// </summary>
    function IsMetadataProxyUrl(const AUrl: string): Boolean;

    /// <summary>
    ///   Compares two issuer identifiers. The trailing slash is not part of the
    ///   identity: authorization servers are inconsistent about it between their
    ///   discovery URL and the "iss" they mint.
    /// </summary>
    class function SameIssuer(const A, B: string): Boolean; static;

    /// <summary>
    ///   Compares two URLs the way the URI they are decides: the scheme and the
    ///   authority case-insensitively (RFC 3986 §3.1 and §3.2.2 define them that way),
    ///   everything after them exactly. A trailing slash is ignored.
    /// </summary>
    /// <remarks>
    ///   Used for both issuer and audience comparison, which are identity checks: two
    ///   paths differing only in case are two different resources, and folding them
    ///   together would let a token minted for one be spent at the other.
    /// </remarks>
    class function SameUri(const A, B: string): Boolean; static;

    /// <summary>
    ///   Whether a URL points at this machine, where plain HTTP is a normal thing to be
    ///   doing while developing.
    /// </summary>
    class function IsLoopbackUrl(const AUrl: string): Boolean; static;

    /// <summary>
    ///   Whether AUrl is an absolute URL: one TURI can parse, carrying both a scheme
    ///   and a host. AReason says what was wrong with it when it is not.
    /// </summary>
    /// <remarks>
    ///   Every URL this configuration holds is built on rather than merely stored -
    ///   the resource becomes a metadata URL, a proxy URL and an audience - so one
    ///   that cannot be parsed is a startup error and not a request-time surprise.
    /// </remarks>
    class function IsAbsoluteUrl(const AUrl: string; out AReason: string): Boolean; static;

    /// <summary>
    ///   Whether AValue is a single RFC 6749 section 3.3 scope token: one or more
    ///   visible ASCII characters other than space, double quote and backslash.
    /// </summary>
    class function IsScopeToken(const AValue: string): Boolean; static;

    /// <summary>
    ///   The authorization server whose published keys verify a token issued by
    ///   AIssuer: AIssuer itself when it is one of the configured authorization
    ///   servers, the first configured one otherwise.
    /// </summary>
    /// <remarks>
    ///   Declaring a trusted issuer widens which "iss" is accepted; it must never
    ///   redirect this server to fetch signing keys from a URL it was never configured
    ///   with. So an issuer added through AddTrustedIssuer is verified with the keys of
    ///   the authorization server that was configured, not with keys fetched from
    ///   itself.
    /// </remarks>
    function KeySourceFor(const AIssuer: string): string;

    property Realm: string read FRealm;
    property Resource: string read FResource;
    property AuthorizationServers: TArray<string> read FAuthorizationServers;
    property ScopesSupported: TArray<string> read FScopesSupported;
    /// <summary>
    ///   URL of this resource's metadata document, in the path-insertion form of
    ///   RFC 9728 §3.1: the well-known segment goes between the authority and the
    ///   resource's own path rather than replacing it, so a resource of
    ///   "https://host/mcp" publishes at
    ///   "https://host/.well-known/oauth-protected-resource/mcp".
    /// </summary>
    /// <remarks>
    ///   The path matters: it is what lets two MCP servers on one origin, mounted at
    ///   different paths, each have their own document instead of overwriting a shared
    ///   one. A client that builds this URL itself, rather than reading it from the
    ///   challenge, arrives at the same place.
    /// </remarks>
    property ResourceMetadata: string read GetResourceMetadata;

    /// <summary>
    ///   Path component of the resource URL, without a trailing slash, and empty when
    ///   the resource is just an origin. This is the suffix RFC 9728 §3.1 appends to
    ///   the well-known segment.
    /// </summary>
    property ResourcePath: string read GetResourcePath;
    property MetadataProxyUpstream: string read FMetadataProxyUpstream;
    property MetadataProxyUrl: string read GetMetadataProxyUrl;
    property MetadataProxyEnabled: Boolean read GetMetadataProxyEnabled;

    /// <summary>
    ///   Issuers whose tokens are accepted, matched against the "iss" claim.
    /// </summary>
    /// <remarks>
    ///   This is deliberately not AuthorizationServers. With the metadata proxy enabled,
    ///   AuthorizationServers advertises the local proxy URL - that is what clients must
    ///   discover - while tokens keep being issued by, and carry the "iss" of, the
    ///   upstream authorization server. Anything added with AddTrustedIssuer is appended
    ///   to that, for the authorization servers whose "iss" is not the URL their metadata
    ///   was discovered from.
    /// </remarks>
    property TrustedIssuers: TArray<string> read GetTrustedIssuers;

    /// <summary>Class used to validate bearer tokens, nil when none was registered.</summary>
    property TokenValidatorClass: TClass read FTokenValidatorClass;

    /// <summary>
    ///   Value the "aud" claim must contain: what SetAudience was given, or the
    ///   resource URL. The fallback lives here, and not in every validator, so that
    ///   the rule cannot be reimplemented differently by each of them.
    /// </summary>
    /// <summary>
    ///   The first accepted audience - the one SetAudience set, or the resource URL.
    ///   Audiences is what a validator should read; this stays for the single-value
    ///   case, which is nearly every server.
    /// </summary>
    property Audience: string read GetAudience;

    /// <summary>
    ///   Every value the "aud" claim of a token may contain. Never empty: with nothing
    ///   configured it is the resource URL, which is what RFC 8707 puts there.
    /// </summary>
    property Audiences: TArray<string> read GetAudiences;

    /// <summary>Scopes a token must all carry, else "insufficient_scope".</summary>
    property RequiredScopes: TArray<string> read FRequiredScopes;

    /// <summary>Tolerance applied to the "exp" and "nbf" claims, in seconds.</summary>
    property ClockSkewSeconds: Integer read FClockSkewSeconds;

    /// <summary>
    ///   The key cache lifetime this configuration asks of its metadata provider.
    ///   What a provider actually uses is its own - one installed with a TTL of its
    ///   own keeps it unless SetKeyCacheTTL was called.
    /// </summary>
    property KeyCacheTTL: Integer read FKeyCacheTTL;

    /// <summary>
    ///   Shared, thread-safe source of the authorization server metadata and public
    ///   keys, owned by this configuration.
    /// </summary>
    property MetadataProvider: IOAuthMetadataProvider read GetMetadataProvider;

    /// <summary>
    ///   The upstream metadata documents the metadata proxy republishes, owned by
    ///   this configuration: one cache per server.
    /// </summary>
    property ProxyCache: TOAuthMetadataProxyCache read FProxyCache;

    /// <summary>
    ///   The store the OAuth caches use; nil while they are in process.
    /// </summary>
    property Store: IKeyValue read FStore;

    constructor Create(AApp: IJRPCApplication); override;
    destructor Destroy; override;
  end;


  [Implements(IAuthTokenConfig)]
  TAuthTokenConfig = class(TJRPCConfiguration, IAuthTokenConfig)
  private
    FToken: string;
    FLocation: TAuthTokenLocation;
    FCustomHeader: string;
    FValidator: TAuthTokenValidatorFunc;
    FValidatorClass: TClass;
    function GetEnabled: Boolean;
    function GetHasValidator: Boolean;
    function ValidateWithClass(AContext: TJRPCContext; const AToken: string;
      AIdentity: TMCPAccessToken): Boolean;

    /// <summary>
    ///   Puts in the middleware performing the check, once: called by whatever turns
    ///   the check on.
    /// </summary>
    procedure RegisterMiddleware;
  public
    function SetToken(const AToken: string): IAuthTokenConfig;
    function SetTokenValidator(const AValidator: TAuthTokenValidatorFunc): IAuthTokenConfig;
    function SetTokenValidatorClass(AClass: TClass): IAuthTokenConfig;
    function SetTokenLocation(ALocation: TAuthTokenLocation): IAuthTokenConfig;
    function SetTokenCustomHeader(const ACustomHeader: string): IAuthTokenConfig;

    function ApplyConfig: IJRPCApplication; override;

    /// <summary>
    ///   Whether AToken is accepted: by the registered validator when there is one,
    ///   by comparison with Token otherwise. An empty token is never accepted.
    /// </summary>
    /// <remarks>Exceptions raised by a validator are propagated to the caller.</remarks>
    function Validate(AContext: TJRPCContext; const AToken: string;
      AIdentity: TMCPAccessToken): Boolean;

    /// <summary>
    ///   Compares the full length of both strings regardless of where they first differ,
    ///   so the running time does not leak how many leading characters of a guessed
    ///   token matched (a classic side channel for '&lt;&gt;' / early-exit comparisons).
    /// </summary>
    class function ConstantTimeEquals(const A, B: string): Boolean; static;

    /// <summary>Whether token authentication is enforced at all.</summary>
    property Enabled: Boolean read GetEnabled;
    property HasValidator: Boolean read GetHasValidator;
    property Token: string read FToken write FToken;
    property Location: TAuthTokenLocation read FLocation write FLocation;
    property CustomHeader: string read FCustomHeader write FCustomHeader;
  end;

implementation

uses
  Logify,
  Neon.Core.Utils,
  MCPConnect.JRPC.Middleware,
  // Only for the ITokenValidator type check in SetTokenValidatorClass. It lives in
  // the implementation on purpose: MCPConnect.Security.Token uses this unit in its
  // interface, and the dependency between the two must stay one-way up there.
  MCPConnect.Security.Token,
  // Same reasoning: these reach the transport, which reaches this unit, so the
  // dependency on them stays down here.
  MCPConnect.MCP.Middleware.Default,
  MCPConnect.MCP.Middleware.OAuth,
  // For the half of the storage wiring this side does (PullStore);
  // MCPConnect.Configuration.Storage reaches back here for the other half
  MCPConnect.Configuration.Storage,
  MCPConnect.Storage;

{ TAuthTokenConfig }

procedure TAuthTokenConfig.RegisterMiddleware;
var
  LMiddleware: TMiddlewareList;
begin
  // A token or a validator is what turns the check on, so setting one is what puts
  // in the middleware that performs it - once. Where the token is read from is
  // SetTokenLocation's business, and it is read at request time, so the order of
  // the calls does not matter. Taking the check out again, or moving it, is done
  // on Server.Middleware like for any other middleware.
  LMiddleware := Application.GetMiddlewareList as TMiddlewareList;
  if not Assigned(LMiddleware) or LMiddleware.Contains(TAuthTokenMiddleware) then
    Exit;

  LMiddleware.Add(TAuthTokenMiddleware);
end;

function TAuthTokenConfig.SetToken(
  const AToken: string): IAuthTokenConfig;
begin
  FToken := AToken;
  Result := Self;
  RegisterMiddleware;
end;

function TAuthTokenConfig.SetTokenValidator(
  const AValidator: TAuthTokenValidatorFunc): IAuthTokenConfig;
begin
  FValidator := AValidator;
  FValidatorClass := nil;
  Result := Self;

  if Assigned(AValidator) then
    RegisterMiddleware;
end;

function TAuthTokenConfig.SetTokenValidatorClass(AClass: TClass): IAuthTokenConfig;
begin
  // The class reference is untyped, so what the compiler cannot guarantee is
  // checked here instead - at startup, rather than on the first request.
  if Assigned(AClass) and (AClass.GetInterfaceEntry(IAuthTokenValidator) = nil) then
    raise EJRPCException.CreateFmt(SAuthTokenValidatorClassInvalidFmt, [AClass.ClassName]);

  FValidatorClass := AClass;
  FValidator := nil;
  Result := Self;

  if Assigned(AClass) then
    RegisterMiddleware;
end;

function TAuthTokenConfig.ApplyConfig: IJRPCApplication;
begin
  Result := inherited ApplyConfig;

  if not Enabled then
    Exit;

  // Without a name every request would be rejected, with nothing saying why.
  if (FLocation in [TAuthTokenLocation.Cookie, TAuthTokenLocation.Header]) and (FCustomHeader = '') then
    raise EJRPCException.Create(SAuthTokenNameRequired);

  if HasValidator and (FToken <> '') then
    Logger.LogWarning(SAuthTokenStaticIgnoredWarning);
end;

function TAuthTokenConfig.Validate(AContext: TJRPCContext; const AToken: string;
  AIdentity: TMCPAccessToken): Boolean;
begin
  if AToken = '' then
    Exit(False);

  if Assigned(FValidator) then
    Result := FValidator(AContext, AToken, AIdentity)
  else if Assigned(FValidatorClass) then
    Result := ValidateWithClass(AContext, AToken, AIdentity)
  else
    // The static token is a gate, not an identity: everybody holding it is
    // the same caller, so it leaves Authenticated alone
    Exit(ConstantTimeEquals(AToken, FToken));

  // A validator tells callers apart (or may), so the token it accepts is an
  // identity
  if Result and Assigned(AIdentity) then
    AIdentity.Authenticated := True;
end;

function TAuthTokenConfig.ValidateWithClass(AContext: TJRPCContext;
  const AToken: string; AIdentity: TMCPAccessToken): Boolean;
var
  LInstance: TObject;
  LValidator: IAuthTokenValidator;
begin
  LInstance := TRttiUtils.CreateInstance(FValidatorClass);
  if not Supports(LInstance, IAuthTokenValidator, LValidator) then
  begin
    LInstance.Free;
    Exit(False);
  end;

  // LValidator is the only reference held: the instance is released on exit.
  Result := LValidator.Validate(AContext, AToken, AIdentity);
end;

class function TAuthTokenConfig.ConstantTimeEquals(const A, B: string): Boolean;
var
  I, LMaxLen: Integer;
  LDiff: Integer;
  LCharA, LCharB: Word;
begin
  LMaxLen := Length(A);
  if Length(B) > LMaxLen then
    LMaxLen := Length(B);

  LDiff := Length(A) xor Length(B);
  for I := 1 to LMaxLen do
  begin
    if I <= Length(A) then LCharA := Word(A[I]) else LCharA := 0;
    if I <= Length(B) then LCharB := Word(B[I]) else LCharB := 0;
    LDiff := LDiff or (LCharA xor LCharB);
  end;

  Result := LDiff = 0;
end;

function TAuthTokenConfig.GetEnabled: Boolean;
begin
  Result := HasValidator or (FToken <> '');
end;

function TAuthTokenConfig.GetHasValidator: Boolean;
begin
  Result := Assigned(FValidator) or Assigned(FValidatorClass);
end;

function TAuthTokenConfig.SetTokenCustomHeader(
  const ACustomHeader: string): IAuthTokenConfig;
begin
  FCustomHeader := ACustomHeader;
  Result := Self;
end;

function TAuthTokenConfig.SetTokenLocation(
  ALocation: TAuthTokenLocation): IAuthTokenConfig;
begin
  FLocation := ALocation;
  Result := Self;
end;

{ TOAuthConfig }

function TOAuthConfig.AddAuthorizationServer(
  const AAuthorizationServer: string): IOAuthConfig;
var
  LMiddleware: TMiddlewareList;
  LReason: string;
begin
  Result := Self;

  // Ignored rather than registered, the way AddTrustedIssuer already treats one: an
  // empty entry is enough to turn enforcement on - the count is what does that - while
  // naming a server nothing could ever discover, so the server would start and refuse
  // every request. Usually an environment variable that was not set.
  if AAuthorizationServer.Trim = '' then
    Exit;

  if not IsAbsoluteUrl(AAuthorizationServer, LReason) then
    raise EJRPCException.CreateFmt(SOAuthAuthServerInvalidFmt,
      [AAuthorizationServer, LReason]);

  // The trailing slash is not part of the issuer's identity (SameIssuer folds it), but
  // a client comparing the advertised "authorization_servers" entry against the
  // authorization server's "issuer" (RFC 8414 §3.3) compares exactly: Keycloak, for
  // one, publishes the realm issuer without it. Storing the trimmed form keeps the two
  // identical however the value was spelled here.
  FAuthorizationServers := FAuthorizationServers + [AAuthorizationServer.Trim.TrimRight(['/'])];

  // An authorization server is what turns OAuth on - everything else here
  // (resource, validator, proxy) configures an enforcement that without one
  // does not run at all, which is what ApplyConfig warns about - so this is
  // where the middleware enforcing it is registered, once.
  LMiddleware := Application.GetMiddlewareList as TMiddlewareList;
  if not Assigned(LMiddleware) or LMiddleware.Contains(TOAuthMiddleware) then
    Exit;

  LMiddleware.Add(TOAuthMiddleware);
end;

function TOAuthConfig.AddScopesSupported(
  const AScopesSupported: string): IOAuthConfig;
begin
  // A space-delimited list is the plausible mistake here, since that is how scopes
  // travel everywhere else in OAuth. It would be advertised as one scope of that
  // name, which no authorization server can grant.
  if not IsScopeToken(AScopesSupported.Trim) then
    raise EJRPCException.CreateFmt(SOAuthScopeInvalidFmt, [AScopesSupported]);

  FScopesSupported := FScopesSupported + [AScopesSupported.Trim];
  Result := Self;
end;

constructor TOAuthConfig.Create(AApp: IJRPCApplication);
begin
  inherited;
  FRealm := DefaultRealm;
  FAuthorizationServers := [];
  FScopesSupported := [];
  FAudiences := [];
  FRequiredScopes := [];
  FExtraTrustedIssuers := [];
  FTokenValidatorClass := nil;
  FClockSkewSeconds := DefaultClockSkew;

  // The default the provider below starts at, reported rather than imposed: until
  // SetKeyCacheTTL is called this configuration asks nothing of any provider.
  FKeyCacheTTL := OAUTH_KEYS_TTL_DEFAULT;
  FKeyCacheTTLConfigured := False;

  // Built here, and not on first use (simple and thread-safe)
  FMetadataProvider := TOAuthMetadataProvider.Create;
  FMetadataProviderExplicit := False;
  FProxyCache := TOAuthMetadataProxyCache.Create;
end;

destructor TOAuthConfig.Destroy;
begin
  FProxyCache.Free;
  inherited;
end;

procedure TOAuthConfig.ConnectStore(const AStore: IKeyValue);
var
  LOld: TOAuthMetadataProxyCache;
  LOldSettings: IOAuthCacheableMetadataProvider;
  LProvider: IOAuthCacheableMetadataProvider;
begin
  if not Assigned(AStore) or (FStore = AStore) then
    Exit;

  FStore := AStore;

  LOld := FProxyCache;
  FProxyCache := TOAuthMetadataProxyCache.Create(AStore, LOld.TTLSeconds);
  LOld.Free;

  // An application that installed its own provider keeps it, store or not: it
  // chose where its caches live
  if FMetadataProviderExplicit then
  begin
    Logger.LogDebug('OAuth: the metadata provider installed with SetMetadataProvider is kept; ' +
      'its caches do not move to the store');
    Exit;
  end;

  // Same settings as the provider it replaces: they may have been tuned through
  // MetadataProvider before storage arrived
  LProvider := TOAuthMetadataProvider.Create(AStore);
  if Supports(FMetadataProvider, IOAuthCacheableMetadataProvider, LOldSettings) then
  begin
    LProvider.MetadataTTL := LOldSettings.MetadataTTL;
    LProvider.KeysTTL := LOldSettings.KeysTTL;
    LProvider.KeysRefreshInterval := LOldSettings.KeysRefreshInterval;
    LProvider.RequestTimeout := LOldSettings.RequestTimeout;
  end;

  FMetadataProvider := LProvider;
  ApplyKeyCacheTTL;
end;

procedure TOAuthConfig.PullStore;
var
  LConfig: TJRPCConfiguration;
begin
  // GetConfigurations, not Configure<IStorageConfig>: asking for a configuration
  // creates it, and one nobody configured must not appear because OAuth looked.
  // Storage is assigned only once the storage configuration built it, which is
  // a firmer "applied" than IsApplied, set before ApplyConfig even runs.
  for LConfig in Application.GetConfigurations do
    if (LConfig is TStorageConfig) and (TStorageConfig(LConfig).Storage <> nil) then
      ConnectStore(TStorageConfig(LConfig).Storage.Store);
end;

procedure TOAuthConfig.ClearProxyCache;
begin
  FProxyCache.Clear;
end;

function TOAuthConfig.ApplyConfig: IJRPCApplication;

  // Plain HTTP is what a developer runs on localhost, so only say something when the
  // host is not one - a warning that fires on every dev machine is a warning nobody
  // reads by the time it matters.
  procedure WarnIfInsecure(const AUrl: string);
  begin
    if AUrl = '' then
      Exit;

    if AUrl.StartsWith('http://', True) and not IsLoopbackUrl(AUrl) then
      Logger.LogWarning(SOAuthInsecureUrlWarningFmt, [AUrl]);
  end;

var
  LUrl, LReason: string;
begin
  Result := inherited ApplyConfig;

  // Before anything that can refuse the configuration: whether the caches go to
  // the store does not depend on it, and the storage side has already looked
  PullStore;

  if Length(AuthorizationServers) = 0 then
  begin
    if (Resource <> '') or Assigned(TokenValidatorClass) then
      raise EJRPCException.Create(SOAuthNoAuthServerRequired);
    Exit;
  end;

  // Fail here rather than on the first request. Without a resource there is no
  // ResourceMetadata to put in a challenge - it raises, and the generic handler turns
  // that into a 500 - and no Audience either, so every token would be rejected. Both
  // are certain, so there is nothing to be gained by starting.
  if Resource = '' then
    raise EJRPCException.Create(SOAuthResourceRequired);

  // Parsed once, here, rather than on the first request that needs it: ResourceMetadata
  // and MetadataProxyUrl are both built through TURI.Create(Resource), so a value TURI
  // cannot read becomes a 500 raised from inside the handler writing a 401 - at the
  // worst moment, and with nothing in it pointing back at the line that set it.
  if not IsAbsoluteUrl(Resource, LReason) then
    raise EJRPCException.CreateFmt(SOAuthResourceInvalidFmt, [Resource, LReason]);

  if not Assigned(TokenValidatorClass) then
    Logger.LogWarning(SOAuthNoValidatorWarning);

  WarnIfInsecure(Resource);
  WarnIfInsecure(MetadataProxyUpstream);
  for LUrl in AuthorizationServers do
    WarnIfInsecure(LUrl);

  // Once, at startup, rather than left to be discovered halfway through an authorization
  // flow: the failure it causes surfaces in the client, after a redirect, as an issuer
  // mismatch with nothing in this server's log to connect it to.
  if MetadataProxyEnabled then
    Logger.LogWarning(SOAuthMetadataProxyWarning);
end;

function TOAuthConfig.GetResourceMetadata: string;
begin
  // EJRPCException rather than a bare one: this is reached from a request, where the
  // JSON-RPC layer is what decides how an exception is reported. ApplyConfig makes it
  // unreachable on a server that started, which is where the real answer to it is.
  if FResource = '' then
    raise EJRPCException.Create(SOAuthResourceNotSpecified);

  var LURI := TURI.Create(FResource);

  // RFC 9728 §3.1 inserts the well-known segment between the authority and the
  // resource's path; it does not replace the path. Dropping it would publish every
  // server on an origin at the same URL, so the last one deployed would answer for
  // all of them - with its own "resource" value, which a client is required to check.
  LURI.Path := ProtectedResourcePath + ResourcePath;

  Result := LURI.ToString;
end;

function TOAuthConfig.GetResourcePath: string;
begin
  if FResource = '' then
    Exit('');

  // TURI reports a resource with no path as '' or '/', and both mean "no suffix".
  // Trimming the trailing slash covers them and the "https://host/mcp/" spelling
  // alike, so the same resource written either way publishes at one URL.
  Result := TURI.Create(FResource).Path.TrimRight(['/']);
end;

function TOAuthConfig.GetMetadataProxyUrl: string;
begin
  if FResource = '' then
    raise EJRPCException.Create(SOAuthResourceNotSpecified);

  var LURI := TURI.Create(FResource);
  LURI.Path := MetadataProxyPath;

  Result := LURI.ToString;
end;

function TOAuthConfig.GetMetadataProxyEnabled: Boolean;
begin
  Result := FMetadataProxyUpstream <> '';
end;

function TOAuthConfig.EnableMetadataProxy(
  const AUpstreamIssuer: string): IOAuthConfig;
begin
  FMetadataProxyUpstream := AUpstreamIssuer;
  AddAuthorizationServer(GetMetadataProxyUrl);
  Result := Self;
end;

function TOAuthConfig.SetRealm(const ARealm: string): IOAuthConfig;
begin
  FRealm := ARealm;
  Result := Self;
end;

function TOAuthConfig.SetResource(const AUrl: string): IOAuthConfig;
begin
  FResource := AUrl;
  Result := Self;
end;

/// <summary>
///   Whether a validator class declares that it verifies token signatures. A class
///   that implements ITokenValidator without deriving from TTokenValidatorBase makes
///   no such declaration, and is taken at its word rather than warned about.
/// </summary>
function ValidatorVerifiesSignature(AClass: TClass): Boolean;
begin
  if not AClass.InheritsFrom(TTokenValidatorBase) then
    Exit(True);

  Result := TTokenValidatorBaseClass(AClass).VerifiesSignature;
end;

function TOAuthConfig.SetTokenValidatorClass(AClass: TClass): IOAuthConfig;
begin
  // The class reference is untyped, so what the compiler used to guarantee is
  // checked here instead - at startup, rather than on the first request.
  if Assigned(AClass) and (AClass.GetInterfaceEntry(ITokenValidator) = nil) then
    raise EJRPCException.CreateFmt(SOAuthValidatorClassInvalidFmt, [AClass.ClassName]);

  FTokenValidatorClass := AClass;

  // Said once, at startup, about the two ways of running without proof of who is
  // calling. The second is the quiet one: TClaimsTokenValidator does check issuer,
  // audience and expiry, so registering it looks like a complete configuration.
  if Assigned(AClass) then
    if AClass.InheritsFrom(TDecodeOnlyTokenValidator) then
      Logger.LogWarning(SOAuthDecodeOnlyValidatorWarning)
    else if not ValidatorVerifiesSignature(AClass) then
      Logger.LogWarning(SOAuthUnverifiedSignatureWarningFmt, [AClass.ClassName]);

  Result := Self;
end;

function TOAuthConfig.SetMetadataProvider(const AProvider: IOAuthMetadataProvider): IOAuthConfig;
begin
  // Ignored when nil: a validator must always find a provider in the configuration.
  if Assigned(AProvider) then
  begin
    FMetadataProvider := AProvider;
    FMetadataProviderExplicit := True;
    ApplyKeyCacheTTL;
  end;

  Result := Self;
end;

function TOAuthConfig.SetAudience(const AAudience: string): IOAuthConfig;
begin
  // Replaces rather than adds, which is what a setter says. An empty value clears
  // the list back to the resource URL, as it did when there was one value to clear.
  if AAudience.Trim = '' then
    FAudiences := []
  else
    FAudiences := [AAudience.Trim];

  Result := Self;
end;

function TOAuthConfig.AddAudience(const AAudience: string): IOAuthConfig;
begin
  if AAudience.Trim <> '' then
    FAudiences := FAudiences + [AAudience.Trim];

  Result := Self;
end;

function TOAuthConfig.AddRequiredScope(const AScope: string): IOAuthConfig;
begin
  // The same rule as AddScopesSupported, and here it costs more: a required scope no
  // token can carry rejects every request with "insufficient_scope".
  if not IsScopeToken(AScope.Trim) then
    raise EJRPCException.CreateFmt(SOAuthScopeInvalidFmt, [AScope]);

  FRequiredScopes := FRequiredScopes + [AScope.Trim];
  Result := Self;
end;

function TOAuthConfig.SetClockSkew(ASeconds: Integer): IOAuthConfig;
begin
  // A negative tolerance is not a stricter server, it is a mistake: it moves "exp"
  // earlier and "nbf" later, rejecting tokens both endpoints consider current, and
  // whoever wrote it meant to widen the window rather than narrow it.
  if ASeconds < 0 then
    raise EJRPCException.CreateFmt(SOAuthClockSkewInvalidFmt, [ASeconds]);

  FClockSkewSeconds := ASeconds;
  Result := Self;
end;

procedure TOAuthConfig.ApplyKeyCacheTTL;
var
  LSettings: IOAuthCacheableMetadataProvider;
begin
  // Only what this configuration was actually asked for travels: a provider built and
  // tuned by the caller keeps its own lifetime, and installing it must not quietly
  // reset that to our default.
  if not FKeyCacheTTLConfigured then
    Exit;

  if Supports(FMetadataProvider, IOAuthCacheableMetadataProvider, LSettings) then
    LSettings.KeysTTL := FKeyCacheTTL;
end;

function TOAuthConfig.SetKeyCacheTTL(ASeconds: Integer): IOAuthConfig;
begin
  // TOAuthMetadataProvider.IsExpired asks whether the entry is at least TTL seconds
  // old, so zero and below are expired on arrival: the JWKS would be fetched again
  // for every token validated, which is how a server gets itself rate-limited by its
  // own identity provider.
  if ASeconds <= 0 then
    raise EJRPCException.CreateFmt(SOAuthKeyCacheTTLInvalidFmt, [ASeconds]);

  FKeyCacheTTL := ASeconds;
  FKeyCacheTTLConfigured := True;

  // Told to the provider installed now, and to any installed later: the two calls
  // used to work in one order only, and silently in the other.
  ApplyKeyCacheTTL;

  Result := Self;
end;

function TOAuthConfig.AddTrustedIssuer(const AIssuer: string): IOAuthConfig;
begin
  if AIssuer.Trim <> '' then
    FExtraTrustedIssuers := FExtraTrustedIssuers + [AIssuer.Trim];

  Result := Self;
end;

function TOAuthConfig.IsProtectedResourceMetadataUrl(const AUrl: string): Boolean;
begin
  Result :=
    SameText(AUrl, ProtectedResourcePath + ResourcePath) or
    SameText(AUrl, ProtectedResourcePath);
end;

function TOAuthConfig.IsMetadataProxyUrl(const AUrl: string): Boolean;
begin
  Result :=
    SameText(AUrl, '/.well-known/oauth-authorization-server' + MetadataProxyPath) or
    SameText(AUrl, '/.well-known/openid-configuration' + MetadataProxyPath) or
    SameText(AUrl, MetadataProxyPath + '/.well-known/openid-configuration');
end;

class function TOAuthConfig.SameIssuer(const A, B: string): Boolean;
begin
  Result := SameUri(A, B);
end;

class function TOAuthConfig.SameUri(const A, B: string): Boolean;

  // An absolute URL is "scheme://authority" followed by the rest. Split by hand: TURI
  // would reassemble a default port into the authority, which changes what is being
  // compared.
  procedure Split(const AValue: string; out AAuthority, ARest: string);
  var
    LSchemeEnd, LRestStart: Integer;
  begin
    LSchemeEnd := AValue.IndexOf('://');
    if LSchemeEnd >= 0 then
      LRestStart := AValue.IndexOf('/', LSchemeEnd + 3)
    else
      LRestStart := AValue.IndexOf('/');

    if LRestStart >= 0 then
    begin
      AAuthority := AValue.Substring(0, LRestStart);
      ARest := AValue.Substring(LRestStart);
    end
    else
    begin
      AAuthority := AValue;
      ARest := '';
    end;
  end;

var
  LAuthorityA, LRestA, LAuthorityB, LRestB: string;
begin
  Split(A.Trim.TrimRight(['/']), LAuthorityA, LRestA);
  Split(B.Trim.TrimRight(['/']), LAuthorityB, LRestB);

  Result := SameText(LAuthorityA, LAuthorityB) and (LRestA = LRestB);
end;

class function TOAuthConfig.IsAbsoluteUrl(const AUrl: string;
  out AReason: string): Boolean;
var
  LUri: TURI;
begin
  AReason := '';

  if AUrl.Trim = '' then
  begin
    AReason := 'it is empty';
    Exit(False);
  end;

  try
    LUri := TURI.Create(AUrl);
  except
    // TURI is the parser every other use of this URL goes through, so whether it can
    // read the value is the question worth asking - not whether it looks like a URL.
    on E: Exception do
    begin
      AReason := E.Message;
      Exit(False);
    end;
  end;

  if LUri.Scheme = '' then
    AReason := 'it has no scheme'
  else if LUri.Host = '' then
    AReason := 'it has no host';

  Result := AReason = '';
end;

class function TOAuthConfig.IsScopeToken(const AValue: string): Boolean;
var
  LChar: Char;
begin
  if AValue = '' then
    Exit(False);

  // The charset RFC 6749 section 3.3 defines: %x21 / %x23-5B / %x5D-7E. A space is
  // what separates two scopes, so one inside a value means two scopes arrived where
  // the API takes one; the quote and the backslash are excluded because a scope is
  // also sent inside the quoted-string of a WWW-Authenticate challenge.
  for LChar in AValue do
    if (LChar < #$21) or (LChar > #$7E) or (LChar = '"') or (LChar = '\') then
      Exit(False);

  Result := True;
end;

class function TOAuthConfig.IsLoopbackUrl(const AUrl: string): Boolean;
var
  LHost: string;
begin
  try
    LHost := TURI.Create(AUrl).Host;
  except
    // A URL this server cannot even parse is not one to stay quiet about.
    on Exception do
      Exit(False);
  end;

  Result := SameText(LHost, 'localhost') or (LHost = '127.0.0.1') or (LHost = '::1');
end;

function TOAuthConfig.GetDiscoveryIssuers: TArray<string>;
begin
  // With the metadata proxy enabled, AuthorizationServers holds this server's own
  // proxy URL, while tokens are issued by - and carry the "iss" of - the upstream
  // authorization server.
  if MetadataProxyEnabled then
    Result := [MetadataProxyUpstream]
  else
    Result := AuthorizationServers;
end;

function TOAuthConfig.GetTrustedIssuers: TArray<string>;

  function AlreadyListed(const AValues: TArray<string>; const AValue: string): Boolean;
  var
    LValue: string;
  begin
    for LValue in AValues do
      if SameIssuer(LValue, AValue) then
        Exit(True);

    Result := False;
  end;

var
  LIssuer: string;
begin
  Result := GetDiscoveryIssuers;

  // Explicitly declared issuers widen that list rather than replacing it: an
  // authorization server can mint an "iss" that is not the URL its metadata was
  // discovered from, and both remain valid.
  for LIssuer in FExtraTrustedIssuers do
    if not AlreadyListed(Result, LIssuer) then
      Result := Result + [LIssuer];
end;

function TOAuthConfig.KeySourceFor(const AIssuer: string): string;
var
  LDiscovery: TArray<string>;
  LCandidate: string;
begin
  LDiscovery := GetDiscoveryIssuers;

  for LCandidate in LDiscovery do
    if SameIssuer(LCandidate, AIssuer) then
      Exit(LCandidate);

  // An issuer that is not one of the configured authorization servers - one declared
  // through AddTrustedIssuer - is verified with the keys of the authorization server
  // that was configured, never with keys fetched from the issuer itself.
  if Length(LDiscovery) > 0 then
    Result := LDiscovery[0]
  else
    Result := '';
end;

function TOAuthConfig.GetAudiences: TArray<string>;
begin
  // The resource URL is what RFC 8707 resource indicators put in "aud", so it is the
  // right default and the setters are only needed when an authorization server mints
  // something else - or when this server answers under more than one identifier.
  if Length(FAudiences) > 0 then
    Result := FAudiences
  else
    Result := [Resource];
end;

function TOAuthConfig.GetAudience: string;
begin
  Result := Audiences[0];
end;

function TOAuthConfig.GetMetadataProvider: IOAuthMetadataProvider;
begin
  Result := FMetadataProvider;
end;

initialization
  TJRPCConfigClassRegistry.Instance.RegisterConfigClass(TAuthTokenConfig);
  TJRPCConfigClassRegistry.Instance.RegisterConfigClass(TOAuthConfig);

end.
