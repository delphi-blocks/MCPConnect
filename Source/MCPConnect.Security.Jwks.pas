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
unit MCPConnect.Security.Jwks;

interface

uses
  System.SysUtils, System.Classes, System.JSON, System.SyncObjs,
  System.Generics.Collections,

  Neon.Core.Attributes,

  WalKey.Core;

{$SCOPEDENUMS ON}

const
  /// <summary>Default lifetime of a cached authorization server metadata document (24 hours).</summary>
  OAUTH_METADATA_TTL_DEFAULT = 24 * 60 * 60;

  /// <summary>Default lifetime of a cached JWKS document (1 hour).</summary>
  OAUTH_KEYS_TTL_DEFAULT = 60 * 60;

  /// <summary>
  ///   Minimum interval between two out-of-band JWKS refreshes for the same issuer,
  ///   i.e. refreshes triggered by an unknown key id rather than by TTL expiry.
  /// </summary>
  OAUTH_KEYS_REFRESH_INTERVAL_DEFAULT = 5 * 60;

  /// <summary>Connection and response timeout for metadata/JWKS requests, in milliseconds.</summary>
  OAUTH_METADATA_TIMEOUT_DEFAULT = 10000;

  /// <summary>Well-known segment of the RFC 8414 authorization server metadata document.</summary>
  OAUTH_AS_METADATA_PATH = '/.well-known/oauth-authorization-server';

  /// <summary>Well-known segment of the OpenID Connect Discovery document.</summary>
  OAUTH_DISCOVERY_PATH = '/.well-known/openid-configuration';

  /// <summary>
  ///   How long the metadata proxy keeps an upstream document, in seconds. Also
  ///   the max-age it tells clients, so the two copies go stale together.
  /// </summary>
  OAUTH_PROXY_CACHE_TTL = 300;

  /// <summary>
  ///   How many upstream documents an in-process proxy cache holds at once. One
  ///   per proxying configuration, so this is a safety net: past it the stale
  ///   entries go first, then the oldest. A store-backed cache is bounded by the
  ///   TTL instead.
  /// </summary>
  OAUTH_PROXY_CACHE_MAX_ENTRIES = 16;

  /// <summary>
  ///   The version of what the shared caches write into a store. A value of
  ///   another version reads as a miss, so a format change never needs a
  ///   migration: the old entries are refetched and leave by TTL.
  /// </summary>
  OAUTH_STORE_FORMAT = 1;

  /// <summary>
  ///   The longest normalized issuer kept verbatim as a store key; a longer one
  ///   is stored as 'h_' and its SHA-256.
  /// </summary>
  OAUTH_STORE_KEY_MAX_LENGTH = 200;

resourcestring
  SOAuthIssuerRequired = 'An issuer URL is required to retrieve the authorization server metadata';
  SOAuthMetadataFetchFailedFmt = 'Cannot retrieve the authorization server metadata from "%s": %s';
  SOAuthMetadataInvalidFmt = 'The document retrieved from "%s" is not a valid metadata document';
  SOAuthIssuerMismatchFmt = 'The document retrieved from "%s" declares the issuer "%s": ' +
    'metadata is only usable when published by the issuer it was requested for';
  SOAuthJwksUriMissingFmt = 'The metadata document of "%s" does not declare a "jwks_uri"';
  SOAuthKeysFetchFailedFmt = 'Cannot retrieve the JSON Web Key Set from "%s": %s';
  SOAuthMetadataNotFoundFmt = 'No usable authorization server metadata for "%s". Tried: %s';

type
  /// <summary>
  ///   Exception raised when the authorization server metadata or its key set
  ///   cannot be retrieved or parsed.
  /// </summary>
  EOAuthMetadataException = class(Exception);

  /// <summary>
  ///   A single public key of a JSON Web Key Set (RFC 7517), as published by the
  ///   authorization server. Only the members needed to verify a JWS signature are
  ///   mapped; the whole entry is kept in <c>Raw</c> for anything else.
  /// </summary>
  /// <remarks>
  ///   This is a value type on purpose: keys are copied out of the provider cache,
  ///   so a caller can never observe an entry that another thread is refreshing,
  ///   and there is nothing to free.
  ///   Member names are spelled out with [NeonProperty] rather than derived from a
  ///   naming convention: they are fixed by RFC 7517, not by our own style.
  /// </remarks>
  TOAuthJsonWebKey = record
    /// <summary>Key id ("kid"), matched against the "kid" of the token header.</summary>
    [NeonProperty('kid')]
    Kid: string;
    /// <summary>Key type ("kty"), e.g. 'RSA' or 'EC'.</summary>
    [NeonProperty('kty')]
    Kty: string;
    /// <summary>Intended algorithm ("alg"), e.g. 'RS256'. May be empty.</summary>
    [NeonProperty('alg')]
    Alg: string;
    /// <summary>Intended use ("use"), e.g. 'sig'. May be empty.</summary>
    [NeonProperty('use')]
    Use: string;
    /// <summary>RSA modulus ("n"), base64url encoded.</summary>
    [NeonProperty('n')]
    N: string;
    /// <summary>RSA public exponent ("e"), base64url encoded.</summary>
    [NeonProperty('e')]
    E: string;
    /// <summary>EC curve name ("crv").</summary>
    [NeonProperty('crv')]
    Crv: string;
    /// <summary>EC public key x coordinate ("x"), base64url encoded.</summary>
    [NeonProperty('x')]
    X: string;
    /// <summary>EC public key y coordinate ("y"), base64url encoded.</summary>
    [NeonProperty('y')]
    Y: string;
    /// <summary>X.509 certificate chain ("x5c"), base64 (not base64url) encoded.</summary>
    [NeonProperty('x5c')]
    X5c: TArray<string>;
    /// <summary>The whole key entry as published, for members not mapped above.</summary>
    [NeonIgnore]
    Raw: string;

    /// <summary>True when no key material has been read into this record.</summary>
    function IsEmpty: Boolean;

    /// <summary>True when the key can be used to verify a signature ("use" is 'sig' or absent).</summary>
    function IsSignatureKey: Boolean;

    /// <summary>
    ///   True when the key publishes the components its type is defined by: "n"/"e"
    ///   for RSA, "x"/"y" for EC. RFC 7518 makes those members required, and an
    ///   optional "x5c" chain carries the same public key, so this is what a verifier
    ///   should read first.
    /// </summary>
    function HasKeyComponents: Boolean;

    class function FromJSON(AJSON: TJSONObject): TOAuthJsonWebKey; static;
  end;

  /// <summary>
  ///   The subset of an authorization server metadata document (RFC 8414 /
  ///   OpenID Connect Discovery) MCPConnect needs. See the remark on
  ///   <see cref="TJsonWebKey" /> about this being a value type.
  /// </summary>
  TOAuthServerMetadata = record
    [NeonProperty('issuer')]
    Issuer: string;
    [NeonProperty('jwks_uri')]
    JwksUri: string;
    [NeonProperty('authorization_endpoint')]
    AuthorizationEndpoint: string;
    [NeonProperty('token_endpoint')]
    TokenEndpoint: string;
    /// <summary>The whole document as published, for members not mapped above.</summary>
    [NeonIgnore]
    Raw: string;

    /// <summary>True when no document has been read into this record.</summary>
    function IsEmpty: Boolean;

    class function FromJSON(AJSON: TJSONObject): TOAuthServerMetadata; static;
  end;

  /// <summary>
  ///   Supplies the authorization server metadata and the public keys used to verify
  ///   access token signatures, caching both so that a token validator does not hit
  ///   the identity provider on every request.
  /// </summary>
  /// <remarks>
  ///   A single instance is shared by every request of a server, so implementations
  ///   must be thread-safe. Token validators, by contrast, are created per request
  ///   and receive this provider: all cross-request state belongs here.
  /// </remarks>
  IOAuthMetadataProvider = interface
  ['{6C7D3A61-9D5B-4F3E-9B15-6C2F8A9D4E77}']
    /// <summary>
    ///   Returns the metadata document of the given issuer, from the cache when fresh.
    /// </summary>
    /// <exception cref="EOAuthMetadataException">
    ///   The document cannot be retrieved and no previously cached copy is available.
    /// </exception>
    function GetServerMetadata(const AIssuer: string): TOAuthServerMetadata;

    /// <summary>
    ///   Returns every published key of the given issuer, from the cache when fresh.
    /// </summary>
    /// <exception cref="EOAuthMetadataException">
    ///   The key set cannot be retrieved and no previously cached copy is available.
    /// </exception>
    function GetKeys(const AIssuer: string): TArray<TOAuthJsonWebKey>;

    /// <summary>
    ///   Looks up a single key by its id. An unknown key id triggers one rate-limited
    ///   refresh of the key set, so that a key rotation is picked up before the cached
    ///   set expires. Pass an empty key id to accept the only published key, if any.
    /// </summary>
    /// <returns>
    ///   False when the key is unknown, or when the key set cannot be retrieved at all:
    ///   this method never raises, so that a caller cannot accidentally turn an
    ///   unreachable identity provider into an accepted token.
    /// </returns>
    function TryGetKey(const AIssuer, AKeyId: string; out AKey: TOAuthJsonWebKey): Boolean;

    /// <summary>
    ///   Drops the cached metadata and keys of the given issuer, or of every issuer
    ///   when called with an empty string.
    /// </summary>
    procedure Invalidate(const AIssuer: string);
  end;

  /// <summary>
  ///   Optional extension of <see cref="IOAuthMetadataProvider" /> that exposes cache
  ///   and timeout settings. The default provider implements it; a custom provider may
  ///   implement it too so that <c>SetKeyCacheTTL</c> and similar configuration calls
  ///   reach it without a class cast.
  /// </summary>
  IOAuthCacheableMetadataProvider = interface(IOAuthMetadataProvider)
  ['{A1E9B4C2-7F3D-4A6E-8C15-3D9F2B7E5A41}']
    function GetMetadataTTL: Integer;
    procedure SetMetadataTTL(AValue: Integer);
    function GetKeysTTL: Integer;
    procedure SetKeysTTL(AValue: Integer);
    function GetKeysRefreshInterval: Integer;
    procedure SetKeysRefreshInterval(AValue: Integer);
    function GetRequestTimeout: Integer;
    procedure SetRequestTimeout(AValue: Integer);

    property MetadataTTL: Integer read GetMetadataTTL write SetMetadataTTL;
    property KeysTTL: Integer read GetKeysTTL write SetKeysTTL;
    property KeysRefreshInterval: Integer read GetKeysRefreshInterval write SetKeysRefreshInterval;
    property RequestTimeout: Integer read GetRequestTimeout write SetRequestTimeout;
  end;

  /// <summary>
  ///   Default <see cref="IOAuthMetadataProvider" />: fetches the documents over HTTP
  ///   and keeps them in a thread-safe cache with separate time-to-live values for the
  ///   metadata document and for the key set.
  /// </summary>
  /// <remarks>
  ///   Documents are fetched outside the lock, so a slow identity provider never blocks
  ///   requests that hit the cache. Two threads racing on the same expired entry may
  ///   both fetch it; the cost is one redundant request, not a stall.
  ///   When a refresh fails but a previously fetched copy is held, that copy keeps being
  ///   served (stale-if-error) and a warning is logged: an unreachable identity provider
  ///   must not silently invalidate every session.
  ///   A metadata document is only accepted when the "issuer" it declares is the one it
  ///   was requested for (RFC 8414 §3.3), and redirects are refused rather than followed,
  ///   so the URL a document is retrieved from is always the URL it was asked for. Those
  ///   two together are what make the "jwks_uri" it names safe to fetch keys from.
  ///
  ///   Built with a store, the two caches are shared through it (collections
  ///   MCP_COLLECTION_OAUTH_METADATA and MCP_COLLECTION_OAUTH_KEYS): every provider
  ///   over the same store, in this process or another, reuses what one of them
  ///   fetched, and the store's TTL decides when it is fetched again. That TTL is
  ///   wall-clock time, where the in-process cache measures age with a monotonic
  ///   tick: unavoidable for a store shared between processes. The in-process copy
  ///   is kept all the same, as the stale-if-error fallback - an expired store
  ///   entry is a miss, and an unreachable identity provider must still not
  ///   invalidate every session. A TTL of zero or less bypasses the store, since a
  ///   store reads zero as "no expiry".
  /// </remarks>
  TOAuthMetadataProvider = class(TInterfacedObject, IOAuthMetadataProvider, IOAuthCacheableMetadataProvider)
  private type
    TMetadataEntry = class
      Metadata: TOAuthServerMetadata;

      /// <summary>
      ///   The candidate URL this document actually came from.
      /// </summary>
      DiscoveryUrl: string;

      /// <summary>
      ///   Monotonic tick, not wall time - see IsExpired.
      /// </summary>
      FetchedAt: UInt64;

      /// <summary>
      ///   The store value this entry was decoded from or written as, so that
      ///   reading the same value again needs no decoding. Empty without a store.
      /// </summary>
      Source: string;
    end;

    TKeysEntry = class
      Keys: TArray<TOAuthJsonWebKey>;
      FetchedAt: UInt64;
      LastAttemptAt: UInt64;

      /// <summary>
      ///   See TMetadataEntry.Source.
      /// </summary>
      Source: string;
    end;
  private
    FLock: TCriticalSection;
    FMetadataCache: TObjectDictionary<string, TMetadataEntry>;
    FKeysCache: TObjectDictionary<string, TKeysEntry>;
    FMetadataTTL: Integer;
    FKeysTTL: Integer;
    FKeysRefreshInterval: Integer;
    FRequestTimeout: Integer;
    FStore: IKeyValue;

    /// <summary>
    ///   Milliseconds since this process started; never goes backwards.
    /// </summary>
    class function Ticks: UInt64; static;
    class function IsExpired(AFetchedAt: UInt64; ATTLSeconds: Integer): Boolean; static;

    function FetchMetadata(const AIssuer: string; out ADiscoveryUrl: string): TOAuthServerMetadata;
    function TryFetchMetadataFrom(const AIssuer, AUrl: string; out AMetadata: TOAuthServerMetadata; out AError: string): Boolean;
    function KnownDiscoveryUrl(const AKey: string): string;
    function FetchKeys(const AIssuer: string): TArray<TOAuthJsonWebKey>;
    function EnsureKeys(const AIssuer: string; AForceRefresh: Boolean): TArray<TOAuthJsonWebKey>;
    procedure StoreMetadata(const AKey: string; const AMetadata: TOAuthServerMetadata;
      const ADiscoveryUrl, ASource: string);
    procedure StoreKeys(const AKey: string; const AKeys: TArray<TOAuthJsonWebKey>; const ASource: string;
      AFetched: Boolean);
    function TryGetCachedMetadata(const AKey: string; out AMetadata: TOAuthServerMetadata): Boolean;

    /// <summary>
    ///   Whether a cache with this TTL goes through the store: there is one, and
    ///   the TTL is positive.
    /// </summary>
    function UsesStore(ATTLSeconds: Integer): Boolean;

    /// <summary>
    ///   Reads one shared value. A store that fails is a miss, logged: the store
    ///   is an optimisation, never a reason to reject a token.
    /// </summary>
    function TryReadShared(const ACollection, AKey: string; out AValue: string): Boolean;

    /// <summary>
    ///   Writes one shared value with ATTLSeconds. A store that refuses is
    ///   logged and otherwise ignored.
    /// </summary>
    /// <returns>
    ///   AValue when it was written, '' when the store refused it.
    /// </returns>
    function WriteShared(const ACollection, AKey, AValue: string; ATTLSeconds: Integer): string;

    function TryLocalMetadataFrom(const AKey, ASource: string; out AMetadata: TOAuthServerMetadata): Boolean;
    function EncodeMetadata(const AMetadata: TOAuthServerMetadata; const ADiscoveryUrl: string): string;

    /// <summary>
    ///   Reads a shared metadata value back. False for anything that is not one,
    ///   and for a document that does not declare the issuer AKey stands for: the
    ///   issuer check is repeated on the way out of the store, not only on the
    ///   way in.
    /// </summary>
    function DecodeMetadata(const AKey, AValue: string; out AMetadata: TOAuthServerMetadata;
      out ADiscoveryUrl: string): Boolean;
    function EncodeKeys(const AKeys: TArray<TOAuthJsonWebKey>): string;
    function DecodeKeys(const AValue: string; out AKeys: TArray<TOAuthJsonWebKey>): Boolean;
  protected
    /// <summary>
    ///   Performs the actual HTTP GET. Overridable so that tests can serve documents
    ///   without a network, and so that a host can plug in its own HTTP stack.
    /// </summary>
    /// <remarks>
    ///   An override must return the document found at AUrl itself and must not follow
    ///   redirects: the caller's guarantee is that a document was retrieved from the URL
    ///   it was asked for, and a redirect quietly breaks it - see the remarks on the class.
    /// </remarks>
    function FetchDocument(const AUrl: string): string; virtual;
  public
    /// <param name="AStore">
    ///   The store the metadata and key caches are shared through: a namespaced
    ///   one (TMCPStorage.Store), the provider picks its collections in it. nil
    ///   keeps both caches in this instance only.
    /// </param>
    constructor Create(const AStore: IKeyValue = nil);
    destructor Destroy; override;

    { IOAuthMetadataProvider }
    function GetServerMetadata(const AIssuer: string): TOAuthServerMetadata;
    function GetKeys(const AIssuer: string): TArray<TOAuthJsonWebKey>;
    function TryGetKey(const AIssuer, AKeyId: string; out AKey: TOAuthJsonWebKey): Boolean;
    procedure Invalidate(const AIssuer: string);

    { IOAuthCacheableMetadataProvider }
    function GetMetadataTTL: Integer;
    procedure SetMetadataTTL(AValue: Integer);
    function GetKeysTTL: Integer;
    procedure SetKeysTTL(AValue: Integer);
    function GetKeysRefreshInterval: Integer;
    procedure SetKeysRefreshInterval(AValue: Integer);
    function GetRequestTimeout: Integer;
    procedure SetRequestTimeout(AValue: Integer);

    /// <summary>Lifetime of a cached metadata document, in seconds.</summary>
    property MetadataTTL: Integer read GetMetadataTTL write SetMetadataTTL;
    /// <summary>Lifetime of a cached key set, in seconds.</summary>
    property KeysTTL: Integer read GetKeysTTL write SetKeysTTL;
    /// <summary>Minimum interval between two unknown-key-id refreshes, in seconds.</summary>
    property KeysRefreshInterval: Integer read GetKeysRefreshInterval write SetKeysRefreshInterval;
    /// <summary>Connection and response timeout of the HTTP requests, in milliseconds.</summary>
    property RequestTimeout: Integer read GetRequestTimeout write SetRequestTimeout;

    /// <summary>
    ///   The URLs an issuer's metadata document may be published at, in the order the
    ///   MCP authorization specification requires them to be tried: RFC 8414 with the
    ///   well-known segment inserted before the issuer's path, then OpenID Connect
    ///   Discovery inserted the same way, then OpenID Connect Discovery appended after
    ///   the path. An issuer with no path collapses the last two into one, so it yields
    ///   two candidates rather than three.
    /// </summary>
    /// <remarks>
    ///   Trying only the OpenID Connect form would leave an authorization server that is
    ///   OAuth 2.1 but not OpenID Connect undiscoverable - no metadata, so no "jwks_uri",
    ///   so every token rejected.
    /// </remarks>
    class function DiscoveryUrlsFor(const AIssuer: string): TArray<string>; static;

    /// <summary>
    ///   The identity of an issuer: trimmed, trailing slashes stripped, the scheme
    ///   and the authority lower-cased, the path left exactly as it is.
    /// </summary>
    /// <remarks>
    ///   RFC 8414 §3.3 requires an identical match, and RFC 3986 §3.1 and §3.2.2
    ///   make only the scheme and the host case-insensitive: two issuers differing
    ///   in the case of their path are two issuers. Public so that whatever keys
    ///   something by issuer uses this rule instead of a copy of it.
    /// </remarks>
    class function NormalizeIssuer(const AIssuer: string): string; static;

    /// <summary>
    ///   The key an issuer's metadata and keys are stored under: the normalized
    ///   issuer, or 'h_' and its SHA-256 when it is longer than
    ///   OAUTH_STORE_KEY_MAX_LENGTH.
    /// </summary>
    class function StoreKeyFor(const AIssuer: string): string; static;

    /// <summary>
    ///   The store the caches are shared through; nil when there is none.
    /// </summary>
    property Store: IKeyValue read FStore;
  end;

  /// <summary>
  ///   The upstream metadata documents the metadata proxy republishes, kept for a
  ///   while: every client of one server asks for the same document, and it changes
  ///   about never.
  /// </summary>
  /// <remarks>
  ///   One per OAuth configuration, so per server (TOAuthConfig owns it); built with
  ///   a store, shared through it with every server over the same store
  ///   (collection MCP_COLLECTION_OAUTH_PROXY).
  ///   Keyed by the pair that decides what a stored document says - the upstream it
  ///   was fetched from, and the proxy URL its "issuer" was rewritten to - so two
  ///   servers sharing an upstream but publishing at different URLs keep their own
  ///   copy, in the store as in memory. A key is built from configuration and never
  ///   from anything a client sends.
  /// </remarks>
  TOAuthMetadataProxyCache = class
  private type
    TEntry = class
      Content: string;

      /// <summary>
      ///   Monotonic tick, not wall time - see IsFresh.
      /// </summary>
      FetchedAt: UInt64;
    end;
  private
    FLock: TCriticalSection;
    FEntries: TObjectDictionary<string, TEntry>;

    /// <summary>
    ///   The store keys this instance has read or written, which is what Clear
    ///   deletes: a store behind a prefix cannot drop a whole collection.
    /// </summary>
    FTouched: TList<string>;
    FTTLSeconds: Integer;
    FMaxEntries: Integer;
    FStore: IKeyValue;
    function IsFresh(AEntry: TEntry): Boolean;
    procedure MakeRoom;
    function Touch(const AKey: string): string;
  public
    /// <param name="AStore">
    ///   The store to share the documents through (a namespaced one, as for
    ///   TOAuthMetadataProvider); nil keeps them in this instance.
    /// </param>
    /// <param name="ATTLSeconds">
    ///   How long a document is kept.
    /// </param>
    /// <param name="AMaxEntries">
    ///   The cap of the in-process cache; a store-backed one is bounded by the TTL.
    /// </param>
    constructor Create(const AStore: IKeyValue = nil; ATTLSeconds: Integer = OAUTH_PROXY_CACHE_TTL;
      AMaxEntries: Integer = OAUTH_PROXY_CACHE_MAX_ENTRIES);
    destructor Destroy; override;

    /// <summary>
    ///   The cache key of the document fetched from AUpstream and republished
    ///   with AProxyUrl as its "issuer".
    /// </summary>
    class function KeyFor(const AUpstream, AProxyUrl: string): string; static;

    /// <summary>
    ///   The document under AKey, when one is held and fresh. A store that fails is
    ///   a miss.
    /// </summary>
    function TryGet(const AKey: string; out AContent: string): Boolean;

    /// <summary>
    ///   Keeps a document. A store that refuses it is logged and otherwise ignored.
    /// </summary>
    procedure Put(const AKey, AContent: string);

    /// <summary>
    ///   Drops every document this cache holds, so the next request for one
    ///   fetches it again. With a store, deletes the shared entries this instance
    ///   used, which every other server over the store then misses too.
    /// </summary>
    procedure Clear;

    /// <summary>
    ///   How long a document is kept, in seconds.
    /// </summary>
    property TTLSeconds: Integer read FTTLSeconds;

    /// <summary>
    ///   The store the documents are shared through; nil when there is none.
    /// </summary>
    property Store: IKeyValue read FStore;
  end;

implementation

uses
  System.DateUtils, System.Net.HttpClient, System.Hash,

  Neon.Core.Persistence,
  Neon.Core.Persistence.JSON,
  Logify,

  MCPConnect.Storage;

const
  HTTP_STATUS_OK = 200;

  /// <summary>
  ///   Joins the two halves of a proxy cache key; neither half can contain it.
  /// </summary>
  PROXY_CACHE_KEY_SEPARATOR = #10;

/// <summary>
///   'h_' and the SHA-256 of AValue: a store key of fixed length, whatever AValue is.
/// </summary>
function HashedStoreKey(const AValue: string): string;
begin
  Result := 'h_' + THashSHA2.GetHashString(AValue, THashSHA2.TSHA2Version.SHA256);
end;

/// <summary>
///   Both documents map their members through explicit [NeonProperty] names, so no
///   member case transformation must be applied on top of them.
/// </summary>
function JwksNeonConfig: INeonConfiguration;
begin
  Result := TNeonConfiguration.Default;
end;

{ TOAuthJsonWebKey }

function TOAuthJsonWebKey.IsEmpty: Boolean;
begin
  Result := (Kty = '') and (N = '') and (X = '') and (Length(X5c) = 0);
end;

function TOAuthJsonWebKey.IsSignatureKey: Boolean;
begin
  Result := (Use = '') or SameText(Use, 'sig');
end;

function TOAuthJsonWebKey.HasKeyComponents: Boolean;
begin
  Result := ((N <> '') and (E <> '')) or ((X <> '') and (Y <> ''));
end;

class function TOAuthJsonWebKey.FromJSON(AJSON: TJSONObject): TOAuthJsonWebKey;
begin
  Result := Default(TOAuthJsonWebKey);
  if not Assigned(AJSON) then
    Exit;

  Result := TNeon.JSONToValue<TOAuthJsonWebKey>(AJSON, JwksNeonConfig);
  // Kept out of the mapping ([NeonIgnore]) because it is the source document
  // itself, not one of its members.
  Result.Raw := AJSON.ToJSON;
end;

{ TOAuthServerMetadata }

function TOAuthServerMetadata.IsEmpty: Boolean;
begin
  Result := (Issuer = '') and (JwksUri = '') and (Raw = '');
end;

class function TOAuthServerMetadata.FromJSON(AJSON: TJSONObject): TOAuthServerMetadata;
begin
  Result := Default(TOAuthServerMetadata);
  if not Assigned(AJSON) then
    Exit;

  Result := TNeon.JSONToValue<TOAuthServerMetadata>(AJSON, JwksNeonConfig);
  Result.Raw := AJSON.ToJSON;
end;

{ TOAuthMetadataProvider }

constructor TOAuthMetadataProvider.Create(const AStore: IKeyValue);
begin
  inherited Create;
  FStore := AStore;
  FLock := TCriticalSection.Create;
  FMetadataCache := TObjectDictionary<string, TMetadataEntry>.Create([doOwnsValues]);
  FKeysCache := TObjectDictionary<string, TKeysEntry>.Create([doOwnsValues]);
  FMetadataTTL := OAUTH_METADATA_TTL_DEFAULT;
  FKeysTTL := OAUTH_KEYS_TTL_DEFAULT;
  FKeysRefreshInterval := OAUTH_KEYS_REFRESH_INTERVAL_DEFAULT;
  FRequestTimeout := OAUTH_METADATA_TIMEOUT_DEFAULT;
end;

destructor TOAuthMetadataProvider.Destroy;
begin
  FKeysCache.Free;
  FMetadataCache.Free;
  FLock.Free;
  inherited;
end;

function TOAuthMetadataProvider.GetMetadataTTL: Integer;
begin
  Result := FMetadataTTL;
end;

procedure TOAuthMetadataProvider.SetMetadataTTL(AValue: Integer);
begin
  FMetadataTTL := AValue;
end;

function TOAuthMetadataProvider.GetKeysTTL: Integer;
begin
  Result := FKeysTTL;
end;

procedure TOAuthMetadataProvider.SetKeysTTL(AValue: Integer);
begin
  FKeysTTL := AValue;
end;

function TOAuthMetadataProvider.GetKeysRefreshInterval: Integer;
begin
  Result := FKeysRefreshInterval;
end;

procedure TOAuthMetadataProvider.SetKeysRefreshInterval(AValue: Integer);
begin
  FKeysRefreshInterval := AValue;
end;

function TOAuthMetadataProvider.GetRequestTimeout: Integer;
begin
  Result := FRequestTimeout;
end;

procedure TOAuthMetadataProvider.SetRequestTimeout(AValue: Integer);
begin
  FRequestTimeout := AValue;
end;

// Trims, strips trailing slash, lowercases scheme+authority but keeps the path
// case-exact (RFC 8414 §3.3 requires an identical match, and RFC 3986 §3.1/§3.2.2
// only make scheme and host case-insensitive).
class function TOAuthMetadataProvider.NormalizeIssuer(const AIssuer: string): string;
var
  LTrimmed: string;
  LSchemeEnd, LPathStart: Integer;
begin
  LTrimmed := AIssuer.Trim.TrimRight(['/']);
  LSchemeEnd := LTrimmed.IndexOf('://');
  if LSchemeEnd >= 0 then
    LPathStart := LTrimmed.IndexOf('/', LSchemeEnd + 3)
  else
    LPathStart := LTrimmed.IndexOf('/');

  if LPathStart >= 0 then
    Result := LTrimmed.Substring(0, LPathStart).ToLower + LTrimmed.Substring(LPathStart)
  else
    Result := LTrimmed.ToLower;
end;

class function TOAuthMetadataProvider.StoreKeyFor(const AIssuer: string): string;
begin
  // Verbatim while it fits, so a store can be read by eye; hashed past that, which
  // also keeps it under any store's key length limit. A URL carries no control
  // characters, the one other thing a key may not hold.
  Result := NormalizeIssuer(AIssuer);
  if Result.Length > OAUTH_STORE_KEY_MAX_LENGTH then
    Result := HashedStoreKey(Result);
end;

function TOAuthMetadataProvider.UsesStore(ATTLSeconds: Integer): Boolean;
begin
  // A store reads a TTL of zero as "no expiry", the opposite of what zero means
  // here (expired on arrival): such a cache stays in this instance.
  Result := Assigned(FStore) and (ATTLSeconds > 0);
end;

function TOAuthMetadataProvider.TryReadShared(const ACollection, AKey: string;
  out AValue: string): Boolean;
begin
  AValue := '';
  try
    Result := FStore.TryGet(StoreKeyFor(AKey), ACollection, AValue);
  except
    on E: Exception do
    begin
      Logger.LogWarning('OAuth cache: cannot read "%s" from the store: %s', [AKey, E.Message]);
      AValue := '';
      Result := False;
    end;
  end;
end;

function TOAuthMetadataProvider.WriteShared(const ACollection, AKey, AValue: string;
  ATTLSeconds: Integer): string;
begin
  Result := '';
  if AValue = '' then
    Exit;

  try
    FStore.Put(StoreKeyFor(AKey), AValue, ACollection, ATTLSeconds);
    Result := AValue;
  except
    on E: Exception do
      Logger.LogWarning('OAuth cache: cannot write "%s" to the store: %s', [AKey, E.Message]);
  end;
end;

function TOAuthMetadataProvider.EncodeMetadata(const AMetadata: TOAuthServerMetadata;
  const ADiscoveryUrl: string): string;
var
  LValue: TJSONObject;
  LDocument: TJSONValue;
begin
  // The document as published, not the mapped record: Raw is what a validator
  // reads members the record does not map from, and it must survive the trip.
  Result := '';
  LDocument := TJSONObject.ParseJSONValue(AMetadata.Raw);
  if not (LDocument is TJSONObject) then
  begin
    LDocument.Free;
    Exit;
  end;

  LValue := TJSONObject.Create;
  try
    LValue.AddPair('v', TJSONNumber.Create(OAUTH_STORE_FORMAT));
    LValue.AddPair('discoveryUrl', ADiscoveryUrl);
    LValue.AddPair('document', LDocument);
    Result := LValue.ToJSON;
  finally
    LValue.Free;
  end;
end;

function TOAuthMetadataProvider.DecodeMetadata(const AKey, AValue: string;
  out AMetadata: TOAuthServerMetadata; out ADiscoveryUrl: string): Boolean;
var
  LJSON: TJSONValue;
  LVersion: Integer;
  LDocument: TJSONObject;
begin
  AMetadata := Default(TOAuthServerMetadata);
  ADiscoveryUrl := '';
  Result := False;

  LJSON := TJSONObject.ParseJSONValue(AValue);
  try
    if not (LJSON is TJSONObject) then
      Exit;
    if not TJSONObject(LJSON).TryGetValue<Integer>('v', LVersion) or (LVersion <> OAUTH_STORE_FORMAT) then
      Exit;
    if not TJSONObject(LJSON).TryGetValue<TJSONObject>('document', LDocument) then
      Exit;
    TJSONObject(LJSON).TryGetValue<string>('discoveryUrl', ADiscoveryUrl);

    AMetadata := TOAuthServerMetadata.FromJSON(LDocument);
  finally
    LJSON.Free;
  end;

  // The same RFC 8414 §3.3 check TryFetchMetadataFrom applies, once more on the
  // way out: a value under this key that names another issuer - written by
  // something else over a shared store - must not choose the "jwks_uri" either.
  if NormalizeIssuer(AMetadata.Issuer) <> AKey then
  begin
    Logger.LogWarning('OAuth cache: the stored metadata of "%s" declares the issuer "%s"; ignored',
      [AKey, AMetadata.Issuer]);
    AMetadata := Default(TOAuthServerMetadata);
    Exit;
  end;

  Result := True;
end;

function TOAuthMetadataProvider.EncodeKeys(const AKeys: TArray<TOAuthJsonWebKey>): string;
var
  LValue: TJSONObject;
  LArray: TJSONArray;
  LKey: TOAuthJsonWebKey;
  LEntry: TJSONValue;
begin
  // Each key as published (Raw), so members the record does not map survive
  LValue := TJSONObject.Create;
  try
    LValue.AddPair('v', TJSONNumber.Create(OAUTH_STORE_FORMAT));
    LArray := TJSONArray.Create;
    LValue.AddPair('keys', LArray);

    for LKey in AKeys do
    begin
      LEntry := TJSONObject.ParseJSONValue(LKey.Raw);
      if LEntry is TJSONObject then
        LArray.AddElement(LEntry)
      else
      begin
        // A key without its published form cannot be stored faithfully: rather
        // nothing than a set that reads back different
        LEntry.Free;
        Exit('');
      end;
    end;

    Result := LValue.ToJSON;
  finally
    LValue.Free;
  end;
end;

function TOAuthMetadataProvider.DecodeKeys(const AValue: string;
  out AKeys: TArray<TOAuthJsonWebKey>): Boolean;
var
  LJSON: TJSONValue;
  LVersion: Integer;
  LKeys: TJSONArray;
  LItem: TJSONValue;
begin
  AKeys := [];
  Result := False;

  LJSON := TJSONObject.ParseJSONValue(AValue);
  try
    if not (LJSON is TJSONObject) then
      Exit;
    if not TJSONObject(LJSON).TryGetValue<Integer>('v', LVersion) or (LVersion <> OAUTH_STORE_FORMAT) then
      Exit;
    if not TJSONObject(LJSON).TryGetValue<TJSONArray>('keys', LKeys) then
      Exit;

    for LItem in LKeys do
      if LItem is TJSONObject then
        AKeys := AKeys + [TOAuthJsonWebKey.FromJSON(TJSONObject(LItem))];
  finally
    LJSON.Free;
  end;

  Result := True;
end;

function TOAuthMetadataProvider.TryLocalMetadataFrom(const AKey, ASource: string;
  out AMetadata: TOAuthServerMetadata): Boolean;
var
  LEntry: TMetadataEntry;
begin
  FLock.Enter;
  try
    Result := FMetadataCache.TryGetValue(AKey, LEntry) and (LEntry.Source <> '') and
      (LEntry.Source = ASource);
    if Result then
      AMetadata := LEntry.Metadata;
  finally
    FLock.Leave;
  end;
end;

class function TOAuthMetadataProvider.Ticks: UInt64;
begin
  Result := TThread.GetTickCount64;
end;

class function TOAuthMetadataProvider.IsExpired(AFetchedAt: UInt64;
  ATTLSeconds: Integer): Boolean;
begin
  // A monotonic tick rather than the wall clock. An entry is trusted for as long as
  // its age says, and the wall clock is not a measure of age: an NTP correction or a
  // daylight saving change moves it, and moving it backwards extends the life of every
  // cached key set by however far it went - exactly the wrong direction for a cache
  // whose whole purpose is to stop holding a key the issuer has retired.
  Result := (Ticks - AFetchedAt) >= UInt64(ATTLSeconds) * 1000;
end;

function TOAuthMetadataProvider.FetchDocument(const AUrl: string): string;
var
  LClient: THTTPClient;
  LResponse: IHTTPResponse;
begin
  LClient := THTTPClient.Create;
  try
    LClient.ConnectionTimeout := RequestTimeout;
    LClient.ResponseTimeout := RequestTimeout;

    // Refused rather than followed, and this is load bearing. Following a redirect
    // would collect the document from a URL this server was never configured with,
    // and the issuer check in FetchMetadata would still pass: whoever answers there
    // decides what the document says about itself, so it can echo the expected
    // "issuer" back while pointing "jwks_uri" anywhere it likes. Refusing to move is
    // what keeps "retrieved from" and "requested for" the same URL, which is the
    // whole basis of RFC 8414 §3.3. A 3xx now falls into the status check below.
    LClient.HandleRedirects := False;

    LResponse := LClient.Get(AUrl);
    if LResponse.StatusCode <> HTTP_STATUS_OK then
      raise EOAuthMetadataException.CreateFmt(SOAuthMetadataFetchFailedFmt,
        [AUrl, Format('HTTP %d', [LResponse.StatusCode])]);

    Result := LResponse.ContentAsString;
  finally
    LClient.Free;
  end;
end;

class function TOAuthMetadataProvider.DiscoveryUrlsFor(const AIssuer: string): TArray<string>;
var
  LIssuer, LOrigin, LPath: string;
  LSchemeEnd, LPathStart: Integer;
begin
  // Split by hand rather than through TURI: an issuer identifier is an absolute URL
  // that RFC 8414 §2 forbids from carrying a query or a fragment, so this is only ever
  // "origin" plus "path" - and reassembling it through TURI risks it normalising a
  // default port back in, which would change the URL being requested.
  LIssuer := AIssuer.Trim.TrimRight(['/']);

  LSchemeEnd := LIssuer.IndexOf('://');
  if LSchemeEnd >= 0 then
    LPathStart := LIssuer.IndexOf('/', LSchemeEnd + 3)
  else
    LPathStart := LIssuer.IndexOf('/');

  if LPathStart >= 0 then
  begin
    LOrigin := LIssuer.Substring(0, LPathStart);
    LPath := LIssuer.Substring(LPathStart);
  end
  else
  begin
    LOrigin := LIssuer;
    LPath := '';
  end;

  // With no path there is nothing to insert or append around, so the two OpenID
  // Connect forms are the same URL and only two candidates remain.
  if LPath = '' then
  begin
    Result := [
      LOrigin + OAUTH_AS_METADATA_PATH,
      LOrigin + OAUTH_DISCOVERY_PATH
    ];
    Exit;
  end;

  Result := [
    LOrigin + OAUTH_AS_METADATA_PATH + LPath,  // RFC 8414 §3.1, path insertion
    LOrigin + OAUTH_DISCOVERY_PATH + LPath,    // OIDC Discovery, path insertion
    LOrigin + LPath + OAUTH_DISCOVERY_PATH     // OIDC Discovery, path appending
  ];
end;

function TOAuthMetadataProvider.TryFetchMetadataFrom(const AIssuer, AUrl: string;
  out AMetadata: TOAuthServerMetadata; out AError: string): Boolean;
var
  LJSON: TJSONValue;
begin
  AMetadata := Default(TOAuthServerMetadata);
  AError := '';

  try
    LJSON := TJSONObject.ParseJSONValue(FetchDocument(AUrl));
  except
    on E: Exception do
    begin
      AError := E.Message;
      Exit(False);
    end;
  end;

  try
    if not (LJSON is TJSONObject) then
    begin
      AError := Format(SOAuthMetadataInvalidFmt, [AUrl]);
      Exit(False);
    end;

    AMetadata := TOAuthServerMetadata.FromJSON(LJSON as TJSONObject);
  finally
    LJSON.Free;
  end;

  // RFC 8414 §3.3 and OIDC Discovery §4.3: the "issuer" the document declares must be
  // the one it was requested for, or the document must not be used. This is what ties
  // the "jwks_uri" about to be trusted back to the configured authorization server -
  // without it, anything that can answer at a well-known URL chooses where this server
  // fetches its signing keys from. It is applied to every candidate, so widening the
  // search cannot widen what is accepted.
  // A document that declares no issuer at all fails here too: normalising an empty
  // string cannot match a non-empty issuer, and RFC 8414 makes the member required.
  if NormalizeIssuer(AMetadata.Issuer) <> NormalizeIssuer(AIssuer) then
  begin
    AError := Format(SOAuthIssuerMismatchFmt, [AUrl, AMetadata.Issuer]);
    AMetadata := Default(TOAuthServerMetadata);
    Exit(False);
  end;

  Result := True;
end;

function TOAuthMetadataProvider.FetchMetadata(const AIssuer: string;
  out ADiscoveryUrl: string): TOAuthServerMetadata;
var
  LCandidates: TArray<string>;
  LOrdered: TArray<string>;
  LKnown, LUrl, LError: string;
  LReport: TArray<string>;
begin
  Result := Default(TOAuthServerMetadata);
  ADiscoveryUrl := '';

  LCandidates := DiscoveryUrlsFor(AIssuer);

  // A URL that already produced a document for this issuer is tried first: a server's
  // well-known layout does not normally change, and rediscovering it on every refresh
  // would turn one request into up to three. It is reordered rather than used alone,
  // so a server that does move is picked up on the next refresh instead of being
  // permanently unreachable.
  LKnown := KnownDiscoveryUrl(NormalizeIssuer(AIssuer));
  if LKnown <> '' then
  begin
    LOrdered := [LKnown];
    for LUrl in LCandidates do
      if LUrl <> LKnown then
        LOrdered := LOrdered + [LUrl];
    LCandidates := LOrdered;
  end;

  LReport := [];
  for LUrl in LCandidates do
  begin
    if TryFetchMetadataFrom(AIssuer, LUrl, Result, LError) then
    begin
      ADiscoveryUrl := LUrl;
      Logger.LogDebug('OAuth metadata fetched from "%s"', [LUrl]);
      Exit;
    end;

    // Every candidate that failed is reported together at the end: with three shapes
    // in play, "not found" on its own leaves an operator guessing which of them this
    // server actually asked for.
    LReport := LReport + [Format('%s (%s)', [LUrl, LError])];
  end;

  raise EOAuthMetadataException.CreateFmt(SOAuthMetadataNotFoundFmt,
    [AIssuer, string.Join('; ', LReport)]);
end;

function TOAuthMetadataProvider.KnownDiscoveryUrl(const AKey: string): string;
var
  LEntry: TMetadataEntry;
begin
  Result := '';

  FLock.Enter;
  try
    if FMetadataCache.TryGetValue(AKey, LEntry) then
      Result := LEntry.DiscoveryUrl;
  finally
    FLock.Leave;
  end;
end;

function TOAuthMetadataProvider.FetchKeys(const AIssuer: string): TArray<TOAuthJsonWebKey>;
var
  LMetadata: TOAuthServerMetadata;
  LJSON: TJSONValue;
  LKeys: TJSONArray;
  LItem: TJSONValue;
begin
  Result := [];

  LMetadata := GetServerMetadata(AIssuer);
  if LMetadata.JwksUri = '' then
    raise EOAuthMetadataException.CreateFmt(SOAuthJwksUriMissingFmt, [AIssuer]);

  LJSON := TJSONObject.ParseJSONValue(FetchDocument(LMetadata.JwksUri));
  if not (LJSON is TJSONObject) then
  begin
    LJSON.Free;
    raise EOAuthMetadataException.CreateFmt(SOAuthMetadataInvalidFmt, [LMetadata.JwksUri]);
  end;

  try
    if not (LJSON as TJSONObject).TryGetValue<TJSONArray>('keys', LKeys) then
      raise EOAuthMetadataException.CreateFmt(SOAuthMetadataInvalidFmt, [LMetadata.JwksUri]);

    for LItem in LKeys do
      if LItem is TJSONObject then
        Result := Result + [TOAuthJsonWebKey.FromJSON(LItem as TJSONObject)];
  finally
    LJSON.Free;
  end;

  Logger.LogDebug('OAuth key set fetched from "%s" (%d keys)', [LMetadata.JwksUri, Length(Result)]);
end;

procedure TOAuthMetadataProvider.StoreMetadata(const AKey: string;
  const AMetadata: TOAuthServerMetadata; const ADiscoveryUrl, ASource: string);
var
  LEntry: TMetadataEntry;
begin
  FLock.Enter;
  try
    if not FMetadataCache.TryGetValue(AKey, LEntry) then
    begin
      LEntry := TMetadataEntry.Create;
      FMetadataCache.Add(AKey, LEntry);
    end;
    LEntry.Metadata := AMetadata;
    LEntry.DiscoveryUrl := ADiscoveryUrl;
    LEntry.FetchedAt := Ticks;
    LEntry.Source := ASource;
  finally
    FLock.Leave;
  end;
end;

procedure TOAuthMetadataProvider.StoreKeys(const AKey: string; const AKeys: TArray<TOAuthJsonWebKey>;
  const ASource: string; AFetched: Boolean);
var
  LEntry: TKeysEntry;
begin
  FLock.Enter;
  try
    if not FKeysCache.TryGetValue(AKey, LEntry) then
    begin
      LEntry := TKeysEntry.Create;
      FKeysCache.Add(AKey, LEntry);
    end;
    LEntry.Keys := AKeys;
    LEntry.FetchedAt := Ticks;
    // A set read from the store cost the identity provider nothing, so it does
    // not count against the unknown-key-id rate limit
    if AFetched then
      LEntry.LastAttemptAt := Ticks;
    LEntry.Source := ASource;
  finally
    FLock.Leave;
  end;
end;

function TOAuthMetadataProvider.TryGetCachedMetadata(const AKey: string;
  out AMetadata: TOAuthServerMetadata): Boolean;
var
  LEntry: TMetadataEntry;
begin
  FLock.Enter;
  try
    Result := FMetadataCache.TryGetValue(AKey, LEntry);
    if Result then
      AMetadata := LEntry.Metadata;
  finally
    FLock.Leave;
  end;
end;

function TOAuthMetadataProvider.GetServerMetadata(const AIssuer: string): TOAuthServerMetadata;
var
  LKey: string;
  LEntry: TMetadataEntry;
  LMetadata: TOAuthServerMetadata;
  LDiscoveryUrl: string;
  LShared: Boolean;
  LSource: string;
begin
  if AIssuer.Trim = '' then
    raise EOAuthMetadataException.Create(SOAuthIssuerRequired);

  LKey := NormalizeIssuer(AIssuer);
  LShared := UsesStore(MetadataTTL);

  if LShared then
  begin
    // The shared copy decides freshness, whoever fetched it. The local entry is
    // refreshed from it, so it is there to fall back on once the store expires it.
    if TryReadShared(MCP_COLLECTION_OAUTH_METADATA, LKey, LSource) then
    begin
      if TryLocalMetadataFrom(LKey, LSource, Result) then
        Exit;

      if DecodeMetadata(LKey, LSource, LMetadata, LDiscoveryUrl) then
      begin
        StoreMetadata(LKey, LMetadata, LDiscoveryUrl, LSource);
        Exit(LMetadata);
      end;
    end;
  end;

  // Without a store - or with one that holds nothing for a document it never
  // took (the write was refused, the store is down) - the local entry's own age
  // decides. One that came from the store or went into it does not get this
  // second life: the store expiring it, or Invalidate dropping it, is final.
  FLock.Enter;
  try
    if FMetadataCache.TryGetValue(LKey, LEntry) and (not LShared or (LEntry.Source = '')) and
       not IsExpired(LEntry.FetchedAt, MetadataTTL) then
      Exit(LEntry.Metadata);
  finally
    FLock.Leave;
  end;

  // Fetched outside the lock: a slow identity provider must not block the requests
  // that are served from the cache.
  try
    LMetadata := FetchMetadata(AIssuer, LDiscoveryUrl);
  except
    on E: Exception do
    begin
      // stale-if-error: an unreachable identity provider keeps the last known
      // document alive rather than rejecting every request.
      if TryGetCachedMetadata(LKey, Result) then
      begin
        Logger.LogWarning('OAuth metadata refresh failed for "%s", serving the cached document: %s',
          [AIssuer, E.Message]);
        Exit;
      end;

      if E is EOAuthMetadataException then
        raise;
      raise EOAuthMetadataException.CreateFmt(SOAuthMetadataFetchFailedFmt, [AIssuer, E.Message]);
    end;
  end;

  LSource := '';
  if LShared then
    LSource := WriteShared(MCP_COLLECTION_OAUTH_METADATA, LKey,
      EncodeMetadata(LMetadata, LDiscoveryUrl), MetadataTTL);

  StoreMetadata(LKey, LMetadata, LDiscoveryUrl, LSource);
  Result := LMetadata;
end;

function TOAuthMetadataProvider.EnsureKeys(const AIssuer: string;
  AForceRefresh: Boolean): TArray<TOAuthJsonWebKey>;
var
  LKey: string;
  LEntry: TKeysEntry;
  LNeedFetch: Boolean;
  LKeys: TArray<TOAuthJsonWebKey>;
  LShared: Boolean;
  LLocalSource: string;
  LSource: string;
begin
  if AIssuer.Trim = '' then
    raise EOAuthMetadataException.Create(SOAuthIssuerRequired);

  Result := [];
  LKey := NormalizeIssuer(AIssuer);
  LNeedFetch := True;
  LShared := UsesStore(KeysTTL);
  LLocalSource := '';

  FLock.Enter;
  try
    if FKeysCache.TryGetValue(LKey, LEntry) then
    begin
      Result := LEntry.Keys;
      LLocalSource := LEntry.Source;

      if AForceRefresh then
        // An unknown key id may mean the identity provider rotated its keys, but a
        // client sending random key ids must not be able to make this server issue
        // one request to the identity provider per incoming request.
        LNeedFetch := (Ticks - LEntry.LastAttemptAt) >= UInt64(KeysRefreshInterval) * 1000
      else if LShared and (LEntry.Source <> '') then
        // The set came from the store or went into it: the store decides, below
        LNeedFetch := True
      else
        // No store, or one that never took this set (the write was refused, the
        // store is down): the local entry's own age decides, as in GetServerMetadata
        LNeedFetch := IsExpired(LEntry.FetchedAt, KeysTTL);

      // The attempt is booked while still holding the lock, so that concurrent
      // requests cannot all get past the rate limit at the same time.
      if LNeedFetch and (AForceRefresh or not LShared) then
        LEntry.LastAttemptAt := Ticks;
    end;
  finally
    FLock.Leave;
  end;

  if not LNeedFetch then
    Exit;

  if LShared and TryReadShared(MCP_COLLECTION_OAUTH_KEYS, LKey, LSource) then
  begin
    if (LSource <> '') and (LSource = LLocalSource) then
    begin
      // The set this instance already holds. Current, unless a key it lacks is
      // being looked for: then it is the set to refresh, and refreshing it is the
      // identity provider's business.
      if not AForceRefresh then
        Exit;
    end
    else if DecodeKeys(LSource, LKeys) then
    begin
      // Fetched by another provider over the store - in another process, perhaps
      // after a rotation this one has not seen yet - so no request is needed
      StoreKeys(LKey, LKeys, LSource, False);
      Exit(LKeys);
    end;
  end;

  // Concurrent lookups that all miss do fetch more than once: nothing books the
  // attempt until an entry exists. StoreKeys is thread-safe and its writes are
  // serialized, so the last one wins with an equivalent key set - the cost is a
  // duplicate request, never a corrupted cache, and not worth optimizing away.
  try
    LKeys := FetchKeys(AIssuer);
  except
    on E: Exception do
    begin
      // stale-if-error, with or without a store: the copy held here outlives the
      // shared one exactly for this
      if Length(Result) > 0 then
      begin
        Logger.LogWarning('OAuth key set refresh failed for "%s", serving the cached keys: %s',
          [AIssuer, E.Message]);
        Exit;
      end;

      if E is EOAuthMetadataException then
        raise;
      raise EOAuthMetadataException.CreateFmt(SOAuthKeysFetchFailedFmt, [AIssuer, E.Message]);
    end;
  end;

  LSource := '';
  if LShared then
    LSource := WriteShared(MCP_COLLECTION_OAUTH_KEYS, LKey, EncodeKeys(LKeys), KeysTTL);

  StoreKeys(LKey, LKeys, LSource, True);
  Result := LKeys;
end;

function TOAuthMetadataProvider.GetKeys(const AIssuer: string): TArray<TOAuthJsonWebKey>;
begin
  Result := EnsureKeys(AIssuer, False);
end;

function TOAuthMetadataProvider.TryGetKey(const AIssuer, AKeyId: string;
  out AKey: TOAuthJsonWebKey): Boolean;

  function FindKey(const AKeys: TArray<TOAuthJsonWebKey>; out AFound: TOAuthJsonWebKey): Boolean;
  var
    LKey: TOAuthJsonWebKey;
    LCandidates: Integer;
  begin
    if AKeyId <> '' then
    begin
      for LKey in AKeys do
        if (LKey.Kid = AKeyId) and LKey.IsSignatureKey then
        begin
          AFound := LKey;
          Exit(True);
        end;
      Exit(False);
    end;

    // A token without a "kid" can only be matched when the issuer publishes exactly
    // one signature key: guessing among several would be a downgrade waiting to happen.
    LCandidates := 0;
    for LKey in AKeys do
      if LKey.IsSignatureKey then
      begin
        Inc(LCandidates);
        AFound := LKey;
      end;

    Result := LCandidates = 1;
  end;

begin
  AKey := Default(TOAuthJsonWebKey);
  try
    if FindKey(EnsureKeys(AIssuer, False), AKey) then
      Exit(True);

    // Unknown key id: refresh once (rate limited) to pick up a key rotation.
    Result := FindKey(EnsureKeys(AIssuer, True), AKey);
    if not Result then
      Logger.LogWarning('OAuth key "%s" not published by issuer "%s"', [AKeyId, AIssuer]);
  except
    on E: Exception do
    begin
      Logger.LogError('OAuth key lookup failed for issuer "%s": %s', [AIssuer, E.Message]);
      Result := False;
    end;
  end;
end;

procedure TOAuthMetadataProvider.Invalidate(const AIssuer: string);
var
  LKey: string;
  LKeys: TArray<string>;
begin
  FLock.Enter;
  try
    if AIssuer.Trim = '' then
    begin
      // Every issuer this instance knows of: a store behind a prefix cannot be
      // enumerated or dropped wholesale, and an issuer never asked about here has
      // nothing of this server's to forget
      LKeys := FMetadataCache.Keys.ToArray + FKeysCache.Keys.ToArray;
      FMetadataCache.Clear;
      FKeysCache.Clear;
    end
    else
    begin
      LKey := NormalizeIssuer(AIssuer);
      LKeys := [LKey];
      FMetadataCache.Remove(LKey);
      FKeysCache.Remove(LKey);
    end;
  finally
    FLock.Leave;
  end;

  if not Assigned(FStore) then
    Exit;

  // From the store too, or the next lookup would read the shared copy straight
  // back - and so would every other provider over the store
  for LKey in LKeys do
    try
      FStore.Delete(StoreKeyFor(LKey), MCP_COLLECTION_OAUTH_METADATA);
      FStore.Delete(StoreKeyFor(LKey), MCP_COLLECTION_OAUTH_KEYS);
    except
      on E: Exception do
        Logger.LogWarning('OAuth cache: cannot drop "%s" from the store: %s', [LKey, E.Message]);
    end;
end;

{ TOAuthMetadataProxyCache }

constructor TOAuthMetadataProxyCache.Create(const AStore: IKeyValue; ATTLSeconds,
  AMaxEntries: Integer);
begin
  inherited Create;
  FStore := AStore;
  FLock := TCriticalSection.Create;
  FEntries := TObjectDictionary<string, TEntry>.Create([doOwnsValues]);
  FTouched := TList<string>.Create;
  FTTLSeconds := ATTLSeconds;
  FMaxEntries := AMaxEntries;
end;

destructor TOAuthMetadataProxyCache.Destroy;
begin
  FTouched.Free;
  FEntries.Free;
  FLock.Free;
  inherited;
end;

class function TOAuthMetadataProxyCache.KeyFor(const AUpstream,
  AProxyUrl: string): string;
begin
  // Both halves: the upstream is where the document came from, the proxy URL is the
  // "issuer" it was rewritten to carry. A stored document is reusable only for a
  // request that would have produced the same pair.
  Result := AUpstream + PROXY_CACHE_KEY_SEPARATOR + AProxyUrl;
end;

function TOAuthMetadataProxyCache.Touch(const AKey: string): string;
begin
  // Hashed: the key holds a line feed, which no store key may, and two URLs of
  // any length
  Result := HashedStoreKey(AKey);

  FLock.Enter;
  try
    if not FTouched.Contains(Result) then
      FTouched.Add(Result);
  finally
    FLock.Leave;
  end;
end;

function TOAuthMetadataProxyCache.IsFresh(AEntry: TEntry): Boolean;
begin
  // Age, measured with a clock that only goes forward. The wall clock is not one: an
  // NTP correction backwards would extend every entry's life by however far it moved.
  Result := Assigned(AEntry) and
    ((TThread.GetTickCount64 - AEntry.FetchedAt) < UInt64(FTTLSeconds) * 1000);
end;

procedure TOAuthMetadataProxyCache.MakeRoom;
var
  LStale: TArray<string>;
  LOldestKey: string;
  LOldestAt: UInt64;
  LPair: TPair<string, TEntry>;
  LKey: string;
begin
  // Called under the lock, with the cap reached. The expired entries are dead weight,
  // so they go first; only if there were none does a live one have to.
  LStale := [];
  for LPair in FEntries do
    if not IsFresh(LPair.Value) then
      LStale := LStale + [LPair.Key];

  for LKey in LStale do
    FEntries.Remove(LKey);

  if FEntries.Count < FMaxEntries then
    Exit;

  LOldestKey := '';
  LOldestAt := 0;
  for LPair in FEntries do
    if (LOldestKey = '') or (LPair.Value.FetchedAt < LOldestAt) then
    begin
      LOldestKey := LPair.Key;
      LOldestAt := LPair.Value.FetchedAt;
    end;

  if LOldestKey <> '' then
    FEntries.Remove(LOldestKey);
end;

function TOAuthMetadataProxyCache.TryGet(const AKey: string; out AContent: string): Boolean;
var
  LEntry: TEntry;
begin
  AContent := '';

  if Assigned(FStore) then
  begin
    try
      Result := FStore.TryGet(Touch(AKey), MCP_COLLECTION_OAUTH_PROXY, AContent);
    except
      on E: Exception do
      begin
        Logger.LogWarning('OAuth proxy cache: cannot read from the store: %s', [E.Message]);
        AContent := '';
        Result := False;
      end;
    end;
    Exit;
  end;

  FLock.Enter;
  try
    Result := FEntries.TryGetValue(AKey, LEntry) and IsFresh(LEntry);
    if Result then
      AContent := LEntry.Content;
  finally
    FLock.Leave;
  end;
end;

procedure TOAuthMetadataProxyCache.Put(const AKey, AContent: string);
var
  LEntry: TEntry;
begin
  if Assigned(FStore) then
  begin
    // A TTL of zero would be "no expiry" to a store: such a document is not kept
    if FTTLSeconds <= 0 then
      Exit;

    try
      FStore.Put(Touch(AKey), AContent, MCP_COLLECTION_OAUTH_PROXY, FTTLSeconds);
    except
      on E: Exception do
        Logger.LogWarning('OAuth proxy cache: cannot write to the store: %s', [E.Message]);
    end;
    Exit;
  end;

  FLock.Enter;
  try
    if not FEntries.TryGetValue(AKey, LEntry) then
    begin
      if FEntries.Count >= FMaxEntries then
        MakeRoom;
      LEntry := TEntry.Create;
      FEntries.Add(AKey, LEntry);
    end;

    LEntry.Content := AContent;
    LEntry.FetchedAt := TThread.GetTickCount64;
  finally
    FLock.Leave;
  end;
end;

procedure TOAuthMetadataProxyCache.Clear;
var
  LTouched: TArray<string>;
  LKey: string;
begin
  FLock.Enter;
  try
    FEntries.Clear;
    LTouched := FTouched.ToArray;
    FTouched.Clear;
  finally
    FLock.Leave;
  end;

  if not Assigned(FStore) then
    Exit;

  // Deleted rather than hidden behind a generation: the key is built from
  // configuration, so this instance only ever touches one or two, and a delete
  // also reaches every other server over the store holding the same document
  for LKey in LTouched do
    try
      FStore.Delete(LKey, MCP_COLLECTION_OAUTH_PROXY);
    except
      on E: Exception do
        Logger.LogWarning('OAuth proxy cache: cannot drop an entry from the store: %s', [E.Message]);
    end;
end;

end.
