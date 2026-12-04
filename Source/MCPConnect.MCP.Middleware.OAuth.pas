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
unit MCPConnect.MCP.Middleware.OAuth;

{
  OAuth enforcement, as one transport middleware: the whole of what an MCP
  server does about OAuth 2.1 in front of a request.

  Two jobs, and they are the same job seen from the two ends of the handshake:

  - it answers the discovery endpoints a client reads before it has a token -
    "/.well-known/oauth-protected-resource" (RFC 9728) and, when the metadata
    proxy is enabled, the authorization server document republished under
    "/oauth-proxy" (RFC 8414 / OIDC Discovery). These never reach the
    dispatcher: the middleware writes the answer and does not call Next;

  - it validates the bearer token of everything else, and refuses with a 401
    carrying the WWW-Authenticate challenge that points a client at the
    discovery document above.

  Like the rest of MCPConnect.MCP.Middleware.Default it is registered by the
  configuration that turns the feature on - IOAuthConfig.AddAuthorizationServer -
  rather than by using this unit, and can be removed or replaced on
  Server.Middleware like any other.
}

interface

{$I MCPConnect.inc}

uses
  System.SysUtils, System.Classes, System.SyncObjs, System.Generics.Collections,

  MCPConnect.JRPC.Middleware;

type
  /// <summary>
  ///   Enforces OAuth 2.1 on a transport request, and answers the discovery
  ///   endpoints a client needs before it can carry a token.
  /// </summary>
  /// <remarks>
  ///   Inside the static token check (see TAuthTokenMiddleware) and inside CORS,
  ///   so that a 401 still carries the headers a browser needs to read it. What
  ///   it does is driven by IOAuthConfig: with no authorization server
  ///   configured it does nothing at all, which is what a server not using
  ///   OAuth wants.
  ///
  ///   STDIO is exempt: it carries no headers to put a token in, no URL for the
  ///   client to discover metadata at, and no 401 to answer with. A server
  ///   launched by its client over a pipe already runs with that client's
  ///   authority. A CORS preflight is exempt too - it carries no credentials by
  ///   definition.
  /// </remarks>
  TOAuthMiddleware = class(TMiddleware, ITransportMiddleware)
  private type
    TProxyCacheEntry = class
      Content: string;
      /// <summary>Monotonic tick, not wall time - see IsFresh.</summary>
      FetchedAt: UInt64;
    end;

    /// <summary>
    ///   The upstream metadata documents, kept for a while. Per process, not per
    ///   request: every client of one server asks for the same document, and it
    ///   changes about never.
    /// </summary>
    /// <remarks>
    ///   Keyed, because "per process" is wider than "per server": two TMCPServers
    ///   with the metadata proxy on would otherwise read one another's document,
    ///   foreign issuer, foreign jwks_uri and all. The key is the pair that decides
    ///   what a stored document says - the upstream it was fetched from, and the
    ///   proxy URL its "issuer" was rewritten to - so two servers sharing an upstream
    ///   but publishing at different URLs still keep their own copy.
    ///   Bounded: a key is built from configuration and never from anything a client
    ///   sends, so the cap is a safety net rather than a defence.
    /// </remarks>
    TProxyCache = class
    private
      FLock: TCriticalSection;
      FEntries: TObjectDictionary<string, TProxyCacheEntry>;
      FTTLSeconds: Integer;
      FMaxEntries: Integer;
      function IsFresh(AEntry: TProxyCacheEntry): Boolean;
      procedure MakeRoom;
    public
      constructor Create(ATTLSeconds, AMaxEntries: Integer);
      destructor Destroy; override;
      class function KeyFor(const AUpstream, AProxyUrl: string): string; static;
      function TryGet(const AKey: string; out AContent: string): Boolean;
      procedure Store(const AKey, AContent: string);
      procedure Clear;
    end;
  private
    class var FProxyCache: TProxyCache;
    class constructor Create;
    class destructor Destroy;
  public
    /// <summary>
    ///   Drops every cached upstream metadata document, so the next request for one
    ///   fetches it again. For a host that reconfigures its authorization servers
    ///   while running, and for tests, which would otherwise depend on their order.
    /// </summary>
    class procedure ClearProxyCache;

    /// <summary>
    ///   Just inside the static token check: both identify the caller, and the
    ///   two are alternatives more often than not, but a server running both
    ///   wants the cheap comparison to have gone first.
    /// </summary>
    class function DefaultPriority: Integer; override;

    procedure Handle(AContext: TMiddlewareContext; const AChain: TMiddlewareChain);
  end;

implementation

uses
  System.JSON, System.DateUtils, System.Net.HttpClient,

  Logify,
  JRPC.Core,
  Neon.Core.Persistence,
  Neon.Core.Persistence.JSON,
  Neon.Core.Utils,

  MCPConnect.MCP.Types.Base,
  MCPConnect.Configuration.Auth,
  MCPConnect.Security.Jwks,
  MCPConnect.Security.Token,
  MCPConnect.Transport.MediaType,
  MCPConnect.Transport.Base;

resourcestring
  SOAuthValidatorNotConfigured = 'A bearer token was received but no token validator is ' +
    'registered: the request is rejected. See IOAuthConfig.SetTokenValidatorClass.';
  SOAuthValidatorNotSupportedFmt = 'The registered token validator [%s] does not expose ' +
    'ITokenValidator: the request is rejected';
  SOAuthEmptyBearerToken = 'The Bearer scheme was used with no token behind it';

const
  /// <summary>How long a proxied upstream metadata document is kept, in seconds.</summary>
  ProxyCacheTTL = 300;

  /// <summary>
  ///   How many of them at once. One per proxying server in the process, so this is
  ///   far more than a process will use; past it the stale entries go first, then the
  ///   oldest.
  /// </summary>
  ProxyCacheMaxEntries = 16;

  /// <summary>Joins the two halves of a cache key; neither half can contain it.</summary>
  ProxyCacheKeySeparator = #10;

  /// <summary>
  ///   How long a client may reuse the protected resource metadata document, in
  ///   seconds. It is built from configuration that does not change while the server
  ///   runs, and a client reads it before every authorization it starts.
  /// </summary>
  ResourceMetadataCacheSeconds = 3600;

/// <summary>
///   Fetches one authorization server metadata candidate and answers it only if it
///   is usable: 200, inside the size limit, a JSON object, and declaring the issuer
///   it was asked for. Otherwise nil, with AError saying which of those failed.
///   The caller owns what comes back.
/// </summary>
/// <remarks>
///   The issuer check is RFC 8414 section 3.3, and it is what ties the document
///   about to be republished back to the configured upstream: without it, whatever
///   answers at a well-known URL decides where this proxy sends its clients to
///   authorize. Applied to every candidate, so trying more of them cannot widen what
///   is accepted. TOAuthConfig.SameIssuer is the one comparator for this across the
///   OAuth code: it folds the authority case (RFC 3986) and leaves the path exact,
///   because two paths differing in case are two different authorization servers.
/// </remarks>
function TryFetchDiscoveryDocument(AHttp: THTTPClient; const AUrl, AIssuer: string; out AError: string): TJSONObject;
const
  MaxDocumentLength = 1024 * 1024;
var
  LResponse: IHTTPResponse;
  LBody, LDocIssuer: string;
  LValue: TJSONValue;
begin
  Result := nil;
  AError := '';

  try
    LResponse := AHttp.Get(AUrl);
  except
    // Unreachable is this candidate failing, not the search: an upstream that
    // publishes at one of the other two shapes is still discoverable.
    on E: Exception do
    begin
      AError := E.Message;
      Exit;
    end;
  end;

  if LResponse.StatusCode <> HTTP_CODE_OK then
  begin
    AError := Format('HTTP %d', [LResponse.StatusCode]);
    Exit;
  end;

  LBody := LResponse.ContentAsString;
  if LBody.Length > MaxDocumentLength then
  begin
    AError := 'the document exceeds the 1 MB size limit';
    Exit;
  end;

  LValue := TJSONObject.ParseJSONValue(LBody, True, True);
  if not (LValue is TJSONObject) then
  begin
    LValue.Free;
    AError := 'the document is not a JSON object';
    Exit;
  end;

  if not TJSONObject(LValue).TryGetValue<string>('issuer', LDocIssuer) or
     not TOAuthConfig.SameIssuer(LDocIssuer, AIssuer) then
  begin
    LValue.Free;
    AError := Format('it declares the issuer "%s"', [LDocIssuer]);
    Exit;
  end;

  Result := TJSONObject(LValue);
end;

{ TOAuthMiddleware.TProxyCache }

constructor TOAuthMiddleware.TProxyCache.Create(ATTLSeconds, AMaxEntries: Integer);
begin
  inherited Create;
  FLock := TCriticalSection.Create;
  FEntries := TObjectDictionary<string, TProxyCacheEntry>.Create([doOwnsValues]);
  FTTLSeconds := ATTLSeconds;
  FMaxEntries := AMaxEntries;
end;

destructor TOAuthMiddleware.TProxyCache.Destroy;
begin
  FEntries.Free;
  FLock.Free;
  inherited;
end;

class function TOAuthMiddleware.TProxyCache.KeyFor(const AUpstream,
  AProxyUrl: string): string;
begin
  // Both halves: the upstream is where the document came from, the proxy URL is the
  // "issuer" it was rewritten to carry. A stored document is reusable only for a
  // request that would have produced the same pair.
  Result := AUpstream + ProxyCacheKeySeparator + AProxyUrl;
end;

function TOAuthMiddleware.TProxyCache.IsFresh(AEntry: TProxyCacheEntry): Boolean;
begin
  // Age, measured with a clock that only goes forward. The wall clock is not one: an
  // NTP correction backwards would extend every entry's life by however far it moved.
  Result := Assigned(AEntry) and
    ((TThread.GetTickCount64 - AEntry.FetchedAt) < UInt64(FTTLSeconds) * 1000);
end;

procedure TOAuthMiddleware.TProxyCache.MakeRoom;
var
  LStale: TArray<string>;
  LOldestKey: string;
  LOldestAt: TDateTime;
  LPair: TPair<string, TProxyCacheEntry>;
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

function TOAuthMiddleware.TProxyCache.TryGet(const AKey: string; out AContent: string): Boolean;
var
  LEntry: TProxyCacheEntry;
begin
  FLock.Enter;
  try
    Result := FEntries.TryGetValue(AKey, LEntry) and IsFresh(LEntry);
    if Result then
      AContent := LEntry.Content;
  finally
    FLock.Leave;
  end;
end;

procedure TOAuthMiddleware.TProxyCache.Store(const AKey, AContent: string);
var
  LEntry: TProxyCacheEntry;
begin
  FLock.Enter;
  try
    if not FEntries.TryGetValue(AKey, LEntry) then
    begin
      if FEntries.Count >= FMaxEntries then
        MakeRoom;
      LEntry := TProxyCacheEntry.Create;
      FEntries.Add(AKey, LEntry);
    end;

    LEntry.Content := AContent;
    LEntry.FetchedAt := TThread.GetTickCount64;
  finally
    FLock.Leave;
  end;
end;

procedure TOAuthMiddleware.TProxyCache.Clear;
begin
  FLock.Enter;
  try
    FEntries.Clear;
  finally
    FLock.Leave;
  end;
end;

{ TOAuthMiddleware }

class constructor TOAuthMiddleware.Create;
begin
  FProxyCache := TProxyCache.Create(ProxyCacheTTL, ProxyCacheMaxEntries);
end;

class destructor TOAuthMiddleware.Destroy;
begin
  FProxyCache.Free;
end;

class procedure TOAuthMiddleware.ClearProxyCache;
begin
  FProxyCache.Clear;
end;

class function TOAuthMiddleware.DefaultPriority: Integer;
begin
  Result := MW_PRIORITY_AUTHENTICATION + 100;
end;

procedure TOAuthMiddleware.Handle(AContext: TMiddlewareContext;
  const AChain: TMiddlewareChain);
var
  LRequest: TMCPTransportRequest;
  LResponse: TMCPTransportResponse;
  LConfig: TOAuthConfig;

  function ValidateAccessToken(const AToken: string): TTokenValidationResult;
  var
    LInstance: TObject;
    LValidator: ITokenValidator;
  begin
    // Fail-closed: with no validator registered no token can be trusted, so none is
    // accepted. TOAuthConfig.ApplyConfig logs a warning about this at startup.
    if not Assigned(LConfig.TokenValidatorClass) then
    begin
      Logger.LogWarning(SOAuthValidatorNotConfigured);
      Exit(TTokenValidationResult.Fail(TTokenValidationErrorCode.InvalidToken, ''));
    end;

    try
      // Built through RTTI so that a validator is bound to nothing but ITokenValidator:
      // no base class of ours, no constructor of ours. SetTokenValidatorClass already
      // refused any class that does not implement the interface, so the Supports below
      // is a belt-and-braces check rather than the real gate.
      LInstance := TRttiUtils.CreateInstance(LConfig.TokenValidatorClass);
      if not Supports(LInstance, ITokenValidator, LValidator) then
      begin
        LInstance.Free;
        Logger.LogError(SOAuthValidatorNotSupportedFmt,
          [LConfig.TokenValidatorClass.ClassName]);
        Exit(TTokenValidationResult.Fail(TTokenValidationErrorCode.InvalidToken, ''));
      end;

      // LValidator is the only reference held: the instance is destroyed when this
      // method returns, which is why an implementation has to be reference counted.
      // The access token it fills in is the one already in the request context, so
      // whatever it puts there is what the tools are injected with.
      Result := LValidator.Validate(AContext.RPCContext, AToken,
        AContext.Find<TMCPAccessToken>);
    except
      // A failing validator must look exactly like an invalid token: never a 500, and
      // never a message that tells a client whether it hit a bug or a rejected token.
      on E: Exception do
      begin
        Logger.LogError('Token validation failed with an exception: %s', [E.Message]);
        Result := TTokenValidationResult.Fail(TTokenValidationErrorCode.InvalidToken, '');
      end;
    end;
  end;

  procedure SendUnauthorized(const AResult: TTokenValidationResult);
  var
    LScopes: TArray<string>;
  begin
    // On the initial 401 (no token yet) advertise what the client should ask for: the
    // scopes this resource requires and the ones it supports. A client that does not
    // fall back to the metadata's "scopes_supported" then still requests them - which
    // is what an "optional" Keycloak scope needs before the server adds it to the
    // token. An insufficient_scope refusal keeps naming the required scopes only.
    if AResult.ErrorCode = TTokenValidationErrorCode.InsufficientScope then
      LScopes := LConfig.RequiredScopes
    else
      LScopes := TMCPScopeList.Merge(LConfig.RequiredScopes, LConfig.ScopesSupported);

    LResponse.Code := HTTP_CODE_UNAUTHORIZED;
    LResponse.SetHeader('WWW-Authenticate',
      BuildBearerChallenge(LConfig.Realm, LConfig.ResourceMetadata, AResult, LScopes));
  end;

  procedure SendProtectedResourceMetadata;
  var
    LMetadata: TOAuthProtectedResourceMetadata;
  begin
    LResponse.Code := HTTP_CODE_OK;
    LResponse.ContentType := TMediaType.APPLICATION_JSON;
    LResponse.SetHeader('Cache-Control',
      Format('public, max-age=%d', [ResourceMetadataCacheSeconds]));

    LMetadata := TOAuthProtectedResourceMetadata.Create;
    try
      LMetadata.Resource := LConfig.Resource;
      LMetadata.AuthorizationServers := LConfig.AuthorizationServers;
      LMetadata.ScopesSupported := LConfig.ScopesSupported;

      // RFC 9728 section 2 makes this optional and the MCP specification tells a
      // client to assume "header" without it - but assuming is what it would be
      // doing. TOAuthMiddleware reads a token from the Authorization header and from
      // nowhere else, so one member says it instead.
      LMetadata.BearerMethodsSupported := ['header'];

      LResponse.Content := TNeon.ObjectToJSONString(LMetadata, TNeonConfiguration.Snake);
    finally
      LMetadata.Free;
    end;
  end;

  procedure SendMetadataProxy;
  const
    RequestTimeoutMs = 10000;

    // Built through TJSONObject rather than interpolated: an upstream status line or an
    // exception message carrying a quote or a line break would otherwise produce a body
    // that is not JSON at all, and the client would report a parse error instead of what
    // actually went wrong.
    function ErrorBody(const AMessage: string): string;
    var
      LJSON: TJSONObject;
    begin
      LJSON := TJSONObject.Create;
      try
        LJSON.AddPair('error', AMessage);
        Result := LJSON.ToJSON;
      finally
        LJSON.Free;
      end;
    end;

  begin
    LResponse.ContentType := TMediaType.APPLICATION_JSON;

    // The same lifetime this server keeps the document for: telling a client to hold
    // it longer than the upstream is re-read would only make the two disagree.
    LResponse.SetHeader('Cache-Control', Format('public, max-age=%d', [ProxyCacheTTL]));

    // Inside the handler that answers 502: reading the key needs the resource URL,
    // and a configuration that cannot produce one is an upstream this request has no
    // way to reach, not a bug in the request.
    try
      var LUpstream := LConfig.MetadataProxyUpstream.TrimRight(['/']);
      var LCacheKey := TProxyCache.KeyFor(LUpstream, LConfig.MetadataProxyUrl);

      var LCached: string;
      if FProxyCache.TryGet(LCacheKey, LCached) then
      begin
        LResponse.Code := HTTP_CODE_OK;
        LResponse.Content := LCached;
        Exit;
      end;

      var LHttp := THTTPClient.Create;
      try
        LHttp.ConnectionTimeout := RequestTimeoutMs;
        LHttp.ResponseTimeout := RequestTimeoutMs;
        LHttp.HandleRedirects := False;

        // The three URLs the MCP authorization specification prescribes, in its
        // order, which is what the key path already walks (DiscoveryUrlsFor): asking
        // only for the OpenID Connect document left an authorization server that is
        // OAuth 2.1 and not OpenID Connect unproxyable, answering 502 to a client
        // whose identity provider was working perfectly well.
        var LJSON: TJSONObject := nil;
        var LReport: TArray<string> := [];
        var LError := '';

        for var LCandidate in TOAuthMetadataProvider.DiscoveryUrlsFor(LUpstream) do
        begin
          LJSON := TryFetchDiscoveryDocument(LHttp, LCandidate, LUpstream, LError);
          if Assigned(LJSON) then
            Break;

          LReport := LReport + [Format('%s (%s)', [LCandidate, LError])];
        end;

        if not Assigned(LJSON) then
        begin
          // Every candidate that failed, and why: with three shapes in play, one
          // status code leaves an operator guessing which URL was even asked for.
          LResponse.Code := HTTP_CODE_BADGATEWAY;
          LResponse.Content := ErrorBody(Format(
            'No usable authorization server metadata for "%s": %s',
            [LUpstream, string.Join('; ', LReport)]));
          Exit;
        end;

        try
          var LMethods: TJSONArray;
          if not (LJSON.TryGetValue<TJSONArray>('code_challenge_methods_supported', LMethods) and (LMethods.Count > 0)) then
          begin
            var LExisting := LJSON.RemovePair('code_challenge_methods_supported');
            LExisting.Free;
            var LNewMethods := TJSONArray.Create;
            LNewMethods.Add('S256');
            LJSON.AddPair('code_challenge_methods_supported', LNewMethods);
          end;

          // Per RFC 8414 §3.3, "issuer" must exactly match the URL the metadata
          // document was retrieved from, i.e. this proxy's own URL - not the
          // upstream authorization server's issuer - or strict MCP OAuth clients
          // reject the document with an issuer mismatch.
          //
          // This is a trade rather than a correction, so think before removing it.
          // The upstream server keeps minting its own issuer everywhere else, so a
          // client checking the "iss" of the authorization response (RFC 9207, which
          // OAuth 2.1 requires) now sees a mismatch instead. A proxy that only patches
          // the document cannot make both checks pass; taking this line out just moves
          // the failure from before the redirect to after it. IOAuthConfig.
          // EnableMetadataProxy documents the choice and the server warns about it at
          // startup. Access tokens are unaffected: they carry the upstream "iss", which
          // is what TOAuthConfig.TrustedIssuers resolves to when the proxy is enabled.
          var LExistingIssuer := LJSON.RemovePair('issuer');
          LExistingIssuer.Free;
          LJSON.AddPair('issuer', LConfig.MetadataProxyUrl);

          LResponse.Code := HTTP_CODE_OK;
          LResponse.Content := LJSON.ToJSON;
          FProxyCache.Store(LCacheKey, LResponse.Content);
        finally
          LJSON.Free;
        end;
      finally
        LHttp.Free;
      end;
    except
      on E: Exception do
      begin
        LResponse.Code := HTTP_CODE_BADGATEWAY;
        LResponse.Content := ErrorBody(E.Message);
      end;
    end;
  end;

begin
  LConfig := AContext.Find<TOAuthConfig>;

  if not Assigned(LConfig) or (Length(LConfig.AuthorizationServers) < 1) or
     not AContext.TryFind<TMCPTransportRequest>(LRequest) or
     not AContext.TryFind<TMCPTransportResponse>(LResponse) then
  begin
    AChain.Next(AContext);
    Exit;
  end;

  // STDIO carries none of this, and a preflight carries no credentials.
  if (LRequest.Protocol = TTransportProtocol.Stdio) or
     SameText(LRequest.Command, 'OPTIONS') then
  begin
    AChain.Next(AContext);
    Exit;
  end;

  // The discovery endpoints: a client reads these before it has anything to
  // send, so they are answered here, without a token, and go no further.
  if SameText(LRequest.Command, 'GET') and
     LConfig.IsProtectedResourceMetadataUrl(LRequest.Url) then
  begin
    SendProtectedResourceMetadata();
    Exit;
  end;

  if LConfig.MetadataProxyEnabled and (LRequest.Command = 'GET') and
     LConfig.IsMetadataProxyUrl(LRequest.Url) then
  begin
    SendMetadataProxy();
    Exit;
  end;

  var LAuthHeader := LRequest.Authorization;
  if not LAuthHeader.StartsWith(BearerPrefix, True) then
  begin
    SendUnauthorized(TTokenValidationResult.Fail(TTokenValidationErrorCode.None, ''));
    Exit;
  end;

  var LToken := LAuthHeader.Substring(Length(BearerPrefix)).Trim;
  if LToken = '' then
  begin
    // RFC 6750 section 3.1 invalid_request: the scheme was named and no credentials
    // came with it, so there is nothing to have rejected. Not the bare challenge a
    // request carrying no Authorization header gets - this client did try, and has
    // to be told the attempt was unusable rather than left to guess at its token.
    SendUnauthorized(TTokenValidationResult.Fail(
      TTokenValidationErrorCode.InvalidRequest, SOAuthEmptyBearerToken));
    Exit;
  end;

  var LResult := ValidateAccessToken(LToken);
  if not LResult.Success then
  begin
    SendUnauthorized(LResult);
    Exit;
  end;

  // An OAuth token names its caller: what tells the response cache and the
  // per-user storage that this request has an identity, not just a token
  var LIdentity := AContext.Find<TMCPAccessToken>;
  if Assigned(LIdentity) then
    LIdentity.Authenticated := True;

  AChain.Next(AContext);
end;

end.
