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

/// <summary>
///   The server-side response cache (MCPConnect.MCP.Middleware.Caching),
///   driven end to end through TMCPTransportHandler: what is cached, under
///   which key, for whom, what is never stored, how it is invalidated, and
///   that nothing it does can fail a request or leak.
/// </summary>
unit MCPConnect.Tests.MCP.Middleware.Caching;

interface

uses
  System.SysUtils, System.Classes, System.JSON,
  DUnitX.TestFramework,

  WalKey.Core,

  MCPConnect.Configuration.MCP,
  MCPConnect.Configuration.Storage,
  MCPConnect.JRPC.Middleware,
  MCPConnect.MCP.Middleware,
  MCPConnect.MCP.Middleware.Caching,
  MCPConnect.MCP.Server,
  MCPConnect.MCP.Types.Base,
  MCPConnect.MCP.Types.Tools,
  MCPConnect.Transport.Base;

type
  /// <summary>
  ///   A response writer that streams nothing, and says whether it could.
  /// </summary>
  TCachingTestWriter = class(TMCPTransportWriter)
  private
    FStreams: Boolean;
  public
    constructor Create(AStreams: Boolean);
    procedure Write(const AValue: string); override;
    function Connected: Boolean; override;
    function SupportsStreaming: Boolean; override;
  end;

  /// <summary>
  ///   Sees what the cache answers, from outside it: a universal middleware
  ///   with a lower priority wraps the caching one.
  /// </summary>
  TCacheResultProbe = class(TMiddleware, IMCPMiddleware)
  public
    class var OwnsItems: Boolean;
    class var ContentClass: string;
    function Handle(AContext: TMiddlewareContext; AParams: TRequestMetaParams;
      const AChain: TMCPChain): TBaseResult;
  end;

  /// <summary>
  ///   A typed tools/list middleware that counts how often it runs.
  /// </summary>
  TCountingListToolsMiddleware = class(TMiddleware, IListToolsMiddleware)
  public
    class var Runs: Integer;
    function Handle(AContext: TMiddlewareContext; AParams: TPaginatedRequestParams;
      const AChain: TListToolsChain): TListToolsResult;
  end;

  /// <summary>
  ///   A universal middleware that counts how often it runs, at whatever
  ///   priority it is registered with.
  /// </summary>
  TCountingUniversalMiddleware = class(TMiddleware, IMCPMiddleware)
  public
    class var Runs: Integer;
    function Handle(AContext: TMiddlewareContext; AParams: TRequestMetaParams; const AChain: TMCPChain): TBaseResult;
  end;

  /// <summary>
  ///   A server with the test features, and a way to drive a request through
  ///   the real transport handler.
  /// </summary>
  TCachingTestBase = class(TObject)
  protected
    FServer: TMCPServer;
    FStreams: Boolean;
    FToken: string;
    FNow: TDateTime;

    /// <summary>
    ///   Names the server and turns off the header and origin checks, which
    ///   these requests do not satisfy and these tests are not about.
    /// </summary>
    procedure ConfigureServer(ARegisterFeatures: Boolean = True);

    function Storage: IStorageConfig;
    function Caching: TMCPResponseCaching;

    /// <summary>
    ///   A clock reading FNow, for a store whose entries expire on demand.
    /// </summary>
    function Clock: TKVClock;

    /// <summary>
    ///   The whole response to one request.
    /// </summary>
    function Send(const AMethod: string; const AParams: string = '';
      const AMetaExtra: string = ''): string;

    /// <summary>
    ///   The "result" member of one request's response, as JSON; '' when
    ///   there is none.
    /// </summary>
    function Call(const AMethod: string; const AParams: string = '';
      const AMetaExtra: string = ''): string;

    /// <summary>
    ///   The keys the raw store holds in one MCPConnect collection.
    /// </summary>
    function RawKeys(const ACollection: string): TArray<string>;
  public
    [Setup]
    procedure Setup();
    [TearDown]
    procedure TearDown();
  end;

  [TestFixture]
  TResponseCachingTest = class(TCachingTestBase)
  public
    [Test]
    procedure TestAHitRunsTheOperationOnce();
    [Test]
    procedure TestARestoredReadKeepsItsContent();
    [Test]
    procedure TestARestoredListOwnsItsItems();
    [Test]
    procedure TestAPagedHitServesEachPage();
    [Test]
    procedure TestEntriesExpire();
    [Test]
    procedure TestMetaDoesNotChangeTheKey();
    [Test]
    procedure TestArgumentsAndNameChangeTheKey();
    [Test]
    procedure TestAPromptIsCachedWhenEnabled();

    [Test]
    procedure TestTwoTokensNeverShareAnEntry();
    [Test]
    procedure TestNoSubjectBypassesTheCache();
    [Test]
    procedure TestAnonymousRequestsAreCached();
    [Test]
    procedure TestTheSharedTokenIsCachedAnonymously();

    [Test]
    procedure TestDiscoverIsSharedAcrossCallers();
    [Test]
    procedure TestDiscoverKeysTheListenBit();

    [Test]
    procedure TestACorruptValueIsAMiss();
    [Test]
    procedure TestAnotherFormatIsAQuietMiss();

    [Test]
    procedure TestRegisteringAToolRefreshesDiscover();
    [Test]
    procedure TestResourceUpdatedInvalidatesAnUnregisteredUri();
    [Test]
    procedure TestInvalidateListsMakesTheListsMiss();
    [Test]
    procedure TestSubscriptionsInvalidate();
    [Test]
    procedure TestSubscriptionsDoNothingWhenCachingIsOff();
    [Test]
    procedure TestAUriGenerationCarriesATTL();

    [Test]
    procedure TestVaryChangesTheKey();
    [Test]
    procedure TestAStoredPreferenceVariesTheKey();
    [Test]
    procedure TestFilterExcludesATarget();

    [Test]
    procedure TestAnMRTRRetryBypassesTheCache();
    [Test]
    procedure TestAnInputResponsesRetryBypassesTheCache();
    [Test]
    procedure TestInputRequiredIsNeverStored();
    [Test]
    procedure TestAnErrorResultIsNotStored();
    [Test]
    procedure TestACallThatNotifiedIsNotStored();

    [Test]
    procedure TestAHitSkipsTypedMiddleware();
    [Test]
    procedure TestAHitRunsAnApplicationMiddleware();
    [Test]
    procedure TestAHitSkipsAMiddlewareInsideTheCache();
    [Test]
    procedure TestARefusedWriteStillAnswers();
    [Test]
    procedure TestStatsAreMirroredIntoMetrics();
    [Test]
    procedure TestMetricsCanBeTurnedOff();
  end;

const
  /// <summary>
  ///   What a conforming 2026-07-28 request carries in "_meta".
  /// </summary>
  CACHE_TEST_META =
    '"io.modelcontextprotocol/protocolVersion":"2026-07-28",' +
    '"io.modelcontextprotocol/clientCapabilities":{}';

implementation

uses
  System.DateUtils, System.Hash,

  JRPC.Core,
  JRPC.Classes,

  WalKey.Stores.Memory,

  MCPConnect.Configuration.Auth,
  MCPConnect.Metrics,
  MCPConnect.Storage,
  MCPConnect.MCP.Attributes,
  MCPConnect.MCP.Types.Mrtr,
  MCPConnect.MCP.Types.Prompts,
  MCPConnect.MCP.Types.Resources,
  MCPConnect.MCP.Types.Notifications;

var
  GToolRuns: Integer;
  GReadRuns: Integer;
  GPromptRuns: Integer;
  GVary: string;

type
  TCachedFeatures = class(TObject)
  private
    [Context] FQueue: TMCPMessageQueue;
  public
    [McpTool('echo', 'Echoes its text')]
    function Echo([McpParam('text', 'What to echo')] const text: string): string;

    [McpTool('other', 'Another tool')]
    function Other: string;

    [McpTool('fail', 'Ends in an error')]
    function Fail: TCallToolResult;

    [McpTool('chatty', 'Emits a notification on the way')]
    function Chatty: string;

    [McpResource('doc', 'res://doc', 'text/plain', 'A text resource')]
    function Doc: string;

    [McpResource('blob', 'res://blob', 'application/octet-stream', 'A blob resource')]
    function Blob: TStream;

    [McpResource('needs_input', 'res://needs-input', 'text/plain', 'Asks first')]
    function NeedsInput: TInputRequiredResult;

    [McpTemplate('item', 'res://items/{id}', 'text/plain', 'One item')]
    function Item([McpParam('id', 'The item id')] const id: string): string;

    [McpPrompt('greet', 'Greet', 'Greets someone')]
    function Greet: TPromptMessages;
  end;

{ TCachedFeatures }

function TCachedFeatures.Echo(const text: string): string;
begin
  Inc(GToolRuns);
  Result := 'echo:' + text;
end;

function TCachedFeatures.Other: string;
begin
  Inc(GToolRuns);
  Result := 'other';
end;

function TCachedFeatures.Fail: TCallToolResult;
begin
  Inc(GToolRuns);
  Result := TCallToolResult.Create;
  Result.IsError := True;
end;

function TCachedFeatures.Chatty: string;
begin
  Inc(GToolRuns);
  FQueue.Enqueue(TMCPNotification.LogMessage(TMCPLogLevel.Warning, 'something happened'));
  Result := 'chatted';
end;

function TCachedFeatures.Doc: string;
begin
  Inc(GReadRuns);
  Result := 'the doc';
end;

function TCachedFeatures.Blob: TStream;
begin
  Inc(GReadRuns);
  Result := TStringStream.Create('blob bytes');
end;

function TCachedFeatures.NeedsInput: TInputRequiredResult;
begin
  Inc(GReadRuns);
  Result := TInputRequiredResult.Create;
  Result.RequestState := 'a-state';
end;

function TCachedFeatures.Item(const id: string): string;
begin
  Inc(GReadRuns);
  Result := 'item ' + id;
end;

function TCachedFeatures.Greet: TPromptMessages;
begin
  Inc(GPromptRuns);
  Result := TPromptMessages.Create;
end;

{ TCachingTestWriter }

constructor TCachingTestWriter.Create(AStreams: Boolean);
begin
  inherited Create;
  FStreams := AStreams;
end;

procedure TCachingTestWriter.Write(const AValue: string);
begin
  // Nothing streams in these tests
end;

function TCachingTestWriter.Connected: Boolean;
begin
  Result := True;
end;

function TCachingTestWriter.SupportsStreaming: Boolean;
begin
  Result := FStreams;
end;

{ TCacheResultProbe }

function TCacheResultProbe.Handle(AContext: TMiddlewareContext;
  AParams: TRequestMetaParams; const AChain: TMCPChain): TBaseResult;
begin
  Result := AChain.Next(AContext, AParams);

  if Result is TListToolsResult then
    OwnsItems := TListToolsResult(Result).Tools.OwnsObjects;

  if (Result is TReadResourceResult) and (TReadResourceResult(Result).Contents.Count > 0) then
    ContentClass := TReadResourceResult(Result).Contents[0].ClassName;
end;

{ TCountingUniversalMiddleware }

function TCountingUniversalMiddleware.Handle(AContext: TMiddlewareContext; AParams: TRequestMetaParams; const AChain: TMCPChain): TBaseResult;
begin
  Inc(Runs);
  Result := AChain.Next(AContext, AParams);
end;

{ TCountingListToolsMiddleware }

function TCountingListToolsMiddleware.Handle(AContext: TMiddlewareContext;
  AParams: TPaginatedRequestParams; const AChain: TListToolsChain): TListToolsResult;
begin
  Inc(Runs);
  Result := AChain.Next(AContext, AParams);
end;

{ TCachingTestBase }

procedure TCachingTestBase.Setup;
begin
  FServer := TMCPServer.Create(nil);
  FStreams := False;
  FToken := '';
  FNow := EncodeDateTime(2026, 12, 4, 12, 0, 0, 0);

  GToolRuns := 0;
  GReadRuns := 0;
  GPromptRuns := 0;
  GVary := '';
  TCacheResultProbe.OwnsItems := False;
  TCacheResultProbe.ContentClass := '';
  TCountingListToolsMiddleware.Runs := 0;
  TCountingUniversalMiddleware.Runs := 0;
end;

procedure TCachingTestBase.TearDown;
begin
  FServer.Free;
  FServer := nil;
end;

procedure TCachingTestBase.ConfigureServer(ARegisterFeatures: Boolean);
begin
  FServer.Plugin.Configure<IMCPConfig>
    .Server
      .SetName('caching-test')
      .SetVersion('1.0.0')
    .BackToMCP
    .Security
      .SetHeaderValidation(TMCPValidationLevel.Off)
      .SetOriginPolicy(TMCPOriginPolicy.Off)
    .BackToMCP
  .ApplyConfig;

  if not ARegisterFeatures then
    Exit;

  FServer.Plugin.Configure<IMCPConfig>
    .Tools
      .RegisterClass(TCachedFeatures)
    .BackToMCP
    .Resources
      .RegisterClass(TCachedFeatures)
    .BackToMCP
    .Prompts
      .RegisterClass(TCachedFeatures)
    .BackToMCP
  .ApplyConfig;
end;

function TCachingTestBase.Storage: IStorageConfig;
begin
  Result := FServer.Plugin.Configure<IStorageConfig>;
end;

function TCachingTestBase.Caching: TMCPResponseCaching;
begin
  Result := Storage.Caching;
end;

function TCachingTestBase.Clock: TKVClock;
begin
  Result :=
    function: TDateTime
    begin
      Result := FNow;
    end;
end;

function TCachingTestBase.Send(const AMethod, AParams, AMetaExtra: string): string;
var
  LHandler: TMCPTransportHandler;
  LBody, LMeta, LContent, LToken: string;
begin
  LMeta := '"_meta":{' + CACHE_TEST_META;
  if AMetaExtra <> '' then
    LMeta := LMeta + ',' + AMetaExtra;
  LMeta := LMeta + '}';

  if AParams = '' then
    LBody := Format('{"jsonrpc":"2.0","id":1,"method":"%s","params":{%s}}', [AMethod, LMeta])
  else
    LBody := Format('{"jsonrpc":"2.0","id":1,"method":"%s","params":{%s,%s}}',
      [AMethod, AParams, LMeta]);

  LContent := '';
  LToken := FToken;
  LHandler := TMCPTransportHandler.Create(FServer, TCachingTestWriter.Create(FStreams));
  try
    LHandler.ProcessRequest(
      procedure (ARequest: TMCPTransportRequest)
      begin
        ARequest.Url := '/';
        ARequest.Command := 'POST';
        ARequest.Protocol := TTransportProtocol.StreamableHTTP;
        ARequest.Accept := 'application/json';
        ARequest.Content := LBody;
        if LToken <> '' then
          ARequest.SetHeader('Authorization', 'Bearer ' + LToken);
      end,
      procedure (AResponse: TMCPTransportResponse)
      begin
        LContent := AResponse.Content;
      end);
  finally
    LHandler.Free;
  end;

  Result := LContent;
end;

function TCachingTestBase.Call(const AMethod, AParams, AMetaExtra: string): string;
var
  LContent: string;
  LValue, LResult: TJSONValue;
begin
  Result := '';
  LContent := Send(AMethod, AParams, AMetaExtra);

  LValue := TJSONObject.ParseJSONValue(LContent);
  try
    if LValue is TJSONObject then
    begin
      LResult := TJSONObject(LValue).GetValue('result');
      if Assigned(LResult) then
        Result := LResult.ToJSON;
    end;
  finally
    LValue.Free;
  end;

  Assert.IsFalse(Result = '', AMethod + ' answered no result: ' + LContent);
end;

function TCachingTestBase.RawKeys(const ACollection: string): TArray<string>;
var
  LEnumerable: IKeyValueEnumerable;
begin
  Result := nil;
  if Supports(Caching.Raw, IKeyValueEnumerable, LEnumerable) then
    Result := LEnumerable.Keys(MCP_STORAGE_PREFIX_DEFAULT + MCP_STORAGE_SEPARATOR + ACollection);
end;

{ TResponseCachingTest }

procedure TResponseCachingTest.TestAHitRunsTheOperationOnce;
var
  LFirst, LSecond: string;
  LStats: TMCPCacheStats;
begin
  ConfigureServer();
  Storage
    .EnableResponseCaching
    .EnableToolCallCaching(['echo'], 60)
  .ApplyConfig;

  LFirst := Call('tools/call', '"name":"echo","arguments":{"text":"a"}');
  LSecond := Call('tools/call', '"name":"echo","arguments":{"text":"a"}');

  Assert.AreEqual(1, GToolRuns, 'the second call is answered from the cache');
  Assert.AreEqual(LFirst, LSecond);
  Assert.Contains(LSecond, 'echo:a', False);

  LStats := Caching.Stats(TMCPCacheOperation.CallTool);
  Assert.AreEqual(Int64(1), LStats.Misses);
  Assert.AreEqual(Int64(1), LStats.Hits);
  Assert.AreEqual(Int64(1), LStats.Stores);
end;

procedure TResponseCachingTest.TestARestoredReadKeepsItsContent;
var
  LFirst, LSecond: string;
begin
  ConfigureServer();
  FServer.Middleware.Add(TCacheResultProbe, MW_PRIORITY_CACHING - 100);
  Storage
    .SetCachePolicy(TMCPCacheOperation.ReadResource, 60)
  .ApplyConfig;

  LFirst := Call('resources/read', '"uri":"res://doc"');
  LSecond := Call('resources/read', '"uri":"res://doc"');
  Assert.AreEqual(1, GReadRuns);
  Assert.AreEqual(LFirst, LSecond, 'a hit answers exactly what the handler did');
  Assert.Contains(LSecond, '"text":"the doc"', False);
  Assert.AreEqual('TTextResourceContents', TCacheResultProbe.ContentClass);

  LFirst := Call('resources/read', '"uri":"res://blob"');
  LSecond := Call('resources/read', '"uri":"res://blob"');
  Assert.AreEqual(2, GReadRuns);
  Assert.AreEqual(LFirst, LSecond);
  Assert.Contains(LSecond, '"blob":"', False);
  Assert.AreEqual('TBlobResourceContents', TCacheResultProbe.ContentClass);
end;

procedure TResponseCachingTest.TestARestoredListOwnsItsItems;
begin
  ConfigureServer();
  FServer.Middleware.Add(TCacheResultProbe, MW_PRIORITY_CACHING - 100);
  Storage.EnableResponseCaching.ApplyConfig;

  Call('tools/list');
  Assert.IsFalse(TCacheResultProbe.OwnsItems, 'a live list is the registry''s');

  // Freed with the result: a leak here is reported for this test
  Call('tools/list');
  Assert.IsTrue(TCacheResultProbe.OwnsItems, 'a restored list owns what was decoded');
  Assert.AreEqual(Int64(1), Caching.Stats(TMCPCacheOperation.ListTools).Hits);
end;

procedure TResponseCachingTest.TestAPagedHitServesEachPage;
var
  LPage1, LPage2, LPage3: string;
  LCursor: string;

  function CursorOf(const AResult: string): string;
  var
    LValue: TJSONValue;
  begin
    Result := '';
    LValue := TJSONObject.ParseJSONValue(AResult);
    try
      if LValue is TJSONObject then
        Result := TJSONObject(LValue).GetValue<string>('nextCursor', '');
    finally
      LValue.Free;
    end;
  end;

begin
  ConfigureServer();
  FServer.Plugin.Configure<IMCPConfig>.Server.SetPageSize(1).BackToMCP.ApplyConfig;
  Storage.EnableResponseCaching.ApplyConfig;

  LPage1 := Call('tools/list');
  LCursor := CursorOf(LPage1);
  Assert.IsFalse(LCursor = '', LPage1);

  LPage2 := Call('tools/list', Format('"cursor":"%s"', [LCursor]));
  LCursor := CursorOf(LPage2);
  Assert.IsFalse(LCursor = '', LPage2);

  LPage3 := Call('tools/list', Format('"cursor":"%s"', [LCursor]));

  // The cursor is not part of the key: one entry, the whole list, paged on
  // every hit; the pages dropped from a restored list are freed
  Assert.AreEqual(Int64(2), Caching.Stats(TMCPCacheOperation.ListTools).Hits);
  Assert.Contains(LPage1, '"name":"chatty"', False);
  Assert.Contains(LPage2, '"name":"echo"', False);
  Assert.Contains(LPage3, '"name":"fail"', False);
  Assert.DoesNotContain(LPage2, '"name":"chatty"', False);
  Assert.DoesNotContain(LPage3, '"name":"echo"', False);
end;

procedure TResponseCachingTest.TestEntriesExpire;
begin
  ConfigureServer();
  Storage
    .SetStore(TKVMemoryStore.Create(Clock()))
    .EnableResponseCaching
  .ApplyConfig;

  Call('tools/list');
  Call('tools/list');
  Assert.AreEqual(Int64(1), Caching.Stats(TMCPCacheOperation.ListTools).Hits);

  FNow := IncSecond(FNow, MCP_CACHE_TTL_DEFAULT + 1);
  Call('tools/list');
  Assert.AreEqual(Int64(2), Caching.Stats(TMCPCacheOperation.ListTools).Misses,
    'an expired entry is a miss');
end;

procedure TResponseCachingTest.TestMetaDoesNotChangeTheKey;
begin
  ConfigureServer();
  Storage.EnableToolCallCaching(['echo'], 60).ApplyConfig;

  Call('tools/call', '"name":"echo","arguments":{"text":"a"}', '"progressToken":"one"');
  Call('tools/call', '"name":"echo","arguments":{"text":"a"}', '"progressToken":"two"');
  Call('tools/call', '"name":"echo","arguments":{"text":"a"}');

  Assert.AreEqual(1, GToolRuns, '_meta says nothing the answer depends on');
end;

procedure TResponseCachingTest.TestArgumentsAndNameChangeTheKey;
begin
  ConfigureServer();
  Storage.EnableToolCallCaching([], 60).ApplyConfig;

  Call('tools/call', '"name":"echo","arguments":{"text":"a"}');
  Call('tools/call', '"name":"echo","arguments":{"text":"b"}');
  Call('tools/call', '"name":"other"');
  Assert.AreEqual(3, GToolRuns);

  Assert.Contains(Call('tools/call', '"name":"echo","arguments":{"text":"b"}'), 'echo:b', False);
  Assert.Contains(Call('tools/call', '"name":"echo","arguments":{"text":"a"}'), 'echo:a', False);
  Assert.Contains(Call('tools/call', '"name":"other"'), 'other', False);
  Assert.AreEqual(3, GToolRuns, 'each was cached under its own key');
end;

procedure TResponseCachingTest.TestAPromptIsCachedWhenEnabled;
var
  LFirst, LSecond: string;
begin
  ConfigureServer();
  Storage.EnablePromptGetCaching(['greet'], 60).ApplyConfig;

  LFirst := Call('prompts/get', '"name":"greet"');
  LSecond := Call('prompts/get', '"name":"greet"');

  Assert.AreEqual(1, GPromptRuns);
  Assert.AreEqual(LFirst, LSecond);
end;

procedure TResponseCachingTest.TestTwoTokensNeverShareAnEntry;
var
  LStats: TMCPCacheStats;
begin
  ConfigureServer();
  FServer.Plugin.Configure<IAuthTokenConfig>
    .SetTokenValidator(
      function (AContext: TJRPCContext; const AToken: string;
        AIdentity: TMCPAccessToken): Boolean
      begin
        AIdentity.Subject := AToken;
        Result := True;
      end)
  .ApplyConfig;
  Storage.EnableResponseCaching.ApplyConfig;

  FToken := 'alice';
  Call('tools/list');
  FToken := 'bob';
  Call('tools/list');
  FToken := 'alice';
  Call('tools/list');

  LStats := Caching.Stats(TMCPCacheOperation.ListTools);
  Assert.AreEqual(Int64(2), LStats.Misses, 'bob is not served alice''s entry');
  Assert.AreEqual(Int64(1), LStats.Hits);
  Assert.AreEqual(2, Length(RawKeys(MCP_COLLECTION_CACHE)));
end;

procedure TResponseCachingTest.TestNoSubjectBypassesTheCache;
var
  LStats: TMCPCacheStats;
begin
  ConfigureServer();
  FServer.Plugin.Configure<IAuthTokenConfig>
    .SetTokenValidator(
      function (AContext: TJRPCContext; const AToken: string;
        AIdentity: TMCPAccessToken): Boolean
      begin
        // Accepted, and nobody in particular
        Result := True;
      end)
  .ApplyConfig;
  Storage.EnableResponseCaching.ApplyConfig;

  FToken := 'anything';
  Call('tools/list');
  Call('tools/list');

  LStats := Caching.Stats(TMCPCacheOperation.ListTools);
  Assert.AreEqual(Int64(2), LStats.Bypasses, 'no identity, no cache');
  Assert.AreEqual(Int64(0), LStats.Stores);
  Assert.AreEqual(Int64(0), LStats.Hits);
  Assert.AreEqual(0, Length(RawKeys(MCP_COLLECTION_CACHE)));
end;

procedure TResponseCachingTest.TestAnonymousRequestsAreCached;
begin
  ConfigureServer();
  Storage.EnableResponseCaching.ApplyConfig;

  Call('tools/list');
  Call('tools/list');

  Assert.AreEqual(Int64(1), Caching.Stats(TMCPCacheOperation.ListTools).Hits);
  Assert.Contains(RawKeys(MCP_COLLECTION_CACHE)[0], MCP_KEY_SEPARATOR + MCP_CACHE_ANON_PARTITION +
    MCP_KEY_SEPARATOR, False);
end;

procedure TResponseCachingTest.TestTheSharedTokenIsCachedAnonymously;
begin
  ConfigureServer();
  FServer.Plugin.Configure<IAuthTokenConfig>.SetToken('shared-secret').ApplyConfig;
  Storage.EnableResponseCaching.ApplyConfig;

  FToken := 'shared-secret';
  Call('tools/list');
  Call('tools/list');

  Assert.AreEqual(Int64(1), Caching.Stats(TMCPCacheOperation.ListTools).Hits,
    'a gate, not an identity: every holder is the same caller');
  Assert.Contains(RawKeys(MCP_COLLECTION_CACHE)[0], MCP_KEY_SEPARATOR + MCP_CACHE_ANON_PARTITION +
    MCP_KEY_SEPARATOR, False);
end;

procedure TResponseCachingTest.TestDiscoverIsSharedAcrossCallers;
var
  LStats: TMCPCacheStats;
begin
  ConfigureServer();
  FServer.Plugin.Configure<IAuthTokenConfig>
    .SetTokenValidator(
      function (AContext: TJRPCContext; const AToken: string;
        AIdentity: TMCPAccessToken): Boolean
      begin
        AIdentity.Subject := AToken;
        Result := True;
      end)
  .ApplyConfig;
  Storage.EnableResponseCaching.ApplyConfig;

  FToken := 'alice';
  Call('server/discover');
  FToken := 'bob';
  Call('server/discover');

  LStats := Caching.Stats(TMCPCacheOperation.Discover);
  Assert.AreEqual(Int64(1), LStats.Misses);
  Assert.AreEqual(Int64(1), LStats.Hits, 'discovery says nothing about the caller');
end;

procedure TResponseCachingTest.TestDiscoverKeysTheListenBit;
var
  LNoStream, LStream: string;
begin
  ConfigureServer();
  Storage.EnableResponseCaching.ApplyConfig;

  FStreams := False;
  LNoStream := Call('server/discover');
  FStreams := True;
  LStream := Call('server/discover');

  Assert.AreEqual(Int64(2), Caching.Stats(TMCPCacheOperation.Discover).Stores,
    'a transport that can hold a listen and one that cannot are two entries');
  Assert.Contains(LNoStream, '"listChanged":false', False);
  Assert.Contains(LStream, '"listChanged":true', False);

  FStreams := False;
  Assert.AreEqual(LNoStream, Call('server/discover'));
  FStreams := True;
  Assert.AreEqual(LStream, Call('server/discover'));
  Assert.AreEqual(Int64(2), Caching.Stats(TMCPCacheOperation.Discover).Hits);
end;

procedure TResponseCachingTest.TestACorruptValueIsAMiss;
var
  LKeys: TArray<string>;
  LCollection, LValue: string;
begin
  ConfigureServer();
  Storage.EnableResponseCaching.ApplyConfig;

  Call('tools/list');
  LKeys := RawKeys(MCP_COLLECTION_CACHE);
  Assert.AreEqual(1, Length(LKeys));

  LCollection := MCP_STORAGE_PREFIX_DEFAULT + MCP_STORAGE_SEPARATOR + MCP_COLLECTION_CACHE;
  Caching.Raw.Put(LKeys[0], 'this is not what the cache wrote', LCollection, 300);

  Assert.Contains(Call('tools/list'), '"name":"echo"', False);
  Assert.AreEqual(Int64(1), Caching.Stats(TMCPCacheOperation.ListTools).Errors);
  Assert.AreEqual(Int64(0), Caching.Stats(TMCPCacheOperation.ListTools).Hits);

  // Dropped, and replaced by what the miss stored
  Assert.IsTrue(Caching.Raw.TryGet(LKeys[0], LCollection, LValue));
  Assert.AreNotEqual('this is not what the cache wrote', LValue);
end;

procedure TResponseCachingTest.TestAnotherFormatIsAQuietMiss;
var
  LKeys: TArray<string>;
  LCollection: string;
  LStats: TMCPCacheStats;
begin
  ConfigureServer();
  Storage.EnableResponseCaching.ApplyConfig;

  Call('tools/list');
  LKeys := RawKeys(MCP_COLLECTION_CACHE);
  LCollection := MCP_STORAGE_PREFIX_DEFAULT + MCP_STORAGE_SEPARATOR + MCP_COLLECTION_CACHE;
  Caching.Raw.Put(LKeys[0], '{"f":999,"c":"TListToolsResult","r":{}}', LCollection, 300);

  Assert.Contains(Call('tools/list'), '"name":"echo"', False);

  LStats := Caching.Stats(TMCPCacheOperation.ListTools);
  Assert.AreEqual(Int64(0), LStats.Errors, 'another version wrote it: not an error');
  Assert.AreEqual(Int64(2), LStats.Misses);
end;

procedure TResponseCachingTest.TestRegisteringAToolRefreshesDiscover;
begin
  ConfigureServer(False);
  Storage.EnableResponseCaching.ApplyConfig;

  Assert.DoesNotContain(Call('server/discover'), '"tools"', False);
  Assert.DoesNotContain(Call('server/discover'), '"tools"', False);
  Assert.AreEqual(Int64(1), Caching.Stats(TMCPCacheOperation.Discover).Hits);

  // Registration announces the change, and the announcement bumps discover
  FServer.Plugin.Configure<IMCPConfig>
    .Tools
      .RegisterClass(TCachedFeatures)
    .BackToMCP
  .ApplyConfig;

  Assert.Contains(Call('server/discover'), '"tools"', False);
  Assert.AreEqual(Int64(1), Caching.Stats(TMCPCacheOperation.Discover).Hits);
end;

procedure TResponseCachingTest.TestResourceUpdatedInvalidatesAnUnregisteredUri;
var
  LMCP: TMCPConfig;
begin
  ConfigureServer();
  Storage.SetCachePolicy(TMCPCacheOperation.ReadResource, 60).ApplyConfig;

  // Served by a template, so neither uri is in the resource registry
  Call('resources/read', '"uri":"res://items/1"');
  Call('resources/read', '"uri":"res://items/2"');
  Call('resources/read', '"uri":"res://items/1"');
  Call('resources/read', '"uri":"res://items/2"');
  Assert.AreEqual(2, GReadRuns);

  LMCP := FServer.GetConfiguration<TMCPConfig>;
  LMCP.Subscriptions.ResourceUpdated('res://items/1');

  Assert.Contains(Call('resources/read', '"uri":"res://items/1"'), 'item 1', False);
  Assert.AreEqual(3, GReadRuns, 'the announced uri is read again');

  Assert.Contains(Call('resources/read', '"uri":"res://items/2"'), 'item 2', False);
  Assert.AreEqual(3, GReadRuns, 'every other uri is still a hit');
end;

procedure TResponseCachingTest.TestInvalidateListsMakesTheListsMiss;
begin
  ConfigureServer();
  Storage.EnableResponseCaching.ApplyConfig;

  Call('tools/list');
  Call('prompts/list');
  Call('resources/list');
  Call('server/discover');

  Caching.InvalidateLists;

  Call('tools/list');
  Call('prompts/list');
  Call('resources/list');
  Call('server/discover');

  Assert.AreEqual(Int64(0), Caching.Stats.Hits);
  Assert.AreEqual(Int64(8), Caching.Stats.Misses);

  // And then hits again
  Call('tools/list');
  Assert.AreEqual(Int64(1), Caching.Stats.Hits);
end;

procedure TResponseCachingTest.TestSubscriptionsInvalidate;
var
  LMCP: TMCPConfig;
begin
  ConfigureServer();
  Storage.EnableResponseCaching.ApplyConfig;
  LMCP := FServer.GetConfiguration<TMCPConfig>;

  Call('tools/list');
  Call('prompts/list');
  Call('resources/list');

  LMCP.Subscriptions.ToolsChanged;
  Call('tools/list');
  Call('prompts/list');
  Call('resources/list');
  Assert.AreEqual(Int64(2), Caching.Stats(TMCPCacheOperation.ListTools).Misses);
  Assert.AreEqual(Int64(1), Caching.Stats(TMCPCacheOperation.ListPrompts).Hits);
  Assert.AreEqual(Int64(1), Caching.Stats(TMCPCacheOperation.ListResources).Hits);

  LMCP.Subscriptions.PromptsChanged;
  Call('prompts/list');
  Assert.AreEqual(Int64(2), Caching.Stats(TMCPCacheOperation.ListPrompts).Misses);

  LMCP.Subscriptions.ResourcesChanged;
  Call('resources/list');
  Assert.AreEqual(Int64(2), Caching.Stats(TMCPCacheOperation.ListResources).Misses);
end;

procedure TResponseCachingTest.TestSubscriptionsDoNothingWhenCachingIsOff;
var
  LMCP: TMCPConfig;
begin
  ConfigureServer();
  Storage.UseMemory.ApplyConfig;
  LMCP := FServer.GetConfiguration<TMCPConfig>;

  Assert.IsFalse(Assigned(LMCP.Subscriptions.CacheInvalidation));

  LMCP.Subscriptions.ToolsChanged;
  LMCP.Subscriptions.ResourceUpdated('res://doc');
  Assert.AreEqual(0, Length(RawKeys(MCP_COLLECTION_CACHE_GEN)), 'no generation was written');

  Call('tools/list');
  Assert.AreEqual(0, Length(RawKeys(MCP_COLLECTION_CACHE)), 'and nothing is cached');
end;

procedure TResponseCachingTest.TestAUriGenerationCarriesATTL;
var
  LKeys: TArray<string>;
  LEntry: TKVEntry;
  LCollection: string;
  LIndex: Integer;
begin
  ConfigureServer();
  Storage.SetCachePolicy(TMCPCacheOperation.ReadResource, 60).ApplyConfig;

  for LIndex := 1 to 5 do
    Caching.InvalidateResource('res://items/' + LIndex.ToString);
  Caching.Invalidate(TMCPCacheOperation.ListTools);

  LCollection := MCP_STORAGE_PREFIX_DEFAULT + MCP_STORAGE_SEPARATOR + MCP_COLLECTION_CACHE_GEN;
  LKeys := RawKeys(MCP_COLLECTION_CACHE_GEN);
  Assert.AreEqual(6, Length(LKeys));

  // One key per uri ever announced: a TTL, or they would fill a bounded store
  Assert.IsTrue(Caching.Raw.TryGetEntry('uri:' + THashSHA2.GetHashString('res://items/1'),
    LCollection, LEntry));
  Assert.IsTrue(LEntry.HasExpiry, 'a uri generation expires');

  Assert.IsTrue(Caching.Raw.TryGetEntry('tools-list', LCollection, LEntry));
  Assert.IsFalse(LEntry.HasExpiry, 'an operation generation does not');
end;

procedure TResponseCachingTest.TestVaryChangesTheKey;
begin
  ConfigureServer();
  Storage
    .EnableResponseCaching
    .SetCacheVary(TMCPCacheOperation.ListTools,
      function (AContext: TJRPCContext; AParams: TRequestMetaParams): string
      begin
        Result := GVary;
      end)
  .ApplyConfig;

  GVary := 'vcl';
  Call('tools/list');
  Call('tools/list');
  GVary := 'fmx';
  Call('tools/list');

  Assert.AreEqual(Int64(1), Caching.Stats(TMCPCacheOperation.ListTools).Hits);
  Assert.AreEqual(Int64(2), Caching.Stats(TMCPCacheOperation.ListTools).Misses);
end;

procedure TResponseCachingTest.TestAStoredPreferenceVariesTheKey;
var
  LContext: TJRPCContext;
  LRequest: TMCPTransportRequest;
  LToken: TMCPAccessToken;
  LAliceKey: string;
begin
  ConfigureServer();
  FServer.Plugin.Configure<IAuthTokenConfig>
    .SetTokenValidator(
      function (AContext: TJRPCContext; const AToken: string;
        AIdentity: TMCPAccessToken): Boolean
      begin
        AIdentity.Subject := AToken;
        Result := True;
      end)
  .ApplyConfig;

  // The D6 recipe: an answer that depends on what the caller stored varies
  // on it, read through the same owner key the tools write with
  Storage
    .EnableResponseCaching
    .SetCacheVary(TMCPCacheOperation.ListTools,
      function (AContext: TJRPCContext; AParams: TRequestMetaParams): string
      var
        LStorage: TMCPStorage;
        LKey, LValue: string;
      begin
        Result := '';
        LStorage := AContext.FindContextDataAs<TMCPStorage>;
        if Assigned(LStorage) and TMCPIdentity.TryItemKey(AContext, 'test.flavour', LKey) and
          LStorage.Collection(MCP_COLLECTION_APP).TryGet(LKey, LValue) then
          Result := LValue;
      end)
  .ApplyConfig;

  // Alice's key, computed outside a request from a context like the one the
  // transport builds for her
  LContext := TJRPCContext.Create;
  LRequest := TMCPTransportRequest.Create;
  LToken := TMCPAccessToken.Create;
  try
    LRequest.Protocol := TTransportProtocol.StreamableHTTP;
    LToken.Subject := 'alice';
    LToken.Authenticated := True;
    LContext.AddContent(LRequest);
    LContext.AddContent(LToken);
    Assert.IsTrue(TMCPIdentity.TryItemKey(LContext, 'test.flavour', LAliceKey));
  finally
    LContext.Free;
    LRequest.Free;
    LToken.Free;
  end;

  FToken := 'alice';
  Storage.Storage.Collection(MCP_COLLECTION_APP).Put(LAliceKey, 'vcl');
  Call('tools/list');
  Call('tools/list');
  Storage.Storage.Collection(MCP_COLLECTION_APP).Put(LAliceKey, 'fmx');
  Call('tools/list');

  Assert.AreEqual(Int64(1), Caching.Stats(TMCPCacheOperation.ListTools).Hits);
  Assert.AreEqual(Int64(2), Caching.Stats(TMCPCacheOperation.ListTools).Misses,
    'a changed preference is a new key');
end;

procedure TResponseCachingTest.TestFilterExcludesATarget;
var
  LStats: TMCPCacheStats;
begin
  ConfigureServer();
  Storage.EnableToolCallCaching(['echo'], 60).ApplyConfig;

  Call('tools/call', '"name":"other"');
  Call('tools/call', '"name":"other"');
  Assert.AreEqual(2, GToolRuns, 'a tool the filter leaves out is never cached');

  LStats := Caching.Stats(TMCPCacheOperation.CallTool);
  Assert.AreEqual(Int64(0), LStats.Stores);
  Assert.AreEqual(Int64(0), LStats.Bypasses, 'filtered out is not a bypass');
end;

procedure TResponseCachingTest.TestAnMRTRRetryBypassesTheCache;
var
  LStats: TMCPCacheStats;
begin
  ConfigureServer();
  Storage.EnableToolCallCaching(['echo'], 60).ApplyConfig;

  // Stored, and then a retry with the same arguments is not served from it
  Call('tools/call', '"name":"echo","arguments":{"text":"a"}');
  Call('tools/call', '"name":"echo","arguments":{"text":"a"},"requestState":"s1"');
  Call('tools/call', '"name":"echo","arguments":{"text":"a"},"requestState":"s1"');
  Assert.AreEqual(3, GToolRuns);

  LStats := Caching.Stats(TMCPCacheOperation.CallTool);
  Assert.AreEqual(Int64(2), LStats.Bypasses);
  Assert.AreEqual(Int64(1), LStats.Stores, 'a retry is never written either');
  Assert.AreEqual(Int64(0), LStats.Hits);
end;

procedure TResponseCachingTest.TestAnInputResponsesRetryBypassesTheCache;
var
  LStats: TMCPCacheStats;
begin
  ConfigureServer();
  Storage.EnableToolCallCaching(['echo'], 60).ApplyConfig;

  // The other half of the MRTR rule: a retry carrying answers, and no state
  Call('tools/call', '"name":"echo","arguments":{"text":"a"}');
  Call('tools/call', '"name":"echo","arguments":{"text":"a"},' +
    '"inputResponses":{"who":{"action":"accept","content":{"name":"Paolo"}}}');
  Call('tools/call', '"name":"echo","arguments":{"text":"a"},' +
    '"inputResponses":{"who":{"action":"accept","content":{"name":"Paolo"}}}');
  Assert.AreEqual(3, GToolRuns);

  LStats := Caching.Stats(TMCPCacheOperation.CallTool);
  Assert.AreEqual(Int64(2), LStats.Bypasses);
  Assert.AreEqual(Int64(1), LStats.Stores, 'a retry is never written either');
  Assert.AreEqual(Int64(0), LStats.Hits);
end;

procedure TResponseCachingTest.TestInputRequiredIsNeverStored;
var
  LStats: TMCPCacheStats;
begin
  ConfigureServer();
  Storage.SetCachePolicy(TMCPCacheOperation.ReadResource, 60).ApplyConfig;

  Call('resources/read', '"uri":"res://needs-input"');
  Call('resources/read', '"uri":"res://needs-input"');
  Assert.AreEqual(2, GReadRuns);

  LStats := Caching.Stats(TMCPCacheOperation.ReadResource);
  Assert.AreEqual(Int64(0), LStats.Stores);
  Assert.AreEqual(Int64(2), LStats.Misses);
end;

procedure TResponseCachingTest.TestAnErrorResultIsNotStored;
begin
  ConfigureServer();
  Storage.EnableToolCallCaching([], 60).ApplyConfig;

  Call('tools/call', '"name":"fail"');
  Call('tools/call', '"name":"fail"');

  Assert.AreEqual(2, GToolRuns);
  Assert.AreEqual(Int64(0), Caching.Stats(TMCPCacheOperation.CallTool).Stores);
end;

procedure TResponseCachingTest.TestACallThatNotifiedIsNotStored;
begin
  ConfigureServer();
  Storage.EnableToolCallCaching([], 60).ApplyConfig;

  Call('tools/call', '"name":"chatty"');
  Call('tools/call', '"name":"chatty"');

  Assert.AreEqual(2, GToolRuns, 'a hit would not repeat the notification');
  Assert.AreEqual(Int64(0), Caching.Stats(TMCPCacheOperation.CallTool).Stores);
end;

procedure TResponseCachingTest.TestAHitSkipsTypedMiddleware;
begin
  ConfigureServer();
  FServer.Middleware.Add(TCountingListToolsMiddleware);
  Storage.EnableResponseCaching.ApplyConfig;

  Call('tools/list');
  Call('tools/list');

  Assert.AreEqual(1, TCountingListToolsMiddleware.Runs,
    'the universal cache wraps the typed chain, and a hit skips it');
end;

procedure TResponseCachingTest.TestAHitRunsAnApplicationMiddleware;
begin
  ConfigureServer();
  // No priority: MW_PRIORITY_USER, below the cache, so it wraps it
  FServer.Middleware.Add(TCountingUniversalMiddleware);
  Storage.EnableResponseCaching.ApplyConfig;

  Call('tools/list');
  Call('tools/list');

  Assert.AreEqual(Int64(1), Caching.Stats(TMCPCacheOperation.ListTools).Hits, 'the second call is a hit');
  Assert.AreEqual(2, TCountingUniversalMiddleware.Runs,
    'an application''s universal middleware runs on a hit too');
end;

procedure TResponseCachingTest.TestAHitSkipsAMiddlewareInsideTheCache;
begin
  ConfigureServer();
  FServer.Middleware.Add(TCountingUniversalMiddleware, MW_PRIORITY_CACHING + 100);
  Storage.EnableResponseCaching.ApplyConfig;

  Call('tools/list');
  Call('tools/list');

  Assert.AreEqual(Int64(1), Caching.Stats(TMCPCacheOperation.ListTools).Hits, 'the second call is a hit');
  Assert.AreEqual(1, TCountingUniversalMiddleware.Runs,
    'a universal middleware above MW_PRIORITY_CACHING is inside the cache');
end;

procedure TResponseCachingTest.TestARefusedWriteStillAnswers;
var
  LStore: TKVMemoryStore;
  LStats: TMCPCacheStats;
begin
  ConfigureServer();

  // Full of an entry without a TTL, which is never evicted to make room
  LStore := TKVMemoryStore.Create;
  Storage.SetStore(LStore);
  LStore.MaxEntries := 1;
  LStore.Put('profile', 'kept', 'app');

  Storage.EnableResponseCaching.ApplyConfig;

  Assert.Contains(Call('tools/list'), '"name":"echo"', False);

  LStats := Caching.Stats(TMCPCacheOperation.ListTools);
  Assert.AreEqual(Int64(1), LStats.Errors);
  Assert.AreEqual(Int64(0), LStats.Stores);
end;

procedure TResponseCachingTest.TestStatsAreMirroredIntoMetrics;
var
  LPoints: TArray<TMetricPoint>;
  LPoint: TMetricPoint;
  LNames: string;
begin
  TMetrics.Clear;
  try
    ConfigureServer();
    Storage.EnableResponseCaching.ApplyConfig;

    Call('tools/list');
    Call('tools/list');

    Assert.AreEqual(Int64(1), Caching.Stats.Hits);
    Assert.AreEqual(Int64(1), Caching.Stats.Misses);
    Assert.AreEqual(Int64(1), Caching.Stats.Stores);

    LNames := '';
    LPoints := TMetrics.Meter(MCP_CACHE_METER).Collect;
    for LPoint in LPoints do
      LNames := LNames + LPoint.Name + ' ';

    Assert.Contains(LNames, 'cache.hits', False);
    Assert.Contains(LNames, 'cache.misses', False);
    Assert.Contains(LNames, 'cache.stores', False);
    Assert.Contains(LNames, 'cache.evictions', False);
  finally
    TMetrics.Clear;
  end;
end;

procedure TResponseCachingTest.TestMetricsCanBeTurnedOff;
var
  LPoint: TMetricPoint;
begin
  TMetrics.Clear;
  try
    ConfigureServer();
    Storage
      .SetCacheMetrics(False)
      .EnableResponseCaching
    .ApplyConfig;

    Assert.IsFalse(Caching.MirrorMetrics);

    Call('tools/list');
    Call('tools/list');

    // The cache still counts for itself
    Assert.AreEqual(Int64(1), Caching.Stats.Hits);
    Assert.AreEqual(Int64(1), Caching.Stats.Stores);

    for LPoint in TMetrics.Meter(MCP_CACHE_METER).Collect do
      Assert.IsFalse(LPoint.Name.StartsWith('cache.'),
        LPoint.Name + ' was recorded with the mirror off');
  finally
    TMetrics.Clear;
  end;
end;

end.
