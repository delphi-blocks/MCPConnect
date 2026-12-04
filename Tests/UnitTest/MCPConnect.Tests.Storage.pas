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
unit MCPConnect.Tests.Storage;

interface

uses
  System.SysUtils, System.IOUtils, System.DateUtils,
  DUnitX.TestFramework,

  WalKey.Core,
  WalKey.Stores.Memory,
  WalKey.Wrappers,

  JRPC.Core,

  MCPConnect.MCP.Types.Base,
  MCPConnect.Transport.Base,
  MCPConnect.Storage;

type
  TStoragePreference = record
    TargetVersion: string;
    PageSize: Integer;
  end;

  [TestFixture]
  TMCPStorageTest = class(TObject)
  private
    FNow: TDateTime;
    FTempRoot: string;
    function NewClockedMemory: IKeyValue;
    function TempRoot: string;
  public
    [Setup]
    procedure Setup;
    [Teardown]
    procedure Teardown;

    [Test]
    procedure MemoryRoundTrip;
    [Test]
    procedure MemoryHasDefaultCapacity;
    [Test]
    procedure NullMisses;
    [Test]
    procedure FileTreePersistsAcrossInstances;
    [Test]
    procedure FileTreeNeedsPath;
    [Test]
    procedure CustomBackendRefused;
    [Test]
    procedure NilStoreRefused;
    [Test]
    procedure EmptyPrefixRefused;

    [Test]
    procedure CollectionIsPrefixedInRawStore;
    [Test]
    procedure PrefixIsolatesTwoStorages;
    [Test]
    procedure DefaultPrefixIsShared;

    [Test]
    procedure TypedUsesMCPNeonConfigByDefault;
    [Test]
    procedure TypedHonoursExplicitConfig;

    [Test]
    procedure CullThroughPrefixRemovesExpired;
    [Test]
    procedure CullOnNullAnswersZero;
    [Test]
    procedure BaseDefaultsToTheStore;
    [Test]
    procedure CullGoesThroughBase;

    [Test]
    procedure InvalidKeyRaises;
    [Test]
    procedure InvalidCollectionRaises;
  end;

  /// <summary>
  ///   TMCPIdentity over a context built by hand: the transport request and
  ///   the access token every transport puts into a request.
  /// </summary>
  [TestFixture]
  TMCPIdentityTest = class(TObject)
  private
    FContext: TJRPCContext;
    FRequest: TMCPTransportRequest;
    FToken: TMCPAccessToken;

    /// <summary>
    ///   Makes FToken a token a validator accepted.
    /// </summary>
    procedure Authenticate(const AIssuer, ASubject: string;
      const AClientId: string = ''; const AScope: string = '');

    /// <summary>
    ///   TryUserKey, asserted to answer True.
    /// </summary>
    function UserKey: string;
  public
    [Setup]
    procedure Setup;
    [Teardown]
    procedure Teardown;

    [Test]
    procedure StdioIsTheDefaultOwner;
    [Test]
    procedure StdioIgnoresTheToken;
    [Test]
    procedure AnonymousHttpHasNoOwner;
    [Test]
    procedure UndefinedProtocolCountsAsHttp;
    [Test]
    procedure ASubjectWithoutAuthenticationHasNoOwner;
    [Test]
    procedure AuthenticatedWithoutSubjectHasNoOwner;
    [Test]
    procedure NoTransportRequestFailsClosed;
    [Test]
    procedure NilContextFailsClosed;
    [Test]
    procedure OneOwnerAcrossClientsAndScopes;
    [Test]
    procedure DifferentSubjectsDoNotShare;
    [Test]
    procedure DifferentIssuersDoNotShare;
    [Test]
    procedure IssuerSpellingsShareAnOwner;
    [Test]
    procedure TheOwnerKeyHidesTheSubject;

    [Test]
    procedure ItemKeyJoinsOwnerAndItem;
    [Test]
    procedure TryItemKeyFollowsTheOwner;
    [Test]
    procedure AnEmptyItemIsRefused;
    [Test]
    procedure TwoOwnersKeepTheirOwnItems;

    [Test]
    procedure PartitionOfAnAnonymousRequest;
    [Test]
    procedure PartitionWithoutSubjectIsEmpty;
    [Test]
    procedure PartitionSeparatesClientsAndScopes;
  end;

implementation

uses
  System.Hash,

  Neon.Core.Persistence;

{ TMCPStorageTest }

procedure TMCPStorageTest.Setup;
begin
  FNow := EncodeDateTime(2026, 12, 4, 12, 0, 0, 0);
  FTempRoot := '';
end;

procedure TMCPStorageTest.Teardown;
begin
  if (FTempRoot <> '') and TDirectory.Exists(FTempRoot) then
    TDirectory.Delete(FTempRoot, True);
end;

function TMCPStorageTest.NewClockedMemory: IKeyValue;
begin
  Result := TKVMemoryStore.Create(
    function: TDateTime
    begin
      Result := FNow;
    end);
end;

function TMCPStorageTest.TempRoot: string;
begin
  if FTempRoot = '' then
    FTempRoot := TPath.Combine(TPath.GetTempPath,
      'mcpconnect-storage-' + TGUID.NewGuid.ToString);
  Result := FTempRoot;
end;

procedure TMCPStorageTest.MemoryRoundTrip;
var
  LStorage: TMCPStorage;
begin
  LStorage := TMCPStorage.Create(TMCPStorageFactory.Create(TMCPStorageBackend.Memory));
  try
    LStorage.Collection(MCP_COLLECTION_APP).Put('k', 'v');
    Assert.AreEqual('v', LStorage.Collection(MCP_COLLECTION_APP).Get('k'));
    Assert.AreEqual(MCP_STORAGE_PREFIX_DEFAULT, LStorage.Prefix);
  finally
    LStorage.Free;
  end;
end;

procedure TMCPStorageTest.MemoryHasDefaultCapacity;
var
  LStore: IKeyValue;
begin
  LStore := TMCPStorageFactory.Create(TMCPStorageBackend.Memory);
  Assert.AreEqual(MCP_STORAGE_MAX_ENTRIES_DEFAULT, (LStore as TKVMemoryStore).MaxEntries);

  LStore := TMCPStorageFactory.Create(TMCPStorageBackend.Memory, '', 0);
  Assert.AreEqual(0, (LStore as TKVMemoryStore).MaxEntries);
end;

procedure TMCPStorageTest.NullMisses;
var
  LStorage: TMCPStorage;
  LValue: string;
begin
  LStorage := TMCPStorage.Create(TMCPStorageFactory.Create(TMCPStorageBackend.Null));
  try
    LStorage.Collection(MCP_COLLECTION_APP).Put('k', 'v');
    Assert.IsFalse(LStorage.Collection(MCP_COLLECTION_APP).TryGet('k', LValue));
  finally
    LStorage.Free;
  end;
end;

procedure TMCPStorageTest.FileTreePersistsAcrossInstances;
var
  LStorage: TMCPStorage;
begin
  LStorage := TMCPStorage.Create(
    TMCPStorageFactory.Create(TMCPStorageBackend.FileTree, TempRoot));
  try
    LStorage.Collection(MCP_COLLECTION_APP).Put('k', 'persisted');
  finally
    LStorage.Free;
  end;

  LStorage := TMCPStorage.Create(
    TMCPStorageFactory.Create(TMCPStorageBackend.FileTree, TempRoot));
  try
    Assert.AreEqual('persisted', LStorage.Collection(MCP_COLLECTION_APP).Get('k'));
  finally
    LStorage.Free;
  end;

  // Collection folders keep a readable name on disk
  Assert.IsTrue(TDirectory.Exists(TPath.Combine(TempRoot,
    MCP_STORAGE_PREFIX_DEFAULT + MCP_STORAGE_SEPARATOR + MCP_COLLECTION_APP)));
end;

procedure TMCPStorageTest.FileTreeNeedsPath;
begin
  Assert.WillRaise(
    procedure
    begin
      TMCPStorageFactory.Create(TMCPStorageBackend.FileTree, '');
    end, EKVArgumentError);
end;

procedure TMCPStorageTest.CustomBackendRefused;
begin
  Assert.WillRaise(
    procedure
    begin
      TMCPStorageFactory.Create(TMCPStorageBackend.Custom);
    end, EKVArgumentError);
end;

procedure TMCPStorageTest.NilStoreRefused;
begin
  Assert.WillRaise(
    procedure
    begin
      TMCPStorage.Create(nil).Free;
    end, EKVArgumentError);
end;

procedure TMCPStorageTest.EmptyPrefixRefused;
begin
  Assert.WillRaise(
    procedure
    begin
      TMCPStorage.Create(TMCPStorageFactory.Create(TMCPStorageBackend.Memory), '').Free;
    end, EKVArgumentError);
end;

procedure TMCPStorageTest.CollectionIsPrefixedInRawStore;
var
  LStorage: TMCPStorage;
begin
  LStorage := TMCPStorage.Create(TMCPStorageFactory.Create(TMCPStorageBackend.Memory));
  try
    LStorage.Collection(MCP_COLLECTION_CACHE).Put('k', 'v');

    Assert.AreEqual('v', LStorage.Raw.Get('k',
      MCP_STORAGE_PREFIX_DEFAULT + MCP_STORAGE_SEPARATOR + MCP_COLLECTION_CACHE));
    Assert.IsFalse(LStorage.Raw.Exists('k', MCP_COLLECTION_CACHE));
  finally
    LStorage.Free;
  end;
end;

procedure TMCPStorageTest.PrefixIsolatesTwoStorages;
var
  LStore: IKeyValue;
  LOne, LTwo: TMCPStorage;
begin
  LStore := TMCPStorageFactory.Create(TMCPStorageBackend.Memory);
  LOne := TMCPStorage.Create(LStore, 'one');
  try
    LTwo := TMCPStorage.Create(LStore, 'two');
    try
      LOne.Collection(MCP_COLLECTION_CACHE).Put('k', 'from-one');
      Assert.IsFalse(LTwo.Collection(MCP_COLLECTION_CACHE).Exists('k'));

      LTwo.Collection(MCP_COLLECTION_CACHE).Put('k', 'from-two');
      Assert.AreEqual('from-one', LOne.Collection(MCP_COLLECTION_CACHE).Get('k'));
      Assert.AreEqual('from-two', LTwo.Collection(MCP_COLLECTION_CACHE).Get('k'));
    finally
      LTwo.Free;
    end;
  finally
    LOne.Free;
  end;
end;

procedure TMCPStorageTest.DefaultPrefixIsShared;
var
  LStore: IKeyValue;
  LOne, LTwo: TMCPStorage;
begin
  // Pinned on purpose: two servers over one store with the default prefix see
  // each other's entries; a shared store needs a prefix per server
  LStore := TMCPStorageFactory.Create(TMCPStorageBackend.Memory);
  LOne := TMCPStorage.Create(LStore);
  try
    LTwo := TMCPStorage.Create(LStore);
    try
      LOne.Collection(MCP_COLLECTION_APP).Put('k', 'shared');
      Assert.AreEqual('shared', LTwo.Collection(MCP_COLLECTION_APP).Get('k'));
    finally
      LTwo.Free;
    end;
  finally
    LOne.Free;
  end;
end;

procedure TMCPStorageTest.TypedUsesMCPNeonConfigByDefault;
var
  LStorage: TMCPStorage;
  LValue, LRead: TStoragePreference;
  LRaw: string;
begin
  LStorage := TMCPStorage.Create(TMCPStorageFactory.Create(TMCPStorageBackend.Memory));
  try
    LValue.TargetVersion := '13.0';
    LValue.PageSize := 25;
    LStorage.Typed<TStoragePreference>(MCP_COLLECTION_APP).Put('pref', LValue);

    LRead := LStorage.Typed<TStoragePreference>(MCP_COLLECTION_APP).Get('pref');
    Assert.AreEqual('13.0', LRead.TargetVersion);
    Assert.AreEqual(25, LRead.PageSize);

    // camelCase, as every other MCP payload; Neon's default would keep the
    // Delphi casing
    LRaw := LStorage.Collection(MCP_COLLECTION_APP).Get('pref');
    Assert.Contains(LRaw, '"targetVersion"', False);
    Assert.DoesNotContain(LRaw, '"TargetVersion"', False);
  finally
    LStorage.Free;
  end;
end;

procedure TMCPStorageTest.TypedHonoursExplicitConfig;
var
  LStorage: TMCPStorage;
  LValue: TStoragePreference;
  LRaw: string;
begin
  LStorage := TMCPStorage.Create(TMCPStorageFactory.Create(TMCPStorageBackend.Memory));
  try
    LValue.TargetVersion := '12.0';
    LValue.PageSize := 10;
    LStorage.Typed<TStoragePreference>(MCP_COLLECTION_APP, TNeonConfiguration.Default)
      .Put('pref', LValue);

    LRaw := LStorage.Collection(MCP_COLLECTION_APP).Get('pref');
    Assert.Contains(LRaw, '"TargetVersion"', False);
  finally
    LStorage.Free;
  end;
end;

procedure TMCPStorageTest.CullThroughPrefixRemovesExpired;
var
  LStorage: TMCPStorage;
begin
  LStorage := TMCPStorage.Create(NewClockedMemory);
  try
    LStorage.Collection(MCP_COLLECTION_CACHE).Put('a', '1', '', 1);
    LStorage.Collection(MCP_COLLECTION_CACHE).Put('b', '2', '', 1);
    LStorage.Collection(MCP_COLLECTION_APP).Put('keep', '3');

    FNow := IncSecond(FNow, 5);

    Assert.AreEqual(2, LStorage.Cull);
    Assert.AreEqual('3', LStorage.Collection(MCP_COLLECTION_APP).Get('keep'));
    Assert.AreEqual(0, LStorage.Cull);
  finally
    LStorage.Free;
  end;
end;

procedure TMCPStorageTest.BaseDefaultsToTheStore;
var
  LStore: IKeyValue;
  LStorage: TMCPStorage;
begin
  LStore := TMCPStorageFactory.Create(TMCPStorageBackend.Memory);
  LStorage := TMCPStorage.Create(LStore);
  try
    Assert.IsTrue(LStorage.Base = LStore);
    Assert.IsTrue(LStorage.Raw = LStore);
  finally
    LStorage.Free;
  end;
end;

procedure TMCPStorageTest.CullGoesThroughBase;
var
  LBase, LWrapped: IKeyValue;
  LStorage: TMCPStorage;
begin
  // A wrapper that does not offer culling stands for the near cache: over
  // it, Cull reaches the store only when told where that store is
  LBase := NewClockedMemory;
  LWrapped := TKVPrefixCollectionsWrapper.Create(LBase, 'outer');

  LStorage := TMCPStorage.Create(LWrapped);
  try
    LStorage.Collection(MCP_COLLECTION_CACHE).Put('a', '1', '', 1);
    FNow := IncSecond(FNow, 5);
    Assert.AreEqual(0, LStorage.Cull, 'the wrapper hides the store');
  finally
    LStorage.Free;
  end;

  LStorage := TMCPStorage.Create(LWrapped, MCP_STORAGE_PREFIX_DEFAULT, LBase);
  try
    Assert.IsTrue(LStorage.Base = LBase);
    Assert.IsTrue(LStorage.Raw = LWrapped);
    Assert.AreEqual(1, LStorage.Cull);
  finally
    LStorage.Free;
  end;
end;

procedure TMCPStorageTest.CullOnNullAnswersZero;
var
  LStorage: TMCPStorage;
begin
  LStorage := TMCPStorage.Create(TMCPStorageFactory.Create(TMCPStorageBackend.Null));
  try
    Assert.AreEqual(0, LStorage.Cull);
  finally
    LStorage.Free;
  end;
end;

procedure TMCPStorageTest.InvalidKeyRaises;
var
  LStorage: TMCPStorage;
begin
  LStorage := TMCPStorage.Create(TMCPStorageFactory.Create(TMCPStorageBackend.Memory));
  try
    Assert.WillRaise(
      procedure
      begin
        LStorage.Collection(MCP_COLLECTION_APP).Put('', 'v');
      end, EKVInvalidKeyError);
  finally
    LStorage.Free;
  end;
end;

procedure TMCPStorageTest.InvalidCollectionRaises;
var
  LStorage: TMCPStorage;
begin
  LStorage := TMCPStorage.Create(TMCPStorageFactory.Create(TMCPStorageBackend.Memory));
  try
    Assert.WillRaise(
      procedure
      begin
        LStorage.Collection('bad'#1'name').Put('k', 'v');
      end, EKVInvalidCollectionError);
  finally
    LStorage.Free;
  end;
end;

{ TMCPIdentityTest }

procedure TMCPIdentityTest.Setup;
begin
  FContext := TJRPCContext.Create;
  FRequest := TMCPTransportRequest.Create;
  FToken := TMCPAccessToken.Create;

  // What TMCPTransportHandler does for every request: the token goes in
  // whether or not anybody authenticated
  FRequest.Protocol := TTransportProtocol.StreamableHTTP;
  FContext.AddContent(FRequest);
  FContext.AddContent(FToken);
end;

procedure TMCPIdentityTest.Teardown;
begin
  FContext.Free;
  FRequest.Free;
  FToken.Free;
end;

procedure TMCPIdentityTest.Authenticate(const AIssuer, ASubject, AClientId, AScope: string);
begin
  FToken.Issuer := AIssuer;
  FToken.Subject := ASubject;
  FToken.ClientId := AClientId;
  FToken.Scope := AScope;
  FToken.Authenticated := True;
end;

function TMCPIdentityTest.UserKey: string;
begin
  Assert.IsTrue(TMCPIdentity.TryUserKey(FContext, Result), 'an owner was expected');
end;

procedure TMCPIdentityTest.StdioIsTheDefaultOwner;
begin
  FRequest.Protocol := TTransportProtocol.Stdio;
  Assert.AreEqual(MCP_OWNER_DEFAULT, UserKey);
end;

procedure TMCPIdentityTest.StdioIgnoresTheToken;
begin
  // One user per process: whatever the token says, the owner is the same
  FRequest.Protocol := TTransportProtocol.Stdio;
  Authenticate('https://auth.example.com', 'alice');
  Assert.AreEqual(MCP_OWNER_DEFAULT, UserKey);
end;

procedure TMCPIdentityTest.AnonymousHttpHasNoOwner;
var
  LKey: string;
begin
  LKey := 'untouched';
  Assert.IsFalse(TMCPIdentity.TryUserKey(FContext, LKey));
  Assert.AreEqual('', LKey);
end;

procedure TMCPIdentityTest.UndefinedProtocolCountsAsHttp;
var
  LKey: string;
begin
  FRequest.Protocol := TTransportProtocol.Undefined;
  Assert.IsFalse(TMCPIdentity.TryUserKey(FContext, LKey), 'never the STDIO owner');

  Authenticate('https://auth.example.com', 'alice');
  Assert.IsTrue(UserKey.StartsWith(MCP_OWNER_USER_PREFIX));
end;

procedure TMCPIdentityTest.ASubjectWithoutAuthenticationHasNoOwner;
var
  LKey: string;
begin
  // The static shared token, or a token nobody checked: claims alone are not
  // an identity
  Authenticate('https://auth.example.com', 'alice');
  FToken.Authenticated := False;

  Assert.IsFalse(TMCPIdentity.TryUserKey(FContext, LKey));
end;

procedure TMCPIdentityTest.AuthenticatedWithoutSubjectHasNoOwner;
var
  LKey: string;
begin
  Authenticate('https://auth.example.com', '');
  Assert.IsFalse(TMCPIdentity.TryUserKey(FContext, LKey));
  Assert.AreEqual('', LKey);
end;

procedure TMCPIdentityTest.NoTransportRequestFailsClosed;
var
  LContext: TJRPCContext;
  LKey: string;
begin
  Authenticate('https://auth.example.com', 'alice');

  LContext := TJRPCContext.Create;
  try
    LContext.AddContent(FToken);
    Assert.IsFalse(TMCPIdentity.TryUserKey(LContext, LKey));
  finally
    LContext.Free;
  end;
end;

procedure TMCPIdentityTest.NilContextFailsClosed;
var
  LKey: string;
begin
  Assert.IsFalse(TMCPIdentity.TryUserKey(nil, LKey));
  Assert.AreEqual(MCP_PARTITION_ANONYMOUS, TMCPIdentity.PartitionKey(nil));
end;

procedure TMCPIdentityTest.OneOwnerAcrossClientsAndScopes;
var
  LFirst: string;
begin
  Authenticate('https://auth.example.com', 'alice', 'claude-desktop', 'docs:read');
  LFirst := UserKey;

  Authenticate('https://auth.example.com', 'alice', 'vscode', 'docs:read docs:write');
  Assert.AreEqual(LFirst, UserKey, 'the same person in another client');
end;

procedure TMCPIdentityTest.DifferentSubjectsDoNotShare;
var
  LAlice: string;
begin
  Authenticate('https://auth.example.com', 'alice');
  LAlice := UserKey;

  Authenticate('https://auth.example.com', 'bob');
  Assert.AreNotEqual(LAlice, UserKey);
end;

procedure TMCPIdentityTest.DifferentIssuersDoNotShare;
var
  LFirst: string;
begin
  // Two identity providers may well hand out the same subject
  Authenticate('https://one.example.com', '42');
  LFirst := UserKey;

  Authenticate('https://two.example.com', '42');
  Assert.AreNotEqual(LFirst, UserKey);
end;

procedure TMCPIdentityTest.IssuerSpellingsShareAnOwner;
var
  LOwner, LPartition: string;
begin
  // The validator accepts both as one trusted issuer (TOAuthConfig.SameIssuer)
  Authenticate('https://auth.example.com/realms/x', 'alice');
  LOwner := UserKey;
  LPartition := TMCPIdentity.PartitionKey(FContext);

  Authenticate('HTTPS://Auth.Example.com/realms/x/', 'alice');
  Assert.AreEqual(LOwner, UserKey, 'the owner');
  Assert.AreEqual(LPartition, TMCPIdentity.PartitionKey(FContext), 'the partition');

  // The path is not folded: it is case-sensitive in SameIssuer too
  Authenticate('https://auth.example.com/realms/X', 'alice');
  Assert.AreNotEqual(LOwner, UserKey);
end;

procedure TMCPIdentityTest.TheOwnerKeyHidesTheSubject;
var
  LKey: string;
begin
  Authenticate('https://auth.example.com', 'alice@example.com');
  LKey := UserKey;

  Assert.AreEqual(MCP_OWNER_USER_PREFIX + THashSHA2.GetHashString(
    'https://auth.example.com'#10'alice@example.com', THashSHA2.TSHA2Version.SHA256), LKey);
  Assert.AreEqual(Length(MCP_OWNER_USER_PREFIX) + 64, Length(LKey));
  Assert.DoesNotContain(LKey, 'alice', False);
  Assert.DoesNotContain(LKey, MCP_KEY_SEPARATOR, False);
end;

procedure TMCPIdentityTest.ItemKeyJoinsOwnerAndItem;
begin
  Assert.AreEqual('default:todo.preferences',
    TMCPIdentity.ItemKey(MCP_OWNER_DEFAULT, 'todo.preferences'));

  Assert.WillRaise(
    procedure
    begin
      TMCPIdentity.ItemKey('', 'todo.preferences');
    end, EKVArgumentError);
end;

procedure TMCPIdentityTest.TryItemKeyFollowsTheOwner;
var
  LKey: string;
begin
  Assert.IsFalse(TMCPIdentity.TryItemKey(FContext, 'delphi.versions', LKey));
  Assert.AreEqual('', LKey);

  Authenticate('https://auth.example.com', 'alice');
  Assert.IsTrue(TMCPIdentity.TryItemKey(FContext, 'delphi.versions', LKey));
  Assert.AreEqual(UserKey + MCP_KEY_SEPARATOR + 'delphi.versions', LKey);

  FRequest.Protocol := TTransportProtocol.Stdio;
  Assert.IsTrue(TMCPIdentity.TryItemKey(FContext, 'delphi.versions', LKey));
  Assert.AreEqual('default:delphi.versions', LKey);
end;

procedure TMCPIdentityTest.AnEmptyItemIsRefused;
begin
  // Even with nobody to build the key for: a bug in the caller is not a
  // matter of who is calling
  Assert.WillRaise(
    procedure
    var
      LKey: string;
    begin
      TMCPIdentity.TryItemKey(FContext, '', LKey);
    end, EKVArgumentError);
end;

procedure TMCPIdentityTest.TwoOwnersKeepTheirOwnItems;
var
  LStorage: TMCPStorage;
  LKey, LValue: string;
begin
  LStorage := TMCPStorage.Create(TMCPStorageFactory.Create(TMCPStorageBackend.Memory));
  try
    Authenticate('https://auth.example.com', 'alice');
    Assert.IsTrue(TMCPIdentity.TryItemKey(FContext, 'delphi.platforms', LKey));
    LStorage.Collection(MCP_COLLECTION_APP).Put(LKey, '["Win64"]');

    Authenticate('https://auth.example.com', 'bob');
    Assert.IsTrue(TMCPIdentity.TryItemKey(FContext, 'delphi.platforms', LKey));
    Assert.IsFalse(LStorage.Collection(MCP_COLLECTION_APP).TryGet(LKey, LValue),
      'bob does not read alice''s platforms');
    LStorage.Collection(MCP_COLLECTION_APP).Put(LKey, '["Android64"]');

    Authenticate('https://auth.example.com', 'alice');
    Assert.IsTrue(TMCPIdentity.TryItemKey(FContext, 'delphi.platforms', LKey));
    Assert.AreEqual('["Win64"]', LStorage.Collection(MCP_COLLECTION_APP).Get(LKey));
  finally
    LStorage.Free;
  end;
end;

procedure TMCPIdentityTest.PartitionOfAnAnonymousRequest;
begin
  Assert.AreEqual(MCP_PARTITION_ANONYMOUS, TMCPIdentity.PartitionKey(FContext));

  // STDIO is anonymous to the cache: one user per process anyway
  FRequest.Protocol := TTransportProtocol.Stdio;
  Assert.AreEqual(MCP_PARTITION_ANONYMOUS, TMCPIdentity.PartitionKey(FContext));

  FRequest.Protocol := TTransportProtocol.StreamableHTTP;
  Authenticate('https://auth.example.com', 'alice');
  FToken.Authenticated := False;
  Assert.AreEqual(MCP_PARTITION_ANONYMOUS, TMCPIdentity.PartitionKey(FContext),
    'claims nobody checked are no identity');
end;

procedure TMCPIdentityTest.PartitionWithoutSubjectIsEmpty;
begin
  Authenticate('https://auth.example.com', '');
  Assert.AreEqual('', TMCPIdentity.PartitionKey(FContext), 'no identity, no cache');
end;

procedure TMCPIdentityTest.PartitionSeparatesClientsAndScopes;
var
  LFirst, LOtherClient, LOtherScope: string;
begin
  Authenticate('https://auth.example.com', 'alice', 'claude-desktop', 'docs:read');
  LFirst := TMCPIdentity.PartitionKey(FContext);
  Assert.AreEqual(MCP_PARTITION_LENGTH, Length(LFirst));
  Assert.AreEqual(THashSHA2.GetHashString(
    'https://auth.example.com'#10'alice'#10'claude-desktop'#10'docs:read',
    THashSHA2.TSHA2Version.SHA256).Substring(0, MCP_PARTITION_LENGTH), LFirst);

  Authenticate('https://auth.example.com', 'alice', 'vscode', 'docs:read');
  LOtherClient := TMCPIdentity.PartitionKey(FContext);

  Authenticate('https://auth.example.com', 'alice', 'claude-desktop', 'docs:read docs:write');
  LOtherScope := TMCPIdentity.PartitionKey(FContext);

  // Where the owner is one, the partition is three: the handlers authorize
  // on the grant, below the cache
  Assert.AreNotEqual(LFirst, LOtherClient);
  Assert.AreNotEqual(LFirst, LOtherScope);
  Assert.AreNotEqual(LOtherClient, LOtherScope);
end;

initialization
  TDUnitX.RegisterTestFixture(TMCPStorageTest);
  TDUnitX.RegisterTestFixture(TMCPIdentityTest);

end.
