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

implementation

uses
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

initialization
  TDUnitX.RegisterTestFixture(TMCPStorageTest);

end.
