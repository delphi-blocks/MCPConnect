{******************************************************************************}
{                                                                              }
{  Delphi MCP Connect Library                                                  }
{                                                                              }
{  Copyright (c) Paolo Rossi <dev@paolorossi.net>                              }
{                Luca Minuti <code@lucaminuti.it>                              }
{                                                                              }
{  All rights reserved.                                                        }
{                                                                              }
{  https://github.com/delphi-blocks/MCPConnect                                 }
{                                                                              }
{  Licensed under the MIT license                                              }
{                                                                              }
{******************************************************************************}
unit MCPConnect.Client.Auth.Store;

interface

{$I MCPConnect.inc}
{$SCOPEDENUMS ON}

{$IFDEF MSWINDOWS}

uses
  System.SysUtils, System.Classes, System.SyncObjs, System.JSON,

  MCPConnect.Client.Auth;

type
  /// <summary>
  ///   Encrypts with the Windows account of the user (DPAPI): there is no key to keep, and another user, or another
  ///   computer, cannot read it back.
  /// </summary>
  TMCPDataProtection = class
  public
    class function Protect(const AData: TBytes): TBytes; static;

    /// <summary>
    ///   The opposite of Protect. Raises EOSError when the data is damaged, or somebody else's.
    /// </summary>
    class function Unprotect(const AData: TBytes): TBytes; static;
  end;

  /// <summary>
  ///   Keeps the logins of TMCPOAuthAuthorizer in a file encrypted with the Windows account of the user.
  /// </summary>
  /// <remarks>
  ///   Several authorizers, and several processes, can use the same file. It keeps other users out, not the other
  ///   programs of the same user: that is as far as DPAPI goes.
  /// </remarks>
  TMCPProtectedFileStore = class(TInterfacedObject, IMCPTokenStore)
  private type
    EUnreadable = class(Exception);
  private
    FFileName: string;
    FMutex: TMutex;

    /// <summary>
    ///   All that is in the file; the caller owns it. Raises EUnreadable when it is there but means nothing.
    /// </summary>
    function ReadFile: TJSONObject;
    procedure WriteFile(AContent: TJSONObject);

    /// <summary>
    ///   Puts AValue under AKey, or takes AKey out when AValue is empty.
    /// </summary>
    procedure Change(const AKey, AValue: string);
  public
    constructor Create(const AFileName: string);
    destructor Destroy; override;

    function Load(const AKey: string): string;
    procedure Save(const AKey, AValue: string);
    procedure Delete(const AKey: string);

    property FileName: string read FFileName;
  end;

resourcestring
  SMCPStoreUnreadable = 'The file [%s] cannot be read. It is damaged, or another user wrote it: %s';

{$ENDIF}

implementation

{$IFDEF MSWINDOWS}

uses
  Winapi.Windows, System.IOUtils, System.Hash;

const
  // Fail rather than show a window
  CRYPTPROTECT_UI_FORBIDDEN = 1;

type
  TDataBlob = record
    Size: DWORD;
    Data: PByte;
  end;

function CryptProtectData(const ADataIn: TDataBlob; ADescription: PWideChar; AEntropy, AReserved, APrompt: Pointer;
  AFlags: DWORD; out ADataOut: TDataBlob): BOOL; stdcall; external 'crypt32.dll';

function CryptUnprotectData(const ADataIn: TDataBlob; ADescription: PPWideChar; AEntropy, AReserved, APrompt: Pointer;
  AFlags: DWORD; out ADataOut: TDataBlob): BOOL; stdcall; external 'crypt32.dll';

/// <summary>
///   The bytes of ABlob, which Windows allocated and is freed here.
/// </summary>
function TakeBytes(const ABlob: TDataBlob): TBytes;
begin
  try
    SetLength(Result, ABlob.Size);
    if ABlob.Size > 0 then
      Move(ABlob.Data^, Result[0], ABlob.Size);
  finally
    LocalFree(HLOCAL(ABlob.Data));
  end;
end;

{ TMCPDataProtection }

class function TMCPDataProtection.Protect(const AData: TBytes): TBytes;
var
  LIn, LOut: TDataBlob;
begin
  LIn.Size := Length(AData);
  LIn.Data := PByte(AData);
  if not CryptProtectData(LIn, nil, nil, nil, nil, CRYPTPROTECT_UI_FORBIDDEN, LOut) then
    RaiseLastOSError;
  Result := TakeBytes(LOut);
end;

class function TMCPDataProtection.Unprotect(const AData: TBytes): TBytes;
var
  LIn, LOut: TDataBlob;
begin
  LIn.Size := Length(AData);
  LIn.Data := PByte(AData);
  if not CryptUnprotectData(LIn, nil, nil, nil, nil, CRYPTPROTECT_UI_FORBIDDEN, LOut) then
    RaiseLastOSError;
  Result := TakeBytes(LOut);
end;

{ TMCPProtectedFileStore }

constructor TMCPProtectedFileStore.Create(const AFileName: string);
begin
  inherited Create;
  FFileName := TPath.GetFullPath(AFileName);
  // Named after the file, so that it holds between processes too
  FMutex := TMutex.Create(nil, False, 'Local\MCPConnect.Store.' + THashSHA2.GetHashString(FFileName.ToLowerInvariant));
end;

destructor TMCPProtectedFileStore.Destroy;
begin
  FMutex.Free;
  inherited;
end;

function TMCPProtectedFileStore.ReadFile: TJSONObject;
var
  LBytes: TBytes;
  LValue: TJSONValue;
begin
  if not TFile.Exists(FFileName) then
    Exit(TJSONObject.Create);

  // Outside the try: a file that is locked is not a file that is damaged
  LBytes := TFile.ReadAllBytes(FFileName);
  try
    LValue := TJSONObject.ParseJSONValue(TEncoding.UTF8.GetString(TMCPDataProtection.Unprotect(LBytes)));
    if not (LValue is TJSONObject) then
    begin
      LValue.Free;
      raise EJSONException.Create('JSON');
    end;
    Result := TJSONObject(LValue);
  except
    on E: Exception do
      raise EUnreadable.CreateFmt(SMCPStoreUnreadable, [FFileName, E.Message.Trim]);
  end;
end;

procedure TMCPProtectedFileStore.WriteFile(AContent: TJSONObject);
var
  LTemporary: string;
begin
  ForceDirectories(TPath.GetDirectoryName(FFileName));
  // Replaced only once the new one is complete
  LTemporary := FFileName + '.tmp';
  try
    TFile.WriteAllBytes(LTemporary, TMCPDataProtection.Protect(TEncoding.UTF8.GetBytes(AContent.ToJSON)));
    if not MoveFileEx(PChar(LTemporary), PChar(FFileName), MOVEFILE_REPLACE_EXISTING or MOVEFILE_WRITE_THROUGH) then
      RaiseLastOSError;
  except
    Winapi.Windows.DeleteFile(PChar(LTemporary));
    raise;
  end;
end;

procedure TMCPProtectedFileStore.Change(const AKey, AValue: string);
var
  LContent: TJSONObject;
begin
  FMutex.Acquire;
  try
    try
      LContent := ReadFile;
    except
      // No one can make anything of it any more: start over
      on EUnreadable do
        LContent := TJSONObject.Create;
    end;

    try
      LContent.RemovePair(AKey).Free;
      if AValue <> '' then
        LContent.AddPair(AKey, AValue);
      WriteFile(LContent);
    finally
      LContent.Free;
    end;
  finally
    FMutex.Release;
  end;
end;

function TMCPProtectedFileStore.Load(const AKey: string): string;
var
  LContent: TJSONObject;
  LValue: TJSONValue;
begin
  Result := '';
  FMutex.Acquire;
  try
    LContent := ReadFile;
    try
      LValue := LContent.Values[AKey];
      if Assigned(LValue) then
        Result := LValue.Value;
    finally
      LContent.Free;
    end;
  finally
    FMutex.Release;
  end;
end;

procedure TMCPProtectedFileStore.Save(const AKey, AValue: string);
begin
  Change(AKey, AValue);
end;

procedure TMCPProtectedFileStore.Delete(const AKey: string);
begin
  if TFile.Exists(FFileName) then
    Change(AKey, '');
end;

{$ENDIF}

end.
