unit MCPExplorer.Secrets;

{
  Keeps secrets out of a JSON file in clear text: a Neon serializer that encrypts a member with
  the Windows account of the user (DPAPI). There is no key to keep anywhere, and another user, or
  another computer, cannot read the value back. No VCL.
}

interface

uses
  System.SysUtils, System.JSON, System.Rtti, System.TypInfo,

  Neon.Core.Persistence;

type
  /// <summary>
  ///   Encrypts the member it is put on, with both attributes:
  ///   [NeonSerialize(TSecretSerializer), NeonDeserialize(TSecretSerializer)].
  /// </summary>
  /// <remarks>
  ///   <para>
  ///     On a string it encrypts the whole value. On a TArray&lt;string&gt; of "Name=Value" lines it encrypts
  ///     each value and leaves the name readable.
  ///   </para>
  ///   <para>
  ///     A value that is not marked as encrypted is taken as it is: one can be typed into the file, and is
  ///     encrypted the next time it is saved. One that cannot be decrypted is read as blank, with a warning.
  ///   </para>
  /// </remarks>
  TSecretSerializer = class(TCustomSerializer)
  private
    class function DecryptOrBlank(const AText, AWhat: string; AContext: IDeserializerContext): string; static;
  protected
    class function CanHandle(AType: PTypeInfo): Boolean; override;
  public
    function Serialize(const AValue: TValue; ANeonObject: TNeonRttiObject; AContext: ISerializerContext): TJSONValue; override;
    function Deserialize(AValue: TJSONValue; const AData: TValue; ANeonObject: TNeonRttiObject;
      AContext: IDeserializerContext): TValue; override;

    /// <summary>
    ///   AText encrypted, marked as such and in base64; an empty one stays empty.
    /// </summary>
    class function Encrypt(const AText: string): string; static;

    /// <summary>
    ///   The opposite of Encrypt. A text without the mark is returned as it is.
    /// </summary>
    /// <exception cref="EOSError">
    ///   Another user, or another computer, encrypted it.
    /// </exception>
    class function Decrypt(const AText: string): string; static;
  end;

implementation

uses
  Winapi.Windows, System.NetEncoding;

const
  /// <summary>
  ///   Tells an encrypted value from one typed by hand.
  /// </summary>
  MARK = 'dpapi:';

  /// <summary>
  ///   Fail rather than show a window.
  /// </summary>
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

{ TSecretSerializer }

class function TSecretSerializer.CanHandle(AType: PTypeInfo): Boolean;
begin
  // Never registered for a type: it is named on the members that need it
  Result := False;
end;

class function TSecretSerializer.Encrypt(const AText: string): string;
var
  LBytes: TBytes;
  LIn, LOut: TDataBlob;
begin
  if AText = '' then
    Exit('');

  LBytes := TEncoding.UTF8.GetBytes(AText);
  LIn.Size := Length(LBytes);
  LIn.Data := PByte(LBytes);
  if not CryptProtectData(LIn, nil, nil, nil, nil, CRYPTPROTECT_UI_FORBIDDEN, LOut) then
    RaiseLastOSError;
  Result := MARK + TNetEncoding.Base64String.EncodeBytesToString(TakeBytes(LOut));
end;

class function TSecretSerializer.Decrypt(const AText: string): string;
var
  LBytes: TBytes;
  LIn, LOut: TDataBlob;
begin
  if not AText.StartsWith(MARK) then
    Exit(AText);

  LBytes := TNetEncoding.Base64String.DecodeStringToBytes(AText.Substring(Length(MARK)));
  LIn.Size := Length(LBytes);
  LIn.Data := PByte(LBytes);
  if not CryptUnprotectData(LIn, nil, nil, nil, nil, CRYPTPROTECT_UI_FORBIDDEN, LOut) then
    RaiseLastOSError;
  Result := TEncoding.UTF8.GetString(TakeBytes(LOut));
end;

class function TSecretSerializer.DecryptOrBlank(const AText, AWhat: string; AContext: IDeserializerContext): string;
begin
  try
    Result := Decrypt(AText);
  except
    on E: Exception do
    begin
      AContext.LogError(Format('%s cannot be decrypted and has to be typed again. %s', [AWhat, E.Message.Trim]));
      Result := '';
    end;
  end;
end;

function TSecretSerializer.Serialize(const AValue: TValue; ANeonObject: TNeonRttiObject;
  AContext: ISerializerContext): TJSONValue;
var
  LLine: string;
  LLines: TArray<string>;
  LEquals: Integer;
begin
  // Nothing to keep is nothing to write
  Result := nil;

  if AValue.TypeInfo = TypeInfo(TArray<string>) then
  begin
    LLines := AValue.AsType<TArray<string>>;
    if Length(LLines) = 0 then
      Exit;

    Result := TJSONArray.Create;
    try
      for LLine in LLines do
      begin
        // Without a name it is all value
        LEquals := LLine.IndexOf('=');
        TJSONArray(Result).Add(LLine.Substring(0, LEquals + 1) + Encrypt(LLine.Substring(LEquals + 1)));
      end;
    except
      Result.Free;
      raise;
    end;
  end
  else if AValue.AsString <> '' then
    Result := TJSONString.Create(Encrypt(AValue.AsString));
end;

function TSecretSerializer.Deserialize(AValue: TJSONValue; const AData: TValue; ANeonObject: TNeonRttiObject;
  AContext: IDeserializerContext): TValue;
var
  LItem: TJSONValue;
  LLine, LName: string;
  LLines: TArray<string>;
  LEquals: Integer;
begin
  if AData.TypeInfo <> TypeInfo(TArray<string>) then
    Exit(DecryptOrBlank(AValue.Value, 'The token', AContext));

  if not (AValue is TJSONArray) then
    raise EJSONException.Create('An array of "Name=Value" strings expected');

  LLines := [];
  for LItem in TJSONArray(AValue) do
  begin
    LLine := LItem.Value;
    // The equals signs that end a base64 text are not the one after a name
    LEquals := -1;
    if not LLine.StartsWith(MARK) then
      LEquals := LLine.IndexOf('=');
    LName := LLine.Substring(0, LEquals + 1);
    LLines := LLines + [LName + DecryptOrBlank(LLine.Substring(LEquals + 1), 'The value of "' + LName + '"', AContext)];
  end;
  Result := TValue.From<TArray<string>>(LLines);
end;

end.
