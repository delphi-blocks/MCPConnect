unit TestServer.Samples;

{
  The binaries the server answers with, made here so that the demo carries no
  files: a picture and a sound a client can really show and play.
}

interface

uses
  System.SysUtils;

type
  TSamples = class sealed
  public
    /// <summary>
    ///   A PNG with a color gradient and a white frame, which shows whether a client crops or stretches it.
    /// </summary>
    class function Png(AWidth, AHeight: Integer): TBytes; static;

    /// <summary>
    ///   A WAV with a tone of AFrequency hertz: mono, 16 bits, 8000 samples a second.
    /// </summary>
    class function Wav(AFrequency, AMilliseconds: Integer): TBytes; static;

    /// <summary>
    ///   ACount bytes that are no text and no known format: 0 to 255, over and over.
    /// </summary>
    class function Binary(ACount: Integer): TBytes; static;
  end;

implementation

uses
  System.Classes,
  System.ZLib;

procedure WriteBigEndian(AStream: TStream; AValue: Cardinal);
var
  LBytes: array [0 .. 3] of Byte;
begin
  LBytes[0] := Byte(AValue shr 24);
  LBytes[1] := Byte(AValue shr 16);
  LBytes[2] := Byte(AValue shr 8);
  LBytes[3] := Byte(AValue);
  AStream.WriteBuffer(LBytes, SizeOf(LBytes));
end;

procedure WriteChunk(AStream: TStream; const AName: string; const AData: TBytes);
var
  LBody: TBytes;
begin
  // The checksum covers the name and the data, the length only the data
  LBody := TEncoding.ASCII.GetBytes(AName) + AData;
  WriteBigEndian(AStream, Length(AData));
  AStream.WriteBuffer(LBody, Length(LBody));
  WriteBigEndian(AStream, crc32(0, PByte(LBody), Length(LBody)));
end;

{ TSamples }

class function TSamples.Png(AWidth, AHeight: Integer): TBytes;
const
  SIGNATURE: array [0 .. 7] of Byte = ($89, $50, $4E, $47, $0D, $0A, $1A, $0A);
var
  LHeader: TBytesStream;
  LImage: TBytesStream;
  LPacked: TBytes;
  LPixels: TBytes;
  LPos: Integer;
  X, Y: Integer;
begin
  // One byte a row for the filter (none), then red, green and blue
  SetLength(LPixels, AHeight * (1 + AWidth * 3));
  LPos := 0;
  for Y := 0 to AHeight - 1 do
  begin
    LPixels[LPos] := 0;
    Inc(LPos);
    for X := 0 to AWidth - 1 do
    begin
      if (X = 0) or (Y = 0) or (X = AWidth - 1) or (Y = AHeight - 1) then
      begin
        LPixels[LPos] := 255;
        LPixels[LPos + 1] := 255;
        LPixels[LPos + 2] := 255;
      end
      else
      begin
        LPixels[LPos] := X * 255 div AWidth;
        LPixels[LPos + 1] := Y * 255 div AHeight;
        LPixels[LPos + 2] := 160;
      end;
      Inc(LPos, 3);
    end;
  end;
  ZCompress(LPixels, LPacked);

  LHeader := TBytesStream.Create;
  LImage := TBytesStream.Create;
  try
    WriteBigEndian(LHeader, AWidth);
    WriteBigEndian(LHeader, AHeight);
    // 8 bits a channel, true color, and the only compression, filter and (no) interlace there are
    LHeader.WriteData(TBytes.Create(8, 2, 0, 0, 0), 5);

    LImage.WriteBuffer(SIGNATURE, SizeOf(SIGNATURE));
    WriteChunk(LImage, 'IHDR', Copy(LHeader.Bytes, 0, LHeader.Size));
    WriteChunk(LImage, 'IDAT', LPacked);
    WriteChunk(LImage, 'IEND', nil);
    Result := Copy(LImage.Bytes, 0, LImage.Size);
  finally
    LImage.Free;
    LHeader.Free;
  end;
end;

class function TSamples.Wav(AFrequency, AMilliseconds: Integer): TBytes;
const
  SAMPLE_RATE = 8000;
var
  LCount: Integer;
  LIndex: Integer;
  LSize: Integer;
  LStream: TBytesStream;
  LWriter: TBinaryWriter;
begin
  LCount := SAMPLE_RATE * AMilliseconds div 1000;
  LSize := LCount * SizeOf(SmallInt);

  LStream := TBytesStream.Create;
  LWriter := TBinaryWriter.Create(LStream);
  try
    LWriter.Write(TEncoding.ASCII.GetBytes('RIFF'));
    LWriter.Write(Integer(36 + LSize));
    LWriter.Write(TEncoding.ASCII.GetBytes('WAVEfmt '));
    LWriter.Write(Integer(16));
    LWriter.Write(SmallInt(1));                            // PCM
    LWriter.Write(SmallInt(1));                            // mono
    LWriter.Write(Integer(SAMPLE_RATE));
    LWriter.Write(Integer(SAMPLE_RATE * SizeOf(SmallInt)));
    LWriter.Write(SmallInt(SizeOf(SmallInt)));
    LWriter.Write(SmallInt(16));
    LWriter.Write(TEncoding.ASCII.GetBytes('data'));
    LWriter.Write(LSize);
    for LIndex := 0 to LCount - 1 do
      LWriter.Write(SmallInt(Round(8000 * Sin(2 * Pi * AFrequency * LIndex / SAMPLE_RATE))));
    Result := Copy(LStream.Bytes, 0, LStream.Size);
  finally
    LWriter.Free;
    LStream.Free;
  end;
end;

class function TSamples.Binary(ACount: Integer): TBytes;
var
  LIndex: Integer;
begin
  SetLength(Result, ACount);
  for LIndex := 0 to ACount - 1 do
    Result[LIndex] := Byte(LIndex);
end;

end.
