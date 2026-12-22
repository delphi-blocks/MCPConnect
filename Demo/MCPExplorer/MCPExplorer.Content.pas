unit MCPExplorer.Content;

{
  Turns what a call brought back into text: the contents of a tool result, of a resource and of a
  prompt, and the error when there is none. No state, no VCL.
}

interface

uses
  System.SysUtils, System.Classes, System.JSON,

  MCPConnect.MCP.Types.Base,
  MCPConnect.MCP.Types.Resources,
  MCPConnect.MCP.Types.Prompts;

type
  TContentText = class
  private
    class procedure AddBinary(ALines: TStrings; const ATitle, AMimeType, ABase64: string); static;
    class procedure AddResource(ALines: TStrings; const ATitle: string; AContents: TResourceContents); static;
    class function MessageContent(AMessage: TPromptMessageBase): TToolContent; static;
  public
    /// <summary>
    ///   Adds a title and the text under it, apart from what is already there.
    /// </summary>
    class procedure AddSection(ALines: TStrings; const ATitle, AText: string); static;

    /// <summary>
    ///   Adds a content under its type; ABefore goes in front of it in the title. A binary one only as
    ///   its MIME type and size.
    /// </summary>
    class procedure AddContent(ALines: TStrings; const ABefore: string; AContent: TToolContent); static;

    /// <summary>
    ///   The lines as one text, for a memo.
    /// </summary>
    class function Join(ALines: TStrings): string; static;

    /// <summary>
    ///   A JSON value, indented when it has something inside.
    /// </summary>
    class function Pretty(AValue: TJSONValue): string; static;

    /// <summary>
    ///   What a resource holds: each of its contents under its URI and MIME type.
    /// </summary>
    class function Resource(AResult: TReadResourceResult): string; static;

    /// <summary>
    ///   The messages of a prompt, each under the role that says it.
    /// </summary>
    class function Prompt(AResult: TGetPromptResult): string; static;

    /// <summary>
    ///   Why a call failed, with the data the server sent along.
    /// </summary>
    class function Error(AError: Exception): string; static;

    /// <summary>
    ///   The bytes of a content, as they go to a file: a text one is UTF-8, without a BOM.
    /// </summary>
    class function Bytes(AContents: TResourceContents): TBytes; static;

    /// <summary>
    ///   A name for that file: the end of the URI, with the extension of the MIME type if it has none.
    /// </summary>
    class function FileName(AContents: TResourceContents): string; static;
  end;

implementation

uses
  System.NetEncoding, System.Net.Mime,

  Neon.Core.Nullables,

  JRPC.Core,

  MCPConnect.Client;

/// <summary>
///   AText up to the first of ADelimiters.
/// </summary>
function UpTo(const AText: string; const ADelimiters: array of Char): string;
var
  LEnd: Integer;
begin
  Result := AText;
  LEnd := AText.IndexOfAny(ADelimiters);
  if LEnd >= 0 then
    Result := AText.Substring(0, LEnd);
end;

{ TContentText }

class function TContentText.Pretty(AValue: TJSONValue): string;
begin
  if (AValue is TJSONObject) or (AValue is TJSONArray) then
    Result := AValue.Format(2)
  else
    Result := AValue.ToJSON;
end;

class function TContentText.Join(ALines: TStrings): string;
begin
  // The texts come with the line breaks of whoever wrote the server
  Result := AdjustLineBreaks(ALines.Text, tlbsCRLF).TrimRight;
end;

class procedure TContentText.AddSection(ALines: TStrings; const ATitle, AText: string);
begin
  if ALines.Count > 0 then
    ALines.Add('');
  ALines.Add('--- ' + ATitle + ' ---');
  if AText <> '' then
    ALines.Add(AText);
end;

class procedure TContentText.AddBinary(ALines: TStrings; const ATitle, AMimeType, ABase64: string);
begin
  AddSection(ALines, ATitle, Format('%s, about %d bytes', [AMimeType, Int64(Length(ABase64)) * 3 div 4]));
end;

class procedure TContentText.AddResource(ALines: TStrings; const ATitle: string; AContents: TResourceContents);
begin
  if AContents is TBlobResourceContents then
    AddBinary(ALines, ATitle, AContents.MimeType.GetValueOrDefault('unknown type'), TBlobResourceContents(AContents).Blob)
  else if AContents is TTextResourceContents then
    AddSection(ALines, ATitle, TTextResourceContents(AContents).Text)
  else
    AddSection(ALines, ATitle, '');
end;

class procedure TContentText.AddContent(ALines: TStrings; const ABefore: string; AContent: TToolContent);
begin
  if AContent is TTextContent then
    AddSection(ALines, ABefore + 'text', TTextContent(AContent).Text)
  else if AContent is TImageContent then
    AddBinary(ALines, ABefore + 'image', TImageContent(AContent).MimeType, TImageContent(AContent).Data)
  else if AContent is TAudioContent then
    AddBinary(ALines, ABefore + 'audio', TAudioContent(AContent).MimeType, TAudioContent(AContent).Data)
  else if AContent is TResourceLink then
    AddSection(ALines, ABefore + 'resource link', TResourceLink(AContent).Uri)
  else if AContent is TEmbeddedResourceText then
    AddResource(ALines, ABefore + 'resource ' + TEmbeddedResourceText(AContent).Resource.Uri,
      TEmbeddedResourceText(AContent).Resource)
  else if AContent is TEmbeddedResourceBlob then
    AddResource(ALines, ABefore + 'resource ' + TEmbeddedResourceBlob(AContent).Resource.Uri,
      TEmbeddedResourceBlob(AContent).Resource)
  else if Assigned(AContent) then
    AddSection(ALines, ABefore + AContent.&Type, '')
  else
    AddSection(ALines, ABefore + 'no content', '');
end;

class function TContentText.Resource(AResult: TReadResourceResult): string;
var
  LLines: TStringList;
  LContents: TResourceContents;
  LTitle: string;
begin
  LLines := TStringList.Create;
  try
    for LContents in AResult.Contents do
    begin
      LTitle := LContents.Uri;
      if (LContents is TTextResourceContents) and (LContents.MimeType.GetValueOrDefault('') <> '') then
        LTitle := LTitle + ', ' + LContents.MimeType.Value;
      AddResource(LLines, LTitle, LContents);
    end;

    if LLines.Count = 0 then
      LLines.Add('(there are no contents)');

    // 0 says "do not cache", and is also what a server that says nothing leaves here
    if AResult.TtlMs > 0 then
      if AResult.CacheScope = TCacheScope.ScopePublic then
        AddSection(LLines, 'cache', Format('%d ms, public', [AResult.TtlMs]))
      else
        AddSection(LLines, 'cache', Format('%d ms, private', [AResult.TtlMs]));

    Result := Join(LLines);
  finally
    LLines.Free;
  end;
end;

class function TContentText.MessageContent(AMessage: TPromptMessageBase): TToolContent;
begin
  // The content is a field of the generic class, one for each type of content
  if AMessage is TPromptMessage<TTextContent> then
    Result := TPromptMessage<TTextContent>(AMessage).Content
  else if AMessage is TPromptMessage<TImageContent> then
    Result := TPromptMessage<TImageContent>(AMessage).Content
  else if AMessage is TPromptMessage<TAudioContent> then
    Result := TPromptMessage<TAudioContent>(AMessage).Content
  else if AMessage is TPromptMessage<TResourceLink> then
    Result := TPromptMessage<TResourceLink>(AMessage).Content
  else if AMessage is TPromptMessage<TEmbeddedResourceText> then
    Result := TPromptMessage<TEmbeddedResourceText>(AMessage).Content
  else if AMessage is TPromptMessage<TEmbeddedResourceBlob> then
    Result := TPromptMessage<TEmbeddedResourceBlob>(AMessage).Content
  else if AMessage is TPromptMessage<TToolContent> then
    Result := TPromptMessage<TToolContent>(AMessage).Content
  else
    Result := nil;
end;

class function TContentText.Prompt(AResult: TGetPromptResult): string;
const
  ROLES: array[TRole] of string = ('assistant', 'user');
var
  LLines: TStringList;
  LMessage: TPromptMessageBase;
begin
  LLines := TStringList.Create;
  try
    if AResult.Description.GetValueOrDefault('') <> '' then
      LLines.Add(AResult.Description.Value);

    for LMessage in AResult.Messages do
      AddContent(LLines, ROLES[LMessage.Role] + ': ', MessageContent(LMessage));

    if AResult.Messages.Count = 0 then
      LLines.Add('(there are no messages)');
    Result := Join(LLines);
  finally
    LLines.Free;
  end;
end;

class function TContentText.Error(AError: Exception): string;
var
  LRemote: EJRPCRemoteError;
begin
  if AError is EMCPClientInputRequiredError then
    Result := 'The server asks for input before it answers, which the explorer cannot give:' + sLineBreak +
      Pretty(EMCPClientInputRequiredError(AError).Payload)
  else if AError is EJRPCRemoteError then
  begin
    LRemote := EJRPCRemoteError(AError);
    Result := Format('JSON-RPC error %d: %s', [LRemote.Code, LRemote.Message]);
    if Assigned(LRemote.ErrorData) then
      Result := Result + sLineBreak + Pretty(LRemote.ErrorData);
  end
  else
    Result := AError.Message;

  Result := AdjustLineBreaks(Result, tlbsCRLF);
end;

class function TContentText.Bytes(AContents: TResourceContents): TBytes;
begin
  if AContents is TBlobResourceContents then
    Result := TNetEncoding.Base64.DecodeStringToBytes(TBlobResourceContents(AContents).Blob)
  else if AContents is TTextResourceContents then
    Result := TEncoding.UTF8.GetBytes(TTextResourceContents(AContents).Text)
  else
    Result := nil;
end;

class function TContentText.FileName(AContents: TResourceContents): string;
var
  LExtension: string;
  LKind: TMimeTypes.TKind;
  LIndex: Integer;
begin
  Result := UpTo(AContents.Uri, ['?', '#']).TrimRight(['/']);
  Result := Result.Substring(Result.LastIndexOf('/') + 1);

  // The URI is the server's: nothing in it may lead to another folder
  for LIndex := 1 to Length(Result) do
    if (Result[LIndex] < ' ') or (Pos(Result[LIndex], '<>:"/\|?*') > 0) then
      Result[LIndex] := '_';
  Result := Result.TrimLeft(['.']);
  if Result = '' then
    Result := 'resource';

  if (ExtractFileExt(Result) = '') and
    TMimeTypes.Default.GetTypeInfo(UpTo(AContents.MimeType.GetValueOrDefault(''), [';']), LExtension, LKind) then
    Result := Result + '.' + LExtension.TrimLeft(['.']);
end;

end.
