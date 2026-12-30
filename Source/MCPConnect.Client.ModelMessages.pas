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

/// <summary>
///   The resources and the prompts of a server as messages for an AI model: the resource that an application has read, or the
///   prompt its user has chosen, become turns of a conversation. No AI library is needed here: MCPConnect.SmartCoreAI.Bridge
///   gives the turns to an agent of SmartCore AI.
/// </summary>
/// <remarks>
///   The providers refuse a whole request for one part they do not take, or for turns in the wrong order. So what they would
///   not take becomes a text that says so, and TMCPModelMessages.Conversation puts the turns in the order they want.
/// </remarks>
unit MCPConnect.Client.ModelMessages;

interface

{$I MCPConnect.inc}

uses
  System.SysUtils,

  MCPConnect.MCP.Types.Base,
  MCPConnect.MCP.Types.Prompts,
  MCPConnect.MCP.Types.Resources;

type
  /// <summary>
  ///   A text, or an image.
  /// </summary>
  TMCPModelPart = record
    /// <summary>
    ///   Empty for an image.
    /// </summary>
    Text: string;

    /// <summary>
    ///   Empty for a text.
    /// </summary>
    MimeType: string;

    Data: TBytes;

    constructor Create(const AText: string);

    /// <summary>
    ///   A content in Base64: an image when it is of a type the providers take, otherwise a text that says what it is.
    /// </summary>
    class function Binary(const AMimeType, ABase64: string): TMCPModelPart; static;

    /// <summary>
    ///   Whether AMimeType is an image that all the providers that take images accept.
    /// </summary>
    class function IsImageType(const AMimeType: string): Boolean; static;

    /// <summary>
    ///   What the model is told in the place of a content it cannot be given.
    /// </summary>
    /// <param name="ASize">
    ///   In bytes.
    /// </param>
    class function NotGiven(const AMimeType: string; ASize: Int64): string; static;

    function IsImage: Boolean;

    /// <summary>
    ///   The same as a text only: an image becomes a text that says what it is.
    /// </summary>
    function AsText: TMCPModelPart;
  end;

  /// <summary>
  ///   What the user, or the model, says in one go.
  /// </summary>
  TMCPModelTurn = record
    FromModel: Boolean;
    Parts: TArray<TMCPModelPart>;

    /// <summary>
    ///   Adds a part. A text goes on from the one before it, after a blank line, because a provider may put them side by side.
    ///   An empty one is left out.
    /// </summary>
    procedure Add(const APart: TMCPModelPart);
  end;

  /// <summary>
  ///   Makes the turns.
  /// </summary>
  TMCPModelMessages = class
  private
    class function PartsOf(AContents: TResourceContents): TArray<TMCPModelPart>; overload; static;
    class function PartsOf(AContent: TToolContent): TArray<TMCPModelPart>; overload; static;
  public
    /// <summary>
    ///   A resource as one turn of the user, with its URI in front and its end marked. No turn when there is nothing in it.
    /// </summary>
    /// <param name="AResult">
    ///   It stays of the caller, and is not used after this.
    /// </param>
    class function FromResource(AResult: TReadResourceResult): TArray<TMCPModelTurn>; static;

    /// <summary>
    ///   A turn for each message of a prompt, with its role. Those with nothing in them are left out.
    /// </summary>
    /// <param name="AResult">
    ///   It stays of the caller, and is not used after this.
    /// </param>
    class function FromPrompt(AResult: TGetPromptResult): TArray<TMCPModelTurn>; static;

    /// <summary>
    ///   The turns as a provider takes them: ATurns in their order, and then AText. Two turns of the same side are never one after
    ///   the other, the first is of the user, and the model shows no images.
    /// </summary>
    /// <param name="AText">
    ///   What the user has written. When it is empty the last turn may be of the model, after a prompt that ends so: a provider
    ///   refuses that, and the user has to write something.
    /// </param>
    /// <param name="ATakesImages">
    ///   Whether the provider takes images. When it does not, the model reads that there was one.
    /// </param>
    class function Conversation(const ATurns: TArray<TMCPModelTurn>; const AText: string;
      ATakesImages: Boolean): TArray<TMCPModelTurn>; static;
  end;

implementation

uses
  System.NetEncoding, System.StrUtils;

const
  LF = #10;

  SNotGivenFmt = '(a content of type %s, about %d bytes, that you cannot be given)';
  SUnknownType = 'unknown';
  SResourceFmt = 'Resource %s';
  SEndOfResource = '(end of the resource)';
  SResourceLinkFmt = 'Resource link: %s <%s>';
  SAssistantHasSaid = 'The assistant has said:';

{ TMCPModelPart }

constructor TMCPModelPart.Create(const AText: string);
begin
  Text := AText;
  MimeType := '';
  Data := nil;
end;

class function TMCPModelPart.IsImageType(const AMimeType: string): Boolean;
begin
  Result := MatchText(AMimeType, ['image/png', 'image/jpeg', 'image/webp']);
end;

class function TMCPModelPart.NotGiven(const AMimeType: string; ASize: Int64): string;
begin
  Result := Format(SNotGivenFmt, [IfThen(AMimeType <> '', AMimeType, SUnknownType), ASize]);
end;

class function TMCPModelPart.Binary(const AMimeType, ABase64: string): TMCPModelPart;
begin
  if not IsImageType(AMimeType) then
    Exit(TMCPModelPart.Create(NotGiven(AMimeType, Int64(Length(ABase64)) * 3 div 4)));
  Result := TMCPModelPart.Create('');
  Result.MimeType := AMimeType.ToLower;
  Result.Data := TNetEncoding.Base64.DecodeStringToBytes(ABase64);
end;

function TMCPModelPart.IsImage: Boolean;
begin
  Result := MimeType <> '';
end;

function TMCPModelPart.AsText: TMCPModelPart;
begin
  if IsImage then
    Result := TMCPModelPart.Create(NotGiven(MimeType, Length(Data)))
  else
    Result := Self;
end;

{ TMCPModelTurn }

procedure TMCPModelTurn.Add(const APart: TMCPModelPart);
begin
  if not APart.IsImage and (APart.Text.Trim = '') then
    Exit;

  // Always a new array: the old one may be of another turn too
  if (Parts <> nil) and not APart.IsImage and not Parts[High(Parts)].IsImage then
    Parts := Copy(Parts, 0, High(Parts)) + [TMCPModelPart.Create(Parts[High(Parts)].Text + LF + LF + APart.Text)]
  else
    Parts := Parts + [APart];
end;

{ TMCPModelMessages }

class function TMCPModelMessages.PartsOf(AContents: TResourceContents): TArray<TMCPModelPart>;
var
  LTitle: string;
begin
  // The model has to know what it is reading, and where it ends
  LTitle := Format(SResourceFmt, [AContents.Uri]);
  if AContents.MimeType.GetValueOrDefault('') <> '' then
    LTitle := LTitle + ' (' + AContents.MimeType.Value + ')';
  LTitle := LTitle + ':';

  if AContents is TTextResourceContents then
    Result := [TMCPModelPart.Create(LTitle + LF + TTextResourceContents(AContents).Text + LF + SEndOfResource)]
  else if AContents is TBlobResourceContents then
    Result := [TMCPModelPart.Create(LTitle),
      TMCPModelPart.Binary(AContents.MimeType.GetValueOrDefault(''), TBlobResourceContents(AContents).Blob)]
  else
    Result := [];
end;

class function TMCPModelMessages.PartsOf(AContent: TToolContent): TArray<TMCPModelPart>;
begin
  Result := [];
  if AContent is TTextContent then
    Result := [TMCPModelPart.Create(TTextContent(AContent).Text)]
  else if AContent is TImageContent then
    Result := [TMCPModelPart.Binary(TImageContent(AContent).MimeType, TImageContent(AContent).Data)]
  else if AContent is TAudioContent then
    Result := [TMCPModelPart.Binary(TAudioContent(AContent).MimeType, TAudioContent(AContent).Data)]
  else if AContent is TResourceLink then
    // The model cannot read a resource by itself
    Result := [TMCPModelPart.Create(Format(SResourceLinkFmt, [TResourceLink(AContent).Name, TResourceLink(AContent).Uri]))]
  else if AContent is TEmbeddedResourceText then
  begin
    if Assigned(TEmbeddedResourceText(AContent).Resource) then
      Result := PartsOf(TEmbeddedResourceText(AContent).Resource);
  end
  else if AContent is TEmbeddedResourceBlob then
  begin
    if Assigned(TEmbeddedResourceBlob(AContent).Resource) then
      Result := PartsOf(TEmbeddedResourceBlob(AContent).Resource);
  end;
end;

class function TMCPModelMessages.FromResource(AResult: TReadResourceResult): TArray<TMCPModelTurn>;
var
  LTurn: TMCPModelTurn;
  LContents: TResourceContents;
  LPart: TMCPModelPart;
begin
  Result := [];
  LTurn := Default(TMCPModelTurn);
  if Assigned(AResult.Contents) then
    for LContents in AResult.Contents do
      for LPart in PartsOf(LContents) do
        LTurn.Add(LPart);
  if LTurn.Parts <> nil then
    Result := [LTurn];
end;

class function TMCPModelMessages.FromPrompt(AResult: TGetPromptResult): TArray<TMCPModelTurn>;
var
  LTurn: TMCPModelTurn;
  LMessage: TPromptMessageBase;
  LPart: TMCPModelPart;
begin
  Result := [];
  if not Assigned(AResult.Messages) then
    Exit;

  for LMessage in AResult.Messages do
  begin
    LTurn := Default(TMCPModelTurn);
    LTurn.FromModel := LMessage.Role = TRole.Assistant;
    for LPart in PartsOf(LMessage.GetContent) do
      LTurn.Add(LPart);
    if LTurn.Parts <> nil then
      Result := Result + [LTurn];
  end;
end;

class function TMCPModelMessages.Conversation(const ATurns: TArray<TMCPModelTurn>; const AText: string;
  ATakesImages: Boolean): TArray<TMCPModelTurn>;
var
  LTurns: TArray<TMCPModelTurn>;

  procedure AddTurn(const ATurn: TMCPModelTurn);
  var
    LPart: TMCPModelPart;
    LNew: TMCPModelTurn;
    LFirst: Boolean;
  begin
    // A conversation starts with the user, and here it may be the start: what the model has said is then told by the user
    LFirst := ATurn.FromModel and (LTurns = nil);
    LNew := Default(TMCPModelTurn);
    LNew.FromModel := ATurn.FromModel and not LFirst;
    for LPart in ATurn.Parts do
      // Images are only for the user to show
      if ATakesImages and not LNew.FromModel then
        LNew.Add(LPart)
      else
        LNew.Add(LPart.AsText);
    if LNew.Parts = nil then
      Exit;

    if (LTurns = nil) or (LTurns[High(LTurns)].FromModel <> LNew.FromModel) then
    begin
      LTurns := LTurns + [Default(TMCPModelTurn)];
      LTurns[High(LTurns)].FromModel := LNew.FromModel;
    end;
    if LFirst then
      LTurns[High(LTurns)].Add(TMCPModelPart.Create(SAssistantHasSaid));
    for LPart in LNew.Parts do
      LTurns[High(LTurns)].Add(LPart);
  end;

var
  LTurn: TMCPModelTurn;
begin
  LTurns := nil;
  for LTurn in ATurns do
    AddTurn(LTurn);

  LTurn := Default(TMCPModelTurn);
  LTurn.Add(TMCPModelPart.Create(AText));
  AddTurn(LTurn);
  Result := LTurns;
end;

end.
