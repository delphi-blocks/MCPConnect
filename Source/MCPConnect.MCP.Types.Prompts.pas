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
unit MCPConnect.MCP.Types.Prompts;

interface

{$I 'MCPConnect.inc' }

uses
  System.SysUtils,
  System.Classes,
  System.Rtti,
  System.JSON,
  System.Types,
  System.Generics.Collections,

  Neon.Core.Types,
  Neon.Core.Nullables,
  Neon.Core.Attributes,
  Neon.Core.Persistence,
  Neon.Core.Persistence.JSON,
  Neon.Core.Persistence.JSON.Schema,
  Neon.Core.Serializers.RTL,
  Neon.Core.Utils,

  MCPConnect.MCP.Types.Base,
  MCPConnect.MCP.Types.Mrtr,
  MCPConnect.MCP.Attributes;


type


  /// <summary>
  ///   Parameters for a `prompts/get` request.
  /// </summary>
  TGetPromptRequestParams = class(TMrtrRequestParams);


  /// <summary>
  ///   Describes an argument that a prompt can accept.
  /// </summary>
  TPromptArgument = record
    /// <summary>
    /// The name of the argument.
    /// </summary>
    Name: string;

    /// <summary>
    /// A human-readable description of the argument.
    /// </summary>
    Description: NullString;

    /// <summary>
    /// Whether this argument must be provided.
    /// If true, clients must include this argument when calling prompts/get.
    /// </summary>
    Required: NullBoolean;

    /// <summary>
    ///   Intended for UI and end-user contexts � optimized to be human-readable and easily
    ///   understood, even by those unfamiliar with domain-specific terminology
    /// </summary>
    /// <remarks>
    ///   If not provided, the name should be used for display (except for Tool, where
    ///   annotations.title should be given precedence over using name, if present)
    /// </remarks>
    Title: NullString;

    class function New(const AName, ADescription: string): TPromptArgument; static;
  end;

  TPromptArguments = TArray<TPromptArgument>;


  /// <summary>
  ///   A single argument configured for a manually-registered prompt (registered without
  ///   [McpParam]/[McpArgument] attributes) - used to resolve the MCP-facing argument name
  ///   at invoke time regardless of registration path.
  /// </summary>
  TMCPPromptParam = class(TMetaClass)
  public
    Param: TRttiParameter;
    ParamName: string;
    Name: string;
  end;

  /// <summary>
  /// Represents a known resource that the server is capable of reading.
  /// </summary>
  TMCPPrompt = class(TMetaClass)
  public
    [NeonIgnore] PromptClass: TClass;
    [NeonIgnore] Method: TRttiMethod;
    [NeonIgnore] Category: string;
    [NeonIgnore] Disabled: Boolean;
    [NeonIgnore] MethodParams: TObjectList<TMCPPromptParam>;
    /// <summary>Scopes the caller's token must all carry (see [McpRequiredScope]).</summary>
    [NeonIgnore] RequiredScopes: TArray<string>;
  public

    /// <summary>
    /// A human-readable name for this resource.
    /// </summary>
    /// <remarks>This can be used by clients to populate UI elements.</remarks>
    Name: string;

    /// <summary>
    /// A description of what this resource represents.
    /// </summary>
    /// <remarks>This can be used by clients to improve the LLM's understanding of available resources. It can be thought of like a 'hint' to the model.</remarks>
    Description: NullString;

    /// <summary>
    ///   Optional set of sized icons that the client can display in a user interface. Clients that
    ///   support rendering icons MUST support at least the following MIME types:
    /// </summary>
    [NeonInclude(IncludeIf.NotEmpty)] Icons: TMCPIconList;

    /// <summary>
    ///   A list of arguments to use for templating the prompt
    /// </summary>
    Arguments: TPromptArguments;

    /// <summary>
    ///   Intended for UI and end-user contexts � optimized to be human-readable and easily
    ///   understood, even by those unfamiliar with domain-specific terminology
    /// </summary>
    /// <remarks>
    ///   If not provided, the name should be used for display (except for Tool, where
    ///   annotations.title should be given precedence over using name, if present)
    /// </remarks>
    Title: NullString;
  public
    constructor Create;
    destructor Destroy; override;

    function FindMCPParam(const AName: string): TMCPPromptParam;
    function FindRttiParam(const AName: string): TRttiParameter;
  end;

  TMCPPrompts = TObjectList<TMCPPrompt>;
  {$IFDEF HAS_ORDERED_DICTIONARY}
  TMCPPromptRegistry = class(TObjectOrderedDictionary<string, TMCPPrompt>);
  {$ELSE}
  TMCPPromptRegistry = class(TObjectDictionary<string, TMCPPrompt>);
  {$ENDIF}
  TMCPPromptFilterFunc = reference to function (APrompt: TMCPPrompt): Boolean;


  // The pre-MRTR TGetPromptParams and the TGetPromptRequest envelope are gone:
  // prompts/get takes TGetPromptRequestParams above, and the envelope is the
  // JRPC layer's.

  TPromptMessageBase = class
  public
    /// <summary>
    ///   The sender or recipient of messages and data in a conversation.
    /// </summary>
    /// <remarks>
    ///   Valid values: `assistant`, `user`
    /// </remarks>
    Role: TRole;

    //[NeonIgnore] ContentType: TResultContentType;

    constructor Create;

    /// <summary>
    ///   The Content of the descendant, whatever its type. Owned by the message; nil when there is none.
    /// </summary>
    function GetContent: TToolContent; virtual;
  end;

  /// <summary>
  ///   PromptMessage with a variable content
  /// </summary>
  TPromptMessage<T: TToolContent, constructor> = class(TPromptMessageBase)
  public
    /// <summary>
    ///   Can be TextContent, ImageContent, AudioContent, ResourceLink or EmbeddedResource
    /// </summary>
    Content: T;

    constructor Create; overload;
    constructor Create(const ARole: TRole); overload;
    destructor Destroy; override;

    function GetContent: TToolContent; override;
  end;

  /// <summary>
  ///   Builds the TPromptMessage&lt;T&gt; whose T matches the message's
  ///   "content", through TToolContentFactory.ClassFor, so a decoded prompt
  ///   keeps its text, image or resource. Named by [NeonItemFactory] on
  ///   TGetPromptResult.Messages.
  /// </summary>
  TPromptMessageFactory = class(TCustomFactory)
  public
    function Build(const AType: TRttiType; AValue: TJSONValue): TObject; override;
  end;

  TPromptMessages = class(TObjectList<TPromptMessageBase>)
  public
    function AddText(ARole: TRole; const AText: string): TTextContent;

    procedure AddImage(ARole: TRole; const AMime, ABase64: string); overload;
    procedure AddImage(ARole: TRole; const AMime: string; AImage: TStream); overload;

    procedure AddAudio(ARole: TRole; const AMime, ABase64: string); overload;
    procedure AddAudio(ARole: TRole; const AMime: string; AAudio: TStream); overload;

    procedure AddLink(ARole: TRole; const AMime, AUri, ADescription: string);

    procedure AddBlob(ARole: TRole; const AMime, ABase64: string); overload;
    procedure AddBlob(ARole: TRole; const AMime: string; ABlob: TStream); overload;
  end;

  /// <summary>
  ///  The server's response to a prompts/get request from the client.
  /// </summary>
  /// <remarks>
  ///   A Result, so it carries the required "resultType" - prompts/get is one
  ///   of the three requests that may answer "input_required" instead of
  ///   completing - but not a CacheableResult: the schema gives it no
  ///   ttlMs/cacheScope.
  /// </remarks>
  TGetPromptResult = class(TBaseResult)
  public

    /// <summary>
    /// A description of what this resource represents.
    /// </summary>
    /// <remarks>This can be used by clients to improve the LLM's understanding of available resources. It can be thought of like a 'hint' to the model.</remarks>
    Description: NullString;

    /// <summary>
    /// The MIME type of this resource, if known.
    /// </summary>
    [NeonItemFactory(TPromptMessageFactory)]
    Messages: TPromptMessages;
  public
    constructor Create; overload;
    constructor Create(AMessages: TPromptMessages); overload;
    destructor Destroy; override;
  end;


  /// <summary>
  /// The server's response to a prompts/list request from the client.
  /// </summary>
  TListPromptsResult = class(TCachedResult)
  public
    /// <summary>
    /// A list of available prompts.
    /// </summary>
    Prompts: TMCPPrompts;

    /// <summary>
    ///   An opaque token representing the pagination position after the last returned result. If present, there may be more results available
    /// </summary>
    NextCursor: NullString;

  public
    constructor Create;
    destructor Destroy; override;

    /// <summary>
    ///   Makes Prompts own its items (see TCachedResult.AdoptItems).
    /// </summary>
    procedure AdoptItems; override;

    function AddPrompt(const AName, ADescription: string): TMCPPrompt;
  end;


implementation

{ TGetPromptResult }

constructor TGetPromptResult.Create;
begin
  // The inherited call was missing, so the result "_meta" was never created
  inherited;
  Messages := TPromptMessages.Create;
end;

constructor TGetPromptResult.Create(AMessages: TPromptMessages);
begin
  Assert(Assigned(AMessages), ClassName + ': AMessages cannot be nil');

  inherited Create;
  Messages := AMessages;
end;

destructor TGetPromptResult.Destroy;
begin
  Messages.Free;
  inherited;
end;

{ TMCPPrompt }

constructor TMCPPrompt.Create;
begin
  inherited;
  MethodParams := TObjectList<TMCPPromptParam>.Create(True);
end;

destructor TMCPPrompt.Destroy;
begin
  MethodParams.Free;
  inherited;
end;

function TMCPPrompt.FindMCPParam(const AName: string): TMCPPromptParam;
begin
  Result := nil;
  for var par in MethodParams do
    if SameText(AName, par.ParamName) then
      Exit(par);
end;

function TMCPPrompt.FindRttiParam(const AName: string): TRttiParameter;
begin
  Result := nil;
  for var par in Method.GetParameters do
    if SameText(AName, par.Name) then
      Exit(par);
end;

{ TListPromptsResult }

function TListPromptsResult.AddPrompt(const AName, ADescription: string): TMCPPrompt;
begin
  Result := TMCPPrompt.Create;
  Result.Name := AName;
  Result.Description := ADescription;
  Prompts.Add(Result);
end;

constructor TListPromptsResult.Create;
begin
  inherited;
  Prompts := TMCPPrompts.Create(False);
end;

destructor TListPromptsResult.Destroy;
begin
  Prompts.Free;
  inherited;
end;

procedure TListPromptsResult.AdoptItems;
begin
  Prompts.OwnsObjects := True;
end;

{ TPromptMessageFactory }

function TPromptMessageFactory.Build(const AType: TRttiType; AValue: TJSONValue): TObject;
var
  LContent: TJSONValue;
  LClass: TToolContentClass;
begin
  LContent := nil;
  if AValue is TJSONObject then
    LContent := TJSONObject(AValue).GetValue('content');

  // Neon reads "role" and "content" into what is built here; the generic
  // constructor creates a Content of the right class for it to fill
  LClass := TToolContentFactory.ClassFor(LContent);
  if LClass = TTextContent then
    Result := TPromptMessage<TTextContent>.Create
  else if LClass = TImageContent then
    Result := TPromptMessage<TImageContent>.Create
  else if LClass = TAudioContent then
    Result := TPromptMessage<TAudioContent>.Create
  else if LClass = TResourceLink then
    Result := TPromptMessage<TResourceLink>.Create
  else if LClass = TEmbeddedResourceBlob then
    Result := TPromptMessage<TEmbeddedResourceBlob>.Create
  else if LClass = TEmbeddedResourceText then
    Result := TPromptMessage<TEmbeddedResourceText>.Create
  else
    Result := TPromptMessage<TToolContent>.Create;
end;

{ TPromptArgument }

class function TPromptArgument.New(const AName, ADescription: string): TPromptArgument;
begin
  Result := Default(TPromptArgument);
  Result.Name := AName;
  // An empty one is left out: a NullString would take it as a value, and emit "description": ""
  if not ADescription.IsEmpty then
    Result.Description := ADescription;
end;

{ TPromptMessageBase }

function TPromptMessageBase.GetContent: TToolContent;
begin
  Result := nil;
end;

{ TPromptMessage<T> }

constructor TPromptMessage<T>.Create(const ARole: TRole);
begin
  inherited Create;

  Content := T.Create;
  Role := ARole;
end;

constructor TPromptMessage<T>.Create;
begin
  inherited;
  Content := T.Create;
end;

destructor TPromptMessage<T>.Destroy;
begin
  Content.Free;
  inherited;
end;

function TPromptMessage<T>.GetContent: TToolContent;
begin
  Result := Content;
end;

{ TPromptMessages }

procedure TPromptMessages.AddImage(ARole: TRole; const AMime, ABase64: string);
begin
  var p := TPromptMessage<TImageContent>.Create(ARole);

  p.Content.Data := ABase64;
  p.Content.MimeType := AMime;
  Self.Add(p);
end;

procedure TPromptMessages.AddBlob(ARole: TRole; const AMime, ABase64: string);
begin
  var p := TPromptMessage<TEmbeddedResourceBlob>.Create(ARole);

  p.Content.Resource.MimeType := AMime;
  p.Content.Resource.Blob := ABase64;
  Self.Add(p);
end;

procedure TPromptMessages.AddImage(ARole: TRole; const AMime: string; AImage: TStream);
begin
  var p := TPromptMessage<TImageContent>.Create(ARole);

  p.Content.Data := p.Content.DataFromStream(AImage);
  p.Content.MimeType := AMime;
  Self.Add(p);
end;

procedure TPromptMessages.AddLink(ARole: TRole; const AMime, AUri, ADescription: string);
begin
  var p := TPromptMessage<TResourceLink>.Create(ARole);

  p.Content.Uri := AUri;
  p.Content.MimeType := AMime;
  p.Content.Description := ADescription;
  Self.Add(p);
end;

function TPromptMessages.AddText(ARole: TRole; const AText: string): TTextContent;
begin
  var p := TPromptMessage<TTextContent>.Create(ARole);

  p.Content.Text := AText;
  Self.Add(p);

  Result := p.Content;
end;

procedure TPromptMessages.AddAudio(ARole: TRole; const AMime: string; AAudio: TStream);
begin
  var p := TPromptMessage<TAudioContent>.Create(ARole);

  p.Content.Data := p.Content.DataFromStream(AAudio);
  p.Content.MimeType := AMime;
  Self.Add(p);
end;

procedure TPromptMessages.AddAudio(ARole: TRole; const AMime, ABase64: string);
begin
  var p := TPromptMessage<TAudioContent>.Create(ARole);

  p.Content.Data := ABase64;
  p.Content.MimeType := AMime;
  Self.Add(p);
end;

procedure TPromptMessages.AddBlob(ARole: TRole; const AMime: string; ABlob: TStream);
begin
  var p := TPromptMessage<TEmbeddedResourceBlob>.Create(ARole);

  p.Content.Resource.MimeType := AMime;
  p.Content.Resource.Blob := p.Content.DataFromStream(ABlob);
  Self.Add(p);
end;

{ TPromptMessageBase }

constructor TPromptMessageBase.Create;
begin
  Role := TRole.User;
end;

end.
