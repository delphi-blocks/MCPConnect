{******************************************************************************}
{                                                                              }
{  Delphi MCP Connect Library                                                  }
{                                                                              }
{  Copyright (c) Paolo Rossi <dev@paolorossi.net>                              }
{  All rights reserved.                                                        }
{                                                                              }
{  https://github.com/delphi-blocks/MCPConnect                                 }
{                                                                              }
{******************************************************************************}

/// <summary>
///   TMCPUriTemplate against the examples of RFC 6570 (sections 1.2 and 3.2) that have string values,
///   and what it does with templates that are not valid. Then the way back, from a URI to the values.
/// </summary>
/// <remarks>
///   It is used through the unit of the client, which only gives another name to the class of
///   MCPConnect.MCP.UriTemplate.
/// </remarks>
unit MCPConnect.Tests.Client.UriTemplate;

interface

uses
  System.SysUtils, System.Generics.Collections,

  DUnitX.TestFramework;

type
  [TestFixture]
  TMCPUriTemplateTest = class
  private
    FValues: TDictionary<string, string>;

    /// <summary>
    ///   What Match finds in AUri, as "name=value" in the order of the template, or "no".
    /// </summary>
    function Matched(const ATemplate, AUri: string): string;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    [TestCase('Simple', '{var}|value', '|')]
    [TestCase('Encoded', '{hello}|Hello%20World%21', '|')]
    [TestCase('Percent', '{half}|50%25', '|')]
    [TestCase('Simple empty', 'O{empty}X|OX', '|')]
    [TestCase('Simple undefined', 'O{undef}X|OX', '|')]
    [TestCase('Simple list', '{x,y}|1024,768', '|')]
    [TestCase('Simple list encoded', '{x,hello,y}|1024,Hello%20World%21,768', '|')]
    [TestCase('Simple with empty', '?{x,empty}|?1024,', '|')]
    [TestCase('Simple with undefined', '?{x,undef}|?1024', '|')]
    [TestCase('Undefined first', '?{undef,y}|?768', '|')]
    [TestCase('Prefix', '{var:3}|val', '|')]
    [TestCase('Prefix longer than the value', '{var:30}|value', '|')]
    [TestCase('Reserved', '{+path}/here|/foo/bar/here', '|')]
    [TestCase('Reserved space', '{+hello}|Hello%20World!', '|')]
    [TestCase('Reserved percent', '{+half}|50%25', '|')]
    [TestCase('Reserved already encoded', '{+done}|a%20b', '|')]
    [TestCase('Simple already encoded', '{done}|a%2520b', '|')]
    [TestCase('Reserved base', '{+base}index|http://example.com/home/index', '|')]
    [TestCase('Reserved empty', 'O{+empty}X|OX', '|')]
    [TestCase('Reserved list', '{+x,hello,y}|1024,Hello%20World!,768', '|')]
    [TestCase('Reserved prefix', '{+path:6}/here|/foo/b/here', '|')]
    [TestCase('Fragment', 'X{#hello}|X#Hello%20World!', '|')]
    [TestCase('Fragment empty', 'foo{#empty}|foo#', '|')]
    [TestCase('Fragment undefined', 'foo{#undef}|foo', '|')]
    [TestCase('Fragment list', '{#path,x}/here|#/foo/bar,1024/here', '|')]
    [TestCase('Label', 'X{.var}|X.value', '|')]
    [TestCase('Label empty', 'X{.empty}|X.', '|')]
    [TestCase('Label undefined', 'X{.undef}|X', '|')]
    [TestCase('Label list', 'X{.x,y}|X.1024.768', '|')]
    [TestCase('Path', '{/var,x}/here|/value/1024/here', '|')]
    [TestCase('Path empty', '{/var,empty}|/value/', '|')]
    [TestCase('Path undefined', '{/var,undef}|/value', '|')]
    [TestCase('Path prefix', '{/var:1,var}|/v/value', '|')]
    [TestCase('Parameter', '{;x,y}|;x=1024;y=768', '|')]
    [TestCase('Parameter empty', '{;x,y,empty}|;x=1024;y=768;empty', '|')]
    [TestCase('Parameter undefined', '{;v,empty,who}|;v=6;empty;who=fred', '|')]
    [TestCase('Query', '{?x,y}|?x=1024&y=768', '|')]
    [TestCase('Query empty', '{?x,y,empty}|?x=1024&y=768&empty=', '|')]
    [TestCase('Query only empty', '{?empty}|?empty=', '|')]
    [TestCase('Query undefined', '{?x,y,undef}|?x=1024&y=768', '|')]
    [TestCase('Query prefix', '{?var:3}|?var=val', '|')]
    [TestCase('Continuation', '?fixed=yes{&x}|?fixed=yes&x=1024', '|')]
    [TestCase('Continuation empty', '{&x,y,empty}|&x=1024&y=768&empty=', '|')]
    [TestCase('Explode has nothing to explode', '{var*}{?x*}|value?x=1024', '|')]
    [TestCase('Dash in the name', '{user-id}|42', '|')]
    [TestCase('Names are case sensitive', '{VAR}{var}|value', '|')]
    procedure TestExpand(const ATemplate, AExpected: string);

    [Test]
    [TestCase('Empty', 'a{}b')]
    [TestCase('Only an operator', 'a{?}b')]
    [TestCase('Reserved operator', 'a{=var}b')]
    [TestCase('Prefix of nothing', 'a{var:0}b')]
    [TestCase('Prefix not a number', 'a{var:x}b')]
    [TestCase('Nested', 'a{b{var}c')]
    [TestCase('Not closed', 'a{var')]
    [TestCase('Not opened', 'avar}b')]
    procedure TestInvalidStaysAsItIs(const ATemplate: string);

    [Test]
    procedure TestInvalidDoesNotStopTheOthers;
    [Test]
    procedure TestNonASCII;
    [Test]
    procedure TestPrefixCountsCharacters;
    [Test]
    procedure TestNoValues;
    [Test]
    procedure TestNames;
    [Test]
    procedure TestNamesOfAPlainUri;

    [Test]
    [TestCase('One value', 'res://items/{id}|res://items/42|id=42', '|')]
    [TestCase('More values', '{tenant}/users/{id}/x|acme/users/7/x|tenant=acme id=7', '|')]
    [TestCase('In one part', 'res://{a}-{b}|res://1-2|a=1 b=2', '|')]
    [TestCase('Encoded', 'res://{id}|res://a%2Fb%20c+d|id=a/b c d', '|')]
    [TestCase('Ends with a slash', 'res://{id}|res://a/|no', '|')]
    [TestCase('Text in another case', 'res://Items/{id}|RES://items/A|id=A', '|')]
    [TestCase('Text with symbols', 'res://a.b(c)*/{id}|res://a.b(c)*/1|id=1', '|')]
    [TestCase('A point is a point', 'res://a.b/{id}|res://aXb/1|no', '|')]
    [TestCase('Name not of a regular expression', 'res://{user-id}|res://42|user-id=42', '|')]
    [TestCase('No variables', 'res://plain|res://plain|', '|')]
    [TestCase('Nothing at all', '||', '|')]
    [TestCase('Too short', 'res://{a}/{b}|res://1|no', '|')]
    [TestCase('Too long', 'res://{a}|res://1/2|no', '|')]
    [TestCase('Longer than the text', 'res://a|res://ab|no', '|')]
    [TestCase('Empty value', 'res://{a}/{b}|res:///2|no', '|')]
    [TestCase('Empty uri', 'res://{a}||no', '|')]
    [TestCase('Not valid stays text', 'res://{=x}/{a}|res://{=x}/1|a=1', '|')]
    procedure TestMatch(const ATemplate, AUri, AExpected: string);

    [Test]
    [TestCase('There', 'note://{f}/{id}{?lang}|note://a/7?lang=it|f=a id=7 lang=it', '|')]
    [TestCase('Missing', 'note://{f}/{id}{?lang}|note://a/7|f=a id=7', '|')]
    [TestCase('Empty', 'note://{f}/{id}{?lang}|note://a/7?lang=|f=a id=7 lang=', '|')]
    [TestCase('With no equal sign', 'note://{f}/{id}{?lang}|note://a/7?lang|f=a id=7 lang=', '|')]
    [TestCase('In any order', 's://d{?a,b,c}|s://d?c=3&a=1|a=1 c=3', '|')]
    [TestCase('One name starts another', 's://d{?a,ab}|s://d?ab=2|ab=2', '|')]
    [TestCase('In two expressions', 's://d{?a}{&b}|s://d?a=1&b=2|a=1 b=2', '|')]
    [TestCase('After some text', 's://d?v=1{&a}|s://d?v=1&a=2|a=2', '|')]
    [TestCase('Encoded', 's://d{?q}|s://d?q=a%26b+c|q=a&b c', '|')]
    [TestCase('Not encoded', 's://d{?q}|s://d?q=a/b=c?|q=a/b=c?', '|')]
    [TestCase('Not of the template', 'note://{id}{?lang}|note://7?other=1|no', '|')]
    [TestCase('One more', 'note://{id}{?lang}|note://7?lang=it&other=1|no', '|')]
    [TestCase('Name in another case', 'note://{id}{?lang}|note://7?LANG=it|no', '|')]
    [TestCase('Not declared', 'res://{id}|res://7?a=1|id=7?a=1', '|')]
    [TestCase('Semicolons', 'd://{p}{;v,w}/x|d://a;w=2/x|p=a w=2', '|')]
    procedure TestMatchParameters(const ATemplate, AUri, AExpected: string);

    [Test]
    [TestCase('Slashes', 'file:///{+path}|file:///a/b%20c/d.txt|path=a/b c/d.txt', '|')]
    [TestCase('Plus', 'file:///{+path}|file:///c++|path=c++', '|')]
    [TestCase('Before some text', 'file:///{+path}/raw|file:///a/b/raw|path=a/b', '|')]
    [TestCase('Before the parameters', 'file:///{+path}{?v}|file:///a/b?v=1|path=a/b v=1', '|')]
    [TestCase('Path', 'repo://{owner}{/a,b}|repo://me/1/2|owner=me a=1 b=2', '|')]
    [TestCase('Path missing', 'repo://{owner}{/a,b}|repo://me/1|no', '|')]
    [TestCase('Label', 'f://{name}{.ext}|f://my.file.txt|name=my.file ext=txt', '|')]
    [TestCase('Fragment', 'd://{page}{#part}|d://p#top/1|page=p part=top/1', '|')]
    [TestCase('List', 'p://{x,y}|p://1,2|x=1 y=2', '|')]
    [TestCase('The last one counts', 'git://{sha:2}/{sha}|git://ab/abcdef|sha=abcdef', '|')]
    procedure TestMatchOperators(const ATemplate, AUri, AExpected: string);

    /// <summary>
    ///   The URI of a client is not always valid: it must not raise.
    /// </summary>
    [Test]
    [TestCase('Percent', 'res://{id}|res://50%|id=50%', '|')]
    [TestCase('Not a code', 'res://{id}{?q}|res://a?q=%zz|id=a q=%zz', '|')]
    [TestCase('Not UTF-8', 'res://{id}|res://%FF|id=%FF', '|')]
    procedure TestMatchNotDecoded(const ATemplate, AUri, AExpected: string);

    [Test]
    [TestCase('Simple', '{var}/{hello}/{half}', '|')]
    [TestCase('List', '{x,hello,y}', '|')]
    [TestCase('Reserved', '{+path}/here/{+hello}', '|')]
    [TestCase('Reserved base', '{+base}index', '|')]
    [TestCase('Fragment', 'X{#path,x}/here', '|')]
    [TestCase('Label', 'X{.x,y}', '|')]
    [TestCase('Path', '{/var,x}/here', '|')]
    [TestCase('Parameters', '{;x,y,empty}', '|')]
    [TestCase('Query', '{var}{?x,hello,empty,half}', '|')]
    [TestCase('Continuation', '?fixed=yes{&x,path}', '|')]
    [TestCase('Explode', '{var*}{?x*}', '|')]
    procedure TestMatchIsTheOppositeOfExpand(const ATemplate: string);

    [Test]
    procedure TestMatchNonASCII;
    [Test]
    procedure TestMatchReplacesTheValues;
    [Test]
    procedure TestMatchOnlyAsks;
  end;

implementation

uses
  MCPConnect.Client.UriTemplate;

procedure TMCPUriTemplateTest.Setup;
begin
  FValues := TDictionary<string, string>.Create;
  // The variables of the RFC, section 3.2; "undef" is the one that is not there
  FValues.Add('var', 'value');
  FValues.Add('hello', 'Hello World!');
  FValues.Add('half', '50%');
  FValues.Add('who', 'fred');
  FValues.Add('base', 'http://example.com/home/');
  FValues.Add('path', '/foo/bar');
  FValues.Add('v', '6');
  FValues.Add('x', '1024');
  FValues.Add('y', '768');
  FValues.Add('empty', '');
  // Not of the RFC
  FValues.Add('done', 'a%20b');
  FValues.Add('user-id', '42');
end;

procedure TMCPUriTemplateTest.TearDown;
begin
  FValues.Free;
end;

procedure TMCPUriTemplateTest.TestExpand(const ATemplate, AExpected: string);
begin
  Assert.AreEqual(AExpected, TMCPUriTemplate.Expand(ATemplate, FValues), False);
end;

procedure TMCPUriTemplateTest.TestInvalidStaysAsItIs(const ATemplate: string);
begin
  Assert.AreEqual(ATemplate, TMCPUriTemplate.Expand(ATemplate, FValues), False);
  Assert.AreEqual<Integer>(0, Length(TMCPUriTemplate.Names(ATemplate)));
end;

procedure TMCPUriTemplateTest.TestInvalidDoesNotStopTheOthers;
begin
  Assert.AreEqual('1024/{!y}/768', TMCPUriTemplate.Expand('{x}/{!y}/{y}', FValues));
end;

procedure TMCPUriTemplateTest.TestNonASCII;
begin
  // The value is encoded as UTF-8; the text of the template is left as the server wrote it
  FValues.Add('city', 'citt' + #$00E0);
  Assert.AreEqual('docs://' + #$00E0 + '/citt%C3%A0', TMCPUriTemplate.Expand('docs://' + #$00E0 + '/{city}', FValues));
end;

procedure TMCPUriTemplateTest.TestPrefixCountsCharacters;
begin
  // U+1F600 is two UTF-16 units
  FValues.Add('smile', #$D83D#$DE00 + 'ab');
  Assert.AreEqual('%F0%9F%98%80', TMCPUriTemplate.Expand('{smile:1}', FValues));
  Assert.AreEqual('%F0%9F%98%80a', TMCPUriTemplate.Expand('{smile:2}', FValues));
end;

procedure TMCPUriTemplateTest.TestNoValues;
begin
  Assert.AreEqual('a/b', TMCPUriTemplate.Expand('a/{x}b{?y}', nil));
end;

procedure TMCPUriTemplateTest.TestNames;
begin
  Assert.AreEqual('org,repo,path,q,Q',
    string.Join(',', TMCPUriTemplate.Names('git://{org}/{repo}{/path*}{?q:3,org,Q}{=bad}')));
end;

procedure TMCPUriTemplateTest.TestNamesOfAPlainUri;
begin
  Assert.AreEqual<Integer>(0, Length(TMCPUriTemplate.Names('file:///readme.md')));
end;

function TMCPUriTemplateTest.Matched(const ATemplate, AUri: string): string;
var
  LValues: TDictionary<string, string>;
  LName, LValue: string;
begin
  LValues := TDictionary<string, string>.Create;
  try
    if not TMCPUriTemplate.Match(ATemplate, AUri, LValues) then
      Exit('no');

    Result := '';
    for LName in TMCPUriTemplate.Names(ATemplate) do
      if LValues.TryGetValue(LName, LValue) then
        Result := Result + ' ' + LName + '=' + LValue;
    Result := Result.TrimLeft;
  finally
    LValues.Free;
  end;
end;

procedure TMCPUriTemplateTest.TestMatch(const ATemplate, AUri, AExpected: string);
begin
  Assert.AreEqual(AExpected, Matched(ATemplate, AUri), False);
end;

procedure TMCPUriTemplateTest.TestMatchParameters(const ATemplate, AUri, AExpected: string);
begin
  Assert.AreEqual(AExpected, Matched(ATemplate, AUri), False);
end;

procedure TMCPUriTemplateTest.TestMatchOperators(const ATemplate, AUri, AExpected: string);
begin
  Assert.AreEqual(AExpected, Matched(ATemplate, AUri), False);
end;

procedure TMCPUriTemplateTest.TestMatchNotDecoded(const ATemplate, AUri, AExpected: string);
begin
  Assert.AreEqual(AExpected, Matched(ATemplate, AUri), False);
end;

procedure TMCPUriTemplateTest.TestMatchIsTheOppositeOfExpand(const ATemplate: string);
var
  LFound: TDictionary<string, string>;
  LUri, LName: string;
  LNames: TArray<string>;
begin
  LUri := TMCPUriTemplate.Expand(ATemplate, FValues);
  LNames := TMCPUriTemplate.Names(ATemplate);
  LFound := TDictionary<string, string>.Create;
  try
    Assert.IsTrue(TMCPUriTemplate.Match(ATemplate, LUri, LFound), LUri);
    Assert.AreEqual<Integer>(Length(LNames), LFound.Count);
    for LName in LNames do
      Assert.AreEqual(FValues[LName], LFound[LName], False);
  finally
    LFound.Free;
  end;
end;

procedure TMCPUriTemplateTest.TestMatchNonASCII;
begin
  Assert.AreEqual('city=citt' + #$00E0, Matched('docs://' + #$00E0 + '/{city}', 'docs://' + #$00E0 + '/citt%C3%A0'));
end;

procedure TMCPUriTemplateTest.TestMatchReplacesTheValues;
begin
  Assert.IsTrue(TMCPUriTemplate.Match('res://{id}{?lang}', 'res://7', FValues));
  Assert.AreEqual<Integer>(1, FValues.Count);
  Assert.AreEqual('7', FValues['id']);

  Assert.IsFalse(TMCPUriTemplate.Match('res://{id}', 'other://7', FValues));
  Assert.AreEqual<Integer>(0, FValues.Count);
end;

procedure TMCPUriTemplateTest.TestMatchOnlyAsks;
begin
  Assert.IsTrue(TMCPUriTemplate.Match('res://{id}{?lang}', 'res://7?lang=it', nil));
  Assert.IsFalse(TMCPUriTemplate.Match('res://{id}{?lang}', 'res://7?other=it', nil));
end;

initialization
  TDUnitX.RegisterTestFixture(TMCPUriTemplateTest);

end.
