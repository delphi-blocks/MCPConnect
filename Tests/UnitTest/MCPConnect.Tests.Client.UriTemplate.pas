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
///   and what it does with templates that are not valid.
/// </summary>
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

initialization
  TDUnitX.RegisterTestFixture(TMCPUriTemplateTest);

end.
