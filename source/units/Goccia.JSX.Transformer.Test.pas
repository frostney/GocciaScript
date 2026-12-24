program Goccia.JSX.Transformer.Test;

{$I Goccia.inc}

uses
  SysUtils,

  AllocationCounter,
  TestingPascalLibrary,

  Goccia.Error,
  Goccia.JSX.Transformer;

type
  TJSXTransformerTests = class(TTestSuite)
  private
    procedure TestSourceWithoutJSXIsUnchanged;
    procedure TestScanAllocatesPerTokenNotPerCharacter;
    procedure TestAttributeStringAllocatesPerValueNotPerCharacter;
    procedure TestEscapeDecodedSpecialCharactersInEmittedJS;
    procedure TestKeepRawLineSeparatorsInEmittedJS;
    procedure TestNameUnpairedSurrogateInAttributeError;
    procedure TestDivisionAfterConstructorTypeArguments;
    procedure TestExportedCallNamedAs;
    procedure TestAnonymousGenericGeneratorFunction;
  public
    procedure SetupTests; override;
  end;

const
  REPEATED_ELEMENT = '1, x, "s", 2.5e3, ';
  REPEAT_COUNT = 2000;
  REPEATED_VALUE_PART = 'a=1&b=2&amp x&#;';
  VALUE_REPEAT_COUNT = 500;
  MAX_VALUE_ALLOCATIONS = 50;

{ The body of the first string literal after AMarker in AEmitted, escapes and
  all, up to its closing quote. }
function EmittedStringAfter(const AEmitted, AMarker: string): string;
var
  Start, I: Integer;
begin
  Start := Pos(AMarker, AEmitted);
  if Start = 0 then
    Exit('<' + AMarker + ' not emitted>');
  Start := Start + Length(AMarker);
  I := Start;
  while (I <= Length(AEmitted)) and (AEmitted[I] <> '"') do
    if AEmitted[I] = '\' then
      Inc(I, 2)
    else
      Inc(I);
  Result := Copy(AEmitted, Start, I - Start);
end;

function RepeatedSource: string;
var
  I: Integer;
begin
  Result := 'const x = 0;' + #10 + 'const a = [';
  for I := 1 to REPEAT_COUNT do
    Result := Result + REPEATED_ELEMENT;
  Result := Result + '1];' + #10;
end;

procedure TJSXTransformerTests.SetupTests;
begin
  Test('a source without JSX comes back unchanged and unmapped',
    TestSourceWithoutJSXIsUnchanged);
  Test('scanning a source allocates per token, not per character',
    TestScanAllocatesPerTokenNotPerCharacter);
  Test('an attribute string allocates per value, not per character',
    TestAttributeStringAllocatesPerValueNotPerCharacter);
  Test('emitted JS escapes decoded NUL, line separators, and lone surrogates',
    TestEscapeDecodedSpecialCharactersInEmittedJS);
  Test('emitted JS keeps a line or paragraph separator written in JSX',
    TestKeepRawLineSeparatorsInEmittedJS);
  Test('an attribute error names an unpaired surrogate by its code point',
    TestNameUnpairedSurrogateInAttributeError);
  Test('a / divides after a new expression''s type arguments in TypeScript only',
    TestDivisionAfterConstructorTypeArguments);
  Test('an exported call of a function named as keeps its regular expression',
    TestExportedCallNamedAs);
  Test('an anonymous generic generator function keeps its type parameters in tsx',
    TestAnonymousGenericGeneratorFunction);
end;

procedure TJSXTransformerTests.TestSourceWithoutJSXIsUnchanged;
var
  Source: string;
  TransformResult: TGocciaJSXTransformResult;
begin
  Source := RepeatedSource;
  TransformResult := TGocciaJSXTransformer.Transform(Source, 'input.js');
  Expect<string>(TransformResult.Source).ToBe(Source);
  Expect<Boolean>(TransformResult.SourceMap = nil).ToBe(True);
  Expect<Boolean>(TransformResult.OriginMap = nil).ToBe(True);
end;

procedure TJSXTransformerTests.TestScanAllocatesPerTokenNotPerCharacter;
var
  Source: string;
  TransformResult: TGocciaJSXTransformResult;
  Allocations: Int64;
begin
  // Char is WideChar, and `AChar in ['0'..'9']` converts each character to
  // an AnsiChar through the widestring manager, allocating a string per test:
  // the scan made several allocations per input character. Reading an
  // identifier still allocates its name: one per repeated element here.
  Source := RepeatedSource;
  StartCountingAllocations;
  TransformResult := TGocciaJSXTransformer.Transform(Source, 'input.js');
  Allocations := StopCountingAllocations;
  Expect<Integer>(Length(TransformResult.Source)).ToBe(Length(Source));
  if Allocations > 2 * REPEAT_COUNT then
    Fail(Format('%d allocations for %d characters; expected at most %d',
      [Allocations, Length(Source), 2 * REPEAT_COUNT]));
end;

// Ampersands that start no reference, as in a URL's query, read on without
// a string or a copy per character.
procedure TJSXTransformerTests.TestAttributeStringAllocatesPerValueNotPerCharacter;
var
  Value, Source: string;
  TransformResult: TGocciaJSXTransformResult;
  Allocations: Int64;
  I: Integer;
begin
  Value := '';
  for I := 1 to VALUE_REPEAT_COUNT do
    Value := Value + REPEATED_VALUE_PART;
  Source := 'const el = <a t="' + Value + '" />;';
  StartCountingAllocations;
  TransformResult := TGocciaJSXTransformer.Transform(Source, 'input.jsx');
  Allocations := StopCountingAllocations;
  try
    Expect<string>(EmittedStringAfter(TransformResult.Source, 't: "'))
      .ToBe(Value);
    if Allocations > MAX_VALUE_ALLOCATIONS then
      Fail(Format('%d allocations for a value of %d characters; expected at most %d',
        [Allocations, Length(Value), MAX_VALUE_ALLOCATIONS]));
  finally
    TransformResult.SourceMap.Free;
    TransformResult.OriginMap.Free;
  end;
end;

procedure TJSXTransformerTests.TestEscapeDecodedSpecialCharactersInEmittedJS;
var
  Source: string;
  TransformResult: TGocciaJSXTransformResult;
begin
  Source := 'const el = <a v="&#0;5&#10;&#13;&#9;&#x2028;&#x2029;&#xD800;|' +
    '&#xDC00;&quot;&#92;&#x1F600;">&#x2028;&#0;7</a>;';
  TransformResult := TGocciaJSXTransformer.Transform(Source, 'input.jsx');
  try
    Expect<string>(EmittedStringAfter(TransformResult.Source, 'v: "')).ToBe(
      '\u00005\n\r\t\u2028\u2029\uD800|\uDC00\"\\' + #$D83D + #$DE00);
    Expect<string>(EmittedStringAfter(TransformResult.Source, '}, "')).ToBe(
      '\u2028\u00007');
  finally
    TransformResult.SourceMap.Free;
    TransformResult.OriginMap.Free;
  end;
end;

{ A U+2028 or U+2029 written in JSX ends a line, as it does anywhere in a
  source file, so the emitted string keeps it raw and the lines after it keep
  their numbers. }
procedure TJSXTransformerTests.TestKeepRawLineSeparatorsInEmittedJS;
var
  Source: string;
  TransformResult: TGocciaJSXTransformResult;
begin
  Source := 'const el = <a v="x' + #$2028 + 'y">p' + #$2029 + 'q</a>;';
  TransformResult := TGocciaJSXTransformer.Transform(Source, 'input.jsx');
  try
    Expect<string>(EmittedStringAfter(TransformResult.Source, 'v: "'))
      .ToBe('x' + #$2028 + 'y');
    Expect<string>(EmittedStringAfter(TransformResult.Source, '}, "'))
      .ToBe('p' + #$2029 + 'q');
  finally
    TransformResult.SourceMap.Free;
    TransformResult.OriginMap.Free;
  end;
end;

procedure TJSXTransformerTests.TestNameUnpairedSurrogateInAttributeError;
var
  Message: string;
begin
  // Only an embedder can hand the transformer an unpaired surrogate: the CLI
  // refuses a file that is not valid UTF-8.
  Message := '';
  try
    TGocciaJSXTransformer.Transform(
      'const el = <svg fill="a" ' + #$D83D + 'nter="b" />;', 'input.jsx');
  except
    on E: TGocciaSyntaxError do
      Message := E.Message;
  end;
  Expect<string>(Message).ToBe('JSX: Unsupported attribute syntax at "\xd83d"');
end;

{ In a TypeScript file `<b>` below is an element, since the `/` before it
  divides. In a JavaScript file `new ns.Box < a.b > /2, <b>x</` compares with a
  regular expression, which is copied as it is. }
procedure TJSXTransformerTests.TestDivisionAfterConstructorTypeArguments;
const
  SOURCE = 'const e = [new ns.Box<a.b, C<d>>/2, <b>x</b>];';
  JS_SOURCE = 'const e = [new ns.Box < a.b > /2, <b>x</g];';
var
  TransformResult: TGocciaJSXTransformResult;
begin
  TransformResult := TGocciaJSXTransformer.Transform(SOURCE, 'input.tsx');
  try
    Expect<string>(TransformResult.Source).ToBe(
      'const e = [new ns.Box<a.b, C<d>>/2, createElement("b", null, "x")];');
  finally
    TransformResult.SourceMap.Free;
    TransformResult.OriginMap.Free;
  end;
  TransformResult := TGocciaJSXTransformer.Transform(JS_SOURCE, 'input.jsx');
  Expect<string>(TransformResult.Source).ToBe(JS_SOURCE);
end;

procedure TJSXTransformerTests.TestExportedCallNamedAs;
const
  SOURCE = 'export default as(x).y < z > /<b>/.exec(s);';
begin
  Expect<string>(TGocciaJSXTransformer.Transform(SOURCE, 'input.jsx').Source)
    .ToBe(SOURCE);
end;

procedure TJSXTransformerTests.TestAnonymousGenericGeneratorFunction;
const
  SOURCE = 'const g = function* <T>(x: T) { yield x; };';
  ASYNC_SOURCE = 'const g = async function* <T>(x: T) { yield x; };';
begin
  Expect<string>(TGocciaJSXTransformer.Transform(SOURCE, 'input.tsx').Source)
    .ToBe(SOURCE);
  Expect<string>(TGocciaJSXTransformer.Transform(ASYNC_SOURCE, 'input.tsx').Source)
    .ToBe(ASYNC_SOURCE);
end;

begin
  TestRunnerProgram.AddSuite(TJSXTransformerTests.Create('JSX transformer'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
