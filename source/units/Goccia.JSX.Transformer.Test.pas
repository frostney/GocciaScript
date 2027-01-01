program Goccia.JSX.Transformer.Test;

{$I Goccia.inc}

uses
  SysUtils,

  TestingPascalLibrary,

  Goccia.AllocationCounter,
  Goccia.Error,
  Goccia.JSX.Transformer,
  Goccia.SourceMap.Consumer;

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
    procedure TestSerializedSourceMapTranslatesAfterAnElement;
    procedure TestContainerTextCannotLeaveItsPlace;
    procedure TestContainerErrorStandsWhereTheTextGoesWrong;
    procedure TestCommaExpressionStaysOneValue;
    procedure TestContainerReadAsEveryKindOfFunction;
    procedure TestContainerTakesWhatTheProgramMayHold;
    procedure TestPragmaThatIsNotANameIsIgnored;
    procedure TestTypeParametersOnTheLineAfterAName;
    procedure TestTypeParametersOnTheLineAfterFunction;
    procedure TestTypesHoldNoElement;
    procedure TestElementsAfterOtherColonsStayElements;
    procedure TestElementAfterAStatementsEndStaysAnElement;
    procedure TestTagNames;
    procedure TestTagNameErrors;
    procedure TestSourceCutOffAnywhere;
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
  Test('a serialized source map gives the line of the code after an element',
    TestSerializedSourceMapTranslatesAfterAnElement);
  Test('the text of an expression container cannot leave its place',
    TestContainerTextCannotLeaveItsPlace);
  Test('a container error stands where its text goes wrong',
    TestContainerErrorStandsWhereTheTextGoesWrong);
  Test('a comma expression in a container stays one value',
    TestCommaExpressionStaysOneValue);
  Test('a container is read as every kind of function it may stand in',
    TestContainerReadAsEveryKindOfFunction);
  Test('a container takes what the program around it may hold',
    TestContainerTakesWhatTheProgramMayHold);
  Test('a factory pragma that is not a name or dotted names is ignored',
    TestPragmaThatIsNotANameIsIgnored);
  Test('type parameters on the line after a declaration''s or method''s name',
    TestTypeParametersOnTheLineAfterAName);
  Test('type parameters on the line after function or a function''s name',
    TestTypeParametersOnTheLineAfterFunction);
  Test('a type holds no element', TestTypesHoldNoElement);
  Test('an element after a colon that is no annotation''s stays an element',
    TestElementsAfterOtherColonsStayElements);
  Test('an element after a statement''s end stays an element',
    TestElementAfterAStatementsEndStaysAnElement);
  Test('a tag name is created as TypeScript creates it', TestTagNames);
  Test('a tag name the grammar refuses is a syntax error', TestTagNameErrors);
  Test('a source cut off anywhere is not read past its end',
    TestSourceCutOffAnywhere);
end;

{ The message of the syntax error that transforming ASource raises, with
  automatic semicolon insertion on when AAutomaticSemicolonInsertion, and its
  line and column; an empty message when it raises none. }
function TransformErrorUnder(const ASource: string;
  const AAutomaticSemicolonInsertion: Boolean;
  out ALine, AColumn: Integer): string;
var
  TransformResult: TGocciaJSXTransformResult;
begin
  Result := '';
  ALine := 0;
  AColumn := 0;
  try
    TransformResult := TGocciaJSXTransformer.Transform(ASource, 'input.jsx',
      DEFAULT_JSX_FACTORY_NAME, DEFAULT_JSX_FRAGMENT_NAME, False, False,
      AAutomaticSemicolonInsertion);
    TransformResult.SourceMap.Free;
    TransformResult.OriginMap.Free;
  except
    on E: TGocciaSyntaxError do
    begin
      Result := E.Message;
      ALine := E.Line;
      AColumn := E.Column;
    end;
  end;
end;

function TransformError(const ASource: string; out ALine, AColumn: Integer): string;
begin
  Result := TransformErrorUnder(ASource, False, ALine, AColumn);
end;

function TransformedSource(const ASource, AFileName: string): string;
var
  TransformResult: TGocciaJSXTransformResult;
begin
  TransformResult := TGocciaJSXTransformer.Transform(ASource, AFileName);
  Result := TransformResult.Source;
  TransformResult.SourceMap.Free;
  TransformResult.OriginMap.Free;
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

procedure TJSXTransformerTests.
  TestSerializedSourceMapTranslatesAfterAnElement;
var
  Source, Generated, JSON, SourceFile: string;
  TransformResult: TGocciaJSXTransformResult;
  Consumer: TGocciaSourceMapConsumer;
  GenLine, GenCol, OrigLine, OrigCol: Integer;

  procedure LocateGenerated(const ANeedle: string;
    out ALine, AColumn: Integer);
  var
    NeedlePos, Index: Integer;
  begin
    NeedlePos := Pos(ANeedle, Generated);
    Expect<Boolean>(NeedlePos > 0).ToBe(True);
    ALine := 1;
    AColumn := 1;
    for Index := 1 to NeedlePos - 1 do
      if Generated[Index] = #10 then
      begin
        Inc(ALine);
        AColumn := 1;
      end
      else
        Inc(AColumn);
  end;

begin
  Source :=
    'const c = <a>' + #10 +
    '  hello' + #10 +
    '</a>; const d = afterMulti;' + #10;
  TransformResult := TGocciaJSXTransformer.Transform(Source, 'input.jsx');
  try
    Generated := TransformResult.Source;
    Expect<Boolean>(Assigned(TransformResult.SourceMap)).ToBe(True);

    // Serialized Source Map v3 stays valid and decodes cleanly.
    TransformResult.SourceMap.SetSourcePath(0, 'input.jsx');
    JSON := TransformResult.SourceMap.ToJSON;
    Consumer := TGocciaSourceMapConsumer.CreateFromJSON(JSON);
    try
      LocateGenerated('afterMulti', GenLine, GenCol);
      Expect<Boolean>(Consumer.Translate(GenLine, GenCol - 1, SourceFile,
        OrigLine, OrigCol)).ToBe(True);
      Expect<string>(SourceFile).ToBe('input.jsx');
      Expect<Integer>(OrigLine).ToBe(2); // 0-based line 3
      // the start of its segment: the `;` after the closing tag
      Expect<Integer>(OrigCol).ToBe(4);
    finally
      Consumer.Free;
    end;
  finally
    TransformResult.SourceMap.Free;
    TransformResult.OriginMap.Free;
  end;
end;

{ Text that closes the generated call early and opens a new one would run code
  outside the element, so each place the pass copies program text into the
  call refuses it. }
procedure TJSXTransformerTests.TestContainerTextCannotLeaveItsPlace;
const
  CASES: array[0..5, 0..1] of string = (
    ('const e = <p>{1), (globalThis.hit = 1), (2}</p>;',
     'JSX: Expected "}" to end the expression container, found ")"'),
    ('const e = <p a={1, b: (globalThis.hit = 1)} />;',
     'JSX: Expected "}" to end the value of attribute a, found ":"'),
    ('const e = <p {...x), (globalThis.hit = 1), (y} />;',
     'JSX: Expected "}" to end the spread attribute, found ")"'),
    ('const e = <p>{...x), (globalThis.hit = 1), (y}</p>;',
     'JSX: Expected "}" to end the spread child, found ")"'),
    ('const e = <>{a), (globalThis.hit = 1), (b}</>;',
     'JSX: Expected "}" to end the expression container, found ")"'),
    ('const e = <p a={} />;',
     'JSX: Expected an expression in the value of attribute a')
  );
var
  I, Line, Column: Integer;
begin
  for I := Low(CASES) to High(CASES) do
    Expect<string>(TransformError(CASES[I, 0], Line, Column)).ToBe(CASES[I, 1]);
end;

{ The error stands at the first token that does not belong to the one
  expression, at its place in the original file, also after elements nested
  in the container and across lines. }
procedure TJSXTransformerTests.TestContainerErrorStandsWhereTheTextGoesWrong;
var
  Line, Column: Integer;
begin
  Expect<string>(TransformError(
    'const e = [<i>{a}</i>, <b q={c} />, <u>{d, e), (f}</u>];',
    Line, Column)).ToBe(
    'JSX: Expected "}" to end the expression container, found ")"');
  Expect<Integer>(Line).ToBe(1);
  Expect<Integer>(Column).ToBe(45);

  Expect<string>(TransformError(
    'const e = (' + #10 +
    '  <p>' + #10 +
    '    <u>{<b>' + #10 +
    '      {c}' + #10 +
    '    </b>), (f}</u>' + #10 +
    '  </p>' + #10 +
    ');', Line, Column)).ToBe(
    'JSX: Expected "}" to end the expression container, found ")"');
  Expect<Integer>(Line).ToBe(5);
  Expect<Integer>(Column).ToBe(9);

  Expect<string>(TransformError(
    'const e = <p q={<i>{a}</i>} r={' + #10 +
    '  <b>{c}</b>' + #10 +
    '  , f), (a' + #10 +
    '} />;', Line, Column)).ToBe(
    'JSX: Expected "}" to end the value of attribute r, found ")"');
  Expect<Integer>(Line).ToBe(3);
  Expect<Integer>(Column).ToBe(6);

  Expect<string>(TransformError(
    'const e = <p>{<i />}{<b />}<u {...x), (a} /></p>;',
    Line, Column)).ToBe(
    'JSX: Expected "}" to end the spread attribute, found ")"');
  Expect<Integer>(Line).ToBe(1);
  Expect<Integer>(Column).ToBe(36);

  Expect<string>(TransformError(
    'const e = <p>{<i>' + #10 + '</i> ? a}</p>;', Line, Column)).ToBe(
    'JSX: Expected ":" in conditional expression in the expression container');
  Expect<Integer>(Line).ToBe(2);
  Expect<Integer>(Column).ToBe(9);

  Expect<string>(TransformError(
    'const e = <p>{a // ), (' + #10 + '  ]}</p>;', Line, Column)).ToBe(
    'JSX: Expected "}" to end the expression container, found "]"');
  Expect<Integer>(Line).ToBe(2);
  Expect<Integer>(Column).ToBe(3);
end;

{ A comma expression is one value, as TypeScript reads it, so the call takes
  it in parentheses instead of as two arguments or two properties. The `(`
  takes the place of the space before it, so the columns after it stay. }
procedure TJSXTransformerTests.TestCommaExpressionStaysOneValue;
begin
  Expect<string>(TransformedSource('const e = <p q={a, b}>{c, d}</p>;',
    'input.jsx')).ToBe(
    'const e = createElement("p", { q:(a, b) },(c, d));');
  Expect<string>(TransformedSource('const e = <p {...a, b}>{...c, d}</p>;',
    'input.jsx')).ToBe(
    'const e = createElement("p", Object.assign({}, (a, b)),...(c, d));');
end;

(* `await` and `yield` are names outside the functions that make them
  operators, and a `/` after a name divides: text that escapes in one kind of
  function is refused, whichever kind it stands in, and so is a `/` after
  either word, whose tokens differ by kind. A text that only one kind reads
  is left to the program's parse. An HTML-like comment, which
  `--compat-annex-b` reads past the `}`, is refused. *)
procedure TJSXTransformerTests.TestContainerReadAsEveryKindOfFunction;
const
  ESCAPE = 'JSX: Expected "}" to end the expression container, found ")"';
  DIVERGE = 'JSX: The text in the expression container reads as other ' +
    'tokens where "await" or "yield" is a name than where it is an ' +
    'operator; put parentheses around what each applies to';
  COMMENT = 'JSX: Expected no "<!--" and no "-->" at the start of a line in ' +
    'the expression container, which --compat-annex-b reads as a comment ' +
    'to the end of its line';
var
  Line, Column: Integer;
begin
  Expect<string>(TransformError('const await = 4;' + #10 +
    'const e = <p>{await /a), (globalThis.hit = 1), (b/g}</p>;',
    Line, Column)).ToBe(ESCAPE);
  Expect<Integer>(Line).ToBe(2);
  Expect<Integer>(Column).ToBe(23);
  Expect<string>(TransformError(
    'const e = <p>{yield /a), (globalThis.hit = 1), (b/g}</p>;',
    Line, Column)).ToBe(ESCAPE);
  Expect<string>(TransformError(
    'const e = <p>{<b />, await /a), (globalThis.hit = 1), (b/g}</p>;',
    Line, Column)).ToBe(ESCAPE);
  Expect<string>(TransformError('const e = <p>{await /a/.test(s)}</p>;', Line,
    Column)).ToBe(DIVERGE);
  Expect<Integer>(Line).ToBe(1);
  Expect<Integer>(Column).ToBe(21);
  // Where one reading stops at a regular expression it cannot end, another
  // that divides may still hold the text whole.
  Expect<string>(TransformError('const e = <p>{await ++ / 1}</p>;', Line,
    Column)).ToBe(DIVERGE);
  Expect<string>(TransformError('const e = <p>{await is / 1}</p>;', Line,
    Column)).ToBe(DIVERGE);
  // A reading that stops where the others read the same tokens refuses
  // nothing: `yield` ends at the line break where it is an operator.
  Expect<string>(TransformError('const e = <p>{yield' + #10 + '+1}</p>;',
    Line, Column)).ToBe('');
  Expect<string>(TransformError('const e = <p>{await}</p>;', Line,
    Column)).ToBe('');
  Expect<string>(TransformError('const e = <p>{await x}{yield}</p>;', Line,
    Column)).ToBe('');
  Expect<string>(TransformError('const e = <p>{yield 1}{await f()}</p>;',
    Line, Column)).ToBe('');
  Expect<string>(TransformError('const e = <p>{await (/a/)}</p>;', Line,
    Column)).ToBe('');
  Expect<string>(TransformError('const e = <p>{1 <!--x[f(g(' + #10 +
    ')), (globalThis.hit = 1), ((5 <!--y))]' + #10 + '}</p>;', Line,
    Column)).ToBe(COMMENT);
  Expect<Integer>(Line).ToBe(1);
  Expect<Integer>(Column).ToBe(17);
  Expect<string>(TransformError('const e = <p>{a' + #10 + '-->b}</p>;', Line,
    Column)).ToBe(COMMENT);
  Expect<Integer>(Line).ToBe(2);
  Expect<Integer>(Column).ToBe(1);
  Expect<string>(TransformError('const e = <p>{a-->b}</p>;', Line,
    Column)).ToBe('');
end;

{ The text is read under the program's own options: a semicolon-free function
  body under ASI, which a program without it refuses. An element that spans
  lines ends on its own last line, where an `as` may follow it. }
procedure TJSXTransformerTests.TestContainerTakesWhatTheProgramMayHold;
const
  SEMICOLON_FREE = 'const e = <p>{[1].map((n) => {' + #10 +
    '  const q = n' + #10 + '  return q' + #10 + '})}</p>;';
var
  Line, Column: Integer;
begin
  Expect<string>(TransformErrorUnder(SEMICOLON_FREE, True, Line,
    Column)).ToBe('');
  Expect<string>(TransformErrorUnder('const e = <p q={() => {' + #10 +
    '  const r = 1' + #10 + '  return r' + #10 + '}} />;', True, Line,
    Column)).ToBe('');
  Expect<Boolean>(TransformErrorUnder(SEMICOLON_FREE, False, Line,
    Column) <> '').ToBe(True);
  Expect<string>(TransformedSource('const e = <p>{<b>' + #10 +
    '</b> as T}</p>;', 'input.tsx')).ToBe('const e = createElement("p", ' +
    'null, createElement("b", null) as T);');
end;

{ A pragma's value is copied into each call, so one that is not a name or
  names joined by dots is ignored, as TypeScript and esbuild ignore such a
  value in their `@jsx` pragma. }
procedure TJSXTransformerTests.TestPragmaThatIsNotANameIsIgnored;
begin
  Expect<string>(TransformedSource('/* @jsxFactory h),(f()),(h */' + #10 +
    '/* @jsxFragment F;g();F */' + #10 + 'const e = <p><></></p>;',
    'input.jsx')).ToBe('/* @jsxFactory h),(f()),(h */' + #10 +
    '/* @jsxFragment F;g();F */' + #10 +
    'const e = createElement("p", null, createElement(Fragment, null));');
  Expect<string>(TransformedSource('/* @jsxFactory a.b */' + #10 +
    'const e = <p />;', 'input.jsx')).ToBe('/* @jsxFactory a.b */' + #10 +
    'const e = a.b("p", null);');
end;

{ TypeScript reads a `<` after a class's, an interface's or a type alias's
  name, or a method's, as the start of its type parameters, even on the next
  line, so the pass leaves it alone in every file it transforms. An element
  after a complete declaration is still an element. }
procedure TJSXTransformerTests.TestTypeParametersOnTheLineAfterAName;
const
  HEADS =
    'class Box' + #10 + '<T> {}' + #10 +
    'abstract class Shape' + #10 + '<T> {}' + #10 +
    'const K = class' + #10 + '<T> {};' + #10 +
    'interface Pair' + #10 + '<A, B> { a: A; b: B }' + #10 +
    'type Wrap' + #10 + '<T> = T;' + #10 +
    'class M { static m' + #10 + '<T>(v: T) { return v; } }' + #10 +
    'interface E { echo' + #10 + '<T>(v: T): T }' + #10 +
    'class Q {' + #10 + '  class' + #10 + '  <T>(t: T) { return t; }' + #10 +
    '}' + #10 +
    'class R<T extends { id: string }> {' + #10 + '  m' + #10 +
    '  <U>(u: U) { return u; }' + #10 + '}' + #10 +
    'class S extends X(class {}) {' + #10 + '  m' + #10 +
    '  <U>(u: U) { return u; }' + #10 + '}' + #10;
  FILE_NAMES: array[0..3] of string = ('input.tsx', 'input.jsx', 'input.js',
    'input.mjs');
  BLOCK_HEADS: array[0..4] of string = ('done: ', 'if (a) done: ',
    'if (a) a; else done: ', 'i++' + #10, 'a = /x/' + #10);
var
  FileName, Head: string;
begin
  for FileName in FILE_NAMES do
    Expect<string>(TransformedSource(HEADS + 'class C {}' + #10 + '<b />;',
      FileName)).ToBe(HEADS + 'class C {}' + #10 + 'createElement("b", null);');
  // A block after a label holds statements, so an element on the line after
  // a `}` in it is an element; so does a block after an operator that ends
  // an operand.
  for Head in BLOCK_HEADS do
    Expect<string>(TransformedSource(Head + '{' + #10 + '  if (a) { a; }' +
      #10 + '  <b />;' + #10 + '}', 'input.tsx')).ToBe(Head + '{' + #10 +
      '  if (a) { a; }' + #10 + '  createElement("b", null);' + #10 + '}');
end;

{ The same for a function: TypeScript reads a `<` after `function`, `function*`
  or a function's name as its type parameters, even on the next line. }
procedure TJSXTransformerTests.TestTypeParametersOnTheLineAfterFunction;
const
  HEADS =
    'const f = function' + #10 + '<T>(t: T): T { return t; };' + #10 +
    'const g = function*' + #10 + '<T>(t: T) { yield t; };' + #10 +
    'function h' + #10 + '<T>(t: T): T { return t; }' + #10 +
    'async function i' + #10 + '<T>(t: T) { return t; }' + #10 +
    'function* j' + #10 + '<T>(t: T) { yield t; }' + #10;
  FILE_NAMES: array[0..3] of string = ('input.tsx', 'input.jsx', 'input.js',
    'input.mjs');
var
  FileName: string;
begin
  for FileName in FILE_NAMES do
    Expect<string>(TransformedSource(HEADS + 'function k() {}' + #10 +
      '<b />;', FileName)).ToBe(HEADS + 'function k() {}' + #10 +
      'createElement("b", null);');
end;

(* TypeScript reads a `<` in a type as type syntax, so the pass leaves every
  type alone in a `.tsx` file: an optional method's type parameters after its
  `?` (#3617), a method signature's on the line after its name in an object
  type after a function type's `=>` (#3623), and a generic function type in
  each type annotation, type parameter list and declaration it can stand in. *)
procedure TJSXTransformerTests.TestTypesHoldNoElement;
const
  TYPES: array[0..37] of string = (
    'class M { m?<T>(t: T): T { return t; } }',
    'class M { static async m?<T>(t: T): Promise<T>; }',
    'class M { "m"?<T>(t: T): T; 1?<T>(t: T): T; [k]?<T>(t: T): T; }',
    'class M { #m?<T>(t: T): T { return t; } }',
    'class M { m?' + #10 + '  <T>(t: T): T { return t; } }',
    'abstract class A { abstract m?<T>(t: T): T; }',
    'interface I { m?<T>(t: T): T }',
    'interface I { [Symbol.iterator]?<T>(t: T): T; <T>(t: T): T; new <T>(t: T): T }',
    'type L = { m?<T>(t: T): T };',
    'let l: { m?<T>(t: T): T; <T>(t: T): T } = x;',
    'type R = () => { m' + #10 + '<T>(t: T): T };',
    'type F = (x: () => { m' + #10 + '<T>(t: T): T }) => void;',
    'type U = string | (() => { m' + #10 + '<T>(t: T): T });',
    'type C<X> = X extends string ? () => { m' + #10 + '<T>(t: T): T } : never;',
    'const g = (h: () => { m' + #10 + '<T>(t: T): T }) => 1;',
    'class K { f: () => { m' + #10 + '<T>(t: T): T } = x; }',
    'let f: <T>(t: T) => T = x;',
    'let f!: <T>(t: T) => T;',
    'const { a }: { a: <T>(t: T) => T } = x;',
    'const [a]: [<T>(t: T) => T] = x;',
    'const g = (h: <T>(t: T) => T, i?: <T>(t: T) => T) => h;',
    'const g = (): <T>(t: T) => T => x;',
    'function g(h: <T>(t: T) => T): <T>(t: T) => T { return h; }',
    'class K { m(h: <T>(t: T) => T): <T>(t: T) => T { return h; } }',
    'const o = { m(): <T>(t: T) => T { return x; }, a: (): <T>(t: T) => T => x };',
    'class K { f: <T>(t: T) => T = x; g?: <T>(t: T) => T; h!: <T>(t: T) => T; }',
    'class K { static f: <T>(t: T) => T = x; #f: <T>(t: T) => T = x; }',
    'class K { [k: string]: <T>(t: T) => T; }',
    'interface I { readonly m?: <T>(t: T) => T; get n(): <T>(t: T) => T }',
    'type P = [f: <T>(t: T) => T];',
    'type M<X> = { -readonly [K in keyof X]-?: <T>(t: T) => T };',
    'let u: string | (<T>(t: T) => T) = x;',
    'const r = ((h: <T>(t: T) => T) => h)(x);',
    'function f<T extends { m: <U>(u: U) => U }>(t: T) { return t; }',
    'const f = <T extends { m: <U>(u: U) => U }>(t: T) => t;',
    'class K { m<T extends { m: <U>(u: U) => U }>(t: T) { return t; } }',
    'switch (v) { case ((h: <T>(t: T) => T) => 1)(x): break; }',
    'const g = (x: unknown): x is <T>(t: T) => T => true;'
  );
var
  Source: string;
begin
  for Source in TYPES do
    Expect<string>(TransformedSource(Source, 'input.tsx')).ToBe(Source);
end;

(* A `:` that is no type annotation's keeps an element after it an element: a
  conditional's, an object literal property's, a `case`'s, a `default`'s and
  a label's, also where the rules above look for an annotation. *)
procedure TJSXTransformerTests.TestElementsAfterOtherColonsStayElements;
const
  CASES: array[0..13, 0..1] of string = (
    ('const e = (c ? <b /> : <i />);',
     'const e = (c ? createElement("b", null) : createElement("i", null));'),
    ('const o = { a: c ? <b /> : <i />, b: <u /> };',
     'const o = { a: c ? createElement("b", null) : createElement("i", null), b: createElement("u", null) };'),
    ('class K { x = c ? <b /> : <i />; }',
     'class K { x = c ? createElement("b", null) : createElement("i", null); }'),
    ('class K { x = c' + #10 + '  ? <b />' + #10 + '  : <i />; }',
     'class K { x = c' + #10 + '  ? createElement("b", null)' + #10 + '  : createElement("i", null); }'),
    ('class K { x: any = <b />; }',
     'class K { x: any = createElement("b", null); }'),
    ('const f = (a?: number, b = c ? <b /> : 1): any => <i />;',
     'const f = (a?: number, b = c ? createElement("b", null) : 1): any => createElement("i", null);'),
    ('const r = o?.p ? <b /> : c ?.5 : <i />;',
     'const r = o?.p ? createElement("b", null) : c ?.5 : createElement("i", null);'),
    ('const s = `${c ? 1 : 2}${<b />}`;',
     'const s = `${c ? 1 : 2}${createElement("b", null)}`;'),
    ('switch (v) { case c ? 1 : 2: <b />; default: <i />; }',
     'switch (v) { case c ? 1 : 2: createElement("b", null); default: createElement("i", null); }'),
    ('lab: <b />;', 'lab: createElement("b", null);'),
    ('v' + #10 + 'lab: <b />', 'v' + #10 + 'lab: createElement("b", null)'),
    ('const q = 1' + #10 + 'lab: <b />', 'const q = 1' + #10 + 'lab: createElement("b", null)'),
    ('const { a = c ? <b /> : 1 } = x;',
     'const { a = c ? createElement("b", null) : 1 } = x;'),
    ('[c ? <b /> : 1, { [c ? 1 : 2]: <i /> }];',
     '[c ? createElement("b", null) : 1, { [c ? 1 : 2]: createElement("i", null) }];')
  );
var
  I: Integer;
begin
  for I := Low(CASES) to High(CASES) do
  begin
    Expect<string>(TransformedSource(CASES[I, 0], 'input.tsx')).ToBe(
      CASES[I, 1]);
    Expect<string>(TransformedSource(CASES[I, 0], 'input.jsx')).ToBe(
      CASES[I, 1]);
  end;
end;

(* A statement may start after the `}` that ends a statement, so an element
  there is an element, on the same line too (#3631): after a block, at a
  statement's start or after its header, `else`, `do`, `try`, `finally`, a
  `case`'s, a `default`'s or a label's `:`, and after the body of a function,
  class or interface declaration. A `case` whose expression holds a `switch`
  or an arrow function with a return type ends at its own `:`, and a label
  on the line after an expression's end, or a block after a type alias that a
  line break ended, holds statements. *)
procedure TJSXTransformerTests.TestElementAfterAStatementsEndStaysAnElement;
const
  HEADS: array[0..23] of string = (
    'if (v) {} ',
    '{ v; } ',
    'if (v) {} else {} ',
    'while (v) {} ',
    'for (;;) {} ',
    'do {} while (v); ',
    'try {} catch (e) {} finally {} ',
    'switch (v) {} ',
    'lab: {} ',
    'function g() {} ',
    'export function g() {} ',
    'function g(): { a: 1 } { return x; } ',
    'class G {} ',
    'interface G {} ',
    'switch (v) { case 1: {} ',
    'switch (v) { case f(() => { switch (v) { case 1: { v; } } }): { if (v) {} ',
    'switch (v) { case (a: number): number => 1: { if (v) {} ',
    'v++' + #10 + 'lab: { if (v) {} ',
    'try {} catch {} ',
    'async function g() {} ',
    '@d class G {} ',
    '@a.b(c) @(d) class G {} ',
    'namespace N.M {} ',
    'declare module "x" {} '
  );
  TAILS: array[0..23] of string = ('', '', '', '', '', '', '', '', '', '',
    '', '', '', '', ' }', ' } }', ' } }', ' }', '', '', '', '', '', '');
var
  I: Integer;
begin
  for I := Low(HEADS) to High(HEADS) do
    Expect<string>(TransformedSource(HEADS[I] + '<b />;' + TAILS[I],
      'input.tsx')).ToBe(HEADS[I] + 'createElement("b", null);' + TAILS[I]);
  Expect<string>(TransformedSource('type Z = void' + #10 + '{' + #10 +
    '  if (v) {}' + #10 + '  <b />' + #10 + '}', 'input.tsx')).ToBe(
    'type Z = void' + #10 + '{' + #10 + '  if (v) {}' + #10 +
    '  createElement("b", null)' + #10 + '}');
  // The body of a function or class expression, and an object literal, end
  // no statement.
  Expect<string>(TransformedSource('const g = class {} <b> (c);', 'input.jsx'))
    .ToBe('const g = class {} <b> (c);');
  Expect<string>(TransformedSource('const g = function () {} <b> (c);',
    'input.jsx')).ToBe('const g = function () {} <b> (c);');
  Expect<string>(TransformedSource('const g = async function () {} <b> (c);',
    'input.jsx')).ToBe('const g = async function () {} <b> (c);');
  Expect<string>(TransformedSource('const g = {} <b> (c);', 'input.jsx'))
    .ToBe('const g = {} <b> (c);');
  // `1..return` reads the property `return` of the number `1.`.
  Expect<string>(TransformedSource('const r = 1..return / <b/>;',
    'input.jsx')).ToBe('const r = 1..return / createElement("b", null);');
end;

(* A tag name is created as TypeScript and Babel create it (#3618, #3619): a
  name with a `-`, whatever its case, a namespaced name and a lowercase name
  as a string, `this`, a member name and every other name as the value it
  spells. Whitespace and comments may stand around a `.` or `:`. *)
procedure TJSXTransformerTests.TestTagNames;
const
  CASES: array[0..17, 0..1] of string = (
    ('<my-element />', '"my-element"'),
    ('<A-B />', '"A-B"'),
    ('<a-></a->', '"a-"'),
    ('<a--b />', '"a--b"'),
    ('<this-x />', '"this-x"'),
    ('<a-b></a-b>', '"a-b"'),
    ('<x.y />', 'x.y'),
    ('<a.b.c />', 'a.b.c'),
    ('<x.class />', 'x.class'),
    ('<this />', 'this'),
    ('<this.x />', 'this.x'),
    ('<a:b></a:b>', '"a:b"'),
    ('<A:B />', '"A:B"'),
    ('<a :b />', '"a:b"'),
    ('<$x />', '$x'),
    ('<_x />', '_x'),
    ('<a . b></ a /* c */ . b >', 'a.b'),
    ('<' + #$C3#$A9 + 'x />', #$C3#$A9 + 'x')
  );
var
  I: Integer;
begin
  for I := Low(CASES) to High(CASES) do
    Expect<string>(TransformedSource('const e = ' + CASES[I, 0] + ';',
      'input.jsx')).ToBe('const e = createElement(' + CASES[I, 1] +
      ', null);');
end;

(* What the JSX grammar or TypeScript refuses in a tag name is a syntax error
  that says what is wrong, and a closing tag that names another element
  names both. *)
procedure TJSXTransformerTests.TestTagNameErrors;
const
  CASES: array[0..9, 0..1] of string = (
    ('const e = <\u0061 />;',
     'JSX: A tag name cannot hold an escape sequence'),
    ('const e = <a\u0062 />;',
     'JSX: A tag name cannot hold an escape sequence'),
    ('const e = <ui.\u0062 />;',
     'JSX: A tag name cannot hold an escape sequence'),
    ('const e = <a:\u0062 />;',
     'JSX: A tag name cannot hold an escape sequence'),
    ('const e = <a.b-c />;', 'JSX: A member tag name cannot hold "-": <a.b->'),
    ('const e = <a-b.c />;', 'JSX: A member tag name cannot hold "-": <a-b.>'),
    ('const e = <a:b.c />;',
     'JSX: The namespaced tag name <a:b> cannot have a member'),
    ('const e = <a></b>;',
     'JSX: Expected closing tag </a> but found </b>'),
    ('const e = <a.b></a.c>;',
     'JSX: Expected closing tag </a.b> but found </a.c>'),
    ('const e = <a ' + #$E9 + '="1" />;',
     'JSX: Unsupported attribute syntax at "\xe9"')
  );
  (* The column of each error: at the escape, the `-` or the `.` that the
    name cannot hold, after a closing tag that names another element, and at
    the attribute name that a non-ASCII letter starts. *)
  COLUMNS: array[0..9] of Integer = (12, 13, 15, 14, 15, 15, 15, 18, 22, 14);
var
  I, Line, Column: Integer;
begin
  for I := Low(CASES) to High(CASES) do
  begin
    Expect<string>(TransformError(CASES[I, 0], Line, Column)).ToBe(CASES[I, 1]);
    Expect<Integer>(Line).ToBe(1);
    Expect<Integer>(Column).ToBe(COLUMNS[I]);
  end;
end;

(* Each source is transformed, as a `.jsx` and as a `.tsx` file, and cut off
  after any of its characters it is transformed or is a syntax error. A build
  with range checks stops at a read past the end, as it did after a last `?` and
  after a child's `<` (#3827). *)
procedure TJSXTransformerTests.TestSourceCutOffAnywhere;
const
  FILE_NAMES: array[0..1] of string = ('input.jsx', 'input.tsx');
  SOURCES: array[0..21] of string = (
    '1;?',
    'const a = b ? c?.d : e ?? f?.[0] ? .5 : g?.(h); i ??= 1.5e+3n;',
    'const e = <a.b c="d" e=''f'' {/* g */ ...h} i-j={k ? 1 : 2} l={<m/>}>'
      + 'text {n} {...o} {/* p */} <></> &amp; </a.b>;',
    '<><a-b></a-b>{c}<d/>e<f.g>{<></>}</f.g></>;',
    'const r = /[/\]]\/x/gi, t = `a\`${b ? `${c}` : <d/>}$`, s = "\"" + ''\'''';',
    'class A<T> { m?<U>(x?: U): T; n?: number; #p = 0x1F_n; static { } get q() { return <a/>; } }',
    'function f<T>(a?: T, b = <a/>, ...c: T[]): a is T { return <T,>(x: T) => x; }',
    'const v = new C<A<<U>(x: U) => U>>(), w = x as Array<[a?, b?: c]>, y = z! / 2;',
    'type M = { [K in keyof T]?: T[K] } | (new () => void); interface I { a?(): b }',
    'lbl: for (const a of <b/>) { switch (c) { case d ? 1 : 2: default: break lbl; } }',
    'if (a) /b/.test(c); else <d/>; do ; while (a--) // end' + #10 + '/* last */ a++ / 2;',
    '<a:b c-d="' + #$C3#$A9 + '" />; <' + #$C3#$A9 + '>' + #$E2#$80#$A8 + '</' + #$C3#$A9 + '>',
    'enum E { a = 1 << 2 } declare const u: unique symbol; export default async <T,>(a: T) => { await a; };',
    '// c' + #10 + 'a += 1; <a {b} // d' + #10 + '/>;' + #13,
    '/* a */ <b/>;',
    'a' + #10 + '<b.c/>;',
    'const e = <a>{// b' + #10 + '}</a>;',
    'const f = <T extends "a\"" | `b${ {c: "d" /* e */} }`>(x: T) => x;',
    'const e = <A<"b" | `c${d + "e" /* f */}`, (x: 1.5) => new () => import("g")>/>;',
    'const e = <A // b' + #10 + ' <C /* d */ > />;',
    'x as new () => void;',
    'x as import("m").T;'
  );
var
  Source, Failure: string;
  FileName, I, Count: Integer;
  AutomaticSemicolonInsertion: Boolean;
  TransformResult: TGocciaJSXTransformResult;
begin
  Failure := '';
  for I := Low(SOURCES) to High(SOURCES) do
    for FileName := Low(FILE_NAMES) to High(FILE_NAMES) do
      for AutomaticSemicolonInsertion := False to True do
        for Count := 0 to Length(SOURCES[I]) do
        begin
          Source := Copy(SOURCES[I], 1, Count);
          try
            TransformResult := TGocciaJSXTransformer.Transform(Source,
              FILE_NAMES[FileName], DEFAULT_JSX_FACTORY_NAME,
              DEFAULT_JSX_FRAGMENT_NAME, False, False,
              AutomaticSemicolonInsertion);
            TransformResult.SourceMap.Free;
            TransformResult.OriginMap.Free;
          except
            on E: TGocciaSyntaxError do
              if (Count = Length(SOURCES[I])) and (Failure = '') then
                Failure := Source + ': ' + E.Message;
            on E: Exception do
              if Failure = '' then
                Failure := Source + ': ' + E.ClassName;
          end;
        end;
  Expect<string>(Failure).ToBe('');
end;

begin
  TestRunnerProgram.AddSuite(TJSXTransformerTests.Create('JSX transformer'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
