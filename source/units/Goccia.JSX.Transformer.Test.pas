program Goccia.JSX.Transformer.Test;

{$I Goccia.inc}

uses
  SysUtils,

  AllocationCounter,
  TestingPascalLibrary,

  Goccia.JSX.Transformer,
  Goccia.OriginMap;

type
  TJSXTransformerTests = class(TTestSuite)
  private
    procedure TestSourceWithoutJSXIsUnchanged;
    procedure TestScanAllocatesPerTokenNotPerCharacter;
    procedure TestAttributeStringAllocatesPerValueNotPerCharacter;
    procedure TestOriginMapAfterDecodedReferences;
    procedure TestEscapeDecodedSpecialCharactersInEmittedJS;
    procedure TestKeepRawLineSeparatorsInEmittedJS;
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
  Test('origin map keeps original positions after decoded character references',
    TestOriginMapAfterDecodedReferences);
  Test('emitted JS escapes decoded NUL, line separators, and lone surrogates',
    TestEscapeDecodedSpecialCharactersInEmittedJS);
  Test('emitted JS keeps a line or paragraph separator written in JSX',
    TestKeepRawLineSeparatorsInEmittedJS);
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

procedure TJSXTransformerTests.TestOriginMapAfterDecodedReferences;
var
  Source: string;
  TransformResult: TGocciaJSXTransformResult;
  GeneratedOffset, OriginalOffset: Integer;
begin
  Source := 'const el = <a title="a &amp; b" onClick={go}>&copy; {name}</a>; const tail = 1;';
  TransformResult := TGocciaJSXTransformer.Transform(Source, 'input.jsx',
    DEFAULT_JSX_FACTORY_NAME, DEFAULT_JSX_FRAGMENT_NAME, True, False);
  try
    GeneratedOffset := Pos('go', TransformResult.Source) - 1;
    Expect<Boolean>(TransformResult.OriginMap.MapVerbatim(GeneratedOffset,
      GeneratedOffset + 2, OriginalOffset)).ToBe(True);
    Expect<Integer>(OriginalOffset).ToBe(Pos('go', Source) - 1);

    GeneratedOffset := Pos('name', TransformResult.Source) - 1;
    Expect<Boolean>(TransformResult.OriginMap.MapVerbatim(GeneratedOffset,
      GeneratedOffset + 4, OriginalOffset)).ToBe(True);
    Expect<Integer>(OriginalOffset).ToBe(Pos('name', Source) - 1);

    GeneratedOffset := Pos('const tail = 1;', TransformResult.Source) - 1;
    Expect<Boolean>(TransformResult.OriginMap.MapVerbatim(GeneratedOffset,
      GeneratedOffset + Length('const tail = 1;'), OriginalOffset)).ToBe(True);
    Expect<Integer>(OriginalOffset).ToBe(Pos('const tail = 1;', Source) - 1);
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

begin
  TestRunnerProgram.AddSuite(TJSXTransformerTests.Create('JSX transformer'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
