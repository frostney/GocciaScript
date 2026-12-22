program Goccia.JSX.Transformer.Test;

{$I Goccia.inc}

uses
  SysUtils,

  AllocationCounter,
  TestingPascalLibrary,

  Goccia.JSX.CharacterReferences,
  Goccia.JSX.Transformer,
  Goccia.OriginMap;

type
  TJSXTransformerTests = class(TTestSuite)
  private
    procedure TestSourceWithoutJSXIsUnchanged;
    procedure TestScanAllocatesPerTokenNotPerCharacter;
    procedure TestDecodeCharacterReferencesZeroAllocWhenUnchanged;
    procedure TestOriginMapAfterDecodedReferences;
    procedure TestEscapeDecodedSpecialCharactersInEmittedJS;
    procedure TestEscapeRawLineSeparatorsInEmittedJS;
  public
    procedure SetupTests; override;
  end;

const
  REPEATED_ELEMENT = '1, x, "s", 2.5e3, ';
  REPEAT_COUNT = 2000;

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
  Test('decoding character references allocates nothing when nothing decodes',
    TestDecodeCharacterReferencesZeroAllocWhenUnchanged);
  Test('origin map keeps original positions after decoded character references',
    TestOriginMapAfterDecodedReferences);
  Test('emitted JS escapes decoded NUL, line separators, and lone surrogates',
    TestEscapeDecodedSpecialCharactersInEmittedJS);
  Test('emitted JS escapes a line or paragraph separator written in JSX',
    TestEscapeRawLineSeparatorsInEmittedJS);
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

procedure TJSXTransformerTests.TestDecodeCharacterReferencesZeroAllocWhenUnchanged;
var
  Plain, UrlWithAmp, Decoded: string;
  Allocations: Int64;
begin
  Plain := 'plain attribute text without references';
  UrlWithAmp := 'https://example.com/?a=1&b=2&nope;&amp';

  StartCountingAllocations;
  Decoded := DecodeJSXCharacterReferences(Plain);
  Allocations := StopCountingAllocations;
  Expect<string>(Decoded).ToBe(Plain);
  Expect<Int64>(Allocations).ToBe(0);

  StartCountingAllocations;
  Decoded := DecodeJSXCharacterReferences(UrlWithAmp);
  Allocations := StopCountingAllocations;
  Expect<string>(Decoded).ToBe(UrlWithAmp);
  Expect<Int64>(Allocations).ToBe(0);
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
  Source := 'const el = <a v="&#0;5&#10;&#13;&#9;&#x2028;&#x2029;&#xD800;|&#xDC00;&quot;&#92;" />;';
  TransformResult := TGocciaJSXTransformer.Transform(Source, 'input.jsx');
  try
    Expect<Boolean>(Pos('\u00005\n\r\t\u2028\u2029\uD800|\uDC00\"\\',
      TransformResult.Source) > 0).ToBe(True);
  finally
    TransformResult.SourceMap.Free;
    TransformResult.OriginMap.Free;
  end;
end;

{ A raw U+2028 or U+2029 left in the emitted string would end a line for
  the lexer, so every later position in the file would be counted a line too
  far. }
procedure TJSXTransformerTests.TestEscapeRawLineSeparatorsInEmittedJS;
var
  Source: string;
  TransformResult: TGocciaJSXTransformResult;
begin
  Source := 'const el = <a v="x' + #$2028 + 'y">p' + #$2029 + 'q</a>;';
  TransformResult := TGocciaJSXTransformer.Transform(Source, 'input.jsx');
  try
    Expect<Integer>(Pos(#$2028, TransformResult.Source)).ToBe(0);
    Expect<Integer>(Pos(#$2029, TransformResult.Source)).ToBe(0);
    Expect<Boolean>(Pos('"x\u2028y"', TransformResult.Source) > 0).ToBe(True);
    Expect<Boolean>(Pos('"p\u2029q"', TransformResult.Source) > 0).ToBe(True);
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
