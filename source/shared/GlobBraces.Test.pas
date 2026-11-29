program GlobBraces.Test;

{$I Shared.inc}

uses
  SysUtils,

  GlobBraces,
  TestingPascalLibrary;

type
  TGlobBracesTests = class(TTestSuite)
  private
    procedure TestPlainPatternIsItsOwnAlternative;
    procedure TestSetExpandsInOrder;
    procedure TestNestedSetsExpand;
    procedure TestLiteralBraces;
    procedure TestAlternativesLimit;
    procedure TestLengthLimit;
    procedure TestManySetsRefusedEarly;
  public
    procedure SetupTests; override;
  end;

function Joined(const AParts: TStringArray): string;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to High(AParts) do
  begin
    if I > 0 then
      Result := Result + '|';
    Result := Result + AParts[I];
  end;
end;

function Expanded(const APattern: string): string;
begin
  Result := Joined(GlobBraceAlternatives(APattern, 1024, 65536));
end;

procedure TGlobBracesTests.SetupTests;
begin
  Test('A pattern without a brace set is its own alternative',
    TestPlainPatternIsItsOwnAlternative);
  Test('A brace set expands to its alternatives in order',
    TestSetExpandsInOrder);
  Test('Nested and repeated sets expand', TestNestedSetsExpand);
  Test('An unclosed brace or one without a comma is literal',
    TestLiteralBraces);
  Test('Too many alternatives are refused', TestAlternativesLimit);
  Test('Too many expanded characters are refused', TestLengthLimit);
  Test('A pattern of many sets is refused before it recurses deeply',
    TestManySetsRefusedEarly);
end;

procedure TGlobBracesTests.TestPlainPatternIsItsOwnAlternative;
begin
  Expect<string>(Expanded('built-ins/RegExp/**')).ToBe('built-ins/RegExp/**');
  Expect<string>(Expanded('')).ToBe('');
end;

procedure TGlobBracesTests.TestSetExpandsInOrder;
begin
  Expect<string>(Expanded('{built-ins/RegExp/**,language/literals/regexp/**}'))
    .ToBe('built-ins/RegExp/**|language/literals/regexp/**');
  Expect<string>(Expanded('a{b,c,}d')).ToBe('abd|acd|ad');
end;

procedure TGlobBracesTests.TestNestedSetsExpand;
begin
  Expect<string>(Expanded('a{b,c{d,e}}f')).ToBe('abf|acdf|acef');
  Expect<string>(Expanded('{a,b}{c,d}')).ToBe('ac|ad|bc|bd');
end;

procedure TGlobBracesTests.TestLiteralBraces;
begin
  Expect<string>(Expanded('a{b')).ToBe('a{b');
  Expect<string>(Expanded('a{b}c')).ToBe('a{b}c');
  Expect<string>(Expanded('a}b{c,d}')).ToBe('a}bc|a}bd');
end;

procedure TGlobBracesTests.TestAlternativesLimit;
var
  Refused: Boolean;
begin
  Expect<Integer>(Length(GlobBraceAlternatives('{a,b}{c,d}', 4, 65536)))
    .ToBe(4);
  Refused := False;
  try
    GlobBraceAlternatives('{a,b}{c,d}{e,f}', 4, 65536);
  except
    on EGlobBraceLimit do
      Refused := True;
  end;
  Expect<Boolean>(Refused).ToBe(True);
end;

procedure TGlobBracesTests.TestLengthLimit;
var
  Refused: Boolean;
begin
  Expect<Integer>(Length(GlobBraceAlternatives('{ab,cd}', 1024, 4))).ToBe(2);
  Refused := False;
  try
    GlobBraceAlternatives('{ab,cd,ef}', 1024, 4);
  except
    on EGlobBraceLimit do
      Refused := True;
  end;
  Expect<Boolean>(Refused).ToBe(True);
end;

procedure TGlobBracesTests.TestManySetsRefusedEarly;
var
  Pattern, Message: string;
  I: Integer;
begin
  { 16,000 sets of two empty alternatives: 2^16000 results. Followed to its
    first result one level per set, the recursion would hold gigabytes. }
  Pattern := '';
  for I := 1 to 16000 do
    Pattern := Pattern + '{,}';
  Message := '';
  try
    GlobBraceAlternatives(Pattern, 1024, 65536);
  except
    on E: EGlobBraceLimit do
      Message := E.Message;
  end;
  Expect<string>(Message).ToBe(
    'glob pattern expands to more than 1024 alternatives');
  Message := '';
  try
    GlobBraceAlternatives(StringOfChar('a', 70000), 1024, 65536);
  except
    on E: EGlobBraceLimit do
      Message := E.Message;
  end;
  Expect<string>(Message).ToBe(
    'glob patterns expand to more than 65536 characters');
end;

begin
  TestRunnerProgram.AddSuite(TGlobBracesTests.Create('GlobBraces'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
