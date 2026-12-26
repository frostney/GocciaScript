program Goccia.PreludeConstant.Test;

{$I Goccia.inc}

uses
  SysUtils,

  TestingPascalLibrary,

  Goccia.PreludeConstant;

type
  TPreludeConstantTests = class(TTestSuite)
  private
    procedure TestASCIIStaysQuoted;
    procedure TestLineBreaksAndTrailingEmptyLines;
    procedure TestNonASCIIBecomesCodeUnits;
    procedure TestConstantHoldsTheText;
    procedure TestNotUTF8IsRefusedWhereItStops;
  public
    procedure SetupTests; override;
  end;

{ The bytes AText spells: its ASCII characters, with \xHH for the byte HH.
  A literal here is UTF-16, so it cannot hold the bytes themselves. }
function Bytes(const AText: string): TBytes;
var
  I, Count: Integer;
begin
  SetLength(Result, Length(AText));
  Count := 0;
  I := 1;
  while I <= Length(AText) do
  begin
    if (AText[I] = '\') and (I + 3 <= Length(AText)) and (AText[I + 1] = 'x') then
    begin
      Result[Count] := StrToInt('$' + Copy(AText, I + 2, 2));
      Inc(I, 4);
    end
    else
    begin
      Result[Count] := Ord(AText[I]);
      Inc(I);
    end;
    Inc(Count);
  end;
  SetLength(Result, Count);
end;

function Body(const AText: string): string;
var
  Problem: TPreludeTextProblem;
begin
  if not PreludeConstantBody(Bytes(AText), Result, Problem) then
    Result := Format('refused at %d,%d: %s',
      [Problem.Line, Problem.Column, Problem.Message]);
end;

function Lines(const AParts: array of string): string;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to High(AParts) do
  begin
    if I > 0 then
      Result := Result + ' +'#10;
    Result := Result + '    ' + AParts[I] + '#10';
  end;
end;

{ The body PreludeConstantBody makes of "// URL Standard <U+00A7>4.5,
  <U+1F600> and '" and "x", made a constant as Goccia.PreludeIncludes makes one:
  what the unit that includes a prelude compiles }
const
  SECTION_SIGN_TEXT =
    '// URL Standard '#$00A7'4.5, '#$D83D#$DE00' and '''#10 +
    'x'#10;

procedure TPreludeConstantTests.SetupTests;
begin
  Test('ASCII stays a quoted literal, as before', TestASCIIStaysQuoted);
  Test('Each line break ends a line, and trailing empty lines go',
    TestLineBreaksAndTrailingEmptyLines);
  Test('Other characters become their UTF-16 code units',
    TestNonASCIIBecomesCodeUnits);
  Test('The compiled constant holds the text', TestConstantHoldsTheText);
  Test('Text that is not UTF-8 is refused where it stops being so',
    TestNotUTF8IsRefusedWhereItStops);
end;

procedure TPreludeConstantTests.TestASCIIStaysQuoted;
begin
  Expect<string>(Body('const a = ''b'';' + #10 + #10 + '  x();' + #10))
    .ToBe(Lines(['''const a = ''''b'''';''', '''''', '''  x();''']));
  Expect<string>(Body('')).ToBe('');
end;

procedure TPreludeConstantTests.TestLineBreaksAndTrailingEmptyLines;
begin
  Expect<string>(Body('a'#13#10'b'#13'c'#10'd'))
    .ToBe(Lines(['''a''', '''b''', '''c''', '''d''']));
  Expect<string>(Body('a'#10#10#13#10)).ToBe(Lines(['''a''']));
end;

procedure TPreludeConstantTests.TestNonASCIIBecomesCodeUnits;
begin
  // U+00A7 SECTION SIGN, U+20AC EURO SIGN, U+1F600 (a surrogate pair)
  Expect<string>(Body('// \xC2\xA74.5'))
    .ToBe(Lines(['''// ''#$00A7''4.5''']));
  Expect<string>(Body('\xE2\x82\xAC\xF0\x9F\x98\x80'))
    .ToBe(Lines(['#$20AC#$D83D#$DE00']));
  Expect<string>(Body('\xEF\xBB\xBFx')).ToBe(Lines(['#$FEFF''x''']));
end;

procedure TPreludeConstantTests.TestConstantHoldsTheText;
var
  Text: UnicodeString;
begin
  Expect<string>(Body('// URL Standard \xC2\xA74.5, \xF0\x9F\x98\x80' +
    ' and '''#10'x'))
    .ToBe(Lines(['''// URL Standard ''#$00A7''4.5, ''#$D83D#$DE00'' and ''''''',
      '''x''']));
  Text := SECTION_SIGN_TEXT;
  Expect<Integer>(Length(Text)).ToBe(33);
  Expect<Integer>(Ord(Text[17])).ToBe($00A7);
  Expect<Integer>(Ord(Text[23])).ToBe($D83D);
  Expect<Integer>(Ord(Text[24])).ToBe($DE00);
  Expect<Integer>(Ord(Text[30])).ToBe(Ord(''''));
end;

procedure TPreludeConstantTests.TestNotUTF8IsRefusedWhereItStops;
begin
  // a Latin-1 section sign, a lone continuation byte, a cut-off sequence,
  // an overlong '/', an encoded surrogate and a code point past U+10FFFF
  Expect<string>(Body('ok'#10'// \xA74.5'))
    .ToBe('refused at 2,4: not valid UTF-8');
  Expect<string>(Body('\x80')).ToBe('refused at 1,1: not valid UTF-8');
  Expect<string>(Body('ab\xE2\x82')).ToBe('refused at 1,3: not valid UTF-8');
  Expect<string>(Body('\xC0\xAF')).ToBe('refused at 1,1: not valid UTF-8');
  Expect<string>(Body('\xED\xA0\x80')).ToBe('refused at 1,1: not valid UTF-8');
  Expect<string>(Body('\xF4\x90\x80\x80')).ToBe('refused at 1,1: not valid UTF-8');
  Expect<string>(Body('\xC2\xA7\xE2\x82x'))
    .ToBe('refused at 1,2: not valid UTF-8');
end;

begin
  TestRunnerProgram.AddSuite(TPreludeConstantTests.Create('PreludeConstant'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
