program TestingPascalLibrary.Test;

{$I Shared.inc}

uses
  SysUtils,

  TestingPascalLibrary;

type
  TTestingPascalLibraryTests = class(TTestSuite)
  private
    procedure TestStringMismatchShowsBothStrings;
    procedure TestNonASCIIStringMismatchShowsBothStrings;
    procedure TestAnsiStringMismatchShowsBothStrings;
    procedure TestWideStringMismatchShowsBothStrings;
    procedure TestShortStringMismatchShowsBothStrings;
    procedure TestUniqueTempDirsSkipATakenName;
    procedure TestUniqueTempDirFailsAtOnceWithoutATempDir;
  public
    procedure SetupTests; override;
  end;

const
  ACTUAL_TEXT = 'evil';
  EXPECTED_TEXT = 'Provider package file github:frostney/raylib@v1.0.0/' +
    'vendor/config.yaml changed after it was verified';
  MISMATCH_MESSAGE = 'Expected "' + ACTUAL_TEXT + '" to be "' +
    EXPECTED_TEXT + '"';

procedure TTestingPascalLibraryTests.SetupTests;
begin
  Test('A failing string assertion shows both strings in full',
    TestStringMismatchShowsBothStrings);
  Test('A failing string assertion shows non-ASCII text as text',
    TestNonASCIIStringMismatchShowsBothStrings);
  Test('A failing AnsiString assertion shows both strings in full',
    TestAnsiStringMismatchShowsBothStrings);
  Test('A failing WideString assertion shows both strings in full',
    TestWideStringMismatchShowsBothStrings);
  Test('A failing ShortString assertion shows both strings in full',
    TestShortStringMismatchShowsBothStrings);
  Test('CreateUniqueTempDir skips exactly the name already taken',
    TestUniqueTempDirsSkipATakenName);
  Test('CreateUniqueTempDir fails at once, naming the cause, without a temp directory',
    TestUniqueTempDirFailsAtOnceWithoutATempDir);
end;

procedure TTestingPascalLibraryTests.TestStringMismatchShowsBothStrings;
var
  Message: string;
begin
  Message := '';
  try
    Expect<string>(ACTUAL_TEXT).ToBe(EXPECTED_TEXT);
  except
    on E: ETestAssertionError do
      Message := E.Message;
  end;
  Expect<string>(Message).ToBe(MISMATCH_MESSAGE);
end;

procedure TTestingPascalLibraryTests.TestNonASCIIStringMismatchShowsBothStrings;
var
  Expected, Message: string;
begin
  Message := '';
  try
    Expect<string>('caf'#$00E9).ToBe(#$00FC'ber '#$D83D#$DE00);
  except
    on E: ETestAssertionError do
      Message := E.Message;
  end;
  { The RTL's Exception keeps its message as an AnsiString in the system
    code page, so on Windows a character outside it comes back as '?'. That
    loss happens after FormatValue; expect the message as Exception holds it.
    The text goes through a variable so that the conversion runs when the
    test runs, not when the compiler folds a constant. }
  Expected := 'Expected "caf'#$00E9'" to be "'#$00FC'ber '#$D83D#$DE00'"';
  Expect<string>(Message).ToBe(string(AnsiString(Expected)));
end;

procedure TTestingPascalLibraryTests.TestAnsiStringMismatchShowsBothStrings;
var
  Message: string;
begin
  Message := '';
  try
    Expect<AnsiString>(AnsiString(ACTUAL_TEXT)).ToBe(
      AnsiString(EXPECTED_TEXT));
  except
    on E: ETestAssertionError do
      Message := E.Message;
  end;
  Expect<string>(Message).ToBe(MISMATCH_MESSAGE);
end;

procedure TTestingPascalLibraryTests.TestWideStringMismatchShowsBothStrings;
var
  Message: string;
begin
  Message := '';
  try
    Expect<WideString>(WideString(ACTUAL_TEXT)).ToBe(
      WideString(EXPECTED_TEXT));
  except
    on E: ETestAssertionError do
      Message := E.Message;
  end;
  Expect<string>(Message).ToBe(MISMATCH_MESSAGE);
end;

procedure TTestingPascalLibraryTests.TestShortStringMismatchShowsBothStrings;
var
  Message: string;
begin
  Message := '';
  try
    Expect<ShortString>(ShortString(ACTUAL_TEXT)).ToBe(
      ShortString(EXPECTED_TEXT));
  except
    on E: ETestAssertionError do
      Message := E.Message;
  end;
  Expect<string>(Message).ToBe(MISMATCH_MESSAGE);
end;

procedure TTestingPascalLibraryTests.TestUniqueTempDirsSkipATakenName;
const
  PREFIX = 'goccia-unique-temp-';
var
  First, Taken, Second, Stem, Rest: string;
  Count: Integer;
begin
  First := CreateUniqueTempDir(PREFIX);
  Taken := '';
  Second := '';
  try
    Stem := PREFIX + IntToStr(GetProcessID) + '-';
    Expect<Boolean>(Pos(Stem, ExtractFileName(First)) = 1).ToBe(True);
    Expect<Boolean>(DirectoryExists(First)).ToBe(True);
    // the name the next call tries first, as a run that died under a pid now
    // reused could have left it: the call must skip exactly that one name
    Rest := Copy(ExtractFileName(First), Length(Stem) + 1, MaxInt);
    Count := StrToInt(Rest);
    Taken := ExtractFilePath(First) + Stem + IntToStr(Count + 1);
    Expect<Boolean>(CreateDir(Taken)).ToBe(True);
    Second := CreateUniqueTempDir(PREFIX);
    Expect<string>(Second).ToBe(ExtractFilePath(First) + Stem + IntToStr(Count + 2));
    Expect<Boolean>(DirectoryExists(Second)).ToBe(True);
  finally
    RemoveDir(First);
    if Taken <> '' then
      RemoveDir(Taken);
    if Second <> '' then
      RemoveDir(Second);
  end;
end;

// OnGetTempDir's type returns an AnsiString
function MissingTempDir(AGlobal: Boolean): AnsiString;
begin
  Result := AnsiString(IncludeTrailingPathDelimiter(GetCurrentDir) + 'goccia-no-such-temp-dir' + PathDelim);
end;

procedure TTestingPascalLibraryTests.TestUniqueTempDirFailsAtOnceWithoutATempDir;
var
  Saved: TGetTempDirEvent;
  Message: string;
begin
  Saved := OnGetTempDir;
  OnGetTempDir := MissingTempDir;
  Message := '';
  try
    try
      CreateUniqueTempDir('goccia-unique-temp-');
    except
      on E: Exception do
        Message := E.Message;
    end;
  finally
    OnGetTempDir := Saved;
  end;
  // the first failure names the path and its cause; it does not try 100 names
  Expect<Boolean>(Pos('Could not create the temp directory ' + string(MissingTempDir(False)), Message) = 1).ToBe(True);
end;

begin
  TestRunnerProgram.AddSuite(TTestingPascalLibraryTests.Create(
    'TestingPascalLibrary'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
