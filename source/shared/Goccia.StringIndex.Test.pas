program Goccia.StringIndex.Test;

{$I Goccia.inc}

uses
  SysUtils,

  TestingPascalLibrary,

  Goccia.ProcessEncoding,
  Goccia.StringIndex;

type
  TStringIndexTests = class(TTestSuite)
  public
    procedure SetupTests; override;
    procedure TestLastCharIndexCountsCodeUnits;
    procedure TestLastCharIndexOfAMissingCharacter;
  end;

procedure TStringIndexTests.SetupTests;
begin
  Test('LastCharIndex counts UTF-16 code units, not the code page''s bytes',
    TestLastCharIndexCountsCodeUnits);
  Test('LastCharIndex answers 0 for a character the text does not hold',
    TestLastCharIndexOfAMissingCharacter);
end;

procedure TStringIndexTests.TestLastCharIndexCountsCodeUnits;
begin
  // SysUtils.LastDelimiter answers 11 and 9 for the first two under Goccia.ProcessEncoding's UTF-8 code page
  Expect<Integer>(LastCharIndex('/', 'mem:/caf' + #$00E9 + '/a.js')).ToBe(10);
  Expect<Integer>(LastCharIndex('/', 'mem:/' + #$65E5 + '/a.js')).ToBe(7);
  Expect<Integer>(LastCharIndex('@', 'a@b@c')).ToBe(4);
end;

procedure TStringIndexTests.TestLastCharIndexOfAMissingCharacter;
begin
  Expect<Integer>(LastCharIndex('/', 'none')).ToBe(0);
  Expect<Integer>(LastCharIndex('/', '')).ToBe(0);
end;

begin
  TestRunnerProgram.AddSuite(TStringIndexTests.Create('String index'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
