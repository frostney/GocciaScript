program Goccia.AST.Report.Test;

{$I Goccia.inc}

uses
  SysUtils,

  TestingPascalLibrary,

  Goccia.AST.Report,
  Goccia.SourcePipeline;

type
  TASTReportTests = class(TTestSuite)
  private
    procedure TestReportKeepsTheSourceWhole;
    procedure TestReportLongerThanTheBoundIsRefused;
    procedure TestReportExactlyAtTheBound;
  public
    procedure SetupTests; override;
  end;

function Report(const ASource: string; const AMaxLength: Integer): string;
begin
  Result := ASTReportJSON(ASource, TGocciaSourcePipeline.DefaultOptions,
    False, False, True, False, '', AMaxLength);
end;

procedure TASTReportTests.SetupTests;
begin
  Test('the report holds the source code unit for code unit, an unpaired ' +
    'surrogate and an astral character included', TestReportKeepsTheSourceWhole);
  Test('a report longer than the bound it is given is refused before it is ' +
    'built further', TestReportLongerThanTheBoundIsRefused);
  Test('a report of exactly the bound is returned, and one code unit over ' +
    'it is refused, its closing fields counted', TestReportExactlyAtTheBound);
end;

procedure TASTReportTests.TestReportKeepsTheSourceWhole;
const
  HIGH_SURROGATE = Char($D800);
  LOW_SURROGATE = Char($DC00);
var
  Json: string;
begin
  Json := Report('x = "' + HIGH_SURROGATE + '" + "' + HIGH_SURROGATE +
    LOW_SURROGATE + '";', High(Integer));
  Expect<Boolean>(Pos('{"source":"x = \"' + HIGH_SURROGATE + '\" + \"' +
    HIGH_SURROGATE + LOW_SURROGATE + '\";"', Json) = 1).ToBe(True);
end;

procedure TASTReportTests.TestReportLongerThanTheBoundIsRefused;
var
  Refused: Boolean;
begin
  Refused := False;
  try
    Report('a; b; c;', 16);
  except
    on EGocciaASTReportTooLong do
      Refused := True;
  end;
  Expect<Boolean>(Refused).ToBe(True);
  { the same source within a bound it fits is reported }
  Expect<Boolean>(Pos('{"source":"a; b; c;"', Report('a; b; c;',
    High(Integer))) = 1).ToBe(True);
end;

procedure TASTReportTests.TestReportExactlyAtTheBound;
var
  Full: string;
  Refused: Boolean;
begin
  { an empty source: the root's fields and the closing brace come after
    every look at the length inside the passes }
  Full := Report('', High(Integer));
  Expect<string>(Report('', Length(Full))).ToBe(Full);
  Refused := False;
  try
    Report('', Length(Full) - 1);
  except
    on EGocciaASTReportTooLong do
      Refused := True;
  end;
  Expect<Boolean>(Refused).ToBe(True);
end;

begin
  TestRunnerProgram.AddSuite(TASTReportTests.Create('AST report'));
  TestRunnerProgram.Run;
  ExitCode := TestResultToExitCode;
end.
