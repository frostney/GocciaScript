program Goccia.TestSupport.Test;

{$I Goccia.inc}

uses
  SysUtils,

  TestingPascalLibrary,

  Goccia.DetailedError;

type
  TTestSupportTests = class(TTestSuite)
  private
    procedure TestFailureShowsDetail;
  public
    procedure SetupTests; override;
  end;

procedure TTestSupportTests.SetupTests;
begin
  Test('A failed test shows the detail of an EDetailedError and nothing more for another exception',
    TestFailureShowsDetail);
end;

procedure TTestSupportTests.TestFailureShowsDetail;
var
  Detailed, Plain: Exception;
begin
  Detailed := EDetailedError.CreateDetailed('cannot open the file', 'permission denied');
  Plain := Exception.Create('cannot open the file');
  try
    Expect<Boolean>(Assigned(TestErrorDetail)).ToBe(True);
    Expect<string>(string(TestErrorDetail(Detailed))).ToBe('permission denied');
    Expect<string>(string(TestErrorDetail(Plain))).ToBe('');
  finally
    Plain.Free;
    Detailed.Free;
  end;
end;

begin
  TestRunnerProgram.AddSuite(TTestSupportTests.Create('Goccia.TestSupport'));
  TestRunnerProgram.Run;
  ExitCode := TestResultToExitCode;
end.
