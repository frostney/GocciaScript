program Goccia.Application.Test;

{$I Goccia.inc}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Classes,
  SysUtils,

  Goccia.Application,
  TestingPascalLibrary,
  TestingPascalLibrary.FileSystem;

const
  { more than a text file's buffer holds }
  LONG_LINE_LENGTH = 2000;

type
  { ends with 0, and writes to a standard output that takes nothing as the process is about to end or has freed it }
  TGocciaEndingApplication = class(TGocciaApplication)
  protected
    procedure Execute; override;
    class procedure ProcessEnding(const AExitCode: LongInt); override;
    class procedure ProcessEnded; override;
  public
    destructor Destroy; override;
  end;

  TApplicationTests = class(TTestSuite)
  private
    function ResultWritingAtTheEnd(const ABefore, AAfter: string): Integer;

    procedure TestNoWriteAtTheEnd;
    procedure TestALongWriteAtTheEndThatFails;
    procedure TestAShortWriteAtTheEndThatFails;
  public
    procedure SetupTests; override;
  end;

var
  GBefore, GAfter: string;
  { the steps of the ending that ran }
  GSteps: string;

procedure TGocciaEndingApplication.Execute;
begin
end;

class procedure TGocciaEndingApplication.ProcessEnding(const AExitCode: LongInt);
begin
  GSteps := GSteps + 'ending ';
  if GBefore <> '' then
    WriteLn(GBefore);
end;

destructor TGocciaEndingApplication.Destroy;
begin
  GSteps := GSteps + 'free ';
  inherited Destroy;
end;

class procedure TGocciaEndingApplication.ProcessEnded;
begin
  GSteps := GSteps + 'ended';
  if GAfter <> '' then
    WriteLn(GAfter);
end;

{ A handle open for reading stands for the disk that is full: the system refuses every write to it. }
function TApplicationTests.ResultWritingAtTheEnd(const ABefore, AAfter: string): Integer;
var
  Path: string;
  ReadOnly, Before: THandle;
begin
  GBefore := ABefore;
  GAfter := AAfter;
  GSteps := '';
  Path := UniqueTempFileName('goccia-application-');
  FileClose(FileCreate(Path));
  ReadOnly := FileOpen(Path, fmOpenRead or fmShareDenyNone);
  Flush(Output);
  Before := TextRec(Output).Handle;
  TextRec(Output).Handle := ReadOnly;
  try
    Result := TGocciaApplication.RunApplication(TGocciaEndingApplication, 'test');
  finally
    TextRec(Output).Handle := Before;
    FileClose(ReadOnly);
    DeleteFile(Path);
  end;
  Expect<string>(GSteps).ToBe('ending free ended');
end;

procedure TApplicationTests.TestNoWriteAtTheEnd;
begin
  Expect<Integer>(ResultWritingAtTheEnd('', '')).ToBe(0);
end;

procedure TApplicationTests.TestALongWriteAtTheEndThatFails;
begin
  Expect<Integer>(ResultWritingAtTheEnd(StringOfChar('x', LONG_LINE_LENGTH), '')).ToBe(1);
  Expect<Integer>(ResultWritingAtTheEnd('', StringOfChar('x', LONG_LINE_LENGTH))).ToBe(1);
end;

procedure TApplicationTests.TestAShortWriteAtTheEndThatFails;
begin
  Expect<Integer>(ResultWritingAtTheEnd('x', '')).ToBe(1);
  Expect<Integer>(ResultWritingAtTheEnd('', 'x')).ToBe(1);
end;

procedure TApplicationTests.SetupTests;
begin
  Test('An application that writes nothing as it ends keeps its result', TestNoWriteAtTheEnd);
  Test('A long line that cannot be written as the application ends fails the run', TestALongWriteAtTheEndThatFails);
  Test('A short line that cannot be written as the application ends fails the run', TestAShortWriteAtTheEndThatFails);
end;

begin
  TestRunnerProgram.AddSuite(TApplicationTests.Create('Application'));
  TestRunnerProgram.Run;
  ExitCode := TestResultToExitCode;
end.
