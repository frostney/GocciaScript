program Goccia.ThreadLaunch.Test;

{$I Goccia.inc}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes,
  SysUtils,

  Goccia.ThreadLaunch,
  Goccia.TimingUtils,
  TestingPascalLibrary;

const
  JOINS = 10;
  { a join on the main thread that sleeps out the Unix RTL's 100 ms CheckSynchronize step (#2862) takes about 100 ms;
    one that returns when the thread ends takes about 1 ms. Half the step leaves room for a slow machine. }
  JOIN_LIMIT_MS = 50;

type
  TThreadLaunchTests = class(TTestSuite)
  private
    {$IFDEF UNIX}
    procedure TestJoinReturnsWhenTheThreadEnds;
    {$ENDIF}
    procedure TestJoinRunsWhatTheThreadSynchronizes;
  public
    procedure SetupTests; override;
  end;

  { a thread that returns at once, after a Synchronize when created with ASynchronize }
  TQuickThread = class(TThread)
  private
    FSynchronize: Boolean;
    FSynchronized: Boolean;
    procedure MarkSynchronized;
  protected
    procedure Execute; override;
  public
    constructor Create(const ASynchronize: Boolean);
    property Synchronized: Boolean read FSynchronized;
  end;

constructor TQuickThread.Create(const ASynchronize: Boolean);
begin
  inherited Create(True);
  FSynchronize := ASynchronize;
end;

procedure TQuickThread.MarkSynchronized;
begin
  FSynchronized := True;
end;

procedure TQuickThread.Execute;
begin
  if FSynchronize then
    Synchronize(MarkSynchronized);
end;

{$IFDEF UNIX}
procedure TThreadLaunchTests.TestJoinReturnsWhenTheThreadEnds;
var
  Thread: TQuickThread;
  Start: QWord;
  I: Integer;
begin
  Start := GetTickMilliseconds;
  for I := 1 to JOINS do
  begin
    Thread := TQuickThread.Create(False);
    try
      LaunchThread(Thread);
      JoinThread(Thread);
    finally
      Thread.Free;
    end;
  end;
  Expect<Boolean>(GetTickMilliseconds - Start < JOINS * JOIN_LIMIT_MS).ToBe(True);
end;
{$ENDIF}

procedure TThreadLaunchTests.TestJoinRunsWhatTheThreadSynchronizes;
var
  Thread: TQuickThread;
begin
  Thread := TQuickThread.Create(True);
  try
    LaunchThread(Thread);
    JoinThread(Thread);
    Expect<Boolean>(Thread.Synchronized).ToBe(True);
  finally
    Thread.Free;
  end;
end;

procedure TThreadLaunchTests.SetupTests;
begin
  {$IFDEF UNIX}
  Test('A join on the main thread returns when the thread ends', TestJoinReturnsWhenTheThreadEnds);
  {$ENDIF}
  Test('A join on the main thread runs what the thread synchronizes', TestJoinRunsWhatTheThreadSynchronizes);
end;

begin
  TestRunnerProgram.AddSuite(TThreadLaunchTests.Create('ThreadLaunch'));
  TestRunnerProgram.Run;
  ExitCode := TestResultToExitCode;
end.
