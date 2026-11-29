program NativeWorkHookTest;

{ Native work below the engine (Goccia.NativeLimits' CheckNativeWork) is charged to the run's limits on every thread
  that has an engine, not only inside a sandbox (ADR 0207). An embedder native outside any sandbox polls
  CheckNativeWork in a loop that no dispatched instruction counts: an instruction cap and a deadline each end the run
  inside that one call, and with neither the loop runs to its end. The hook exists while an engine does and is gone
  once it is freed, and a thread with no engine checks nothing. Prints "Native work hook: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.NativeLimits,
  Goccia.VM;

var
  { the polls the next nativeWork() call makes, and the polls it made before it returned or was refused }
  WorkPolls, PollsMade: Int64;
  { the last nativeWork() call ran, and a poll of CheckNativeWork refused it (ENativeWorkStopped) }
  WorkStarted, WorkStopped: Boolean;

procedure Check(ACondition: Boolean; const AMessage: string);
begin
  if ACondition then Exit;
  raise Exception.Create(AMessage);
end;

{ nativeWork(): WorkPolls polls of CheckNativeWork, as a native loop below the engine makes them }
function NativeWork(AArgs: PValue; AArgc: Integer; var AValue: TValue): Boolean;
var I: Int64;
begin
  WorkStarted := True;
  PollsMade := 0;
  try
    for I := 1 to WorkPolls do
    begin
      CheckNativeWork;
      PollsMade := I;
    end;
  except
    on E: ENativeWorkStopped do
    begin
      WorkStopped := True;
      Exit(False);
    end;
  end;
  AValue := VUndefined;
  Result := True;
end;

function RunWork(APolls: Int64; ATimeoutMs, AMaxInstructions: Int64; out AElapsedMs: Int64): TGocciaRunResult;
var
  Engine: TGocciaEngine;
  ErrorText: UnicodeString;
  Started: QWord;
begin
  Engine := TGocciaEngine.Create;
  try
    Check(Assigned(NativeWorkHook), 'an engine was created without installing the native work hook');
    Check(Engine.PrepareHost(ErrorText), 'host setup failed: ' + ErrorText);
    DefineNative(GlobalObj, 'nativeWork', @NativeWork, 0);
    Engine.TimeoutMs := ATimeoutMs;
    Engine.MaxInstructions := AMaxInstructions;
    WorkPolls := APolls;
    WorkStarted := False;
    WorkStopped := False;
    Started := GetTickCount64;
    Result := Engine.Run('native-work.js', 'nativeWork();');
    AElapsedMs := Int64(GetTickCount64 - Started);
  finally
    Engine.Free;
  end;
  Check(not Assigned(NativeWorkHook), 'the native work hook outlived its engine');
end;

const
  { more polls than any limit below lets through, and more than a deadline's worth of time }
  ENDLESS = High(Int64);

var
  RunResult: TGocciaRunResult;
  ElapsedMs: Int64;
begin
  try
    { no engine on this thread: no run and no limits, so a poll does nothing }
    Check(not Assigned(NativeWorkHook), 'a thread with no engine has a native work hook');
    CheckNativeWork;

    RunResult := RunWork(100000, 0, 0, ElapsedMs);
    Check(RunResult.Ok and WorkStarted and not WorkStopped and (PollsMade = 100000),
      'without limits the native loop did not run to its end: ' + RunResult.ErrorMessage);

    RunResult := RunWork(ENDLESS, 0, 1000, ElapsedMs);
    Check(RunResult.Aborted = gaInstructionLimit, 'an instruction cap did not end the native loop: ' +
      RunResult.ErrorMessage);
    Check(Pos('Execution exceeded instruction limit of 1000', RunResult.ErrorMessage) > 0,
      'the cap reported another error: ' + RunResult.ErrorMessage);
    Check(WorkStopped, 'the cap ended the run, but not through the native loop''s poll');
    Check((PollsMade > 0) and (PollsMade <= 1000), 'the cap let ' + IntToStr(PollsMade) + ' polls through');

    RunResult := RunWork(ENDLESS, 200, 0, ElapsedMs);
    Check(RunResult.Aborted = gaTimeout, 'a deadline did not end the native loop: ' + RunResult.ErrorMessage);
    { the run's own checks also see the deadline: only a refused poll shows it reached the native loop }
    Check(WorkStarted and WorkStopped, 'the deadline ended the run, but not through the native loop''s poll');
    Check(ElapsedMs < 10000, 'the deadline of 200 ms ended the native loop only after ' + IntToStr(ElapsedMs) + ' ms');

    WriteLn('Native work hook: passed');
  except
    on E: Exception do
    begin
      WriteLn('Native work hook: FAILED: ', E.Message);
      Halt(1);
    end;
  end;
end.
