program AgentsAtExitTest;

{ A program that ends while its test262 agents ($262.agent) still run, or are on their way out, ends with its own output
  and exit status, not as an engine fault (#4042). The threads race with the program's end, so one process shows little: a
  call without an argument starts many.

  Run it: scripts/engine/unit-fpc.sh engine -obuild/agents-at-exit-test scripts/engine/agents-at-exit-test.pas &&
    build/agents-at-exit-test }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils, process, Goccia.Test262, TestingPascalLibrary.FileSystem;

const
  RUNS = 40;
  { what the program below ends with }
  LAST = 'the program ended';
  STATUS = 3;
  AGENTS = 6;

{ the program that is checked: it ends as soon as one agent has reported. AEndless agents run on, and the others leave }
procedure RunAgents(AEndless: Integer);
var Path: string; Source: TStringList; I: Integer; Outcome: TGocciaT262Outcome;
begin
  Path := UniqueTempFileName('goccia-agents-at-exit-');
  Source := TStringList.Create;
  try
    for I := 1 to AEndless do
      Source.Add('GocciaHost.agent.start(`let kept = []; for (;;) kept = [kept.length, {}];`);');
    for I := AEndless + 1 to AGENTS do
      Source.Add('GocciaHost.agent.start(`$262.agent.report("one"); $262.agent.leaving();`);');
    Source.Add('while (GocciaHost.agent.getReport() === null) GocciaHost.agent.sleep(1);');
    Source.SaveToFile(Path);
    InitTest262Engine(False);
    Outcome := RunTest262Case([], Path, False, False);
    DoneTest262Engine;
  finally
    Source.Free;
    DeleteFile(Path);
  end;
  if Outcome.Kind = 'ok' then WriteLn(LAST) else WriteLn(Outcome.Kind, ' ', Outcome.Name, ' ', Outcome.Message);
  ExitCode := STATUS;
end;

procedure CheckEnds(const AWhat, AEndless: string);
var P: TProcess; Printed: TStringList; I: Integer;
begin
  for I := 1 to RUNS do
  begin
    P := TProcess.Create(nil);
    Printed := TStringList.Create;
    try
      P.Executable := AnsiString(ParamStr(0));
      P.Parameters.Add(AnsiString(AEndless));
      P.Options := [poUsePipes, poStderrToOutPut];
      P.Execute;
      { (at its end, once every process that could write is gone) }
      Printed.LoadFromStream(P.Output);
      P.WaitOnExit;
      if (P.ExitStatus <> STATUS) or (Trim(Printed.Text) <> LAST) then
        raise Exception.CreateFmt('%s, run %d: exit status %d, printed "%s"', [AWhat, I, P.ExitStatus, Trim(Printed.Text)]);
    finally
      Printed.Free;
      P.Free;
    end;
  end;
end;

begin
  try
    if ParamCount > 0 then RunAgents(StrToInt(ParamStr(1)))
    else
    begin
      CheckEnds('agents that are on their way out', '0');
      CheckEnds('agents that run on', IntToStr(AGENTS div 2));
      WriteLn('Agents at exit: passed');
    end;
  except
    on E: Exception do
    begin
      WriteLn('Agents at exit: ', E.Message);
      ExitCode := 1;
    end;
  end;
end.
