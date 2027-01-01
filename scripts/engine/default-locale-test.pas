program DefaultLocaleTest;

{ The default locale of a deterministic engine is en-US, and that of any other engine the machine's (#3920), whatever
  other engines the process has: taking turns on one thread, on several threads at once, one after another on a thread,
  as clones of an engine template, and as the agents of a test262 run. Run it under a machine locale that is not
  English, which is its argument:

  Run it: scripts/engine/unit-fpc.sh engine -obuild/default-locale-test scripts/engine/default-locale-test.pas &&
    LC_ALL=de_DE.UTF-8 build/default-locale-test de-DE }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils, Goccia.Embed, Goccia.Test262, TestingPascalLibrary.FileSystem;

const
  { the default of each kind of formatter, and what a call that names a locale makes of it }
  REPORT = '[new Intl.NumberFormat().resolvedOptions().locale, new Intl.DateTimeFormat().resolvedOptions().locale,' +
    ' new Intl.Collator().resolvedOptions().locale, (1234.5).toLocaleString(), 1234n.toLocaleString(),' +
    ' new Intl.NumberFormat("fr").resolvedOptions().locale].join(" ");';
  DETERMINISTIC = 'en-US en-US en-US 1,234.5 1,234 fr';

var
  Machine: UnicodeString;

procedure Check(ACondition: Boolean; const AMessage: string);
begin
  if not ACondition then raise Exception.Create(AMessage);
end;

function NewEngine(ADeterministic: Boolean): TGocciaEngine;
begin
  Result := TGocciaEngine.Create;
  Result.ResultForm := grfString;
  Result.Deterministic := ADeterministic;
end;

procedure CheckReport(AEngine: TGocciaEngine; ADeterministic: Boolean; const AWhat: string);
var R: TGocciaRunResult; Expected: UnicodeString;
begin
  if ADeterministic then Expected := DETERMINISTIC else Expected := Machine;
  R := AEngine.Run('main.js', REPORT);
  Check(R.Ok, AWhat + ': ' + string(R.ErrorMessage));
  Check(R.ResultText = Expected, AWhat + ': got "' + string(R.ResultText) + '", want "' + string(Expected) + '"');
end;

procedure CheckTurns;
var Engines: array[Boolean] of TGocciaEngine; I: Integer; Kind: Boolean;
begin
  Engines[False] := nil;
  Engines[True] := nil;
  try
    for Kind := False to True do Engines[Kind] := NewEngine(Kind);
    for I := 1 to 3 do
      for Kind := False to True do CheckReport(Engines[Kind], Kind, 'engines that take turns on a thread');
    { and one goes on after the other has ended }
    FreeAndNil(Engines[True]);
    CheckReport(Engines[False], False, 'an engine after a deterministic one ended');
  finally
    Engines[False].Free;
    Engines[True].Free;
  end;
end;

procedure CheckOneAfterAnother;
var Engine: TGocciaEngine; I: Integer;
begin
  for I := 0 to 3 do
  begin
    Engine := NewEngine(Odd(I));
    try
      CheckReport(Engine, Odd(I), 'engines one after another on a thread');
    finally
      Engine.Free;
    end;
  end;
end;

procedure CheckClones;
var Template: TGocciaEngineTemplate; Settings: TGocciaHostSettings; Engine: TGocciaEngine; Err: UnicodeString;
  FromDeterministic, Kind: Boolean;
begin
  for FromDeterministic := False to True do
  begin
    Settings := DefaultHostSettings;
    Settings.Deterministic := FromDeterministic;
    Template := TGocciaEngineTemplate.Create(Settings);
    try
      { the template's own profile, and the other one, which builds the engine instead }
      for Kind := False to True do
      begin
        Engine := Template.NewEngine;
        try
          Engine.ResultForm := grfString;
          Engine.Deterministic := Kind;
          Check(Engine.PrepareHost(Err), string(Err));
          CheckReport(Engine, Kind, 'an engine of a template');
        finally
          Engine.Free;
        end;
      end;
    finally
      Template.Free;
    end;
  end;
end;

type
  TReportThread = class(TThread)
  public
    Kind: Boolean;
    Failure: string;
    procedure Execute; override;
  end;

procedure TReportThread.Execute;
var Engine: TGocciaEngine; I: Integer;
begin
  try
    for I := 1 to 3 do
    begin
      Engine := NewEngine(Kind);
      try
        CheckReport(Engine, Kind, 'engines on threads of their own');
        CheckReport(Engine, Kind, 'engines on threads of their own, again');
      finally
        Engine.Free;
      end;
    end;
  except
    on E: Exception do Failure := E.Message;
  end;
end;

procedure CheckThreads;
var Threads: array[0..5] of TReportThread; I: Integer; Failure: string;
begin
  for I := 0 to High(Threads) do
  begin
    Threads[I] := TReportThread.Create(True);
    Threads[I].Kind := Odd(I);
  end;
  for I := 0 to High(Threads) do Threads[I].Start;
  Failure := '';
  for I := 0 to High(Threads) do
  begin
    Threads[I].WaitFor;
    if Threads[I].Failure <> '' then Failure := Threads[I].Failure;
    Threads[I].Free;
  end;
  Check(Failure = '', Failure);
end;

{ test262's agents: each runs on a thread and an engine of its own, with the default locale of the engine that started
  it. An ordinary test262 engine after a deterministic one on the thread has the machine's }
procedure CheckAgents;
const
  SCRIPT = 'GocciaHost.agent.start(`$262.agent.report(%s); $262.agent.leaving();`);' + LineEnding +
    'let report;' + LineEnding +
    'while ((report = GocciaHost.agent.getReport()) === null) GocciaHost.agent.sleep(1);' + LineEnding +
    'print(report);' + LineEnding;
var Path: string; Source: TStringList; I: Integer; Kind: Boolean; Outcome: TGocciaT262Outcome; Got, Expected: UnicodeString;
begin
  Path := UniqueTempFileName('goccia-default-locale-');
  try
    Source := TStringList.Create;
    try
      Source.Text := Format(SCRIPT, [Copy(REPORT, 1, Length(REPORT) - 1)]);
      Source.SaveToFile(Path);
    finally
      Source.Free;
    end;
    for I := 0 to 2 do
    begin
      Kind := Odd(I);
      InitTest262Engine(False);
      try
        if Kind then SetTest262Deterministic(0);
        Outcome := RunTest262Case([], Path, False, False);
        Got := Trim(Test262PrintText);
      finally
        DoneTest262Engine;
      end;
      Check(Outcome.Kind = 'ok', 'an agent: ' + string(Outcome.Kind + ' ' + Outcome.Name + ' ' + Outcome.Message));
      if Kind then Expected := DETERMINISTIC else Expected := Machine;
      Check(Got = Expected, 'an agent: got "' + string(Got) + '", want "' + string(Expected) + '"');
    end;
  finally
    DeleteFile(Path);
  end;
end;

{ what an engine without the profile prints, which has to be the machine's locale for the checks to tell the two apart }
procedure ReadMachine(const ALocale: UnicodeString);
var Engine: TGocciaEngine; R: TGocciaRunResult;
begin
  Engine := NewEngine(False);
  try
    R := Engine.Run('main.js', REPORT);
    Check(R.Ok, string(R.ErrorMessage));
    Machine := R.ResultText;
  finally
    Engine.Free;
  end;
  Check((Pos(ALocale + ' ', Machine) = 1) and (Machine <> DETERMINISTIC),
    'the machine''s locale is not ' + string(ALocale) + ': ' + string(Machine));
end;

begin
  if ParamCount < 1 then
  begin
    WriteLn('usage: default-locale-test <the locale the machine is set to>');
    Halt(2);
  end;
  try
    ReadMachine(UnicodeString(ParamStr(1)));
    CheckTurns;
    CheckOneAfterAnother;
    CheckClones;
    CheckThreads;
    CheckAgents;
    WriteLn('Default locale: passed');
  except
    on E: Exception do
    begin
      WriteLn('FAIL: ', E.Message);
      ExitCode := 1;
    end;
  end;
end.
