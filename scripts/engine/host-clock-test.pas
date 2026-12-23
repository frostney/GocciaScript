program HostClockTest;

{ The engine's own clock under a mocked one (goccia:timers): a provider module's time is what fake timers start at and
  what comes back after them, console.time measures on it whatever is mocked, and a clock a script left mocked ends with its engine.

  Run it: fpc -Fubuild/compiled/targets/engine -obuild/host-clock-test scripts/engine/host-clock-test.pas &&
    build/host-clock-test }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils, Goccia.Embed;

type
  TConsoleLines = class
    FText: UnicodeString;
    procedure Add(const AMethod, ALine: UnicodeString);
  end;

procedure TConsoleLines.Add(const AMethod, ALine: UnicodeString);
begin
  FText := FText + ALine + '|';
end;

procedure CheckRun(const AWhat, AHostEnvironment: string; const ASource, AExpected: UnicodeString);
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
begin
  Engine := TGocciaEngine.Create;
  try
    Engine.SourceKind := gskModule;
    Engine.ResultForm := grfString;
    Engine.HostEnvironment := UnicodeString(AHostEnvironment);
    RunResult := Engine.Run('main.mjs', ASource);
    if not RunResult.Ok then raise Exception.Create(AWhat + ': ' + string(RunResult.ErrorMessage));
    if RunResult.ResultText <> AExpected then
      raise Exception.Create(AWhat + ': ' + string(RunResult.ResultText) + ', want ' + string(AExpected));
  finally
    Engine.Free;
  end;
end;

{ the profile and a provider module are exclusive }
procedure CheckBothRefused(const APath: string);
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
begin
  Engine := TGocciaEngine.Create;
  try
    Engine.Deterministic := True;
    Engine.HostEnvironment := UnicodeString(APath);
    RunResult := Engine.Run('main.js', '1;');
    if RunResult.Ok or (RunResult.ErrorName <> 'TypeError') or
       (Pos('cannot be combined with the deterministic profile', string(RunResult.ErrorMessage)) = 0) then
      raise Exception.Create('a provider module in a deterministic engine: ' + string(RunResult.ErrorMessage));
  finally
    Engine.Free;
  end;
end;

procedure CheckProviderUnderMock;
var
  Path: string;
  Provider: TStringList;
begin
  Path := ExpandFileName(ParamStr(0)) + '.provider.mjs';
  Provider := TStringList.Create;
  try
    { half a millisecond before the epoch: whole milliseconds are the ones before the instant }
    Provider.Add('export const epochNanoseconds = () => -500000n;');
    Provider.Add('export const monotonicNanoseconds = () => 7000000n;');
    Provider.Add('export const timeZoneIdentifier = () => "UTC";');
    Provider.Add('export const random = () => 0.5;');
    Provider.SaveToFile(Path);
    CheckRun('fake timers over a provider module', Path,
      'import { advanceTimersByTime, getRealSystemTime, useFakeTimers, useRealTimers } from "goccia:timers";' +
      'const read = () => `${Date.now()} ${Temporal.Now.instant().epochNanoseconds} ${performance.now()}`;' +
      'const before = read(); useFakeTimers(); const start = read(); advanceTimersByTime(5);' +
      'const moved = `${read()} ${getRealSystemTime()}`; useRealTimers();' +
      '[before, start, moved, read()].join("|");',
      '-1 -500000 0|-1 -1000000 0|4 4000000 5 -1|-1 -500000 0');
    CheckBothRefused(Path);
  finally
    Provider.Free;
    DeleteFile(Path);
  end;
end;

procedure CheckConsoleTimeUnderMock;
var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
  Lines: TConsoleLines;
begin
  Lines := TConsoleLines.Create;
  Engine := TGocciaEngine.Create;
  try
    Engine.SourceKind := gskModule;
    Engine.Deterministic := True;
    Engine.OnConsole := Lines.Add;
    RunResult := Engine.Run('main.mjs',
      'import { advanceTimersByTime, useFakeTimers, useRealTimers } from "goccia:timers";' +
      'useFakeTimers(); advanceTimersByTime(5); console.time("over"); console.time("under");' +
      'advanceTimersByTime(5); console.timeEnd("under"); useRealTimers(); console.timeEnd("over");');
    if not RunResult.Ok then raise Exception.Create('console.time under fake timers: ' + string(RunResult.ErrorMessage));
    if Lines.FText <> 'under: 0ms|over: 0ms|' then
      raise Exception.Create('console.time under fake timers: ' + string(Lines.FText));
  finally
    Engine.Free;
    Lines.Free;
  end;
end;

procedure CheckMockEndsWithEngine;
begin
  CheckRun('mocking the clock', '',
    'import { setSystemTime, useFakeTimers } from "goccia:timers"; useFakeTimers(); setSystemTime(5);' +
    'String(Date.now());', '5');
  CheckRun('the thread''s next engine', '',
    'String(Date.now() > 1e12 && performance.timeOrigin > 1e12 && Temporal.Now.instant().epochMilliseconds > 1e12);',
    'true');
end;

begin
  try
    CheckProviderUnderMock;
    CheckConsoleTimeUnderMock;
    CheckMockEndsWithEngine;
    WriteLn('Host clock: passed');
  except
    on E: Exception do
    begin
      WriteLn('FAIL: ', E.Message);
      ExitCode := 1;
    end;
  end;
end.
