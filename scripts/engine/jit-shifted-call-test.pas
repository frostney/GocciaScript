program JitShiftedCallTest;

{ Compiled code makes f.call(t, ...args) and uncurryThis(f)(t, ...args) by moving the call's registers down a place and
  calling f. Handed back to the interpreter after that, the instruction would run a second time on the moved registers:
  the wrong this and arguments (#4001). Two things ask for a call to be handed back, and each is met here in the middle
  of such calls.

  realm: THREADS threads run compiled loops while another thread makes its first ShadowRealm, which happens once in a
    process, so the caller runs this many times. Every loop gives the right answer, and only the thread that made the
    ShadowRealm has more than one realm, there only in the engine that made it.
  floor: compiled code recurses (not in tail position, which keeps the native stack) past the native stack that is
    left for it (JitTooDeep) and makes such calls at every depth, from starts of the native stack a few bytes apart.
    Every call gives the right answer.

  Prints "JIT shifted calls: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes,
  SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.VM;

const
  THREADS = 4;
  STACK_BYTES = 1024 * 1024;
  STARTS = 24;
  { native methods the call stub computes itself where it can, one it calls, a set's and a map's as the engine's own
    scripts call them, and f.call of a function; each with the arguments that keep it from the stub's own code last }
  CALLS: array[0..5, 0..2] of UnicodeString = (
    ('const at = Function.prototype.call.bind(String.prototype.charCodeAt);', 'at("AB", 1)', '66'),
    ('const at = Function.prototype.call.bind(String.prototype.charCodeAt);', 'at("AB", 5)', 'NaN'),
    ('const lower = Function.prototype.call.bind(String.prototype.toLowerCase);', 'lower("AB")', '"ab"'),
    ('const get = Function.prototype.call.bind(Map.prototype.get), map = new Map([["a", 7]]);', 'get(map, "a")', '7'),
    ('const f = String.prototype.slice;', 'f.call("ABCD", 1, 3)', '"BC"'),
    ('const o = { x: 1 }, f = { f(a) { return this.x + a; } }.f;', 'f.call(o, 2)', '3'));

type
  TCaller = class(TThread)
  private
    FCall: Integer;
  protected
    procedure Execute; override;
  public
    Ready, Stop: Boolean;
    Problem: UnicodeString;
    constructor Create(ACall: Integer);
  end;

  TRealmMaker = class(TThread)
  protected
    procedure Execute; override;
  public
    Problem: UnicodeString;
  end;

  TDeepCaller = class(TThread)
  protected
    procedure Execute; override;
  public
    Problem: UnicodeString;
  end;

{ AProblem of the ended AThread when it has one, else the exception that ended it, else '' }
function Outcome(AThread: TThread; const AProblem: UnicodeString): UnicodeString;
begin
  Result := AProblem;
  if (Result = '') and (AThread.FatalException <> nil) then
    Result := 'a thread ended with ' + (AThread.FatalException as Exception).Message;
end;

function NewEngine: TGocciaEngine;
var
  Profile: TLangProfile;
begin
  Result := TGocciaEngine.Create;
  Profile := Result.Profile;
  Profile.ForLoop := True;
  Profile.ShadowRealm := True;
  Result.Profile := Profile;
  Result.ResultForm := grfString;
end;

{ '' when ASource gives AExpected, else what it gave }
function Mismatch(AEngine: TGocciaEngine; const ASource, AExpected: UnicodeString): UnicodeString;
var
  RunResult: TGocciaRunResult;
begin
  RunResult := AEngine.Run('shifted-call.js', ASource);
  if not RunResult.Ok then Exit(RunResult.ErrorMessage);
  if RunResult.ResultText <> AExpected then Exit('gave ' + RunResult.ResultText);
  Result := '';
end;

{ ---- another thread's first ShadowRealm ---- }

constructor TCaller.Create(ACall: Integer);
begin
  FCall := ACall;
  inherited Create(True);
end;

procedure TCaller.Execute;
var
  Engine: TGocciaEngine;
  Script: UnicodeString;
  Last: Boolean;
begin
  Engine := NewEngine;
  try
    Problem := Mismatch(Engine, CALLS[FCall, 0] + ' globalThis.go = (n) => { let bad = 0; for (let i = 0; i < n; i++) ' +
      'if (!Object.is(' + CALLS[FCall, 1] + ', ' + CALLS[FCall, 2] + ')) bad++; return bad; }; "";', '');
    Script := 'let bad = 0; for (let k = 0; k < 20; k++) bad += go(500); bad;';
    if Problem = '' then Problem := Mismatch(Engine, '{' + Script + '}', '0');
    Ready := True;
    repeat
      Last := Stop;   { one more run after the ShadowRealm was made }
      if Problem = '' then Problem := Mismatch(Engine, '{' + Script + '}', '0');
    until Last or (Problem <> '');
    if Problem <> '' then Problem := CALLS[FCall, 1] + ' ' + Problem
    else if MultiRealm then Problem := 'another thread''s ShadowRealm counts for this one';
  finally
    Engine.Free;
  end;
end;

procedure TRealmMaker.Execute;
var
  Engine, Other: TGocciaEngine;
begin
  Engine := NewEngine;
  try
    if MultiRealm then Problem := 'a new engine has more than one realm'
    else Problem := Mismatch(Engine, 'String(new ShadowRealm().evaluate("6 * 7"));', '42');
    if (Problem = '') and not MultiRealm then Problem := 'the ShadowRealm''s engine has one realm';
    { another engine of the thread, used between two uses of this one }
    Other := NewEngine;
    try
      if Problem = '' then Problem := Mismatch(Other, '6 * 7;', '42');
      if (Problem = '') and MultiRealm then Problem := 'the thread''s other engine has more than one realm';
    finally
      Other.Free;
    end;
    if Problem = '' then Problem := Mismatch(Engine, '6 * 7;', '42');
    if (Problem = '') and not MultiRealm then Problem := 'the ShadowRealm''s engine lost its realm to the other engine';
  finally
    Engine.Free;
  end;
  if (Problem = '') and MultiRealm then Problem := 'an ended engine left its realms to the thread';
end;

procedure CheckRealm;
var
  Callers: array[0..THREADS - 1] of TCaller;
  Maker: TRealmMaker;
  I: Integer;
  Problem: UnicodeString;
begin
  Randomize;
  for I := 0 to THREADS - 1 do
  begin
    { the natives of an uncurried call, whose shift and whose call were apart }
    Callers[I] := TCaller.Create(Random(4));
    Callers[I].Start;
  end;
  for I := 0 to THREADS - 1 do
    while not (Callers[I].Ready or Callers[I].Finished) do Sleep(1);
  Maker := TRealmMaker.Create(False);
  Maker.WaitFor;
  Problem := Outcome(Maker, Maker.Problem);
  Maker.Free;
  for I := 0 to THREADS - 1 do Callers[I].Stop := True;
  for I := 0 to THREADS - 1 do
  begin
    Callers[I].WaitFor;
    if Problem = '' then Problem := Outcome(Callers[I], Callers[I].Problem);
    Callers[I].Free;
  end;
  if Problem <> '' then raise Exception.Create(Problem);
end;

{ ---- the end of the native stack that is left for compiled code ---- }

{ Mismatch from ALevels small frames further down the native stack }
function MismatchBelow(ALevels: Integer; AEngine: TGocciaEngine; const ASource, AExpected: UnicodeString): UnicodeString;
begin
  if ALevels = 0 then Result := Mismatch(AEngine, ASource, AExpected)
  else Result := MismatchBelow(ALevels - 1, AEngine, ASource, AExpected);
end;

procedure TDeepCaller.Execute;
var
  Engine: TGocciaEngine;
  Call, Start: Integer;
begin
  for Call := 0 to High(CALLS) do
  begin
    Engine := NewEngine;
    try
      Problem := Mismatch(Engine, CALLS[Call, 0] + ' let bad = 0; globalThis.down = (n) => { ' +
        'if (!Object.is(' + CALLS[Call, 1] + ', ' + CALLS[Call, 2] + ')) bad++; if (n > 0) down(n - 1); return bad; };' +
        'for (let i = 0; i < 2000; i++) down(5); String(bad);', '0');
      for Start := 0 to STARTS - 1 do
        if Problem = '' then Problem := MismatchBelow(Start, Engine, 'String(down(14000));', '0');
      if Problem <> '' then Problem := CALLS[Call, 1] + ' ' + Problem;
    finally
      Engine.Free;
    end;
    if Problem <> '' then Exit;
  end;
end;

procedure CheckFloor;
var
  Deep: TDeepCaller;
  Problem: UnicodeString;
begin
  Deep := TDeepCaller.Create(True, STACK_BYTES);
  Deep.Start;
  Deep.WaitFor;
  Problem := Outcome(Deep, Deep.Problem);
  Deep.Free;
  if Problem <> '' then raise Exception.Create(Problem);
end;

begin
  try
    if ParamStr(1) <> 'floor' then CheckRealm;
    if ParamStr(1) <> 'realm' then CheckFloor;
  except
    on E: Exception do
    begin
      WriteLn(StdErr, 'JIT shifted calls: ', E.Message);
      Halt(1);
    end;
  end;
  WriteLn('JIT shifted calls: passed');
end.
