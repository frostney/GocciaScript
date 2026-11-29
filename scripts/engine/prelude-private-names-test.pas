program PreludePrivateNamesTest;
{ A prelude's class gets private names of its own each time it is evaluated, and the same evaluation in another realm
  gets the same ones (a built-in's internal slots, whichever realm's methods check them), also in a realm whose index
  an abandoned set-up had. Code that is not a prelude gets names of its own for each evaluation whatever its source is
  named: <stdin>, <evalScript> and the like. }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,

  Goccia.Core,
  Goccia.Embed,
  Goccia.Instructions,
  Goccia.Snapshot,
  Goccia.VM;

const
  { a factory of slots classes, as a prelude would write one for several built-ins: three classes from one class
    expression }
  PreludeSource = '(function () {' +
    '  "use strict";' +
    '  function slotsClass() {' +
    '    return class { #s; constructor(v) { this.#s = v; } static has(o) { return #s in o; } static get(o) { return o.#s; } };' +
    '  }' +
    '  return [slotsClass(), slotsClass(), slotsClass()];' +
    '})';
  { the same factory in a script }
  ScriptSource = 'const slotsClass = () => class { #s; static has(o) { return #s in o; } };' +
    'const A = slotsClass(), B = slotsClass();' +
    '[A.has(new A()), A.has(new B()), B.has(new A())].join();';

type
  EAbandonRealm = class(Exception);

var
  { the classes the prelude made in the realms CreateRealm made, read back in the first realm }
  RealmClasses: array[0..1] of TValue;
  RealmCount: Integer;
  { the next realm's set-up fails once the prelude ran: CreateRealm abandons the realm and its index is free again }
  AbandonNext: Boolean;
  EngineInit: procedure;

procedure Check(const ACondition: Boolean; const AMessage: UnicodeString);
begin
  if not ACondition then raise Exception.Create(AMessage);
end;

{ the prelude run in the running realm: its three classes }
function RunPrelude: TValue;
var
  T: PFuncTemplate;
  Err: UnicodeString;
  Clo, Fn: TValue;
begin
  Check(CompilePrelude('<private-names-prelude>', PreludeSource, T, Err), 'prelude compile: ' + Err);
  Check(MakeScriptClosure(T, Clo) and CallValue(Clo, VUndefined, nil, 0, Fn), 'prelude run');
  PushRoot(Fn);
  Check(CallValue(RootAt(TempTop - 1), VUndefined, nil, 0, Result), 'prelude call');
  PopRoots(1);
end;

{ a new realm's Init procedures: the engine's (which name themselves the next realm's again), then the prelude }
procedure RealmInitWithPrelude;
var
  Classes: TValue;
begin
  EngineInit;
  RealmInitProc := @RealmInitWithPrelude;
  Classes := RunPrelude;
  if AbandonNext then
  begin
    AbandonNext := False;
    raise EAbandonRealm.Create('the realm''s set-up fails after its prelude ran');
  end;
  RealmClasses[RealmCount] := Classes;
  Inc(RealmCount);
end;

procedure DefineGlobal(const AName: UnicodeString; AValue: TValue);
begin
  PushRoot(AValue);
  Check(DefineOwn(GlobalObj, AtomOf(AName), RootAt(TempTop - 1), pfDefault), 'define ' + AName);
  PopRoots(1);
end;

function RunText(AEngine: TGocciaEngine; const AFileName: string; const ASource: UnicodeString): UnicodeString;
var
  R: TGocciaRunResult;
begin
  R := AEngine.Run(AFileName, ASource);
  Check(R.Ok, UnicodeString(AFileName) + ': ' + R.ErrorMessage);
  Result := R.ResultText;
end;

procedure CheckPrelude;
var
  Engine: TGocciaEngine;
  R: Integer;
begin
  Engine := TGocciaEngine.Create;
  try
    Engine.ResultForm := grfString;
    AddRoot(@RealmClasses[0]);
    AddRoot(@RealmClasses[1]);
    RealmCount := 0;
    { the first realm runs the prelude twice: the second run is another evaluation of each class }
    DefineGlobal('first', RunPrelude);
    DefineGlobal('again', RunPrelude);
    EngineInit := RealmInitProc;
    RealmInitProc := @RealmInitWithPrelude;
    try
      { the second realm's first set-up is abandoned after its prelude ran; the realm made at that index again starts
        at the classes' first evaluation }
      AbandonNext := True;
      Check(not CreateRealm(R), 'an abandoned realm''s set-up reports its failure');
      Pending := VUndefined;
      Check(CreateRealm(R) and CreateRealm(R), 'CreateRealm');
    finally
      RealmInitProc := EngineInit;
    end;
    DefineGlobal('second', RealmClasses[0]);
    DefineGlobal('third', RealmClasses[1]);
    Check(RunText(Engine, 'prelude-within-realm.js',
      '{ const [A, B, C] = first, [A2] = again;' +
      '[A.has(new A(1)), A.has(new B(1)), B.has(new C(1)), C.has(new A(1)), A.has(new A2(1)), A2.has(new A(1))].join(); }') =
      'true,false,false,false,false,false',
      'each evaluation of the prelude''s class has private names of its own');
    Check(RunText(Engine, 'prelude-across-realms.js',
      '{ const [A, B, C] = first;' +
      '[second, third].map(([A1, B1, C1]) => [A.has(new A1(1)), B.has(new B1(1)), C.has(new C1(1)), A1.get(new A(7)),' +
      '  A.has(new B1(1)), B1.has(new C(1)), A1 !== A].join()).join(";"); }') =
      'true,true,true,7,false,false,true;true,true,true,7,false,false,true',
      'the same evaluation in each realm shares its private names, and only that one');
  finally
    Engine.Free;
  end;
end;

procedure CheckScripts;
const
  Names: array[0..4] of string = ('<stdin>', '<evalScript>', '<agent>', '<test262-host-eval>', 'script.js');
var
  Engine: TGocciaEngine;
  I: Integer;
begin
  for I := 0 to High(Names) do
  begin
    Engine := TGocciaEngine.Create;
    try
      Engine.ResultForm := grfString;
      Check(RunText(Engine, Names[I], ScriptSource) = 'true,false,false',
        UnicodeString(Names[I]) + ': each evaluation of a script''s class has private names of its own');
    finally
      Engine.Free;
    end;
  end;
end;

begin
  try
    CheckPrelude;
    CheckScripts;
    WriteLn('prelude private names: ok');
  except
    on E: Exception do
    begin
      WriteLn(ErrOutput, 'prelude private names: ', E.Message);
      Halt(1);
    end;
  end;
end.
