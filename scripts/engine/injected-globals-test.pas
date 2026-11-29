program InjectedGlobalsTest;

{ A thread that runs engine after engine, each with host-injected globals (Goccia.VM's InjectGlobalBinding), keeps the
  heap flat: the list of the names a host injected belongs to the engine and goes with it. Within one engine a host may
  inject a name again, which replaces its value, and in the next engine injecting a name that engine's script declared
  with let is still the TypeError for overriding a global, which leaves the binding as it was, whatever an earlier engine
  injected. Prints "Injected
  globals: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.VM;

const
  WARM_UP = 10;
  ENGINES = 100;
  NAMES_PER_ENGINE = 64;
  { what the heap may move by over ENGINES engines once warm: the allocator's own slack, not a per-engine cost (a
    list kept across engines grows by a pointer per name per engine, 50 KiB here) }
  MAX_GROWTH = 8 * 1024;

procedure Check(ACondition: Boolean; const AMessage: UnicodeString);
begin
  if not ACondition then raise Exception.Create(AMessage);
end;

function NewEngine: TGocciaEngine;
var
  Err: UnicodeString;
begin
  Result := TGocciaEngine.Create;
  Result.SourceKind := gskScript;
  Result.ExposeTimers := False;
  Check(Result.PrepareHost(Err), 'prepare: ' + Err);
end;

procedure RunOne(I: Integer);
var
  E: TGocciaEngine;
  R: TGocciaRunResult;
  N: Integer;
begin
  E := NewEngine;
  try
    for N := 0 to NAMES_PER_ENGINE - 1 do
      Check(InjectGlobalBinding('host' + IntToStr(N), MkInt(I + N)), 'inject host' + IntToStr(N));
    R := E.Run('/main.js', 'if (host0 + host' + IntToStr(NAMES_PER_ENGINE - 1) + ' !== ' +
      IntToStr(2 * I + NAMES_PER_ENGINE - 1) + ') throw new Error("injected values");');
    Check(R.Ok, 'run ' + IntToStr(I) + ': ' + R.ErrorMessage);
  finally
    E.Free;
  end;
end;

procedure HeapStaysFlat;
var
  I: Integer;
  Before, After: PtrInt;
begin
  for I := 1 to WARM_UP do RunOne(I);
  Before := GetFPCHeapStatus.CurrHeapUsed;
  for I := 1 to ENGINES do RunOne(I);
  After := GetFPCHeapStatus.CurrHeapUsed;
  Check(After - Before <= MAX_GROWTH, 'the heap grew by ' + IntToStr(After - Before) + ' bytes over ' +
    IntToStr(ENGINES) + ' engines that each injected ' + IntToStr(NAMES_PER_ENGINE) + ' globals');
end;

procedure EarlierInjectionDoesNotCarryOver;
var
  E: TGocciaEngine;
  R: TGocciaRunResult;
  ErrName: TValue;
begin
  E := NewEngine;
  try
    Check(InjectGlobalBinding('carried', MkInt(1)), 'first engine injects');
    { injecting the same name again in the same engine replaces its value }
    Check(InjectGlobalBinding('carried', MkInt(2)), 'first engine injects again');
    R := E.Run('/main.js', 'if (carried !== 2) throw new Error("carried is " + carried);');
    Check(R.Ok, 'the second injection replaces the value: ' + R.ErrorMessage);
  finally
    E.Free;
  end;
  E := NewEngine;
  try
    R := E.Run('/main.js', 'let carried = 3;');
    Check(R.Ok, 'second engine declares: ' + R.ErrorMessage);
    Check(not InjectGlobalBinding('carried', MkInt(4)),
      'the second engine let a host override its script''s let binding, injected only by the first engine');
    ErrName := VUndefined;
    Check(IsObject(Pending) and GetV(Pending, AtomOf('name'), ErrName) and IsString(ErrName) and
      (StrToUnicode(StrOf(ErrName)) = 'TypeError'), 'the refused injection left no TypeError');
    Pending := VUndefined;
    R := E.Run('/main.js', 'if (carried !== 3) throw new Error("carried is " + carried);');
    Check(R.Ok, 'the refused injection changed the binding: ' + R.ErrorMessage);
  finally
    E.Free;
  end;
end;

begin
  try
    HeapStaysFlat;
    EarlierInjectionDoesNotCarryOver;
    WriteLn('Injected globals: passed');
  except
    on Ex: Exception do
    begin
      WriteLn('Injected globals: FAILED: ', Ex.Message);
      Halt(1);
    end;
  end;
end.
