program IntrinsicsTenuredTest;

{ An engine's intrinsics, its host's globals and a new realm's are old before any script runs: no registered root
  (AddRoot: MapIterNextFn and the rest) points into the nursery after set-up. A young intrinsic moved at the script's
  first minor collection, so a native that had copied one into a local before an allocation went on with a
  forwarding cell (`iterator.next is not a function` from a for-of over a Map). --gc-stress could not see it: it
  collects during set-up, so its runs always started with old intrinsics. This test sets up without GCStress, as an
  ordinary run does, checks the roots, then runs for-of over Maps and Sets with GCStress on, so the script's first
  allocation is its first collection. }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.VM;

type
  TOutput = class
  public
    Text: UnicodeString;
    procedure Console(const Method, Line: UnicodeString);
  end;

procedure TOutput.Console(const Method, Line: UnicodeString);
begin
  Text := Text + Line + #10;
end;

const
  SOURCE =
    'const m = new Map([[1, "a"], [2, "b"]]);' + #10 +
    'const s = new Set([3, 4]);' + #10 +
    'let out = "";' + #10 +
    'for (const [k, v] of m) out += k + v;' + #10 +
    'for (const v of s) out += v;' + #10 +
    'for (const v of [5, 6]) out += v;' + #10 +
    'console.log(out);';

var
  Failed: Boolean;
  RealmYoung: Integer = -1;
  PrevRealmInit: procedure;

{ the registered roots that point into the nursery }
function YoungRoots(const Where: string): Integer;
var I: Integer; V: TValue;
begin
  Result := 0;
  for I := 0 to ExtraRootCount - 1 do
  begin
    V := ExtraRoots[I]^;
    if IsPtr(V) and GCIsYoung(PtrOf(V)) then Inc(Result);
  end;
  if Result > 0 then
  begin
    WriteLn(ErrOutput, 'FAIL ', Where, ': ', Result, ' of ', ExtraRootCount, ' registered roots point into the nursery');
    Failed := True;
  end;
end;

{ the cells set-up left in the nursery: none once it has tenured them }
procedure NurseryEmpty(const Where: string);
begin
  if NurseryTop <> NurseryStart then
  begin
    WriteLn(ErrOutput, 'FAIL ', Where, ' left ', NurseryTop - NurseryStart, ' bytes of cells in the nursery');
    Failed := True;
  end;
end;

{ the realm's set-up (InitIntrinsics, which a realm runs again), then the check while the new realm's values are the
  running ones }
procedure CheckedRealmInit;
begin
  PrevRealmInit;
  RealmYoung := YoungRoots('a new realm''s intrinsics');
end;

var
  Engine: TGocciaEngine;
  Output: TOutput;
  R: TGocciaRunResult;
  Err: UnicodeString;
  Realm: Integer;
begin
  Failed := False;
  Output := TOutput.Create;
  Engine := TGocciaEngine.Create;
  try
    if not IsPtr(MapIterNextFn) then
    begin
      WriteLn(ErrOutput, 'FAIL MapIterNextFn is not set after EngineInit');
      Failed := True;
    end;
    YoungRoots('the engine''s intrinsics');
    NurseryEmpty('the engine''s set-up');

    if not Engine.PrepareHost(Err) then
    begin
      WriteLn(ErrOutput, 'FAIL host set-up: ', Err);
      Failed := True;
    end;
    YoungRoots('the host''s globals');
    NurseryEmpty('the host''s set-up');

    PrevRealmInit := RealmInitProc;
    RealmInitProc := @CheckedRealmInit;
    try
      if not CreateRealm(Realm) then
      begin
        WriteLn(ErrOutput, 'FAIL CreateRealm');
        Failed := True;
      end;
    finally
      RealmInitProc := PrevRealmInit;
    end;
    { (the realm's host globals, RealmHostInit, come after its intrinsics) }
    NurseryEmpty('a new realm''s set-up');
    if RealmYoung < 0 then
    begin
      WriteLn(ErrOutput, 'FAIL a new realm did not run its set-up');
      Failed := True;
    end;

    Engine.OnConsole := Output.Console;
    GCStress := True;
    try
      R := Engine.Run('/iterators.js', SOURCE);
    finally
      GCStress := False;
    end;
    Engine.OnConsole := nil;
    if not R.Ok or (Output.Text <> '1a2b3456'#10) then
    begin
      WriteLn(ErrOutput, 'FAIL for-of under GCStress after an unstressed set-up: ', R.ErrorMessage, ' ', Output.Text);
      Failed := True;
    end;
  finally
    Engine.Free;
    Output.Free;
  end;
  if Failed then Halt(1);
  WriteLn('ok   intrinsics, host globals and a new realm''s intrinsics are old after set-up; for-of runs under GCStress');
end.
