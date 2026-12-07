program IntrinsicsTenuredTest;

{ An engine's intrinsics, its host's globals and a new realm's are old before any script runs: no registered root
  (AddRoot: MapIterNextFn and the rest) points into the nursery after set-up. A young intrinsic moved at the script's
  first minor collection, so a native that had copied one into a local before an allocation went on with a
  forwarding cell (`iterator.next is not a function` from a for-of over a Map, seen with a native of a research
  branch that kept MapIterNextFn in a local). --gc-stress could not see it: it collects during set-up, so its runs
  always started with old intrinsics. This test sets up without GCStress, as an ordinary run does, and checks the
  roots and the nursery after each set-up; those checks are the guard. Its last stage shows what they guard
  against: it does what such a native did, copying every registered root into a local and having the next
  allocation collect (GCStressAt 1, the script's first collection), and counts the copies left at a moved cell; it
  fails only where a check before it has. }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.VM;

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

{ copies every registered root into a local, has the next allocation run a minor collection, and counts the copies
  that no longer point where their root does: what a native that kept one across an allocation would have used }
procedure CopiesSurviveFirstCollection;
var Copies: array of TValue; I, Moved, Minors: Integer;
begin
  SetLength(Copies, ExtraRootCount);
  for I := 0 to ExtraRootCount - 1 do Copies[I] := ExtraRoots[I]^;
  Minors := GCMinorCount;
  GCStressAt := 1;
  GCStress := True;
  try
    NewPlainObject(VNull, 0);
  finally
    GCStress := False;
    GCStressAt := 0;
  end;
  if GCMinorCount = Minors then
  begin
    WriteLn(ErrOutput, 'FAIL no collection ran at the allocation after the copies');
    Failed := True;
    Exit;
  end;
  Moved := 0;
  for I := 0 to High(Copies) do
    if IsPtr(Copies[I]) and (PtrOf(Copies[I]) <> PtrOf(ExtraRoots[I]^)) then Inc(Moved);
  if Moved > 0 then
  begin
    WriteLn(ErrOutput, 'FAIL ', Moved, ' of ', Length(Copies), ' copies of registered roots were left at a moved cell ',
      'by the script''s first collection');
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
  Err: UnicodeString;
  Realm: Integer;
begin
  Failed := False;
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
    { (the host's realm hook, CLIRealmInit, runs after the realm's intrinsics and their collection; it only deletes
      globals, so the nursery stays empty: a hook that allocates fails here, and needs a collection of its own) }
    NurseryEmpty('a new realm''s set-up');
    if RealmYoung < 0 then
    begin
      WriteLn(ErrOutput, 'FAIL a new realm did not run its set-up');
      Failed := True;
    end;

    CopiesSurviveFirstCollection;
  finally
    Engine.Free;
  end;
  if Failed then Halt(1);
  WriteLn('ok   intrinsics, host globals and a new realm''s intrinsics are old after set-up, and a local copy of each survives the first collection');
end.
