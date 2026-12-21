program MapSetIterFirstCollectionTest;

{ A Map's or Set's iterator record made directly (GetIteratorRec through MapSetIterHook) when its allocation runs
  the engine's first collection. The intrinsic next of the iterator prototype is still young then: the collection
  moves it, and the record must hold where it went (what the rooted MapIterNextFn / SetIterNextFn hold), not the
  address it had before the allocation, which then holds only a forwarding cell. A script cannot choose which
  allocation collects first, so each case starts a fresh engine (the default nursery, no collection yet), makes the
  collection from a script, and steps GCStress on around GetIteratorRec alone. }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes,
  SysUtils,
  Goccia.Core,
  Goccia.VM,
  Goccia.Embed,
  Goccia.HostAPI;

var
  Failed: Boolean;

procedure Check(const Kind, Source: UnicodeString; IsSet: Boolean);
var
  Engine: TGocciaEngine;
  R: TGocciaRunResult;
  V, It, NextM, Want: TValue;
  Ok: Boolean;
begin
  Engine := TGocciaEngine.Create;
  try
    R := Engine.Run('/' + Kind + '.js', Source);
    if not R.Ok then
    begin
      WriteLn(ErrOutput, 'FAIL ', Kind, ': ', R.ErrorMessage);
      Failed := True;
      Exit;
    end;
    if not GetV(GlobalObj, AtomOf('collection'), V) or not IsObject(V) then
    begin
      WriteLn(ErrOutput, 'FAIL ', Kind, ': globalThis.collection is missing');
      Failed := True;
      Exit;
    end;
    if IsSet then Want := SetIterNextFn else Want := MapIterNextFn;
    { the case only means something while the intrinsic next has not been collected yet }
    if not GCIsYoung(PtrOf(Want)) then
    begin
      WriteLn(ErrOutput, 'FAIL ', Kind, ': the intrinsic next is already old (', GCMinorCount,
        ' collections before the step): the case no longer tests the first one');
      Failed := True;
      Exit;
    end;
    GCStress := True;
    try
      Ok := GetIteratorRec(V, It, NextM);
    finally
      GCStress := False;
    end;
    if IsSet then Want := SetIterNextFn else Want := MapIterNextFn;
    if not Ok or (NextM <> Want) or not IsCallable(NextM) then
    begin
      WriteLn(ErrOutput, 'FAIL ', Kind, ': the record''s next is ', HexStr(Int64(NextM), 16), ', the intrinsic is at ',
        HexStr(Int64(Want), 16));
      Failed := True;
    end;
  finally
    Engine.Free;
  end;
end;

begin
  Failed := False;
  Check('map', 'globalThis.collection = new Map([["a", 1], ["b", 2]]);', False);
  Check('set', 'globalThis.collection = new Set([1, 2]);', True);
  if Failed then Halt(1);
  WriteLn('ok   a Map''s and a Set''s iterator record hold the intrinsic next moved by the first collection');
end.
