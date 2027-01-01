program ShapeTransitionsTest;

{ A shape has one transition for a key with its flags, and every later add of them takes it, so objects built the same
  way share a shape and the caches that go by it. ShapeAdd looks for the transition once, by a walk over the first 8
  and through their hash table from the 9th, and the add that follows a miss does not look again (#4140). Nothing a
  script does shows a second transition for one key: its objects only stop sharing. This adds keys with two sets of
  flags each, past each size of the table, and after every key adds all the earlier ones again. Each add has to give
  the shape the first one gave, and the transitions have to be as many as the different keys and flags. The keys are
  strings, symbols, private names and keys whose hash has not been made yet. Prints "Shape transitions: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,
  Goccia.Core,
  Goccia.Embed;

const
  { two transitions each: the hash table is made at the 9th and made again at the 33rd and at the 129th }
  KEYS = 200;

var
  Engine: TGocciaEngine;
  Err: UnicodeString;

procedure Check(ACondition: Boolean; const AMessage: UnicodeString);
begin
  if not ACondition then raise Exception.Create(AMessage);
end;

function NewKey(AKind, AIndex: Integer): PStr;
begin
  case AKind of
    0: Result := AtomOf('transition' + IntToStr(AIndex));
    1: Result := NewKeyAtom('one description', kfSymbol);
    2: Result := NewKeyAtom('#one', kfPrivate);
  else
    Result := NewKeyAtom('not hashed yet', kfSymbol);
    Result^.Hash := 0;
  end;
end;

procedure Run(AKind: Integer; const AName: UnicodeString);
var
  Root: PShape;
  Atoms: array[0..KEYS - 1] of PStr;
  Plain, Hidden: array[0..KEYS - 1] of PShape;
  I, J: Integer;
begin
  { a shape of its own, which no other key has been added to }
  Root := ShapeAdd(RootShapeFor(VNull), AtomOf('start' + IntToStr(AKind)), pfDefault);
  Check(Root^.EdgeCount = 0, AName + ': the first shape is not new');
  for I := 0 to KEYS - 1 do
  begin
    Atoms[I] := NewKey(AKind, I);
    Plain[I] := ShapeAdd(Root, Atoms[I], pfDefault);
    Hidden[I] := ShapeAdd(Root, Atoms[I], pfHidden);
    Check(Plain[I] <> Hidden[I], AName + ': two flags share a transition');
    for J := 0 to I do
      Check((ShapeAdd(Root, Atoms[J], pfDefault) = Plain[J]) and (ShapeAdd(Root, Atoms[J], pfHidden) = Hidden[J]),
        AName + ': after ' + IntToStr(I + 1) + ' keys, key ' + IntToStr(J + 1) + ' got a second transition');
    Check(Root^.EdgeCount = 2 * (I + 1), AName + ': ' + IntToStr(Root^.EdgeCount) + ' transitions for ' +
      IntToStr(I + 1) + ' keys');
  end;
end;

begin
  try
    Engine := TGocciaEngine.Create;
    try
      Check(Engine.PrepareHost(Err), 'prepare: ' + Err);
      Run(0, 'strings');
      Run(1, 'symbols');
      Run(2, 'private names');
      Run(3, 'keys without a hash');
    finally
      Engine.Free;
    end;
    WriteLn('Shape transitions: passed');
  except
    on E: Exception do
    begin
      WriteLn(ErrOutput, 'Shape transitions: failed: ', E.Message);
      Halt(1);
    end;
  end;
end.
