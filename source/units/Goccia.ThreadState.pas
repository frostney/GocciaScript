{ Registry of a thread's engine state: every threadvar of the engine's units, by its offset from this unit's anchor
  and its size.

  Each unit that declares threadvars includes its generated <Unit>.ThreadState.inc in its initialization section
  (scripts/generate-thread-state.ts writes them; CI fails on a stale or missing one), which registers each of them
  with ThreadStateAdd. A threadvar that belongs to the thread rather than to its engine (set before an engine
  exists, or kept across the thread's engines) is marked `thread-owned` where it is declared and is not registered.

  Offsets are taken on the main thread during unit initialization: a program's threadvars are one block per thread
  (FPC's threadvar block, or the module's ELF TLS block), laid out the same way in every thread, so a threadvar's
  address on any thread is ThreadStateBase plus its offset. An engine image (Goccia.Clone, ADR 0274) saves these
  ranges after an engine is set up and writes them into the thread that receives a clone.

  Threading contract: ThreadStateAdd runs only from unit initialization sections (the main thread, before the
  program starts any thread); the list is read-only afterwards. }

unit Goccia.ThreadState;

{$I Goccia.inc}

interface

type
  TThreadStateVar = record
    Offset: PtrInt;
    Size: PtrInt;
    Name: string;
  end;

{ registers a threadvar of the calling unit (its generated include, from its initialization section). V is untyped so a
  procedural threadvar registers its own address in every mode (`@Hook` in Delphi mode is the procedure it holds) }
procedure ThreadStateAdd(var V; ASize: PtrInt; const AName: string);
{ the registered threadvars, in registration order }
function ThreadStateCount: Integer;
function ThreadStateAt(I: Integer): TThreadStateVar;
{ the address the offsets count from, on the calling thread }
function ThreadStateBase: PByte;
{ the registered threadvar holding the calling thread's address P, or -1 }
function ThreadStateFind(P: Pointer): Integer;
{ whether an engine was built on, or cloned into, the calling thread since it started: its threadvars then hold what
  that engine's teardown left (Goccia.ThreadCleanupRegistry's cleanups release it) }
function ThreadHadEngine: Boolean;
procedure MarkThreadHadEngine;

implementation

threadvar
  { thread-owned: the anchor every offset counts from }
  Anchor: Byte;
  { thread-owned: ThreadHadEngine, kept across the thread's engines }
  HadEngine: Boolean;

var
  Vars: array of TThreadStateVar;
  VarCount: Integer;

procedure ThreadStateAdd(var V; ASize: PtrInt; const AName: string);
var P: Pointer;
begin
  P := @V;
  if VarCount = Length(Vars) then SetLength(Vars, VarCount * 2 + 64);
  Vars[VarCount].Offset := PtrInt(PtrUInt(P)) - PtrInt(PtrUInt(@Anchor));
  Vars[VarCount].Size := ASize;
  Vars[VarCount].Name := AName;
  Inc(VarCount);
end;

function ThreadStateCount: Integer;
begin
  Result := VarCount;
end;

function ThreadStateAt(I: Integer): TThreadStateVar;
begin
  Result := Vars[I];
end;

function ThreadStateBase: PByte;
begin
  Result := @Anchor;
end;

function ThreadStateFind(P: Pointer): Integer;
var Off: PtrInt; I: Integer;
begin
  Off := PtrInt(PtrUInt(P)) - PtrInt(PtrUInt(@Anchor));
  for I := 0 to VarCount - 1 do
    if (Off >= Vars[I].Offset) and (Off < Vars[I].Offset + Vars[I].Size) then Exit(I);
  Result := -1;
end;

function ThreadHadEngine: Boolean;
begin
  Result := HadEngine;
end;

procedure MarkThreadHadEngine;
begin
  HadEngine := True;
end;

end.
