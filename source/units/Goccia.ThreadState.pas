{ Registry of a thread's engine state: every threadvar of the engine's units, by its offset from this unit's anchor
  and its size.

  Each unit that declares threadvars includes its generated <Unit>.ThreadState.inc in its initialization section
  (scripts/generate-thread-state.ts writes them; CI fails on a stale or missing one), which registers each of them
  with ThreadStateAdd. Three marks where a threadvar is declared sort the others:
  - `pre-engine`: the engine's, but a host may set it before the engine exists (the file source, the sandbox). It
    moves with its engine when the thread changes engine (Goccia.EngineSwitch, ADR 0387), an image never holds it and a
    clone does not clear it (ThreadStateAddContext).
  - `thread-owned`: the thread's, whichever engine it runs. Nothing saves it; it is registered by name so that a
    test can tell it from a threadvar that nobody registered (ThreadStateAddOwned).
  - `thread-scratch`, of a whole section: what a call fills for itself and no later one reads, or puts back to its
    resting value before it ends, such as the JIT's code buffer and lists, and a hint that serves whichever engine
    left it. Nothing saves it, and one engine may leave in it what another then overwrites (ThreadStateAddScratch).

  Offsets are taken on the main thread during unit initialization: a program's threadvars are one block per thread
  (FPC's threadvar block, or the module's ELF TLS block), laid out the same way in every thread, so a threadvar's
  address on any thread is ThreadStateBase plus its offset. An engine image (Goccia.Clone, ADR 0274) saves these
  ranges after an engine is set up and writes them into the thread that receives a clone.

  Threading contract: the registrations run only from unit initialization sections (the main thread, before the
  program starts any thread); the lists are read-only afterwards. }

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
{ the same for one marked `pre-engine`, `thread-owned` or `thread-scratch` }
procedure ThreadStateAddContext(var V; ASize: PtrInt; const AName: string);
procedure ThreadStateAddOwned(var V; ASize: PtrInt; const AName: string);
procedure ThreadStateAddScratch(var V; ASize: PtrInt; const AName: string);
{ the engine's threadvars, in registration order, without the `pre-engine` ones }
function ThreadStateCount: Integer;
function ThreadStateAt(I: Integer): TThreadStateVar;
{ the `pre-engine`, the `thread-owned` and the `thread-scratch` ones }
function ThreadContextVars: TArray<TThreadStateVar>;
function ThreadOwnedVars: TArray<TThreadStateVar>;
function ThreadScratchVars: TArray<TThreadStateVar>;
{ the address the offsets count from, on the calling thread }
function ThreadStateBase: PByte;
{ the engine's threadvar holding the calling thread's address P, or -1 }
function ThreadStateFind(P: Pointer): Integer;
{ whether an engine was built on, or cloned into, the calling thread since it started: its threadvars then hold what
  that engine's teardown left (Goccia.ThreadCleanupRegistry's cleanups release it) }
function ThreadHadEngine: Boolean;
procedure MarkThreadHadEngine;
{ the threadvars are as on a thread that never had an engine (Goccia.EngineSwitch cleared them) }
procedure ForgetThreadHadEngine;

implementation

threadvar
  { thread-owned: the anchor every offset counts from }
  Anchor: Byte;
  { thread-owned: ThreadHadEngine, kept across the thread's engines }
  HadEngine: Boolean;

type
  TVarList = record
    Vars: TArray<TThreadStateVar>;
    Count: Integer;
    procedure Add(P: Pointer; ASize: PtrInt; const AName: string);
    function All: TArray<TThreadStateVar>;
  end;

var
  EngineVars, ContextVars, OwnedVars, ScratchVars: TVarList;

procedure TVarList.Add(P: Pointer; ASize: PtrInt; const AName: string);
begin
  if Count = Length(Vars) then SetLength(Vars, Count * 2 + 64);
  Vars[Count].Offset := PtrInt(PtrUInt(P)) - PtrInt(PtrUInt(@Anchor));
  Vars[Count].Size := ASize;
  Vars[Count].Name := AName;
  Inc(Count);
end;

function TVarList.All: TArray<TThreadStateVar>;
begin
  Result := Copy(Vars, 0, Count);
end;

procedure ThreadStateAdd(var V; ASize: PtrInt; const AName: string);
begin
  EngineVars.Add(@V, ASize, AName);
end;

procedure ThreadStateAddContext(var V; ASize: PtrInt; const AName: string);
begin
  ContextVars.Add(@V, ASize, AName);
end;

procedure ThreadStateAddOwned(var V; ASize: PtrInt; const AName: string);
begin
  OwnedVars.Add(@V, ASize, AName);
end;

procedure ThreadStateAddScratch(var V; ASize: PtrInt; const AName: string);
begin
  ScratchVars.Add(@V, ASize, AName);
end;

function ThreadContextVars: TArray<TThreadStateVar>;
begin
  Result := ContextVars.All;
end;

function ThreadOwnedVars: TArray<TThreadStateVar>;
begin
  Result := OwnedVars.All;
end;

function ThreadScratchVars: TArray<TThreadStateVar>;
begin
  Result := ScratchVars.All;
end;

function ThreadStateCount: Integer;
begin
  Result := EngineVars.Count;
end;

function ThreadStateAt(I: Integer): TThreadStateVar;
begin
  Result := EngineVars.Vars[I];
end;

function ThreadStateBase: PByte;
begin
  Result := @Anchor;
end;

function ThreadStateFind(P: Pointer): Integer;
var Off: PtrInt; I: Integer;
begin
  Off := PtrInt(PtrUInt(P)) - PtrInt(PtrUInt(@Anchor));
  for I := 0 to EngineVars.Count - 1 do
    if (Off >= EngineVars.Vars[I].Offset) and (Off < EngineVars.Vars[I].Offset + EngineVars.Vars[I].Size) then Exit(I);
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

procedure ForgetThreadHadEngine;
begin
  HadEngine := False;
end;

initialization
  {$I Goccia.ThreadState.ThreadState.inc}

end.
