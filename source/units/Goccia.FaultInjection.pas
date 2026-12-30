unit Goccia.FaultInjection;

{ Real engine faults on request, for the tests of how every application stops
  on one (scripts/test-engine-faults.ts, docs/adr/0201-every-application-stops-on-an-engine-fault.md).

  Only a build with -dGOCCIA_FAULT_INJECTION has any of this: the CI's fault
  build sets it with the entries of lwpt.toml whose names end in -faults
  and with goccia-fault-injection, the shared library,

      lwpt build --mode release runner-faults ...

  which write build/GocciaRunnerFaultInjection and so on. No shipped target
  sets the define, so a shipped binary has neither the guest global nor the
  environment variable below, and the fault job checks that the plain binaries
  carry neither name.

  Two ways to ask for a fault:

    __gocciaInjectFault(kind)    a global every realm of an injection build
                                 has: faults inside the guest code calling it,
                                 on the thread running that code
    GOCCIA_FAULT_INJECTION=kind@site
                                 faults when the process reaches the named
                                 site: "startup", before an application does
                                 any work, on its main thread; "compile", when
                                 the bundler's engine compiles an entry; or
                                 "compile-entry", inside the handler that makes
                                 a failure to compile a script's entry its
                                 SyntaxError (Goccia.Eval); "thread-cleanup", as
                                 a worker thread releases its engine state;
                                 "engine-free", as a host frees an engine;
                                 "fetch-worker", as a thread of the engine's
                                 begins a request; "fetch-left", as such a
                                 thread ends whose engine is gone, and
                                 "fetch-ending", once it no longer counts as
                                 running; or
                                 "shutdown", as an application ends

  __gocciaInjectFault('kind@site') has the next arrival at the site cause it,
  once, on whichever thread arrives. The shared library has sites of its own
  (GocciaLibrary): "console-text" and "audit-text", where it copies a text for
  a callback, and "new-callback", where it makes room for one. A sandbox has
  "sandbox-strings", where it copies a list of strings that the script gave,
  such as the shell's environment; "shell", at the start of a command of the
  shell; "nested-files", where a nested run takes over its files; and
  "nested-engine", before the nested run's engine is made. The table of handles
  (Goccia.Handles) has "young-handles" and "scoped-handles", where the lists of
  that name grow.

  The kinds, each a real fault raised the way the engine's own bugs raise it:

    access-violation   a write through a nil pointer: a hardware fault the
                       platform delivers (SIGSEGV, or an access-violation SEH
                       exception on Windows) and FPC turns into EAccessViolation
    assertion          a failed Assert, compiled in here whatever the build's
                       own assertion setting: EAssertionFailed
    invalid-pointer    run-time error 204 through the RTL's internal-error path
                       (RaiseRuntimeError), as the heap manager reports a
                       pointer it does not own and as the engine's own check
                       does when a native's root bookkeeping is off
                       (Goccia.Core): EInvalidPointer
    stack-overflow     run-time error 202 the same way, the RTL's report of a
                       native stack that ran out: EStackOverflow. FPC 3.3.1 on
                       x86-64 Linux has no stack check that raises it (a real
                       overflow ends the process by SIGSEGV before any handler
                       runs), so this kind raises it the way the RTL's check
                       does where it has one
    engine-check       one of the engine's own integrity checks failing
                       (StopOnEngineCheck), which stops without raising

  and three that are no faults: "out-of-memory" raises EOutOfMemory, as an
  allocation that the system refuses does; "slow" keeps the thread for half a
  second; "mark" writes `injected mark` to the
  calling thread's stdout at once, so a test can tell that the code calling it
  ran }

{$I Goccia.inc}
{$C+}

interface

{$IFDEF GOCCIA_FAULT_INJECTION}
const
  FAULT_INJECTION_VARIABLE = 'GOCCIA_FAULT_INJECTION';

{ Raises the fault AKind names, or has the site after its "@" do so; an unknown kind is an ordinary exception, so a
  test that misspells one fails as an ordinary error instead of passing. }
procedure CauseInjectedFault(const AKind: string);

{ Causes the fault that CauseInjectedFault left for ASite, or the one GOCCIA_FAULT_INJECTION asks for when it names
  ASite; otherwise returns. }
procedure InjectFaultAt(const ASite: string);
{$ENDIF}

implementation

{$IFDEF GOCCIA_FAULT_INJECTION}
uses
  SysUtils,

  Goccia.EngineFault;

var
  { a nil pointer the optimizer cannot see through }
  GNowhere: PLongInt = nil;
  { the request that waits for its site: a test leaves one while no other thread arrives at that site }
  GWaiting: string = '';

procedure CauseInjectedFault(const AKind: string);
begin
  if Pos('@', AKind) > 0 then
    GWaiting := AKind
  else if AKind = 'access-violation' then
    GNowhere^ := 1
  else if AKind = 'assertion' then
    Assert(False, 'injected assertion')
  else if AKind = 'invalid-pointer' then
    RaiseRuntimeError(204)
  else if AKind = 'stack-overflow' then
    RaiseRuntimeError(202)
  else if AKind = 'out-of-memory' then
    raise EOutOfMemory.Create('injected')
  else if AKind = 'slow' then
    Sleep(500)
  else if AKind = 'mark' then
  begin
    WriteLn(Output, 'injected mark');
    Flush(Output);
  end
  else if AKind = 'engine-check' then
  begin
    { as an engine check writes its finding (BeginEngineCheckReport) }
    {$PUSH}{$I-}
    BeginEngineCheckReport;
    WriteLn(ErrOutput, 'injected engine check: the state it found');
    StopOnEngineCheck('injected');
    {$POP}
  end
  else
    raise Exception.CreateFmt('unknown fault kind: %s', [AKind]);
end;

procedure InjectFaultAt(const ASite: string);
var
  Kind: string;

  function Names(const ARequest: string): Boolean;
  var
    At: Integer;
  begin
    At := Pos('@', ARequest);
    Result := (At > 0) and (Copy(ARequest, At + 1, Length(ARequest)) = ASite);
    if Result then
      Kind := Copy(ARequest, 1, At - 1);
  end;

begin
  if Names(GWaiting) then
    GWaiting := ''
  else if not Names(GetEnvironmentVariable(FAULT_INJECTION_VARIABLE)) then
    Exit;
  CauseInjectedFault(Kind);
end;
{$ENDIF}

end.
