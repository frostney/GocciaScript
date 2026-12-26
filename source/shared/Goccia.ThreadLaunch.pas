unit Goccia.ThreadLaunch;

{$I Goccia.inc}

{ Starting and joining a thread that does one piece of work, such as running
  one file, also on a host without threads (GOCCIA_NO_THREADS: WASI preview 1).
  There the work runs on the calling thread when the thread is launched, to
  the end, and the join finds it finished. }

interface

uses
  Classes;

{ Starts AThread, which was created suspended. Without threads, runs its
  Execute now on the calling thread; an exception that leaves Execute ends it
  as it would end a thread (TThread keeps it in FatalException, unread), and
  a thread that frees itself when it ends (FreeOnTerminate) is freed. }
procedure LaunchThread(const AThread: TThread);
{ Waits for a thread LaunchThread started; without threads it has finished. }
procedure JoinThread(const AThread: TThread);

implementation

{$IFDEF GOCCIA_NO_THREADS}
type
  TThreadAccess = class(TThread);
{$ENDIF}

procedure LaunchThread(const AThread: TThread);
begin
  {$IFDEF GOCCIA_NO_THREADS}
  try
    TThreadAccess(AThread).Execute;
  except
    { as a thread's: nobody reads it }
  end;
  if AThread.FreeOnTerminate then
    AThread.Free;
  {$ELSE}
  AThread.Start;
  {$ENDIF}
end;

procedure JoinThread(const AThread: TThread);
begin
  {$IFNDEF GOCCIA_NO_THREADS}
  {$IFDEF UNIX}
  { the Unix RTL's TThread.WaitFor on the main thread polls CheckSynchronize in 100 ms steps until the thread has
    finished, and nothing wakes it when the thread ends, so a join there returned up to 100 ms after the thread's work
    (#2862). Waiting in 1 ms steps still runs what the thread synchronizes, and WaitFor then finds the thread finished
    and only joins it. A thread that frees itself (FreeOnTerminate) is not read after it ends: WaitFor alone guards
    that. Windows' WaitFor wakes when the thread ends, so it keeps the plain WaitFor. }
  if (GetCurrentThreadID = MainThreadID) and not AThread.FreeOnTerminate then
    while not AThread.Finished do
      CheckSynchronize(1);
  {$ENDIF}
  AThread.WaitFor;
  {$ENDIF}
end;

end.
