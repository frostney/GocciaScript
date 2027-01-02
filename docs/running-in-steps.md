# Running an Engine in Steps

<!-- search: game loop, GUI application, server loop, keep an engine running, long-running script -->
*For Pascal hosts with a loop of their own, such as a server, a game or a desktop application, that keep an engine and give it a little time at each turn.*

## Executive Summary

- **Three entries** — `Start` runs an entry file and `Call` calls a function, each with the promise callbacks that are ready; `RunPending` runs the rest, such as timers and `fetch` answers, a turn at a time
- **Real time** — Between these entries a timer of 300 ms fires after 300 ms, also after the host stalled. `Run` keeps its virtual clock, and so does a deterministic engine
- **Waiting** — `RunPending(TimeoutMs)` waits at most that long, and any thread can end the wait with `WakeHandle`
- **Errors and limits** — A callback that throws is reported by `RunPending` and leaves the other work in place. The engine's limits hold for each entry, and one that is spent drops the work that is left

`Run` runs an entry to its end: every timeout fires and every `fetch` is answered before it returns ([Embedding](embedding.md#running-a-script-or-a-module)). A host that has other things to do on that thread uses the entries on this page instead. They take the same [settings, limits and callbacks](embedding.md#engine-api) and return the same `TGocciaRunResult`.

## A Host's Loop

```pascal
R := Engine.Start('app.js',
  'globalThis.onOrder = (id) => { setTimeout(() => console.log("order", id), 500); return "accepted"; };');
if not R.Ok then Exit(Report(R));
Values := Engine.Values;
OnOrder := Values.GetProperty(Values.GlobalObject, 'onOrder');

while Serving do
begin
  if TakeOrder(Id) then
  begin
    Scope := Values.OpenScope;
    R := Engine.Call(OnOrder, Values.Undefined, [Values.NewNumber(Id)]);
    if not R.Ok then Report(R);
    Values.CloseScope(Scope);
  end;
  R := Engine.RunPending(20);
  if not R.Ok then Report(R);
end;
```

Every entry runs on the engine's own thread, one at a time: called from inside another one, such as from a native function, it fails as [a nested `Run`](embedding.md#running-a-script-or-a-module) does. An engine in test or benchmark mode refuses them.

| Entry | What it runs | What it returns besides the result fields |
|-------|--------------|-------------------------------------------|
| `Start(FileName, Source)`, `StartArtifact(FileName, Bytes)` | The entry, then the promise callbacks that are ready. It waits for nothing | When the entry came to its end, its completion value as `ResultForm` asks: `ResultText`, or `Value` for `grfValue` |
| `Call(F, This, Args)` | The function, then the promise callbacks that are ready | `Value`: what the function returned, or `Thrown`: the value it threw |
| `RunPending(TimeoutMs)` | One turn of the work that is left, after a wait when nothing is ready | |

`F`, `This`, `Args`, `Value` and `Thrown` are [handles](embedding.md#values). [`Values.Call`](embedding.md#making-reading-and-converting) runs the same way and raises what the function threw. A second form of `Call` takes [raw values](raw-values.md) and returns its result in its last parameter.

## What Is Left

Three fields say what an entry left. `Run` does not set them.

| Field | Meaning |
|-------|---------|
| `HasPending` | Work is left for `RunPending` |
| `NextDueMs` | The milliseconds until something is due by the clock: 0 when it is ready now, -1 when nothing has a time. The answer to a `fetch`, [the host's own work](raw-values.md#asynchronous-host-work) and [a module that comes later](late-modules.md) come without one |
| `Waiting` | A module, or a Script's imports, waits: at a top-level `await`, or for [a module the host supplies later](late-modules.md) |

Between two entries, `ReadPending` gives all three as they are then. A use of a [value](embedding.md#values) outside an entry can start a timer too, and has no result that says so.

A module may still wait when `Start` returns, also for its static imports. It goes on in the entry that settles what it waits for, and when it fails after that, the next `RunPending` returns its error with its file and line. `Waiting` without `HasPending` means that only the host can settle it, for example by a `Call` of a function the module exposed. An `Atomics.waitAsync` wait without a timeout counts as such until something notifies it. `RunPending` then returns at once, and does not fail as `Run` does.

## Waiting for Work

`RunPending(TimeoutMs)` first looks at what is ready. When nothing is, it waits until something is, at most `TimeoutMs` milliseconds: 0 waits not at all, a negative number sets no bound. When no work is left it returns without waiting. It then runs one turn: what was ready when the turn began, each callback followed by the promise callbacks it brought. What those callbacks start waits for the next turn, so a timer that always starts another one cannot keep a turn from ending. A host that wants to be done with everything calls it until `HasPending` is False.

To end a wait early, for example because an order came in, take `Engine.WakeHandle` on the engine's thread and call its `Wake` from any other:

```pascal
FWake := Engine.WakeHandle;      // on the engine's thread, once
...
FWake.Wake;                      // on any thread
```

A wake ends the wait that is under way, or the next one when none is, so it is never lost. A `RunPending` that has something to run at once does not wait and leaves the wake for the next one. The handle may be kept and used after the engine was freed. Besides waking, another thread may only [release a handle](embedding.md#handles-on-other-threads) or [stop an entry](embedding.md#aborting-a-run-from-another-thread): `CaptureAbortHandle` works for `Start`, `Call` and `RunPending` as for `Run`, and the request ends a wait too.

## Timers

While a host runs an engine in steps, its timers follow the system's monotonic clock:

- A timer fires in the first turn after its time, never before it. After the host stalled, the timers that came due fire in the order of their times.
- An interval that missed several of its times fires once, and is next due one period after that.
- [The timer limit](errors.md#the-timer-limit) is `Run`'s alone, since time passes between turns.
- What the script reads from `Date` and `performance.now()` is unchanged. A [host environment](host-environment.md) that supplies its own clock does not move the timers.

`Run` on the same engine runs what the steps left to its end, on the virtual clock, waiting modules and Scripts included, and an error among it fails that run, also one that `RunPending` had yet to return. An entry of an earlier step that nothing is left to settle goes on waiting, and does not fail a run that is not its own. Steps after it are in real time again.

**A deterministic engine** (`Deterministic`) has no real time. Its virtual clock stands still between entries, and `RunPending(TimeoutMs)` moves it by `TimeoutMs` instead of waiting, at most to the next timer. A host that passes `NextDueMs` fires one time after another, the same on every machine. While a `fetch`, the host's own work or an `Atomics.waitAsync` wait with a timeout is under way the clock stands still, as in `Run`, and `RunPending` waits for it in real time. It does the same for a promise of [`NewPromise`](embedding.md#promises-and-pointers), which `Run` does not wait for. A `fetch` that [a function answers](embedding.md#a-function-that-answers) does not stop it, since that function may use timers itself.

## Errors

An entry that throws, and a function that throws, fail their own call, and all other work stays.

What a callback throws has no call to fail. `RunPending` returns it, with `Ok` False and `Aborted` `gaNone`, and the engine goes on: the callbacks that had not run yet stay for the next turn. This includes the promise callbacks that `Start` and `Call` ran: their own result is `Ok`, `HasPending` says that something is left, and the next `RunPending` returns the error. It returns one error at a time.

With `FailOnUnhandledRejection`, a promise rejected with no handler is returned the same way. A host that sets `OnUnhandledRejection` is told of each instead, once the ready promise callbacks have run. Neither happens for a promise that the host holds as a handle, such as the result of a call, until it lets go of it without having asked [what became of it](embedding.md#promises-and-pointers). `HasPending` is then True: the next entry of any kind tells `OnUnhandledRejection`, unless it is a `RunPending` that returns an older error first, and with `FailOnUnhandledRejection` the next `RunPending` or `Run` returns it. Without either, such rejections are dropped.

## Limits

[The limits](embedding.md#execution-limits) are set as for `Run` and hold for each entry anew: `TimeoutMs` and `MaxInstructions` bound one `Start`, one `Call` or one turn, with the promise callbacks it runs. The time that `RunPending` waits is not counted, nor is it charged as instructions. A wait in which the host's own `Pump` runs script, such as the `then` getter of a result it delivers, is counted as a whole. A globals module, a data file, a config and a manifest that the host loads between steps are held to them too, as every set-up step is ([ADR 0367](adr/0367-every-step-before-the-entry-runs-under-the-runs-limits.md)). A step that evaluates a module, a globals module or a JavaScript or TypeScript manifest, whether an option or a config names it, also runs the promise callbacks that are left, as a module's evaluation does; a data file, a data manifest and a `--global` value run none.

When a limit or a stop request ends an entry, `Aborted` says which, and the engine drops all the work that is left, that of earlier steps included, as [after a run](embedding.md#execution-limits). The engine itself stays usable. An entry that was stopped before it began made nothing, so it leaves the work as it was. [An exception of the host's](embedding.md#error-handling) ends only the code it went through: the other work stays, and a module that it ended no longer waits. After an `EOutOfMemory`, the requests that [the function for `fetch`](embedding.md#a-function-that-answers) has not answered yet fail, because the code that ended may have been about to answer them.

A `fetch` may take longer than the entry that started it, and `TimeoutMs` does not end it. Give it an `AbortSignal.timeout` to bound it.

[ADR 0359](adr/0359-pending-work-in-steps.md) has the reasons.
