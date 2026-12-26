# A host runs an engine's pending work in steps, with timers in real time

**Date:** 2026-12-25
**Area:** `engine`, `runtime`, `embedding`
**Refines:** [ADR 0113](0113-deterministic-virtual-timer-queue.md)'s "No timer ever waits on wall time", which now
holds for a run and a deterministic engine; [ADR 0195](0195-the-event-loop-pumps-embedder-host-work-in-bounded-turns.md),
whose bounded waits the new wait uses for the embedder's work; and
[ADR 0347](0347-a-run-fires-at-most-10-000-of-the-virtual-timers-started-since-its-first.md), whose budget is a
run's alone. Their other decisions stand.
**Related:** [Running an engine in steps](../running-in-steps.md),
[ADR 0198](0198-an-abort-handle-belongs-to-the-next-run.md),
[ADR 0321](0321-an-import-waits-for-a-module-its-provider-supplies-later.md),
[#3515](https://github.com/frostney/GocciaScript/issues/3515), [#823](https://github.com/frostney/GocciaScript/issues/823)

## Context

`TGocciaEngine.Run` ends when nothing is left to do: it fires every timer on a virtual clock and waits for every `fetch`
without a bound. That is right for a script that is run once. A host with a loop of its own, such as a server or a
desktop application, cannot give its thread away for that long, and its timers have to fire when their time has come,
not at once.

Such a host could only call a function between two runs with the VM's `CallValue`. No limit and no abort handle stopped
that call, its promise callbacks did not run until the next run, and a module that still waited at a top-level `await`
when a run ended failed.

## Decision

Johannes agreed on 2026-12-25 to the shape of it ("Agreed"): the engine stays on the host's thread and only a wake, a
stop and a release may come from another one; each entry runs the promise callbacks that are ready, and a pending-work
call with a timeout does the rest, with timers in real time; a callback's uncaught error is returned and other work
stays; and `Run` keeps what it does.

- **Three entries beside `Run`.** `Start` runs an entry file and `Call` a function, each with the ready promise
  callbacks. `RunPending(TimeoutMs)` waits until something is ready, at most that long, and runs one turn. Each result
  says whether work is left, when the next is due and whether a module still waits.
- **One way in.** Runs, calls and steps enter through one scope (`TGocciaEngine.Enter`). It refuses an entry inside
  another one, takes the abort handle, arms the limits and applies the engine's settings, and puts the host's
  floating-point settings back whatever happens. `Create` still masks the exceptions on the thread that makes the
  engine, because a host's own natives may calculate outside an entry. An exception that a host's callback lets out
  goes on to the host through the same scope, which ends the calls it left, so no later entry goes on with them.
- **Two clocks, one queue.** The timers keep one queue and one time in it. During a run that time jumps to the next
  timer, as before. From the first step on, it is the monotonic clock plus an offset, so it goes on from where a run
  left it, and it stands still again for the next run. It is the system's clock even when a host environment supplies
  the script's: the host environment says what a script reads, not when its timers fire. A deterministic engine has no
  real time, so a step moves its virtual clock by the timeout it was given, at most to the next timer. As in a run,
  that clock stands still while a fetch, the embedder's work or an `Atomics.waitAsync` wait with a timeout is under
  way, so the order of what fires does not depend on how long they take. A wait without a timeout does not hold it,
  because what notifies it may be one of the timers.
- **A turn is finite.** What it runs is settled before the first of the script's callbacks: the finished fetches, async
  waits and host work are delivered, and the fetch tasks and the timers that are due and waiting are noted. Then the
  promise callbacks, the fetch tasks, at most 100 finalization callbacks and the timers run, each followed by its
  promise callbacks. What they start waits for the next turn. A timer that always starts
  another one therefore ends no turn late, and the budget of 10,000 timers, which bounds a run in which no time
  passes, is not needed and does not apply.
- **After a stall** the due timers fire in the order of their times. An interval that missed one or more of its times
  fires once and is next due a period later, so a stall is not followed by a burst.
- **One event wakes the wait.** A finished fetch, a notified `Atomics.waitAsync` wait, a stop request and the host's
  `IGocciaWakeHandle` all set it. Only an entry that would wait takes a wake, so one that comes at any other time is
  kept for the next wait. Work of the embedder's that only its own `Pump` can wait for is pumped 10 ms at a time, as
  in a run.
- **Errors.** A callback that throws ends itself alone. `RunPending` returns its error, one for each call, also when
  `Start` or `Call` ran the callback: their own result is that of the code the host asked for. A `Run` that comes before
  that `RunPending` fails with it, because it takes over the work that is left. With
  `FailOnUnhandledRejection` a rejection without a handler is returned the same way, once the promise callbacks that an
  error kept from running have had their chance to handle it. A `Start` or `Call` that throws
  leaves all other work too, as does a globals module that fails to load between two steps. A limit or a stop request
  drops everything that is left, as after a run, because an aborted script must not run again. Without
  `FailOnUnhandledRejection` each entry ends by forgetting the rejections it left, `Run` included, so that an engine
  that is kept does not collect them.
- **Limits.** They hold for each entry anew. The time limit stands still while a step waits, because it bounds the
  script and not the host's idle time, and looking at the timers is not charged to the instruction limit. A wait in
  which the embedder's `Pump` runs script, as the `then` getter of a result it delivers, is on the limit as a whole,
  because nothing tells the script's part of it from the rest. A native
  function that a step calls last is measured too, because nothing of the script runs after it to notice the time. A
  request that a step started has no deadline from it, so a `fetch` can outlive the call that made it.

## Alternatives

- **`Run` with a timeout.** One entry would then have two meanings for its timers, errors and waiting modules, and the
  command-line programs need the present one.
- **A thread of the engine's own.** The host's natives would then run on a thread it did not choose, and every value
  would have to cross threads.
- **Run every due timer until none is left.** A chain of zero-delay timers would never give the thread back.
- **Give a callback's error to the entry that ran it.** The host could not tell a call that failed from one that
  succeeded and whose callback failed.

## Consequences

- A script's timers fire at real times in a host that steps and at virtual ones in `Run`. A script cannot tell which
  except by the time that passes.
- A host that never calls `RunPending` leaves timers, answers and errors waiting. `HasPending` says so.
- `fetch` has no time limit in a step unless the script gives one.
- `libgoccia`'s pending-work call builds on `RunPending`, and static imports that wait for a later module on the
  entries that wait here ([#3516](https://github.com/frostney/GocciaScript/issues/3516)).
