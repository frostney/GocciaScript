# Several Engines on One Thread

<!-- search: more than one engine per thread, second engine, multiple engines, plugins, switch engine, nested engines -->
*For Pascal hosts that make more than one engine on the same thread, such as one for each plug-in or tenant.*

## Executive Summary

- **Any number, in any order** — A thread can make and free as many engines as it likes, and each is called as if it were alone. They share the thread, and what the process keeps for all of them
- **No switching by hand** — A call on an engine makes it the thread's current one, also from inside another engine's call
- **One engine costs nothing extra** — With several, changing the engine takes less than a microsecond
- **Refused, not mixed up** — An engine that is inside a call cannot be freed or run again from further inside, and another engine's value is refused

An engine stays on the thread that made it ([Threading](embedding.md#threading)); [ADR 0387](adr/0387-a-thread-holds-several-engines-and-a-call-makes-its-own-current.md) has the mechanism and the measurements.

## Calling One Engine from Another

A host function of one engine may use another. This one evaluates its argument in the engine that was given as its data, whose `ResultForm` is `grfString`:

```pascal
procedure Ask(const AValues: IGocciaValues; AData: Pointer; const AThis: TGocciaHandle;
  const AArgs: array of TGocciaHandle; var AResult: TGocciaHandle);
var
  Answer: TGocciaRunResult;
begin
  Answer := TGocciaEngine(AData).Run('ask.js', AValues.ToText(AArgs[0]));
  if not Answer.Ok then
    AValues.ThrowError('Error', Answer.ErrorMessage);
  AResult := AValues.NewString(Answer.ResultText);
end;
```

The inner call gives the thread back as it ends, however it ends. A call from outside every engine leaves its engine current, so the next one on the same engine changes nothing. A host that calls two engines alternately in a tight loop pays for a change at each call: group the calls of each engine, or make them in one function.

## Values and Errors

- **Values stay apart.** A handle belongs to its engine, and another engine's `Values` refuses it (`gvsOtherEngine`). Pass text, numbers, bytes or JSON between them.
- **A script's error** in the inner engine is a failed `TGocciaRunResult`, or an exception of the host's from `Values`. When a host function or `OnConsole` lets that exception pass, the outer engine's script gets an ordinary `Error` with its message.
- **An exception of the host's own** ends the scripts of both engines.

## Limits and Stops

Each engine has its own [limits](embedding.md#execution-limits), and a stop request, an instruction count and a full heap never reach another engine. Only the engines of [nested sandbox runs](sandbox-host.md#nested-runs) share their caller's. One thing counts for all: the blocks of `SharedArrayBuffer`s are the process's, so those that one engine holds count against the memory limit of every other, on this thread or another ([Garbage Collector](garbage-collector.md#threading-model)). A deadline is the clock's: the outer engine's passes while an inner one runs, and ends the outer one once that goes on, never the inner one. A host that wants both to end by the same time sets the inner engine's `TimeoutMs` to what is left, `LimitRemainingMs` (`Goccia.VM`), before the inner call. `Inner.FollowStop(RunAbortSignal)` (`Goccia.VM`), called inside the outer engine's call, makes a stop request for the outer entry stop the inner engine's entries, set-up steps and uses of its `Values` too, but not `RunTests` or `RunBenchmarks`. `Inner.FollowStop(nil)` ends that.

Engines that call each other share the native stack that they run on, so without an end they get a `RangeError`, as a function that calls itself does. A call from a coroutine or a fiber has [that stack](embedding.md#threading).

## What Is Refused

- **Freeing an engine that is inside a call**, and beginning an entry of it (`Run`, `Start`, `RunPending` and the others) from further inside. Calling one of its functions through its `Values` works.
- **`MakeCurrent` inside another engine's call.** The outer engine's code would go on with the wrong engine. Inside a call of the same engine that runs on another stack it is refused too, and so is every use on a [stack without a known end](embedding.md#threading), but for `Free`.
- **`SetSandbox` on a thread that has an engine.** `Engine.Sandbox` gives an engine its [files in memory](sandbox-host.md) before its host is prepared.

## Code That Uses the Engine's Units

`Engine.MakeCurrent` makes an engine the current one for code that does not go through `TGocciaEngine` or `Values`. Call it before a routine of [Raw Engine Values](raw-values.md), and before a hook that belongs to the current engine, such as `SetFileReadHook`. `Engine.Within(Method)` calls a method with the engine as the current one, inside another engine's call too. A hook of that kind that is set before `Create` reaches the thread's first engine only: beside others, set it after `Create`.

## The End

Free every engine on its thread before the thread ends. The memory of one that is left stays until the process ends. A thread that the host made then calls `RunThreadvarCleanups` (`Goccia.ThreadCleanupRegistry`) as its last act, which gives back what the engine's units keep for the thread, such as the memory of its last engine from a template.
