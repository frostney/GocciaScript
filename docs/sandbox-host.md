# Running Programs over Files in Memory

<!-- search: sandbox host, virtual files in memory, run untrusted code, nested run, runScript, quota, changed files -->
*For Pascal hosts that run programs, such as generated or untrusted ones, over a filesystem in memory.*

## Executive Summary

- **A filesystem of the host's** — `TGocciaSandboxHost` (`Goccia.Sandbox.Host`) holds the files in memory. The host fills them, sets quotas and read-only paths, and gets a list of what a run changed. A program reaches no file of the machine
- **Everything on the thread that calls it** — A run, the runs its scripts start and the host's callbacks for them are all on the caller's thread, each run in an engine of its own
- **Limits and stops reach the run that executes** — The host's time and instruction limits hold for a run and all it starts together, and a stop request for a run stops what it has started
- **No command line** — The unit is the engine's; `GocciaRunner --sandbox` is one host of it

[Sandbox](sandbox.md) is about running programs with `GocciaRunner`, and [Sandbox Modules](built-ins.md#sandbox-modules) about what a script can call.

## A Run

```pascal
uses
  SysUtils, Goccia.Sandbox.Context, Goccia.Sandbox.Host;
// ...
Host := TGocciaSandboxHost.Create(DEFAULT_SANDBOX_BYTE_QUOTA, DEFAULT_SANDBOX_NODE_QUOTA);
try
  Host.TimeoutMilliseconds := 5000;
  Host.Context.StoreFile('/data/input.json', TEncoding.UTF8.GetBytes('{"items": [1, 2, 3]}'));
  Host.Context.Fs.AddReadOnlyPath('/data');
  Host.Context.Fs.WriteAllText('/main.js',
    'import fs from "fs";' + LineEnding +
    'const input = JSON.parse(fs.readFileSync("/data/input.json", "utf8"));' + LineEnding +
    'fs.writeFileSync("/sum.txt", String(input.items.reduce((a, b) => a + b, 0)));');
  Host.CaptureBaseline;
  RunResult := Host.Run('/main.js');
  // RunResult.Ok, RunResult.FailureKind, RunResult.Output (the console's lines)
  WriteLn(Host.Context.Fs.ReadAllText('/sum.txt'));  // 6
  for Change in Host.Context.Changes do              // schCreate, /sum.txt, 0 bytes before, 1 now
    WriteLn(Change.Path, ' ', Change.OldBytes, ' ', Change.NewBytes);
finally
  Host.Free;
end;
```

Imports and data files come from the files in memory, and scripts have the import-only modules `"fs"`, `"goccia"` and `goccia:search`. A host can run any number of programs one after the other over the same files.

The third argument of `Create` is an optional `TSandboxFsClock` that stamps the files of the host and of every isolated nested run; `nil` reads the wall clock, and the host does not own it. `TGocciaSandboxFsHostClock.Create(TGocciaHostEnvironment.DeterministicClock)` stamps every file with the epoch, in step with an engine that uses the [deterministic profile](host-environment.md#deterministic-profile) (`Host.Deterministic`).

## The Files

<!-- search: list files, read files back, diff, read-only path, file size limit -->
`Host.Context` holds the files. Paths are absolute, with `/` between the parts.

| Member | What it does |
| --- | --- |
| `Context.StoreFile(path, bytes)` | Writes a file, with the directories it needs |
| `Context.Fs` (`TSandboxVirtualFileSystem`) | `ReadAllBytes`, `ReadAllText`, `WriteAllBytes`, `WriteAllText`, `MakeDirectory`, `DeletePath`, `Exists`, `Stat`, `List` |
| `Context.Files` | The path of every file, in order |
| `Context.Fs.AddReadOnlyPath(path)` | Makes a path and everything under it read-only, whether or not it exists yet. A script's change there fails with an `Error` whose `code` is `"EROFS"` ([ADR 0144](adr/0144-read-only-paths-are-enforced-by-the-virtual-filesystem.md)). It refuses the host's own writes too, so fill the files first |
| `CopyIn(hostPath, path, readWrite)` | Copies a file or a directory of the machine in |
| `CaptureBaseline`, then `Context.Changes` | What changed since: a `TGocciaSandboxChange` for each path, with its kind (`schCreate`, `schMakeDirectory`, `schModify`, `schReplace`, `schDelete`), whether it is a file, and its sizes before and after. A file's size is in bytes. A directory's is its number of entries, but 0 for one that is new where nothing was |
| `DiffText(format)` | The same as text: JSON, JSON with the new bytes, or a unified diff |

The first two arguments of `Create` are the quotas: how many bytes the files may hold, and how many files and directories there may be. 0 is no limit. A write past one changes nothing, but a redirection of the shell's (`>`, `>>`) has opened its file before: a script's write throws an `Error` whose `code` is `"ENOSPC"`, and one of the host's raises an `ESandboxFsQuotaExceeded`. Between two writes the files take at most twice the byte quota and 64 bytes for each file in memory, and a captured baseline takes the size of the files it copied. A `CopyIn` of a directory that a quota refuses has copied the files before it. A new name and a new path have a [longest length](built-ins.md#sandbox-modules). An isolated nested run whose copied files need more than what is left ends as `sfkResourceLimit`. When nothing is left at all, asking for an isolated run ends the run that asks.

An `ESandboxFsError` is how the filesystem refuses a call of the host's: a path that does not exist, a quota, a read-only path.

## Settings and Callbacks

`TimeoutMilliseconds`, `MaxInstructions`, `Deterministic`, `ImportMapPath` and `Aliases` hold for each run, and `RootCapabilities` (none by default) for the one that the host starts. `DeterministicSeed` is [the seed](host-environment.md#seeds) of that one too; the random streams of the runs it starts follow from it. What the sandbox host has no property for is set on the run's engine, in `OnConfigureEngine`, which is called before each program starts:

| Callback | When it is called |
| --- | --- |
| `OnConfigureEngine(run)` | Before the program of `run` starts, with `run.Engine` ready to be set up: its profile, limits, globals, modules, host functions and audit sink. `run.Depth` is 0 for the program that the host started, and `run.Parent` is the run that started a nested one |
| `run.LogLine` | For each line the run prints. The lines are in the result's `Output` too, unless `run.Silent`, and count against the run's memory limit there |
| `OnFormatFailure(run, result)` | For a script's error, to give the text that the result has |
| `OnRunEnded(run)` | Once for each run that was configured, however it ended, after its engine was freed. What the host made for the run and kept in `run.Data` can go here |

Each is called on the thread that called `Host.Run`, so a callback can use what belongs to that thread. An exception that a callback of a nested run raises ends that run and the ones that started it, past every `catch` of theirs, and `Host.Run` returns `sfkHostError` with its message. Under an [attached engine](#an-engine-of-the-hosts-own) the exception itself leaves the engine's `Run` or step. What `run.LogLine` [throws to the script](embedding.md#error-handling) is different: the script that printed the line can catch it. Only one from before the nested program starts, in `OnEngineTemplate` or `OnConfigureEngine`, is that run's result alone: the script that started it gets `failureKind: "host-error"`.

## Nested Runs

<!-- search: runScript from Pascal, engine per run, nesting depth, recursion -->
A script starts another program with `runScript`, or with the shell's `goccia`. It runs inside that call, in an engine of its own on the same thread ([Several Engines on One Thread](several-engines.md)), and shares nothing with its caller but the files, or not even those when the script asks for an `isolated` run. Its completion value is copied.

- **Settings.** It starts with its caller's language profile, script configuration (`ConfigJson`), timers, capabilities, audit sink and frame limit. An engine from `OnEngineTemplate` keeps its template's profile, configuration and timers. `OnConfigureEngine` then changes what the host wants to be different.
- **Its clock.** For [virtual timers](virtual-timers.md), set `ExposeTimers := True` and `VirtualTimers := True` in `OnConfigureEngine`. A nested run then starts at its caller's time, and what its timers waited has passed for its caller when it returns, even for a caller without `VirtualTimers`. For files whose times follow that clock, give `TGocciaSandboxHost.Create` a `TGocciaSandboxTimersClock`. Each `Host.Run` starts at the host's clock again, so a file that an earlier run wrote after a wait can lie in the next run's future.
- **What it does not get.** Its caller's `SourceKind`, and the globals, modules, host functions, a `HostEnvironment`, a `ModuleFallback`, an `OnWarning` and a transport for `fetch` that the host gave its caller. Set each in `OnConfigureEngine` for every run that is to have it.
- **Time and instructions.** `TimeoutMilliseconds` and `MaxInstructions` hold for the program that the host started and all that it starts together, at every depth ([ADR 0400](adr/0400-the-time-and-instructions-of-nested-sandbox-runs-are-their-caller-s.md)). A nested run gets what its caller has left, without a small part that the caller keeps to report a nested run that spent the rest: a fifth of the time, at most 250 ms, and a tenth of the instructions, at most 100,000. The caller's clock goes on meanwhile, and the caller pays for the instructions. Its set-up steps and its program share that, and so does a [wait for pending work](running-in-steps.md#limits) that the host makes in its engine. `OnConfigureEngine` can lower a nested run's limits, not raise them: one with an [`InstructionBudget`](embedding.md#sharing-an-instruction-budget) of its own is charged to that as well. A budget that its caller has is a limit like `MaxInstructions`.
- **Memory.** `MaxMemory` of the engine that the host started, or its default, holds for that engine and all that run inside it together, too. Each engine can take what the others leave free at the time, and what a nested run held is free again once it has ended. Before an engine is refused memory, those that wait for it are collected, so their garbage takes nothing from it. Two are not collected, and their garbage counts until they go on: an engine that waits in a callback other than a host function, such as `OnConsole` or the audit sink, while the host starts a nested run there or uses another engine of the same run, and an attached engine that is idle when the host starts a nested run. A nested run with a `MaxMemory` of its own from `OnConfigureEngine` stays below that as well. What a run printed counts until the run has ended, because `Output` holds it: past the limit `console.log` throws a `RangeError`, and a run that does not catch it ends as `sfkResourceLimit` with the lines up to there. With `run.Silent` nothing is kept and nothing counts. The set-up of each engine counts, 1 to 2 MB: under a limit of 16 MB about ten runs fit inside each other, and all 32 under 64 MB. When too little is left for the set-up, the nested run ends as `sfkResourceLimit` before its script starts.
- **Stop requests.** An [abort handle](embedding.md#aborting-a-run-from-another-thread) of a run stops the nested run that executes, and then the run itself. A handle captured for the nested run stops only that one, and its caller goes on.
- **Depth.** At most 32 runs may be nested. A run that asks for one more ends as `sfkResourceLimit`, which the run that started it sees in the result. In a 32-bit process, the address space can run out before that, and the run that finds none left ends the same way, as does one that the machine has no memory for. All of them use the native stack that is left of the thread's. When it has no room for another, `runScript` throws a `RangeError` that the script can catch, as a function that calls itself too often does.
- **Clean-up.** A nested run's engine is freed before `runScript` returns or throws.

The host's result for a run that was stopped, or ended at a limit, is in [Outcomes](#outcomes).

## An Engine of the Host's Own

`Host.Run` makes an engine, runs one program and frees the engine. A host that wants to go on with one engine, call its functions or [run it in steps](running-in-steps.md) makes the engine itself and gives it the files:

```pascal
Engine := TGocciaEngine.Create;
Host.Attach(Engine);             // before the engine's host is prepared (PrepareHost, the first run or Values)
Engine.Run('/setup.js', Setup);
Engine.Start('/main.js', Source);
```

Its imports, `"fs"` and `"goccia"` then use the host's files, and what its scripts start with `runScript` are nested runs of the sandbox host. The engine's own limits hold for it and them together; the sandbox host's `TimeoutMilliseconds` and `MaxInstructions` do not. A sandbox host takes one engine, and refuses `Run` once it has it. Free the engine first, then the sandbox host.

## Compiled Code

`Host.CompileRuns := True` lets a run, and its nested runs, use the baseline JIT. Runs on different threads compile at the same time. A thread that its host keeps in the interpreter (`JitInterpretThread`) stays there. Compiled code keeps every limit. The default is `False`. It is for the runs of `Host.Run`: what an [attached engine](#an-engine-of-the-hosts-own) starts runs as that engine's own code does.

`OnEngineTemplate` gives each run an engine that is copied from a [template](embedding.md#engine-templates), which starts sooner than one that is built. Make the template with `Sandbox := True` and `ExposeTimers := False`, or `ExposeTimers := True` for runs with [`VirtualTimers`](virtual-timers.md).

## Outcomes

<!-- search: why a sandbox run ended, failure kind -->
`Run` returns a `TGocciaSandboxRunResult` whose `FailureKind` tells a script error, a resource ceiling, a timeout and a host error apart (`SandboxFailureKindName`). A host error (`sfkHostError`) is a run the host could not carry out, such as one whose `OnConfigureEngine` raised an exception, or a run the host stopped. `Run` raises an exception for an audit the sink could not take, and for a call that is a mistake: a path that is none (`ESandboxFsError`), or `Run` on a host that has an [attached engine](#an-engine-of-the-hosts-own).

- **The last value.** `Host.PrintRootResult` puts the program's completion value into `ResultText`, as `String` gives it, and `Host.CopyRootResult` a copy into `ResultEncoded`, in the form that `Goccia.ValueCopy` describes and reads. With both, only the text is there; without either, the value is not read. A value that cannot be read fails the run: a getter threw, or its copy is larger than the engine's memory limit or too deep for the native stack that is left.
- **The host's stop.** An abort handle that `OnConfigureEngine` captures ([Aborting a Run from Another Thread](embedding.md#aborting-a-run-from-another-thread)) stops that run, which `Run` returns as `sfkHostError` with the abort's message, so the host that requested it decides what it was.
- **The host's ceiling.** A native the host installs can end the run at a ceiling of its own, such as its native memory budget, with `SandboxCeiling(Msg)` (`Goccia.Sandbox`), as the sandbox's own natives end it at the nesting depth: past every handler, reported as `sfkResourceLimit` with `Msg`.
- **A failed audit.** An audit sink that cannot take an event makes `Run` raise `EGocciaCapabilityAuditDeliveryError` instead of returning a result, whether the sink is the run's own or a `runScript` or shell child's. The sandbox tells the two apart: `TGocciaEngine.AuditDeliveryFailed` covers only that engine's own sink, and `TakeSandboxAuditFailure` a child's.

The first cause that ends a run stays its cause. A ceiling after a failed audit changes nothing. Neither does an audit or a ceiling while the work of a run that already ended is discarded, whether the run was stopped, even by a request that came after its last check, or failed with a script error.
