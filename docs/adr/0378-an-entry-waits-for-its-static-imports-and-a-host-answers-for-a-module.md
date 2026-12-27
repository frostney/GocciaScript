# An entry waits for its static imports, and a host answers for a module when it has it

**Date:** 2026-12-27
**Area:** `engine`, `embedding`
**Refines:** [ADR 0321](0321-an-import-waits-for-a-module-its-provider-supplies-later.md): an entry's static imports now
wait too, and the engine keeps a list of what is missing while an import waits. Its other decisions stand.
**Related:** [Modules the host supplies later](../late-modules.md), [ADR 0359](0359-pending-work-in-steps.md),
[ADR 0346](0346-a-module-load-follows-the-rules-of-whoever-asks-for-it.md),
[ADR 0360](0360-an-import-with-an-unpaired-surrogate-is-a-missing-module.md),
[#3516](https://github.com/frostney/GocciaScript/issues/3516), [#823](https://github.com/frostney/GocciaScript/issues/823)

## Context

ADR 0321 let an `import()` wait for a module its provider supplies later. An entry's static imports could not: `Run` had
nothing to return to while they waited. A host that fetches modules had to start with an entry that calls `import()`.
Since ADR 0359 an entry can be left waiting and go on in a later step, which is the missing half.

Two more things stood in the way of a host that is not written in Pascal, such as one behind a C interface. It answered
only from inside a callback, once for every attempt an import made, and it said that a module cannot be had by raising
an error there. And it had to register each name before the script ran, so it could not serve names it does not know in
advance.

## Decision

**An entry whose static imports come later waits as an `import()` does.** It takes a place in the same list, with the
promise of its evaluation. Every attempt loads what has come and asks for the rest, and once nothing is missing the
entry is linked and evaluated. A Script's imports do the same, and the Script runs after them. The three entries then
need nothing of their own: `Start` and `StartArtifact` return with the entry waiting, as at a top-level `await`.

**`Run` waits while something is left that could bring the module, and then fails.** A timeout, a `fetch` or the host's
work source may lead to an answer. When none is left, no code of the host runs before `Run` returns, so nothing can answer.
The entry makes one last attempt, in which a missing module is an error, so the failure names the module and stands at
its import declaration. An entry of an earlier step does not fail a run that is not its own, as ADR 0359 has it.

**The host answers with `SupplyModule`, at a time of its choosing.** It takes the same answer record as the callbacks,
which now can also say that the module cannot be had, with the error's type and message, or that there is no such module.
The call keeps the answer and runs nothing; the next turn of the event loop serves it to every import that waits. So a
host needs no object, no callback that raises and no second question to answer.

**While an import waits, the engine asks for each module once.** It keeps the names it asked for and the answers that
came, only until nothing waits any more or a limit drops the work. `ResumeImports` keeps its meaning, that the host
wants to be asked again; an answer that came is used all the same. A load that cannot wait asks every time, because the
module may be there by then.

**One callback, `ModuleFallback`, is asked for every name nothing else knows.** It comes last:

1. a module registered under the exact name: a mock, a native, provided or virtual module, one of the engine's own;
2. a relative specifier in a module that is not a file, which is the address beside that module: the module registered
   there, or the callback's;
3. the resolver: aliases and import maps, which may map a path too, then files for a path and packages for a name. An
   address that a host's own resolver gives and that is no file goes to the callback;
4. the callback, never for a path or a `file:` URL.

So it takes no name from anything else that knows it. Beside a module that is no file it comes before the resolver,
because a relative specifier there names no file. It does not stand in for a file that is missing or that a script
may not read, and it is not told about such attempts. A name of the `goccia:` namespace is the engine's own, known or
not. A globals module and a manifest do not reach it, as they reach none of a run's settings. A resolver says with an
error type of its own (`EModuleNameUnknown`) that it does not know a name; any other failure of its stays an error, so a
package that is broken is not replaced by the callback's module.

The callback's answer belongs to the name alone. It is told which module asked, to find out what the name means and for
its messages, but two modules that import the same name get the same module.

## Alternatives

- **Suspend the loader inside a link.** ADR 0321's reasons against it hold for an entry as well.
- **Let `Run` wait without end for `SupplyModule`.** The call has to come from the engine's thread, which `Run` holds.
- **Take answers from any thread.** The answer would have to be copied and locked while the engine runs, and the settled
  rule for the library is that other threads only wake, stop or release.
- **Give the callback paths too.** A host that serves a tree from memory could then use one callback for all of it. It
  would also stand between a script and the read rules: a missing file and a refused one would become questions to the
  host. A tree in memory has addresses of its own (`app:/main.js`), or a sandbox file system.
- **Ask the callback before the resolver.** An import map that the host set would then stop working for the names it maps.

## Consequences

- A host that answers `mpaLater` for a module an entry imports statically now gets a waiting entry where it got an error.
- A provider is asked once for a module while imports wait for it, not at each attempt, until the host answers or calls
  `ResumeImports`.
- While a host has a callback set, a relative specifier in a virtual module with an address is the callback's, where it
  could be a file of the working directory before. In a module the callback supplied it is never a file.
- A script can make up any number of names, so one that got no module leaves no more behind than it does without a
  callback, and those the engine keeps count as its memory.
- A name the callback supplied can no longer be registered as a native or provided module.
- `libgoccia` ([#864](https://github.com/frostney/GocciaScript/issues/864)) can wrap the callback and `SupplyModule` as
  they are.
