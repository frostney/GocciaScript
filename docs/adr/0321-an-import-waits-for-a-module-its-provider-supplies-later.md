# An import waits for a module its provider supplies later

**Date:** 2026-12-24
**Area:** `engine`, `embedding`
**Related:** [ADR 0195](0195-the-event-loop-pumps-embedder-host-work-in-bounded-turns.md)

## Context

An embedder's module provider (`TGocciaEngine.DefineModuleProvider`) and the module hook under it had to answer with
the module at once. An embedder that gets modules over a network, such as one that runs web pages, therefore stopped
the whole engine for each module, one after the other: no timer, no other request and no other script ran meanwhile, and
a graph of 100 modules took 100 round trips. ECMA-262 lets a host load modules asynchronously (`HostLoadImportedModule`
may finish later), and `import()` returns a promise, so a script cannot tell the difference except by the time it takes.

## Decision

**A provider may answer that its module comes later, and the `import()` whose graph needs it tries again when the
embedder resumes the waiting imports.** The answer is `mpaLater` (`HOST_MODULE_LATER` from the hook), and
`TGocciaEngine.ResumeImports` puts each waiting import back in the job queue.

- The attempt goes on past a missing module: it asks for every other module it can name, so the embedder can fetch them
  in parallel. The modules it found stay loaded, and a later attempt loads only what is missing. Within one attempt a
  module's requests are walked once, however many modules import it.
- An error wins over a wait: when one module of the graph cannot be had, the import rejects without waiting for the
  others.
- Only an `import()` and a preload wait. An entry's static imports, a module the embedder evaluates and a load that
  starts inside a host callback run to completion on the engine's stack, so for them the answer is an error that names
  the module. An embedder that wants its entry to wait imports it.
- The engine keeps no clock and no list of what is missing. The embedder's work source
  ([ADR 0195](0195-the-event-loop-pumps-embedder-host-work-in-bounded-turns.md)) reports the requests as pending work and
  resumes the imports from its pump. A resumed import runs in the async context its `import()` was called in. When a run
  fails, the waiting imports are dropped with its jobs; after one that succeeded they still wait, so that an embedder
  can serve one page through many runs, and an import resumed between runs is a part of the next.
- `TGocciaEngine.PreloadModule` loads a graph and neither links nor runs it, waiting as an `import()` does. A page's
  deferred module script needs that: its modules are fetched while the page is parsed and run after, and
  `import.defer()` runs the ones with a top-level `await` at once.

A resumable loader that suspends inside a module's link was the alternative. It would have needed every load path
(typed imports, bytecode files, `import.defer()`, cycles) to carry its state across turns; trying again uses the loader
as it is, whose finished modules are already kept.

## Consequences

- An embedder can load a graph in as many round trips as the graph is deep.
- Each attempt walks the part of the graph that is not loaded yet, and asks for the same missing module again. A
  provider answers from its own table and must not start the request twice.
- A module of a cycle whose load failed, or waited, is loaded again when another module of the cycle is imported. An
  import of that other module used to fail with "is still loading its imports"; it now fails with the first import's
  cause, or loads once the missing module is there.
