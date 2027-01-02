# Bytecode VM

*For contributors working on the engine's compiler, register bytecode, interpreter and JIT.*

## Executive Summary

- **One engine** — every application in `source/app` compiles JavaScript to register bytecode (`Goccia.Compiler`, `Goccia.Instructions`) and runs it on the engine's VM (`Goccia.VM`); hosts drive it through `TGocciaEngine` (`Goccia.Embed`)
- **Register bytecode** — 64-bit instructions (8-bit opcode, 16-bit A and B, 24-bit C), one value stack per engine, a frame's registers holding `this`, parameters, locals and temporaries; captured variables are Lua-style upvalues
- **Three ways to run a function** — the interpreter (`Execute`, with `FastLoop` for the hot instructions), the baseline JIT (`Goccia.Jit.inc`) and the optimizing tier (`Goccia.Opt.inc`); the two compiled tiers exist only on Linux x86-64
- **Call bounds** — at most 200,000 nested calls below the entry's frame unless `--max-stack` sets fewer; native re-entry is bounded by the thread's native stack; proper tail calls reuse a frame past a depth floor ([ADR 0187](adr/0187-g2-reuses-a-frame-for-a-tail-call-only-past-a-depth-floor.md))
- **Binary format** — `.gbc` files (`Goccia.Artifact`) with `GBC\0` magic, an instruction-set fingerprint and a verifier (`Goccia.ArtifactVerify.inc`); see [Precompiled bytecode modules](bytecode-loading.md)

## Overview

The engine keeps GocciaScript's front end (`Goccia.Lexer`, `Goccia.Parser`, the `Goccia.AST.*` units, `Goccia.SourcePipeline`) and replaces everything after the AST: compiler, bytecode, VM, object model, garbage collector and built-ins, all under `source/engine`. [docs/engine/README.md](engine/README.md) and [docs/engine/design.md](engine/design.md) describe the engine as a whole; this page covers the path from AST to executed instruction.

`Goccia.Compiler` walks the AST once per function and produces a `TFuncTemplate` (`Goccia.Instructions`) for each: code, constants, inline caches, upvalue descriptors, nested templates and per-instruction line and column tables. A closure is a function object pointing at its template and its upvalue array. Templates live as long as the engine that made them (`RegisterTemplate`, `FreeAllTemplates`).

Compilation is lazy by default (`Goccia.Lazy`, `GOCCIA_LAZY=0` turns it off). `Goccia.PreParse` checks a Script or Module's whole syntax and early errors and records, per function, its source range and the free names it uses. The parser then skips the bodies of eligible functions and the compiler makes a stub template for each; its first call compiles it (`LazyCompileHook`). A source that is not pre-parsed, under a restricted profile or with a syntax error, and that holds code that never runs (a statement that `--warning-unsupported-features` skips, the default values of an overload signature, the value of an assignment to a call) is compiled twice: first with that code, for its early errors alone, then without it ([ADR 0408](adr/0408-skipped-code-gets-the-compiler-s-early-errors-from-a-compile-that-is.md)). The JavaScript preludes in `source/engine/prelude` are compiled at build time and embedded as a snapshot (`Goccia.Snapshot`); their nested bodies are read on first call too.

A Script's top level runs its global declarations through one `opDeclGlobals` instruction (ES2026 §16.1.7 GlobalDeclarationInstantiation). A module compiles to a generator over a table of binding cells (`opMakeModCell`, `opModGet`), linked and evaluated by `Goccia.Modules`; an import's read goes through a cache register that an `export const`'s value fills (`opModGetC`, `opModGetUC`). A direct `eval` in function code compiles its source as an arrow inside a stand-in for the caller, reaching the caller's bindings as upvalues; indirect `eval` and the `Function` constructor compile through `Goccia.Eval`.

## Pipeline

```text
Source -> JSX transform (optional) -> Goccia lexer/parser -> AST -> Goccia.Compiler -> TFuncTemplate -> Goccia.VM -> TValue
```

Bytecode files use the `.gbc` extension (`Goccia.Artifact`).

## Main Units

| Area | Units |
|------|-------|
| Instruction set, templates, inline cache records | `Goccia.Instructions` |
| AST to bytecode | `Goccia.Compiler` |
| Pre-parse and lazy compilation | `Goccia.PreParse`, `Goccia.Scan`, `Goccia.Lazy` |
| Run-time parsing (entry, `eval`, `Function`) | `Goccia.Eval` |
| Interpreter (`Execute`, `FastLoop`), frames, calls, limits | `Goccia.VM` |
| Baseline JIT | `Goccia.Jit.inc` (included in `Goccia.VM`) |
| Optimizing tier | `Goccia.Opt.inc` (included in `Goccia.Jit.inc`) |
| Values, cells, shapes, GC, language profile | `Goccia.Core` |
| Module records, linking, `.gbc` imports | `Goccia.Modules` |
| Bytecode files and their verifier | `Goccia.Artifact`, `Goccia.ArtifactVerify.inc` |
| Prelude snapshot | `Goccia.Snapshot` |
| Runtime profile (`--profile`) | `Goccia.Profile` |
| Embedding API | `Goccia.Embed` (`TGocciaEngine`) |

## Core Design

- **Values.** `TValue` is a NaN-boxed `QWord`: doubles as themselves, int32, the special constants (`undefined`, `null`, `false`, `true`, the hole) and heap cell pointers under tags. Numbers never allocate ([design.md](engine/design.md#values)).
- **One value stack per engine.** `VStack` holds `STACK_MAX` (4 Mi) values a script may use, and `SETUP_SLOTS` (65,536) more that only a deferred built-in's build uses (`STACK_CAP`, [ADR 0266](adr/0266-temporal-and-intl-are-set-up-on-their-first-use.md)), reserved as zeroed pages; a call checks `StackLimit`, `STACK_MAX` outside a build. Windows counts committed memory as used before anything touches it, so there (`GOCCIA_COMMIT_STEPS`, [ADR 0437](adr/0437-windows-commits-an-engine-s-stacks-in-steps.md)) the engine only reserves the stack. `StackLimit` is then how far the stack can be used, 65,536 in a new engine, and `StackBound` is `STACK_MAX`; a check that finds `StackLimit` reached commits the next `STACK_STEP` registers. The frames and the temp roots grow the same way. A frame's registers are a window of it: `R0` is `this`, then the parameters, locals and temporaries. `TFrame` records the closure, template, base, PC, return slot, argument count and kind. `VStack`, `Frames` and the handler stack are threadvars, as all of an engine's state is.
- **Calls.** `opCall A, B, C` calls `R[A]` with `this` in `R[A+1]` and `B` arguments from `R[A+2]`; bit 0 of C (instruction bit 40) means `this` is `undefined` and bit 1 (bit 41) marks a tail call. A call between bytecode functions pushes a `TFrame` and continues in the same `Execute` activation, so JavaScript recursion does not recurse on the native stack. A native that calls back into JavaScript (`CallValue`, `Construct`, `GeneratorResume`) nests `Execute(StopFrame, Res)` on the native stack.
- **Upvalues.** A captured local stays in its register while its frame lives; an open upvalue points at its stack index. `CloseUpvals` copies it into its cell when the scope or frame ends (`opClose`, a return, an unwinding throw). The open ones are a list (`OpenUpvals`) sorted by stack index. One that lies below more than 64 others (`UPVALS_MOVED`) goes into a second sorted list (`AsideUpvals`) instead of moving them all up. That list holds at most 512, all below the last entry of `OpenUpvals`, and is merged into `OpenUpvals` when it is full or a generator or async function suspends. An entry also moves over when those above it are closed. So the order in which closures name a function's variables hardly changes what they cost.
- **Exceptions.** `opTry` pushes a `THandler` (frame, handler PC, exception register, kind: catch or finally); `opEndTry` pops it. A throw sets `Pending` and jumps to the unwind code in `Execute`, which drops frames down to the handler's. The dispatch loop has no Pascal `try`.
- **Generators and async functions.** `opGenStart`, `opYield`, `opAwait`, `opYieldStar` and `opYieldStarAsync` suspend a frame by saving its registers; the compiler records how many are live at each suspension so that only those are kept.
- **Garbage collection.** The VM shares `Goccia.Core`'s heap with the built-ins. The value stack up to `StackTop` is a root, less each frame's registers that no instruction of it reads again, which a collection first sets to `undefined` ([ADR 0394](adr/0394-a-collection-keeps-only-the-registers-a-frame-still-reads.md)); and the nursery collector moves young cells, so code re-reads a cell pointer from a root after anything that can allocate. See [Garbage Collector](garbage-collector.md) and [design.md](engine/design.md#heap-and-gc).
- **Strict types.** With strict-types on (`ProfileStrictTypes`), the compiler emits `opCheckType` before a store into an annotated binding or one whose initializer has an evident type, and for an annotated parameter (a parameter with a default once the default applies, a `catch` parameter as the clause binds it). A non-strict function with simple parameters and a mapped `arguments` object also runs `opMapArgTypes`, which attaches its parameters' type codes to the object, so a store through a mapped index (`arguments[0] = v`, `Reflect.set`, `Object.defineProperty` with a value, a public class field) is checked against the parameter it aliases at run time. A Script's typed top-level bindings carry their types at run time instead: `opDeclGlobals` gives each typed `let` its global lexical binding's type, which `GLexSet` checks, and tags each typed `var`'s property of the global object, whose every write `GlobalTypeOK` checks; the global store caches skip both ([ADR 0204](adr/0204-strict-types-keep-a-scripts-top-level-types-on-its-global-bindings.md)). A function with a checked return type runs `opCheckType` before each return (`opRet` and `opRetUndef`), after the `finally` blocks, iterator closes and disposals of a `return`; a bare `return` and running off the end are checked as the `undefined` they return ([ADR 0304](adr/0304-strict-types-check-return-types-on-the-value-the-caller-gets.md)). See [Type Annotations](type-annotations.md).

## Instruction Format

`Goccia.Instructions` encodes each instruction as a `QWord`:

| Bits | Field | Read with |
|------|-------|-----------|
| 0–7 | opcode (`TOp`) | `InsOp` |
| 8–23 | A (unsigned 16) | `InsA` |
| 24–39 | B (unsigned 16) | `InsB` |
| 40–63 | C (signed 24, or unsigned) | `InsC`, `InsCU` |

`Ins(Op, A, B, C)` builds one. Jumps carry a signed offset in C relative to the next instruction, from -8,388,608 to 8,388,607. `TCompiler.PatchTo` never writes an offset C cannot hold: it keeps the target of such a jump aside, and when the function is finished `LayOutIslands` (in `CompactNops`, which drops the unused no-ops) lays the jump out through islands. Groups of plain `opJmp` stand before every 4,194,304th instruction: each starts with a jump over the group, which the code before it runs, then holds one island for each target that far jumps cross it to, a jump to that target's island in the next group on the way or to the target itself. The far jump goes to the first island on its way and hops on, so no hop spans more than 4,194,305 instructions and the islands of two groups, and a jump that the groups make too long goes through islands too. Islands are ordinary instructions, so the interpreter, both compiled tiers and the verifier of bytecode files read them with the code they have, and a function with no such jump compiles to the same code as before. The file format does not change either, and its 64 MiB limit still holds: a file takes 16 bytes for each instruction with its line and column, so a function long enough to need islands runs when it is compiled from source and is refused as a `.gbc` file ([Bytecode loading](bytecode-loading.md#validation)). A group never stands between `opEvalHint` and its call. A function with millions of targets crossing one group could still need a hop that does not fit: the compiler refuses it with `function is too large: a jump spans more instructions than the bytecode can encode` ([ADR 0278](adr/0278-a-jump-too-long-for-its-offset-goes-through-islands-of-jumps.md)). Constants, inline caches, upvalues and child templates are indices into the template's tables: `opLoadK` reads `Consts[C]`, `opGetProp A, B, C` reads `R[B]`'s property `ICs[C].Key` into `R[A]`, and `opRegExp A, B, C` carries the canonical flags bitmask in B and the pattern's 24-bit constant index in C. Every table index is checked against the operand that carries it (the limits are `Goccia.Instructions`' `MAX_*`), and one past it stops the compile with an error that names the limit instead of wrapping: a function's upvalues in B and C read as one operand by `opGetUpv` and `opSetUpv` (8,388,608, which `opSuperCallUp`'s C holds below its flag; [ADR 0436](adr/0436-a-captured-binding-s-index-takes-the-instruction-s-upper-40-bits.md)); its constants, inline caches and nested functions in C (16,777,216 each, but 8,388,608 for the name of `opDefGetter`, `opDefSetter` and `opWithGet` and for a `super` property's cache, whose C keeps a flag or a sign in bit 23, 4,194,304 for `opWithSet`'s name, which keeps two, and 16,777,215 for a direct `eval`'s descriptor constant, whose index `opEvalHint` stores plus one); a module's imports in `opModGet` (16,777,216) and its cells in `opMakeModCell` (8,388,608, below `MODCELL_CONST`). Tagged-template sites are numbered for the thread, not the function: the compiler takes each from `ReserveTemplateSites`, as a bytecode file takes its own, so one thread compiles at most 8,388,607 tagged templates. An `opGetGLex` or `opSetGLex` whose binding's index C cannot hold is compiled as `opGetGlobal` or `opSetGlobal`, which find the binding by name. The verifier refuses a template with more upvalues than a compiled one can have.

## Opcode Layout

`TOp` declares 179 opcodes, grouped by purpose rather than by hotness:

- loads and moves, upvalues, globals and global lexical bindings (`opGetGLex`, `opSetGLex`)
- property and element access through inline caches, `delete`, `in`, `instanceof`, `super` references
- generic arithmetic, bitwise and comparison operators, plus immediate forms (`opAddI`, `opSubI`, `opIncI`, `opBitAndI` through `opUShrI`)
- jumps, including compare-and-jump forms (`opJNLt`, `opJNLe`, `opJNGt`, `opJNGe`, `opJNSEq`, `opJSEq`) and nullish/undefined tests
- calls, construction, `super()`, returns, spread calls (`opCallV`, `opNewV`)
- object and array literals, class setup, fields, private names and private members, enum members (`opDefEnumMember`)
- iteration (`opGetIter`, `opIterNext`, `opForIn`, the async iterator steps), `yield`, `yield*`, `await`
- module cells, `import()`, `import.meta`, `with` object environments, direct-eval hints
- `opIntrinsic` (calls into the `builtins5` prelude for constructs the compiler lowers), `opCheckType`, `opMapArgTypes`, and the coverage counters `opCovStmt`, `opCovBranch` and `opCovFn`

The hot set is a table, not a range: `InitFastOps` marks the 89 opcodes `FastLoop` has fast paths for (`FastOp`). Opcode numbers are the enum's order, so adding, removing or renaming an opcode changes `EngineFingerprint` and every `.gbc` file written before it is refused.

## Execution Tiers

### Execute

`Execute(StopFrame, Res)` in `Goccia.VM` is the full interpreter: one `case` over every opcode, run from `Frames[FrameTop - 1]` until the frame `StopFrame` returns. It reloads its dispatch state at `LReload` after a call or return switches frames and unwinds at `LThrow`. Execute owns everything the faster paths hand back: allocation-heavy instructions, anything that can throw, realm switches, coverage (`CovStep`), the runtime profile and instruction counting.

### FastLoop

`FastLoop` holds the fast paths of the hot instructions in a function small enough for FPC to keep its loop variables in machine registers. Before an instruction marked in `FastOp`, `Execute` calls it; it runs until an instruction it does not handle, or whose fast path does not apply, and returns that instruction's PC without having started it. It also runs calls of plain bytecode functions and their returns, so a call does not end the fast path; it then returns -1 and `Execute` reloads from the frame record. It never returns from `StopFrame`. A store the write barrier would have to remember, and any instruction of a bytecode file that trusts a register's kind, are left to `Execute`.

A built-in that calls back into the script (`sort`, `map`, `forEach`) comes through `CallValue`, which pushes the callee's frame and calls `RunPushedFrame`. That enters `FastLoop` directly and, when it stops at the frame's own `return`, takes the result and pops the frame there: a callback of a few instructions is over without entering `Execute`, whose entry costs more than such a callback. In every other case `Execute` goes on from where `FastLoop` stopped. A counted run on a host without threads does the same with `FastLoopCounted` (below) and charges the `return` as `Execute` would.

`Execute` skips `FastLoop` while an instruction limit, coverage or the runtime profile is armed, so every instruction is counted or recorded. On a host without threads, where a timeout counts instructions too ([WebAssembly](webassembly.md#how-a-run-differs)), a counted run without coverage or a profile takes `FastLoopCounted` instead: the same source, `Goccia.FastLoop.inc`, compiled a second time to charge each instruction before it runs, so the count is the one `Execute` alone would reach ([ADR 0309](adr/0309-counted-runs-take-a-fast-loop-on-hosts-without-threads.md)).

### Baseline JIT

On Linux x86-64 (`GOCCIA_JIT` in `Goccia.Checks.inc`), `FastLoop` enters a template's machine code through `XJitRun`. A template is compiled after `JIT_HOT` (20) entries (a host's `JitSetCompileThreshold` or `GOCCIA_JIT_HOT` overrides; `GOCCIA_JIT=0` turns the JIT off) by `JitCompile`, which emits straight-line code for each instruction's fast path. The frame stays the interpreter's: registers live in the value stack and no machine register holds a value across instructions, so the code can stop before any instruction. A failed guard jumps to that instruction's exit, which returns its PC to `FastLoop` or `Execute`.

Compiled code calls a compiled callee through a shared call stub (`JitBuildCallStub`, `XJitCall`), one native activation per call. Compiled code does not switch realms, so once an engine has made a second realm (`MultiRealm`, which stays set until the engine ends) a call site's `JitEnter` and the stub leave every call to `XJitCall`, which hands it to the interpreter, whose `Execute` runs the callee in its own realm. The flag is the engine's, like the rest of what compiled code reads: another thread's `ShadowRealm` changes nothing here. The stub, `Execute` and `CallValue` call `Function.prototype.call.bind(f)` with no bound arguments (a prelude's uncurried method, [Captured intrinsics](adding-built-in-types.md#captured-intrinsics)) as `f.call`: the registers shift down a place and `f` is called directly (`XJitUncurry`, `XUncurriedNative`), so the stub's inline `String.prototype.charCodeAt` serves it too. After that shift the call is never handed back, because the interpreter would run the instruction again on the shifted registers: `XJitCall` asks everything that could refuse the call before it shifts, and calls a native function at any depth. `FastLoop` leaves an uncurried call to `Execute`. `JitTooDeep` bounds that nesting by the native stack (`JIT_STACK_MARGIN` above the thread's limit, or `JIT_MAX_DEPTH` activations where the bounds are unknown); past it the interpreter runs the frames. Async functions are not compiled; a generator's body runs compiled between its suspensions. Compiled code makes a strict generator in the call stub and steps a for-of's generator through `JitGenStepStub`, which enters the template's resume entry (`JitEmitResume`); a generator whose steps only compute integers also gets a direct copy of each step (`JitEmitDirect`); `GOCCIA_JITDIRECT=0` turns these copies off, and with them the optimizing tier's inline step of such a generator. A for-of over a Map that destructures each entry into two names steps the entry straight into them (`JH_IterNextPair`). An instruction-counted run takes the generic step in both cases, so every instruction it runs is charged. `JitPublish` seals each [code mapping](engine/README.md#build) read-execute and serializes every core before the code runs ([ADR 0186](adr/0186-g2-serializes-every-core-before-new-jit-code-runs.md)). Every thread compiles for itself: the compiler's buffers, the shared stubs and the code are the thread's own, so two threads compile at the same time without a lock. An engine that ends frees its code, and the thread's last one the buffers and the stubs (`JitCompilerDone`). Code compiled for source that runs once (eval code, the `Function` constructor's wrapper, `ShadowRealm.prototype.evaluate`'s script, and the top level of a Script a host runs, such as a REPL's input, with `TGocciaEngine.Run` or `Start` or from a bytecode file) is released as soon as its call returns, or for such a Script as soon as its top level ends, unless an optimized region of it is installed (`ReleaseScriptCode`). Its mapping stays sealed as the engine's spare, which the next code that fits takes, unsealed write-only and then sealed again, so a loop of evals keeps no page per eval for the eval's own code ([ADR 0430](adr/0430-eval-code-is-released-when-the-eval-returns.md)). A function the eval code creates keeps its code until the engine ends, as every other function does. Compiled code names the thread's variables by their distance from the instruction, in a program and in a library loaded with `dlopen` alike, which is why it runs on that thread only and why `JitMapNear` maps it within 2,000 MiB of them; where no such place is free the code is not compiled ([ADR 0399](adr/0399-every-thread-compiles-its-own-code.md)). On a thread kept in the interpreter (`JitInterpretThread`), `JitBlockedNow` sets `JitBlocked` from its first engine (`VMInit`) on and whenever the run's limits are armed or disarmed, so its code does not enter the JIT on every call and back edge only to be handed back.

A compile that the system refuses memory leaves the function to the interpreter, or a region to the baseline code, and the run goes on. The refused compile frees what it had made and every table of the compiler (`JitTablesFree`), because tables that grow together may differ in length by then. The template is tried again after `JIT_HOT` entries, twice as many after each further refusal until a compile succeeds.

Installing a realm's intrinsics and preparing the host run in the interpreter. Those entries do not count toward `JIT_HOT`. A prelude function called by application code can still become hot and compile. The VM tracks nested installations on each thread so changing a limit during setup cannot enable the JIT early.

Compiled code keeps a run's limits ([ADR 0276](adr/0276-compiled-code-keeps-a-runs-limits.md)). While instructions are counted (`InstrCounted`: an instruction budget, a shared one, or measurement), the first instruction of each block (`JitLeader`: the entry, jump and handler targets, the instruction after one that is not a `JitBatchOp`, and every 127th) charges the block to `InstrLeft`; an exit, a throw or an arithmetic or comparison helper that may run script code gives back what was charged ahead, and a charge `InstrLeft` cannot cover goes to `JitChargeSlow`, which charges one instruction at a time as `ChargeInstruction` does and, refused, exits at the leader so that the interpreter aborts where it would have. `JitTable` holds an entry only at a leader. The instruction count and the instruction a cap stops at are the interpreter's (`scripts/engine/jit-limits-test.py`). Compiled code polls `Interrupt` at back edges (a deadline, an abort request, a memory refusal) and its stubs check the thread's `FrameLimit` as `FramesFull` does. `OptMaybe` tries no optimizing region while instructions are counted or frames are bounded, also for a template compiled in an earlier, uncounted run on the same engine (`jit-limits-test reuse`). Coverage and the runtime profile still keep the JIT off (`JitBlocked`), and so do a counted or frame-bounded run once the engine installed an optimizing region (`OptInstalled`); `JitInterpretThread` keeps a thread in the interpreter on request.

### Optimizing Tier

`Goccia.Opt.inc` compiles a region of a baseline-compiled template (everything reachable from its entry or from a loop header) to typed SSA: numbers and booleans become values in general-purpose and XMM registers, typed by a fixpoint seeded with the frame's values at compile time; tagged values stay in their stack registers. A template's counter runs down at its entry and back edges, and a region is optimized after `OPT_HOT` (1,000) of them (`OptMaybe`, `OptCompile`). Small callees are inlined (at most `OPT_INLINE_MAX` instructions each, four levels deep), only the current realm's once the engine has a second realm (`OInlTargetOf`, `OCallGoes`: an inlined body runs in the region's realm). An inlined call pushes no `TFrame`; while an embedded instruction of an inlined callee runs, the frame record's inline descriptor names the inlined calls (`InlinedFrameCount`), which `Function.prototype.caller` reads.

An instruction the tier does not take ends its block with a side exit: live numbers are boxed back into the stack and the baseline code continues there. A failed guard deoptimizes the same way, at the instruction it guards with the frame state recorded there (`OGuard`; a region with a guard that has none is not installed), and records feedback per instruction (`OptFb`), so the next compilation speculates less; after `OPT_MAX_DEOPTS` the regions are dropped, and after repeated recompiles the template stays baseline. Among other conditions, templates with an `arguments` object, a rest parameter, a top level, async code, or kind-trusting instructions from a bytecode file are not eligible. A template with a `try` (a for-of loop has one) is: before an instruction inside a try that may throw, the registers its handlers read are written back to the stack (`OHandlerLive`), so a throw leaves the region with the frame the handler expects. A for-of over a generator steps it in the region (`JitInlineGenStep`), and an object that only its own field accesses reach is never allocated: its fields stay in registers, and an exit where it is live makes it (`OVirtualize`, `OVMaterialize`), in a template with no `try` (so not in one with a for-of, whose iterator close is one). An object in a parameter of a non-strict function is allocated when an embedded instruction runs while it is there, because `Function.prototype.arguments` can read it. `GOCCIA_OPT=0` turns the tier off, `GOCCIA_OPTVIRT=0` its allocation removal and `GOCCIA_OPTAVX=0` its AVX double instructions, and `GOCCIA_OPTLOG=1` logs each region.

## Frames and Call Bounds

`FRAME_MAX` (200,003) is the frame record count a script may use: 200,000 nested calls below the entry's frame plus three a run keeps. The thread holds `SETUP_FRAMES` (1,024) more, which only a deferred built-in's build uses (`FRAME_CAP`, [ADR 0266](adr/0266-temporal-and-intl-are-set-up-on-their-first-use.md)). `SetMaxFrames(N)` lowers the bound to `N` nested calls; 0 or anything larger keeps 200,000. Hosts set it through `TGocciaEngine.MaxFrames`, which GocciaRunner, GocciaTestRunner, GocciaBenchmarkRunner and GocciaScriptLoaderBare fill from `--max-stack=N`. Without the option the bound is 200,000. A test function's frames count from its own frame (`CallRebased`).

Every frame push checks `FramesFull`; past the bound the call throws `RangeError: Maximum call stack size exceeded` (`XFrameOverflow`). When the frames' stack memory plus the live heap is past the memory limit, the error carries the stack-memory suggestion. A memory refusal delivered at a call with at least 1,024 frames on the stack is reported as the same stack overflow ([ADR 0185](adr/0185-g2-refuses-memory-at-the-next-safe-point.md)). A spent timeout drops the frame bound to 0, so the next call aborts without an extra check per call.

Native re-entry has its own bound. `Goccia.Core` keeps `NATIVE_STACK_MARGIN` (512 KB) above the thread's stack limit, or a quarter of a stack of 1 MiB or less (all but 768 KB of one between that and 1.25 MiB); every distance measured against the margin shrinks with it (`NativeStackShare`); the native entries into the interpreter refuse with the same `RangeError` once the stack pointer is below that floor (`ReentryTooDeep`), and a frame push from native code has a backstop 256 KB below it. A host raises all of these floors, and the one compiled code stops nesting at, with the engine's `NativeStackReserve` (`SetNativeStackReserve`), so that its own natives find more than the margin ([Embedding](embedding.md#call-stack-depth-limit)). A getter, a `toString`, a sort comparator or a generator's `next()` called from a built-in therefore fails cleanly whatever the frame bound. A spread call whose arguments would pass the end of the value stack throws the same error.

See [Execution limits](engine/README.md#execution-limits) for timeouts, instruction budgets and the memory limit.

## Proper Tail Calls

`Goccia.Compiler` sets bit 41 of an `opCall` or `opCallV` in tail position (ES2026 §15.10.1 IsInTailPosition, §15.10.2 HasCallInTailPosition): the value of a `return` or a concise arrow body, through `?:`, `&&`, `||`, `??` and a comma expression's last operand, in strict code that is not a generator or async function, with no try block, `using` declaration or `for-of` loop still to act after the call and no strict-types check of the function's return type (`TailEligible`, `CollectTailCalls`). A catch block without a finally, and a finally block, are tail positions.

The VM acts on the bit only once the frames are deep: past 1,024 (`TAIL_FLOOR`), or half a smaller `--max-stack` bound. There `Execute` replaces the calling frame with the callee's (`XTailCall`: the frame's upvalues closed, its handlers dropped, its `this` and arguments moved to its base, its return slot and kind kept), which is what PrepareForTailCall (§15.10.3) allows. `FastLoop` hands such a call to `Execute`, and the baseline JIT exits to the interpreter at it. Below the floor a tail call is an ordinary call in every tier, so stack traces keep their frames and compiled code its native calls and inlining. A construction's frame, a callee that is not a bytecode function, a generator or async callee, and another realm's function keep their frames (`XTailCallOk`). A chain of tail calls therefore holds at most about 1,024 frames however long it runs ([ADR 0187](adr/0187-g2-reuses-a-frame-for-a-tail-call-only-past-a-depth-floor.md), [Engine README](engine/README.md#proper-tail-calls)).

## Performance Direction

The engine's speed comes from the representation and from moving work out of the general interpreter:

- NaN-boxed values, so arithmetic on numbers allocates nothing and type tests are tag compares
- immediate operands for `x + k`, `x - k`, `++`/`--` and bitwise operators with a small integer constant, and compare-and-jump instructions for conditions, so a loop test is one instruction
- `TFuncTemplate.FastCall` (not async, no rest parameter, no `arguments` object): such a callee's frame is pushed directly, clearing only the registers past its arguments (`FillUndef`)
- `NoCaptures` and `NoHandlers`, computed by `FinishTemplate`, let a return skip closing upvalues and popping handlers
- inline caches on every property, global and method access (below), and constructor caches on the template (`CtorFnShape`, `CtorProtoSlot`, `FIShape`) so `new F()` finds the prototype and field initializer without lookups
- lazy compilation and the prelude snapshot, which keep start-up cost proportional to the code that runs
- native fast paths for prelude-backed APIs (RegExp, `String.prototype.replace`/`split`/`match`) while the objects involved are unmodified ([design.md](engine/design.md#built-ins))

Measured comparisons with QuickJS are in [docs/engine/README.md](engine/README.md#status) and [Benchmarks](benchmarks.md).

### Dispatch layout

FPC spills whole live ranges, the variable with the most interferences first. In `Execute`, which spans the whole instruction set, the dispatch variables (PC, the register base, the code pointer) therefore live in memory, and PC's store-to-load chain bounds the dispatch rate. `FastLoop` exists for that reason: it calls little, allocates only where an instruction must, and keeps its loop variables in registers. It reads operands from the instruction in memory through an instruction pointer rather than from a decoded word. Keep it that way:

- add a fast path to `FastLoop` only for an instruction that is hot across workloads, and put its slow path in a `noinline` helper (`XFastGetElem`, `XFastNative`)
- give a hot case's operands their own registers: read them as the parameters of a small `inline` function (`FastAdd`, `FastCompare`), not into `FastLoop`'s own variables. FPC gives each of those one place for the whole loop, for most of them memory, so the case would write its operands out and read them back at once
- keep managed types (strings, dynamic arrays) and `try` blocks out of `Execute`, `FastLoop` and their hot helpers: FPC gives such a function an exception frame and initialize/finalize calls on every call; check the disassembly for `fpc_pushexceptaddr`
- read a threadvar in a statement of its own in hot code; the units carry notes where FPC 3.3.1 miscompiled a combined access

### Inline Caches

Each `TPropIC` (`Goccia.Instructions`) belongs to one instruction, but for two pairs the compiler makes for one reference, each sharing a cache that at most one of the pair fills (so the verifier allows either order): a store to a global name before a value that runs code (an assignment, a Script's `var x = f()`, a destructuring target) resolves the name (`opHasGlobalRef`, which reads the cache) and stores to it (`opSetGlobalRef`, which fills it), and a `super` property's compound assignment or update reads and writes it (`opGetSuperB`, `opSetSuperB`, which use only the cache's key). The verifier of bytecode files refuses any other cache two instructions share: what one fills, another trusts, so a global read's cache, which holds a read-only global's slot too, would let a store write it.

- **Property gets** check the receiver's shape against `Poly0` inline. A second shape allocates `More`, for up to four entries in all. An entry records the receiver's shape and object kind, the prototype depth of the holder (up to `IC_MAX_DEPTH`, 8), each prototype's expected shape, and for dictionary-mode prototypes their version. An accessor entry (`Acc`) lets `FastLoop` call a bytecode getter inline.
- **Megamorphic sites**, whose four entries are full, look the receiver shape and key up in a shared 4,096-entry table before walking the chain.
- **Stores** record the receiver shape and slot, or for an adding store the transition's target (`NewShape`). A prototype change clears every cached add transition (`ForgetAddTransitions`); each cache is listed as it gets one (`CacheAddTransition`), so the change visits only those and not every cache of every template. An enum member's define (`opDefEnumMember`) is such a change when the enum is already some object's prototype, since the member is read-only, so its own cached add transition is taken only for an enum that is no prototype yet and any other goes to the uncached define, which gives the notice. An object that is not extensible can have a shape extensible objects share (`Object.freeze` and `Object.seal` change attributes along the transition tree), so every tier takes a cached add transition only for an extensible receiver and leaves any other to the uncached store, which refuses the add ([ADR 0208](adr/0208-cached-add-transitions-check-extensibility.md)). An assignment (`opSetProp`) and a class field's definition (`opDefField`, CreateDataPropertyOrThrow) fill their caches only from an `okPlain` receiver, and every tier takes such a transition only for an `okPlain` receiver too, the optimizing tier even where it knows the receiver's shape: an object of another kind can have the same shape while its own properties or its `[[Set]]` are not an ordinary object's, which only the uncached store or define sees. An array's `length` (which truncates it), a String object's `length`, an arguments object's `length` and a function's `prototype` before its first use ([Functions](value-system.md#functions)) are own properties no shape holds, and a typed array defines nothing for a canonical numeric name such as `NaN`.
- **Globals** cache the global object's shape and slot; a global lexical binding is cached by its index.

Shapes are outside the collected heap. A major collection retires the shapes of prototypes nothing reaches, and `ForgetRetiredShapes` (with the JIT's and the megamorphic table's counterparts) resets every cache that names one before a retired record can be reused ([design.md](engine/design.md#heap-and-gc)).

## Profiling

`--profile` reports through GocciaScript's profilers (`Goccia.Profiler`, `Goccia.Profiler.Report`), fed by `Goccia.Profile`; see [Profiling](profiling.md). Under the runtime profile every instruction runs through `Execute`'s counted path (no `FastLoop`, no compiled code), so the step hook sees each opcode, each consecutive pair, and whether a binary arithmetic or comparison instruction had two Number operands. Opcodes carry the engine's names (`GocciaOpcodeName`). Functions are timed from frame pushes; the preludes are not profiled and their cost is their caller's. Because profiling changes the tier code runs in, compare timings only between runs with the same profile flags.

## Runtime Error Diagnostics

A runtime fault names what the author wrote:

- **Call sites.** Each template's `CallSites` table maps a call or construct instruction to the callee's source text. When the callee is not callable or not a constructor, `XThrowNotFunction` and `XThrowNotCtor` use it, so `obj.missingMethod()` reports `obj.missingMethod is not a function` with a suggestion. The table is written to `.gbc` files, so loaded code reports the same message.
- **Binding names.** A temporal-dead-zone check (`opCheckHole`) names its binding from a constant, as does a const assignment (`Assignment to constant variable 'x'`). A module binding read too early is named through `ModSlotNameHook`.
- **Positions.** Every instruction has a line and column (`Lines`, `Cols`), also written to `.gbc` files.
- **Provenance.** `AttachStack` gives an engine-made error its `stack` when the language profile wants stack traces (`ProfileStackTraces`; the conformance host records only where the error was made). `ErrorStackProvenance` returns the stack as the engine wrote it, whatever the script did to the property since, and `TGocciaEngine` uses a structured link-error location when present, then the engine-recorded stack. A thrown value's own `stack` string cannot select a diagnostic source file. The CLI renders a code frame only for the entry or a file the run loaded as a module (`TGocciaEngine.ModuleLoaded`), never for a path a thrown value names or a module the host evaluated first.

See [Errors](errors.md) for the messages and stack format.

## Instruction Limit

`LimitsArm(TimeoutMs, MaxInstructions)` arms a run's limits. With an instruction budget, `Execute` decrements `InstrLeft` for every instruction and skips `FastLoop` (or, on a host without threads, enters `FastLoopCounted`, which decrements it too), and built-ins whose loops run as long as the script says poll the same counter (`PollInterrupt`), so one engine's count is exact and the same on every run (engines that share a budget take it in reserves, so a job's total is exact once they have all ended). A spent budget aborts with `Execution exceeded instruction limit of N`; no `catch` or `finally` runs. Under a budget the interpreter still enters compiled code (on entering or returning into a frame and at back edges), which charges its own instructions per block, so the count is the same with the JIT on and off ([ADR 0276](adr/0276-compiled-code-keeps-a-runs-limits.md)). See [Execution limits](engine/README.md#execution-limits).

## Binary Format

`Goccia.Artifact` writes and reads `.gbc` files:

- Magic: `GBC\0`
- Format version: `GOCCIA_GBC_VERSION` (213; older files must be recompiled)
- Runtime tag: `goccia-engine`
- Engine fingerprint: a hash of the opcode names and the intrinsic count (`EngineFingerprint`), so a build with another instruction set refuses the file
- Little-endian; strings are UTF-16 code units after a u32 length

The header continues with the source path and the compile profile (`TGocciaCompileProfile`'s fields, then the engine's unrestricted flag) and the kind (Script or Module). The body holds the source texts the templates' `Function.prototype.toString` ranges point into, the module record (`TModuleInfo`) or a Script's import text, and the top-level template with every nested function compiled eagerly. Constants carry explicit kinds (double, int32, special, string, BigInt decimal text), never raw value bits that could forge a pointer or a hole. A module record whose parts disagree, such as an import naming a request the record does not list, is refused ([Bytecode loading § Validation](bytecode-loading.md#validation)). Inline caches are stored as their keys. Code for a file names no global lexical binding by its index in the compiling engine's table (`SetArtifactCompile`); such bindings are found by name at run time.

Version 213 writes the index of a captured binding in `opGetUpv` and `opSetUpv` across B and C, so it can pass 65,535 ([#3120](https://github.com/frostney/GocciaScript/issues/3120)); the instruction is unchanged for a smaller index. Earlier versions kept it in B and refused the function.

`opGetGlobal`'s B is 1 where a non-arrow function reads an `arguments` that is off by default, so that the `ReferenceError` can name the switch; it is 0 everywhere else, and the verifier refuses any other value. The read itself is the same. A file of version 213 written before that has 0 there and runs as before, with the plain error.

Version 212 writes a function in two parts: what a closure is made from (its name, flags, registers, captures and source text, and which function of its parent initializes a class's fields), then the length of the rest and the rest itself, its code, tables and nested functions. A host's load can therefore step over a body and read it on the function's first call (`aloLazyBodies`, [Bytecode loading § Embedding](bytecode-loading.md#embedding)). Every load checks that a body it reads is as long as the file says. Earlier versions wrote which function initializes the fields last, after the nested functions, and no length.

Version 211 writes each module request with its import type apart from its specifier: the type's length in decimal digits, U+0001, the type, then the specifier as written (`ModuleRequestKey`), so a specifier that holds U+0001 is never read as a typed request. Earlier versions wrote an untyped request as its specifier and a typed one as the specifier, U+0001 and the type; the verifier refuses a request that is not in the new form. An entry's import name is a name or one of the kinds of import that are not of a name, written as `*namespace*`, `*defernamespace*` and `*source*`; a string import name with one of those texts (`import { "*namespace*" as x }`) is written with U+DC00 before it, a lone surrogate no name holds, so the two are never read as each other ([#3660](https://github.com/frostney/GocciaScript/issues/3660)). A file of version 211 written before that change holds such a name as the kind's own text, so the name reads as the kind, as it ran when the file was written; one that held `"*defernamespace*"` as a name without an `import defer` of the same module is refused by the record check ("module request missing from the deferred evaluation order") and must be compiled again. A kind written in its in-memory form, a lone U+D800 and the kind's name, is refused too.

Version 210 resolves the global name of every assignment, non-strict ones and names in patterns included, before a value that runs code: `opHasGlobalRef` asks for the name, and the new `opSetGlobalRef` stores by that answer. Earlier versions did so only for compound assignments and strict code's plain ones, the latter with `opThrowConst`'s B = 2, which the verifier now refuses.

Version 209 marks in `opSetGlobal`'s B operand a store that asks a global object with a `Proxy` or a deferred module namespace on its prototype chain for the name once and not twice: an earlier instruction resolved the reference, or, for a block's function copied to the global object (Annex B), no reference is resolved; earlier versions left B at 0. Version 208 adds a fourth kind of `opThrowConst` (B = 4), a `TypeError` whose message is the constant C, which an `enum` member without an initializer throws when the member before it is no Number ([ADR 0303](adr/0303-enum-members-without-an-initializer-count-up.md)). Version 207 carries a regular expression literal's canonical flags bitmask in `opRegExp`'s B operand and its pattern's 24-bit constant index in C, and moves the enumerable and private-accessor flags of `opDefGetter`, `opDefSetter`, `opDefGetterC`, `opDefSetterC` and `opAddPriv` from bit 15 of B into C so every register operand keeps all 16 bits. Version 206 adds `opJNotArrIdx`: array destructuring of a few elements reads an array's elements by index when its iteration would read them the same way, and goes through the iterator otherwise; earlier versions always went through the iterator. Version 205 defines an `enum` declaration's members with `opDefEnumMember` on the enum object itself, made with a null prototype before the first initializer, which `INTRINSIC_ENUM_FINALIZE` now finishes in place; earlier versions defined them writable on a scratch object the helper copied. Version 204 passes an `enum` declaration's member names, in declaration order, to the helper that makes the enum (`INTRINSIC_ENUM_FINALIZE`); earlier versions called it without them. Version 203 stores the name of the binding each upvalue captures, after its descriptor, which a host reads through `ClosureCaptureName` ([Embedding](raw-values.md#reading-a-closure)). Version 202 adds strict-types type codes to a Script's global declarations: one per global lexical binding (none when no binding is typed) and the typed `var` names with their codes, which tag the global object's properties at run time. Version 201 retains the v200 register instruction layout. Each import binding and indirect export in the module record stores the line and column of its declaration. The linker uses those coordinates when multiple declarations share one module request. Side-effect imports and bare `export *` still use the request location. Script artifacts preserve these locations through their import text.

Binary loading is a validation boundary. The reader bounds every length and count against what is left, limits files to 64 MiB (`GOCCIA_GBC_MAX_FILE_BYTES`) and nesting to 256 functions (`GOCCIA_GBC_MAX_DEPTH`), rejects unknown opcodes, flags and constant kinds, and rejects trailing bytes. The verifier (`VerifyHead`, `VerifyTables`, `VerifyCode`) then checks every operand of every instruction against the template's registers, constants, caches, upvalues and children; that each cache belongs to one instruction or to one of the compiler's pairs ([Inline Caches](#inline-caches)), in one pass over the code; jump targets; a terminator at the end; the same exception handler depth on every path to an instruction; the global-declaration and generator prologues; and direct-eval caller descriptions. It refuses instructions the compiler never emits and rewrites every suspension to keep all its registers. What the code cannot show (a register holding the array, object, closure, private name or module cell table an instruction trusts it to hold) is checked at run time for templates read from a file (`TFuncTemplate.Loaded`, `Trusting`): `Execute` checks it, `FastLoop` and the baseline JIT hand those instructions to `Execute`, and the optimizing tier leaves a template that holds one of them alone. A module's cell table is an object of its own kind (`okModCells`, its cells in `Aux1`): code from a file that copies it where JavaScript reads it hands over an empty, non-extensible object with a null prototype, never an array of cells. Class field definitions (`opDefField`) and enum member definitions (`opDefEnumMember`) are checked in every tier that runs them, and an enum member's definition in a template read from a file never takes or fills its inline cache: the cached transition is right only for the object the declaration made, which a file need not put in the register.

`GOCCIA_ARTIFACT_ROUNDTRIP=1` writes, reads and verifies every compiled Script and module before it runs; `GOCCIA_ARTIFACT_SCRAMBLE=<seed>` corrupts register operands after reading to test the run-time checks. [docs/engine/README.md § Bytecode files](engine/README.md#bytecode-files) lists the test scripts.

## Design Rationale

The engine was built to answer whether an FPC engine designed for speed can match QuickJS while passing test262 ([Engine README](engine/README.md)). The VM is specific to GocciaScript: its instructions encode JavaScript semantics directly, and it shares one object model and heap with the built-ins.

### Why Register-Based?

Register bytecode needs fewer instructions per operation than a stack machine: an instruction names its operands, so `a + b` on two locals is one `opAdd` with no pushes or pops, and locals that are never captured never leave their registers. The compiler follows Lua's model: locals in registers, captured locals reached through upvalues that close when their scope ends.

### Why FastLoop beside Execute?

FPC's register allocator gives the dispatch variables of a function as large as `Execute` no machine registers. Splitting the hot instructions into `FastLoop` keeps a small loop that FPC compiles well, while `Execute` stays the single place that implements every instruction completely.

### Why Three Tiers?

The interpreter runs everything and is the fallback for every exit. The baseline JIT removes dispatch and operand decoding for hot templates without changing the frame layout, so it can stop at any instruction. The optimizing tier removes boxing and redundant checks in hot regions and inlines small callees, and relies on the baseline code for every exit and deoptimization.

### Compiler-Side Desugaring

The compiler lowers syntax to existing instructions where a dedicated opcode would add nothing:

- `?.`, `??` and `??=` compile to `opJNullish` and `opJNotNullish` jumps
- `&&`, `||` and `!` in a condition become chains of jumps on each operand (`BranchTrue`, `BranchFalse`), except under coverage, which keeps each operator's branch records
- `for-of` uses `opGetIter`, `opIterNext` and `opIterClose`; `for-in` uses `opForIn`, whose key iterator steps without a call
- array destructuring in a declaration whose elements are plain names (or elisions) first tests its source with `opJNotArrIdx`: a plain array that an intrinsic array iterator would read the same way (its first elements present, no `return` for the closing to call) has those elements read by index with `opGetElem`; any other source takes the iterator path
- a hole in an array pattern reads `done` from the iterator's result and not `value` (`opIterCallNext`, `opIterCheckObj`, `opGetProp`); the engine's own array, Map, Set and string iterators, and a generator without `yield*`, make a result object no code can observe, so there the hole takes `opIterNext`, which makes none (`opJNotArrIdx` with count 0 asks)
- `using` and `await using` call the disposal helpers (`Goccia.Disposal`) held under internal keys on the global object
- decorators, enums and pattern matching call helpers of the `builtins5` prelude through `opIntrinsic` (`INTRINSIC_*` in `Goccia.VM`)
- in a prelude, a call of `CreateDataPropertyOrThrow(O, P, V)`, a name no declaration shadows, is `opDefFieldC`, the
  instruction a class's computed field uses: the engine's own code defines a data property without a call
  ([Adding built-in types](adding-built-in-types.md#captured-intrinsics), [ADR 0213](adr/0213-preludes-define-data-properties-in-one-instruction.md))

### Compatibility Scope Helpers

The language profile (`TLangProfile` in `Goccia.Core`) decides which sloppy-mode forms compile. An unrestricted profile, used by the conformance host and the preludes, has them all; a restricted one has only those its compatibility flags name ([Language](language.md)).

- **Non-strict code** (`--compat-non-strict-mode`). Without it every Script and function is strict, except, in every profile, the body of a function that the `Function` constructor or one of its generator and async counterparts made and the source given to `ShadowRealm.prototype.evaluate`, each non-strict unless it has a `"use strict"` directive ([Strictness Guarantees](language.md#strictness-guarantees)). With it, a non-strict function's `undefined` or `null` `this` becomes the global object at call time (ES2026 §10.2.1.2 OrdinaryCallBindThis). Assignment to an unresolvable name goes through `opSetGlobal`, or `opSetGlobalRef` when the value runs code or the name stands in a destructuring pattern, which creates a global property in sloppy code and throws a `ReferenceError` in strict code; `delete` of a global name is `opDelGlobal`.
- **`with`** (§14.11). The object is converted once (`opWithObj`) into a hidden local; each identifier the body may resolve through it is tested with `opWithHas` (honouring `@@unscopables`) before `opWithGet` or `opWithSet`, falling back to the ordinary binding.
- **`arguments`** (`--compat-arguments-object`). A function that reads `arguments` gets an object in a register (`ArgsReg`). It is mapped (§10.4.4.7 CreateMappedArgumentsObject) when the function is non-strict with simple parameters and the compiler cannot rule out aliasing (`MappedArgs`); otherwise it is unmapped (§10.4.4.6). Arrows and eval code use the enclosing function's. A read of `arguments.length` builds no object when nothing else needs one: in a strict function that is not an arrow, a generator or an async function, the compiler emits `opArgCount`, which reads the frame's argument count (`Argc`), and when a later use of `arguments` needs the object after all, it turns each such site back into `opGetLength` on `ArgsReg` before the function is finished. A non-strict function keeps the object, as `f.arguments` reads it from outside the function, and a generator's or async function's resumed frame does not keep its count, so those always build it ([#3629](https://github.com/frostney/GocciaScript/issues/3629)).
- **`var`** (`--compat-var`). A function's `var` bindings are registers; a Script's top-level `var` and function declarations become global object properties through `opDeclGlobals` and `opDefGlobalFunc`.

### Compiler Optimizer

`Goccia.Compiler` does no constant folding and no separate optimization pass. Its choices are local to the expression being compiled:

- `x + k` and `x - k` with a small integer literal become `opAddI` or `opSubI` (`x - 0` stays a subtraction, to keep `-0 - 0` as `-0`); bitwise and shift operators with an int32 literal take the immediate forms
- a relational or strict-equality test in a condition becomes one compare-and-jump instruction
- an operand already in a register is read in place, and copied first only when a later operand may change it (`OperandMayChange`)
- a lexical binding gets a temporal-dead-zone check only where a read can precede its declaration

Type speculation, unboxing and inlining belong to the optimizing tier, which works from the values it observes rather than from static proofs.

### Compiler Type Inference

The compiler does not infer types to select instructions: arithmetic always compiles to the generic opcodes, and the optimizing tier specializes them at run time. The only static typing is strict-types: `StrictTypeCode` maps an annotation, or without one an initializer's evident type (a literal, template, object or array literal, function or construction), to an `opCheckType` code through `Goccia.Types.LocalType`, and every later store into that binding is checked; a function's return annotation maps to a code the same way (`ReturnAnnotationToLocalType`, which leaves a type predicate unchecked) ([Type Annotations](type-annotations.md)).

### How Opcode Additions Work

Add an opcode only when an operation is common and its semantics are settled; prefer lowering syntax to existing instructions, or a flag in an operand when it is a mode of an existing instruction. A new opcode needs:

- its `Execute` case, and a `FastLoop` case only if it is hot
- a decision in `Goccia.ArtifactVerify.inc`: operand checks, or refusal in files; if it trusts a register's kind, membership in `KIND_TRUSTING_OPS` and a run-time check for loaded templates
- the baseline JIT's handling in `JitInstr0`, or nothing (the code then exits to the interpreter at it), and the optimizing tier's in `OInstr`, or a side exit
- regenerated bytecode: the new enum changes `EngineFingerprint`, so existing `.gbc` files are refused; the prelude snapshot is checked only against the prelude sources, so build with `lwpt build`, which compiles the preludes again and embeds the new snapshot

## Related documents

- [Engine README](engine/README.md) — status, build, limits, applications, gates
- [Engine design](engine/design.md) — values, heap, objects, execution and compilation in brief
- [Precompiled bytecode modules](bytecode-loading.md) — `.gbc` files from the bundler and runner
- [Architecture](architecture.md) — source pipeline and engine layers
- [Garbage Collector](garbage-collector.md) — the heap the VM shares
- [Core patterns](core-patterns.md) — recurring Pascal conventions
- [GocciaScript Context](../CONTEXT.md) — canonical project terminology

## Contributor Notes

- A `TValue` held in a Pascal local is stale after any allocation: root it (`PushRoot`, `RootAt`) or re-read it from a rooted place. `scripts/engine/gcstress.sh` finds the misses.
- `Execute` uses `goto` for its reload and unwind paths and has no Pascal `try`; keep JavaScript exceptions on the handler stack and `Pending`, never Pascal exceptions, inside the dispatch loop.
- A throw that a native entry cannot catch leaves through `Execute(StopFrame, ...)` returning `False` with `Pending` set; natives return `False` the same way.
- Keep the operand meanings in `Goccia.ArtifactVerify.inc` in step with `Execute`: the compiled tiers check nothing themselves, so the verifier and `Execute`'s run-time checks are the bound for code read from a file.
- The engine's Pascal is outside `lwpt format`; follow the surrounding style.
- Run the engine gate for VM changes ([Engine README § Gate](engine/README.md#gate)), with GC stress for anything near allocation or rooting, and the artifact round-trip and tamper tests for instruction or verifier changes.
