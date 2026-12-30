# Every thread compiles its own code, which names the thread's variables by their distance

**Date:** 2026-12-27
**Area:** `jit`, `engine`, `embedding`
**Supersedes in part:** [ADR 0276](0276-compiled-code-keeps-a-runs-limits.md): that one thread compiles at a time, and
`JitClaimThread` and `JitReleaseThread`, which handed the JIT from thread to thread. Its other decisions stand, and
`JitInterpretThread` still keeps a thread in the interpreter.
[ADR 0194](0194-jit-code-mappings-are-sealed-read-execute.md): that the shared stubs live until the process ends.
[ADR 0274](0274-engine-clone-from-a-verified-image.md): that the JIT compiles only on the thread that holds it.
**Related:** [The JIT](../bytecode-vm.md), [Shared Library](../build-system.md#shared-library),
[ADR 0186](0186-g2-serializes-every-core-before-new-jit-code-runs.md),
[ADR 0387](0387-a-thread-holds-several-engines-and-a-call-makes-its-own-current.md),
[#3514](https://github.com/frostney/GocciaScript/issues/3514), [#823](https://github.com/frostney/GocciaScript/issues/823)

## Context

The engine's state is its thread's threadvars. Compiled code named them by their distance from `%fs`, the register that
points at a thread's own data on Linux x86-64. In a program that distance is the same constant in every thread. In a
library that the host opens with `dlopen` it is not: each thread gets its variables on first use, in a block of its own
somewhere in the address space. Up to Free Pascal 3.3.1+22 the C library takes the block from its heap, mostly too far
from `%fs` for an instruction to name, so the JIT turned itself off there. From 3.3.1+23 the compiler's run-time library
maps the block, mostly near enough, but each thread's block still lies at a distance of its own.

One thread of a process compiled, and the others ran the interpreter: the compiler's buffers were the process's, and so
were the stubs that all compiled code calls. A host with an engine for each request, or a test runner with a worker for
each core, had compiled code on one of them.

## Decision

**Compiled code belongs to the thread that compiled it, and reaches the thread's variables at a fixed distance from the
instruction itself** (RIP-relative addressing).

- **Code lies near the variables.** `JitMapNear` maps it within 2,000 MiB of the thread's block, so that the signed
  32-bit displacement reaches. `JitPublish` writes each displacement once the place is known. No register is given up,
  and nothing changes at an entry, a return, a call into Pascal or an exception. A program and a library run the same
  code. A host that uses `gs` finds it untouched, also in a signal handler that interrupts compiled code.
- **The compiler's variables are threadvars, and the shared stubs are the thread's.** Threads compile at the same time
  without a lock. No code is seen by another thread, so an engine that ends takes nothing away from one. Several engines
  of a thread (ADR 0387) share the stubs, which read the thread's variables, whichever engine they are at that moment;
  a function's code goes with its engine. The last engine of a thread that compiled frees the stubs and the buffers.
- **Optimized code keeps its jump targets away from the end of a 64-byte cache line.** A RIP-relative access is two
  bytes shorter than one through `%fs`, which moves all code after it, and where a jump lands in its line decides the
  speed of hot code. The benchmark `Richards` of Are We Fast Yet spends nearly half its time in one optimized loop, with
  the same instructions before and after this change. It ran up to 7% slower, and over 34 placements of that loop on
  three processors its time followed the number of cache lines the processor enters (correlation 0.75).
  - A loop's header starts at a line, in both tiers (`JitAlignLine`).
  - Another target that would leave 16 bytes or fewer in its line starts at the next one, in the optimizing tier
    (`JitAlignTarget`). In the baseline tier the same rule gained nothing and made its code 6% longer.
  - Either part alone is not enough. With loops aligned to 32 bytes and nothing else, `Richards` ran 5 to 6% slower on
    Intel's Xeon 8573C and 6975P-C. With the rule for other targets and loops left where they fell, benchmarks that
    read an object's fields in a short loop ran up to 27% slower on an AMD EPYC 9V45 in one of five placements; with
    loops at a line it was up to 10%, and with loops at 32 bytes up to 30%.
- **The checks at a back edge and of the instruction count compare with `r13`,** whose low half is zero in compiled
  code. A compare of a RIP-relative operand with a constant takes two places in the cache of decoded instructions of
  Intel's Sandy Bridge processors, one with a register takes one.
- **Compiled code reads a missing property without the engine's help.** `JitICGetHitCode` finds the key's absence in the
  engine-wide cache also while the property's own cache has room. Before, each such read called `ICGetMiss`.
- **Without a place, the engine interprets.** When the address space near the block is taken, or the system refuses the
  mapping or the right to execute it, the engine stops compiling, keeps the code it has, and the library's
  `goccia_uses_jit` gives 0 if it has none. The thread's next engine looks again.
- **A thread that captures an image for cloned engines interprets**, so an image still holds no compiled code
  (ADR 0274).

## Alternatives

Each was built into the engine with Free Pascal 3.3.1+22 and run on the 438 benchmarks, in a program and in a library
opened with `dlopen`, on six runners with five models of processor, five runs at another place of the stack each. The
figures are geometric means of the medians, in the program against the program as it was, in the library against the library with the choice:

| How compiled code reaches the variables | In a program | In a library |
| --- | ---: | ---: |
| `%fs` and a constant, as before | 1.000 | does not work |
| `%gs`, set to the block on every way in and back on every way out | 1.000 | 0.997 |
| A base register of the engine's own (`r15`) | 0.997 | 0.995 |
| RIP-relative, the choice | 1.000 | 1.000 |

- **`%gs`** costs on each way in and out: 11 to 29 ns with the instructions that read and write it directly, and 0.4 to
  1.3 µs with the system call that older kernels and processors need. A signal handler of the host's that arrives while
  a script runs sees the engine's `gs`.
- **A base register** takes one from the optimizing tier, and every stub and callback has to keep it.
- **The distance from `%fs`, read when the library is loaded,** works only for variables in the block that the system
  reserves at the start of the process. It keeps less than 2 KB free there for all libraries that come later (glibc
  2.39), and the engine has 84 KiB of variables. Free Pascal 3.3.1+23 puts a pointer to the thread's block there, not the
  variables: the distance to the block differs from thread to thread, so no one distance serves the library's code.
- **`%fs` where it reaches, RIP-relative elsewhere,** keeps two forms of every access. A small test that counts a
  variable down in memory took 2.5 ns a step through RIP-relative addresses on a Xeon 8573C and 0.5 ns through `%fs`;
  on an EPYC 9V45 it was 0.25 ns and 1.7 ns. The engine's programs show no such difference: on the 8573C the two forms
  ran the 14 programs of Are We Fast Yet, `closures.js` and `csv.js` equally fast (0.9997).
- **A lock around one shared compiler** would keep one copy of the code, but the code of every thread would then need the
  variables' address handed to it, which is the base register again.

## Consequences

- **Equal blocks of code a multiple of 16 bytes apart can be slow on an AMD EPYC 7763.** While `ICGetMiss` was called,
  the benchmark `with defaults` of `destructuring.js`, which reads three missing properties, was 13 to 15% slower there
  than with accesses one byte longer, on three machines, over 32 places of the function each and with the same number of
  instructions. How it compared with the program as it was varied from run to run. Its three blocks lay 176 bytes apart.
  Moved apart by 1 to 33, 48, 64 and 80 bytes more, they were slow at 16, 32, 48, 64 and 80, in between at 15 and 17, and
  fast at the others. What in the processor does it is not known. A change of an instruction's length can bring it about
  or end it, so compare such a loss at other distances before looking for more work.
- A program runs the benchmark suite in 0.988 to 0.998 of its time before and Are We Fast Yet in 0.976 to 0.998
  (geometric means for each machine, 13 with 15 placements of the engine and the stack, 14 with five; the EPYC 9V74
  was measured last, three machines with 15 placements). Code compiled in the suite and in Are We Fast Yet is 0.9%
  longer than with loops aligned to 32 bytes. These gain the most, as time against the time before; `with defaults`
  and its like read a missing property:

  | Benchmark | Intel 6975P-C | Intel 8573C | Intel 8370C | EPYC 7763 | EPYC 9V45 | EPYC 9V74 |
  | --- | ---: | ---: | ---: | ---: | ---: | ---: |
  | `destructuring.js`: `with defaults` | 0.69 | 0.69 | 0.65 | 0.78 | 0.70 | 0.85 |
  | `destructuring.js`: `map with defaults in destructuring` | 0.88 | 0.88 | 0.90 | 0.88 | 0.92 | 0.87 |
  | `property-access.js`: `mixed-shape literals across 1000 literals` | 0.85 | 0.77 | 0.99 | 0.97 | 0.98 | 0.96 |
  | `objects.js`: `create simple object` | 0.88 | 0.85 | 0.94 | 0.94 | 1.00 | 0.92 |
  | `arraybuffer.js`: `ArrayBuffer.isView` | 0.91 | 0.92 | 0.96 | 0.90 | 0.96 | 0.96 |
  | `error-event.js`: `empty ErrorEvent` | 0.93 | 0.91 | 0.95 | 0.93 | 0.91 | 0.93 |
  | `numbers.js`: `integer arithmetic` | 0.90 | 0.89 | 1.00 | 0.93 | 1.01 | 0.90 |
  | `destructuring.js`: `object parameter` | 0.92 | 0.94 | 0.90 | 1.01 | 0.95 | 0.97 |
  | `modules.js`: `read multiple JSON properties` | 0.93 | 0.98 | 0.89 | 0.95 | 0.95 | 0.97 |
  | `typed-arrays.js`: `reduce (sum)` | 1.00 | 1.01 | 0.95 | 0.79 | 1.00 | 1.00 |
  | Are We Fast Yet: `Richards` | 0.95 | 0.94 | 0.97 | 0.96 | 0.95 | 0.92 |
  | Are We Fast Yet: `List` | 0.88 | 0.98 | 0.90 | 1.04 | 0.97 | 0.94 |
  | Are We Fast Yet: `Bounce` | 0.94 | 0.94 | 0.96 | 1.00 | 0.98 | 0.96 |

  These are more than 3% slower, as the median of the machines with that processor. The 8573C and the 8370C were one
  machine each in the run with 15 placements, so a benchmark counts there only if a machine with five shows it too. On
  the 7763 and the 9V45, the figures of `closures.js`, `csv.js`, `destructuring.js`, `objects.js` and `property-access.js`
  take in a second run with 15 placements on three more machines each, and `List` comes from that run:

  | Processor | Benchmark and its time against the time before |
  | --- | --- |
  | Intel Xeon 6975P-C | `classes.js`: `inherited static getter` 1.06; `typed-arrays.js`: `indexOf()` 1.05; `atomics.js`: `load and store Int32Array` 1.04; `uint8array-encoding.js`: `medium (450 bytes)` 1.04; `json.js`: `parse nested object` 1.03, `parse simple object` 1.03 |
  | Intel Xeon 8573C | `intl.js`: `sort short string list` 1.17; `float16array.js`: `reverse()` 1.16, `slice()` 1.11, `toSorted()` 1.03; `typed-arrays.js`: `indexOf()` 1.10, `reverse()` 1.08, `slice()` 1.03; `closures.js`: `recursive sum to 50` 1.04; `uint8array-encoding.js`: `large (4096 bytes)` 1.04; `csv.js`: `stringify array of objects` 1.04, `stringify array of arrays` 1.03; `weak-collections.js`: `get lookups (50 entries)` 1.03; Are We Fast Yet: `Permute` 1.03; `json.js`: `parse nested object` 1.03; `numbers.js`: `Number.isNaN` 1.03 |
  | Intel Xeon 8370C | `float16array.js`: `reverse()` 1.08; `json.js`: `parse nested object` 1.04 |
  | AMD EPYC 7763 | `float16array.js`: `slice()` 1.10; `objects.js`: `property read` 1.09; `strings.js`: `indexOf and includes` 1.08, `identity tag, no substitutions` 1.06, `trim operations` 1.04, `string concatenation` 1.04, `toUpperCase and toLowerCase` 1.04, `slice and substring` 1.04; `temporal.js`: `Duration.total days relative to PlainDate` 1.07; `generators.js`: `for...of over object generator` 1.05, `class generator method` 1.04; `file.js`: `slice of a File` 1.05; `csv.js`: `stringify array of arrays` 1.05; `arraybuffer.js`: `byteLength access` 1.05; `for-of.js`: `for...of with Set (10 elements)` 1.04; `collections.js`: `delete entries` 1.04, `evict first value with for...of break (2,000 adds, 100 kept)` 1.04, `evict first key (2,000 sets, 100 kept)` 1.04; Are We Fast Yet: `List` 1.04; `closures.js`: `fn.call` 1.04, `fn.apply` 1.03; `destructuring.js`: `with renaming` 1.04, `swap variables` 1.03; `classes.js`: `private field access` 1.04, `50 instances via Array.from` 1.03; `regexp.js`: `test() on a global regex` 1.03 |
  | AMD EPYC 9V45 | `regexp.js`: `match() with global regex` 1.08, `RegExp(existingRegex) returns the same regex` 1.05, `search() with regex` 1.05; `tsv.js`: `stringify array of arrays` 1.08, `stringify array of objects` 1.07; `async-await.js`: `await with try/catch` 1.08, `await non-Promise value` 1.06, `single await` 1.05, `nested async function call` 1.04; `arrays.js`: `map inside map (5x5)` 1.07, `flatMap` 1.05, `filter inside map (5x10)` 1.04, `flat nested array` 1.03; `destructuring.js`: `map with array destructuring` 1.06, `filter with array destructuring` 1.04, `map with nested destructuring` 1.04; `classes.js`: `private field decorator` 1.06; `atomics.js`: `notify with no waiters` 1.05; `strings.js`: `tag with 3 substitutions` 1.04, `tag accessing .raw array` 1.03; `weak-collections.js`: `has checks (50 entries)` 1.04; `for-of.js`: `for-await-of with sync array` 1.04; `numbers.js`: `Number.isFinite` 1.03; `property-access.js`: `class instance fields across 1000 instances` 1.03, `object literal fields across 1000 literals` 1.03; `csv.js`: `parse 10-row CSV` 1.03 |
  | AMD EPYC 9V74 | `strings.js`: `indexOf and includes` 1.16; `regexp.js`: `match() with global regex` 1.07, `search() with regex` 1.04, `split() with regex separator` 1.03; `arrays.js`: `Array.of 10 elements` 1.07; `numbers.js`: `toString radix 7 past 2^53 (shortest digits)` 1.06, `valueOf` 1.04, `Number.isFinite` 1.03; `uint8array-encoding.js`: `medium (600 chars)` 1.06, `large (5464 chars)` 1.05, `setFromBase64 (450 bytes)` 1.05, `toBase64 → fromBase64 (450 bytes)` 1.04; `base64.js`: `medium base64 (600 chars)` 1.05, `atob(btoa(medium))` 1.03; `iterators.js`: `Iterator.from({next}).reduce — 50 elements` 1.05; `arraybuffer.js`: `slice empty range` 1.04; `typed-arrays.js`: `Int32Array.of(1, 2, 3, 4, 5)` 1.04; `weak-collections.js`: `get lookups (50 entries)` 1.04, `has checks (50 values)` 1.03 |

  None of them does more work: each runs at most 0.3% more instructions than before, not counting the no-ops in front of
  loops (0.5% in `Permute`, 0.6% in `List`, 1.6% in `NBody`). Many run at two speeds, before and now, depending on where
  the engine's own code and the stack lie, so in all but `Permute` and `List` the slowest placement before is slower than
  the fastest now. On the 9V74 that holds for every benchmark and program.
- Not every loss comes from the placement. On the 9V74, `Array.of 10 elements` and `match() with global regex` are slower
  in each of the 15 placements on all three machines. The rows that decode base64 (`base64.js` and
  `uint8array-encoding.js`) are 3 to 6% slower there together, in 8 to 13 of the 15. All of them do the same work as
  before, and what in the processor makes them slower is not known.
- On the 7763, `slice()` of `float16array.js` has its slow speed in all 15 placements, and had it in 8 or 9 before.
- A library runs scripts compiled, by the same code as a program. The engine's own Pascal code still looks up the
  address of the thread's block once in each routine that uses one of its variables, which a program does not have to.
  Up to Free Pascal 3.3.1+22 that is a call of the C library (`__tls_get_addr`), from 3.3.1+23 it is two loads.
- Each thread that compiles has the code, the stubs and the compiler's buffers for itself.
  A host whose threads each make an engine and run one script, medians of seven runs on four cores of an AMD EPYC
  9V45. Before, the main thread held the JIT, as in any host that did not hand it on, so no script was compiled:

  | | Time before | Time now | Memory before | Memory now |
  | --- | ---: | ---: | ---: | ---: |
  | 32 threads, 40 million loop steps each | 11.5 s | 2.8 s | 128.0 MiB | 132.5 MiB |
  | 32 threads, 280,000 loop steps each | 149 ms | 102 ms | 128.0 MiB | 132.4 MiB |

  The JavaScript suite in `GocciaTestRunner`, whose files are short and where one of the workers compiled before, takes
  82 to 84 s in place of 81 to 82 s, 6% more processor time and up to 3% more memory: compiling does not pay for itself
  there.
- `JitClaimThread`, `JitReleaseThread` and `JitTakeThread` are gone: a host has no thread to choose. Runs whose engines
  have a thread each compile without them, and a thread that should interpret says `JitInterpretThread(True)`.
- A thread can lack a place although memory is free: when the stacks of other threads fill the 4 GB around its
  variables. That takes about 64 threads with stacks of 64 MiB, made before the thread compiles anything.
- An engine that is not freed before its thread ends leaves its code behind, as it leaves its heap (ADR 0387), unless
  the host runs the thread's clean-ups (`RunThreadvarCleanups`), which give back the code of the current one.
- `scripts/engine/jit-thread-test.pas` compiles, runs and frees engines on several threads at once. Each thread sets a
  `gs` of its own, and every callback from compiled code checks it.
- `scripts/library/library-test.c` does the same from C. It compares the registers a function has to preserve after
  every run, also one that ends with an error, and `gs` after every call and in each signal handler that interrupts a
  script. It fills the address space near the variables, refuses the right to execute, and checks that no mapping of
  code is left after the last engine and after `dlclose`.
- The JavaScript suite and the JIT's own tests also run with the engine built as a library
  (`scripts/library/program-as-library.sh`).
