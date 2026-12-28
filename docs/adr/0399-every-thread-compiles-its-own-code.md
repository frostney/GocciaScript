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
library that the host opens with `dlopen` it is not: the system gives each thread its variables on first use, in a
block somewhere on the heap, so the JIT turned itself off there.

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
- **A compiled loop starts at a multiple of 32 bytes** (`JitAlignLoop`). A RIP-relative access is two bytes shorter than
  one through `%fs`, which moves all code after it. Where a loop then lay decided its speed: on an AMD EPYC 9V45, with
  not one instruction more, benchmarks that read an object's fields in a short loop ran up to 16% slower. Aligned, they
  run as before, and code that comes before a loop no longer changes the loop's speed. Multiples of 16 did not do it on
  the 9V45.
- **The checks at a back edge and of the instruction count compare with `r13`,** whose low half is zero in compiled
  code. Intel's processors run a compare and its branch as one step, but not when the compare has both a RIP-relative
  operand and a constant.
- **Compiled code reads a missing property without the engine's help.** `JitICGetHitCode` finds the key's absence in the
  engine-wide cache also while the property's own cache has room. Before, each such read called `ICGetMiss`.
- **Without a place, the engine interprets.** When the address space near the block is taken, or the system refuses the
  mapping or the right to execute it, the engine stops compiling, keeps the code it has, and the library's
  `goccia_uses_jit` gives 0 if it has none. The thread's next engine looks again.
- **A thread that captures an image for cloned engines interprets**, so an image still holds no compiled code
  (ADR 0274).

## Alternatives

Each was built into the engine and run on the 438 benchmarks, in a program and in a library opened with `dlopen`, on six
runners with five models of processor, five runs at another place of the stack each. The figures are the geometric means
of the medians against the program as it was:

| How compiled code reaches the variables | In a program | In a library |
| --- | ---: | ---: |
| `%fs` and a constant, as before | 1.000 | does not work |
| `%gs`, set to the block on every way in and back on every way out | 1.000 | 0.862 |
| A base register of the engine's own (`r15`) | 0.997 | 0.861 |
| RIP-relative, the choice | 1.000 | 0.865 |

- **`%gs`** costs on each way in and out: 11 to 29 ns with the instructions that read and write it directly, and 0.4 to
  1.3 µs with the system call that older kernels and processors need. A signal handler of the host's that arrives while
  a script runs sees the engine's `gs`.
- **A base register** takes one from the optimizing tier, and every stub and callback has to keep it.
- **The distance from `%fs`, read when the library is loaded,** works only for variables in the block that the system
  reserves at the start of the process. It keeps at most a few hundred bytes free there for libraries that come later,
  and the engine has 84 KiB of variables. The distance to a block of its own differs from thread to thread.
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
- A program runs the 438 benchmarks at 1.001 to 1.008 times its speed before (geometric means on ten machines with five
  models of processor, five layouts of the program each). Benchmarks that read a missing property gain 11 to 51%. Some
  short ones lose: `recursive sum to 50` of `closures.js` up to 8% on an Intel Xeon 8573C, where it depends on the place
  of its code, the parsers of `csv.js` up to 7% on the same processor, and `await` in `async-await.js` up to 8% on an
  EPYC 7763. No benchmark's ranges lie apart on the slower side on more than two of the five models.
- A library runs scripts compiled, at 0.84 to 0.88 of the program's speed on the 438 benchmarks, depending on the
  processor. Compiled code is not what differs. The engine's own Pascal code asks the system for the address of its
  variables once in each routine that uses one (`__tls_get_addr`), and small routines, such as those that allocate or
  read a property, do little else. Building a program as position-independent code, without that call, costs it about 1%.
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
