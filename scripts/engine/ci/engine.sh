#!/usr/bin/env bash
# The Engine workflow's `engine` job (Linux x86-64): the limits, the bytecode files, embedding and the JIT.
# step.sh says how to add a test.
set -euo pipefail

cd "$(dirname "$0")/../../.."
# not a step, which a broken step.sh could pass
bash scripts/engine/ci/step-test.sh || { echo "::error::scripts/engine/ci/step.sh fails its own test"; exit 1; }
# shellcheck source=scripts/engine/ci/step.sh
source scripts/engine/ci/step.sh

# prints-ok.sh decides whether a script that ends with `ok` passed
step "A script that prints ok and then fails or crashes fails its test" <<'STEP'
bash scripts/engine/ci/prints-ok-test.sh
STEP

# CI does not run the whole GC stress pass; whoever runs it reads its exit status. The test needs no build
step "The GC stress script fails when it finds something or leaves a part out" <<'STEP'
python3 scripts/engine/gcstress-test.py
STEP

# Before any build, since a build brings them up to date itself
step "Check the C interface's files" <<'STEP'
./scripts/library/generate-interface.pas --check
STEP

step "Build the engine, GocciaRunner, GocciaBundler and GocciaFuzzHarness" <<'STEP'
lwpt build --mode release engine runner bundler fuzzharness
STEP

step "Build the shared library and use it from C" <<'STEP'
lwpt build --mode release goccia
scripts/library/library-test.sh build/engine/goccia
scripts/library/package-test.sh x86_64-linux
STEP

# with the package that the step above unpacked
step "Use the shared library from Rust, Nim and C#" <<'STEP'
scripts/library/install-nim.sh build/nim
PATH=$PWD/build/nim/bin:$PATH scripts/library/languages-test.sh build/library/package-test/libgoccia-test-linux-x64
STEP

step "Follow the pages about the shared library, in C, Rust, C# and Nim" <<'STEP'
PATH=$PWD/build/nim/bin:$PATH scripts/library/guide-test.py build/library/package-test/libgoccia-test-linux-x64
STEP

step "What a program that uses the shared library is told of an engine fault" <<'STEP'
lwpt build --mode release goccia-fault-injection
scripts/library/library-test.sh --faults
STEP

# FPC 3.3.1 before 3.3.1+10 drops the test in `Inc(N); if (N and 255) = 0`
# when N is in memory (frostney/fpc-toolchain#23), and returns a function
# result from a register it moved to after an early Exit (#2232,
# frostney/fpc-toolchain#24). 3.3.1+10 fixes both; every engine program's
# listings, as this target compiles them, must still have neither.
step "Miscompiles in the compiler's listings" <<'STEP'
python3 scripts/engine/flagscan.py --self-test
python3 scripts/engine/resultscan.py --self-test
bash scripts/engine/listing-scan.sh
STEP

# AsyncStep and AsyncGenResume threw the error back into the body with a generator object a collection had
# moved (#2330's review); the JavaScript suite's default nursery seldom collects at that moment. The script's
# checks run in an async function, whose rejection goccia does not turn into an exit status: its last line is
# the result, as scripts/engine/gcstress.sh reads it.
step "An await whose PromiseResolve throws, under small nurseries with heap verification" <<'STEP'
for kb in 16 64; do
  scripts/engine/ci/prints-ok.sh env GOCCIA_NURSERY_KB=$kb \
    build/engine/goccia --gc-verify scripts/engine/regress/await-resolve-throws-moves.js
done
STEP

# each value lives only along a path liveness must follow (a handler, a finally, a loop's back edge, a
# resumption, an iterator's close, an inner try's handler, a compiled generator's yield), and --gc-stress
# collects at every allocation, so a register taken for dead turns undefined and a check fails (ADR 0394).
# Interpreted, in the baseline JIT alone, and compiled at once and run past the optimizing tier's threshold;
# the script prints ok last. The test file checks what a native put past a callee's registers for its own
# call, a structuredClone of a Blob and a File through the web prelude: --test reports, and exits 0 either way.
# The last script pushes a frame in each of the engine's ways where a collection left a marked one: heap
# verification stops the run when a push kept the mark, which would hide the frames below from a collection.
step "A collection clears only registers no instruction reads again, in every tier" <<'STEP'
for tiers in "GOCCIA_JIT=0" "GOCCIA_JIT_HOT=1 GOCCIA_OPT=0" "GOCCIA_JIT_HOT=1"; do
  scripts/engine/ci/prints-ok.sh env $tiers \
    build/engine/goccia --gc-stress scripts/engine/regress/live-registers-across-collections.js
  out=$(env $tiers build/engine/goccia --test --gc-stress tests/built-ins/Goccia/gc/dropped-value/native-call-arguments.js)
  printf '%s\n' "$out" | grep -q '"passed":2,"failed":0,'
  scripts/engine/ci/prints-ok.sh env $tiers GOCCIA_NURSERY_KB=16 \
    build/engine/goccia --gc-verify scripts/engine/regress/cleared-frame-marks.js
done
STEP

# random prepends, appends, wraps, slices and shared strings, one-byte and two-byte, checked against arrays of
# code units after every step (#3616): a prepend in place never rewrites text another string holds, and the
# buffer and its views survive the collections a 16 KB nursery runs, interpreted and compiled. The script
# prints ok last, or bad and the count of mismatches.
step "Strings built in a buffer with room at both ends match a model under heap verification" <<'STEP'
for jit in GOCCIA_JIT=0 GOCCIA_JIT_HOT=1; do
  scripts/engine/ci/prints-ok.sh env $jit GOCCIA_NURSERY_KB=16 \
    build/engine/goccia --gc-verify scripts/engine/regress/string-buffer-ends.js
done
STEP

# of the engine's programs only goccia has eval, so the JavaScript suite cannot hold this (#3396)
step "Direct eval resolves a global name before the assigned value runs" <<'STEP'
scripts/engine/ci/prints-ok.sh build/engine/goccia scripts/engine/regress/eval-global-name-order.js
STEP

step "Execution limits" <<'STEP'
bash scripts/engine/limits-test.sh build/engine/goccia
STEP

step "The development watchdog prints the frames of the run it ends, and the sampler counts them" <<'STEP'
bash scripts/engine/watchdog-test.sh build/engine/goccia
STEP

# it links against the runner's units, as an embedder's sandbox does
step "Compiled code keeps a run's instruction count, deadline, abort handle and frame limit, on built and cloned engines" <<'STEP'
fixture=$(mktemp -d build/jit-limits.XXXXXX)
scripts/engine/unit-fpc.sh runner \
  -o"$fixture/jit-limits-test" scripts/engine/jit-limits-test.pas
timeout 900 python3 scripts/engine/jit-limits-test.py "$fixture/jit-limits-test" scripts/engine/jit-limits
STEP

step "The sandbox host's runs, nested ones too, compile when the host asks for it" <<'STEP'
fixture=$(mktemp -d build/sandbox-host-jit.XXXXXX)
scripts/engine/unit-fpc.sh runner \
  -o"$fixture/sandbox-host-jit-test" scripts/engine/sandbox-host-jit-test.pas
timeout 60 "$fixture/sandbox-host-jit-test"
STEP

step "HTML-like comments only under compat-annex-b" <<'STEP'
bash scripts/engine/html-like-comments-test.sh build/engine/goccia
STEP

# only the pre-parse reads such a body before the script runs (#3700, #2710, #3122)
step "Early errors in functions that are never called" <<'STEP'
bash scripts/engine/lazy-early-errors-test.sh build/engine/goccia
STEP

step "Engine binary command-line options" <<'STEP'
bash scripts/engine/cli-options-test.sh build/engine/goccia
STEP

step "Engine gate test262 runner grades real outcomes and rejects drift" <<'STEP'
python3 scripts/engine/run262-test.py build/engine/goccia
STEP

# The tests that build large heaps read the flag to shrink under heap verification (ADR 0241). The GC-stress sweep
# turns that on with GOCCIA_GC_VERIFY, which scripts/test-cli-apps.ts checks in GocciaTestRunner.
step "Goccia.build.gcStress follows --gc-stress and --gc-verify" <<'STEP'
printf '%s\n' 'test("flag", () => { console.log("gcStress=" + Goccia.build.gcStress); });' > "$RUNNER_TEMP/gcstress-flag.js"
for flags in "" --gc-stress --gc-verify; do
  want=gcStress=true
  [ -z "$flags" ] && want=gcStress=false
  got=$(build/engine/goccia $flags --test "$RUNNER_TEMP/gcstress-flag.js" | grep '^gcStress=')
  echo "goccia $flags --test: $got"
  test "$got" = "$want"
done
STEP

# A return or a compiled field initializer that raises StackTop over slots a collection skipped meets stale
# pointers (#2325), and so does a return into a caller whose own registers ended past its callee's (#2279), which
# the JIT and the interpreter reach at different collections; the JavaScript suite's default nursery seldom
# collects at that moment.
step "Dead registers past StackTop under small nurseries with heap verification" <<'STEP'
for kb in 16 64; do
  GOCCIA_NURSERY_KB=$kb build/engine/goccia --gc-verify scripts/engine/regress/return-dead-registers.js
  GOCCIA_NURSERY_KB=$kb build/engine/goccia --gc-verify scripts/engine/regress/callee-dead-registers.js
  GOCCIA_JIT=0 GOCCIA_NURSERY_KB=$kb build/engine/goccia --gc-verify scripts/engine/regress/callee-dead-registers.js
done
GOCCIA_NURSERY_KB=16 build/engine/goccia --gc-verify scripts/engine/regress/jit-field-init-gap.js
STEP

# The call stub appends one value to an array with room for it; frozen, sealed and non-extensible arrays, a
# read-only length, subclasses and index setters on the prototypes go to the native, and the new element in
# an old array is remembered, which heap verification checks after each collection of a small nursery. It
# reads a fixed DataView's byteLength (resizable, shrunk and detached buffers go to the native), and an
# iterator close skips the "return" lookup only while no object on the iterator's chain has one. A call
# through an inlined callee's this or argument inside its loop is inlined as its call site passes it, and
# its guard sends another callee (a replaced or reassigned one) to the general call. Optimized loops read a
# getter that only returns a property of its this as that property, and compute DataView getFloat64,
# setFloat64 and byteLength inline, each while its guards hold (a replaced getter or method, another
# receiver, a detached or resizable buffer, an index past the end go to the general path); their ToInt32 of
# a double at or past 2^63, NaN or an infinity stays in the loop.
step "Compiled code's inline natives, iterator closes and inlined calls leave every other case to the general path" <<'STEP'
for f in jit-array-push jit-dataview-bytelength iter-close-return-absent opt-inline-loop-receiver \
  opt-getter-fold opt-dataview-f64 opt-toint32-large; do
  for kb in 16 64; do
    GOCCIA_NURSERY_KB=$kb build/engine/goccia --gc-verify scripts/engine/regress/$f.js
    GOCCIA_JIT_HOT=1 GOCCIA_NURSERY_KB=$kb build/engine/goccia --gc-verify scripts/engine/regress/$f.js
  done
done
STEP

# Generators made, resumed and stepped by compiled code (direct step copies, a quiet loop's step with no checks,
# yields that suspend in the generator's code, yield* and try handlers), a Map's entries stepped into [k, v],
# array destructuring that reads a plain array's elements by index (opJNotArrIdx), objects the optimizing tier
# keeps in registers, and typeof's atom in an inlined callee; with heap verification after each collection of a
# small nursery, at the default threshold and with every function compiled at once. The two slower scripts run
# without verification.
step "Compiled generator steps, array destructuring by index and allocation removal give the interpreter's results" <<'STEP'
for f in array-destructuring-index-path gen-complete-at-return gen-direct-typed gen-getiter-inline \
  gen-inline-step gen-opt-first-resume gen-prologue-compiled gen-return-fast gen-step-once-copy gen-step-once \
  gen-yield-compiled-suspend gen-yield-live-registers gen-yield-star-direct iter-protocol-cached \
  map-pair-inline opt-typeof-inlined-atom opt-folded-branch-join yield-star-try-suspend; do
  for hot in "" 1; do
    scripts/engine/ci/prints-ok.sh env GOCCIA_JIT_HOT=$hot GOCCIA_NURSERY_KB=64 \
      build/engine/goccia --gc-verify scripts/engine/regress/$f.js
  done
done
for f in gen-create-direct opt-virtual-object; do
  for hot in "" 1; do
    scripts/engine/ci/prints-ok.sh env GOCCIA_JIT_HOT=$hot build/engine/goccia scripts/engine/regress/$f.js
  done
done
STEP

# A for-of's step with no room on the value stack for its generator throws a RangeError and leaves the generator
# suspended. The interpreter closed the generator as well (#3888), which its check of the generators left at the end
# sees. A signal can end the process after its ok, so the exit status counts too.
step "A for-of step that runs out of stack leaves its generator suspended in every tier" <<'STEP'
for tier in GOCCIA_JIT=0 GOCCIA_JIT_HOT= GOCCIA_JIT_HOT=1; do
  status=0
  out=$(env $tier build/engine/goccia scripts/engine/regress/jit-gen-direct-step.js 2>&1) || status=$?
  printf '%s: %s, exit %s\n' "$tier" "$(printf '%s\n' "$out" | tail -1)" "$status"
  test "$status $(printf '%s\n' "$out" | tail -1)" = '0 ok' || { printf '%s\n' "$out"; exit 1; }
done
STEP

# ErrorType compared its unrooted Parent parameter to ErrorProto after allocating, skipping SetProto when
# ErrorProto moved mid-call (RangeError at 16 KB, AggregateError at 17 KB, a ShadowRealm's AggregateError at 32 KB;
# #2738), and ErrProto_ToString held the coerced name string unrooted across message.toString(). At 16, 17 and
# 32 KB the constructor check fails first, so 64 KB is the size that reaches the toString half.
step "NativeError constructors inherit Error and Error.prototype.toString roots name under small nurseries" <<'STEP'
for kb in 16 17 32 64; do
  echo "nursery: $kb KB"
  GOCCIA_NURSERY_KB=$kb build/engine/goccia --gc-verify scripts/engine/regress/error-ctor-proto-moves.js
done
STEP

# An out-of-range double (NaN, ±Infinity, past 2^63) in a bitwise operand deopts; with no frame state of its
# own, the region resumed the function at its first instruction and ran its loops again (#2459).
step "A deopt from an optimized loop's ToInt32 resumes at its instruction" <<'STEP'
scripts/engine/ci/prints-ok.sh build/engine/goccia scripts/engine/regress/opt-toint32-deopt.js
STEP

# Baseline code that reached an inner loop's header from before the loop went into the optimized region
# there without checking its deopts, and the region's own back edges run no count-down: a region whose guard
# failed on every outer iteration (an inlined callback made anew on every call) deopted once per iteration
# and was never dropped. The script's log has a deopt or two, not one per outer iteration (499).
step "A region past its deopt bound is not entered again at a loop's header" <<'STEP'
for hot in "" 1; do
  scripts/engine/ci/prints-ok.sh --log "$RUNNER_TEMP/optlog.txt" env GOCCIA_JIT_HOT=$hot GOCCIA_OPTLOG=1 \
    build/engine/goccia scripts/engine/regress/opt-loop-entry-deopt.js
  n=$(grep -c '^deopt ' "$RUNNER_TEMP/optlog.txt") || true
  echo "$n deopts"
  test "$n" -le 3
done
STEP

# An inlined callee's element and length receivers are speculated as arrays, a phi operand a predecessor kept
# tagged is unboxed at that predecessor's end, compiled new Array(...) calls the native directly, and typeof and
# string comparisons fold only when every way into their block agrees (#2578), an exit into the baseline
# gives its code back the inline caches it keeps in r14, and ** runs as the baseline's code inside a region
# (objects, BigInts, a TypeError), and a loop's region ends at the loops outside its nest (rebuilt after a
# deopt), an exit of an embedded call makes no removed object over the call's operands (#3863), a property read
# reuses only a value of the kind the code after it expects, and a number reused or forwarded where that code
# checks an object is in the register it checks, and is checked where that code reads a number of another kind
# (#3864, #3866, #3867), and a legacy caller or arguments read sees the frames of inlined functions and their
# parameters, an object that would not have been allocated included (#4075); each script warms its code up, then
# gives it the values that fail those checks (or fills the nursery), at the default threshold and with every
# function compiled at once, and with the JIT off for the results the script expects.
step "Optimized code's speculations and folds hold for the values that defeat them" <<'STEP'
for f in opt-inline-recv opt-phi-unbox opt-new-array opt-string-fold opt-exit-baseline-ics opt-pow-embed \
  opt-region-loop-nest opt-embed-virtual opt-get-reuse-kind opt-number-receiver opt-forwarded-kind \
  legacy-reflection-optimized; do
  for mode in GOCCIA_JIT=0 GOCCIA_JIT_HOT= GOCCIA_JIT_HOT=1; do
    scripts/engine/ci/prints-ok.sh env "$mode" build/engine/goccia scripts/engine/regress/$f.js
  done
done
# four functions of the last script keep a parameter's object allocated: a region that is not made would test the baseline
scripts/engine/ci/prints-ok.sh --log "$RUNNER_TEMP/optlog.txt" env GOCCIA_OPTLOG=1 \
  build/engine/goccia scripts/engine/regress/legacy-reflection-optimized.js
for f in loop7 loop8 loop9 own; do
  grep "^virt $f .*:param" "$RUNNER_TEMP/optlog.txt"
  grep -q "^opt $f .* ok TRUE" "$RUNNER_TEMP/optlog.txt"
done
STEP

# Optimized code keeps a loop's locals in registers, and gives the frame the value each has where it leaves: at a
# throw, for a handler, and at an exit, for the code that runs on. Handlers read older values (#3737), an exit wrote
# back a register that a call had overwritten (#3853), and one at an inlined call left out a local that only a branch
# the region had folded away reads (#3859). An object the region had not allocated was missing after the exit of a truth
# test (#4068). Each of a script's functions must get a region, or it would test the baseline JIT: the number is how many
# do, inlined callees that get one of their own included.
step "A throw or an exit from optimized code leaves every local the value it has then" <<'STEP'
for script in opt-inner-handler-locals:17 opt-branch-exit-object:6 opt-exit-locals:12; do
  for mode in GOCCIA_JIT=0 GOCCIA_JIT=1 GOCCIA_JIT_HOT=1; do
    scripts/engine/ci/prints-ok.sh --log "$RUNNER_TEMP/optlog.txt" env "$mode" GOCCIA_OPTLOG=1 \
      build/engine/goccia "scripts/engine/regress/${script%:*}.js"
    n=$(awk '/^opt .* ok TRUE/ { print $2 }' "$RUNNER_TEMP/optlog.txt" | sort -u | wc -l)
    echo "$n functions optimized"
    test "$mode" = GOCCIA_JIT=0 || test "$n" -eq "${script#*:}"
    # (it tests an exit with an object that is not allocated only while each of its functions has one)
    if test "$mode" != GOCCIA_JIT=0 && test "${script%:*}" = opt-branch-exit-object; then
      n=$(awk '/^virt .* virtual [1-9]/ { print $2 }' "$RUNNER_TEMP/optlog.txt" | sort -u | wc -l)
      echo "$n functions with an object that is not allocated"
      test "$n" -eq "${script#*:}"
    fi
  done
done
# (opt-exit-locals' last log) an exit that wrote back more than is read kept this function's object from being removed
grep '^virt staysVirtual ' "$RUNNER_TEMP/optlog.txt"
if grep '^virt staysVirtual ' "$RUNNER_TEMP/optlog.txt" | grep -v ' allocs 1 virtual 1 '; then exit 1; fi
STEP

# A hole in an array pattern has a slow step for an iterator of the script's own (#3902). The loop around the pattern
# stays in the baseline when the optimizing tier's estimate counts that step for every source, and drops its region each
# time when the tier takes every register as read there. Each of the script's four functions must get a region and keep
# it.
step "A hole in an array pattern leaves the loop around it to the optimizing tier" <<'STEP'
scripts/engine/ci/prints-ok.sh --log "$RUNNER_TEMP/optlog.txt" env GOCCIA_OPTLOG=1 \
  build/engine/goccia scripts/engine/regress/opt-pattern-hole-loop.js
functions=$(awk '/^opt .* ok TRUE/ { print $2 }' "$RUNNER_TEMP/optlog.txt" | sort -u | wc -l)
regions=$(grep -c '^opt .* ok TRUE' "$RUNNER_TEMP/optlog.txt") || true
printf '%s functions optimized, %s regions\n' "$functions" "$regions"
test "$functions" -eq 4
test "$regions" -le 8
STEP

# Compiled code called a compiled function inline without the interpreter's realm switch, so another realm's
# function saw the caller's global object, literal prototypes and error constructors (#2505). $262.js gives
# the script $262.createRealm (so it is not in scripts/engine/regress, whose scripts the GC-stress runners run
# without it); the script's last line before goccia's outcome line is the result. At the JIT's default
# threshold and at 1. The optimizing tier inlines only the current realm's functions: its log has a line for
# each loop that calls the other realm's (globals, reads), a compile or a "not profitable", and none of them
# inlines a callee (on a tier that inlined across realms, both logged "inlined 1").
step "Another realm's function called from compiled code runs in its own realm" <<'STEP'
export GOCCIA_JIT=1
script=scripts/engine/test262-host/jit-realm-call.js
for hot in "" 1; do
  scripts/engine/ci/prints-ok.sh env GOCCIA_JIT_HOT=$hot \
    build/engine/goccia --test262 --harness '$262.js' "$script"
done
scripts/engine/ci/prints-ok.sh --log "$RUNNER_TEMP/optlog.txt" env GOCCIA_OPTLOG=1 \
  build/engine/goccia --test262 --harness '$262.js' "$script"
log=$(grep -E '^opt (globals|reads) ' "$RUNNER_TEMP/optlog.txt") || true
printf '%s\n' "$log"
printf '%s\n' "$log" | grep -q '^opt globals '
printf '%s\n' "$log" | grep -q '^opt reads '
if printf '%s\n' "$log" | grep -E ' inlined [1-9]'; then exit 1; fi
STEP

step "Install the JIT permissions trace tool" <<'STEP'
if ! command -v strace >/dev/null; then
  sudo apt-get update -qq
  sudo apt-get install -y strace
fi
STEP

step "JIT code is read-execute and released at engine teardown" <<'STEP'
export GOCCIA_JIT=1
export GOCCIA_OPT=0
scripts/engine/unit-fpc.sh engine \
  -obuild/jit-permissions-test scripts/engine/jit-permissions-test.pas
timeout 20 strace -o build/jit-permissions.strace -e trace=mmap,mprotect,munmap build/jit-permissions-test
python3 scripts/engine/check-jit-publication.py build/jit-permissions.strace
STEP

step "The optimizing tier's code is read-execute and released too" <<'STEP'
export GOCCIA_JIT=1
export GOCCIA_OPT=1
export GOCCIA_JITMAP=1
mkdir -p build/jit-permissions-opt
# the jitmap is the fixture's stderr: show it when the fixture fails
timeout 20 strace -ff -o build/jit-permissions-opt/trace -e trace=mmap,mprotect,munmap \
  build/jit-permissions-test 2> build/jit-permissions-opt/jitmap || {
  status=$?
  grep -v '^jitmap ' build/jit-permissions-opt/jitmap >&2 || true
  exit "$status"
}
python3 scripts/engine/check-jit-publication.py build/jit-permissions-opt/trace.* \
  --jitmap build/jit-permissions-opt/jitmap
STEP

step "The JIT skips setup and compiles hot application code" <<'STEP'
scripts/engine/unit-fpc.sh runner \
  -obuild/jit-setup-test scripts/engine/jit-setup-test.pas
timeout 30 bash scripts/engine/jit-setup-test.sh
STEP

step "A compile that the system refuses memory leaves the function interpreted and the next one works" <<'STEP'
export GOCCIA_JIT=1
export GOCCIA_JIT_HOT=2
scripts/engine/unit-fpc.sh runner \
  -obuild/jit-no-memory-test scripts/engine/jit-no-memory-test.pas
# a case each, side by side
build/jit-no-memory-test cases | xargs -P "$(nproc)" -I '{}' timeout 600 build/jit-no-memory-test '{}'
STEP

step "Several threads compile and run compiled code at the same time" <<'STEP'
export GOCCIA_JIT=1
scripts/engine/unit-fpc.sh engine \
  -obuild/jit-thread-test scripts/engine/jit-thread-test.pas
timeout 120 build/jit-thread-test
GOCCIA_JIT_HOT=1 timeout 120 build/jit-thread-test
STEP

# A process makes its first ShadowRealm once, so that part runs in a process of its own each time: without the fix
# about one run in four gave a wrong answer (#4001).
step "A compiled call runs once, near the end of the native stack and while another thread makes its first ShadowRealm" <<'STEP'
export GOCCIA_JIT=1
scripts/engine/unit-fpc.sh engine \
  -obuild/jit-shifted-call-test scripts/engine/jit-shifted-call-test.pas
timeout 120 build/jit-shifted-call-test floor
GOCCIA_JIT_HOT=1 timeout 120 build/jit-shifted-call-test floor
for _ in $(seq 40); do timeout 60 build/jit-shifted-call-test realm > /dev/null; done
STEP

# the same program with heaptrc linked in (-gh). Its report must say 0 unfreed blocks: what the JIT allocates
# goes with the engine, before the nightly whole-suite run under heaptrc (fuzz.yml) would name it. The log must
# name an inlined call, whose guard's closure cell is one of those blocks (#3174)
step "An ended engine's compiled code leaves nothing on the heap" <<'STEP'
export GOCCIA_JIT=1
scripts/engine/unit-fpc.sh engine -gh \
  -obuild/jit-thread-heaptrc-test scripts/engine/jit-thread-test.pas
rm -f build/jit-thread-heaptrc.log
GOCCIA_OPTLOG=1 HEAPTRC="log=build/jit-thread-heaptrc.log" timeout 120 build/jit-thread-heaptrc-test 4 \
  2> build/jit-thread-opt.log || { cat build/jit-thread-opt.log; exit 1; }
cat build/jit-thread-opt.log build/jit-thread-heaptrc.log
grep -qE '^opt run .* inlined [1-9]' build/jit-thread-opt.log ||
  { echo "::error::The JIT thread test inlined no call in run"; exit 1; }
grep -q '^0 unfreed memory blocks' build/jit-thread-heaptrc.log ||
  { echo "::error::The JIT thread test left heap blocks unfreed"; exit 1; }
STEP

step "Capped and measured uncapped entries report the same instruction units" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/embedding-instruction-counts-test scripts/engine/embedding-instruction-counts-test.pas
GOCCIA_JIT=1 GOCCIA_JIT_HOT=8 timeout 20 build/embedding-instruction-counts-test
STEP

step "Engines that share an instruction budget share one cap and count" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/shared-instruction-budget-test scripts/engine/shared-instruction-budget-test.pas
timeout 60 build/shared-instruction-budget-test
STEP

step "Native work below the engine is charged to the run's limits outside a sandbox" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/native-work-hook-test scripts/engine/native-work-hook-test.pas
timeout 30 build/native-work-hook-test
STEP

step "A compile stops at its deadline by the clock, with the timer thread held back" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/compile-deadline-clock-test scripts/engine/compile-deadline-clock-test.pas
timeout 120 build/compile-deadline-clock-test
STEP

step "The end of a test's own deadline leaves no timer fire behind, loses none of the file's, and keeps a waiting memory refusal" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/test-deadline-end-test scripts/engine/test-deadline-end-test.pas
timeout 120 build/test-deadline-end-test
# the same ends of a deadline with the compiler on, which keeps the deadline too: it compiles a function
# on its first entry (ADR 0276)
if [ "$RUNNER_OS" = Linux ] && [ "$(uname -m)" = x86_64 ]; then
  GOCCIA_JIT=1 GOCCIA_JIT_HOT=1 timeout 120 build/test-deadline-end-test
fi
STEP

step "The deadline's timer ends a wait the engine's thread is in as it fires" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/limit-timer-on-time-test scripts/engine/limit-timer-on-time-test.pas
timeout 120 build/limit-timer-on-time-test
STEP

step "A deadline's timer that is kept for the next run never stops it, and stops it at its own deadline" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/limit-timer-kept-test scripts/engine/limit-timer-kept-test.pas
timeout 300 build/limit-timer-kept-test
STEP

step "A stop published while the engine's thread raises its frame bound is noticed by the next call" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/frame-bound-stop-test scripts/engine/frame-bound-stop-test.pas
timeout 120 build/frame-bound-stop-test
# compiled calls check the same frame bound: every function compiled on its first entry (ADR 0276)
if [ "$RUNNER_OS" = Linux ] && [ "$(uname -m)" = x86_64 ]; then
  GOCCIA_JIT=1 GOCCIA_JIT_HOT=1 timeout 120 build/frame-bound-stop-test
fi
STEP

step "A host's native finds the reserved stack however deep the script that calls it is" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/native-stack-reserve-test scripts/engine/native-stack-reserve-test.pas
timeout 120 build/native-stack-reserve-test
# compiled calls nest on the native stack too: every function compiled on its first entry (ADR 0276)
if [ "$RUNNER_OS" = Linux ] && [ "$(uname -m)" = x86_64 ]; then
  GOCCIA_JIT=1 GOCCIA_JIT_HOT=1 timeout 120 build/native-stack-reserve-test
fi
STEP

step "A timeout reports the file's limit after tests and describe callbacks that ran under deadlines of their own" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/timeout-message-test scripts/engine/timeout-message-test.pas
timeout 120 build/timeout-message-test
STEP

step "Host threads can abort a run without affecting the next run" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/host-run-abort-test scripts/engine/host-run-abort-test.pas
python3 scripts/engine/host-run-abort-test.py build/host-run-abort-test
# compiled code stops at the same checkpoints: every function compiled on its first entry (ADR 0276)
if [ "$RUNNER_OS" = Linux ] && [ "$(uname -m)" = x86_64 ]; then
  GOCCIA_JIT=1 GOCCIA_JIT_HOT=1 python3 scripts/engine/host-run-abort-test.py build/host-run-abort-test
fi
STEP

step "Aborted runs discard queued work on a reused engine" <<'STEP'
bash scripts/engine/aborted-run-test.sh
STEP

step "An embedder's fetch transport answers requests after fetch's own checks" <<'STEP'
bash scripts/engine/fetch-transport-test.sh
STEP

step "A host reads a script function's captured bindings" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/closure-capture-test scripts/engine/closure-capture-test.pas
timeout 20 build/closure-capture-test
STEP

step "A host's list of rejected promises skips the handled and the canceled" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/unhandled-rejection-list-test scripts/engine/unhandled-rejection-list-test.pas
timeout 20 build/unhandled-rejection-list-test
STEP

step "A module's cell table never travels in a heap snapshot" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/module-cell-table-snapshot-test scripts/engine/module-cell-table-snapshot-test.pas
timeout 20 build/module-cell-table-snapshot-test
STEP

step "A thread's engines each start with no injected globals of an earlier engine" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/injected-globals-test scripts/engine/injected-globals-test.pas
timeout 60 build/injected-globals-test
STEP

step "The host parses the JSON it is given whatever a script did to the global JSON" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/host-data-parse-test scripts/engine/host-data-parse-test.pas
timeout 60 build/host-data-parse-test
STEP

step "Engines one after another on one thread run under GCStress" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/consecutive-engines-gcstress-test scripts/engine/consecutive-engines-gcstress-test.pas
timeout 120 build/consecutive-engines-gcstress-test
STEP

step "A deterministic engine's default locale is en-US, and every other engine's the machine's, in one process" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/default-locale-test scripts/engine/default-locale-test.pas
LC_ALL=de_DE.UTF-8 timeout 60 build/default-locale-test de-DE
STEP

step "A program that ends while its test262 agents run ends with its own output and exit status" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/agents-at-exit-test scripts/engine/agents-at-exit-test.pas
timeout 120 build/agents-at-exit-test
STEP

step "The engine's own clock is what a mocked one is laid over, and a mock ends with its engine" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/host-clock-test scripts/engine/host-clock-test.pas
timeout 60 build/host-clock-test
STEP

# scripts/engine/engine-image-test.pas: the main thread's clones must compile the hot
# function as its built engines do; a build that leaves a global pointing at its memory must be refused
# (it serves a module through the sandbox's resolver, so it links against the runner's units)
step "Engines cloned from an engine image run as built engines do, on fresh and reused threads, with the JIT and under GCStress" <<'STEP'
fixture=$(mktemp -d build/engine-image.XXXXXX)
scripts/engine/unit-fpc.sh runner \
  -o"$fixture/engine-image-test" scripts/engine/engine-image-test.pas
out=$(timeout 300 "$fixture/engine-image-test")
printf '%s\n' "$out"
grep -q '^main thread (GCStress False): .* compiled$' <<< "$out"
grep -q '^main thread (GCStress True): .* compiled$' <<< "$out"
STEP

step "Under VirtualTimers the clocks go on with the timers, an interval keeps the run going, and nested runs share the time" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/virtual-timers-test scripts/engine/virtual-timers-test.pas
timeout 60 build/virtual-timers-test
STEP

# scripts/engine/engine-image-manager-test.pas: the wrappers forward to the manager taken at start-up, which
# threads read with no barrier, so a later manager is never wrapped
step "An engine image is refused over a memory manager installed after start-up, and engines are built" <<'STEP'
fixture=$(mktemp -d build/engine-image-manager.XXXXXX)
scripts/engine/unit-fpc.sh runner \
  -o"$fixture/engine-image-manager-test" scripts/engine/engine-image-manager-test.pas
timeout 60 "$fixture/engine-image-manager-test"
STEP

# scripts/engine/engine-image-engine-units-test.pas (#2981): the steps above link the runner's units, where a
# regular expression's padding did not refuse the image
step "An engine template gets an image in a program linked against the engine target's units too" <<'STEP'
fixture=$(mktemp -d build/engine-image-engine-units.XXXXXX)
scripts/engine/unit-fpc.sh engine \
  -o"$fixture/engine-image-engine-units-test" scripts/engine/engine-image-engine-units-test.pas
timeout 120 "$fixture/engine-image-engine-units-test"
STEP

step "Set-up leaves no intrinsic or host global young, and a local copy of each survives the first collection" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/intrinsics-tenured-test scripts/engine/intrinsics-tenured-test.pas
timeout 120 build/intrinsics-tenured-test
STEP

step "An embedder's further realms have web globals of their own, and meet the memory limit" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/host-realms-test scripts/engine/host-realms-test.pas
timeout 120 build/host-realms-test
GOCCIA_LAZY_SETUP=0 timeout 120 build/host-realms-test
GOCCIA_NURSERY_KB=16 timeout 120 build/host-realms-test
STEP

# the whole test links the runner's units, whose snapshot holds the host's preludes, as the shipped programs do;
# against the engine target's units each of its 2,100 engines compiles them again, so only the first uses run so
step "Temporal, Intl, the host modules and the web platform set up on first use read as the eager engine's, in every profile and with the JIT" <<'STEP'
fixture=$(mktemp -d build/lazy-setup.XXXXXX)
mkdir "$fixture/runner" "$fixture/engine"
scripts/engine/unit-fpc.sh runner \
  -o"$fixture/runner/lazy-setup-test" scripts/engine/lazy-setup-test.pas
timeout 300 "$fixture/runner/lazy-setup-test"
GOCCIA_JIT_HOT=8 timeout 300 "$fixture/runner/lazy-setup-test"
scripts/engine/unit-fpc.sh engine \
  -o"$fixture/engine/lazy-setup-test" scripts/engine/lazy-setup-test.pas
timeout 300 "$fixture/engine/lazy-setup-test" --first-uses
STEP

# against the runner's units: their snapshot holds the host's preludes, so making a realm compiles none of them; two
# cases run again without it. The last run reads a zone from a file that says something else than the engine's own data
step "A first use or a new realm that the system refuses memory for, at any allocation, ends the run and works in the next" <<'STEP'
scripts/engine/unit-fpc.sh runner \
  -obuild/setup-no-memory-test scripts/engine/setup-no-memory-test.pas
# with the JIT, where a refused run may also finish, and without it, where only one refused inside a collection may.
# Checking the heap changes which allocations there are, so another run goes without it. It also takes most of the
# time, so those runs go in two parts
runs=()
start() {
  local log="build/setup-no-memory-${#runs[@]}.log"
  env "$1" "$2" timeout 600 build/setup-no-memory-test "${@:3}" > "$log" 2>&1 &
  runs+=("$!")
}
for jit in 1 0; do
  for part in 1/2 2/2; do start GOCCIA_GC_VERIFY=1 "GOCCIA_JIT=$jit" "$part"; done
done
start GOCCIA_GC_VERIFY= GOCCIA_JIT=1
# all have ended, and every result is in the log, before the step fails
failed=0
for run in "${runs[@]}"; do wait "$run" || failed=1; done
cat build/setup-no-memory-*.log
[ "$failed" = 0 ]
export GOCCIA_JIT=0
for case in 'a new realm' Temporal; do
  GOCCIA_NO_SNAPSHOT=1 timeout 300 build/setup-no-memory-test "$case"
done
zones=$(mktemp -d)
mkdir "$zones/Europe"
cp /usr/share/zoneinfo/Asia/Tokyo "$zones/Europe/Berlin"
GOCCIA_TZDIR=$zones timeout 300 build/setup-no-memory-test 'a time zone from a file'
rm -r "$zones"
STEP

step "A run that the system refuses memory, at any allocation, leaves the engine whole for the next run" <<'STEP'
scripts/engine/unit-fpc.sh runner \
  -obuild/run-no-memory-test scripts/engine/run-no-memory-test.pas
# a case each, side by side: in the interpreter with the heap checked, then compiled at once
for settings in "GOCCIA_JIT=0 GOCCIA_GC_VERIFY=1" "GOCCIA_JIT=1 GOCCIA_JIT_HOT=2"; do
  build/run-no-memory-test cases | env $settings xargs -P "$(nproc)" -I '{}' timeout 600 build/run-no-memory-test '{}'
done
STEP

# their tests of native calls open the library of fixtures/ffi
step "Memory refused to requests, agents, waits and native calls leaves the engine whole" <<'STEP'
./fixtures/ffi/build.sh
scripts/engine/unit-fpc.sh runner \
  -obuild/hosts-no-memory-test scripts/engine/hosts-no-memory-test.pas
# a case each, side by side: in the interpreter with the heap checked, then compiled at once
for settings in "GOCCIA_JIT=0 GOCCIA_GC_VERIFY=1" "GOCCIA_JIT=1 GOCCIA_JIT_HOT=2"; do
  build/hosts-no-memory-test cases | env $settings xargs -P "$(nproc)" -I '{}' timeout 600 build/hosts-no-memory-test '{}'
done
STEP

step "An embedder holds a deferred global before any script runs without building it, and gets the realm's own value" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/lazy-hold-test scripts/engine/lazy-hold-test.pas
timeout 120 build/lazy-hold-test
STEP

# $262.js gives the script $262.createRealm; the last line before goccia's outcome line is the result. With
# deferred set-up and without.
step "Temporal and Intl of a realm that has not set them up yet are its own to another realm" <<'STEP'
script=scripts/engine/test262-host/lazy-setup-realms.js
for lazy in 1 0; do
  scripts/engine/ci/prints-ok.sh env GOCCIA_LAZY_SETUP=$lazy \
    build/engine/goccia --test262 --harness '$262.js' "$script"
done
STEP

step "A fetch POST holds its body once more while the request starts, for every kind of body" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/fetch-body-copies-test scripts/engine/fetch-body-copies-test.pas
timeout 120 build/fetch-body-copies-test
STEP

step "The heap check of --gc-verify finds a planted fault in each kind of field and names it" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/heap-verify-test scripts/engine/heap-verify-test.pas
timeout 120 build/heap-verify-test
STEP

step "Constructing a class with fields survives a single collection at each of its allocations" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/new-field-init-collection-test scripts/engine/new-field-init-collection-test.pas
timeout 120 build/new-field-init-collection-test
STEP

step "Closures over many variables survive a single collection at each of their allocations, interpreted and compiled" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/closure-captures-collection-test scripts/engine/closure-captures-collection-test.pas
timeout 120 build/closure-captures-collection-test
GOCCIA_JIT=1 GOCCIA_JIT_HOT=1 timeout 120 build/closure-captures-collection-test
STEP

step "Proxy getOwnPropertyDescriptor survives a single collection at each of its allocations" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/proxy-get-own-property-collection-test scripts/engine/proxy-get-own-property-collection-test.pas
timeout 120 build/proxy-get-own-property-collection-test
STEP

step "A run that creeps up to its memory limit keeps the young values it stores" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/charge-cut-nursery-test scripts/engine/charge-cut-nursery-test.pas
timeout 120 build/charge-cut-nursery-test
STEP

step "A collection that the system refuses memory leaves every value as it was, in the script and in the host" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/collection-no-memory-test scripts/engine/collection-no-memory-test.pas
export GOCCIA_NURSERY_KB=64 GOCCIA_GC_VERIFY=1
# a case each, side by side
build/collection-no-memory-test cases | GOCCIA_JIT=0 xargs -P "$(nproc)" -I '{}' timeout 600 build/collection-no-memory-test '{}'
# what the JIT keeps outside the heap
timeout 120 build/collection-no-memory-test 6
STEP

step "The collection before the memory limit counts what the nursery's cells take in old space" <<'STEP'
scripts/engine/unit-fpc.sh runner \
  -obuild/promoted-cells-limit-test scripts/engine/promoted-cells-limit-test.pas
timeout 120 build/promoted-cells-limit-test
STEP

step "An object of many properties is refused before its tables grow past the memory limit" <<'STEP'
scripts/engine/unit-fpc.sh runner \
  -obuild/wide-objects-limit-test scripts/engine/wide-objects-limit-test.pas
timeout 120 build/wide-objects-limit-test
STEP

step "A chain of values holds what a plain list of the same operations holds, while the heap collects" <<'STEP'
scripts/engine/unit-fpc.sh engine -obuild/value-chain-test scripts/engine/value-chain-test.pas
timeout 120 build/value-chain-test
STEP

step "Heap verification reports a pointer to a moved nursery cell where it is stored, rooted or scanned" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/gc-verify-stale-test scripts/engine/gc-verify-stale-test.pas
bash scripts/engine/gc-verify-stale-test.sh build/gc-verify-stale-test
STEP

step "A failed compile gives back its templates and is not repeated" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/failed-compile-templates-test scripts/engine/failed-compile-templates-test.pas
timeout 300 build/failed-compile-templates-test
STEP

step "An embedder keeps compiled modules and a hit runs as a compile from source does" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/module-compile-cache-test scripts/engine/module-compile-cache-test.pas
timeout 120 build/module-compile-cache-test
STEP

step "An embedder frees the templates of a compile it never runs" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/free-templates-test scripts/engine/free-templates-test.pas
timeout 60 build/free-templates-test
STEP

step "An embedder's bytecode is read function by function, on the first call" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/lazy-bytecode-bodies-test scripts/engine/lazy-bytecode-bodies-test.pas
timeout 60 build/lazy-bytecode-bodies-test
GOCCIA_JIT_HOT=1 timeout 60 build/lazy-bytecode-bodies-test
GOCCIA_JIT=0 timeout 60 build/lazy-bytecode-bodies-test
STEP

step "Embedders can opt in to Vitest with module-only tests" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/module-only-vitest-test scripts/engine/module-only-vitest-test.pas
timeout 20 build/module-only-vitest-test
STEP

step "Each evaluation of a prelude's class makes private names that every realm's same evaluation shares" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/prelude-private-names-test scripts/engine/prelude-private-names-test.pas
timeout 20 build/prelude-private-names-test
STEP

step "TextDecoder.decode and String.fromCharCode make no RTL allocation per byte or call, and decode charges its bytes" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/text-decode-test scripts/engine/text-decode-test.pas
timeout 20 build/text-decode-test
STEP

step "Native module factories preserve module and engine identity" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/native-module-test scripts/engine/native-module-test.pas
timeout 20 build/native-module-test
STEP

step "Embedders supply modules as source or bytecode on first import" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/module-provider-test scripts/engine/module-provider-test.pas
timeout 20 build/module-provider-test
STEP

step "An engine keeps nothing of an import() that settled or that a failed run dropped" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/import-records-test scripts/engine/import-records-test.pas
timeout 60 build/import-records-test
STEP

step "A host's handles keep their values over collections, are checked on every thread, and cost the same however many" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/value-handles-test scripts/engine/value-handles-test.pas
timeout 60 build/value-handles-test
# the program's own part collects at every allocation; small nurseries move the rest
for kb in 16 64; do
  GOCCIA_GC_VERIFY=1 GOCCIA_NURSERY_KB=$kb timeout 120 build/value-handles-test held
done
STEP

# -Xs- keeps the symbols that thread-state-test.py compares with the registered threadvars
step "Several engines on one thread stay apart, however they are made, called, collected and freed" <<'STEP'
scripts/engine/unit-fpc.sh engine -Xs- -obuild/several-engines-test scripts/engine/several-engines-test.pas
python3 scripts/engine/thread-state-test.py build/several-engines-test
# one after another takes minutes: each part has an engine heap of its own and one thread
pids=()
timeout 300 build/several-engines-test & pids+=($!)
GOCCIA_JIT=1 GOCCIA_JIT_HOT=1 timeout 300 build/several-engines-test walk 11 & pids+=($!)
GOCCIA_GC_VERIFY=1 GOCCIA_NURSERY_KB=16 timeout 300 build/several-engines-test walk 12 & pids+=($!)
GOCCIA_GC_VERIFY=1 GOCCIA_NURSERY_KB=64 GOCCIA_CLONE=1 timeout 300 build/several-engines-test walk 13 & pids+=($!)
GCSTRESS=1 timeout 300 build/several-engines-test walk 14 & pids+=($!)
for pid in "${pids[@]}"; do wait "$pid"; done
STEP

step "The programs of the embedding guide compile, run and print what it says" <<'STEP'
python3 scripts/engine/embedding-examples-test.py engine
STEP

step "A script's import follows its engine's settings whenever it runs, and a set-up load reaches none" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/import-rules-test scripts/engine/import-rules-test.pas
timeout 60 build/import-rules-test
STEP

step "A script imports no module file until the host names a folder or grants read" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/module-read-default-test scripts/engine/module-read-default-test.pas
timeout 60 build/module-read-default-test
STEP

step "A module entry runs again under its file name, and each run evaluates what it is given" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/module-again-test scripts/engine/module-again-test.pas
timeout 120 build/module-again-test
GOCCIA_GC_VERIFY=1 GOCCIA_NURSERY_KB=64 timeout 300 build/module-again-test
STEP

step "An embedder's unrestricted profile runs and compiles the whole language without its switches set" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/unrestricted-profile-test scripts/engine/unrestricted-profile-test.pas
timeout 120 build/unrestricted-profile-test
STEP

step "A native reads its arguments, and makes and reads bytes, through the shared functions" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/native-arguments-test scripts/engine/native-arguments-test.pas
timeout 60 build/native-arguments-test
GOCCIA_GC_VERIFY=1 GOCCIA_NURSERY_KB=16 timeout 300 build/native-arguments-test
STEP

step "Embedders share their own bytes with a script through an ArrayBuffer" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/external-buffer-test scripts/engine/external-buffer-test.pas
timeout 20 build/external-buffer-test
STEP

step "Embedder host work interleaves with built-in events and is discarded on failure" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/embedder-host-work-test scripts/engine/embedder-host-work-test.pas
python3 scripts/engine/embedder-host-work-test.py build/embedder-host-work-test
STEP

step "Each run has its own budget of virtual timers, and one that spends it fails" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/timer-budget-test scripts/engine/timer-budget-test.pas
timeout 60 build/timer-budget-test
STEP

step "A host runs an engine in steps, with timers in real time and limits on direct calls" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/pending-steps-test scripts/engine/pending-steps-test.pas
timeout 120 build/pending-steps-test
# compiled code stops at the same checkpoints: every function compiled on its first entry (ADR 0276)
if [ "$RUNNER_OS" = Linux ] && [ "$(uname -m)" = x86_64 ]; then
  GOCCIA_JIT=1 GOCCIA_JIT_HOT=1 timeout 120 build/pending-steps-test
  # and an engine cloned from an image goes in steps as one made from nothing does
  GOCCIA_CLONE=1 timeout 120 build/pending-steps-test
fi
STEP

# the second run checks the heap at every collection of a small nursery
step "Imports, an entry's own included, wait for a module the host supplies later" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/late-modules-test scripts/engine/late-modules-test.pas
timeout 60 build/late-modules-test
GOCCIA_GC_VERIFY=1 GOCCIA_NURSERY_KB=16 timeout 120 build/late-modules-test
STEP

step "A list of thousands of waiting imports is gone through once (#3757)" <<'STEP'
scripts/engine/unit-fpc.sh runner \
  -obuild/waiting-imports-test scripts/engine/waiting-imports-test.pas
timeout 120 build/waiting-imports-test
STEP

# the second run checks the heap at every collection of a small nursery
step "What a host sets up with values, such as promises, modules and a fetch handler, is held over collections" <<'STEP'
scripts/engine/unit-fpc.sh engine \
  -obuild/host-values-test scripts/engine/host-values-test.pas
timeout 60 build/host-values-test
GOCCIA_GC_VERIFY=1 GOCCIA_NURSERY_KB=16 timeout 120 build/host-values-test
STEP

step "A provider package's download ends at the run's deadline" <<'STEP'
fixture=$(mktemp -d build/provider-deadline.XXXXXX)
scripts/engine/unit-fpc.sh runner \
  -o"$fixture/provider-deadline-test" scripts/engine/provider-deadline-test.pas
timeout 60 "$fixture/provider-deadline-test"
STEP

step "The sandbox host reports an embedder's abort and an embedder native's ceiling as results" <<'STEP'
fixture=$(mktemp -d build/sandbox-host-aborts.XXXXXX)
scripts/engine/unit-fpc.sh runner \
  -o"$fixture/sandbox-host-aborts-test" scripts/engine/sandbox-host-aborts-test.pas
timeout 60 "$fixture/sandbox-host-aborts-test"
STEP

# -Xs- keeps the symbols, which show that the sandbox host links no unit of the command line. The test makes
# hundreds of engines, and the runner's flags have the prelude that they need compiled ahead of time
step "Nested sandbox runs are on the caller's thread, and stops, limits, small stacks and host exceptions reach them" <<'STEP'
fixture=$(mktemp -d build/sandbox-host-nesting.XXXXXX)
scripts/engine/unit-fpc.sh runner -Xs- \
  -o"$fixture/sandbox-host-nesting-test" scripts/engine/sandbox-host-nesting-test.pas
nm "$fixture/sandbox-host-nesting-test" > "$fixture/symbols"
grep -q 'GOCCIA\.SANDBOX\.HOST' "$fixture/symbols"
if grep -m 3 '\(GOCCIA\.\)\?CLI\.' "$fixture/symbols"; then exit 1; fi
timeout 120 "$fixture/sandbox-host-nesting-test"
GOCCIA_GC_VERIFY=1 GOCCIA_NURSERY_KB=64 timeout 300 "$fixture/sandbox-host-nesting-test"
STEP

step "Sandbox runs and their nested runs start as clones of an engine template and print what built engines print" <<'STEP'
fixture=$(mktemp -d build/sandbox-host-template.XXXXXX)
scripts/engine/unit-fpc.sh runner \
  -o"$fixture/sandbox-host-template-test" scripts/engine/sandbox-host-template-test.pas
timeout 120 "$fixture/sandbox-host-template-test"
STEP

step "Source and artifacts report the failing declaration's location" <<'STEP'
fixture=$(mktemp -d build/link-diagnostics.XXXXXX)
trap 'rm -rf "$fixture"' EXIT
scripts/engine/unit-fpc.sh engine \
  "-o$fixture/link-diagnostics-test" scripts/engine/artifact-link-diagnostics-test.pas
timeout 20 "$fixture/link-diagnostics-test" "$fixture"
STEP

step "A symlinked bytecode Script resolves import() from the real directory across runs" <<'STEP'
bash scripts/engine/script-artifact-imports-test.sh
STEP

step "Tampered bytecode files fail in every tier" <<'STEP'
python3 scripts/engine/artifact-tamper-tests.py build/GocciaBundler build/GocciaRunner
STEP

# A short campaign on a seed of its own per run; a finding's input,
# program and report are uploaded.
step "Generated programs agree between the interpreter and the JIT" <<'STEP'
python3 scripts/engine/grammar-fuzz.py build/GocciaFuzzHarness 1000 --jobs 4 \
  --seed "${GITHUB_RUN_ID}" --findings engine-grammar-findings
STEP

finished=1
