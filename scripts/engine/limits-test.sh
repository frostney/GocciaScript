#!/bin/bash
# scripts/engine/limits-test.sh [GOCCIA]: the execution limits of the engine host (--timeout, --max-instructions, --max-stack,
# --max-memory).
# A spent limit aborts the run whatever the script catches: no catch or finally runs, a promise's rejection
# handler does not run, and the host reports it as GocciaRunner does. Prints one line per failing case and exits 1
# when any fails.
set -u
ENGINE=${1:-build/engine/goccia}
D=$(mktemp -d)
trap 'rm -rf "$D"' EXIT
fails=0

# check NAME FLAGS EXPECTED-OUTPUT SOURCE [WATCHDOG-SECONDS]: compares the whole output and exit code
# (1 when EXPECTED starts with "Fatal error", 0 otherwise)
check() {
  local name=$1 flags=$2 want=$3 src=$4 watchdog=${5:-20} got rc want_rc=0
  printf '%s\n' "$src" > "$D/$name.js"
  got=$(timeout "$watchdog" "$ENGINE" $flags "$D/$name.js" 2>&1); rc=$?
  case $want in "Fatal error"*) want_rc=1 ;; esac
  if [ "$got" != "$want" ] || [ $rc -ne $want_rc ]; then
    echo "FAIL $name ($flags): exit $rc, output: $got (want exit $want_rc: $want)"
    fails=$((fails + 1))
  fi
}

check typed-fill-budget --max-instructions=50 'Fatal error: Execution exceeded instruction limit of 50' \
  'const a = new Int32Array(256); a.fill(42); console.log(a[13]);'
# typed-array element loops: one step per element. Single-loop cases run 100,000 elements under a cap of 200, and the
# control shows the script's own bytecode fits under it. Cases with several loops have a cap below their total but
# above the total less any one loop's elements (measured: filter 30,017, sort 12,301, iterables about 20,017, of
# 4,017), so a loop that stopped polling would let the case finish.
TA_CAP=--max-instructions=200
TA_LIMIT='Fatal error: Execution exceeded instruction limit of 200'
check typed-loop-control "$TA_CAP" '42' 'const a = new Int32Array(1); a.indexOf(1); console.log(42);'
check typed-from-array-like-budget "$TA_CAP" "$TA_LIMIT" 'Int32Array.from({ length: 100000 }); console.log(42);'
check typed-map-budget "$TA_CAP" "$TA_LIMIT" 'const a = new Int32Array(100000); a.map(Math.abs); console.log(42);'
check typed-for-each-budget "$TA_CAP" "$TA_LIMIT" 'const a = new Int32Array(100000); a.forEach(Math.abs); console.log(42);'
check typed-every-budget "$TA_CAP" "$TA_LIMIT" 'const a = new Int32Array(100000); a.every(Number.isInteger); console.log(42);'
check typed-reduce-budget "$TA_CAP" "$TA_LIMIT" 'const a = new Int32Array(100000); a.reduce(Math.abs); console.log(42);'
check typed-index-of-budget "$TA_CAP" "$TA_LIMIT" 'const a = new Int32Array(100000); a.indexOf(1); console.log(42);'
check typed-last-index-of-budget "$TA_CAP" "$TA_LIMIT" 'const a = new Int32Array(100000); a.lastIndexOf(1); console.log(42);'
check typed-includes-budget "$TA_CAP" "$TA_LIMIT" 'const a = new Int32Array(100000); a.includes(1); console.log(42);'
check typed-join-budget "$TA_CAP" "$TA_LIMIT" 'const a = new Int32Array(100000); a.join(); console.log(42);'
check typed-reverse-budget "$TA_CAP" "$TA_LIMIT" 'const a = new Int32Array(100000); a.reverse(); console.log(42);'
check typed-set-convert-budget "$TA_CAP" "$TA_LIMIT" 'const a = new Int32Array(100000); new Float64Array(100000).set(a); console.log(42);'
check typed-set-array-like-budget "$TA_CAP" "$TA_LIMIT" 'const a = new Int32Array(100000); a.set({ length: 100000 }); console.log(42);'
check typed-slice-same-type-budget "$TA_CAP" "$TA_LIMIT" 'const a = new Int32Array(100000); a.slice(); console.log(42);'
check typed-to-reversed-budget "$TA_CAP" "$TA_LIMIT" 'const a = new Int32Array(100000); a.toReversed(); console.log(42);'
check typed-with-budget "$TA_CAP" "$TA_LIMIT" 'const a = new Int32Array(100000); a.with(0, 1); console.log(42);'
check typed-construct-convert-budget "$TA_CAP" "$TA_LIMIT" 'const a = new Int32Array(100000); new Float64Array(a); console.log(42);'
check typed-construct-bigint-convert-budget "$TA_CAP" "$TA_LIMIT" 'new BigUint64Array(new BigInt64Array(100000)); console.log(42);'
check typed-slice-convert-budget "$TA_CAP" "$TA_LIMIT" \
  'class G extends Float64Array { static get [Symbol.species]() { return Int32Array; } } new G(100000).slice(); console.log(42);'
check typed-filter-budget --max-instructions=25000 'Fatal error: Execution exceeded instruction limit of 25000' \
  'const a = new Int32Array(10000); a.fill(1); a.filter(Boolean); console.log(42);'
check typed-sort-budget --max-instructions=11800 'Fatal error: Execution exceeded instruction limit of 11800' \
  'const a = new Int32Array(1024); a.sort(); console.log(42);'
check typed-to-sorted-budget --max-instructions=11800 'Fatal error: Execution exceeded instruction limit of 11800' \
  'const a = new Int32Array(1024); a.toSorted(); console.log(42);'
check typed-construct-iterable-budget --max-instructions=15000 'Fatal error: Execution exceeded instruction limit of 15000' \
  'const a = new Int32Array(10000); new Int32Array(a.values()); console.log(42);'
check typed-from-iterable-budget --max-instructions=15000 'Fatal error: Execution exceeded instruction limit of 15000' \
  'const a = new Int32Array(10000); Int32Array.from(a); console.log(42);'
check typed-of-budget --max-instructions=3000 'Fatal error: Execution exceeded instruction limit of 3000' \
  'const b = new Array(2000); Int32Array.of(...b); console.log(42);'
# own-key loops: one step per key listed, and one per key a native then walks. A String's characters are its keys.
# Single-loop cases list 100,000 keys under a cap of 200. Cases with two loops have a cap below their total but above
# the total less either loop's keys (measured: 10,000 keys walked once more 20,013 to 20,016, the array cases 30,019
# and 30,020 with fill's 10,000), so a loop that stopped polling would let the case finish.
check own-keys-control "$TA_CAP" '42' 'Object.keys("x"); console.log(42);'
check own-keys-budget "$TA_CAP" "$TA_LIMIT" 'Object.keys("x".repeat(100000)); console.log(42);'
check own-names-budget "$TA_CAP" "$TA_LIMIT" 'Object.getOwnPropertyNames("x".repeat(100000)); console.log(42);'
# a module namespace's keys are its exports: 1,000 names of one binding cost one step each (measured: 1,021)
printf 'const x = 0;\nexport { %s };\n' "$(seq 0 999 | sed 's/.*/x as a&/' | paste -sd, -)" > "$D/own-exports.js"
check own-namespace-budget "$TA_CAP" "$TA_LIMIT" \
  'import("./own-exports.js").then((ns) => { Object.getOwnPropertyNames(ns); console.log(42); });'
check for-in-keys-budget "$TA_CAP" "$TA_LIMIT" 'for (const k in "x".repeat(100000)) break; console.log(42);'
K_CAP=--max-instructions=15000
K_LIMIT='Fatal error: Execution exceeded instruction limit of 15000'
check own-values-budget "$K_CAP" "$K_LIMIT" 'Object.values("x".repeat(10000)); console.log(42);'
check own-entries-budget "$K_CAP" "$K_LIMIT" 'Object.entries("x".repeat(10000)); console.log(42);'
check own-assign-budget "$K_CAP" "$K_LIMIT" 'Object.assign({}, "x".repeat(10000)); console.log(42);'
check own-spread-budget "$K_CAP" "$K_LIMIT" '({ ..."x".repeat(10000) }); console.log(42);'
check own-descriptors-budget "$K_CAP" "$K_LIMIT" 'Object.getOwnPropertyDescriptors("x".repeat(10000)); console.log(42);'
check own-array-spread-budget --max-instructions=25000 'Fatal error: Execution exceeded instruction limit of 25000' \
  'const a = new Array(10000).fill(0); ({ ...a }); console.log(42);'
check own-freeze-budget --max-instructions=25000 'Fatal error: Execution exceeded instruction limit of 25000' \
  'const a = new Array(10000).fill(0); Object.freeze(a); console.log(42);'
# measured: a for-in over a prototype's keys 20,025, object rest 20,020, a proxy's keys 20,022 (names too) and its
# JSON 30,022, defineProperties' two loops 40,023 and isFrozen 50,024, each with fill's 10,000 where it has one
check own-for-in-proto-budget "$K_CAP" "$K_LIMIT" \
  'for (const k in Object.create(new String("x".repeat(10000)))) break; console.log(42);'
check own-rest-budget "$K_CAP" "$K_LIMIT" 'const { a, ...r } = "x".repeat(10000); console.log(42);'
check own-proxy-keys-budget "$K_CAP" "$K_LIMIT" \
  'Object.keys(new Proxy(new String("x".repeat(10000)), {})); console.log(42);'
check own-proxy-names-budget "$K_CAP" "$K_LIMIT" \
  'Object.getOwnPropertyNames(new Proxy(new String("x".repeat(10000)), {})); console.log(42);'
check own-proxy-json-budget --max-instructions=25000 'Fatal error: Execution exceeded instruction limit of 25000' \
  'JSON.stringify(new Proxy(new String("x".repeat(10000)), {})); console.log(42);'
check own-define-properties-budget --max-instructions=35000 'Fatal error: Execution exceeded instruction limit of 35000' \
  'const d = new Array(10000).fill({}); Object.defineProperties({}, d); console.log(42);'
check own-is-frozen-budget --max-instructions=45000 'Fatal error: Execution exceeded instruction limit of 45000' \
  'const a = Object.freeze(new Array(10000).fill(0)); Object.isFrozen(a); console.log(42);'
# getOwnPropertySymbols reads an object's shape without listing its keys, one step per shape entry: 300 scans of 1,000
# string keys (measured: 369,833, and 68,958 for the control that builds the object and reads one key 300 times)
SYM_SRC='const o = Object.fromEntries(Array.from({ length: 1000 }, (_, i) => ["k" + i, i]));
for (const _ of Array.from({ length: 300 })) Object.getOwnPropertySymbols(o); console.log(42);'
check own-symbols-control --max-instructions=200000 '42' "${SYM_SRC/Object.getOwnPropertySymbols(o)/o.k0}"
check own-symbols-budget --max-instructions=200000 'Fatal error: Execution exceeded instruction limit of 200000' "$SYM_SRC"

T='Fatal error: file timed out after 200ms'
check loop --timeout=200 "$T" 'while (true) {}'
check atomics-wait --timeout=200 "$T" \
  'const a = new Int32Array(new SharedArrayBuffer(4)); try { Atomics.wait(a, 0, 0, 15000); } catch { console.log("caught"); }' 5
# a huge finite timeout waits as an infinite one, until the run's deadline, rather than returning at once
check atomics-wait-huge-timeout --timeout=200 "$T" \
  'Atomics.wait(new Int32Array(new SharedArrayBuffer(4)), 0, 0, 1e300); console.log("returned");'
check atomics-wait-max-timeout --timeout=200 "$T" \
  'Atomics.wait(new Int32Array(new SharedArrayBuffer(4)), 0, 0, Number.MAX_VALUE); console.log("returned");'
# a long finite timeout past 32 bits of milliseconds (about 49.7 days) is a real wait, not one that wraps to zero
check atomics-wait-long-timeout --timeout=200 "$T" \
  'Atomics.wait(new Int32Array(new SharedArrayBuffer(4)), 0, 0, 2 ** 32); console.log("returned");'
check atomics-guest-timeout --timeout=2000 'timed-out' \
  'const a = new Int32Array(new SharedArrayBuffer(4)); console.log(Atomics.wait(a, 0, 0, 10));' 5
# the process exits cleanly after an asynchronous Atomics.waitAsync, settled or still pending at the run's deadline
check atomics-wait-async-exit --timeout=2000 'timed-out' \
  'Atomics.waitAsync(new Int32Array(new SharedArrayBuffer(4)), 0, 0, 10).value.then(r => console.log(r));' 5
check atomics-wait-async-pending-exit --timeout=200 "$T" \
  'Atomics.waitAsync(new Int32Array(new SharedArrayBuffer(4)), 0, 0, 60000).value.then(r => console.log(r));'
check atomics-wait-async-max-timeout --timeout=200 "$T" \
  'Atomics.waitAsync(new Int32Array(new SharedArrayBuffer(4)), 0, 0, Number.MAX_VALUE);'
# one without a timeout, which nothing notifies, does not hold the process
check atomics-wait-async-endless-exit --timeout=60000 'end' \
  'Atomics.waitAsync(new Int32Array(new SharedArrayBuffer(4)), 0, 0); console.log("end");' 5
# unless a cleanup callback, which runs once the waits are done with, notifies it
GOCCIA_HOST=1 check atomics-wait-async-cleanup-notifies --timeout=60000 $'1\nok' \
  'const a = new Int32Array(new SharedArrayBuffer(4)); Atomics.waitAsync(a, 0, 0).value.then((v) => console.log(v));
   const r = new FinalizationRegistry(() => console.log(Atomics.notify(a, 0))); (() => { r.register({}, 0); })();
   GocciaHost.gc();' 5
check do-while --timeout=200 "$T" 'let n = 0; do { n++; } while (true);'
check catch-finally --timeout=200 "$T" \
  'while (true) { try { for (;;) {} } catch (e) { console.log("caught"); } finally { console.log("finally"); } }'
check recursion --timeout=200 "$T" 'function f() { try { f(); } catch { f(); } } f();'
check native-callback --timeout=200 "$T" \
  'try { [1].forEach(() => { for (;;) {} }); } catch (e) { console.log("caught"); }'
check promise-chain --timeout=200 "$T" 'const f = () => Promise.resolve().then(f); f();'
check promise-catch --timeout=200 "$T" \
  'Promise.resolve().then(() => { for (;;) {} }).catch(() => console.log("caught")).finally(() => console.log("finally"));'
check async-loop --timeout=200 "$T" 'async function f() { for (;;) await null; } f().catch(() => console.log("rejected"));'
check generator --timeout=200 "$T" 'function* g() { for (;;) yield 1; } try { for (const x of g()) {} } finally { console.log("finally"); }'
check getter --timeout=200 "$T" 'try { JSON.stringify({ get x() { for (;;) {} } }); } catch { console.log("caught"); }'
# the timer's interrupt against a call in flight, many times at once: a run that sees the frame bound drop before
# Interrupt is set throws a catchable RangeError, the promise job swallows it and the run exits 0
printf '%s\n' 'const f = () => Promise.resolve().then(f); f();' > "$D/race.js"
race=$(seq 1 200 | xargs -P 16 -I{} sh -c "timeout 20 \"$ENGINE\" --timeout=50 \"$D/race.js\" > /dev/null 2>&1; echo \$?" | grep -cv '^1$')
[ "$race" -eq 0 ] || { echo "FAIL timeout-race: $race of 200 runs did not abort"; fails=$((fails + 1)); }
# BigInt work whose time grows faster than its operands stops at the deadline: multiplication, division and radix
# conversion of a value of a few million bits, and parsing a long digit string
check big-square --timeout=200 "$T" 'let b = 3n; for (;;) b = b * b + 1n;'
check big-divide --timeout=200 "$T" 'const b = 3n ** 3000000n; for (;;) b / (b >> 4000000n);'
check big-string --timeout=200 "$T" 'String(7n ** 3000000n);'
check big-parse --timeout=200 "$T" 'BigInt("7".repeat(3000000));'
# a native that lists millions of own keys stops at the deadline: Object.entries of a String object of 4,000,000
# characters runs for about a second with no limit, all of it in one call
check own-entries-timeout --timeout=200 "$T" 'Object.entries("x".repeat(4000000)); console.log("returned");'
check under-timeout --timeout=5000 '499999500000' 'let s = 0; for (let i = 0; i < 1e6; i++) s += i; console.log(s);'
# the deadline counts from the moment the file is handed to the engine (#2965): a file of 1,200,000 statements, about
# 600 ms to pre-parse, parse and compile on a fast machine, times out under 50 ms before any of it runs. Its statements
# sit in a block that never runs, so with no limit it prints at once after its compile.
{
  echo 'let total = 0;'
  echo 'if (globalThis.neverSet) {'
  awk 'BEGIN { for (i = 0; i < 1200000; i++) printf "  total = total + %d;\n", i % 7 }'
  echo '}'
  echo 'console.log("ran " + total);'
} > "$D/compile-heavy.js"
got=$(timeout 60 "$ENGINE" --timeout=50 "$D/compile-heavy.js" 2>&1); rc=$?
if [ "$got" != 'Fatal error: file timed out after 50ms' ] || [ $rc -ne 1 ]; then
  echo "FAIL compile-heavy-timeout: exit $rc, output: $got (want exit 1: Fatal error: file timed out after 50ms)"
  fails=$((fails + 1))
fi
# a module imported while the script runs is compiled under the same deadline (its pre-parse included), and a catch
# does not take the timeout
printf '%s\n' 'import("./compile-heavy.js").then(() => console.log("imported"), (e) => console.log("caught " + e));' \
  > "$D/compile-heavy-import.js"
got=$(timeout 60 "$ENGINE" --timeout=50 "$D/compile-heavy-import.js" 2>&1); rc=$?
if [ "$got" != 'Fatal error: file timed out after 50ms' ] || [ $rc -ne 1 ]; then
  echo "FAIL compile-heavy-import-timeout: exit $rc, output: $got (want exit 1: Fatal error: file timed out after 50ms)"
  fails=$((fails + 1))
fi
got=$(timeout 60 "$ENGINE" "$D/compile-heavy.js" 2>&1); rc=$?
if [ "$got" != 'ran 0' ] || [ $rc -ne 0 ]; then
  echo "FAIL compile-heavy-unlimited: exit $rc, output: $got (want exit 0: ran 0)"
  fails=$((fails + 1))
fi
# The stop is early, not only at the end of the compile. Each file below runs to its end with no limit, printing
# "ran ...". Its time is measured on this machine: the median of three runs, less what the limit's clock does not cover,
# which is the median of three runs of a file that does nothing (the process's start-up and exit) and the engine's
# "load" time for the file (GOCCIA_PHASES: it reads and decodes the file and sets the engine up). The limit is a quarter
# of the time left, at least 50 ms (a few ticks of any system timer). A pass that did not look at the deadline would run
# to its end, so the stopped run must end before halfway between the limit and the whole run. No fixed time is held.
now_ms() { perl -MTime::HiRes=time -e 'printf "%d\n", time * 1000'; }
median3() { printf '%s\n' "$@" | sort -n | sed -n 2p; }
run_ms() {
  local t0 t1
  t0=$(now_ms); timeout 120 "$ENGINE" "$@" > /dev/null 2>&1; t1=$(now_ms)
  echo $((t1 - t0))
}
printf '%s\n' 'console.log("ran");' > "$D/nothing.js"
START_MS=$(median3 "$(run_ms "$D/nothing.js")" "$(run_ms "$D/nothing.js")" "$(run_ms "$D/nothing.js")")
# early_stop NAME FILE [NUM DEN]: FILE prints "ran ..." with no limit, and under NUM/DEN of its time (a quarter
# when not given: a fraction that puts the limit inside the pass the file is built to make the longest) stops early.
# A busy machine can hold up one run and not the others, so there are up to three attempts, each with its own times
# (as scripts/test-cli-apps.ts's expectEarlyStop). A pass that does not look at the deadline runs to its end in each.
early_stop() {
  local name=$1 file=$2 num=${3:-1} den=${4:-4} attempt missed="" whole load limit bound got rc t0 t1 stopped
  # not one of the timed runs: under GOCCIA_PHASES the lexer reads the clock at each token
  got=$(GOCCIA_PHASES=1 timeout 120 "$ENGINE" "$file" 2> "$D/phases"); rc=$?
  load=$(sed -n 's/^phases ms: load \([0-9][0-9]*\) .*/\1/p' "$D/phases")
  case "$rc $got ${load:-none}" in
    "0 ran"*[0-9]) ;;
    *) echo "FAIL $name-unlimited: exit $rc, output: $got $(tail -5 "$D/phases") (want exit 0, ran ... and a load time)"; fails=$((fails + 1)); return ;;
  esac
  for attempt in 1 2 3; do
    whole=$(( $(median3 "$(run_ms "$file")" "$(run_ms "$file")" "$(run_ms "$file")") - START_MS - load ))
    limit=$((whole * num / den)); [ "$limit" -lt 50 ] && limit=50
    bound=$((limit + (whole - limit) / 2))
    t0=$(now_ms); got=$(timeout 120 "$ENGINE" --timeout=$limit "$file" 2>&1); rc=$?; t1=$(now_ms)
    stopped=$((t1 - t0 - START_MS - load))
    [ "$got" = "Fatal error: file timed out after ${limit}ms" ] && [ $rc -eq 1 ] && [ "$stopped" -lt "$bound" ] && return
    missed="$missed
  attempt $attempt: --timeout=$limit should stop within $bound ms (the whole run takes $whole ms), took $stopped ms, exit $rc, output: $got"
  done
  echo "FAIL $name:$missed"
  fails=$((fails + 1))
}
# a module imported inside a try while the script runs: neither its catch nor its finally runs
printf '%s\n' '(async () => {' '  try { await import("./compile-heavy.js"); console.log("imported"); }' \
  '  catch (e) { console.log("caught " + e); }' '  finally { console.log("finally"); }' '})();' > "$D/compile-heavy-try.js"
early_stop compile-heavy-import-early "$D/compile-heavy-try.js"
# the pre-parser's look at each token (Goccia.Scan): a function that is never called is read by the pre-parser alone,
# which skips its body for the parser, so its 2,000,000 statements are the pass
{
  echo 'function f() {'
  awk 'BEGIN { for (i = 0; i < 2000000; i++) print "  x = 1;" }'
  echo '}'
  echo 'console.log("ran");'
} > "$D/scan-statements.js"
early_stop scan-statements "$D/scan-statements.js"
# one token, statement or declaration whose compile grows faster than its text, or a pass over it that looked at the
# deadline nowhere: each file is that construct and little else (as scripts/test-cli-apps.ts's table)
# a numeral of many digits: the lexer's loop over a hexadecimal one and, later in the same run, its conversion, with no
# pre-parse before them (GOCCIA_LAZY=0), whose own look would stop the run; and a legacy octal one's digit check and
# conversion
long_line() { awk -v pre="$1" -v d="$2" -v n="$3" -v post="$4" 'BEGIN { s = d; while (length(s) < n) s = s s; printf "%s%s%s\nconsole.log(\"ran\");\n", pre, substr(s, 1, n), post }'; }
long_line 'const n = 0x' f 32000000 ';' > "$D/hex.js"; GOCCIA_LAZY=0 early_stop hex "$D/hex.js"
GOCCIA_LAZY=0 early_stop hex-conversion "$D/hex.js" 7 10
long_line 'const n = 0' 7 16000000 ';' > "$D/legacy-octal.js"; early_stop legacy-octal "$D/legacy-octal.js"
# a regular expression literal, compiled once to check it, and an array literal of holes
long_line 'const r = /' a 8000000 '/;' > "$D/regexp.js"; early_stop regexp "$D/regexp.js"
long_line 'const a = [' , 4000000 '];' > "$D/holes.js"; early_stop holes "$D/holes.js"
# one class of many methods, classes of many private methods (a private method takes two of a function's 65,535
# locals: four classes of 32,000), and one class of many static blocks
awk 'BEGIN { printf "class C {"; for (i = 0; i < 262144; i++) printf " a%d() {}", i; print " }\nconsole.log(\"ran\");" }' \
  > "$D/class-members.js"
early_stop class-members "$D/class-members.js" 7 10
awk 'BEGIN { for (c = 0; c < 4; c++) { printf "class C%d {", c; for (i = 0; i < 32000; i++) printf " #a%d() {}", i; printf " }\nnew C%d();\n", c }; print "console.log(\"ran\");" }' \
  > "$D/private-methods.js"
early_stop private-methods "$D/private-methods.js" 7 10
awk 'BEGIN { printf "class C {"; for (i = 0; i < 524288; i++) printf " static {}"; print " }\nconsole.log(\"ran\");" }' \
  > "$D/static-blocks.js"
early_stop static-blocks "$D/static-blocks.js" 1 2
# a long hashbang: the pre-parse's scanner skips it as it is created, and a stop there ends the run as a timeout
long_line '#!' a 32000000 '' > "$D/hashbang.js"
got=$(timeout 120 "$ENGINE" --timeout=5ms "$D/hashbang.js" 2>&1); rc=$?
if [ "$got" != "Fatal error: file timed out after 5ms" ] || [ $rc -ne 1 ]; then
  echo "FAIL hashbang: --timeout=5ms should time out, exit $rc, output: $(printf '%s' "$got" | head -2)"
  fails=$((fails + 1))
fi

I='Fatal error: Execution exceeded instruction limit of 1000'
check instr-loop --max-instructions=1000 "$I" 'while (true) {}'
check instr-jobs --max-instructions=1000 "$I" \
  'let n = 0; const f = () => { n++; if (n < 100000) return Promise.resolve().then(f); console.log("done"); }; f();'
check instr-microtasks --max-instructions=1000 "$I" \
  'let n = 0; const f = () => { n++; if (n < 100000) { queueMicrotask(f); return; } console.log("done"); }; f();'
check instr-under --max-instructions=100000 '4950' 'let s = 0; for (let i = 0; i < 100; i++) s += i; console.log(s);'
# the count is exact: the same script needs the same budget every run
SUM='let s = 0; for (let i = 0; i < 100; i++) s += i; console.log(s);'
printf '%s\n' "$SUM" > "$D/sum.js"
lo=1; hi=100000
while [ $((hi - lo)) -gt 1 ]; do m=$(((lo + hi) / 2)); if "$ENGINE" --max-instructions=$m "$D/sum.js" > /dev/null 2>&1; then hi=$m; else lo=$m; fi; done
for k in 1 2 3; do
  "$ENGINE" --max-instructions=$hi "$D/sum.js" > /dev/null 2>&1 || { echo "FAIL instr-exact: $hi passed once, then failed"; fails=$((fails + 1)); break; }
  "$ENGINE" --max-instructions=$((hi - 1)) "$D/sum.js" > /dev/null 2>&1 && { echo "FAIL instr-exact: $((hi - 1)) failed once, then passed"; fails=$((fails + 1)); break; }
done

# --max-memory (ADR 0185): a full collection that leaves more live than the limit refuses at the next back edge or
# call with a catchable RangeError; a script that refuses to free anything after eight refusals in a row ends as a
# spent limit does (the message names the live bytes, which vary; when the refusals were of reservations, such as an
# array's growth, it names the request, ADR 0210). Compiled loops poll for it at their back edges.
R='Uncaught RangeError: Allocation failed: GC heap size exceeds the configured memory limit'
F='Fatal error: Live heap of [0-9]* bytes exceeds the memory limit of 33554432 bytes'
# either ending: which of a loop's refusals comes last depends on where its array's growth falls against the limit
FE='Fatal error: \(Live heap of [0-9]* bytes exceeds\|An allocation of [0-9]* bytes does not fit under\) the memory limit of 33554432 bytes'
checkm() {
  local name=$1 want=$2 wantrc=$3 src=$4 got rc
  printf '%s\n' "$src" > "$D/$name.js"
  got=$(timeout 60 "$ENGINE" --max-memory=32MiB "$D/$name.js" 2>&1); rc=$?
  if ! printf '%s\n' "$got" | grep -qx "$want" || [ $rc -ne "$wantrc" ]; then
    echo "FAIL $name (--max-memory=32MiB): exit $rc, output: $got (want exit $wantrc: $want)"
    fails=$((fails + 1))
  fi
}
GROW='const a = []; while (true) a.push({ x: a.length });'
checkm mem-grow "$R" 1 "$GROW"
checkm mem-catch 'finally' 0 "try { $GROW } catch (e) { console.log('caught'); } finally { console.log('finally'); }"
checkm mem-promise 'caught' 0 "Promise.resolve().then(() => { $GROW }).catch(() => console.log('caught'));"
checkm mem-native "$R" 1 'const a = []; let i = 0; while (true) { a.push(i); i++; }'
checkm mem-strings "$R" 1 'const a = []; for (let i = 0; ; i++) a.push("s" + i);'
checkm mem-swallow "$FE" 1 'const a = []; while (true) { try { while (true) a.push({ x: 1 }); } catch (e) {} }'
checkm mem-swallow-live "$F" 1 'let l = null; while (true) { try { while (true) l = { n: l }; } catch (e) {} }'
checkm mem-recover 'recovered' 0 "let a = []; try { $GROW } catch (e) { a = null; } const b = []; for (let i = 0; i < 1000; i++) b.push({ i }); console.log('recovered');"
check mem-garbage --max-memory=32MiB '1999999000000' \
  'let n = 0; for (let i = 0; i < 2e6; i++) { const o = { x: i }; n += o.x; } console.log(n);'
check mem-reserve --max-memory=32MiB 'RangeError' \
  'try { new ArrayBuffer(64 * 1024 * 1024); } catch (e) { console.log(e.name); }'
# the index keys of 2,000,000 characters pass the limit while Object.entries lists them: the refusal reaches the
# script at the next key, where a native that did not poll ran a full collection for every nursery it filled
check mem-own-entries --max-memory=32MiB 'RangeError' \
  'try { Object.entries("x".repeat(2000000)); console.log("returned"); } catch (e) { console.log(e.name); }'
# a concatenation longer than the engine's longest string (536,870,888 code units, V8's) throws RangeError 'Invalid
# string length' before anything is reserved or allocated, as repeat does (#3569): for + and +=, interpreted and
# compiled, an operand converted first (each in the specification's order: an object's toString, then the
# concatenation; concat converts its arguments one at a time), concat with one and several arguments, and a template
# literal. A string of half that length used twice is the least heap that reaches it: 537 MB, under a 640 MiB limit,
# where making the result would be refused by the limit instead.
HALF='const s = "a".repeat(268435445);'
LONG='RangeError: Invalid string length'
check long-plus --max-memory=640MiB "$LONG" \
  "$HALF try { const t = s + s; console.log('made ' + t.length); } catch (e) { console.log(e.name + ': ' + e.message); }" 60
check long-plus-assign --max-memory=640MiB "$LONG" \
  "$HALF let t = s; try { t += s; console.log('made ' + t.length); } catch (e) { console.log(e.name + ': ' + e.message); }" 60
for hot in 1 ''; do
  GOCCIA_JIT_HOT=$hot check "long-plus-compiled${hot:+-hot}" --max-memory=640MiB "$LONG" \
    "$HALF const add = (a, b) => a + b; for (let i = 0; i < 50; i++) add('x', 'y'); try { const t = add(s, s); console.log('made ' + t.length); } catch (e) { console.log(e.name + ': ' + e.message); }" 60
done
check long-plus-converted --max-memory=640MiB "1 $LONG" \
  "$HALF let n = 0; try { const t = s + { toString() { n++; return s; } }; console.log('made ' + t.length); } catch (e) { console.log(n + ' ' + e.name + ': ' + e.message); }" 60
check long-concat --max-memory=640MiB "$LONG" \
  "$HALF try { const t = s.concat(s); console.log('made ' + t.length); } catch (e) { console.log(e.name + ': ' + e.message); }" 60
check long-concat-several --max-memory=640MiB "1 $LONG" \
  "$HALF let n = 0; try { const t = s.concat({ toString() { n++; return s; } }, { toString() { n++; return 'x'; } }); console.log('made ' + t.length); } catch (e) { console.log(n + ' ' + e.name + ': ' + e.message); }" 60
check long-template --max-memory=640MiB "$LONG" \
  "$HALF try { const t = \`\${s}\${s}\`; console.log('made ' + t.length); } catch (e) { console.log(e.name + ': ' + e.message); }" 60
MEM_RANGE='RangeError: Allocation failed: GC heap size exceeds the configured memory limit'
# the report of a file whose one test, "t", was refused memory: in its function or in the runner's own code around it,
# before or after its assertion was counted. Of the error's stack only the lines are free, and it has none for the
# runner's code; what runs the hooks, of which there are none, says that a callback threw
in_test() {
  local head='0 __GOCCIATEST__ {"totalTests":1,"passed":0,"failed":1,"skipped":0,"totalRunTests":1,"assertions":'
  local names=',"suiteErrors":0,"failedTests":[{"name":"Test \"t\": '
  local text='([^"\[:cntrl:]]|\\(["\/bfnrt]|u[0-9A-Fa-f]{4}))*'
  [[ $1 =~ ^"$head"[12]"$names"('Callback threw an exception: ')?"$MEM_RANGE"(\\n$text)?'","error":""}]}'$ ]]
}
# a limit below what the engine's own set-up needs ends before the script as a spent limit does: the fatal line and
# exit 1, in script mode and with --test (the set-up a test file adds runs under the limit too)
setup_fatal() { printf "Fatal error: The engine's set-up does not fit under the memory limit of %s bytes" "$1"; }
for lim in 1 1000 100000 400000; do
  check "mem-setup-$lim" "--max-memory=$lim" "$(setup_fatal $lim)" 'console.log("ran");'
  check "mem-setup-test-$lim" "--max-memory=$lim --test" "$(setup_fatal $lim)" 'test("t", () => { expect(1).toBe(1); });'
done
# a test file's goccia.json sets the limit the same way
mkdir -p "$D/setup-config"
echo '{ "max-memory": 1000 }' > "$D/setup-config/goccia.json"
echo 'test("t", () => { expect(1).toBe(1); });' > "$D/setup-config/t.test.js"
got=$(timeout 20 "$ENGINE" --test "$D/setup-config/t.test.js" 2>&1); rc=$?
if [ "$got" != "$(setup_fatal 1000)" ] || [ $rc -ne 1 ]; then
  echo "FAIL mem-setup-config (goccia.json max-memory 1000, --test): exit $rc, output: $got"
  fails=$((fails + 1))
fi
# from below the set-up's need to above it (about 0.62 MB for a script, 1.33 MB with --test): each limit ends with the
# set-up's fatal line, or the set-up fits and the file runs, and once a limit runs the file no larger one is the
# set-up's. A script whose own compile passes the limit is refused at its first line, and a test file whose run does
# ends with the limit's error, as any limit a script reaches does. Never an unhandled exception (exit 217),
# --test's setup error (exit 4), which main gave across these ranges, or a suite error with no message (#3557)
echo 'console.log("ran");' > "$D/setup-sweep.js"
echo 'test("t", () => { expect(1).toBe(1); });' > "$D/setup-sweep.test.js"
ran=
for ((lim = 400000; lim <= 1300000; lim += 10000)); do
  got=$(timeout 20 "$ENGINE" --max-memory=$lim "$D/setup-sweep.js" 2>&1); rc=$?
  case "$rc $got" in
    "0 ran" | "1 Uncaught RangeError: Allocation failed: GC heap size exceeds the configured memory limit") ran=$lim ;;
    "1 $(setup_fatal $lim)") [ -z "$ran" ] || { echo "FAIL mem-setup-sweep (--max-memory=$lim): the set-up's fatal line above $ran, which ran the script"; fails=$((fails + 1)); } ;;
    *) echo "FAIL mem-setup-sweep (--max-memory=$lim): exit $rc, output: $got"; fails=$((fails + 1)) ;;
  esac
done
ran=
for ((lim = 600000; lim <= 1600000; lim += 5000)); do
  got=$(timeout 20 "$ENGINE" --max-memory=$lim --test "$D/setup-sweep.test.js" 2>&1); rc=$?
  case "$rc $got" in
    '0 __GOCCIATEST__ {"totalTests":1,"passed":1,"failed":0,'* | \
    '0 __GOCCIATEST__ {"suiteError":"RangeError: Allocation failed: GC heap size exceeds the configured memory limit"}') ran=$lim ;;
    "1 $(setup_fatal $lim)") [ -z "$ran" ] || { echo "FAIL mem-setup-sweep-test (--max-memory=$lim --test): the set-up's fatal line above $ran, which ran the file"; fails=$((fails + 1)); } ;;
    *)
      if in_test "$rc $got"; then ran=$lim
      else echo "FAIL mem-setup-sweep-test (--max-memory=$lim --test): exit $rc, output: $got"; fails=$((fails + 1)); fi ;;
  esac
done
# well above the set-up's need, both run
check mem-setup-fits --max-memory=2000000 'ran' 'console.log("ran");'
got=$(timeout 20 "$ENGINE" --max-memory=2000000 --test "$D/setup-sweep.test.js" 2>&1); rc=$?
case "$rc $got" in
  '0 __GOCCIATEST__ {"totalTests":1,"passed":1,"failed":0,'*) ;;
  *) echo "FAIL mem-setup-fits-test (--max-memory=2000000 --test): exit $rc, output: $got"; fails=$((fails + 1)) ;;
esac
# a realm whose set-up the limit refuses throws the limit's RangeError (it was the stack overflow's); once the script
# lets go of what it kept, a realm is made again
check mem-realm-setup --max-memory=16MiB \
  "$(printf 'realm RangeError Allocation failed: GC heap size exceeds the configured memory limit\n2')" \
  'const kept = []; let at = "none", msg = "none";
try {
  for (const i of Array.from({ length: 100000 }, (_, k) => k)) {
    at = "array"; kept.push(new Array(1000).fill(i));
    if (i % 20 === 0) { at = "realm"; new ShadowRealm(); }
  }
} catch (e) { msg = at + " " + e.name + " " + e.message; }
kept.length = 0;
console.log(msg);
console.log(new ShadowRealm().evaluate("1 + 1"));'
# --test at every limit from the one the set-up does not fit under to the one the file fits under (#3557): a run the
# limit refuses in the suites names the limit's RangeError, one it refuses in the passing file's test
# has that RangeError as the test's failure, any other run that reports has run the whole file, and a set-up that does
# not fit says so. Where those limits lie depends on the build, so a coarse pass finds the lowest limit the
# file reports under and a fine pass sweeps the 20 KB below it, where the suites are refused (about 8 KB on Linux
# x86-64); a coarse pass whose first limit already reports starts above the refusals, and a sweep that meets no
# refusal after the set-up has missed them, and both fail.
printf '%s\n' 'test("t", () => { expect(1).toBe(1); });' > "$D/reason-pass.test.js"
printf '%s\n' 'describe("broken", () => { throw new Error("in the describe"); });' > "$D/reason-broken.test.js"
REPORT_pass='{"totalTests":1,"passed":1,"failed":0,"skipped":0,"totalRunTests":1,"assertions":1,"suiteErrors":0,"failedTests":[]}'
REPORT_broken='{"totalTests":0,"passed":0,"failed":0,"skipped":0,"totalRunTests":0,"assertions":0,"suiteErrors":1,"failedTests":[{"name":"Describe \"broken\": Error: in the describe","error":""}]}'
for kind in pass broken; do
  report_var=REPORT_$kind
  report=${!report_var}
  reports=
  for ((lim = 200000; lim <= 8000000; lim += 10000)); do
    got=$(timeout 20 "$ENGINE" --max-memory=$lim --test "$D/reason-$kind.test.js" 2>&1)
    [ "$got" = "__GOCCIATEST__ $report" ] && { reports=$lim; break; }
  done
  if [ -z "$reports" ]; then
    echo "FAIL mem-test-reason-$kind: no --max-memory up to 8000000 runs the file"; fails=$((fails + 1)); continue
  fi
  if [ "$reports" -eq 200000 ]; then
    echo "FAIL mem-test-reason-$kind: --max-memory=200000 already runs the file: the sweep starts above the refusals"
    fails=$((fails + 1)); continue
  fi
  refused=0 wrong=0 first=
  for ((lim = reports - 20000; lim <= reports + 2500; lim += 250)); do
    got=$(timeout 20 "$ENGINE" --max-memory=$lim --test "$D/reason-$kind.test.js" 2>&1); rc=$?
    case "$rc $got" in
      "0 __GOCCIATEST__ {\"suiteError\":\"$MEM_RANGE\"}") refused=$((refused + 1)) ;;
      # the whole report; a set-up that does not fit
      "0 __GOCCIATEST__ $report" | "1 $(setup_fatal $lim)") ;;
      *) { [ $kind = pass ] && in_test "$rc $got"; } || { wrong=$((wrong + 1)); [ -n "$first" ] || first="--max-memory=$lim: exit $rc, output: $got"; } ;;
    esac
  done
  if [ $wrong -gt 0 ]; then
    echo "FAIL mem-test-reason-$kind: $wrong limits below $((reports + 2500)) report neither the file nor the limit, first $first"
    fails=$((fails + 1))
  elif [ $refused -eq 0 ]; then
    echo "FAIL mem-test-reason-$kind: no limit from $((reports - 20000)) to $((reports + 2500)) was refused after the set-up"
    fails=$((fails + 1))
  fi
done
# the sweep takes a refused test's error with or without a line of the file, as either can be right there. Where the
# file's own code is what the limit refuses, far above the set-up's need, the error names its line
printf '%s\n' 'test("t", () => {' '  const few = [1, 2, 3];' '  few.push(new Array(4000000).fill(0));' '});' > "$D/reason-line.test.js"
got=$(timeout 20 "$ENGINE" --max-memory=16MiB --test "$D/reason-line.test.js" 2>&1); rc=$?
if ! { in_test "$rc $got" && [[ $got =~ reason-line\.test\.js:3:[0-9]+\) ]]; }; then
  echo "FAIL mem-test-reason-line (--max-memory=16MiB --test): exit $rc, output: $got"; fails=$((fails + 1))
fi
# a test whose promise never settles fails alone, once nothing is left to run, and the suites finish with the report
printf '%s\n' 'test("pending", () => new Promise(() => {}));' > "$D/reason-pending.test.js"
got=$(timeout 20 "$ENGINE" --test "$D/reason-pending.test.js" 2>&1); rc=$?
if [ "$got" != '__GOCCIATEST__ {"totalTests":1,"passed":0,"failed":1,"skipped":0,"totalRunTests":1,"assertions":1,"suiteErrors":0,"failedTests":[{"name":"Test \"pending\": Test did not finish: it waits on work that never comes","error":""}]}' ] || [ $rc -ne 0 ]; then
  echo "FAIL test-pending-reason (--test): exit $rc, output: $got"; fails=$((fails + 1))
fi

# --test bounds the test file by --timeout, --max-instructions and --max-stack, as GocciaTestRunner bounds a file
# (#3578). A time or instruction limit spent anywhere in the file, from its top level to an afterAll hook and an async
# test after an await, ends it with the suite error GocciaTestRunner names the file with, and no catch or finally of a
# test runs. The loop never ends, so a --timeout case does not depend on the machine's speed: the outer timeout is far
# above the limit
TLOOP='for (const _ of { [Symbol.iterator]: () => ({ next: () => ({ done: false }) }) }) {}'
TPASS='test("p", () => { expect(1).toBe(1); });'
# test_at PLACE BODY: a test file that runs BODY at PLACE; a test's own BODY runs in a try with a finally that prints
test_at() {
  case $1 in
    top) printf '%s\n%s\n' "$2" "$TPASS" ;;
    describe) printf 'describe("d", () => { %s test("p", () => {}); });\n' "$2" ;;
    beforeAll | beforeEach | afterEach | afterAll) printf '%s(() => { %s });\n%s\n' "$1" "$2" "$TPASS" ;;
    test) printf 'test("t", () => { try { %s } finally { console.log("finally ran"); } });\n' "$2" ;;
    async) printf 'test("t", async () => { await null; await new Promise((r) => setTimeout(r, 1)); try { %s } finally { console.log("finally ran"); } });\n' "$2" ;;
  esac
}
# a report without its assertion count, which these checks leave to the testing library's own tests
no_assertions() { printf '%s' "$1" | sed 's/"assertions":[0-9]*,//'; }
# check_test NAME FLAGS FILE EXPECTED-LINE: the whole output of goccia FLAGS --test FILE (its assertion count left out)
# and exit 0
check_test() {
  local got rc
  got=$(timeout 20 "$ENGINE" $2 --test "$3" 2>&1); rc=$?
  got=$(no_assertions "$got")
  if [ "$got" != "__GOCCIATEST__ $4" ] || [ $rc -ne 0 ]; then
    echo "FAIL $1 ($2 --test): exit $rc, output: $got (want exit 0: __GOCCIATEST__ $4)"; fails=$((fails + 1))
  fi
}
TEST_PLACES='top describe beforeAll beforeEach test async afterEach afterAll'
for place in $TEST_PLACES; do
  test_at $place "$TLOOP" > "$D/limit-$place.test.js"
  check_test "test-timeout-$place" --timeout=300 "$D/limit-$place.test.js" '{"suiteError":"file timed out after 300ms"}'
  check_test "test-instructions-$place" --max-instructions=100000 "$D/limit-$place.test.js" \
    '{"suiteError":"Execution exceeded instruction limit of 100000"}'
done
# a test that waits on the clock (Atomics.wait: the test host's timers are virtual and take no time) ends at the deadline
printf '%s\n' 'test("t", () => { Atomics.wait(new Int32Array(new SharedArrayBuffer(4)), 0, 0, 100000000); });' \
  > "$D/limit-wait.test.js"
check_test test-timeout-wait --timeout=300 "$D/limit-wait.test.js" '{"suiteError":"file timed out after 300ms"}'
# the memory limit's end (eight refusals that free nothing) by its own text, with no "RangeError: " in the top level and
# no "undefined" in the suites; keep is read last, so it holds its blocks while the 1 MiB requests are refused, in a
# function too (ADR 0394)
TMEM='const keep = []; for (const _ of Array(100000).keys()) { try { keep.push(new Uint8Array(65536)); } catch (e) { break; } } for (const _ of Array(100).keys()) { try { new Uint8Array(1048576); } catch (e) {} } keep.length;'
for place in top describe beforeEach test afterAll; do
  test_at $place "$TMEM" > "$D/limit-mem-$place.test.js"
  check_test "test-memory-$place" --max-memory=16777216 "$D/limit-mem-$place.test.js" \
    '{"suiteError":"An allocation of 1048576 bytes does not fit under the memory limit of 16777216 bytes"}'
done
# --max-stack counts from each test function's frame: its RangeError is the test's, to fail with or to catch, and the
# testing library's own calls fit under the bound
printf '%s\n' 'const f = (n) => n === 0 ? 0 : 1 + f(n - 1);' 'test("deep", () => { expect(f(5000)).toBe(5000); });' \
  'test("shallow", () => { expect(f(50)).toBe(50); });' > "$D/limit-deep.test.js"
got=$(timeout 20 "$ENGINE" --max-stack=100 --test "$D/limit-deep.test.js" 2>&1); rc=$?
got=$(no_assertions "$got")
case "$rc $got" in
  '0 __GOCCIATEST__ {"totalTests":2,"passed":1,"failed":1,"skipped":0,"totalRunTests":2,"suiteErrors":0,"failedTests":[{"name":"Test \"deep\": RangeError: Maximum call stack size exceeded'*) ;;
  *) echo "FAIL test-stack-deep (--max-stack=100 --test): exit $rc, output: ${got:0:400}"; fails=$((fails + 1)) ;;
esac
printf '%s\n' 'const f = (n) => n === 0 ? 0 : 1 + f(n - 1);' \
  'test("caught", () => { let caught = null; try { f(5000); } catch (e) { caught = e; } expect(caught).toBeInstanceOf(RangeError); });' \
  > "$D/limit-deep-caught.test.js"
check_test test-stack-caught --max-stack=100 "$D/limit-deep-caught.test.js" \
  '{"totalTests":1,"passed":1,"failed":0,"skipped":0,"totalRunTests":1,"suiteErrors":0,"failedTests":[]}'
# --max-instructions from 1 past the budget the file fits in, and --timeout from 1 ms: each run ends with the limit's
# suite error or with the whole file's report, never a crash, a hang, a report with no reason or one of a file cut
# short, and once a budget runs the whole file every larger one does. Where the file fits depends on the build, so a
# doubling pass finds the first budget that runs it, which a budget of 1 never does (the limit would be ignored), and
# the sweep runs the budgets 1 to 10 and 100 steps over the half below that budget
printf '%s\n' 'describe("d", () => { beforeEach(() => {}); test("a", () => { expect(1).toBe(1); }); test("b", async () => { await null; expect(2).toBe(2); }); });' \
  > "$D/sweep.test.js"
SWEEP_REPORT='{"totalTests":2,"passed":2,"failed":0,"skipped":0,"totalRunTests":2,"suiteErrors":0,"failedTests":[]}'
# sweep_one FLAG VALUE: 0 the whole report, 1 the limit's suite error, 2 anything else (printed)
sweep_one() {
  local got rc text
  case $1 in
    --max-instructions) text="Execution exceeded instruction limit of $2" ;;
    --timeout) text="file timed out after ${2}ms" ;;
  esac
  got=$(timeout 20 "$ENGINE" $1=$2 --test "$D/sweep.test.js" 2>&1); rc=$?
  got=$(no_assertions "$got")
  case "$rc $got" in
    "0 __GOCCIATEST__ $SWEEP_REPORT") return 0 ;;
    "0 __GOCCIATEST__ {\"suiteError\":\"$text\"}") return 1 ;;
  esac
  echo "FAIL test-sweep ($1=$2 --test): exit $rc, output: $got"; fails=$((fails + 1)); return 2
}
fits=
for ((n = 1; n <= 1073741824; n *= 2)); do
  sweep_one --max-instructions $n; r=$?
  [ $r -eq 0 ] && { fits=$n; break; }
  [ $r -eq 2 ] && break
done
if [ -z "$fits" ]; then
  echo "FAIL test-sweep-instructions: no --max-instructions up to 2^30 runs the file"; fails=$((fails + 1))
elif [ "$fits" -eq 1 ]; then
  echo "FAIL test-sweep-instructions: --max-instructions=1 runs the whole file, so the budget is not applied"
  fails=$((fails + 1))
else
  step=$(( fits / 200 )); [ $step -lt 1 ] && step=1
  ran=
  for ((n = 1; n <= 10; n++)); do sweep_one --max-instructions $n; done
  for ((n = fits / 2; n <= fits + 4 * step; n += step)); do
    sweep_one --max-instructions $n; r=$?
    [ $r -eq 0 ] && ran=$n
    if [ $r -eq 1 ] && [ -n "$ran" ]; then
      echo "FAIL test-sweep-instructions: --max-instructions=$n is spent where $ran ran the whole file"; fails=$((fails + 1))
    fi
  done
fi
for ms in 1 2 3 5 8 13 21 34 55 89 144 233 377 610 987 1597; do
  sweep_one --timeout $ms
  check_test "test-sweep-timeout-loop-$ms" --timeout=$ms "$D/limit-test.test.js" "{\"suiteError\":\"file timed out after ${ms}ms\"}"
done

check max-stack --max-stack=100 '100 true' 'let d = 0; function r() { d++; r(); } try { r(); } catch (e) { console.log(d, e instanceof RangeError); }'

# native stack guard in JSON.stringify and JSON.parse on a 1.5 MiB stack (GocciaTestRunner's 64 MiB worker threads hide
# it). Every value nests deeper than the 10,000-level bound: how many levels fit in the stack differs by target and by
# build, so a shallower value can end in the stack check on one and print ok on another. Past the bound a build answers
# with the RangeError from whichever comes first, and one that has lost a stack check overflows wherever 10,000 levels
# do not fit. The stack is small so that they do not fit even when a build makes a level cheap. A check gives another
# size in KiB as its fourth argument.
check_small_stack() {
  local name=$1 want=$2 src=$3 kib=${4:-1536} got rc
  printf '%s\n' "$src" > "$D/$name.js"
  got=$( (ulimit -s "$kib" && timeout 20 "$ENGINE" "$D/$name.js") 2>&1 ); rc=$?
  if [ "$got" != "$want" ] || [ $rc -ne 0 ]; then
    echo "FAIL $name (ulimit -s $kib): exit $rc, output: $got (want exit 0: $want)"
    fails=$((fails + 1))
  fi
}
check_small_stack json-stringify-array-small-stack 'RangeError: Maximum call stack size exceeded' \
  'const v = Array(12000).fill(0).reduce((c) => [c], 0); try { JSON.stringify(v); console.log("ok"); } catch (e) { console.log(e.name + ": " + e.message); }'
check_small_stack json-stringify-object-small-stack 'RangeError: Maximum call stack size exceeded' \
  'const v = Array(12000).fill(0).reduce((c) => ({ c }), 0); try { JSON.stringify(v); console.log("ok"); } catch (e) { console.log(e.name + ": " + e.message); }'
check_small_stack json-stringify-indent-small-stack 'RangeError: Maximum call stack size exceeded' \
  'const v = Array(12000).fill(0).reduce((c) => ({ c }), 0); try { JSON.stringify(v, null, 1); console.log("ok"); } catch (e) { console.log(e.name + ": " + e.message); }'
check_small_stack json-parse-array-small-stack 'RangeError: Maximum call stack size exceeded' \
  'try { JSON.parse("[".repeat(12000) + "]".repeat(12000)); console.log("ok"); } catch (e) { console.log(e.name + ": " + e.message); }'
check_small_stack json-parse-object-small-stack 'RangeError: Maximum call stack size exceeded' \
  'try { JSON.parse("{\"c\":".repeat(12000) + "0" + "}".repeat(12000)); console.log("ok"); } catch (e) { console.log(e.name + ": " + e.message); }'
# the reviver walk meets a deep value only when the reviver puts one in: the parser refuses deep text before the walk starts
check_small_stack json-parse-reviver-inject-small-stack 'RangeError: Maximum call stack size exceeded' \
  'const deep = Array(12000).fill(0).reduce((c) => [c], 0); const h = { revive(k, v) { if (k === "a") this.b = deep; return v; } }; try { JSON.parse("{\"a\":1,\"b\":2}", h.revive); console.log("ok"); } catch (e) { console.log(e.name + ": " + e.message); }'
# native stack guard in Array.prototype.flat on a 1.5 MiB stack (#2788): catches the RangeError and recovers
check_small_stack flat-deep-small-stack 'RangeError: Maximum call stack size exceeded;ok;3' \
  'const v = Array(50000).fill(0).reduce((c) => [c], 0); let msg = "ok"; try { v.flat(Infinity); } catch (e) { msg = e.name + ": " + e.message; } const again = [1, [2, [3]]].flat(Infinity); console.log(msg + ";ok;" + again.length);'
check_small_stack flat-cyclic-small-stack 'RangeError: Maximum call stack size exceeded;ok;3' \
  'const a = []; a.push(a); let msg = "ok"; try { a.flat(Infinity); } catch (e) { msg = e.name + ": " + e.message; } console.log(msg + ";ok;" + [1, [2, [3]]].flat(Infinity).length);'
# Reflect.set, super, and Proxy forwarding walk long ordinary chains iteratively on a 1.5 MiB stack (#2789),
# while recursive proxy chains stop with a catchable RangeError
check_small_stack reflect-set-long-chain-small-stack 'true true true true' \
  'let o = {}; for (let i = 0; i < 40000; i++) o = Object.create(o); const r1 = Object.create(o); const ok1 = Reflect.set(r1, "x", 1) && Object.hasOwn(r1, "x"); const s = { __proto__: o, m() { super.x = 2; } }; s.m(); const ok2 = Object.hasOwn(s, "x"); const pt = Object.create(o); new Proxy(pt, {}).x = 3; const ok3 = Object.hasOwn(pt, "x"); const pp = Object.create(new Proxy(o, {})); pp.x = 4; const ok4 = Object.hasOwn(pp, "x"); console.log(ok1, ok2, ok3, ok4);'
check_small_stack reflect-set-proxy-chain-small-stack 'RangeError: Maximum call stack size exceeded;RangeError: Maximum call stack size exceeded;true' \
  'const cyc = {}; Object.setPrototypeOf(cyc, new Proxy(Object.create(cyc), {})); let m1 = "ok"; try { Reflect.set(cyc, "x", 1); } catch (e) { m1 = e.name + ": " + e.message; } let p = {}; for (let i = 0; i < 40000; i++) p = new Proxy(Object.create(p), {}); let m2 = "ok"; try { Reflect.set(p, "x", 1); } catch (e) { m2 = e.name + ": " + e.message; } const after = {}; console.log(m1 + ";" + m2 + ";" + Reflect.set(after, "k", 1));'
# a pattern with many choices compiles without native stack for each of them (#2824)
for item in 'a?' 'a*' '(?:a)?' '[ab]?' 'a{0,1}' 'a??' 'ab|' '(?=a)?'; do
  check_small_stack "regexp-many-choices $item" 'compiled' \
    "new RegExp('$item'.repeat(300000) + 'b'); console.log('compiled');"
done
# a stack of 1 MiB or less keeps a quarter of itself free (#3451); 128 KiB is the smallest the engine supports
# the tallest tree known from real code, a chain of 658 method calls, fits a stack of 1 MiB, and so does the deepest
# nesting, 172 levels
check_small_stack real-nesting-1024 'object' \
  "const v = $(python3 -c 'print("{ a: " * 172 + "1" + " }" * 172)'); console.log(typeof v);" 1024
check_small_stack real-chain-1024 'object' \
  "const set = { add() { return this; } }; console.log(typeof set$(python3 -c 'print(".add(1, 2)" * 670)'));" 1024
check_small_stack bound-instanceof-128 'done' \
  'class A {} const b = Array(900).fill(0).reduce((f) => f.bind(null), A); try { new A() instanceof b; } catch (e) { if (e.name !== "RangeError") throw e; } console.log("done");' 128
for kib in 1024 512 128; do
  check_small_stack "callback-$kib" 'RangeError: Maximum call stack size exceeded' \
    'const f = (n) => [n].map((x) => f(x + 1)); try { f(0); } catch (e) { console.log(e.name + ": " + e.message); }' "$kib"
  check_small_stack "getter-$kib" 'RangeError: Maximum call stack size exceeded' \
    'const o = { get x() { return [1].map(() => this.x); } }; try { o.x; } catch (e) { console.log(e.name + ": " + e.message); }' "$kib"
  check_small_stack "json-stringify-$kib" 'RangeError: Maximum call stack size exceeded' \
    'const v = Array(12000).fill(0).reduce((c) => [c], 0); try { JSON.stringify(v); } catch (e) { console.log(e.name + ": " + e.message); }' "$kib"
  # first calls of functions the engine compiles only then, on the way back from the bottom of a recursion through
  # callbacks, every second one as a callback itself: those at the bottom throw what any call does where the stack
  # ends, and none a SyntaxError
  check_small_stack "lazy-compile-$kib" '40 RangeError' \
    "$(python3 -c '
fns = ",\n".join("function f%d() { const b = %s%d%s; const pad = \"%s\"; return b; }" % (i, "[" * 12, i, "]" * 12, "x" * 60) for i in range(40))
print("const lazy = [\n%s];" % fns)
print("const names = new Set(); let i = 0;")
print("const call = () => { if (i < lazy.length) try { const f = lazy[i++]; if (i % 2) [1].forEach(f); else f(); }")
print("  catch (e) { names.add(e.name); } };")
print("const down = () => { try { [1].forEach(down); } catch {} call(); };")
print("down(); console.log(i, [...names].join());")')" "$kib"
  # a pattern's classes compile without the native stack paying for the ranges a class can hold: on their own, and on
  # the way back from the bottom of a recursion, where compiling may throw but does not end the process
  check_small_stack "regexp-classes-$kib" 'compiled;done' \
    'const classes = [["[\\d]", ""], ["[\\W]", "iu"], ["\\W", "iu"], ["\\s", ""], ["\\p{L}", "u"], ["[^\\P{L}]", "iu"], ["[\\p{L}--[^a-z]]", "v"], ["[\\p{L}&&\\P{Lu}]", "iv"]]; let n = 0; const compile = () => { for (const [source, flags] of classes) new RegExp(source + "|" + n++, flags); }; compile(); let left = 60; const down = () => { try { [1].forEach(down); } catch {} if (left-- > 0) try { compile(); } catch (e) { if (e.name !== "RangeError" && e.name !== "SyntaxError") throw e; } }; down(); console.log("compiled;done");' "$kib"
done

# a file that does not exist, or none: an error and its exit status, not an unhandled exception
got=$("$ENGINE" "$D/missing.js" 2>&1); rc=$?
[ "$got" = "Error: Path not found: $D/missing.js" ] && [ $rc -eq 1 ] ||
  { echo "FAIL missing-file: exit $rc, output: $got"; fails=$((fails + 1)); }
got=$("$ENGINE" 2>&1); rc=$?
[ "$got" = "Usage: goccia [options] [--] <file>" ] && [ $rc -eq 2 ] ||
  { echo "FAIL no-file: exit $rc, output: $got"; fails=$((fails + 1)); }

# pre-parser nesting limit and native stack guard (#2817). In lazy mode, the default, the pre-parser reads the whole
# file first and the parser then skips the bodies of functions not yet called, so only the pre-parser bounds those.
# Each generated case is refused with the nesting limit's message and exit status 1. Two kinds:
# - 100,000 levels or more, most at the top level and some inside a function, a method or a class body: the pre-parser
#   stops with the error instead of overflowing the native stack.
# - preparse-at-limit-*: one level past the parser's limit, in a function that is never called. A pre-parser that
#   counts a level fewer than the parser there accepts the file, the body is never parsed and the program runs; each
#   case names the routine of source/engine/Goccia.PreParse.pas whose count it needs. (A pre-parser that counts a
#   level more refuses the file, which then goes to the eager parse: the result is the same, so no case here shows it.
#   It does so in a for-in or for-of head that is an expression and in most parameter defaults of an arrow function.)
# After the generated cases: an import() of such a file rejects with a SyntaxError that the importing program catches
# (exit status 0), and five runs on a small stack, which may end with the stack guard's message instead.
NEST_MSG='parse error: Nesting exceeds the supported limit of 1024 levels'
STACK_MSG='parse error: Nesting is too deep for the native stack that is left'
PREPARSE_CASES=$(python3 - "$D" <<'PY'
import os, sys
d = sys.argv[1]
N = 100000
cases = [
    ("preparse-parens", "const x = " + "(" * N + "1" + ")" * N + ";"),
    ("preparse-arrays", "const x = " + "[" * N + "1" + "]" * N + ";"),
    ("preparse-objects", "const x = " + "{a:" * N + "1" + "}" * N + ";"),
    ("preparse-calls", "const f = v => v; const x = " + "f(" * N + "1" + ")" * N + ";"),
    ("preparse-arrows", "const x = " + "() => " * N + "1;"),
    ("preparse-arrows-block", "const x = " + "() => { return " * N + "1" + "; }" * N + ";"),
    ("preparse-templates", "const x = " + "`${" * N + "1" + "}`" * N + ";"),
    ("preparse-blocks", "{" * N + "1;" + "}" * N),
    ("preparse-decl-array-pat", "const " + "[" * N + "a" + "]" * N + " = [];"),
    ("preparse-decl-obj-pat", "const " + "{a:" * N + "b" + "}" * N + " = {};"),
    ("preparse-decl-rest-pat", "const " + "[..." * (2 * N) + "a" + "]" * (2 * N) + " = [];"),
    ("preparse-param-array-pat", "function f(" + "[" * N + "a" + "]" * N + ") {}"),
    ("preparse-param-obj-pat", "function f(" + "{a:" * N + "b" + "}" * N + ") {}"),
    ("preparse-param-default", "function f(a = " + "(" * N + "1" + ")" * N + ") {}"),
    ("preparse-assign-array-pat", "let a; " + "[" * N + "a" + "]" * N + " = [];"),
    ("preparse-assign-obj-pat", "let b; (" + "{a:" * N + "b" + "}" * N + " = {});"),
    ("preparse-class-extends", "const C = " + "class extends " * N + "class {}" + " {}" * N + ";"),
    ("preparse-class-in-field", "const C = " + "class { a = " * N + "1" + " }" * N + ";"),
    ("preparse-class-in-method", "class C { " + "m() { class D { " * N + "x() {}" + " } }" * N + " }"),
    ("preparse-class-in-static", "class C { " + "static { class D { " * N + "x = 1;" + " } }" * N + " }"),
    ("preparse-class-decorator", "const d = () => x => x; const C = " + "@(d(" * N + "1" + ")) class {}" * N + ";"),
    ("preparse-fn-decl", "function f() { " * N + "return 1;" + " }" * N),
    ("preparse-obj-method", "const o = " + "{ m() { return " * N + "1" + "; } }" * N + ";"),
    ("preparse-cond-test", "const x = " + "(" * N + "1" + " ? 2 : 3)" * N + ";"),
    ("preparse-cond-conseq", "const x = " + "1 ? " * N + "2" + " : 3" * N + ";"),
    ("preparse-cond-alt", "const x = " + "1 ? 2 : " * N + "3;"),
    ("preparse-computed-member", "const a = {}; const x = " + "a[" * N + "0" + "]" * N + ";"),
    ("preparse-opt-computed", "const a = {}; const x = " + "a?.[" * N + "0" + "]" * N + ";"),
    ("preparse-yield-chain", "function* g() { return " + "yield " * N + "1; }"),
    ("preparse-exp-chain", "const x = " + "2 ** " * N + "1;"),
    ("preparse-assign-chain", "let a = 0; " + "a = " * N + "1;"),
    ("preparse-obj-computed-key", "const x = " + "{[" * N + "1" + "]:1}" * N + ";"),
    ("preparse-array-spread", "const x = " + "[..." * N + "[]" + "]" * N + ";"),
    ("preparse-if-else-if", "if (0) {} " + "else if (0) {} " * N + "else {}"),
    ("preparse-nested-for", "for (;0;) " * N + "1;"),
    ("preparse-nested-while", "while (0) " * N + "1;"),
    ("preparse-nested-do", "do " * N + "1;" + " while (0);" * N),
    ("preparse-nested-switch", "switch (0) { case 0: " * N + "break;" + " }" * N),
    ("preparse-nested-try", "try { " * N + "1;" + " } catch {}" * N),
    ("preparse-nested-labels", "".join(f"L{i}: " for i in range(N)) + "1;"),
    ("preparse-nested-with", "with ({}) " * N + "1;"),
    ("preparse-unary-bang", "const x = " + "!" * 250000 + "1;"),
    ("preparse-await-chain", "async function f() { return " + "await " * 250000 + "1; }"),
    # invalid at any depth (`++ ++x` has no simple target): it reaches the pre-parser's nesting limit through
    # NestedUnary before the target is checked, so it shows that `++` and `--` count their operand
    ("preparse-inc-chain", "let x = 0; " + "++ " * 250000 + "x;"),
    ("preparse-new-chain", "const C = function() {}; const x = " + "new " * 250000 + "C;"),
]
# one level past the parser's limit, inside g, which is never called. Beside its steps a shape has three levels, g's
# declaration among them, so a shape of one level per step runs with 1,021 steps and is refused with 1,022
def g(body):
    return "function g() { " + body + " }\nconsole.log(\"ran\");"
cases += [
    ("preparse-at-limit-statement", g("{" * 1022 + "1;" + "}" * 1022)),  # ParseStatement
    ("preparse-at-limit-assignment", g("const x = " + "(" * 1022 + "1" + ")" * 1022 + ";")),  # ParseAssignment
    ("preparse-at-limit-exponent", g("const x = " + "2 ** " * 1022 + "1;")),  # NestedBinary
    ("preparse-at-limit-prefix", g("const x = " + "!" * 1022 + "1;")),  # NestedUnary
    ("preparse-at-limit-new", g("const x = " + "new " * 1022 + "C;")),  # ParseNew
    ("preparse-at-limit-extends", g("const C = " + "class extends " * 1022 + "class {}" + " {}" * 1022 + ";")),  # ParseClass
    # three levels a step (the decorator, its parenthesized expression and the call's argument) and two more innermost
    ("preparse-at-limit-decorator", g("const C = " + "@(d(" * 340 + "((1))" + ")) class {}" * 340 + ";")),  # ParseDecorators
    # two levels a step: the directive's statement and its expression
    ("preparse-at-limit-directive", g('"x" + function(){ ' * 511 + "x" + " }" * 511 + ";")),  # ParseDirectives
    ("preparse-at-limit-array-literal", g("const x = " + "[" * 1022 + "1" + "]" * 1022 + ";")),  # LoneLiteral
    ("preparse-at-limit-object-literal", g("const x = " + "{a:" * 1022 + "1" + "}" * 1022 + ";")),  # LoneLiteral
    # ParseBindingTarget's patterns, and the name innermost (ParseBindingElement, and its rest targets)
    ("preparse-at-limit-array-pattern", g("const " + "[" * 1022 + "a" + "]" * 1022 + " = [];")),
    ("preparse-at-limit-object-pattern", g("const " + "{a:" * 1022 + "b" + "}" * 1022 + " = {};")),
    ("preparse-at-limit-array-rest", g("const " + "[..." * 1022 + "a" + "]" * 1022 + " = [];")),
    ("preparse-at-limit-object-rest", g("const " + "{a:" * 1021 + "{...r}" + "}" * 1021 + " = {};")),
]
for name, src in cases:
    with open(os.path.join(d, name + ".js"), "w") as f:
        f.write(src + "\n")
    print(name)
with open(os.path.join(d, "preparse-import-module.js"), "w") as f:
    f.write('import("./preparse-parens.js").catch(e => console.log(e.name + ": " + e.message));\n')
PY
) || { echo "FAIL preparse: the case generator failed"; fails=$((fails + 1)); }
for name in $PREPARSE_CASES; do
  got=$(timeout 20 "$ENGINE" "$D/$name.js" 2>&1); rc=$?
  if [ "$got" != "$NEST_MSG" ] || [ $rc -ne 1 ]; then
    echo "FAIL $name: exit $rc, output: $got (want exit 1: $NEST_MSG)"
    fails=$((fails + 1))
  fi
done
got=$(timeout 20 "$ENGINE" "$D/preparse-import-module.js" 2>&1); rc=$?
if [ "$got" != "SyntaxError: Nesting exceeds the supported limit of 1024 levels" ] || [ $rc -ne 0 ]; then
  echo "FAIL preparse-import-module: exit $rc, output: $got"
  fails=$((fails + 1))
fi
# Cover grammars (#2857): an arrow function's parameters, an async arrow's, an array or object pattern being assigned, a
# for-in or for-of head and a pattern that is a target inside another pattern are read first as an expression and then
# again as what they turn out to be. The pre-parser remembers each first reading that sits inside another, so a
# default holding the next level is not read twice per level (2^40 readings for 40 levels). Each form, nested in the
# default or in the target, and mixtures of them, nested 40 levels deep runs at once; a pre-parser that doubles again
# does not finish within the 20 seconds. Past the nesting limit each form is refused with the limit's message, as the
# generated cases above are.
python3 - "$D" <<'PY'
import os, sys
d = sys.argv[1]
EXPR = {
    "arrow": "(a = %s) => 1",
    "async": "async (a = %s) => 1",
    "array": "([a = %s] = [])",
    "object": "({a = %s} = {})",
    "narray": "([[a = %s]] = [[]])",
    "nobject": "({x: {a = %s}} = {x: {}})",
}
STMT = {
    "forof": "for ([a = () => { %s }] of []);",
    "forin": "for ({a = () => { %s }} in {});",
    "fornest": "for ([[a = () => { %s }]] of [[[]]]);",
    "arrow": "((a = () => { %s }) => 1);",
    "async": "(async (a = () => { %s }) => 1);",
    "array": "([a = () => { %s }] = []);",
    "object": "({a = () => { %s }} = {});",
    "narray": "([[a = () => { %s }]] = [[]]);",
    "nobject": "({x: {a = () => { %s }}} = {x: {}});",
}
MIXES = {
    "mix": ["arrow", "async", "array", "object", "narray", "nobject"],
    "formix": ["forof", "forin", "fornest"],
    "stmix": ["forof", "arrow", "forin", "async", "array", "fornest", "object", "narray", "nobject"],
}

def program(form, n):
    if form == "target":
        # the pattern nests in the target, not in the default: [[[a = []] = []] = []] = []
        t = "a"
        for i in range(n):
            t = "[" + t + " = []]"
        return "let a;\n" + t + " = [];\nconsole.log(\"ran\");\n"
    if form in STMT and form not in EXPR or form in ("formix", "stmix"):
        s = "0;"
        for i in range(n):
            s = STMT[MIXES[form][i % len(MIXES[form])] if form in MIXES else form] % s
        return "let a;\n" + s + "\nconsole.log(\"ran\");\n"
    s = "1"
    for i in range(n):
        s = EXPR[MIXES[form][i % len(MIXES[form])] if form in MIXES else form] % s
    return "let a;\nconst x = " + s + ";\nconsole.log(typeof x);\n"

FORMS = ["arrow", "async", "array", "object", "narray", "nobject", "target", "mix", "forof", "forin", "fornest",
         "formix", "stmix"]
for form in FORMS:
    open(os.path.join(d, "cover-" + form + ".js"), "w").write(program(form, 40))
    open(os.path.join(d, "cover-" + form + "-past-limit.js"), "w").write(program(form, 1100))
PY
for case in arrow:function async:function array:object object:object narray:object nobject:object target:ran \
    mix:object forof:ran forin:ran fornest:ran formix:ran stmix:ran; do
  name=cover-${case%%:*} want=${case#*:}
  got=$(timeout 20 "$ENGINE" "$D/$name.js" 2>&1); rc=$?
  if [ "$got" != "$want" ] || [ $rc -ne 0 ]; then
    echo "FAIL $name (40 levels): exit $rc, output: $got (want exit 0: $want)"
    fails=$((fails + 1))
  fi
  got=$(timeout 20 "$ENGINE" "$D/$name-past-limit.js" 2>&1); rc=$?
  if [ "$got" != "$NEST_MSG" ] || [ $rc -ne 1 ]; then
    echo "FAIL $name-past-limit: exit $rc, output: $got (want exit 1: $NEST_MSG)"
    fails=$((fails + 1))
  fi
done
# On a small stack. Once the pre-parser refuses a file, the parser reads it and prints its own error, so the message
# is the parser's. Measured on macOS arm64: every case below prints the stack guard's message. Without the
# pre-parser's stack guard the four 1 MiB cases still pass, since the pre-parser reaches the 1,024-level limit within
# 1 MiB there; only the 512 KiB case shows the guard, as a segmentation fault without it.
for name in preparse-parens preparse-blocks preparse-unary-bang preparse-new-chain; do
  got=$( (ulimit -s 1024 && timeout 20 "$ENGINE" "$D/$name.js") 2>&1 ); rc=$?
  if { [ "$got" != "$NEST_MSG" ] && [ "$got" != "$STACK_MSG" ]; } || [ $rc -ne 1 ]; then
    echo "FAIL $name (ulimit -s 1024): exit $rc, output: $got (want exit 1: nesting limit or stack guard)"
    fails=$((fails + 1))
  fi
done
got=$( (ulimit -s 512 && timeout 20 "$ENGINE" "$D/preparse-parens.js") 2>&1 ); rc=$?
if { [ "$got" != "$NEST_MSG" ] && [ "$got" != "$STACK_MSG" ]; } || [ $rc -ne 1 ]; then
  echo "FAIL preparse-parens (ulimit -s 512): exit $rc, output: $got (want exit 1: nesting limit or stack guard)"
  fails=$((fails + 1))
fi
# Accepted by an 8 MiB stack, too tall for these: the passes after the parse recurse once per link of a chain, which the
# parse reads in a loop.
python3 - "$D" <<'PY'
import sys
d = sys.argv[1]
for name, src in {
    "stack-sum": "const n = 1" + " + 1" * 4000 + ";",
    "stack-calls": "const f = () => f; f" + "()" * 4000 + ";",
}.items():
    open(f"{d}/{name}.js", "w").write(src)
PY
for name in stack-sum stack-calls; do
  for kib in 1536 1024 512 128; do
    got=$( (ulimit -s "$kib" && timeout 20 "$ENGINE" "$D/$name.js") 2>&1 ); rc=$?
    if [ "$got" != "$STACK_MSG" ] || [ $rc -ne 1 ]; then
      echo "FAIL $name (ulimit -s $kib): exit $rc, output: $got (want exit 1: $STACK_MSG)"
      fails=$((fails + 1))
    fi
  done
  timeout 20 "$ENGINE" "$D/$name.js" > /dev/null 2>&1 || { echo "FAIL $name (default stack)"; fails=$((fails + 1)); }
done
# These take more stack per level after the parse than in it, so there are depths the parse lets through and a later pass
# has to refuse (exit 1): the compiler for the first two, the parser's look at a match pattern's names for the last.
for depth in 60 100 150 200 250 300 400 500 650 800 1000; do
  python3 - "$D" $depth <<'PY'
import sys
d, n = sys.argv[1], int(sys.argv[2])
for name, src in {
    "stack-power": "const n = 1" + " ** 1" * n + ";",
    "stack-binding-pattern": "for (const " + "[" * n + "a" + "]" * n + " of []) {}",
    "stack-match-not": "const n = 1 is " + "not " * n + "1;",
}.items():
    open(f"{d}/{name}.js", "w").write(src)
PY
  for name in stack-power stack-binding-pattern stack-match-not; do
    for kib in 512 256 128; do
      got=$( (ulimit -s "$kib" && timeout 20 "$ENGINE" "$D/$name.js") 2>&1 ); rc=$?
      case "$rc:$got" in
        0:) ;;
        1:"$STACK_MSG" | 1:"compile ${STACK_MSG#parse }") ;;
        *) echo "FAIL $name ($depth deep, ulimit -s $kib): exit $rc, output: $got"; fails=$((fails + 1)) ;;
      esac
    done
  done
done
# A function the engine compiles at its first call, too tall for the stack wherever it is called: its own SyntaxError.
python3 -c 'print("function tall() { return 1" + " + 1" * 4000 + "; }\ntry { tall(); } catch (e) { console.log(e.name); }")' > "$D/lazy-tall.js"
for kib in 1536 512; do
  got=$( (ulimit -s "$kib" && timeout 20 "$ENGINE" "$D/lazy-tall.js") 2>&1 ); rc=$?
  if [ "$got" != SyntaxError ] || [ $rc -ne 0 ]; then
    echo "FAIL lazy-tall (ulimit -s $kib): exit $rc, output: $got (want exit 0: SyntaxError)"
    fails=$((fails + 1))
  fi
done

[ $fails -eq 0 ] && echo "limits: all passed" || { echo "limits: $fails failed"; exit 1; }
