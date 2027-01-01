#!/bin/bash
# scripts/engine/watchdog-test.sh [GOCCIA]: the engine binary's development watchdog (GOCCIA_WATCHDOG=N) ends a run
# that goes on for more than N seconds with exit status 9, after printing the frames of the run it ends, innermost
# first, each as its function's name and line (#3701): while a nested call loops, while a native call blocks, and
# while a loop the JIT compiled runs. A value that is not a whole number of seconds from 1 up is refused as an
# invalid option value is, with the same exit status. A run that ends while the watchdog prints ends with the
# watchdog's status. The sampler (GOCCIA_SAMPLE=1), which reads the same frames, attributes its samples to the
# function that runs. Prints one line per failing case and exits 1 when any fails.
set -u
ENGINE=${1:-build/engine/goccia}
D=$(mktemp -d)
trap 'rm -rf "$D"' EXIT
fails=0

fail() {
  echo "FAIL $1"
  fails=$((fails + 1))
}

# watch NAME SOURCE EXPECTED-LINE...: runs SOURCE under GOCCIA_WATCHDOG=1 and expects exit status 9 and stderr
# holding each expected line, in that order, after the "watchdog: N frames" line (extra environment: $WATCH_ENV)
watch() {
  local name=$1 src=$2 got rc want rest
  shift 2
  printf '%s\n' "$src" > "$D/$name.js"
  got=$(env GOCCIA_WATCHDOG=1 ${WATCH_ENV:-} timeout 30 "$ENGINE" "$D/$name.js" 2>&1 >/dev/null); rc=$?
  if [ $rc -ne 9 ]; then
    fail "$name: exit $rc, want 9; output: $got"
    return
  fi
  case $got in
    "watchdog: "*" frames"*) ;;
    *) fail "$name: no frame count; output: $got"; return ;;
  esac
  rest=$got
  for want in "$@"; do
    case $rest in
      *"$want"*) rest=${rest#*"$want"} ;;
      *) fail "$name: no line '$want' in order; output: $got"; return ;;
    esac
  done
}

# a loop two calls deep: the looping function, its caller at the call, the script at its call
watch nested 'function spin() {
  while (true) {}
}
function outer() {
  spin();
}
outer();' "watchdog: 3 frames" $'\n  spin line ' $'\n  outer line 5' $'\n  <script> line 7'

# a native call that blocks: the frames of the code that called it
watch native 'function wait() {
  Atomics.wait(new Int32Array(new SharedArrayBuffer(4)), 0, 0, 20000);
}
wait();' "watchdog: 2 frames" $'\n  wait line 2' $'\n  <script> line 4'

# a loop the JIT compiled (where it compiles: Linux on x86-64)
if [ "$(uname -s)" = Linux ] && [ "$(uname -m)" = x86_64 ]; then
  WATCH_ENV='GOCCIA_JIT=1 GOCCIA_JIT_HOT=1' watch jit 'function count() {
  let n = 0;
  for (;;) { n = (n + 1) | 0; }
}
count();' "watchdog: 2 frames" $'\n  count line ' $'\n  <script> line 5'
fi

# with nowhere to print the frames, the run still ends with the watchdog's status
printf '%s\n' 'const end = Date.now() + 20000;' 'while (Date.now() < end);' 'console.log("finished");' > "$D/closed.js"
got=$(GOCCIA_WATCHDOG=1 timeout 30 "$ENGINE" "$D/closed.js" 2>&-); rc=$?
if [ $rc -ne 9 ] || [ -n "$got" ]; then
  fail "a closed stderr: exit $rc, want 9; output: $got"
fi

# a run that ends while the watchdog prints waits for it: the process ends with the watchdog's status, and not before
# the watchdog has read the run's frames and templates, which the program's end frees. Standard error is a full pipe
# that is read only after the run has ended, so the watchdog is still at its first line then
printf '%s\n' 'const end = Date.now() + 2500;' 'while (Date.now() < end);' > "$D/ends.js"
got=$(GOCCIA_WATCHDOG=1 timeout 60 python3 - "$ENGINE" "$D/ends.js" <<'PY'
import os, subprocess, sys, time
reader, writer = os.pipe()
os.set_blocking(writer, False)
filled = 0
for size in (4096, 1):
    try:
        while True:
            filled += os.write(writer, b"." * size)
    except BlockingIOError:
        pass
os.set_blocking(writer, True)
run = subprocess.Popen(sys.argv[1:], stdout=subprocess.DEVNULL, stderr=writer)
os.close(writer)
time.sleep(4)
with os.fdopen(reader, "rb") as pipe:
    text = pipe.read()
print(f"exit {run.wait(30)}: {text[filled:].decode()}")
PY
)
if [[ $got != "exit 9: watchdog: "*" frames"*"<script> line "* ]]; then
  fail "a run that ends while the watchdog prints: $got (want exit 9 and the frames)"
fi

# the development sampler (GOCCIA_SAMPLE=1) reads the same frames: a run spent in one function attributes its samples
# to it (#3713). It runs for a second, not for a number of steps: on a busy machine a run of 50 ms can end before the
# sampler's thread is given a processor
printf '%s\n' 'function busy() {' '  let n = 0;' '  const end = Date.now() + 1000;' '  while (Date.now() < end)' \
  '    for (let i = 0; i < 1000000; i++) n = (n + i) | 0;' '  return n;' '}' 'console.log(busy() !== 1.5);' > "$D/sample.js"
got=$(GOCCIA_SAMPLE=1 timeout 120 "$ENGINE" "$D/sample.js" 2>&1); rc=$?
if [ $rc -ne 0 ] || ! grep -Eq '^ +[0-9]+  busy line [0-9]+$' <<<"$got" || ! grep -Eq '^samples [0-9]+, [1-9][0-9]* in a function$' <<<"$got"; then
  fail "GOCCIA_SAMPLE=1: exit $rc, no samples in busy; output: $got"
fi

# values that are not a whole number of seconds from 1 up: refused as an invalid option value is, with its status
printf '%s\n' 'console.log("ran");' > "$D/ok.js"
timeout 30 "$ENGINE" --timeout=abc "$D/ok.js" > /dev/null 2>&1; usage_rc=$?
case $usage_rc in 0|9) fail "--timeout=abc: exit $usage_rc" ;; esac
for value in abc 1.5 0 -1 2147484 ' 3' '$10' 0x10; do
  got=$(GOCCIA_WATCHDOG=$value timeout 30 "$ENGINE" "$D/ok.js" 2>&1); rc=$?
  want="Invalid value for GOCCIA_WATCHDOG: $value (a whole number of seconds from 1 to 2147483)"
  if [ $rc -ne $usage_rc ] || [ "$got" != "$want" ]; then
    fail "GOCCIA_WATCHDOG='$value': exit $rc, output: $got (want exit $usage_rc, as --timeout=abc: $want)"
  fi
done

# the largest value is taken, and a run that ends first is not stopped
got=$(GOCCIA_WATCHDOG=2147483 timeout 30 "$ENGINE" "$D/ok.js" 2>&1); rc=$?
if [ $rc -ne 0 ] || [ "$got" != ran ]; then
  fail "GOCCIA_WATCHDOG=2147483: exit $rc, output: $got (want exit 0: ran)"
fi

[ $fails -eq 0 ] || exit 1
