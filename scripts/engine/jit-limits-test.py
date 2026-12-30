#!/usr/bin/env python3
"""Compiled code charges instructions and keeps frame limits as the interpreter does (ADR 0276).

Runs `jit-limits-test counts DIR` with the interpreter (GOCCIA_JIT=0) and with every template compiled on its first
entry (GOCCIA_JIT_HOT=1), on built engines and on engines cloned from an engine image, and requires the same line
for every run: how it ended, its instruction count and its output. The JIT's runs must have compiled code (their
jitmap on stderr). Then `jit-limits-test stops` and `jit-limits-test between` in both modes, `jit-limits-test reuse`
and `jit-limits-test uncounted` in both modes, and `jit-limits-test threshold` under two thresholds.
"""

import os
import subprocess
import sys

binary, programs = sys.argv[1], sys.argv[2]


def run(args, extra_env):
    env = dict(os.environ)
    env.pop("GOCCIA_JIT", None)
    env.pop("GOCCIA_JIT_HOT", None)
    env.update(extra_env)
    done = subprocess.run([binary, *args], env=env, capture_output=True, text=True, timeout=900)
    if done.returncode != 0:
        sys.stdout.write(done.stdout)
        sys.stderr.write(done.stderr[-4000:])
        sys.exit(f"{' '.join(args)} failed with {extra_env}: exit {done.returncode}")
    return done


interpreted = run(["counts", programs], {"GOCCIA_JIT": "0"}).stdout.splitlines()
compiled_run = run(["counts", programs], {"GOCCIA_JIT": "1", "GOCCIA_JIT_HOT": "1", "GOCCIA_JITMAP": "1"})
compiled = compiled_run.stdout.splitlines()
if not any(line.startswith("jitmap ") and " base " in line for line in compiled_run.stderr.splitlines()):
    sys.exit("the JIT's run compiled nothing")
if len(interpreted) != len(compiled):
    sys.exit(f"{len(interpreted)} runs interpreted, {len(compiled)} compiled")
differ = [(a, b) for a, b in zip(interpreted, compiled) if a != b]
for a, b in differ[:20]:
    print(f"interpreter: {a}\njit:         {b}")
if differ:
    sys.exit(f"{len(differ)} of {len(compiled)} runs differ")
print(f"{len(compiled)} runs agree")

# the same runs on engines cloned from an engine image (ADR 0274), compiled: the interpreter's lines again
cloned_run = run(["counts", programs, "clone"], {"GOCCIA_JIT": "1", "GOCCIA_JIT_HOT": "1", "GOCCIA_JITMAP": "1"})
cloned = cloned_run.stdout.splitlines()
clone_counts = [line for line in cloned_run.stderr.splitlines() if line.startswith("cloned ")]
if not clone_counts or clone_counts[-1] == "cloned 0":
    sys.exit("no engine was a clone of the template")
if not any(line.startswith("jitmap ") and " base " in line for line in cloned_run.stderr.splitlines()):
    sys.exit("the cloned engines compiled nothing")
differ = [(a, b) for a, b in zip(interpreted, cloned) if a != b]
for a, b in differ[:20]:
    print(f"interpreter: {a}\nclone, jit:  {b}")
if differ or len(cloned) != len(interpreted):
    sys.exit(f"{len(differ)} of {len(cloned)} cloned runs differ ({len(interpreted)} interpreted)")
print(f"{len(cloned)} runs agree on cloned engines ({clone_counts[-1]})")

def base_lines(done, name=""):
    """how many templates called name (any without one) a run with GOCCIA_JITMAP compiled"""
    return sum(1 for line in done.stderr.splitlines() if line.startswith("jitmap ") and f" base {name}" in line)


sys.stdout.write(run(["stops"], {"GOCCIA_JIT": "0"}).stdout)
stops = run(["stops"], {"GOCCIA_JIT": "1", "GOCCIA_JIT_HOT": "1", "GOCCIA_JITMAP": "1"})
if base_lines(stops) < 6:
    sys.exit(f"the six engines of the stops compiled {base_lines(stops)} loops")
sys.stdout.write(stops.stdout)

# a compiled engine's define and private-member caches outlive another thread's engine that compiled and ended meanwhile
sys.stdout.write(run(["between"], {"GOCCIA_JIT": "0"}).stdout)
between = run(["between"], {"GOCCIA_JIT": "1", "GOCCIA_JIT_HOT": "1", "GOCCIA_JITMAP": "1"})
if base_lines(between, "mk ") < 2:
    sys.exit("not both engines of the between compiled mk")
sys.stdout.write(between.stdout)

# a counted run on an engine whose earlier, uncounted run compiled its code: the interpreter's count, and no
# optimized region tried (the uncounted run is too short to try one, so any attempt the log shows was counted)
reuse_plain = run(["reuse"], {"GOCCIA_JIT": "0"}).stdout
reuse_jit = run(["reuse"], {"GOCCIA_JIT": "1", "GOCCIA_JIT_HOT": "1", "GOCCIA_OPTLOG": "1"})
if reuse_plain != reuse_jit.stdout:
    sys.exit(f"the counted run after an uncounted one differs:\ninterpreter: {reuse_plain}jit:         {reuse_jit.stdout}")
tried = [line for line in reuse_jit.stderr.splitlines() if line.startswith("opt ")]
if tried:
    sys.exit(f"the counted run tried an optimized region: {tried[0]}")
sys.stdout.write(reuse_jit.stdout)

# an uncounted run on an engine whose earlier, counted run compiled its code
uncounted_plain = run(["uncounted"], {"GOCCIA_JIT": "0"}).stdout
uncounted_jit = run(["uncounted"], {"GOCCIA_JIT": "1", "GOCCIA_JIT_HOT": "1", "GOCCIA_JITMAP": "1"})
if uncounted_plain != uncounted_jit.stdout:
    sys.exit(f"the uncounted run after a counted one differs:\ninterpreter: {uncounted_plain}jit:         {uncounted_jit.stdout}")
if not any(" base " in line and " work" in line for line in uncounted_jit.stderr.splitlines()):
    sys.exit("the counted run did not compile its functions")
sys.stdout.write(uncounted_jit.stdout)

# a host's compile threshold: 60 entries compile under 50 and not under 100, with the same count and output
low = run(["threshold", "50"], {"GOCCIA_JIT": "1", "GOCCIA_JITMAP": "1"})
high = run(["threshold", "100"], {"GOCCIA_JIT": "1", "GOCCIA_JITMAP": "1"})
plain = run(["threshold", "50"], {"GOCCIA_JIT": "0"})
if base_lines(low) == 0:
    sys.exit("a threshold of 50 compiled nothing")
if base_lines(high) >= base_lines(low):
    sys.exit(f"a threshold of 100 compiled {base_lines(high)} templates, 50 compiled {base_lines(low)}")
results = {line.split(" ", 2)[2] for line in (low.stdout.strip(), high.stdout.strip(), plain.stdout.strip())}
if len(results) != 1:
    sys.exit(f"the threshold changed the run: {results}")
sys.stdout.write(low.stdout)
