# A test262 correction may be part of a pull request's diff, or the output of a generator test262 imports

**Date:** 2026-12-28
**Area:** `test262`, `unicode`
**Related:** refines [ADR 0239](0239-test262-runner-runs-in-utc-and-applies-the-suite-corrections.md), [test262](../test262.md#corrections-the-pin-lacks), [#2809](https://github.com/frostney/GocciaScript/issues/2809)

## Context

`scripts/test262-patches` holds the corrections the runner applies to the pinned suite before it discovers a test
([ADR 0239](0239-test262-runner-runs-in-utc-and-applies-the-suite-corrections.md)). Each was a whole tc39/test262 pull
request's diff.

ECMA-262 asks an implementation for the latest version of the Unicode Standard, and test262's expectations encode the
version its tests were generated for. With the engine's tables at Unicode 18.0.0 (#2809), 91 files of the suite pinned
at `e4a5a93b` fail because they encode 17.0.0: 90 property-escape tests under
`built-ins/RegExp/property-escapes/generated/`, and the case mapping in
`staging/sm/String/string-upper-lower-mapping.js`. test262 has no pull request whose whole diff corrects them:

- tc39/test262#5141 updates the suite to Unicode 18, but it is open, its 247 files conflict with test262's `main`, and
  it adds `flags: [noStrict]` to the staging test, which would stop that test from running in strict mode.
- test262 imports the property-escape tests from the generator `mathiasbynens/unicode-property-escapes-tests`. The
  generator supports Unicode 18.0.0, but no test262 pull request has imported that output on its own.

## Decision

**The engine moves to a new Unicode version when it is final, and corrections carry the suite until test262 follows.**
Holding the tables back until test262 moves would tie the engine's conformance to a pull request that can stay open for
months.

**A correction may be part of a pull request's diff.** It takes only the files the pin needs corrected, and leaves out
a change to such a file that the correction does not need, such as an added flag. Each line it changes, a comment's
included, is the pull request's. The patch is named after the pull request and the part:
`tc39-test262-5141-string-upper-lower-mapping.patch`.

**A correction may be the output of a generator test262 imports,** run for the version the engine implements and named
after the generator and its commit: `unicode-property-escapes-tests-c3271d56-unicode-18.patch`. It holds only the files
whose data that version changes. The generator also writes a new year and version into the header of 376 other files,
and new text into the six `non-existent-property-value-*` files, which are the subject of tc39/test262#5239; those files
stay as the pin has them.

**A correction's text never comes from this repository.** A test the engine fails for another reason is an engine
defect, or a report to test262.

**When a correction ends is unchanged.** A run stops once the pin's commit has a correction, or once a correction
neither applies nor is already there. A correction that is one part of a larger change, or one version of a generator's
output, meets one of the two when test262 takes the change in, and the patch is then deleted in the pull request that
moves the pin.

## Consequences

- The two Unicode 18 patches are 378 KB. They change 94 files and add 6. Of the 94, 91 fail without them, and three
  tests of emoji sequences pass either way, because the pinned ones check fewer sequences.
- A pass rate of 100% then means the pinned suite with these corrections. The runner prints a line for
  each one it applied before the tests start.
- A test262 change to the lines a correction changes, or to the lines around them, stops the run of the pull request
  that moves the pin past it, and that pull request deletes or regenerates the patch. A change to other files, as in
  tc39/test262#5239, does not.
- A correction taken from an open pull request can differ from what test262 merges. The stop rule finds that at the
  next pin that has it.
