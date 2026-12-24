# Every target computes Math with the engine's own ports

**Date:** 2026-12-24
**Area:** `engine`
**Supersedes in part:** [ADR 0235](0235-applications-build-for-webassembly-with-freepascal.md)'s `GOCCIA_NO_LIBM`
switch and "Without a C math library, the engine uses fdlibm": every target does now. Its other decisions stand.
**Refines:** [ADR 0248](0248-linux-release-binaries-start-on-the-website-build-image-glibc.md), which rejected
`FdlibmHypot` on Linux only: it now computes `hypot` on every target.
**Related:** [#3405](https://github.com/frostney/GocciaScript/issues/3405),
[ADR 0100](0100-native-binary64-execution.md)

## Context

ADR 0100 decided that the engine does not import a platform `libm`. The engine that replaced the interpreter did:
`Math`'s functions and `%` were the C library's wherever there was one, and so was `**` but on macOS and for the
exponent -1. The Pascal ports computed the rest, and all of them in the WebAssembly builds (ADR 0235). So
`Math.cbrt(27)` was `3.0000000000000004` on Linux and `3` in the browser, and a result, a hash or a seeded simulation
made on one platform did not match another. The bindings also tied a Linux binary to the glibc versions of those
functions (ADR 0248).

## Decision

- **The ports are the only implementation.** `FdLibm` computes `Math`'s 21 functions, `Goccia.NumberExponentiation`
  `**` and `Math.pow`, and `Goccia.NumberRemainder` `%`, on every target. `Goccia.CMath` and the `GOCCIA_NO_LIBM`
  switch are gone, and the engine imports no math function from a C library. This restores ADR 0100's rule.
- **fdlibm is the library** because V8's functions derive from it. Of 23 operations compared with Node 24 over
  4,000 arguments each, 18 gave the same bits every time; with glibc, two did. `cosh` and `sinh` are two of the 18 and
  still differ between 709.78 and their overflow at 710.48, where the port rounds once and V8 three times. `cbrt`,
  `log10`, `tanh`, `hypot` and `**` differ in the last bit for some arguments.
- **`FdlibmAtan2` takes FreeBSD's correction** for an `x` that is negative and more than 2^60 times smaller than `y`:
  fdlibm 5.3 is one ulp off there.
- **`%` divides a word at a time.** The port of musl's `fmod` went one bit of the quotient at a time. The remainder is
  exact, so only its speed changes: a script's `%` takes 2 to 8% longer than with glibc's, and a third longer when
  the operands are hundreds of powers of two apart.

Rejected:

- **Correctly rounded functions** (CORE-MATH, LLVM's libc). They also agree everywhere and are more accurate, but none
  is in Pascal, and their results are not those of the engines in use today.
- **Keeping the C library's functions and building the ports only on request.** An embedder that needs equal results
  would have them, and the installed program and the playground would still disagree.

## Consequences

- A script computes the same numbers on Linux, macOS, Windows and WebAssembly. Each function's test in
  `tests/built-ins/Math/` pins results whose last bit differs between libraries, and a checksum of 1,000 more; the
  tests of `**` and `%` pin values too.
- Results on the native targets change in the last bits once: for 0 to 6% of the arguments of most functions, 13% for
  `atan2` and 50% for `cbrt`, where the port rounds correctly far more often.
- A call takes longer than glibc's: about 5% for `sin`, 30% for `log`, 70% for `exp` and `x ** 3`, with the call itself
  counted. `x ** 2` is faster.
