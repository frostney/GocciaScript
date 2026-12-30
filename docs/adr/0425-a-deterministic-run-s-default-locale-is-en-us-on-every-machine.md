# A deterministic run's default locale is en-US on every machine

**Date:** 2026-12-29
**Area:** `engine`, `intl`
**Refines:** [ADR 0093](0093-engine-owned-host-environment.md)
**Related:** [Deterministic profile](../host-environment.md#deterministic-profile), [#3920](https://github.com/frostney/GocciaScript/issues/3920)

## Context

ADR 0093's fixed profile sets the time, the time zone and the random numbers. The default locale still came from the
machine, so `(1234.5).toLocaleString()` printed `1,234.5` on one machine and `1.234,5` on another under
`--deterministic`.

## Decision

- The profile also sets the default locale, to `en-US`. ECMA-402 leaves `DefaultLocale` to the host, and `en-US` is
  one of the locales the engine lists itself, so every ICU makes it available.
- Each engine holds the locale that stands in for the machine's, as it holds its time zone. A nested sandbox run and an
  agent have that of the engine that started them.
- A locale that only the machine's setting names, and ICU does not list, is not available under the profile. Otherwise
  the same script would resolve `de-ZW` to `de` on one machine and to `de-ZW` on another.
- A locale that the script names, and every run without the profile, are as before.

## Consequences

- Output that names no locale is the same on machines with the same ICU data. The profile does not fix the ICU version.
- ICU itself falls back to the machine's locale for data it does not have. The host environment page names the results
  this reaches.
