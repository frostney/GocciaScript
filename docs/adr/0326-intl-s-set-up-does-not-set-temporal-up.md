# Intl's set-up does not set Temporal up

**Date:** 2026-12-24
**Area:** `engine`
**Related:** refines [ADR 0266](0266-temporal-and-intl-are-set-up-on-their-first-use.md) (Builds depend on each other
through groups), [#3424](https://github.com/frostney/GocciaScript/issues/3424)

## Context

ADR 0266 sets Temporal and Intl up on their first use, and Intl's build forced Temporal's: it defines `toLocaleString`
on Temporal's prototypes, and `Intl.DateTimeFormat` and `Intl.DurationFormat` format Temporal values. So a script that
only calls `localeCompare` or a number's `toLocaleString` set up both. On Linux x86_64 that was 8.5 million
instructions, 5.7 million of them Temporal's, in every engine an embedder makes for such a script.

## Decision

- **Intl's build does not force Temporal's.** `temporalInternals()` in `intl.js` forces it where Intl's built-ins need
  it: for an object given to a date format (it can be a Temporal value), for the month numbers of the chinese and dangi
  calendars, and for a duration.
- **It forces on every call.** No charged code branches on whether Temporal is set up, so a call counts the same
  instructions with deferred set-up and without, as ADR 0269 requires of groups that reach each other.
- **The Temporal prototypes' `toLocaleString` is a group of its own.** Temporal's build declares those properties
  (`whenBuilt`), as before, now for a group whose build forces Intl's and then defines them. So setting Temporal up
  does not set Intl up either.

## Consequences

- A script that compares strings or formats numbers by locale sets up Intl alone, a third of the instructions.
- A `Date` given to `Intl.DateTimeFormat.prototype.format` still sets Temporal up, because it is an object. The
  `Date.prototype` locale methods pass a number and do not.
- `lazy-setup-intl-first.js` measures what the first use of Temporal allocates after Intl's, and a `test-cli-apps.ts`
  section requires a build's worth: it fails when Intl's set-up runs Temporal's again, on a machine of any load.
