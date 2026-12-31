# A deterministic run takes a seed, from the option that turns the profile on

**Date:** 2026-12-29
**Area:** `engine`, `cli`
**Issue:** [#3930](https://github.com/frostney/GocciaScript/issues/3930)
**Related:** [0093](0093-engine-owned-host-environment.md),
[0426](0426-virtual-timers-move-the-scripts-clocks.md)

## Context

The deterministic profile ([ADR 0093](0093-engine-owned-host-environment.md)) seeded `Math.random` with 0 and nothing
else, so it repeated one run. Testing a program under many variations needs many repeatable runs, and a way to name the
one that failed.

`--seed` could not be the option: an earlier release removed an option of that name, and its error points at `--copy`.

## Decision

`--deterministic` takes an optional value, `--deterministic=<seed>`, and the config key `"deterministic"` takes
`true`, `false` or a seed. A seed turns the profile on, so there is no seed without a profile to refuse or ignore. Embedders set
`TGocciaEngine.DeterministicSeed` beside `Deterministic`, and `goccia_config_set_deterministic_seed` in the C interface.

- **A run without a seed has seed 0**, which gives the numbers the profile always gave.
- **A seed is a whole number from 0 to 9007199254740991.** That is the largest range that a JavaScript number, JSON and
  TOML all hold exactly, so a script that loops over seeds can print one and a config file can repeat it. Anything
  else is refused, not wrapped into the range. A config's number is read as a double first, as JavaScript reads it.
- **The seed is SplitMix64's starting state, unchanged.** Other tools can compute the same stream. SplitMix64 mixes its
  state into each output, so neighbouring seeds give unrelated numbers.
- **Child streams follow the seed.** ShadowRealms and nested sandbox runs fork from the seeded stream as they forked from
  the fixed one, so one number repeats the whole run.
- **A seed does not move the clocks.** They stay at 0 or, with `--virtual-timers`
  ([ADR 0426](0426-virtual-timers-move-the-scripts-clocks.md)), go on by what the timers wait. A seed that also moved
  time would change what a program prints even where it draws no random number.
- **The command line wins as a whole.** A plain `--deterministic` is seed 0, even over a config file with a seed.
- **A seed is no template setting.** An engine template's image holds no random state, so one template serves every seed.

## Consequences

- A program that loops over seeds needs only the number of a failing run to repeat it.
- The generator and the way child streams fork are now part of what a seed means: changing either makes recorded seeds
  give other runs.
