# Host Environment

*Inject script-visible time, time-zone, and random providers without changing infrastructure clocks.*

## Executive Summary

- A host environment supplies the JavaScript-visible wall time, monotonic time, default time zone, and randomness.
- `GocciaRunner --host-environment=<module>` takes the providers as callable named JavaScript exports; Pascal embedders set the same module path, or the deterministic profile, on `TGocciaEngine`.
- `--deterministic` runs a program with fixed time and the same random numbers on every machine; `--deterministic=<seed>` picks which numbers, so a failing run repeats from its [seed](#seeds).
- Child engines share the clock and receive derived random stream identifiers, so realms remain reproducible without replaying the parent stream.
- A **clock override** layers a mocked epoch and/or monotonic time over the configured providers, which is how fake timers reach `Date`, `Temporal.Now`, and `performance` at once.
- Timeouts, profiling, benchmarks, and other infrastructure continue to use the real clocks in `Goccia.TimingUtils`.

## JavaScript Provider Modules

Pass a module with four callable named exports:

```javascript
export const epochNanoseconds = () => 1700000000000000000n;
export const monotonicNanoseconds = () => 0n;
export const timeZoneIdentifier = () => "UTC";
export const random = (streamId) => streamId === 0n ? 0.25 : 0.75;
```

Then run a script with the provider:

```bash
./build/GocciaRunner app.js \
  --host-environment=./examples/custom-host-environment.js
```

The epoch and monotonic callbacks must return either an `Int64`-range `BigInt` or a safe integer `Number`. The time-zone callback must return a supported identifier. The random callback must return a finite `Number` in the interval `[0, 1)`.

`streamId` is an opaque `BigInt`. The initial engine receives `0n`; child engines receive derived identifiers. Providers that maintain random state should key it by this value, as shown in [the complete example](../examples/custom-host-environment.js).

The provider module is evaluated after file loading is available but before the loader runtime profile extensions attach. It can await [a request](virtual-modules.md#requests-at-the-top-level) at its top level. Its exported callbacks remain rooted for the engine lifetime. A provider callback must not recursively read the source it supplies—for example, `random` must not call `Math.random()`, and a clock callback must not call `Date.now()`. What a clock callback throws is thrown by what read the clock: `Date.now()`, `performance.now()`, `console.time()`, `timeLog()` and `timeEnd()`, and whatever creates an event. So `controller.abort()` throws it without calling the signal's listeners, and an uncaught error is reported as the clock's instead.

`--host-environment` and `--deterministic` are mutually exclusive. The equivalent configuration-file key is `"host-environment"`; a module a config names resolves from that config file and loads as a guest module under the script's capabilities rather than as a host module (see [Permissions](permissions.md#config-files)).

## Pascal Embedders

Set the providers on the engine before its first run or `PrepareHost`:

```pascal
Engine := TGocciaEngine.Create;
Engine.HostEnvironment := 'provider.js';   { evaluated before the entry, as --host-environment }
Result := Engine.Run('app.js', Source);
```

`HostEnvironment` names the provider module above; its time zone is read once, before the first run's entry. The module runs under the run's limits, with a deadline and an instruction budget of its own, the memory limit and the frame bound; a limit it spends ends the run before the entry and is reported at the module's file ([Virtual Modules § Limits](virtual-modules.md#limits)). `Deterministic := True` selects the [deterministic profile](#deterministic-profile) instead; the two are exclusive, and a run with both fails with a `TypeError`. `RandomRoot` gives a deterministic engine realm 0's `Math.random` stream, an `IGocciaHostRandom` such as another engine's `ForkRandom`, which is how a sandbox's nested run keeps a stream of its own. The engine takes no clock object: wall and monotonic time come from the system clocks, the provider module, or the profile.

## Deterministic Profile

The deterministic profile, which `--deterministic`, `"deterministic": true` and `TGocciaEngine.Deterministic` select, each with [a seed](#seeds) or without, supplies epoch and monotonic time `0`, `UTC`, the default locale `en-US`, and portable seeded SplitMix64 randomness. A number, a date or a comparison that names no locale therefore comes out in American English whatever the machine's locale is, for `Intl` and for every `toLocale…` method; a locale the script names is used as in any other run, except that one ICU does not list is not available for being the machine's own ([ADR 0425](adr/0425-a-deterministic-run-s-default-locale-is-en-us-on-every-machine.md)). The text itself comes from the system's ICU library, whose data can differ between versions, and it falls back to the machine's locale for data it does not have. That reaches whatever `Intl` produces for `ar-Latn`, and the collations of a locale that has none of its own: `Intl.Locale.prototype.getCollations()` and the `collation` an `Intl.Collator` accepts. What a program prints is also encoded for the machine's locale, so under the `C` locale a character outside ASCII comes out as `?`. `TGocciaHostEnvironment.DeterministicClock` returns the profile's clock, for host state that has to keep time with it.

The sandbox virtual filesystem is such state. In `GocciaRunner`'s sandbox mode, `--deterministic` also stamps the filesystem with the profile's clock: every access, modification, change and birth time is the epoch, for the copied inputs, the files the run writes, and the files of isolated nested runs. `fs.statSync(path).mtimeMs` reads `0` as `Date.now()` does, and two runs print the same times and write the same diff. A JSON diff still lists every content change, but its `metadataChanges` is empty, because no timestamp moves. Nothing is ever newer than the module the loader cached, so a module rewritten during the run is not reloaded by a later import, and a failed import is not retried after its file is rewritten. An embedder keeps its own sandbox in step by passing a clock to the context ([Running Programs over Files in Memory](sandbox-host.md#a-run)). [ADR 0151](adr/0151-deterministic-sandbox-runs-stamp-files-with-the-deterministic-clock.md) records the decision.

### Seeds

<!-- search: simulation testing, fuzz, reproduce a failing run, Math.random seed -->
A seed picks the profile's random numbers. The same seed gives the same numbers on every machine and in the WebAssembly build; another seed gives others. The clocks do not depend on the seed: they stay at 0 or, with [`--virtual-timers`](virtual-timers.md), go on by what the timers wait, which differs between seeds only where a script draws its waits from `Math.random()`.

| Where | A seed | Without one |
| --- | --- | --- |
| Command line | `--deterministic=42` | `--deterministic` |
| Config file | `"deterministic": 42` | `"deterministic": true` |
| Pascal | `Engine.Deterministic := True; Engine.DeterministicSeed := 42;` | `Engine.Deterministic := True;` |
| [Shared library](../source/library/goccia.h) | `goccia_config_set_deterministic_seed(config, 42, NULL)` after `goccia_config_set_deterministic(config, 1, NULL)` | `goccia_config_set_deterministic(config, 1, NULL)` |

A seed is a whole number from 0 to 9007199254740991 (`Number.MAX_SAFE_INTEGER`), and a run without one has seed 0. Anything else is refused before the program starts. A config's number is read as a double first, as JavaScript reads it. The command line wins over a config file, so a plain `--deterministic` runs seed 0 whatever seed the config has.

To test a program under many variations, run it once for each seed. The number of a failing run is all it takes to repeat it:

```bash
for seed in $(seq 1 1000); do
  ./build/GocciaRunner app.js --deterministic=$seed > /dev/null || echo "fails with --deterministic=$seed"
done
```

ShadowRealms and nested sandbox runs draw from streams of their own that follow the seed, so one seed repeats the whole run. What the program reads from outside, such as files and the network, has to stay the same too.

The seed is the starting state of [SplitMix64](https://prng.di.unimi.it/splitmix64.c), and `Math.random()` returns the top 53 bits of each output divided by 2^53, so another tool can compute the same numbers. [ADR 0427](adr/0427-a-deterministic-run-takes-a-seed.md) records the decision.

## Clocks Under Virtual Timers

With `GocciaRunner --virtual-timers`, or `TGocciaEngine.VirtualTimers`, what a script's timers wait is added to the clock it reads, whichever that is: the system's, a provider module's or the deterministic profile's. The sandbox filesystem's times follow: with `--deterministic` as well, a file written after a wait of a second reads `mtimeMs` 1000. See [Virtual timers](virtual-timers.md#what-the-clocks-read).

## Mocked Clocks

The test runner's fake timers (`prelude/timers.js`) layer a mocked clock over the configured providers rather than replacing them: a mocked epoch time, a mocked monotonic time, or both. This is the layer the [virtual timer queue](adr/0113-deterministic-virtual-timer-queue.md) installs, so `Date`, `Temporal.Now`, and `performance` all report the same simulated instant. An event's `timeStamp` and `console.time` read the clock as `performance.now()` does.

The two halves are independent. Freezing the date alone — `vi.setSystemTime()` outside `vi.useFakeTimers()` — leaves the engine's own monotonic time, so `performance.now()` keeps measuring what it measured before: elapsed wall time on the system's clock. Under fake timers both are mocked, and `performance.now()` reports elapsed **virtual** time from the moment the clock was installed, which a `setSystemTime` jump does not move.

The clock under the mock is the engine's own: the provider module's, the deterministic profile's fixed one, or the system's. `vi.useRealTimers()` gives it back, fake timers installed without a start time begin at it, and `vi.getRealSystemTime()` reads it. A mock ends with its engine.

## Default Compatibility

Without an explicit provider, the system host environment preserves each API's established default behavior. Temporal and Date observe the system time zone; `Intl.DateTimeFormat` retains GocciaScript's historical `UTC` default. An explicitly configured host time zone overrides both surfaces. The default locale is the machine's; only the [deterministic profile](#deterministic-profile) fixes it.
