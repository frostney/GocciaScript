# Virtual timers

*`setTimeout` and `setInterval` for a script of GocciaRunner, without the waiting.*

<!-- search: setTimeout in a script, setInterval, sleep, wait, delay, simulate time -->
## Executive Summary

- `GocciaRunner --virtual-timers`, or `"virtual-timers": true` in `goccia.json`, gives a script `setTimeout`, `clearTimeout`, `setInterval` and `clearInterval`, in host and sandbox mode.
- The timers run on a virtual clock. When a script only waits, the clock jumps to the next timer: a wait of three days takes no real time, and `Date` reads three days later.
- Timers fire in the order of their due times. The same delays give the same order in every run and on every machine; delays from `Math.random()` are the same in every run only with `--deterministic`.
- Do not use the option for a script that waits for something outside it, such as a server or a file that another program writes: its waits are over at once.

## A script that waits

This refund needs a manager's approval. The script reminds the manager every day, and pays once.

```javascript
// refund.mjs
const day = 24 * 60 * 60 * 1000;
const sleep = (ms) => new Promise((resolve) => setTimeout(resolve, ms));
const start = Date.now();
const daysLater = () => Math.floor((Date.now() - start) / day);

const approval = sleep(3 * day).then(() => "Mia");
const reminder = setInterval(() => console.log(`day ${daysLater()}: waiting for approval`), day);
const manager = await approval;
clearInterval(reminder);

const paid = new Set();
const pay = async (id) => {
  await sleep(250);
  if (paid.has(id)) return "already paid";
  paid.add(id);
  return "paid";
};
console.log(`day ${daysLater()}: approved by ${manager}`);
console.log((await Promise.all([pay("r-1"), pay("r-1")])).join(", "));
```

```bash
./build/GocciaRunner refund.mjs --virtual-timers
```

```text
day 1: waiting for approval
day 2: waiting for approval
day 3: approved by Mia
paid, already paid
```

The run takes a few milliseconds. Without the option the script has no timers, and `setTimeout` is a `ReferenceError`.

[`goccia:timers`](testing-api.md#gocciatimers) can be imported as well: a script can take the clock into its own hands with `useFakeTimers()`.

## What the clocks read

`Date`, `Temporal.Now`, `performance.now()`, an event's `timeStamp` and `console.time` read the time of the host plus everything the timers waited. After `await sleep(3 * day)`, `Date.now()` is at least three days later than before, and later by the time the script's own code took. Tests on elapsed time should therefore compare with `>=`, as they would with real timers.

With [`--deterministic`](host-environment.md#deterministic-profile) as well, the clocks start at 0 and move with the timers alone, so every reading is exact and the same in every run:

```bash
echo 'await new Promise((resolve) => setTimeout(resolve, 1500)); console.log(Date.now());' > wait.mjs
./build/GocciaRunner wait.mjs --virtual-timers --deterministic   # 1500
```

`--deterministic` alone gives no timers. `Date` and `Temporal.Now` stop at 11 April 2262, the last day that they can count to; the timers go on in their order.

`--timeout` and the other [limits](errors.md) count real time and real work, not what the timers waited.

## Order

- **Due times decide.** Timers due at the same time run in the order in which they were started. The time that the script's own code takes never changes the order. A delay that the script computes from `Math.random()` or from the clock does: see [random delays](#random-delays).
- **All other work comes first.** The clock jumps when no promise callback is left to run, no `fetch` is in flight and no `Atomics.waitAsync` with a timeout waits.
- **An interval keeps the run going** until it is cleared, as in Node.
- **At most 10,000 timers.** This bounds the timers that a run starts, or that an interval repeats, after its first one fired. The next one ends the run with an error ([The timer limit](errors.md#the-timer-limit)), so an interval that is never cleared does not run for ever.

## Random delays

This network answers each request after a random delay:

```javascript
// network.mjs
const sleep = (ms) => new Promise((resolve) => setTimeout(resolve, ms));
const answers = [];
await Promise.all(["a", "b", "c", "d", "e"].map(async (name) => {
  await sleep(Math.random() * 1000);
  answers.push(name);
}));
console.log(answers.join(" "));
```

The answers come in another order each time. With `--deterministic` as well, `Math.random()` gives the same numbers in every run, so the order repeats:

```bash
./build/GocciaRunner network.mjs --virtual-timers --deterministic   # c e b a d
```

[Another seed](host-environment.md#seeds), such as `--deterministic=42`, gives other delays, so a loop over seeds tries many orders and can repeat each one.

## When not to use it

Real time does not pass while a script waits for a virtual timer. A loop such as "ask the server, wait a second, ask again" asks 10,000 times as fast as it can and then ends at the timer limit. Run such a script without the option, and let it wait in real time:

```javascript
const sleep = (ms) => Atomics.waitAsync(new Int32Array(new SharedArrayBuffer(4)), 0, 0, ms).value;
await sleep(1000); // one real second
```

- **A slow request.** `fetch(url, { signal: AbortSignal.timeout(5000) })` ends after five real seconds, with the option or without it. A `setTimeout` does not end a request: the answer comes first.
- **A server on a socket through [FFI](built-ins-ffi.md).** One that sends a ping every second needs real seconds. With the option its `setInterval` knows nothing of the time that `poll` takes: a loop that waits with `setTimeout(resolve, 0)` between two polls ends at the timer limit before the first ping. Without the option, give `poll` the time that is left until the next ping, and compare with `performance.now()`.

## Sandbox runs

A program that a sandboxed script starts with `runScript` has the timers too, and the same time: it starts at its caller's clock, and the time it waited has passed for the caller when it returns. The times of the sandbox's files follow that clock. In Pascal, `TGocciaEngine.VirtualTimers` [turns it on](embedding.md#runtime-extensions) for an engine.

The timers are no [capability](permissions.md): a script reaches nothing with them that it could not reach before. [ADR 0426](adr/0426-virtual-timers-move-the-scripts-clocks.md) records the decision.
