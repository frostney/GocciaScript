# Test Context

*The object a test and its hooks are given: what it holds, how a hook hands a fixture to a test, and how a running test skips itself.*

## Executive Summary

- **Every test gets a context** --- `test(name, fn)` calls `fn(context)`, and the test's `beforeEach`, `afterEach`, `onTestFinished` and `onTestFailed` callbacks get the same object first
- **A hook can put a fixture on it** --- What a `beforeEach` hook adds is there for the test and its later hooks, and gone with the test
- **`context.skip()` skips a running test** --- From the test, a hook or a callback; the teardown still runs
- **Vitest 4.1.10 decides the behaviour** --- `signal`, `annotate` and `test.extend` fixtures are not there; [Differences from Vitest](#differences-from-vitest) lists the rest

## What gets the context

| Callback | Arguments |
|----------|-----------|
| `test(name, fn)` | `(context)` |
| `test.for(cases)(name, fn)` | `(case, context)` |
| `test.each(rows)(name, fn)` | The row, without a context, as in Vitest |
| `beforeEach(fn)`, `afterEach(fn)` | `(context)` |
| `beforeAll(fn)`, `afterAll(fn)` | `({}, suite)`: Vitest's first argument holds `test.extend` fixtures, so here it is empty |
| `onTestFinished(fn)`, `onTestFailed(fn)` | `(context)` |
| A cleanup that `beforeAll` or `beforeEach` returned | None |

```javascript
beforeEach(async (context) => {
  context.server = await startServer();
  context.onTestFinished(() => context.server.stop());
});

test("answers", async ({ server, expect }) => {
  expect(await server.ping()).toBe("pong");
});
```

The context is a function, as Vitest's is, so a test written for a `done` callback fails with `done() callback is deprecated, use promise instead`.

## What it holds

| Member | Meaning |
|--------|---------|
| `expect` | The global `expect` |
| `onTestFinished(fn)` | Calls `fn` when this test has finished, after its `afterEach` hooks and cleanups |
| `onTestFailed(fn)` | Calls `fn` after those callbacks when this test has failed |
| `skip(note)`, `skip(condition, note)` | Skips this test; nothing when `condition` is `false` |
| `task` | The test: `type` (`"test"`), `name`, `fullTestName` (the suites' names and its own, joined by ` > `), `suite`, `mode`, `meta` (an empty object to write on) and `result` |

`task.result.state` is `"run"` while the test runs, and `"pass"`, `"fail"` or `"skip"` in the hooks after it. `task.result.errors` lists what failed the test so far, and is `undefined` until something has. `task.suite` and the `suite` of a `beforeAll` or `afterAll` hook have `type` (`"suite"`), `name`, `fullTestName`, `suite` (the one around it), `mode` and `meta`. A test outside every `describe` has no `task.suite`; the file's own `beforeAll` and `afterAll` hooks get a suite with an empty name.

## Callbacks of one test

`onTestFinished` and `onTestFailed` are also globals and exports of `goccia:test`. They belong to the test that runs, so anywhere else, in a `describe` callback, a `beforeAll` or `afterAll` hook or the file's own code, they throw `Hook onTestFinished() can only be called inside a test`. The context's own two always register for its test.

Callbacks of each kind run last to first, and every one runs whatever another threw. While they run, `context.onTestFinished` and `context.onTestFailed` throw `Cannot call "onTestFinished" inside a test hook.`; one that the global `onTestFinished` registers then is never called.

## Skipping a running test

`context.skip()` throws, which ends the test there. The test is reported as skipped, not as passed or failed:

```javascript
test("needs a display", ({ skip }) => {
  skip(!hasDisplay(), "no display");
  openWindow();
});
```

- `skip(note)` always skips. `skip(condition, note)` does not when `condition` is `false`; any other condition skips.
- Its `afterEach` hooks, cleanups and `onTestFinished` callbacks run. When a `beforeEach` hook skips, the later ones and the body do not run.
- A test that is skipped is not a failed one, whatever failed before or after `skip` was called, and also when the test caught what `skip` threw. A failure that came first is still printed.
- Its external snapshots are kept.
- A soft assertion of the skipped test that fails after the test has ended makes it a failed test.
- An exception from a timer or a queued job, or a rejection with no handler, that the skipped test left behind fails the file, as it does in Vitest. The error `skip` itself throws never does, whoever is left with it.
- A hook that skips has not failed, so the timers it started run.

## Differences from Vitest

- `signal`, `annotate` and `test.extend` fixtures are not there.
- `expect` is the global one, so its calls count for `expect.assertions` with the global's. Vitest's context has an `expect` of its own.
- `task` and `suite` hold only the members above. `task.result.errors` holds the thrown errors themselves, each one of a thrown array or `AggregateError`, where Vitest's are copies.
- `onTestFinished` and `onTestFailed` take no timeout.
- A `skip` that a timer calls after the test's body ended still skips the test, because the timers a test started run before it ends. In Vitest it comes too late unless the test waits for it. In both, a `skip` after the test ended changes nothing.
- A `beforeAll` or `afterAll` hook with a plain first parameter, `(fixtures, suite) => …`, is taken. Vitest refuses it: there the first parameter must be destructured, as in `({}, suite) => …`.
- A test that fails only by a rejection, a timer or a queued job it left has its `onTestFailed` callbacks called too. Vitest reports those errors for the whole run.

## Related documents

- [Lifecycle Hooks](testing-api.md#lifecycle-hooks) --- the order of hooks and cleanups, and what runs after one that throws
- [Differential Testing](differential-testing.md) --- how this is compared with Vitest
