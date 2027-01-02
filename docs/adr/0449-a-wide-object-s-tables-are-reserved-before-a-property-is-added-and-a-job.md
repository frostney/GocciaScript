# A wide object's tables are reserved before a property is added, and a job looks at the limits before a built-in runs

**Date:** 2027-01-01
**Area:** `runtime`, `memory`
**Issues:** [#3747](https://github.com/frostney/GocciaScript/issues/3747), [#3748](https://github.com/frostney/GocciaScript/issues/3748)
**Related:** refines [ADR 0403](0403-a-list-whose-owner-cannot-fail-grows-in-segments.md) and [ADR 0202](0202-the-memory-limit-counts-keys-and-shapes-and-refuses-sized-allocations-first.md)

## Context

[ADR 0403](0403-a-list-whose-owner-cannot-fail-grows-in-segments.md) left two ways past the memory limit open.

**An object's properties.** The overflow slots, and a wide shape's names, flags and hash, are arrays that double when
they are full. Adding a property could not fail, so the array was made whether it fitted or not, and one object with
many names passed the limit by up to 14 %. Most places that add a property ignore whether it worked: they are the
engine's own set-up, which makes objects of a few dozen properties.

**Jobs that run no script.** A refusal is thrown at the next back edge or call of bytecode. A promise job whose handler
is a built-in has neither, and neither has the job that settles a promise with another promise. A queue of them ran to
its end with the refusal pending: 112,000 promises each resolved with another one took the heap to three times a 16 MiB
limit.

## Decision

**What a property makes grow is reserved before it is added**, as ADR 0202 does for an array, **and only for an object
of 64 properties or more.** There an object already has a shape of its own, which grows in place. Below it, what grows is
a small cell, which the nursery's bound already refuses in time, and the test is one comparison. A wide shape's larger
hash is made with the property that outgrew the old one, no longer at the next look-up, so that nothing else takes the
room in between.

The check has a name of its own, `ReserveProperty`, and `DefineOwnChecked` is `DefineOwn` with it. `DefineOwn` stays as
it was for the engine's set-up. The callers whose number of properties a script decides use the checked one: assignment,
`Object.defineProperty`, computed keys, class fields, global bindings, spread, `JSON.parse`, `structuredClone` and the
other natives that build an object from what the script gave them, `Symbol.for` and the values of an FFI array type
among them. An object is as it was when a property is refused: an
array's `length`, too, changes only afterwards.

**An `arguments` object that becomes an ordinary one reserves the names of its indexes as well.** The name of an index
stays for as long as the engine does, so a refusal after the names are made would leave the script with less memory than
it had, and the next refusals would end the run.

**A new shape record for a wide object takes the old one's arrays.** `Object.setPrototypeOf`, `Object.freeze`, another
attribute of a property and `Object.preventExtensions` copied all names and flags, unreserved, so that inline caches
would miss. A dictionary shape belongs to one object, so the new record can take its arrays, as `delete` already did,
and there is nothing left to refuse. A function's `prototype`, made at its first use and put before the other
properties, is made before the function gets many of them, because a read of it has no room reserved.

**The table of all names waits until it fits.** Every new name and symbol needs a place in it, and the engine makes names
in places that cannot fail. So the table, which doubled when it was half full, doubles then only if the larger one fits
under the limit beside the old one, and otherwise once it is seven eighths full. By then the names made since have taken
more than what was missing, so a script meets its refusal first. The list of symbols and private names, which is only
read to free them, grows by blocks and is never copied.

**A job looks for a refusal, a spent time limit or a stop itself, right before it calls a handler that is not a script's
function.** The error rejects the promise that the handler's result would have settled, so the script sees it where it
looks for the handler's own errors. A script's function is called without the look, and costs what it did.

**Considered: one look between every two jobs.** It is simpler, but the error would belong to no promise, and a script
could not catch it. It would also be paid by every `await`.

**Considered: overflow slots and shapes in segments**, as ADR 0403 has for lists. Every read of a property past the
first few would then go through the segments, and a script can be told of the failure here.

## Consequences

- A script that fills one object with names gets a `RangeError` at the property that does not fit, and can go on once it
  lets go of the object.
- A property name made for a refused property stays, as every name does.
- Counted in instructions on x86_64 Linux, spreading an object of five properties costs 2 % more and filling an object
  with 500 names 4 %; `await`, `then` and an assignment to a small object cost the same.
- `Object.freeze` of an object with 20,000 properties takes 4 ms instead of 6.4 s: it copied the shape once for each.
- Near the limit a look-up of a name can pass over more places of the table than before.
- A native added later that builds an object from a script's data has to use `DefineOwnChecked`. Nothing enforces it.
