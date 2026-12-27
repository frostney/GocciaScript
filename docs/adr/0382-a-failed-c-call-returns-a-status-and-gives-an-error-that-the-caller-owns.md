# A failed C call returns a status and gives an error that the caller owns

**Date:** 2026-12-27
**Area:** `library`, `embedding`
**Related:** [The C Interface's Definition](../contributing/library-interface.md),
[ADR 0362](0362-a-host-holds-an-engine-s-values-through-counted-handles.md),
[ADR 0380](0380-the-c-interface-is-generated-from-one-definition-and-has-its-own-number.md),
[#864](https://github.com/frostney/GocciaScript/issues/864)

## Context

A call into an engine fails in several ways: it was used wrongly, the script threw, a limit or a stop ended the script,
or the host's own function failed inside it. A host needs to tell them apart, and needs the thrown value, its name,
message, stack and place. A host's function has to be able to fail, without an exception that would pass through frames of
two languages.

## Decision

**A function returns a `goccia_status`.** 1 to 15 are mistakes in the use of the library and 16 and up are what ended the
script. The numbers are those of `TGocciaValueStatus`, with some more for what only C can do wrong or what an exception
says in Pascal. A host may meet a number that it does not know and takes it as a failure. 1000 and up are the host's own
for its callbacks, so a status added later cannot mean something else than a program's.

**The details are an object that the caller asks for.** The last parameter is `goccia_error **error`. With NULL nothing
is made. Otherwise the caller gets an error that is its own: it stays as it is whatever the engine does next, outlives
the engine, can be read on another thread, and holds the thrown value until it is freed.

**A host's function fails in the same way.** It returns a status, and gives its error through the same parameter. So it
can pass on what a call of its own failed with, unchanged. `GOCCIA_THROWN` throws the value on in the script, or, when it
is another engine's, an `Error` with its message. Any other
status ends the script past every `catch`, as an exception of a Pascal host does, and comes back from the call that ran
the script, with the host's error.

**Text is UTF-8 with a length.** U+0000 is an ordinary character in it. What a host passes may end at a NUL instead, by
saying so. Text that is not UTF-8 is refused, since a replaced byte would be found far from its cause. Text that a host
gets is always valid: an unpaired surrogate, which UTF-8 cannot say, becomes U+FFFD. The functions for UTF-16 lose
nothing in either direction. Each text a host gets is a copy that it frees.

## Alternatives

- **The last error kept in the engine** (Node-API's `napi_get_last_error_info`): the next call replaces it, and that call
  is often the one that was to report it. A mistake with no engine has nowhere to keep it.
- **The last error of the thread** has the same trap, and a language that moves its tasks between threads reads another
  one's.
- **The thrown value alone as the error** (JavaScriptCore's `exception` parameter): a limit or a wrong thread has no
  value.
- **An exception left pending in the engine** (QuickJS, Node-API): every later call has to check for it, and what a
  forgotten one spoils is somewhere else.
- **Leaving a host's function with `longjmp`** (Lua) skips the clean-up of every frame in between.
- **Invalid UTF-8 replaced by U+FFFD**: two different file names could become one, without a word.

## Consequences

- A caller that asks for errors has to free them.
- A binding makes one exception type of its own from the object, and needs no further call into the engine to print it.
