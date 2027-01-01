# An error for what is off by default names its switch

**Date:** 2026-12-31
**Area:** `parser`, `embedding`, `cli`, `library`
**Refines:** [ADR 0086](0086-parser-errors-for-unsupported-default-syntax.md), whose errors named their flag in the
message or the suggestion at most. That these forms are errors, and that `--warning-unsupported-features` recovers from
them, stands.
**Related:** [Errors](../errors.md#suggestions), [ADR 0382](0382-a-failed-c-call-returns-a-status-and-gives-an-error-that-the-caller-owns.md),
[#1270](https://github.com/frostney/GocciaScript/issues/1270), [#1566](https://github.com/frostney/GocciaScript/issues/1566)

## Context

A host that runs other people's scripts wants to offer its user the switch that a refused script needs. It had to match
the English message for that. Some messages named no flag, `for (var …)` was reported as `Expected expression`, and a
missing `;` at a line end and an undefined `arguments` said nothing of the default profile.

## Decision

**The id is the switch's name in `goccia.json`**, such as `compat-var`. A host already has that name:
`goccia_config_set_language` takes it, a config file spells it that way, and the command-line flag is `--` before it.
So the host needs no list of its own to get from the error to the switch.

**It stands where an error's other fields do**: `ErrorFeature` in `TGocciaRunResult`, `goccia_error_feature` in the C
library, and `error.feature` in the CLI's JSON. Script cannot see it: a caught `ReferenceError` for `arguments` has the
message and the properties of any other name that is not defined.

**Only a switch that helps is named.** An error has an id when turning that switch on gets the source past it. `with` in
a module has none, and `arguments` has one only in a function that is not an arrow function, since the switch changes
nothing elsewhere. A source that needs two switches is refused for one, and for the other once the first is on.

**A refused source is read again to find out.** `compat-asi` and `compat-non-strict-mode` change how other source is
read, so where they are off the parser meets no form to name: it reports what it found in place of a `;`, or what strict
code refuses. `TGocciaSourcePipeline.Parse` then reads the source again with the switch on.

- `compat-asi` is tried when the error's token follows a line break. It is named when that reading gets further, or
  stops at a form that another switch turns on.
- `compat-non-strict-mode` is tried in a script. It is named when it changes the error and the source has no error left
  with every switch but `compat-annex-b` on. A source can turn out to be a module at its last line, where the switch
  would not help, so a reading that stops earlier proves nothing.

The later readings cost up to about as much as reading an accepted source twice: a refused script of 5.4 MiB took 0.5 s
when its error was on line 2, and takes 2.4 s to 4.3 s. They count towards the run's time limit, so a limit that passes
meanwhile is reported as the timeout, as for any source that fails to compile after its limit. One that fails in another
way, such as for want of memory, leaves the error as it was.

A source that is accepted is read once, as before, and none is accepted that was not. The compiler refuses `yield` and
an escaped `let` as names in strict code after the parse, so their errors have no id.

**The Annex B forms have no id.** An HTML-like comment is read as operators that miss their operand, and
`escape` is a name that is not defined. The two issues ask for neither.

**`arguments` stays an error of the running program.** A host can define a global of that name, so the parser cannot
refuse it. The compiler marks the read instead, and the engine adds the suggestion and the id when the read finds
nothing.

**One table** (`Goccia.Error.OffByDefault`) holds each form's switch, message and suggestion.

## Alternatives

- **An id for each form**, as #1566 lists (`asi`, `traditional-for`): a second set of names for the same switches,
  and every host would keep the map between them. Its `function` and `async-function`, or `while` and `do-while`, turn on
  with one switch each.
- **Working out in the parser whether a `;` was missing**, from the tokens that can start a statement: a second set of
  rules for ASI beside the ones that insert it. A review of that version found sources where the two differed, each an
  error that named a switch which did not help, or left out one that did.
- **A code for every error**: no host needs one yet, and each would be a promise to keep.
- **The id in the message**, for a host to cut out: a message is for people and changes.

## Consequences

- The name of a switch is now a part of what the engine reports, as it was of what a host sets.
- An error costs up to a few more readings of its source, each no longer than one with the switch on.
- A new form that is off by default needs a row in the table. `library-test.c` turns on each switch that an error names
  until the program runs.
