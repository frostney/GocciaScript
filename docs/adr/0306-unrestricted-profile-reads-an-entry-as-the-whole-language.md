# An unrestricted profile reads an entry as the whole language

**Date:** 2026-12-23
**Area:** `engine`, `embedding`, `source pipeline`, `language`
**Related:** [#3163](https://github.com/frostney/GocciaScript/issues/3163),
[ADR 0222](0222-html-like-comments-are-read-in-script-code-only-under-compat-annex-b.md),
[ADR 0302](0302-goccia-ast-parse-accepts-per-call-language-modes.md)

## Context

A `TLangProfile` with `Restricted` False is the whole language, as the conformance host and the preludes run it
(`Goccia.Core`). The engine read it that way for the modules an entry imports and for `Function` code
(`ProfileOptions` and the raw parser in `Goccia.Eval`): every form on, the standard's identifiers (ES2026 §12.7), no
JSX, no warning recovery. A bytecode file compiled under it records no preprocessor and no warning recovery
(`CurrentArtifactProfile` in `Goccia.Artifact`).

An entry took another reading. `TGocciaEngine.Run` and `CompileArtifact` parse every entry through the shared front
end with the options `HostPipelineOptions` gives, and those were the restricted profile's whatever `Restricted` said:
each form only under its own switch, warning recovery under `WarningUnsupported`, the JSX preprocessor, and
GocciaScript's identifiers, which accept any non-ASCII character. So an embedder that cleared `Restricted` got
`'var' declarations are not supported in GocciaScript` from its entry ([#3163](https://github.com/frostney/GocciaScript/issues/3163)),
a Script entry read JSX and emoji identifiers that a Module entry of the same source refused, and with
`WarningUnsupported` set a Script skipped a `var` declaration and ran on without it.

## Decision

An unrestricted profile's entry is read as its imported modules are:

- Every form the compatibility switches name is on, whether or not its switch is set: ASI, `var`, `function`
  declarations, `for(;;)`, `while` and `do...while`, `==` and `!=`, labels, `for...in`, sloppy-mode Script code and the
  `arguments` object. A Module is still strict code.
- Identifiers are the standard's: the front end gains a `StandardIdentifiers` option (`Goccia.SourcePipeline`), which
  sets the lexer's switch of the same name.
- No JSX is read, and there is no warning recovery: both are the restricted profile's front end.
- HTML-like comments still follow `AnnexB` alone, as [ADR 0222](0222-html-like-comments-are-read-in-script-code-only-under-compat-annex-b.md)
  decides for every profile.

A restricted profile reads exactly as before. `goccia:ast`'s `parse()` without a `compat` option uses the host's
active modes ([ADR 0302](0302-goccia-ast-parse-accepts-per-call-language-modes.md)), so under an unrestricted profile
it reads the whole language with the standard's identifiers too; a `compat` list still describes the parse alone.

## Consequences

- An embedder that clears `Restricted` runs and compiles ECMAScript without setting any compatibility switch, and an
  entry, the modules it imports and a bytecode file compiled from it read a source the same way.
- An unrestricted Script entry no longer reads JSX or emoji identifiers, which it did before. An embedder that wants
  either keeps `Restricted` set.
- `WarningUnsupported` and `StrictTypes` change nothing under an unrestricted profile.
- `scripts/engine/unrestricted-profile-test.pas` runs each switch's form through every entry path under both profiles.
