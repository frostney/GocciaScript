# A browser stops an engine download that has gone silent, not one that is slow

**Date:** 2026-12-24
**Area:** `website`, `packages/gocciascript`
**Refines:** the loading limits of [ADR 0236](0236-playground-runs-webassembly-modules-in-the-browser.md),
[ADR 0246](0246-playground-reads-icu-data-on-first-intl-use.md) and
[ADR 0247](0247-playground-runs-in-the-browser-by-default.md)

## Context

A run in the browser first downloads a module of 13 MB. The page gave that whole load 120 seconds. A connection that
stopped was reported only then, and a slow one that was still receiving was cut off. In the npm package a download
that stopped had no limit at all, and neither had the code of the site's Sandbox page.

## Decision

- **The limit is on silence.** A module's download fails when nothing arrives for 20 seconds, and goes on for as long
  as something does. `packages/gocciascript/src/load-module.ts` holds the limit for the package and the site.
- **A failed load is not kept.** The next run starts the download again.
- **The browser compiles the answer itself.** The loader watches a copy of it, because Chromium keeps compiled code
  only for an answer that it streams to the compiler.
- **The page listens to its worker.** The worker reports each piece, and the page ends a worker that says nothing for
  30 seconds before its module starts. This replaces the page's limit on the whole load, and it is what sends a
  default run to the server.
- **ICU's data keeps a limit on the whole read,** now 120 seconds instead of 60. A synchronous request in Chromium and
  Firefox tells nothing of its progress. A failed read leaves that run without locale data, and the next run reads the
  file again.

- **Code of a few kilobytes has a limit on the whole load.** The package gives its worker 30 seconds to start, on every
  host; that time is no longer the script's. The Sandbox page gives the code behind its Run button 20 seconds, and asks
  for a reload, since a browser does not request a script again.

## Consequences

- A visitor learns after 20 seconds that a download stopped, and pressing Run again helps.
- A very slow download keeps a run waiting for minutes. The visitor, or a caller's `signal`, ends it.
- On a connection too slow for the locale data, a script runs without it.
