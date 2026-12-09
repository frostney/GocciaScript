# A path whose real path is unknown is refused, not judged by its spelling

**Date:** 2026-12-09
**Area:** `read`, `ffi`, `permissions`, `cli`
**Related:** [ADR 0122](0122-unified-capability-model.md),
[ADR 0262](0262-a-library-or-base-config-is-opened-only-by-the-utf-8-bytes-that-were-judged.md),
[Permissions](../permissions.md#read-and-ffi-paths), [#2864](https://github.com/frostney/GocciaScript/issues/2864)

## Context

The `read` and `ffi` capabilities judge a path by where it physically is: a scope and a request are resolved with
`realpath`, whose result is read as UTF-8 (ADR 0262). A path that does not exist yet has no real path, so it is
judged by its deepest existing ancestor, resolved, with the rest of its names appended.

`CanonicalHostPath` gave the empty string for two different facts: a path that does not resolve, and a path that
resolves to bytes that are not UTF-8. The walk up to an ancestor read both as "does not exist yet". On Linux, where a
file name is any bytes, a link inside a granted directory that leads to a file or directory named with the byte E9
was therefore judged as the link's own path, inside the grant, and the host then opened the link's target:

```js
// --allow-read=./data, where ./data/badlink leads to outside/dir-<E9>
await import("./data/badlink/key.txt", { with: { type: "text" } }); // read the file outside ./data
```

A `--deny-read` on the target's directory did not stop it, and the audit log named the link as allowed. Every other
`realpath` failure took the same path: a link loop (ELOOP), a path whose resolved form is longer than the platform's
limit (ENAMETOOLONG), a directory that cannot be searched (EACCES), an I/O error. For some of those the host still
opens the path, through the same links, after the capability allowed its spelling.

The over-long path is a second way past a scope, on Linux and macOS alike. Below a directory whose real path is
longer than the limit (4,096 bytes on Linux, 1,024 on macOS) `realpath` fails for every name, while the kernel still
opens a shorter spelling that reaches the directory through a link. A link in that directory that leads out of a
granted tree was judged as a path inside the tree and read, past a `--deny-read` on its target.

A scope goes through the same function, so a `--deny-read` that named such a link was resolved to the link's own
path: a deny that covered nothing the host would open.

## Decision

The host's answer is a kind, not a string (`ResolveHostRealPath` in `FileUtils`): resolved to this text; missing
(`realpath` failed with ENOENT or ENOTDIR, or the name is empty or has an unpaired surrogate, which no host file
can have); exists, with a real path that has no text form here; too long for the host to resolve (ENAMETOOLONG: a
name longer than the file system allows, or a path longer than the platform's limit as it is spelled or once its
links are followed); the host could not answer (any other error); and, on the Lakon lane, no canonicalization at
all. Every answer but "resolved", "missing" and the Lakon one leaves the real path unknown
(`HostRealPathIsUnknown`), so an answer added later is unknown until it is named otherwise.

1. **Only a missing path is judged by an ancestor.** `CanonicalCapabilityPath` steps up past a path the host
   reports missing and stops at the first one that exists. When that one's real path is unknown, the answer is the
   empty string, and every capability check reads it as a refusal: `read` and `ffi` deny the request whatever the
   grants, unscoped grants included, and the project and package exemptions do not apply. A missing name below such
   a link is refused too, because the walk meets the link before it reaches the granted directory. A name or a path
   too long for the host is not "missing", whether or not anything is there: `realpath` gives one error for a name
   no file can have and for a file below an over-long directory, and the limit on a name depends on the file system.
2. **A scope of that kind is an invalid value.** `Allow` and `Deny` raise `EGocciaCapabilityScopeUnresolved`, and the
   command line and config files report it as an invalid scope with the reason. A deny scope that silently covers
   nothing, or an allow scope that covers the link's target, is never taken.
3. **The refusal says why.** A `read.file` deny carries the reason `the path's real path has no text form in this
   process, or the host could not resolve it, so no read scope can judge it`, and its subject is the requested path
   made absolute, its links not followed: the real path has no text to show, and the reason says so. An `ffi.open`
   deny says the same of a library: `the library's real path has no text form in this process, or the host could
   not resolve it, so no ffi scope describes it`.
4. **The callers that confine a write or a package by real path take the same answer.** A config's output path and
   a sandbox `copy-rw` path are refused when they reach such a path, a write-back target below one is skipped and
   reported (`is below a path whose real path has no text form in this process, or the host could not resolve it;
   refused`), and a package's export target is not taken to be inside its package. Callers that only label a path
   (the bundler's output collision check, a virtual module's key and the directory its relative addresses resolve
   from) keep its spelling.
5. **A write-back looks past a path that is only too long.** The write-back plan steps up past a path too long for
   the host to resolve, as it does past a missing one. The write itself goes one name at a time from the pinned
   input directory, follows no link and has no path limit, so it is the check that holds, and a file a script wrote
   deeper than the limit is written back as it was before this decision. A read has no such walk: it opens the
   path by its spelling, so for a read "too long" stays unknown.

The Lakon lane has no canonicalization and keeps its lexical check: it never produces the "unknown" answer.

Windows is unchanged. A path the metadata probe cannot open, or whose final path Windows does not report, is still
answered as missing and judged by an ancestor. `GetFinalPathNameByHandleW` documents when it reports none: a volume
with no drive letter has no path of the form asked for, for any file on it, so answering "unknown" would refuse every
path on such a volume, a project stored there included. A link that leads to such a volume is therefore still judged
by its spelling; [#2878](https://github.com/frostney/GocciaScript/issues/2878) tracks it.

## Consequences

- The rule holds on Linux, macOS and the BSDs. Windows keeps the gap described above until #2878 is decided.
- On Linux, a granted directory that holds a link to a target whose name is not UTF-8 no longer grants that target,
  and the audit log names the refusal instead of an allow.
- A link loop, an over-long resolved path or an unsearchable directory on the way is a `PermissionDenied`, where the
  host would have failed later with its own error or, for some of them, opened the file. A scope that names one is
  an error at start; a deny scope below a directory the process cannot search is one of those.
- A file whose real path is longer than the platform's limit cannot be read under any grant, where it was read
  through a shorter spelling before. Resolving such a path name by name would give it a real path again; this
  decision does not do that.
- A request that `realpath` answers with ENAMETOOLONG is a `PermissionDenied` with the reason above, where the host
  said the file does not exist, and a scope that names one is an error at start. That is a name longer than the file
  system allows; on macOS any path spelled longer than the limit; and on Linux with glibc such a path once every
  name up to the limit exists, because glibc reports a missing name first.
- A write-back target below a link loop, or in a subdirectory of a directory the process may not search, is skipped
  with the report line above. The run exits 1 as it did before, when the write itself failed there with the host's
  error. A file directly in a directory the process may not search still fails that way: the directory's own real
  path resolves.
- With `--allow-read` unscoped, such a path is still refused. An unscoped grant with no deny scope could have
  allowed it safely, but one rule for every capability path keeps "unknown" from ever meaning "allowed".
- A read scope cannot name a directory whose own name is not UTF-8: the command line and a config are text. That is
  unchanged.
