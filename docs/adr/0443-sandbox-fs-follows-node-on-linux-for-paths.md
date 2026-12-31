# The sandbox's fs resolves, renames and deletes paths as Node does on Linux

**Date:** 2026-12-31
**Area:** `sandbox`
**Related:** [#1276](https://github.com/frostney/GocciaScript/issues/1276),
[#4069](https://github.com/frostney/GocciaScript/issues/4069),
[#4070](https://github.com/frostney/GocciaScript/issues/4070),
[#4071](https://github.com/frostney/GocciaScript/issues/4071),
[ADR 0068](0068-goccia-sandbox-runner.md), [ADR 0092](0092-sandbox-filesystem-error-contract.md),
[ADR 0144](0144-read-only-paths-are-enforced-by-the-virtual-filesystem.md)

## Context

The sandbox's `fs` is Node-shaped ([ADR 0068](0068-goccia-sandbox-runner.md)), but it ran on the operations that the
sandbox's shell uses. It removed `..`, `.` and a last `/` from a path's text before it looked at any file, so
`rmSync("/d/f.txt/..", { recursive: true })` deleted `/d`. `renameSync(file, directory)` moved the file into the
directory, as `mv` does.

Node does not give one answer on every system. On Windows it removes `..` from the text too, and a path below a file is
`ENOENT` there. On Linux and macOS the system walks the path name by name.

## Decision

**Where Node's result for a path depends on the system, the sandbox's `fs` gives the one of Linux, on every host.** A
script that works in the sandbox then works in Node on the systems most of them run on, and a sandbox gives the same
result wherever it runs.

- **A path is walked.** Each name that something follows, a name, `.`, `..` or a last `/`, has to be a directory that
  exists: a file there is `ENOTDIR`, nothing there `ENOENT`. An empty path is `ENOENT`. `..` at the root stays at the
  root.
- **`rename` gives the source exactly the name it is told.** A file replaces a file, and a directory an empty directory.
  `copyFile` onto a directory is `EISDIR`.
- **`rm` without `recursive` refuses a directory** with Node's own code, `ERR_FS_EISDIR`. The rest of the error keeps
  the shape of [ADR 0092](0092-sandbox-filesystem-error-contract.md).
- **A read-only path stays `EROFS`** whatever is missing on the way to it
  ([ADR 0144](0144-read-only-paths-are-enforced-by-the-virtual-filesystem.md)).

`TSandboxVirtualFileSystem.ResolvePath` and `RenamePath` hold these rules. The shell, `runScript` and a host's own calls
keep reading a path as text, and `mv` and `cp` keep moving and copying into a directory.

## Consequences

Scripts that relied on the old results now get an error: a path through a missing directory such as `missing/../a.txt`,
`rename` or `copyFile` onto a directory, and `rmSync` of an empty directory without `recursive`.

A few results still differ from Node on Linux. A recursive `mkdir` of `missing/../a` makes only `a`, where Node makes
`missing` too, and a relative path gives back the first directory it made as an absolute path. `copyFile` of a directory
onto a file leaves the file, where Node deletes it. `rename` accepts a source that ends in `.`, which Linux refuses with
`EBUSY`.
