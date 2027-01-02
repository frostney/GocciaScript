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
  exists, unless the call makes it: a file there is `ENOTDIR`, nothing there `ENOENT`. An empty path is `ENOENT`. `..`
  at the root stays at the root, and `\` separates names as `/` does.
- **`rename` gives the source exactly the name it is told.** A file replaces a file, and a directory an empty directory.
  The root and a path that ends in `.` or `..` are `EBUSY`. `copyFile` onto a directory is `EISDIR`.
- **A recursive `mkdir` makes each name on the way**, one that a later `..` leaves again too, and returns the start of
  its path that names the first directory it made.
- **`rm` without `recursive` refuses a directory** with Node's own code, `ERR_FS_EISDIR`. The rest of the error keeps
  the shape of [ADR 0092](0092-sandbox-filesystem-error-contract.md). With `recursive`, a path that ends in `..` empties
  the directory and keeps it. The sandbox's root is never emptied: that is `EINVAL`.
- **`EROFS` comes before those refusals** for a file or directory that a call would make at a read-only path. A
  read-only directory that is there already is `EISDIR` to write or copy onto, and `ERR_FS_EISDIR` to `rm` without
  `recursive` ([ADR 0144](0144-read-only-paths-are-enforced-by-the-virtual-filesystem.md)).

`TSandboxVirtualFileSystem` holds the rules for paths and for what a rename replaces. The `fs` functions in
`Goccia.Sandbox` add `EBUSY` and `ERR_FS_EISDIR`. The shell, `runScript` and a host's own calls keep reading a path as
text. `mv` and `cp` keep moving and copying into a directory, once: a second `cp -r` writes into the first copy.

## Consequences

Scripts that relied on the old results now get an error: a path through a missing directory such as `missing/../a.txt`,
`rename` or `copyFile` onto a directory, and `rmSync` of an empty directory without `recursive`. In the shell, `rm` of
an empty directory needs `-r`, and `mv` onto a directory of the same name that holds something is refused. GNU's `rm`
and `mv` do the same.

Some results change without an error. `rename` of a directory onto an empty one replaces it, where it moved inside
before. A recursive `rm` of a path that ends in `..` keeps the emptied directory. A recursive `mkdir` also makes a name
that a later `..` leaves, and `mkdirSync` returns the first directory made, where it returned `undefined`.

Some deletions still differ from Node on Linux, where Node loses files or its own forms disagree. `copyFile` of a
directory onto a file leaves the file, which Node deletes before it fails. A recursive `rmSync` of a path that ends in
`.` is `EINVAL` and deletes nothing, as with Node's `fs.promises.rm`; Node's `rmSync` empties the directory and then
fails. A recursive `rm` of `directory/..` empties the parent in every form, as `rmSync` does; Node's asynchronous forms
can stop once `directory` itself is gone. `rmSync("..")` empties the parent and succeeds, where Node then fails. Where
two errors apply to a `rename`, the sandbox can report the other one.
