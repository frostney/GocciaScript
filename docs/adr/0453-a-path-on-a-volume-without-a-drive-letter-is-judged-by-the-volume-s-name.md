# A path on a Windows volume without a drive letter is judged by the volume's own name

**Date:** 2027-01-02
**Area:** `read`, `ffi`, `permissions`, `cli`
**Issues:** [#2878](https://github.com/frostney/GocciaScript/issues/2878)
**Related:** refines [ADR 0263](0263-a-path-whose-real-path-is-unknown-is-refused-not-judged-by-its-spelling.md), whose
Decision left Windows unchanged; [Permissions](../permissions.md#read-and-ffi-paths)

## Context

The `read` and `ffi` capabilities compare real paths. On Windows a real path came from `GetFinalPathNameByHandleW` in the
form with a drive letter. A volume has no path of that form when it has no drive letter and is not mounted in a folder
that has one. Windows then answers `ERROR_PATH_NOT_FOUND` for every file on it, and the engine read that as "this path
does not exist yet" and judged the path by its spelling.

That was run on Windows Server 2025, on a disk attached without a letter, with the 64-bit and the 32-bit build:

- `--allow-read=C:\grant` also covered the files that a junction or a directory link in `C:\grant` leads to on such a
  volume. They are not in `C:\grant`, and a link to another folder of `C:` was refused.
- `--deny-read` on the folder of the volume did not cover a path through the link.
- `--allow-read` on that folder did not cover it either, although it names the folder the files are in.
- `FFI.open` failed for every library on such a volume, whatever the grants.

## Decision

A real path names its volume by the first of these forms that Windows has for it:

1. a drive letter, the folder it is mounted in, or a share, as before;
2. its GUID: `\\?\Volume{<GUID>}\data\key.txt`;
3. its device: `\\?\GLOBALROOT\Device\<name>\data\key.txt`, for a file system that is not in Windows' list of volumes.

Windows decides the form by the volume, not by the file, so a scope and a request on one volume have the same form. Both
new forms keep their prefix. With it every file call opens them, so a canonical path can still be opened, and a scope can
be written with it.

`\\?\Volume{<GUID>}` without a separator is the volume's device, which has no path, and with one its root directory. The
walk up from a name that does not exist yet drops the separator, so a path of this kind is asked for as a directory
first.

When something on a disk opens and Windows has none of the three forms for it, the real path is unknown and the path is
refused, as ADR 0263 decided for the other platforms. A device such as `NUL` is in no directory and is judged by its
spelling, as before, and so is a path that cannot be opened.

## Consequences

- The cases above hold: a link is judged by its target, a scope on the target covers it however it is spelled, and
  `FFI.open` loads a library from such a volume. A project on such a volume runs as before.
- An audit event, a denial's suggestion and a stack frame can show a path that starts with `\\?\Volume{`.
- `import.meta.url` of a module on such a volume is `file:////%3F/Volume%7B<GUID>%7D/main.js`. It names the real path, as on
  every other volume, and `FFI.open` takes it back. `?` can be no host, so the path has the four slashes that RFC 8089
  (Appendix E.3.2) describes for a path that starts with `\\`.
- The trust store names a config by its real path, so a config on such a volume that was trusted before has to be trusted
  once more.
- The form follows the volume's letters and mount folders at the moment of the question. When an administrator adds or
  removes one during a run, a scope that was resolved before is in the other form and no longer covers the same files.
  That was so before for a letter that changes.
- A volume that is mounted in a folder of a volume without a letter has its own GUID, so it is not below that folder: to a
  scope the mount folder is a link, like a junction.
- On a share the server follows a junction, and the client sees only the share. For a junction in a shared folder that leads
  to another volume of the server, Windows reports the path through the share and has no other form, so a grant of the
  share covers it, as before. A directory link is followed by the client and is judged by its target.
- The device form is not tested: no CI runner has a file system that needs it.

Alternatives considered:

- **Refusing every path that has no form with a drive letter.** A project stored on such a volume could not be read at
  all, and no scope could name it.
- **The GUID or the device form for every path.** One form would not depend on letters. But a share has no GUID, and every
  audit event, message and scope would show a name that nobody writes.
