unit Goccia.FileUtils;

{$I Goccia.inc}

interface

uses
  {$IFDEF UNIX}BaseUnix,{$ENDIF}
  {$IFDEF MSWINDOWS}Windows,{$ENDIF}
  Classes,
  SysUtils;

{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
const
  { open(2)/openat(2) flags and *at(2) arguments FPC 3.2.2's BaseUnix does
    not declare on every host, or declares wrongly: on Linux it gives every
    CPU but SPARC and MIPS the x86 O_DIRECTORY/O_NOFOLLOW values, but arm,
    aarch64 and powerpc use their own (arch/*/include/uapi/asm/fcntl.h),
    where $20000 is O_LARGEFILE and would make O_NOFOLLOW a no-op. Linux's
    AT_* values are the same on every architecture (linux/fcntl.h).
    Darwin's come from the macOS SDK / xnu bsd/sys/fcntl.h, FreeBSD's from
    sys/sys/fcntl.h. }
  {$IF DEFINED(LINUX)}
  {$IF DEFINED(CPUARM) OR DEFINED(CPUAARCH64) OR DEFINED(CPUPOWERPC) OR
    DEFINED(CPUPOWERPC64)}
  HOST_O_NOFOLLOW = $8000;
  HOST_O_DIRECTORY = $4000;
  {$ELSE}
  HOST_O_NOFOLLOW = BaseUnix.O_NOFOLLOW;
  HOST_O_DIRECTORY = BaseUnix.O_DIRECTORY;
  {$IFEND}
  { The same on every Linux architecture this project builds for. }
  HOST_O_CLOEXEC = $80000;
  HOST_AT_FDCWD = -100;
  HOST_AT_SYMLINK_NOFOLLOW = $100;
  HOST_AT_REMOVEDIR = $200;
  {$ELSEIF DEFINED(DARWIN)}
  HOST_O_NOFOLLOW = $0100;
  HOST_O_DIRECTORY = $100000;
  HOST_O_CLOEXEC = $1000000;
  HOST_AT_FDCWD = -2;
  HOST_AT_SYMLINK_NOFOLLOW = $20;
  HOST_AT_REMOVEDIR = $80;
  {$ELSEIF DEFINED(FREEBSD)}
  HOST_O_NOFOLLOW = $0100;
  HOST_O_DIRECTORY = $20000;
  HOST_O_CLOEXEC = $100000;
  HOST_AT_FDCWD = -100;
  HOST_AT_SYMLINK_NOFOLLOW = $200;
  HOST_AT_REMOVEDIR = $800;
  {$ELSE}
    {$ERROR Declare the open(2) and *at(2) constants for this host in Goccia.FileUtils}
  {$IFEND}
  { fcntl(2)'s close-on-exec descriptor flag: 1 on Linux, Darwin and FreeBSD,
    and missing from FPC's Linux BaseUnix. }
  HOST_FD_CLOEXEC = 1;
{$IFEND}

function FindAllFiles(const ADirectory: string; const AFileExtension: string): TStringList; overload;
function FindAllFiles(const ADirectory: string; const AFileExtensions: array of string): TStringList; overload;

{ FindAllFiles, but subdirectories whose name appears in
  AExcludedDirectoryNames are not descended into. Case-sensitive, matching how
  the names it excludes are spelled on disk. }
function FindAllFilesExcludingDirectories(const ADirectory: string;
  const AFileExtensions: array of string;
  const AExcludedDirectoryNames: array of string): TStringList;
{ True when APath is rooted rather than interpreted against a working
  directory. The test is platform-specific because the spellings are: on UNIX
  only a leading '/' roots a path, and a backslash is an ordinary filename
  character; on Windows a UNC prefix, a leading separator, or a drive letter
  *followed by a separator* does, while the drive-relative `C:packages` is
  resolved against that drive's working directory and is therefore not
  absolute.
  (Several units still carry private copies of this predating the shared one;
  they are unchanged here rather than refactored in passing.) }
function IsAbsoluteHostPath(const APath: string): Boolean;
function ExpandHostFileName(const APath: string): string;

{$IFDEF WASI}
{ SysUtils.ExtractFileDir, except that the directory of `C:/x` is `C:/`, as on
  Windows. WASI's runtime has no drives, so SysUtils answers `C:`, which names
  no directory that a host on Windows preopens. }
function ExtractFileDir(const AFileName: string): string;
{$ENDIF}

{ True when APath is a filesystem root, a path that ends in a separator and
  is its own directory: `/`, or on Windows a drive root such as `C:\` or the
  root of a volume named by its GUID, `\\?\Volume<GUID>\`. }
function IsHostRootPath(const APath: string): Boolean;
{ ExcludeTrailingPathDelimiter, except that a root keeps its separator: `/`
  stays `/` and `C:\` stays `C:\`. Stripped, they would become `''` and `C:`,
  which name the working directory and that drive's working directory, and a
  volume's root would become its device. }
function ExcludeTrailingHostPathDelimiter(const APath: string): string;

{ The current directory, for every caller that would use SysUtils.GetCurrentDir. Where the RTL has none to give,
  GetCurrentDir returns whatever its result held and leaves an I/O error pending, which silently drops each later
  text write until a checked one raises it. A WASI module whose host preopens no directory has none
  (docs/webassembly.md#files-the-host-preopens): this then answers the root, which ExpandFileName starts a relative
  name from as well. An I/O error already pending stays as it was. }
function HostCurrentDirectory: string;

function HostDirectoryExists(const APath: string): Boolean;
function HostFileExists(const APath: string): Boolean;

{ ForceDirectories for a directory that other threads or processes may be
  creating at the same time. SysUtils.ForceDirectories stops at the first
  level whose CreateDir fails, so a caller that loses the race for a parent
  gets False and its own leaf is never created. True when ADirectory exists
  as a directory on return. An empty ADirectory, the ExtractFileDir of a
  bare file name, is the working directory, which SysUtils.ForceDirectories
  refuses with "Cannot create empty directory". }
function ForceHostDirectories(const ADirectory: string): Boolean;

{ True when APath itself is a symbolic link (UNIX) or a reparse
  point / junction (Windows). Does not follow the link. }
function HostPathIsSymlink(const APath: string): Boolean;

{ True when APath itself is a regular file: not a directory, and not a
  symbolic link or reparse point, which is not followed. }
function HostPathIsRegularFile(const APath: string): Boolean;

{ True when APath names a regular file, a symbolic link followed: not a
  directory, a FIFO, a socket or a device. Judged without opening it, from
  the name as the RTL spells it, the spelling FileExists checks. }
function HostPathNamesRegularFile(const APath: string): Boolean;

{ Every byte of the open file AHandle, read from its start through that
  handle, so the bytes read are those of the file the handle pins. False
  with AError when the handle cannot be read. }
function ReadHostHandleBytes(const AHandle: THandle; out ABytes: TBytes;
  out AError: string): Boolean;

type
  { What ReadRegularHostFileBytes found. }
  TRegularHostFileRead = (
    { ABytes holds the file's bytes. }
    rhfRead,
    { APath names something that is not a regular file. }
    rhfNotRegularFile,
    { APath names a symbolic link (on Windows a reparse point), which is
      not followed. }
    rhfLink,
    { APath could not be read, or the file shrank while it was. }
    rhfFailed
  );

{ Every byte of APath, only when it is a regular file, read without waiting
  on it. On POSIX the name is opened without following a symbolic link and
  without blocking, by its UTF-8 bytes whatever the locale (the bytes
  ListHostDirectory read the name from), and the opened
  file's own type is checked before a byte is read: a FIFO swapped in for
  the file opens at once instead of waiting for a writer, and is refused
  like a socket or a device. Exactly the size the file had when it was
  opened is read; one that ends sooner is a failure, not a shorter copy.
  Windows has no FIFOs in the filesystem; there a name that is not a
  regular file (a directory or a reparse point) is refused before it is
  opened, and one that cannot be looked up is a failure. A symbolic link (a
  reparse point on Windows) is rhfLink. AError says why, without repeating
  the path, whenever the result is not rhfRead. }
function ReadRegularHostFileBytes(const APath: string; out ABytes: TBytes;
  out AError: string): TRegularHostFileRead;

type
  { What the host answers when asked for a path's real path
    (ResolveHostRealPath). Only hrpResolved carries a path. }
  THostRealPathKind = (
    { The path exists, and its real path is the text returned. }
    hrpResolved,
    { The host names nothing to follow, so the path is judged by an existing
      ancestor. On POSIX nothing is there: `realpath` failed with ENOENT or
      ENOTDIR, or the name is empty or has an unpaired surrogate, which no
      host name can hold. On Windows it is the answer whenever the probe
      cannot open the path, and for a device such as NUL, which is in no
      directory. }
    hrpMissing,
    { The path exists, and its real path has no text form in this process:
      the bytes `realpath` returned are not UTF-8. }
    hrpUnrepresentable,
    { The host could not answer, so the path may exist: `realpath` failed
      with an error not named here (EACCES, ELOOP, EIO, ...) or returned
      more than its buffer holds, or Windows opened a file on a disk and has
      no path for it. Also the answer for a path with an
      embedded NUL, which a host call reads only up to the NUL: the file
      before it may exist (HostPathHasNul). }
    hrpUnresolved,
    { The host resolves no path this long, so the path may exist: `realpath`
      failed with ENAMETOOLONG, for a name longer than the file system
      allows, or a path longer than the platform's limit as it is spelled or
      once its links are followed. A file can sit below a path that long,
      reached one name at a time; that is how a write beneath a pinned
      directory goes (ReplaceHostFileBeneath), and why the write-back plan
      looks past this answer where it would refuse hrpUnresolved. }
    hrpTooLong,
    { This build has no canonicalization: the Lakon/WASI lane, whose virtual
      filesystem has no symbolic links. }
    hrpUnavailable);

{ APath's real path, every symbolic link along it resolved, in ARealPath
  when the result is hrpResolved and '' otherwise. A caller that judges a
  path may fall back to its spelling only for hrpMissing and hrpUnavailable
  (nothing can be followed); for every other answer but hrpResolved
  (HostRealPathIsUnknown) the host may open something the spelling does not
  describe. }
function ResolveHostRealPath(const APath: string;
  out ARealPath: string): THostRealPathKind;

{ True for the answers that leave a real path unknown although the path
  exists or may exist: every one but hrpResolved, hrpMissing and
  hrpUnavailable, so an answer added later is unknown until it is named
  here. Code that confines by real path refuses such a path. }
function HostRealPathIsUnknown(const AKind: THostRealPathKind): Boolean;

const
  { What a refusal says of a real path that is unknown
    (HostRealPathIsUnknown), after naming whose real path it is. }
  HOST_REAL_PATH_UNKNOWN_CLAUSE = 'has no text form in this process, or ' +
    'the host could not resolve it';
  { The same, said of the path itself. }
  HOST_PATH_REAL_PATH_UNKNOWN = 'has a real path with no text form in this ' +
    'process, or one the host could not resolve';

{ The step from a real path the host returned, as bytes, to a result:
  hrpResolved with the text when ABytes is well-formed UTF-8, and
  hrpUnrepresentable with '' when it is not or is empty. }
function HostRealPathFromBytes(const ABytes: TBytes;
  out ARealPath: string): THostRealPathKind;

{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
{ The result of a failed `realpath` with error number AErrorNumber:
  hrpMissing for ENOENT and ENOTDIR, hrpTooLong for ENAMETOOLONG,
  hrpUnresolved for every other. }
function HostRealPathKindOfError(const AErrorNumber: LongInt): THostRealPathKind;
{$IFEND}

{ APath with every symbolic link along it resolved to the file it physically
  names, or '' when the host cannot answer (ResolveHostRealPath, which tells
  the reasons apart).

  ExpandHostFileName only normalizes a *spelling*: it collapses `.` and `..`
  and makes the path absolute, but it never touches the filesystem, so a path
  that normalizes inside a directory can still resolve outside it through a
  symlinked component. This resolves the links, which is what a containment
  guarantee has to be phrased in.

  '' means "unknown", never "root", and a caller must decide for itself what an
  unknown means. It is returned when the path does not exist (POSIX
  `realpath` and the Windows handle open both require it to), when the name
  cannot be encoded for the host, when the path exists but its real path has
  no text form here, when the host cannot answer, and on builds with no
  canonicalization available — currently the Lakon/WASI lane, whose
  filesystem is the virtual one in Goccia.SandboxVirtualFileSystem and has no
  symbolic links at all. A caller that would fall back to the spelling
  for '' calls ResolveHostRealPath instead. }
function CanonicalHostPath(const APath: string): string;

{ True when this process may use a path of MAX_PATH (260) characters or more.
  Always outside Windows. On Windows, when the program is long-path aware (its
  manifest, WindowsManifest.res, which this unit links, says so) and the
  system enables long paths (the LongPathsEnabled policy, Windows 10 1607 and
  later): RtlAreLongPathsEnabled. }
function HostLongPathsEnabled: Boolean;

{ The length from which the host's file calls refuse a path: MAX_PATH (260)
  on Windows without long paths (HostLongPathsEnabled); 0, no limit,
  everywhere else. }
function HostPathLengthLimit: Integer;

{ '' when APath is shorter than ALimit characters, or ALimit is 0; otherwise
  why APath is too long, naming it and its length. ALimit is
  HostPathLengthLimit but where a test sets another. }
function PathLengthProblem(const APath: string; const ALimit: Integer): string;

{ True when APath has no embedded NUL or unpaired UTF-16 surrogate. Use this
  for a path as written before canonicalization or expansion, where such a
  character may disappear through a symbolic link or `..` before anything
  reaches the host. }
function HostPathIsWellFormed(const APath: string): Boolean;

{ True when APath has an embedded NUL. No host name can hold one, and a host
  call reads a name only up to it, so a call handed such a path would reach
  the file named by the text before the NUL (HostPathIsMalformed). }
function HostPathHasNul(const APath: string): Boolean;

{ True when APath has an embedded NUL (HostPathHasNul) or an unpaired UTF-16
  surrogate, and so names no file: no host name holds a NUL, and a lone
  surrogate has no UTF-8 bytes, so a conversion would drop it or put U+FFFD
  in its place and reach a file whose name lacks it. Every host file call
  refuses such a path, answering as for a file that is not there or failing
  with HOST_PATH_MALFORMED_REASON. Scans APath without allocating. }
function HostPathIsMalformed(const APath: string): Boolean;

{ True when APath is well-formed (HostPathIsWellFormed) and, on POSIX hosts,
  the RTL's conversion to the file-system code page yields exactly APath's
  UTF-8 bytes. A path is judged by its UTF-8 bytes (CanonicalHostPath), while
  the RTL's file and library calls send the converted bytes, so only then is
  the file a call opens the one that was judged. Goccia.ProcessEncoding makes that
  code page UTF-8 in every locale (ADR 0340), so every well-formed path
  passes; the check guards that setting. Windows and the Lakon lane make no
  such conversion, and there this is HostPathIsWellFormed. }
function HostPathSurvivesEncoding(const APath: string): Boolean;

{ True when APath is well-formed (HostPathIsWellFormed) and, on POSIX hosts,
  converting it to the process's file-system code page and back gives APath
  again: every character in it is one that code page has. RTL path helpers
  convert through that code page. Goccia.ProcessEncoding makes it UTF-8 in every
  locale (ADR 0340), so every well-formed path passes; the check guards that
  setting. Windows and the Lakon lane make no such conversion, and there this
  is HostPathIsWellFormed. }
function HostPathSurvivesCodePage(const APath: string): Boolean;

const
  { Why HostPathRefusal and HostPathCodePageRefusal refuse a path with an
    embedded NUL or an unpaired UTF-16 surrogate. }
  HOST_PATH_MALFORMED_REASON =
    'the path has an embedded NUL or an unpaired surrogate';

{ Why APath, a path as written, and AResolvedPath, the path it resolved to,
  cannot be handed to the host unchanged, in the words an error gives for
  it, and '' when they can: HostPathIsWellFormed of the first and
  HostPathSurvivesEncoding of the second. }
function HostPathRefusal(const APath, AResolvedPath: string): string;

{ Why APath, a path as written, and AResolvedPath, the path it resolved to,
  cannot be written safely through the file-system code page:
  HostPathIsWellFormed of both and HostPathSurvivesCodePage of the second.
  Guards confined config outputs, sandbox.diff-file and any RTL path helper
  or fallback that converts through DefaultFileSystemCodePage (ADR 0265,
  ADR 0292). That code page is UTF-8 in every locale (ADR 0340), so only a
  malformed path is refused. }
function HostPathCodePageRefusal(const APath, AResolvedPath: string): string;

{ The error a read of a path with an embedded NUL or an unpaired surrogate
  (HostPathIsMalformed) raises: the class and the wording of a file that
  cannot be opened, with HOST_PATH_MALFORMED_REASON.
  AShown is the path as the error names it. }
function HostPathMalformedOpenError(const AShown: string): EFOpenError;

{ The same for a file that cannot be created. }
function HostPathMalformedCreateError(const AShown: string): EFCreateError;

{ ABytes, a path as the host handed it back, as text when it is well-formed
  UTF-8 and '' when it is not or is empty: the reading CanonicalHostPath
  gives a resolved path, whatever the locale. A name this process cannot
  represent is one it cannot compare, so it is "unknown", never a lossy
  string. }
function HostPathFromUTF8Bytes(const ABytes: RawByteString): string;

type
  { What a name in a host directory is, as the listing found it: the name
    itself, a link never followed. }
  THostEntryKind = (
    { The host would not say, or the name was gone when asked: whatever
      opens it next decides. }
    hekUnknown,
    { A symbolic link; on Windows any reparse point, a junction included. }
    hekLink,
    hekDirectory,
    hekRegularFile,
    { A FIFO, a socket or a device. }
    hekOther
  );

  { One name in a host directory, as ListHostDirectory read it. }
  THostDirectoryEntry = record
    { The name's UTF-8 reading; when HasText is False, its bytes for a
      message instead, each byte outside a well-formed UTF-8 sequence
      written as \xHH. }
    Name: string;
    { False when the host's bytes for the name are not UTF-8: no text names
      the file for a call that sends a path's UTF-8 bytes. }
    HasText: Boolean;
    Kind: THostEntryKind;
  end;
  THostDirectoryEntries = array of THostDirectoryEntry;

  { A host directory held open, so that what is read below it is read from
    this directory and nothing put in its place by name. On POSIX a
    descriptor opened without following a link, and every name below it is
    opened relative to it. On Windows a handle opened as the directory
    itself (a reparse point as itself) and held without FILE_SHARE_DELETE,
    so that it cannot be renamed or deleted while it is held; the names
    below it are reached by its path, and what such a name opens is kept
    only when the system places it directly in the held directory (its
    final path's directory is the held directory's), so a junction put in
    on the way is refused rather than followed. The WebAssembly builds have
    no links and reach everything by path. Close it with
    CloseHostDirectory. }
  THostDirectoryHold = record
    { The path the directory was opened by, for messages. }
    Path: string;
    {$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
    Descriptor: cint;
    {$ELSEIF DEFINED(MSWINDOWS)}
    Handle: THandle;
    { The held directory's path as its handle reports it
      (GetFinalPathNameByHandleW), without a trailing delimiter. }
    FinalPath: string;
    {$IFEND}
  end;

  THostDirectoryOpen = (
    hdoOpened,
    { The name is a symbolic link (a reparse point on Windows): refused,
      not followed. }
    hdoLink,
    { Anything else that kept the directory from being opened, AError says
      what. }
    hdoFailed
  );

{ Opens the directory APath and holds it. A link as APath's last name is
  refused (hdoLink); links among its ancestors are followed. }
function OpenHostDirectory(const APath: string; out AHold: THostDirectoryHold;
  out AError: string): THostDirectoryOpen;

{ Opens the directory named AName in AParent and holds it, without following
  a link at AName. AName is one name, by its UTF-8 bytes on POSIX. }
function OpenHostDirectoryBeneath(const AParent: THostDirectoryHold;
  const AName: string; out AHold: THostDirectoryHold;
  out AError: string): THostDirectoryOpen;

procedure CloseHostDirectory(var AHold: THostDirectoryHold);

{ The names in the held directory, without `.` and `..`, in the order the
  host lists them, each read as ListHostDirectory reads it, with its kind.
  False, with AError giving the host's reason, when the listing failed,
  also when it failed after some names had been read: a listing is whole or
  it is not given. }
function ListHeldHostDirectory(const AHold: THostDirectoryHold;
  out AEntries: THostDirectoryEntries; out AError: string): Boolean;

{ ReadRegularHostFileBytes for the name AName in the held directory AParent:
  the file read is the one AName names in that directory, whatever has been
  put in place of the path AParent was opened by. }
function ReadRegularHostFileBytesBeneath(const AParent: THostDirectoryHold;
  const AName: string; out ABytes: TBytes;
  out AError: string): TRegularHostFileRead;

{ The names in the directory ADirectory, without `.` and `..`, in the
  order the host lists them. On POSIX the directory is opened by
  ADirectory's UTF-8 bytes and each name is read as bytes and decoded as
  strict UTF-8, whatever the locale, so a name reads as the text that
  names the same file in every call here that sends UTF-8 bytes
  (ReplaceHostFileBeneath, ResolveHostRealPath). Windows, whose file calls
  take UTF-16, and the WebAssembly builds, whose code page is UTF-8, list
  through FindFirst, and every name there has text. The directory is opened
  and listed as OpenHostDirectory and ListHeldHostDirectory do it, so a link
  as its last name is not listed. False when the directory could not be
  listed whole. }
function ListHostDirectory(const ADirectory: string;
  out AEntries: THostDirectoryEntries): Boolean;

{ HostDirectoryExists and HostFileExists for a path whose UTF-8 bytes are
  its name (ListHostDirectory): a symbolic link is followed, and on POSIX
  the path is looked up by those bytes whatever the locale. Windows and the
  WebAssembly builds make no such conversion, and there these are the two
  above. }
function UTF8HostDirectoryExists(const APath: string): Boolean;
function UTF8HostFileExists(const APath: string): Boolean;

{$IFDEF MSWINDOWS}
{ Opens the existing file APath for reading and pins it: it is opened
  without FILE_SHARE_WRITE or FILE_SHARE_DELETE, so while AHandle is held
  the file cannot be written, renamed, or deleted, and no directory on its
  path can be renamed or replaced. AFinalPath is the opened file's path as
  GetFinalPathNameByHandleW reports it, in CanonicalHostPath's spelling.
  False, with AHandle closed, when the file cannot be opened or its path
  cannot be read. Release the pin with ClosePinnedHostFile. }
function OpenPinnedHostFile(const APath: string; out AHandle: THandle;
  out AFinalPath: string): Boolean;
procedure ClosePinnedHostFile(const AHandle: THandle);
{$ENDIF}

{ Read an entire file as strict UTF-8 source text. No BOM stripping or
  newline normalization is performed. Invalid UTF-8 raises EConvertError. }
function ReadUTF8FileText(const APath: string): string;
procedure WriteUTF8FileText(const APath, AText: string);

{ Read an entire file as raw bytes, preserving every byte exactly
  (NUL bytes, non-UTF-8 sequences, and original newlines). Handles regular
  files and unseekable streams such as pipes, FIFOs, and /dev/stdin. }
function ReadFileBytes(const APath: string): TBytes;
{ Reads every byte of the open handle AHandle from its current position.
  When AMaxBytes >= 0, stops without buffering the rest as soon as the stream
  would pass AMaxBytes, sets AExceededLimit to True, clears ABytes, and
  returns False. Regular files whose size is known and positive are read in a
  single sized allocation; unseekable handles (pipes, FIFOs, /dev/stdin,
  character devices) and zero-sized pseudo-files are read in chunks to end of
  file, waiting on EAGAIN/EWOULDBLOCK and retrying EINTR. Raises EReadError
  naming APath and the OS reason on read failure or on a directory. When
  AMaxBytes < 0 nothing bounds the read: a stream that never ends grows until
  memory runs out, as standard input does, and a failed allocation raises
  EOutOfMemory. }
function ReadStreamHandleBytes(const AHandle: THandle; const APath: string;
  const AMaxBytes: Int64; out ABytes: TBytes;
  out AExceededLimit: Boolean): Boolean;
{ As ReadStreamHandleBytes, but it only reads: the handle is never asked for
  its kind, size or position. For a device that answers reads alone. }
function ReadHandleBytesChunked(const AHandle: THandle; const APath: string;
  const AMaxBytes: Int64; out ABytes: TBytes;
  out AExceededLimit: Boolean): Boolean;
{ As ReadFileBytes, for a file other processes replace while it is read (the
  trust store). On Windows the file is opened sharing read, write, and
  delete, so a concurrent ReplaceHostFile can rename over it while it is open,
  and a sharing violation from some other tool holding it is retried briefly.
  Elsewhere this is ReadFileBytes: POSIX has no share modes, and a rename
  over an open file leaves the reader with the file it opened. }
function ReadSharedHostFileBytes(const APath: string): TBytes;

{ Replace APath's contents with ABytes so that APath afterwards holds either
  the new bytes or exactly what it held before, never neither.

  The bytes go to ATemporaryPath first, which must be in APath's directory so
  the final rename stays on one filesystem. The temporary is created
  exclusively: a symbolic link at that name is refused rather than followed,
  so a link planted beside the target cannot redirect the write. A regular
  file there is a leftover from an interrupted write and is removed first.
  On POSIX and Windows the temporary is flushed to disk and then replaces
  APath in one step — rename(2) on POSIX, MoveFileExW with
  MOVEFILE_REPLACE_EXISTING on Windows — without the original being deleted
  beforehand. On Windows the rename uses POSIX semantics where the system
  has them (Windows 10 1607 and later, NTFS), so it succeeds while readers
  that share delete have the old file open; a replace refused with a sharing
  violation or access denied (a reader without delete sharing, an antivirus
  scan, an indexer) is retried in short steps for up to two seconds. The Lakon/WASI lane writes its in-memory filesystem, which has
  nothing to flush, and replaces with a rename.

  Returns False with AError describing the failure; the temporary is removed
  whenever the replacement did not happen. }
function ReplaceHostFile(const APath, ATemporaryPath: string;
  const ABytes: TBytes; out AError: string): Boolean; overload;
{ As ReplaceHostFile, creating the temporary with APermissions (POSIX mode
  bits, narrowed by the umask) instead of 0666, so the file is never more
  readable than intended, not even before the rename. Ignored where the host
  has no POSIX modes. }
function ReplaceHostFile(const APath, ATemporaryPath: string;
  const ABytes: TBytes; const APermissions: Cardinal;
  out AError: string): Boolean; overload;
{ As ReplaceHostFile, optionally read back the exclusively held temporary and
  compare every byte before replacement. AExactPermissions restores the exact
  requested POSIX mode after writing, independent of the creation umask. }
function ReplaceHostFile(const APath, ATemporaryPath: string;
  const ABytes: TBytes; const APermissions: Cardinal;
  const AVerifyBytes, AExactPermissions: Boolean;
  out AError: string): Boolean; overload;

type
  { Which directory a path named when it was recorded: POSIX device and inode
    (InodeHigh is 0). On Windows, the 64-bit volume serial number and the
    128-bit file ID from GetFileInformationByHandleEx(FileIdInfo), its low
    half in Inode and its high half in InodeHigh. Known is False where the
    host cannot say (Lakon/WASI). Unavailable is True for a Windows directory
    whose file ID the call would not give: such a directory matches no
    identity, and nothing is written under it. }
  THostDirectoryIdentity = record
    Known: Boolean;
    Unavailable: Boolean;
    Device: QWord;
    Inode: QWord;
    InodeHigh: QWord;
  end;

{ The identity of the directory at APath, following links along it. False
  when APath is not a directory. A Windows directory whose file ID cannot be
  read is still a directory: the answer is True with AIdentity.Unavailable. }
function TryHostDirectoryIdentity(const APath: string;
  out AIdentity: THostDirectoryIdentity): Boolean;

{ AIdentity is AExpected, or AExpected is not known. An Unavailable identity
  on either side is never the same. }
function SameDirectoryIdentity(const AIdentity,
  AExpected: THostDirectoryIdentity): Boolean;

{ Whether APath and AOther, following links along each, are one existing
  file that is not a directory, by the identity THostDirectoryIdentity
  describes. Two names of a file differ as paths when one is a hard link,
  which no canonical path resolves. False when either identity cannot be read
  (Lakon/WASI, or a Windows file ID the call would not give). }
function SameHostFileIdentity(const APath, AOther: string): Boolean;

{ Why nothing may be written under ADirectory, recorded as AIdentity, or ''
  when its identity does not stand in the way. }
function HostDirectoryIdentityProblem(const ADirectory: string;
  const AIdentity: THostDirectoryIdentity): string;

{ The identity of the directory ARoute leads to under ARoot, which must still
  be the directory recorded as ARootIdentity. ARoute ('' for ARoot itself) is
  walked without following a symbolic link, as ReplaceHostFileBeneath walks
  it, so the answer is False, with AError saying why, when anything on the
  way was replaced by a link or is not a directory. }
function TryHostDirectoryIdentityBeneath(const ARoot: string;
  const ARootIdentity: THostDirectoryIdentity; const ARoute: string;
  out AIdentity: THostDirectoryIdentity; out AError: string): Boolean;


{ Splits APath, relative and well formed, into its names at PathDelim or
  `/`, leaving out empty ones. False, with AError saying why, when APath is
  not well formed. The caller frees AParts. }
function TrySplitRelativeHostPath(const APath: string;
  out AParts: TStringList; out AError: string): Boolean;
{ ReplaceHostFile for ARelativePath under the directory ARoot, which must
  still be the directory recorded as ARootIdentity: a root replaced since (a
  different directory, or a link to one) is refused. Every directory between
  the root and the file is opened without following a symbolic link, and
  created when missing, and the file itself must not be a link, so nothing
  swapped in after the root was recorded can carry the write elsewhere. On
  POSIX the walk and the write go through directory descriptors, so no name
  is looked up twice; on Windows each component is checked for a reparse
  point before the write. ARelativePath uses PathDelim. The bytes go first to
  the file's name plus ATemporarySuffix, which, like ReplaceHostFile's
  temporary, is refused when it is a link and replaced when it is a leftover
  file. }
function ReplaceHostFileBeneath(const ARoot: string;
  const ARootIdentity: THostDirectoryIdentity;
  const ARelativePath, ATemporarySuffix: string; const ABytes: TBytes;
  out AError: string): Boolean; overload;

type
  { The names host directories held, as a run of ReplaceHostFileBeneath
    calls listed them, so that writing many files into one directory lists
    it once instead of once for each file. Only a name the directory held
    spelled exactly so is answered from here, and the writes add the names
    they create; any other answer lists the directory again at the write.
    Used on POSIX, where a directory is listed to learn how it spells a
    name; Windows asks for one name at a time. }
  THostSpellingCache = class
  private type
    { sorted byte-wise }
    TNameList = array of RawByteString;
    TDirectoryNames = record
      Device, Inode: QWord;
      { the directory's last listing }
      Names: TNameList;
      { the names the writes created in it, as they sent them: a volume
        may store a name in another form (HFS+ decomposes accents), and a
        name a write created is that write's own whatever its stored
        spelling }
      Created: TNameList;
    end;
  private
    FDirectories: array of TDirectoryNames;
    FLast: Integer;
    function Find(const ADevice, AInode: QWord): Integer;
    function Place(const ADevice, AInode: QWord): Integer;
  public
    { Whether the directory ADevice/AInode held AName when it was last
      listed, or a write created AName in it. }
    function Holds(const ADevice, AInode: QWord;
      const AName: RawByteString): Boolean;
    { Records a whole listing of the directory, replacing an older one. }
    procedure Store(const ADevice, AInode: QWord;
      const ANames: array of RawByteString);
    { Records that a write created AName in the directory. }
    procedure Add(const ADevice, AInode: QWord; const AName: RawByteString);
  end;

{ As ReplaceHostFileBeneath, where each name of ARelativePath from its
  AFirstExactName-th on (counted from 0), the file's own name included, is
  written only as itself: when the name already exists, the directory it is
  in must list it spelled exactly so, byte for byte. A volume that folds
  letter case or Unicode normalisation finds an existing file or directory
  under another spelling of a name, and writing there would replace a host
  file under a name nothing wrote; such a write is refused, and AError names
  the spelling the directory holds. The directory itself is asked, at the
  write, so the rule holds on every volume without asking what kind it is.
  ASpellings, when given, keeps each directory's listing across the calls
  of one run of writes (THostSpellingCache). }
function ReplaceHostFileBeneath(const ARoot: string;
  const ARootIdentity: THostDirectoryIdentity;
  const ARelativePath, ATemporarySuffix: string;
  const AFirstExactName: Integer; const ASpellings: THostSpellingCache;
  const ABytes: TBytes; out AError: string): Boolean; overload;

{ Deletes ARelativePath under the directory ARoot and everything below it,
  following no symbolic link: a link met anywhere is removed itself, never
  its target. On POSIX every directory is opened without following a link
  and entries are removed relative to it (`unlinkat`). On Windows every
  object is opened as itself (a reparse point too) and held without delete
  sharing, so nothing on the way can be renamed or replaced; its attributes
  are read from the handle, and it is deleted through that handle. True when nothing is left, including when the path
  did not exist; False with AError otherwise. }
function RemoveHostTreeBeneath(const ARoot, ARelativePath: string;
  out AError: string): Boolean;

{ The POSIX permission bits of the file APath. False where the host has no
  POSIX modes, or the file cannot be examined. }
function TryHostFileMode(const APath: string; out AMode: Cardinal): Boolean;

{ When the regular file APath was last modified, in UTC and as precisely as
  the file system keeps it, to the microsecond a TDateTime holds.
  SysUtils.FileAge answers whole seconds, on Windows every other one; the
  Lakon lane has only that, in local time. False where APath names no regular
  file: a pipe's time changes as it is written, not when its content is
  another. }
function TryHostFileModifiedTime(const APath: string;
  out AModified: TDateTime): Boolean;

{ The system's temporary directory (SysUtils.GetTempDir(False)) as text:
  TMPDIR's bytes read as UTF-8 whatever the locale, as every file name is
  (ADR 0340), a byte that is not UTF-8 as U+FFFD. }
function HostTempDirectory: string;

{ ABytes, a path the system gave as bytes outside a file call (a
  command-line argument), as the text whose UTF-8 bytes they are, in APath:
  every file call sends that text back as those bytes, in every locale (ADR
  0340). False, with APath '', when they are not UTF-8: no text names that
  file. }
function HostPathFromBytes(const ABytes: RawByteString;
  out APath: string): Boolean;

{ The command-line argument AIndex, a path, in APath: on Linux and macOS
  HostPathFromBytes of its bytes, whatever the locale (ADR 0340); on Windows
  and WASI the argument's text, which a file call takes as it is. False, with
  APath '', when its bytes are not UTF-8. }
function ParamHostPath(const AIndex: Integer; out APath: string): Boolean;

{ '' when the working directory's name is UTF-8, so HostCurrentDirectory and
  ExpandFileName give text that names it; otherwise why a path relative to it
  has no text: its name, each byte outside a well-formed UTF-8 sequence
  written as \xHH, or why the system did not give its name. The RTL reads a
  name that is not UTF-8 with U+FFFD in place of those bytes, and one the
  system does not give (longer than the 4,096 bytes getcwd answers on Linux,
  or the directory removed) as whatever its buffer held; each names another
  directory. Windows and the WebAssembly builds read the directory's name as
  text, and there this is always ''. }
function HostWorkingDirectoryProblem: string;

{ HostWorkingDirectoryProblem with what to do about it, or '': the usage
  error a program gives before it resolves a relative path (ADR 0340) }
function HostWorkingDirectoryRefusal: string;

{ The usage error for a path argument whose bytes, ABytes, are not UTF-8:
  `[<option>] <value>`, AOption naming the option when there is one and each
  byte of the value outside UTF-8 shown as \xHH }
function HostPathNotUTF8Message(const AOption: string;
  const ABytes: RawByteString): string;

implementation

uses
  {$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}InitC,{$ENDIF}
  {$IFDEF WASI}wasiapi, wasiutil, Goccia.WASIPreopens,{$ENDIF}
  Goccia.OSErrors,
  Goccia.ProcessEncoding,
  Goccia.TextEncoding;

{ the application manifest that declares every program long-path aware
  (scripts/generate-windows-manifest.js) }
{$IFDEF MSWINDOWS}
{$R WindowsManifest.res}
{$ENDIF}

{$IFDEF MSWINDOWS}
const
  { A transient hold on a file by another process (a reader, antivirus, an
    indexer) is waited out in these steps, for at most this many. }
  SHARING_RETRY_MILLISECONDS = 50;
  SHARING_RETRY_ATTEMPTS = 40;

function IsTransientSharingError(const AError: DWORD): Boolean;
begin
  Result := (AError = ERROR_SHARING_VIOLATION) or
    (AError = ERROR_ACCESS_DENIED);
end;

const
  { FILE_INFO_BY_HANDLE_CLASS FileRenameInfoEx and its flags (winbase.h,
    Windows 10 1607 and later), missing from FPC 3.2.2's Windows unit. }
  FILE_RENAME_INFO_EX_CLASS = 22;
  FILE_RENAME_FLAG_REPLACE_IF_EXISTS = $00000001;
  FILE_RENAME_FLAG_POSIX_SEMANTICS = $00000002;
  DELETE_ACCESS = $00010000;

type
  {$PUSH}{$PACKRECORDS C}
  { FILE_RENAME_INFO with its Flags member (winbase.h). }
  TFileRenameInfoEx = record
    Flags: DWORD;
    RootDirectory: THandle;
    FileNameLength: DWORD;
    FileName: array[0..0] of WideChar;
  end;
  {$POP}
  PFileRenameInfoEx = ^TFileRenameInfoEx;

function SetFileInformationByHandle(AFile: THandle; AInformationClass: DWORD;
  AInformation: Pointer; ABufferSize: DWORD): BOOL;
  stdcall; external 'kernel32.dll' name 'SetFileInformationByHandle';

{ Renames ASource over ATarget with POSIX semantics: the name is replaced
  even while other handles have the old file open, as long as they share
  delete, which is how every reader of a replaced file opens it. Plain
  MoveFileExW refuses that with access denied until the last handle closes.
  The path is given in its verbatim \\?\ form, as the call requires a
  full path. Returns False with GetLastError set; ERROR_INVALID_PARAMETER,
  ERROR_NOT_SUPPORTED, or ERROR_INVALID_FUNCTION means the system or file
  system cannot do it (before Windows 10 1607, FAT). }
function PosixRenameReplacing(const ASource, ATarget: string): Boolean;
var
  Handle: THandle;
  Target: UnicodeString;
  Info: PFileRenameInfoEx;
  Size: SizeInt;
  LastError: DWORD;
begin
  Target := UnicodeString(StringReplace(ExpandFileName(ATarget), '/', '\',
    [rfReplaceAll]));
  if Copy(Target, 1, 4) <> '\\?\' then
  begin
    if Copy(Target, 1, 2) = '\\' then
      Target := '\\?\UNC\' + Copy(Target, 3, MaxInt)
    else
      Target := '\\?\' + Target;
  end;
  Handle := CreateFileW(PWideChar(UnicodeString(ASource)), DELETE_ACCESS,
    FILE_SHARE_READ or FILE_SHARE_WRITE or FILE_SHARE_DELETE, nil,
    OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, 0);
  if Handle = INVALID_HANDLE_VALUE then
    Exit(False);
  Size := SizeOf(TFileRenameInfoEx) + Length(Target) * SizeOf(WideChar);
  GetMem(Info, Size);
  try
    FillChar(Info^, Size, 0);
    Info^.Flags := FILE_RENAME_FLAG_REPLACE_IF_EXISTS or
      FILE_RENAME_FLAG_POSIX_SEMANTICS;
    Info^.RootDirectory := 0;
    Info^.FileNameLength := Length(Target) * SizeOf(WideChar);
    Move(PWideChar(Target)^, Info^.FileName[0],
      Length(Target) * SizeOf(WideChar));
    Result := SetFileInformationByHandle(Handle, FILE_RENAME_INFO_EX_CLASS,
      Info, DWORD(Size));
    LastError := GetLastError;
  finally
    FreeMem(Info);
    CloseHandle(Handle);
  end;
  if not Result then
    SetLastError(LastError);
end;

function IsRenameUnsupported(const AError: DWORD): Boolean;
begin
  Result := (AError = ERROR_INVALID_PARAMETER) or
    (AError = ERROR_NOT_SUPPORTED) or (AError = ERROR_INVALID_FUNCTION);
end;
{$ENDIF}

function IsAbsoluteHostPath(const APath: string): Boolean;
{$IFDEF UNIX}
begin
  { A backslash is an ordinary filename character here, so `\packages` is a
    relative path, not a rooted one. }
  Result := (Length(APath) > 0) and (APath[1] = '/');
end;
{$ELSE}
begin
  if Length(APath) = 0 then
    Exit(False);
  { A UNC path is rooted at the share. }
  if (Copy(APath, 1, 2) = '\\') or (Copy(APath, 1, 2) = '//') then
    Exit(True);
  { A leading separator with no drive is root-relative rather than fully
    qualified, but it is still rooted: it is not interpreted against the
    working directory. }
  if (APath[1] = '\') or (APath[1] = '/') then
    Exit(True);
  { `C:\x` is rooted; `C:x` is drive-*relative* — resolved against that
    drive's own working directory — so only the separator form counts. }
  Result := (Length(APath) >= 3) and
    (APath[2] = ':') and
    ((APath[3] = '\') or (APath[3] = '/')) and
    (UpCase(APath[1]) >= 'A') and (UpCase(APath[1]) <= 'Z');
end;
{$ENDIF}

{$IFDEF WASI}
function ExtractFileDir(const AFileName: string): string;
begin
  Result := SysUtils.ExtractFileDir(AFileName);
  if (Length(Result) = 2) and IsAbsoluteHostPath(Copy(AFileName, 1, 3)) and
     (Result[2] = ':') then
    Result := Copy(AFileName, 1, 3);
end;
{$ENDIF}

function FirstMalformedHostPathIndex(const APath: string): Integer; forward;

function ExpandHostFileName(const APath: string): string;
var
  SegmentStart: Integer;
begin
  { `..` would fold away the segment holding an embedded NUL or an unpaired
    surrogate, and the result would name a file the text does not. What comes
    before that segment is expanded as any path is (a Windows drive and
    separators included); the segment and the rest are kept as written, so
    each check after this one still refuses the path (ADR 0296, ADR 0372). }
  SegmentStart := FirstMalformedHostPathIndex(APath);
  if SegmentStart = 0 then
    Exit(ExpandFileName(APath));
  while (SegmentStart > 1) and
        not CharInSet(APath[SegmentStart - 1], AllowDirectorySeparators) do
  begin
    {$IFDEF MSWINDOWS}
    { a drive-relative path (`D:name`): the drive is expanded against its own
      working directory, as ExpandFileName expands `D:` }
    if (SegmentStart = 3) and (APath[2] = ':') and
       (UpCase(APath[1]) >= 'A') and (UpCase(APath[1]) <= 'Z') then
      Break;
    {$ENDIF}
    Dec(SegmentStart);
  end;
  if SegmentStart = 1 then
    Result := IncludeTrailingPathDelimiter(HostCurrentDirectory) + APath
  else
    Result := IncludeTrailingPathDelimiter(ExpandFileName(Copy(APath, 1,
      SegmentStart - 1))) + Copy(APath, SegmentStart, MaxInt);
end;

{$IFDEF MSWINDOWS}
const
  { Starts a path that Windows takes as it is written, and one that names a
    device. }
  VERBATIM_PATH_PREFIX = '\\?\';
  DEVICE_PATH_PREFIX = '\\.\';

{ True when APath starts with either prefix and has a name after it: the
  only paths that can name a volume's device as well as its root directory. }
function CanNameDevice(const APath: string): Boolean;
var
  Prefix: string;
begin
  Prefix := Copy(APath, 1, Length(VERBATIM_PATH_PREFIX));
  Result := (Length(APath) > Length(VERBATIM_PATH_PREFIX)) and
    ((Prefix = VERBATIM_PATH_PREFIX) or (Prefix = DEVICE_PATH_PREFIX));
end;
{$ENDIF}

function IsHostRootPath(const APath: string): Boolean;
begin
  {$IFDEF MSWINDOWS}
  { `\\?\Volume<GUID>\`: the one name after the prefix is the volume. }
  if CanNameDevice(APath) and
     (Pos(PathDelim, Copy(APath, Length(VERBATIM_PATH_PREFIX) + 1,
       MaxInt)) = Length(APath) - Length(VERBATIM_PATH_PREFIX)) then
    Exit(True);
  {$ENDIF}
  { The separator check keeps out a bare drive such as `C:`, which is its
    own ExtractFileDir too but names that drive's working directory. }
  Result := (APath <> '') and
    CharInSet(APath[Length(APath)], AllowDirectorySeparators) and
    (ExtractFileDir(APath) = APath);
end;

function ExcludeTrailingHostPathDelimiter(const APath: string): string;
begin
  if IsHostRootPath(APath) then
    Result := APath
  else
    Result := ExcludeTrailingPathDelimiter(APath);
end;

function HostPathHasNul(const APath: string): Boolean;
begin
  Result := Pos(#0, APath) > 0;
end;

{ One pass for both: TextSemantics' IsWellFormedUTF16 answers the surrogate
  half, but this unit does not depend on that one. }
{ the index of APath's first embedded NUL or unpaired surrogate, or 0 }
function FirstMalformedHostPathIndex(const APath: string): Integer;
const
  HIGH_SURROGATE_FIRST = $D800;
  HIGH_SURROGATE_LAST = $DBFF;
  LOW_SURROGATE_FIRST = $DC00;
  LOW_SURROGATE_LAST = $DFFF;
var
  Index, Count: Integer;
  CodeUnit, Next: Word;
begin
  Count := Length(APath);
  Index := 1;
  while Index <= Count do
  begin
    CodeUnit := Ord(APath[Index]);
    if CodeUnit = 0 then
      Exit(Index);
    if (CodeUnit >= HIGH_SURROGATE_FIRST) and (CodeUnit <= LOW_SURROGATE_LAST) then
    begin
      { a high surrogate followed by a low one is a pair }
      if (CodeUnit > HIGH_SURROGATE_LAST) or (Index = Count) then
        Exit(Index);
      Next := Ord(APath[Index + 1]);
      if (Next < LOW_SURROGATE_FIRST) or (Next > LOW_SURROGATE_LAST) then
        Exit(Index);
      Inc(Index);
    end;
    Inc(Index);
  end;
  Result := 0;
end;

function HostPathIsMalformed(const APath: string): Boolean;
begin
  Result := FirstMalformedHostPathIndex(APath) > 0;
end;

function HostPathMalformedOpenError(const AShown: string): EFOpenError;
begin
  Result := EFOpenError.CreateFmt('Unable to open file "%s": %s',
    [AShown, HOST_PATH_MALFORMED_REASON]);
end;

function HostPathMalformedCreateError(const AShown: string): EFCreateError;
begin
  Result := EFCreateError.CreateFmt('Unable to create file "%s": %s',
    [AShown, HOST_PATH_MALFORMED_REASON]);
end;

function HostCurrentDirectory: string;
var
  PendingError: Word;
begin
  PendingError := InOutRes;
  InOutRes := 0;
  Result := GetCurrentDir;
  if InOutRes <> 0 then
    Result := PathDelim;
  InOutRes := PendingError;
end;

function HostDirectoryExists(const APath: string): Boolean;
begin
  if HostPathIsMalformed(APath) then
    Exit(False);
  {$IFDEF WASI}
  { FreePascal's runtime finds nothing at the very name a directory is preopened under, with or without a delimiter
    after it, but does at that name's `/.` }
  Result := (APath <> '') and DirectoryExists(IncludeTrailingPathDelimiter(APath) + '.');
  {$ELSE}
  Result := DirectoryExists(APath);
  {$ENDIF}
end;

function HostFileExists(const APath: string): Boolean;
begin
  if HostPathIsMalformed(APath) then
    Exit(False);
  Result := FileExists(APath);
end;

function ForceHostDirectories(const ADirectory: string): Boolean;
{$IFDEF WASI}
{ SysUtils.ForceDirectories does not find a preopened directory at its own name (HostDirectoryExists), and tries to
  create it }
var
  Parent: string;
begin
  if ADirectory = '' then
    Exit(HostDirectoryExists(HostCurrentDirectory));
  if HostDirectoryExists(ADirectory) then
    Exit(True);
  Parent := ExtractFileDir(ExcludeTrailingPathDelimiter(ADirectory));
  Result := not HostPathIsMalformed(ADirectory) and (Parent <> ADirectory) and ForceHostDirectories(Parent) and
    (CreateDir(ADirectory) or HostDirectoryExists(ADirectory));
end;
{$ELSE}
var
  Attempt, I, Levels: Integer;
begin
  if HostPathIsMalformed(ADirectory) then
    Exit(False);
  if ADirectory = '' then
    Exit(DirectoryExists(HostCurrentDirectory));
  { An attempt that loses a race stops at a level a concurrent creator has
    just made, so the next attempt gets at least one level further. One
    attempt per level is therefore enough, and a real failure such as a
    missing permission still ends the loop. }
  Levels := 1;
  for I := 1 to Length(ADirectory) do
    if ADirectory[I] in AllowDirectorySeparators then
      Inc(Levels);
  for Attempt := 1 to Levels do
    if ForceDirectories(ADirectory) or DirectoryExists(ADirectory) then
      Exit(True);
  Result := False;
end;
{$ENDIF}

function HostPathIsSymlink(const APath: string): Boolean;
{$IFDEF UNIX}
var
  Info: Stat;
  ErrorOffset: Integer;
  PathBytes: TBytes;
begin
  if not TryEncodeUTF8NullTerminated(APath, PathBytes, ErrorOffset) then
    Exit(False);
  Result := (fpLStat(PAnsiChar(@PathBytes[0]), Info) = 0) and
    fpS_ISLNK(Info.st_mode);
end;
{$ELSE}
var
  Attr: LongInt;
begin
  if HostPathIsMalformed(APath) then
    Exit(False);
  Attr := FileGetAttr(APath);
  Result := (Attr <> -1) and ((Attr and faSymLink) <> 0);
end;
{$ENDIF}

function HostPathIsRegularFile(const APath: string): Boolean;
{$IFDEF UNIX}
var
  Info: Stat;
  ErrorOffset: Integer;
  PathBytes: TBytes;
begin
  Result := TryEncodeUTF8NullTerminated(APath, PathBytes, ErrorOffset) and
    (fpLStat(PAnsiChar(@PathBytes[0]), Info) = 0) and
    fpS_ISREG(Info.st_mode);
end;
{$ELSE}
var
  Attributes: LongInt;
begin
  if HostPathIsMalformed(APath) then
    Exit(False);
  Attributes := FileGetAttr(APath);
  Result := (Attributes <> -1) and
    ((Attributes and (faDirectory or faSymLink)) = 0);
end;
{$ENDIF}

function HostPathNamesRegularFile(const APath: string): Boolean;
{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
var
  Info: Stat;
begin
  if HostPathIsMalformed(APath) then
    Exit(False);
  Result := (fpStat(APath, Info) = 0) and fpS_ISREG(Info.st_mode);
end;
{$ELSE}
begin
  if HostPathIsMalformed(APath) then
    Exit(False);
  Result := FileExists(APath) and not HostDirectoryExists(APath);
end;
{$ENDIF}

function ReadHostHandleBytes(const AHandle: THandle; out ABytes: TBytes;
  out AError: string): Boolean;
var
  Size, Offset: Int64;
  Count: LongInt;
begin
  ABytes := nil;
  AError := '';
  Size := FileSeek(AHandle, Int64(0), fsFromEnd);
  if (Size < 0) or (FileSeek(AHandle, Int64(0), fsFromBeginning) <> 0) then
  begin
    AError := LastOSErrorMessage;
    Exit(False);
  end;
  SetLength(ABytes, Size);
  Offset := 0;
  while Offset < Size do
  begin
    Count := FileRead(AHandle, ABytes[Offset], Size - Offset);
    if Count < 0 then
    begin
      AError := LastOSErrorMessage;
      Exit(False);
    end;
    if Count = 0 then
    begin
      SetLength(ABytes, Offset);
      Break;
    end;
    Inc(Offset, Count);
  end;
  Result := True;
end;

{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
{ POSIX.1-2008 realpath(3). The two-argument form is used rather than the
  malloc'ing one so no libc `free` has to be bound as well; POSIX requires the
  caller's buffer to hold PATH_MAX bytes, which HOST_PATH_MAX_BYTES is (Linux's
  value — macOS and the BSDs cap lower). }
function HostRealPath(APath: PAnsiChar; AResolved: PAnsiChar): PAnsiChar;
  cdecl; external 'c' name 'realpath';
function HostFchmod(AHandle: cint; AMode: TMode): cint;
  cdecl; external 'c' name 'fchmod';
{$ENDIF}

{$IFDEF MSWINDOWS}
{ FPC 3.2.2's Windows unit stops at the pre-Vista path API, so the one call
  that follows reparse points has to be declared here. AFlags is how the
  volume is named (FinalPathOfHandle) plus FILE_NAME_NORMALIZED ($0). }
function GetFinalPathNameByHandleW(AFile: THandle; APath: PWideChar;
  APathLength, AFlags: DWORD): DWORD;
  stdcall; external 'kernel32.dll' name 'GetFinalPathNameByHandleW';

const
  { Missing from FPC 3.2.2's Windows unit for the same reason. }
  MOVEFILE_WRITE_THROUGH = $00000008;
{$ENDIF}

{$IFDEF MSWINDOWS}
{ The path GetFinalPathNameByHandleW reports for an open file, its volume
  named as AVolumeName asks. False when it reports none. }
function TryFinalPath(const AHandle: THandle; const AVolumeName: DWORD;
  out APath: string): Boolean;
var
  Buffer: array of WideChar;
  Capacity, Needed: DWORD;
  WidePath: UnicodeString;
begin
  APath := '';
  Capacity := 0;
  Needed := GetFinalPathNameByHandleW(AHandle, nil, 0, AVolumeName);
  { A buffer that is too small is answered with the length it needs, the
    terminator included; a filled one with the length without it. A file that
    is renamed in between can need more than the call before asked for. }
  while Needed > Capacity do
  begin
    Capacity := Needed;
    SetLength(Buffer, Capacity);
    Needed := GetFinalPathNameByHandleW(AHandle, @Buffer[0], Capacity,
      AVolumeName);
  end;
  if Needed = 0 then
    Exit(False);
  SetString(WidePath, PWideChar(@Buffer[0]), Integer(Needed));
  APath := string(WidePath);
  Result := True;
end;

{ The path of an open file, every link on the way to it resolved. Its volume
  is named by the first of these it has:

  - a drive letter, a folder it is mounted in, or a share, without the
    `\\?\` (or `\\?\UNC\`) that Windows puts before it;
  - its GUID, which Windows writes in braces, `\\?\Volume<GUID>\<path>`;
  - its device, `\\?\GLOBALROOT\Device\<name>\<path>`, for a file system that
    Windows' list of volumes does not hold.

  The last two keep the prefix: without it they name nothing, and with it
  every file call opens them. The form depends on the volume alone, so the
  paths of a file and of a directory above it compare. '' when the file has
  no path. }
function FinalPathOfHandle(const AHandle: THandle): string;
const
  VOLUME_NAME_DOS = $0;
  VOLUME_NAME_GUID = $1;
  VOLUME_NAME_NT = $2;
  VERBATIM_UNC_PATH_PREFIX = '\\?\UNC\';
  DEVICE_NAMESPACE_ROOT = '\\?\GLOBALROOT';
begin
  if TryFinalPath(AHandle, VOLUME_NAME_DOS, Result) then
  begin
    if Copy(Result, 1, Length(VERBATIM_UNC_PATH_PREFIX)) =
       VERBATIM_UNC_PATH_PREFIX then
      Result := '\\' + Copy(Result, Length(VERBATIM_UNC_PATH_PREFIX) + 1, MaxInt)
    else if Copy(Result, 1, Length(VERBATIM_PATH_PREFIX)) = VERBATIM_PATH_PREFIX then
      Result := Copy(Result, Length(VERBATIM_PATH_PREFIX) + 1, MaxInt);
  end
  else if not TryFinalPath(AHandle, VOLUME_NAME_GUID, Result) and
     TryFinalPath(AHandle, VOLUME_NAME_NT, Result) then
    Result := DEVICE_NAMESPACE_ROOT + Result;
end;

{ Opens APath for its metadata alone: zero desired access needs no read
  rights, so an unreadable file still canonicalizes, and every share mode is
  granted so the probe never blocks whoever else has the file open.
  FILE_FLAG_BACKUP_SEMANTICS is what lets a directory be opened at all. }
function OpenForMetadata(const APath: string): THandle;
begin
  Result := CreateFileW(PWideChar(UnicodeString(APath)), 0,
    FILE_SHARE_READ or FILE_SHARE_WRITE or FILE_SHARE_DELETE, nil,
    OPEN_EXISTING, FILE_FLAG_BACKUP_SEMANTICS, 0);
end;

function OpenPinnedHostFile(const APath: string; out AHandle: THandle;
  out AFinalPath: string): Boolean;
var
  WidePath: UnicodeString;
begin
  AFinalPath := '';
  if HostPathIsMalformed(APath) then
  begin
    AHandle := INVALID_HANDLE_VALUE;
    Exit(False);
  end;
  WidePath := UnicodeString(APath);
  { FILE_SHARE_READ only: the platform loader may read the file while it is
    pinned, but nobody may write, rename, or delete it, which also keeps
    every directory on its path from being renamed. }
  AHandle := CreateFileW(PWideChar(WidePath), GENERIC_READ, FILE_SHARE_READ,
    nil, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, 0);
  if AHandle = INVALID_HANDLE_VALUE then
    Exit(False);
  AFinalPath := FinalPathOfHandle(AHandle);
  if AFinalPath = '' then
  begin
    CloseHandle(AHandle);
    AHandle := INVALID_HANDLE_VALUE;
    Exit(False);
  end;
  Result := True;
end;

procedure ClosePinnedHostFile(const AHandle: THandle);
begin
  if AHandle <> INVALID_HANDLE_VALUE then
    CloseHandle(AHandle);
end;
{$ENDIF}

{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
const
  NOT_A_REGULAR_FILE = 'not a regular file';
  SYMBOLIC_LINK = 'a symbolic link';

{ Reads every byte of AHandle, opened for reading without waiting, when it
  is a regular file: exactly the size the file had when it was opened, so a
  file that grows meanwhile is copied as it was and one that ends sooner is
  a failure. Closes AHandle. }
function ReadOpenedRegularFile(const AHandle: cint; out ABytes: TBytes;
  out AError: string): TRegularHostFileRead;
var
  Info: Stat;
  Offset: SizeInt;
  Count: TSsize;
begin
  ABytes := nil;
  AError := '';
  Result := rhfFailed;
  try
    if fpFStat(AHandle, Info) <> 0 then
    begin
      AError := SysErrorMessage(fpgeterrno);
      Exit;
    end;
    if not fpS_ISREG(Info.st_mode) then
    begin
      AError := NOT_A_REGULAR_FILE;
      Exit(rhfNotRegularFile);
    end;
    SetLength(ABytes, Info.st_size);
    Offset := 0;
    while Offset < Length(ABytes) do
    begin
      Count := fpRead(AHandle, ABytes[Offset], Length(ABytes) - Offset);
      if (Count < 0) and (fpgeterrno = ESysEINTR) then
        Continue;
      if Count <= 0 then
      begin
        if Count < 0 then
          AError := SysErrorMessage(fpgeterrno)
        else
          AError := 'the file shrank while it was read';
        ABytes := nil;
        Exit;
      end;
      Inc(Offset, Count);
    end;
    Result := rhfRead;
  finally
    fpClose(AHandle);
  end;
end;

{ Why an open of a name without following a link failed, with AErrorNumber
  the open's error. When the open looked up one name in a held directory
  (AOneName), ELOOP, and EMLINK on FreeBSD, say that name is a link.
  Otherwise APathBytes, the name's path, is looked at without opening it: a
  socket does not open at all, and is still something that is not a regular
  file. }
function OpenFailure(const AErrorNumber: cint; const AOneName: Boolean;
  const APathBytes: TBytes; out AError: string): TRegularHostFileRead;
var
  Info: Stat;
begin
  AError := SysErrorMessage(AErrorNumber);
  Result := rhfFailed;
  if AOneName and ((AErrorNumber = ESysELOOP) or
     (AErrorNumber = ESysEMLINK)) then
  begin
    AError := SYMBOLIC_LINK;
    Exit(rhfLink);
  end;
  if (Length(APathBytes) > 0) and
     (fpLStat(PAnsiChar(@APathBytes[0]), Info) = 0) then
    if fpS_ISLNK(Info.st_mode) then
    begin
      AError := SYMBOLIC_LINK;
      Result := rhfLink;
    end
    else if not fpS_ISREG(Info.st_mode) then
    begin
      AError := NOT_A_REGULAR_FILE;
      Result := rhfNotRegularFile;
    end;
end;
{$IFEND}

function ReadRegularHostFileBytes(const APath: string; out ABytes: TBytes;
  out AError: string): TRegularHostFileRead;
{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
var
  Handle: cint;
  PathBytes: TBytes;
  ErrorOffset: Integer;
begin
  ABytes := nil;
  AError := '';
  Result := rhfFailed;
  if HostPathIsMalformed(APath) then
  begin
    AError := HOST_PATH_MALFORMED_REASON;
    Exit;
  end;
  { By its UTF-8 bytes, so the name opened is the one ListHostDirectory
    listed and the one write-back writes, whatever the locale. }
  if not TryEncodeUTF8NullTerminated(APath, PathBytes, ErrorOffset) then
  begin
    AError := 'the path has an unpaired surrogate';
    Exit;
  end;
  Handle := fpOpen(PAnsiChar(@PathBytes[0]),
    O_RDONLY or O_NONBLOCK or HOST_O_NOFOLLOW or HOST_O_CLOEXEC);
  if Handle < 0 then
    Exit(OpenFailure(fpgeterrno, False, PathBytes, AError));
  Result := ReadOpenedRegularFile(Handle, ABytes, AError);
end;
{$ELSE}
{$IFDEF MSWINDOWS}
var
  Attributes: LongInt;
{$ENDIF}
begin
  ABytes := nil;
  AError := '';
  Result := rhfFailed;
  if HostPathIsMalformed(APath) then
  begin
    AError := HOST_PATH_MALFORMED_REASON;
    Exit;
  end;
  {$IFDEF MSWINDOWS}
  Attributes := FileGetAttr(APath);
  if Attributes = -1 then
  begin
    AError := SysErrorMessage(GetLastOSError);
    Exit;
  end;
  if (Attributes and faSymLink) <> 0 then
  begin
    AError := 'a symbolic link';
    Exit(rhfLink);
  end;
  if (Attributes and faDirectory) <> 0 then
  begin
    AError := 'not a regular file';
    Exit(rhfNotRegularFile);
  end;
  {$ELSE}
  { The Lakon/WASI filesystem has directories and regular files only. }
  if HostDirectoryExists(APath) then
  begin
    AError := 'not a regular file';
    Exit(rhfNotRegularFile);
  end;
  {$ENDIF}
  try
    ABytes := ReadFileBytes(APath);
  except
    on E: Exception do
    begin
      ABytes := nil;
      AError := E.Message;
      Exit;
    end;
  end;
  Result := rhfRead;
end;
{$ENDIF}

function HostRealPathFromBytes(const ABytes: TBytes;
  out ARealPath: string): THostRealPathKind;
var
  ErrorOffset: Integer;
begin
  ARealPath := '';
  { A path the host handed back is bytes, and the host does not promise they
    are UTF-8. A name this process cannot represent is one it cannot compare
    either, so it never becomes a lossy string; and since the host did hand
    it back, the path exists. }
  if (Length(ABytes) = 0) or
     not TryDecodeUTF8(ABytes, ARealPath, ErrorOffset) then
  begin
    ARealPath := '';
    Exit(hrpUnrepresentable);
  end;
  Result := hrpResolved;
end;

{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
function HostRealPathKindOfError(const AErrorNumber: LongInt): THostRealPathKind;
begin
  { ENOENT: a component, or the link a component names, does not exist.
    ENOTDIR: a component used as a directory is not one. Neither leaves
    anything to open, so the path may be judged by an existing ancestor.
    Every other error says the host could not finish, not that nothing is
    there: EACCES, ELOOP, EIO, ENOMEM, and ENAMETOOLONG, which has an answer
    of its own because a write that goes one name at a time is not held to
    it. }
  if (AErrorNumber = ESysENOENT) or (AErrorNumber = ESysENOTDIR) then
    Result := hrpMissing
  else if AErrorNumber = ESysENAMETOOLONG then
    Result := hrpTooLong
  else
    Result := hrpUnresolved;
end;
{$IFEND}

function ResolveHostRealPath(const APath: string;
  out ARealPath: string): THostRealPathKind;
{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
const
  HOST_PATH_MAX_BYTES = 4096;
var
  Buffer: array[0..HOST_PATH_MAX_BYTES - 1] of AnsiChar;
  PathBytes, ResolvedBytes: TBytes;
  ErrorOffset, Length_: Integer;
begin
  ARealPath := '';
  { No host file has an empty name, or one with an unpaired surrogate in
    it, which has no UTF-8 bytes. A name with an embedded NUL names nothing
    either, but `realpath` and every other host call read it only up to the
    NUL, so the file before it is what a call would reach: such a path is
    never judged by its spelling. }
  if APath = '' then
    Exit(hrpMissing);
  if HostPathHasNul(APath) then
    Exit(hrpUnresolved);
  if not TryEncodeUTF8NullTerminated(APath, PathBytes, ErrorOffset) then
    Exit(hrpMissing);
  FillChar(Buffer[0], SizeOf(Buffer), 0);
  if HostRealPath(PAnsiChar(@PathBytes[0]), @Buffer[0]) = nil then
    Exit(HostRealPathKindOfError(fpgetCerrno));
  Length_ := 0;
  while (Length_ < SizeOf(Buffer)) and (Buffer[Length_] <> #0) do
    Inc(Length_);
  { realpath writes at most PATH_MAX bytes with the NUL; an answer that
    fills the buffer was not written as POSIX promises, and is not read. }
  if Length_ = SizeOf(Buffer) then
    Exit(hrpUnresolved);
  SetLength(ResolvedBytes, Length_);
  if Length_ > 0 then
    Move(Buffer[0], ResolvedBytes[0], Length_);
  Result := HostRealPathFromBytes(ResolvedBytes, ARealPath);
end;
{$ELSE}
{$IFDEF MSWINDOWS}
var
  Handle: THandle;
begin
  ARealPath := '';
  if APath = '' then
    Exit(hrpMissing);
  { As on POSIX: a host call reads a name only up to an embedded NUL. }
  if HostPathHasNul(APath) then
    Exit(hrpUnresolved);
  { As on POSIX, a name with an unpaired surrogate names nothing, although
    NTFS would open one: every host file call refuses it (HostPathIsMalformed),
    so the path is judged as one that is not there. }
  if HostPathIsMalformed(APath) then
    Exit(hrpMissing);
  { `\\?\Volume<GUID>` names the volume's device and only
    `\\?\Volume<GUID>\` its root directory, which is what a caller that
    walks up from a path in it means, so a path that can name a device is
    first asked for as a directory. }
  Handle := INVALID_HANDLE_VALUE;
  if CanNameDevice(APath) and (APath[Length(APath)] <> PathDelim) then
    Handle := OpenForMetadata(APath + PathDelim);
  if Handle = INVALID_HANDLE_VALUE then
    Handle := OpenForMetadata(APath);
  { A probe that cannot open the path is read as a path that is not there. }
  if Handle = INVALID_HANDLE_VALUE then
    Exit(hrpMissing);
  try
    ARealPath := FinalPathOfHandle(Handle);
    if ARealPath = '' then
    begin
      { Something on a disk is somewhere, and the host would open it. A
        device such as NUL or a pipe is in no directory that a spelling
        could hide. }
      if GetFileType(Handle) = FILE_TYPE_DISK then
        Exit(hrpUnresolved);
      Exit(hrpMissing);
    end;
  finally
    CloseHandle(Handle);
  end;
  Result := hrpResolved;
end;
{$ELSE}
begin
  { No canonicalization on this lane. Callers fall back to their lexical check;
    see the interface comment. }
  ARealPath := '';
  Result := hrpUnavailable;
end;
{$ENDIF}
{$ENDIF}

function HostRealPathIsUnknown(const AKind: THostRealPathKind): Boolean;
begin
  Result := not (AKind in [hrpResolved, hrpMissing, hrpUnavailable]);
end;

function CanonicalHostPath(const APath: string): string;
begin
  if ResolveHostRealPath(APath, Result) <> hrpResolved then
    Result := '';
end;

function TryEncodeWellFormedHostPath(const APath: string;
  out AUTF8Bytes: TBytes): Boolean;
var
  ErrorOffset: Integer;
begin
  if Pos(#0, APath) > 0 then
    Exit(False);
  Result := TryEncodeUTF8(APath, AUTF8Bytes, ErrorOffset);
end;

{$IFDEF MSWINDOWS}
type
  TRtlAreLongPathsEnabled = function: ByteBool; stdcall;

const
  { MAX_PATH counts the terminating NUL }
  WINDOWS_MAX_PATH = 260;
{$ENDIF}

function HostLongPathsEnabled: Boolean;
{$IFDEF MSWINDOWS}
var
  Probe: TRtlAreLongPathsEnabled;
begin
  { absent before Windows 10 1607, which has no long paths for a program; it reads a flag the process set at start }
  Probe := TRtlAreLongPathsEnabled(GetProcAddress(GetModuleHandle('ntdll.dll'), 'RtlAreLongPathsEnabled'));
  Result := Assigned(Probe) and Probe();
end;
{$ELSE}
begin
  Result := True;
end;
{$ENDIF}

function HostPathLengthLimit: Integer;
begin
  Result := 0;
  {$IFDEF MSWINDOWS}
  if not HostLongPathsEnabled then
    Result := WINDOWS_MAX_PATH;
  {$ENDIF}
end;

function PathLengthProblem(const APath: string; const ALimit: Integer): string;
begin
  Result := '';
  { appended rather than formatted: Format passes a string argument through
    the system code page }
  if (ALimit > 0) and (Length(APath) >= ALimit) then
  begin
    Result := APath + ' is ' + IntToStr(Length(APath)) + ' characters long; ' +
      'this system takes paths of at most ' + IntToStr(ALimit - 1) + ' characters';
    {$IFDEF MSWINDOWS}
    Result := Result + ' unless long paths are enabled (the LongPathsEnabled policy)';
    {$ENDIF}
  end;
end;

function HostPathIsWellFormed(const APath: string): Boolean;
begin
  Result := not HostPathIsMalformed(APath);
end;

function HostPathSurvivesEncoding(const APath: string): Boolean;
{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
var
  UTF8Bytes: TBytes;
  Encoded: RawByteString;
  Index: SizeInt;
begin
  if not TryEncodeWellFormedHostPath(APath, UTF8Bytes) then
    Exit(False);
  Encoded := ToSingleByteFileSystemEncodedFileName(APath);
  if Length(Encoded) <> Length(UTF8Bytes) then
    Exit(False);
  for Index := 0 to Length(UTF8Bytes) - 1 do
    if Byte(Encoded[Index + 1]) <> UTF8Bytes[Index] then
      Exit(False);
  Result := True;
end;
{$ELSE}
begin
  Result := HostPathIsWellFormed(APath);
end;
{$IFEND}

function HostPathSurvivesCodePage(const APath: string): Boolean;
{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
var
  Encoded: RawByteString;
  Decoded: UnicodeString;
begin
  if not HostPathIsWellFormed(APath) then
    Exit(False);
  Encoded := ToSingleByteFileSystemEncodedFileName(APath);
  Decoded := UnicodeString(Encoded);
  Result := Decoded = APath;
end;
{$ELSE}
begin
  Result := HostPathIsWellFormed(APath);
end;
{$IFEND}

function HostPathRefusal(const APath, AResolvedPath: string): string;
const
  NOT_IN_ENCODING = 'the host would be sent other bytes for the path than ' +
    'its UTF-8';
begin
  if not HostPathIsWellFormed(APath) or
     not HostPathIsWellFormed(AResolvedPath) then
    Exit(HOST_PATH_MALFORMED_REASON);
  if not HostPathSurvivesEncoding(AResolvedPath) then
    Exit(NOT_IN_ENCODING);
  Result := '';
end;

function HostPathCodePageRefusal(const APath, AResolvedPath: string): string;
const
  NOT_IN_CODE_PAGE = 'the path has a character that the file-system code ' +
    'page cannot spell';
begin
  if not HostPathIsWellFormed(APath) or
     not HostPathIsWellFormed(AResolvedPath) then
    Exit(HOST_PATH_MALFORMED_REASON);
  if not HostPathSurvivesCodePage(AResolvedPath) then
    Exit(NOT_IN_CODE_PAGE);
  Result := '';
end;

function HostPathFromUTF8Bytes(const ABytes: RawByteString): string;
var
  Bytes: TBytes;
begin
  Result := '';
  if ABytes = '' then
    Exit;
  SetLength(Bytes, Length(ABytes));
  Move(ABytes[1], Bytes[0], Length(ABytes));
  { One reading of the host's bytes for both: '' unless hrpResolved. }
  HostRealPathFromBytes(Bytes, Result);
end;

const
  { The first room ListHostDirectory makes for entries; it doubles from
    there. }
  HOST_DIRECTORY_INITIAL_CAPACITY = 16;
  HEX_DIGITS_PER_BYTE = 2;

{ ABytes as text for a message: each well-formed UTF-8 sequence as its
  character, each other byte as \xHH. }
function HostNameBytesForMessage(const ABytes: TBytes): string;
var
  Start, ErrorOffset, PrefixError: Integer;
  Rest: TBytes;
  Text: string;
begin
  Result := '';
  Start := 0;
  while Start < Length(ABytes) do
  begin
    Rest := Copy(ABytes, Start, Length(ABytes) - Start);
    if TryDecodeUTF8(Rest, Text, ErrorOffset) then
      Exit(Result + Text);
    if (ErrorOffset > 0) and TryDecodeUTF8(Copy(Rest, 0, ErrorOffset), Text,
       PrefixError) then
      Result := Result + Text;
    Result := Result + '\x' + IntToHex(Rest[ErrorOffset], HEX_DIGITS_PER_BYTE);
    Inc(Start, ErrorOffset + 1);
  end;
end;

function MatchesExtension(const AName: string; const AExtensions: array of string): Boolean;
var
  Ext: string;
  I: Integer;
begin
  Ext := ExtractFileExt(AName);
  for I := Low(AExtensions) to High(AExtensions) do
    if Ext = AExtensions[I] then
      Exit(True);
  Result := False;
end;

function MatchesExcludedDirectory(const AName: string;
  const AExcludedDirectoryNames: array of string): Boolean;
var
  I: Integer;
begin
  for I := Low(AExcludedDirectoryNames) to High(AExcludedDirectoryNames) do
    if AName = AExcludedDirectoryNames[I] then
      Exit(True);
  Result := False;
end;

function FindAllFilesExcludingDirectories(const ADirectory: string;
  const AFileExtensions: array of string;
  const AExcludedDirectoryNames: array of string): TStringList;
var
  SearchRec: TSearchRec;
  Files: TStringList;
  SubdirFiles: TStringList;
  Dir: string;
begin
  Files := TStringList.Create;
  Dir := ExcludeTrailingPathDelimiter(ADirectory);

  if FindFirst(Dir + PathDelim + '*', faAnyFile, SearchRec) = 0 then
  begin
    repeat
      if (SearchRec.Attr and faDirectory) = faDirectory then
      begin
        if (SearchRec.Name <> '.') and (SearchRec.Name <> '..') and
           (not MatchesExcludedDirectory(SearchRec.Name,
              AExcludedDirectoryNames)) then
        begin
          SubdirFiles := FindAllFilesExcludingDirectories(
            Dir + PathDelim + SearchRec.Name, AFileExtensions,
            AExcludedDirectoryNames);
          try
            Files.AddStrings(SubdirFiles);
          finally
            SubdirFiles.Free;
          end;
        end;
      end
      else if MatchesExtension(SearchRec.Name, AFileExtensions) and
              HostPathNamesRegularFile(Dir + PathDelim + SearchRec.Name) then
        Files.Add(Dir + PathDelim + SearchRec.Name);
    until FindNext(SearchRec) <> 0;
  end;
  FindClose(SearchRec);
  Files.Sort;
  Result := Files;
end;

function FindAllFiles(const ADirectory: string; const AFileExtensions: array of string): TStringList;
var
  NoExclusions: array[0..0] of string;
begin
  { An empty open array literal is not spellable here, so a single entry no
    directory name can equal stands in for "exclude nothing". }
  NoExclusions[0] := '';
  Result := FindAllFilesExcludingDirectories(ADirectory, AFileExtensions,
    NoExclusions);
end;

function FindAllFiles(const ADirectory: string; const AFileExtension: string): TStringList;
var
  // A named array rather than the bracket-constructor argument:
  // context-typed constructor arguments refuse OVERLOAD resolution
  // under Lakon (its documented minimal-overload boundary), and the
  // explicit form is identical native code.
  Extensions: array[0..0] of string;
begin
  Extensions[0] := AFileExtension;
  Result := FindAllFiles(ADirectory, Extensions);
end;

function VerifyReplacementBytes(const AHandle: THandle;
  const AExpected: TBytes; out AError: string): Boolean;
var
  Actual: TBytes;
begin
  Result := ReadHostHandleBytes(AHandle, Actual, AError);
  if not Result then
    Exit;
  Result := Length(Actual) = Length(AExpected);
  if Result and (Length(Actual) > 0) then
    Result := CompareMem(@Actual[0], @AExpected[0], Length(Actual));
  if not Result then
    AError := 'temporary file read-back differs from the replacement bytes';
end;

function ReplaceHostFile(const APath, ATemporaryPath: string;
  const ABytes: TBytes; const APermissions: Cardinal;
  const AVerifyBytes, AExactPermissions: Boolean;
  out AError: string): Boolean; overload;
{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
var
  TemporaryBytes, PathBytes: TBytes;
  ErrorOffset: Integer;
  Handle, OpenFlags: cint;
  Offset: SizeInt;
  Written: TSsize;
  Created: Boolean;
begin
  Result := False;
  AError := '';
  Created := False;
  if HostPathIsMalformed(ATemporaryPath) or HostPathIsMalformed(APath) then
  begin
    AError := HOST_PATH_MALFORMED_REASON;
    Exit;
  end;
  if not TryEncodeUTF8NullTerminated(ATemporaryPath, TemporaryBytes,
       ErrorOffset) or
     not TryEncodeUTF8NullTerminated(APath, PathBytes, ErrorOffset) then
  begin
    AError := 'path cannot be encoded for the host';
    Exit;
  end;
  if HostPathIsSymlink(ATemporaryPath) then
  begin
    AError := ATemporaryPath + ' is a symlink';
    Exit;
  end;
  if FileExists(ATemporaryPath) then
    DeleteFile(ATemporaryPath);

  OpenFlags := O_WRONLY or O_CREAT or O_EXCL;
  if AVerifyBytes then
    OpenFlags := O_RDWR or O_CREAT or O_EXCL;
  Handle := fpOpen(PAnsiChar(@TemporaryBytes[0]), OpenFlags, APermissions);
  if Handle < 0 then
  begin
    AError := SysErrorMessage(fpgeterrno);
    Exit;
  end;
  Created := True;
  try
    Offset := 0;
    while Offset < Length(ABytes) do
    begin
      Written := fpWrite(Handle, ABytes[Offset], Length(ABytes) - Offset);
      if Written < 0 then
      begin
        if fpgeterrno = ESysEINTR then
          Continue;
        AError := SysErrorMessage(fpgeterrno);
        Break;
      end;
      Inc(Offset, Written);
    end;
    // On disk before the rename makes it the file, or a crash can leave the
    // replaced name holding an empty file.
    if (AError = '') and AExactPermissions and
       (HostFchmod(Handle, APermissions) <> 0) then
      AError := SysErrorMessage(fpgeterrno);
    if (AError = '') and not FileFlush(Handle) then
      AError := SysErrorMessage(fpgeterrno);
    if (AError = '') and AVerifyBytes then
      VerifyReplacementBytes(Handle, ABytes, AError);
  finally
    if fpClose(Handle) <> 0 then
      if AError = '' then
        AError := SysErrorMessage(fpgeterrno);
  end;

  if AError = '' then
  begin
    if fpRename(PAnsiChar(@TemporaryBytes[0]), PAnsiChar(@PathBytes[0])) = 0 then
      Result := True
    else
      AError := SysErrorMessage(fpgeterrno);
  end;
  if Created and not Result then
    fpUnlink(PAnsiChar(@TemporaryBytes[0]));
end;
{$ELSEIF DEFINED(MSWINDOWS)}
var
  Handle: THandle;
  Offset: SizeInt;
  Written, LastError, Access: DWORD;
  Attempt: Integer;
  PosixRename: Boolean;
begin
  Result := False;
  AError := '';
  if HostPathIsMalformed(ATemporaryPath) or HostPathIsMalformed(APath) then
  begin
    AError := HOST_PATH_MALFORMED_REASON;
    Exit;
  end;
  if HostPathIsSymlink(ATemporaryPath) then
  begin
    AError := ATemporaryPath + ' is a symlink';
    Exit;
  end;
  if FileExists(ATemporaryPath) then
    DeleteFile(ATemporaryPath);

  { CREATE_NEW fails on any existing name, a reparse point included, so the
    write cannot be redirected between the check above and this open. }
  Access := GENERIC_WRITE;
  if AVerifyBytes then
    Access := Access or GENERIC_READ;
  Handle := CreateFileW(PWideChar(ATemporaryPath), Access, 0, nil,
    CREATE_NEW, FILE_ATTRIBUTE_NORMAL, 0);
  if Handle = INVALID_HANDLE_VALUE then
  begin
    AError := SysErrorMessage(GetLastError);
    Exit;
  end;
  try
    Offset := 0;
    while Offset < Length(ABytes) do
    begin
      if not WriteFile(Handle, ABytes[Offset], Length(ABytes) - Offset,
           Written, nil) then
      begin
        AError := SysErrorMessage(GetLastError);
        Break;
      end;
      Inc(Offset, Written);
    end;
    if (AError = '') and not FileFlush(Handle) then
      AError := SysErrorMessage(GetLastError);
    if (AError = '') and AVerifyBytes then
      VerifyReplacementBytes(Handle, ABytes, AError);
  finally
    CloseHandle(Handle);
  end;

  if AError = '' then
  begin
    { A POSIX-semantics rename replaces the name even while readers have
      the old file open (they share delete); where the system cannot do
      that, MoveFileExW. Either is retried briefly on a transient hold. }
    PosixRename := True;
    Attempt := 0;
    repeat
      if PosixRename then
      begin
        if PosixRenameReplacing(ATemporaryPath, APath) then
        begin
          Result := True;
          Break;
        end;
        LastError := GetLastError;
        if IsRenameUnsupported(LastError) then
        begin
          PosixRename := False;
          Continue;
        end;
      end
      else
      begin
        if MoveFileExW(PWideChar(ATemporaryPath), PWideChar(APath),
             MOVEFILE_REPLACE_EXISTING or MOVEFILE_WRITE_THROUGH) then
        begin
          Result := True;
          Break;
        end;
        LastError := GetLastError;
      end;
      if not IsTransientSharingError(LastError) or
         (Attempt >= SHARING_RETRY_ATTEMPTS) then
      begin
        AError := SysErrorMessage(LastError);
        Break;
      end;
      Inc(Attempt);
      SysUtils.Sleep(SHARING_RETRY_MILLISECONDS);
    until False;
  end;
  if not Result then
    DeleteFile(ATemporaryPath);
end;
{$ELSE}
{ The Lakon/WASI lane's filesystem is the virtual one, with no symbolic links
  and a rename that replaces. }
var
  Stream: TFileStream;
begin
  Result := False;
  AError := '';
  if HostPathIsMalformed(ATemporaryPath) or HostPathIsMalformed(APath) then
  begin
    AError := HOST_PATH_MALFORMED_REASON;
    Exit;
  end;
  try
    Stream := TFileStream.Create(ATemporaryPath, fmCreate);
    try
      if Length(ABytes) > 0 then
        Stream.WriteBuffer(ABytes[0], Length(ABytes));
      if AVerifyBytes and not VerifyReplacementBytes(Stream.Handle, ABytes, AError) then
        raise EReadError.Create(AError);
    finally
      Stream.Free;
    end;
    Result := RenameFile(ATemporaryPath, APath);
    if not Result then
      AError := 'rename failed';
  except
    on E: Exception do
      AError := E.Message;
  end;
  if not Result then
    DeleteFile(ATemporaryPath);
end;
{$ENDIF}

function ReplaceHostFile(const APath, ATemporaryPath: string;
  const ABytes: TBytes; const APermissions: Cardinal;
  out AError: string): Boolean; overload;
begin
  Result := ReplaceHostFile(APath, ATemporaryPath, ABytes, APermissions,
    False, False, AError);
end;

function ReplaceHostFile(const APath, ATemporaryPath: string;
  const ABytes: TBytes; out AError: string): Boolean;
const
  DEFAULT_FILE_PERMISSIONS = &666;
begin
  Result := ReplaceHostFile(APath, ATemporaryPath, ABytes,
    DEFAULT_FILE_PERMISSIONS, AError);
end;

const
  STREAM_READ_CHUNK_BYTES = 65536;
  { poll(2)'s POLLNVAL, the same bit on Linux and the BSDs }
  POLL_INVALID_DESCRIPTOR = $0020;
  MAX_SINGLE_READ_BYTES = $40000000;
  MAX_FILE_READ_BYTES = Int64(High(SizeInt)) - STREAM_READ_CHUNK_BYTES;

function ReadHandleSlice(const AHandle: THandle; var ABuffer;
  const ACount: Integer; const APath: string): Integer;
var
  ErrorCode: Integer;
  {$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
  PollDescriptor: TPollFd;
  {$IFEND}
begin
  repeat
    Result := FileRead(AHandle, ABuffer, ACount);
    if Result >= 0 then
      Exit;
    ErrorCode := LastOSErrorCode;
    {$IFDEF MSWINDOWS}
    if (ErrorCode = ERROR_BROKEN_PIPE) or (ErrorCode = ERROR_HANDLE_EOF) then
      Exit(0);
    {$ENDIF}
    {$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
    if ErrorCode = ESysEINTR then
      Continue;
    if (ErrorCode = ESysEAGAIN) or (ErrorCode = ESysEWOULDBLOCK) then
    begin
      PollDescriptor.fd := cint(AHandle);
      PollDescriptor.events := POLLIN;
      PollDescriptor.revents := 0;
      if FpPoll(@PollDescriptor, 1, -1) < 0 then
      begin
        ErrorCode := LastOSErrorCode;
        if ErrorCode = ESysEINTR then
          Continue;
        raise EReadError.CreateFmt('Unable to read file "%s": %s',
          [APath, OSErrorMessage(ErrorCode)]);
      end;
      { a descriptor poll cannot wait on would wake it again at once }
      if (PollDescriptor.revents and POLL_INVALID_DESCRIPTOR) <> 0 then
        raise EReadError.CreateFmt('Unable to read file "%s": %s',
          [APath, OSErrorMessage(ESysEBADF)]);
      Continue;
    end;
    {$IFEND}
    raise EReadError.CreateFmt('Unable to read file "%s": %s',
      [APath, OSErrorMessage(ErrorCode)]);
  until False;
end;

function ReadHandleBytesChunked(const AHandle: THandle; const APath: string;
  const AMaxBytes: Int64; out ABytes: TBytes;
  out AExceededLimit: Boolean): Boolean;
var
  Chunk: array[0..STREAM_READ_CHUNK_BYTES - 1] of Byte;
  Total, Capacity, NewCapacity: Int64;
  Want, BytesRead: Integer;
begin
  ABytes := nil;
  AExceededLimit := False;
  Total := 0;
  Capacity := 0;
  repeat
    if AMaxBytes >= 0 then
    begin
      if AMaxBytes - Total >= STREAM_READ_CHUNK_BYTES then
        Want := STREAM_READ_CHUNK_BYTES
      else
        Want := Integer(AMaxBytes - Total) + 1;
    end
    else
      Want := STREAM_READ_CHUNK_BYTES;

    BytesRead := ReadHandleSlice(AHandle, Chunk[0], Want, APath);
    if BytesRead = 0 then
      Break;

    if (AMaxBytes >= 0) and (BytesRead > AMaxBytes - Total) then
    begin
      ABytes := nil;
      AExceededLimit := True;
      Exit(False);
    end;

    if BytesRead > MAX_FILE_READ_BYTES - Total then
    begin
      ABytes := nil;
      raise EReadError.CreateFmt('Unable to read file "%s": file is too large',
        [APath]);
    end;

    if Total + BytesRead > Capacity then
    begin
      if Capacity = 0 then
        NewCapacity := STREAM_READ_CHUNK_BYTES
      else if Capacity > MAX_FILE_READ_BYTES div 2 then
        NewCapacity := MAX_FILE_READ_BYTES
      else
        NewCapacity := Capacity * 2;
      if NewCapacity < Total + BytesRead then
        NewCapacity := Total + BytesRead;
      if NewCapacity > MAX_FILE_READ_BYTES then
        NewCapacity := MAX_FILE_READ_BYTES;
      if (AMaxBytes >= 0) and (NewCapacity > AMaxBytes) then
        NewCapacity := AMaxBytes;
      SetLength(ABytes, SizeInt(NewCapacity));
      Capacity := NewCapacity;
    end;

    Move(Chunk[0], ABytes[SizeInt(Total)], BytesRead);
    Inc(Total, BytesRead);
  until False;

  SetLength(ABytes, SizeInt(Total));
  Result := True;
end;

function ReadStreamHandleBytes(const AHandle: THandle; const APath: string;
  const AMaxBytes: Int64; out ABytes: TBytes;
  out AExceededLimit: Boolean): Boolean;
var
  KnownSize, Total, Remaining: Int64;
  HasKnownSize: Boolean;
  Want, BytesRead: Integer;
  {$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
  Info: Stat;
  CurrentPosition: Int64;
  {$ELSE}
  StartPosition, EndPosition: Int64;
  {$IFEND}
begin
  ABytes := nil;
  AExceededLimit := False;
  HasKnownSize := False;
  KnownSize := 0;

  {$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
  if fpFStat(cint(AHandle), Info) = 0 then
  begin
    if fpS_ISDIR(Info.st_mode) then
      raise EReadError.CreateFmt('Unable to read file "%s": %s',
        [APath, SysErrorMessage(ESysEISDIR)]);
    if fpS_ISREG(Info.st_mode) and (Info.st_size > 0) then
    begin
      { what is left from the handle's position: a handle already read
        from, or placed past the end, has less than the file's size to give,
        and one at or past the end is read in chunks (to the end it has now) }
      CurrentPosition := FileSeek(AHandle, Int64(0), fsFromCurrent);
      if CurrentPosition < 0 then
        KnownSize := Info.st_size
      else
        KnownSize := Info.st_size - CurrentPosition;
      HasKnownSize := KnownSize > 0;
    end;
  end;
  {$ELSE}
  StartPosition := -1;
  {$IFDEF MSWINDOWS}
  { only a disk file has a size: SetFilePointer is not meant for a pipe or a
    console, and may not fail on one }
  if GetFileType(AHandle) = FILE_TYPE_DISK then
  {$ENDIF}
    StartPosition := FileSeek(AHandle, Int64(0), fsFromCurrent);
  if StartPosition >= 0 then
  begin
    EndPosition := FileSeek(AHandle, Int64(0), fsFromEnd);
    if FileSeek(AHandle, StartPosition, fsFromBeginning) <> StartPosition then
      raise EReadError.CreateFmt('Unable to read file "%s": %s',
        [APath, OSErrorMessage(LastOSErrorCode)]);
    if EndPosition >= StartPosition then
    begin
      KnownSize := EndPosition - StartPosition;
      if KnownSize = 0 then
        Exit(True);
      HasKnownSize := True;
    end;
  end;
  {$IFEND}

  if not HasKnownSize then
    Exit(ReadHandleBytesChunked(AHandle, APath, AMaxBytes, ABytes,
      AExceededLimit));

  if (AMaxBytes >= 0) and (KnownSize > AMaxBytes) then
  begin
    AExceededLimit := True;
    Exit(False);
  end;
  if KnownSize > MAX_FILE_READ_BYTES then
    raise EReadError.CreateFmt('Unable to read file "%s": file is too large',
      [APath]);

  SetLength(ABytes, SizeInt(KnownSize));
  Total := 0;
  while Total < KnownSize do
  begin
    Remaining := KnownSize - Total;
    if Remaining > MAX_SINGLE_READ_BYTES then
      Want := MAX_SINGLE_READ_BYTES
    else
      Want := Integer(Remaining);
    BytesRead := ReadHandleSlice(AHandle, ABytes[SizeInt(Total)], Want, APath);
    if BytesRead = 0 then
    begin
      SetLength(ABytes, SizeInt(Total));
      Exit(True);
    end;
    Inc(Total, BytesRead);
  end;
  Result := True;
end;

function ReadFileBytes(const APath: string): TBytes;
var
  Stream: TFileStream;
  ExceededLimit: Boolean;
begin
  if HostPathIsMalformed(APath) then
    raise HostPathMalformedOpenError(APath);
  if HostDirectoryExists(APath) then
    raise EReadError.CreateFmt('Unable to read file "%s": Is a directory',
      [APath]);
  // The Lakon/WASI file lane ignores share flags on its single-process lane.
  {$IFDEF LAKON}
  Stream := TFileStream.Create(APath, fmOpenRead);
  {$ELSE}
  Stream := TFileStream.Create(APath, fmOpenRead or fmShareDenyWrite);
  {$ENDIF}
  try
    ReadStreamHandleBytes(Stream.Handle, APath, -1, Result, ExceededLimit);
  finally
    Stream.Free;
  end;
end;

function ReadUTF8FileText(const APath: string): string;
var
  Bytes: TBytes;
  ErrorOffset: Integer;
begin
  Bytes := ReadFileBytes(APath);
  CheckTextLength(Length(Bytes) div UTF8_BYTES_PER_CODE_UNIT);
  if not TryDecodeUTF8(Bytes, Result, ErrorOffset) then
    raise EConvertError.CreateFmt('Invalid UTF-8 at byte %d in file "%s"',
      [ErrorOffset, APath]);
end;

procedure WriteUTF8FileText(const APath, AText: string);
var
  Bytes: TBytes;
  ErrorOffset: Integer;
  Stream: TFileStream;
begin
  if HostPathIsMalformed(APath) then
    raise HostPathMalformedCreateError(APath);
  if not TryEncodeUTF8(AText, Bytes, ErrorOffset) then
    raise EConvertError.CreateFmt(
      'Cannot encode lone UTF-16 surrogate at code-unit %d in file "%s"',
      [ErrorOffset, APath]);
  Stream := TFileStream.Create(APath, fmCreate);
  try
    if Length(Bytes) > 0 then
      Stream.WriteBuffer(Bytes[0], Length(Bytes));
  finally
    Stream.Free;
  end;
end;


{ ── Writes beneath a recorded directory ─────────────────────────── }

const
  BENEATH_DIRECTORY_MODE = $1FF;
  BENEATH_FILE_MODE = $1B6;

{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
{ POSIX.1-2008 *at() calls, so each step is relative to a descriptor the
  walk already holds. `openat` is variadic in its mode, which only O_CREAT
  reads. }
function HostOpenAt(ADirectory: cint; APath: PAnsiChar; AFlags: cint): cint;
  cdecl; varargs; external 'c' name 'openat';
function HostMkdirAt(ADirectory: cint; APath: PAnsiChar;
  AMode: TMode): cint; cdecl; external 'c' name 'mkdirat';
function HostRenameAt(AFromDirectory: cint; AFrom: PAnsiChar;
  AToDirectory: cint; ATo: PAnsiChar): cint; cdecl;
  external 'c' name 'renameat';
function HostUnlinkAt(ADirectory: cint; APath: PAnsiChar;
  AFlags: cint): cint; cdecl; external 'c' name 'unlinkat';
{$ENDIF}

{ ── Spellings a run of writes has listed ────────────────────────── }

{ Byte order of two names, as the C library's strcmp orders them. }
function CompareNameBytes(const A, B: RawByteString): Integer;
var
  Shorter: SizeInt;
begin
  Shorter := Length(A);
  if Length(B) < Shorter then
    Shorter := Length(B);
  Result := 0;
  if Shorter > 0 then
    Result := CompareByte(A[1], B[1], Shorter);
  if Result = 0 then
    Result := Length(A) - Length(B);
end;

function THostSpellingCache.Find(const ADevice, AInode: QWord): Integer;
var
  I: Integer;
begin
  { a run of writes goes directory by directory, so the last one asked is
    the likely one }
  if (FLast < Length(FDirectories)) and
     (FDirectories[FLast].Device = ADevice) and
     (FDirectories[FLast].Inode = AInode) then
    Exit(FLast);
  for I := 0 to High(FDirectories) do
    if (FDirectories[I].Device = ADevice) and
       (FDirectories[I].Inode = AInode) then
    begin
      FLast := I;
      Exit(I);
    end;
  Result := -1;
end;

{ Whether the sorted list ANames holds AName; AIndex is where it is, or
  where it would go. }
function IndexOfName(const ANames: array of RawByteString;
  const AName: RawByteString; out AIndex: Integer): Boolean;
var
  Low, High, Middle, Order: Integer;
begin
  Low := 0;
  High := Length(ANames) - 1;
  while Low <= High do
  begin
    Middle := Low + (High - Low) div 2;
    Order := CompareNameBytes(ANames[Middle], AName);
    if Order = 0 then
    begin
      AIndex := Middle;
      Exit(True);
    end;
    if Order < 0 then
      Low := Middle + 1
    else
      High := Middle - 1;
  end;
  AIndex := Low;
  Result := False;
end;

function THostSpellingCache.Place(const ADevice, AInode: QWord): Integer;
begin
  Result := Find(ADevice, AInode);
  if Result >= 0 then
    Exit;
  Result := Length(FDirectories);
  SetLength(FDirectories, Result + 1);
  FDirectories[Result].Device := ADevice;
  FDirectories[Result].Inode := AInode;
  FLast := Result;
end;

function THostSpellingCache.Holds(const ADevice, AInode: QWord;
  const AName: RawByteString): Boolean;
var
  Directory, Index: Integer;
begin
  Directory := Find(ADevice, AInode);
  Result := (Directory >= 0) and
    (IndexOfName(FDirectories[Directory].Names, AName, Index) or
     IndexOfName(FDirectories[Directory].Created, AName, Index));
end;

procedure THostSpellingCache.Store(const ADevice, AInode: QWord;
  const ANames: array of RawByteString);

  procedure Sort(var ANames: TNameList; ALow, AHigh: Integer);
  var
    I, J: Integer;
    Pivot, Swap: RawByteString;
  begin
    while ALow < AHigh do
    begin
      Pivot := ANames[ALow + (AHigh - ALow) div 2];
      I := ALow;
      J := AHigh;
      repeat
        while CompareNameBytes(ANames[I], Pivot) < 0 do
          Inc(I);
        while CompareNameBytes(ANames[J], Pivot) > 0 do
          Dec(J);
        if I <= J then
        begin
          Swap := ANames[I];
          ANames[I] := ANames[J];
          ANames[J] := Swap;
          Inc(I);
          Dec(J);
        end;
      until I > J;
      { the smaller side recursively, the larger in the loop }
      if J - ALow < AHigh - I then
      begin
        Sort(ANames, ALow, J);
        ALow := I;
      end
      else
      begin
        Sort(ANames, I, AHigh);
        AHigh := J;
      end;
    end;
  end;

var
  Directory, I: Integer;
begin
  Directory := Place(ADevice, AInode);
  SetLength(FDirectories[Directory].Names, Length(ANames));
  for I := 0 to High(ANames) do
    FDirectories[Directory].Names[I] := ANames[I];
  if Length(ANames) > 1 then
    Sort(FDirectories[Directory].Names, 0, High(ANames));
end;

procedure THostSpellingCache.Add(const ADevice, AInode: QWord;
  const AName: RawByteString);
var
  Directory, Index, Count: Integer;
begin
  Directory := Place(ADevice, AInode);
  if IndexOfName(FDirectories[Directory].Created, AName, Index) then
    Exit;
  Count := Length(FDirectories[Directory].Created);
  SetLength(FDirectories[Directory].Created, Count + 1);
  { the references move up a slot as they are, without counting them again;
    the slot left behind is cleared before it takes the new name }
  if Index < Count then
  begin
    Move(FDirectories[Directory].Created[Index],
      FDirectories[Directory].Created[Index + 1],
      (Count - Index) * SizeOf(RawByteString));
    Pointer(FDirectories[Directory].Created[Index]) := nil;
  end;
  FDirectories[Directory].Created[Index] := AName;
end;

{ ── Directories held while they are read ────────────────────────── }

{ True when AName is one name: not empty, not `.` or `..`, and without a
  separator, so a lookup of it in a held directory stays in that
  directory. }
function IsSingleHostName(const AName: string): Boolean;
var
  I: Integer;
begin
  if (AName = '') or (AName = '.') or (AName = '..') then
    Exit(False);
  for I := 1 to Length(AName) do
    if (AName[I] = '/') or (AName[I] = PathDelim) then
      Exit(False);
  Result := True;
end;

{ Why a write to the name AName is refused when the directory it goes to
  holds it as AHeld, another spelling that the directory's volume does not
  tell apart from it (different letter case, or another Unicode
  normalisation). AHeld is '' when the spelling could not be read. }
function HostSpellingProblem(const AName, AHeld: string): string;
begin
  if AHeld = '' then
    Result := 'the host directory already has ' + AName +
      ' under another spelling, which its volume does not tell apart'
  else
    Result := 'the host directory already has ' + AHeld +
      ', which its volume does not tell apart from ' + AName;
end;

{ Why a directory could not be asked how it spells AName. }
function SpellingUnreadable(const AName, AError: string): string;
begin
  Result := 'the host directory could not be listed to check how it ' +
    'spells ' + AName + ' (' + AError + ')';
end;

{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
{ The C library's directory streams, opened on a descriptor the caller holds
  (POSIX.1-2008 fdopendir), so a listing reads the directory that descriptor
  is and looks no name up again. FPC's own directory stream has another
  layout on each host, and on Linux it is not the C library's, so entries
  are read at the offsets of each host's struct dirent: glibc's dirent64
  (readdir64), and the 64-bit-inode structs of macOS (whose x86_64 symbols
  carry $INODE64) and of FreeBSD 12 and later. Each starts with its 64-bit
  inode number. }
const
  {$IF DEFINED(LINUX)}
  DIRENT_TYPE_OFFSET = 18;
  DIRENT_NAME_OFFSET = 19;
  {$ELSEIF DEFINED(DARWIN)}
  DIRENT_TYPE_OFFSET = 20;
  DIRENT_NAME_OFFSET = 21;
  {$ELSEIF DEFINED(FREEBSD)}
  DIRENT_TYPE_OFFSET = 18;
  DIRENT_NAME_OFFSET = 24;
  {$ELSE}
    {$ERROR Declare this host's struct dirent offsets in Goccia.FileUtils}
  {$IFEND}
  { d_type, the same on all three hosts: DT_UNKNOWN, DT_DIR, DT_REG and
    DT_LNK; every other value is a FIFO, a device, a socket or a whiteout. }
  DIRENT_UNKNOWN = 0;
  DIRENT_DIRECTORY = 4;
  DIRENT_REGULAR_FILE = 8;
  DIRENT_LINK = 10;

function HostFdOpenDir(ADescriptor: cint): Pointer; cdecl;
  external 'c' name
  {$IF DEFINED(DARWIN) AND DEFINED(CPUX86_64)}'fdopendir$INODE64'
  {$ELSE}'fdopendir'{$IFEND};
function HostReadDir(AStream: Pointer): PByte; cdecl;
  external 'c' name
  {$IF DEFINED(LINUX)}'readdir64'
  {$ELSEIF DEFINED(DARWIN) AND DEFINED(CPUX86_64)}'readdir$INODE64'
  {$ELSE}'readdir'{$IFEND};
procedure HostRewindDir(AStream: Pointer); cdecl;
  external 'c' name
  {$IF DEFINED(DARWIN) AND DEFINED(CPUX86_64)}'rewinddir$INODE64'
  {$ELSE}'rewinddir'{$IFEND};
function HostCloseDir(AStream: Pointer): cint; cdecl;
  external 'c' name 'closedir';

{ A stream over the directory ADescriptor is, from its start. ADescriptor
  stays open, and is not moved: the stream reads a duplicate. False, with
  AError, when no stream could be made. }
function OpenHeldStream(const ADescriptor: cint; out AStream: Pointer;
  out AError: string): Boolean;
var
  Duplicate: cint;
begin
  AStream := nil;
  AError := '';
  Duplicate := fpDup(ADescriptor);
  if Duplicate < 0 then
  begin
    AError := SysErrorMessage(fpgeterrno);
    Exit(False);
  end;
  { dup does not carry close-on-exec over, so the duplicate gets it as every
    other descriptor here does }
  if fpFcntl(Duplicate, F_SETFD, HOST_FD_CLOEXEC) < 0 then
  begin
    AError := SysErrorMessage(fpgeterrno);
    fpClose(Duplicate);
    Exit(False);
  end;
  AStream := HostFdOpenDir(Duplicate);
  if AStream = nil then
  begin
    AError := SysErrorMessage(fpgetCerrno);
    fpClose(Duplicate);
    Exit(False);
  end;
  { the duplicate shares the held descriptor's offset, which an earlier
    listing of it left at the end }
  HostRewindDir(AStream);
  Result := True;
end;

{ The stream's next entry other than `.` and `..`, nil at the end. False,
  with AError, when the host failed to read further: readdir answers nil at
  the end and on an error alike, and only errno tells them apart. The entry
  is valid until the next call. }
function NextHeldEntry(const AStream: Pointer; out AEntry: PByte;
  out AError: string): Boolean;
var
  Name: PAnsiChar;
  ErrorNumber: cint;
begin
  AError := '';
  repeat
    fpsetCerrno(0);
    AEntry := HostReadDir(AStream);
    if AEntry = nil then
    begin
      ErrorNumber := fpgetCerrno;
      if ErrorNumber <> 0 then
      begin
        AError := SysErrorMessage(ErrorNumber);
        Exit(False);
      end;
      Exit(True);
    end;
    Name := PAnsiChar(AEntry + DIRENT_NAME_OFFSET);
  until not ((Name[0] = '.') and ((Name[1] = #0) or
    ((Name[1] = '.') and (Name[2] = #0))));
  Result := True;
end;

function HeldEntryName(const AEntry: PByte): PAnsiChar; inline;
begin
  Result := PAnsiChar(AEntry + DIRENT_NAME_OFFSET);
end;

function HeldEntryInode(const AEntry: PByte): QWord; inline;
begin
  Result := PQWord(AEntry)^;
end;

{ The bytes of the C string AName. }
function NameBytesOf(const AName: PAnsiChar): TBytes;
var
  NameLength: Integer;
begin
  NameLength := StrLen(AName);
  SetLength(Result, NameLength);
  if NameLength > 0 then
    Move(AName^, Result[0], NameLength);
end;

{ The kind of the entry AName of the held directory whose path is
  ADirectoryPath, by its d_type, or for a host that gave none, by a look at
  its path that does not follow a link at it. }
function HeldEntryKind(const AType: Byte; const ADirectoryPath: string;
  const AName: PAnsiChar): THostEntryKind;
var
  PathBytes: TBytes;
  ErrorOffset, PrefixLength, NameLength: Integer;
  Info: Stat;
begin
  case AType of
    DIRENT_DIRECTORY:
      Exit(hekDirectory);
    DIRENT_REGULAR_FILE:
      Exit(hekRegularFile);
    DIRENT_LINK:
      Exit(hekLink);
    DIRENT_UNKNOWN:
      ;
  else
    Exit(hekOther);
  end;
  Result := hekUnknown;
  if not TryEncodeUTF8NullTerminated(
     IncludeTrailingPathDelimiter(ADirectoryPath), PathBytes, ErrorOffset) then
    Exit;
  { the directory's bytes without their terminating NUL }
  PrefixLength := Length(PathBytes) - 1;
  NameLength := StrLen(AName);
  SetLength(PathBytes, PrefixLength + NameLength + 1);
  Move(AName^, PathBytes[PrefixLength], NameLength + 1);
  if fpLStat(PAnsiChar(@PathBytes[0]), Info) <> 0 then
    Exit;
  if fpS_ISLNK(Info.st_mode) then
    Result := hekLink
  else if fpS_ISDIR(Info.st_mode) then
    Result := hekDirectory
  else if fpS_ISREG(Info.st_mode) then
    Result := hekRegularFile
  else
    Result := hekOther;
end;

{ Opens the directory AName names relative to ADirectory (HOST_AT_FDCWD for
  a path) without following a link at it. AOneName says AName is one name
  in a held directory, where ELOOP (EMLINK on FreeBSD) can only mean a link
  at it. macOS and Linux answer ENOTDIR for a link opened as a directory,
  and a whole path's ELOOP can be a loop among its ancestors, so otherwise
  APath is looked at without following its last name to tell a link apart.
  That look only names the refusal: nothing is opened by it. }
function OpenDirectoryAt(const ADirectory: cint; const AName, APath: string;
  const AOneName: Boolean; out AHold: THostDirectoryHold;
  out AError: string): THostDirectoryOpen;
var
  NameBytes, PathBytes: TBytes;
  ErrorOffset: Integer;
  Descriptor, ErrorNumber: cint;
  Info: Stat;
begin
  AHold.Path := APath;
  AHold.Descriptor := -1;
  AError := '';
  if not TryEncodeUTF8NullTerminated(AName, NameBytes, ErrorOffset) then
  begin
    AError := HOST_PATH_MALFORMED_REASON;
    Exit(hdoFailed);
  end;
  Descriptor := HostOpenAt(ADirectory, PAnsiChar(@NameBytes[0]),
    O_RDONLY or HOST_O_DIRECTORY or HOST_O_NOFOLLOW or HOST_O_CLOEXEC);
  if Descriptor < 0 then
  begin
    ErrorNumber := fpgetCerrno;
    AError := SysErrorMessage(ErrorNumber);
    if AOneName and ((ErrorNumber = ESysELOOP) or
       (ErrorNumber = ESysEMLINK)) then
    begin
      AError := SYMBOLIC_LINK;
      Exit(hdoLink);
    end;
    if TryEncodeUTF8NullTerminated(ExcludeTrailingHostPathDelimiter(APath),
       PathBytes, ErrorOffset) and
       (fpLStat(PAnsiChar(@PathBytes[0]), Info) = 0) and
       fpS_ISLNK(Info.st_mode) then
    begin
      AError := SYMBOLIC_LINK;
      Exit(hdoLink);
    end;
    Exit(hdoFailed);
  end;
  AHold.Descriptor := Descriptor;
  Result := hdoOpened;
end;

function OpenHostDirectory(const APath: string; out AHold: THostDirectoryHold;
  out AError: string): THostDirectoryOpen;
begin
  Result := OpenDirectoryAt(HOST_AT_FDCWD,
    ExcludeTrailingHostPathDelimiter(APath), APath, False, AHold, AError);
end;

function OpenHostDirectoryBeneath(const AParent: THostDirectoryHold;
  const AName: string; out AHold: THostDirectoryHold;
  out AError: string): THostDirectoryOpen;
begin
  if not IsSingleHostName(AName) then
  begin
    AHold.Path := AParent.Path;
    AHold.Descriptor := -1;
    AError := 'not a single name';
    Exit(hdoFailed);
  end;
  Result := OpenDirectoryAt(AParent.Descriptor, AName,
    IncludeTrailingPathDelimiter(AParent.Path) + AName, True, AHold, AError);
end;

procedure CloseHostDirectory(var AHold: THostDirectoryHold);
begin
  if AHold.Descriptor >= 0 then
    fpClose(AHold.Descriptor);
  AHold.Descriptor := -1;
end;

function ListHeldHostDirectory(const AHold: THostDirectoryHold;
  out AEntries: THostDirectoryEntries; out AError: string): Boolean;
var
  Stream: Pointer;
  Entry: PByte;
  NameBytes: TBytes;
  Count, ErrorOffset: Integer;
begin
  AEntries := nil;
  if not OpenHeldStream(AHold.Descriptor, Stream, AError) then
    Exit(False);
  Count := 0;
  try
    repeat
      if not NextHeldEntry(Stream, Entry, AError) then
      begin
        AEntries := nil;
        Exit(False);
      end;
      if Entry = nil then
        Break;
      NameBytes := NameBytesOf(HeldEntryName(Entry));
      if Count = Length(AEntries) then
        SetLength(AEntries, Count * 2 + HOST_DIRECTORY_INITIAL_CAPACITY);
      AEntries[Count].HasText := TryDecodeUTF8(NameBytes, AEntries[Count].Name,
        ErrorOffset);
      if not AEntries[Count].HasText then
        AEntries[Count].Name := HostNameBytesForMessage(NameBytes);
      AEntries[Count].Kind := HeldEntryKind(Entry[DIRENT_TYPE_OFFSET],
        AHold.Path, HeldEntryName(Entry));
      Inc(Count);
    until False;
  finally
    HostCloseDir(Stream);
  end;
  SetLength(AEntries, Count);
  Result := True;
end;

function ReadRegularHostFileBytesBeneath(const AParent: THostDirectoryHold;
  const AName: string; out ABytes: TBytes;
  out AError: string): TRegularHostFileRead;
var
  NameBytes, PathBytes: TBytes;
  ErrorOffset: Integer;
  Handle, ErrorNumber: cint;
begin
  ABytes := nil;
  AError := '';
  if not IsSingleHostName(AName) then
  begin
    AError := 'not a single name';
    Exit(rhfFailed);
  end;
  if not TryEncodeUTF8NullTerminated(AName, NameBytes, ErrorOffset) then
  begin
    AError := HOST_PATH_MALFORMED_REASON;
    Exit(rhfFailed);
  end;
  Handle := HostOpenAt(AParent.Descriptor, PAnsiChar(@NameBytes[0]),
    O_RDONLY or O_NONBLOCK or HOST_O_NOFOLLOW or HOST_O_CLOEXEC);
  if Handle < 0 then
  begin
    ErrorNumber := fpgetCerrno;
    if not TryEncodeUTF8NullTerminated(
       IncludeTrailingPathDelimiter(AParent.Path) + AName, PathBytes,
       ErrorOffset) then
      PathBytes := nil;
    Exit(OpenFailure(ErrorNumber, True, PathBytes, AError));
  end;
  Result := ReadOpenedRegularFile(Handle, ABytes, AError);
end;

{ The device and inode of the open directory ADirectory, for
  THostSpellingCache. }
function HeldDirectoryKey(const ADirectory: cint; out ADevice,
  AInode: QWord): Boolean;
var
  Info: Stat;
begin
  Result := fpFStat(ADirectory, Info) = 0;
  ADevice := QWord(Info.st_dev);
  AInode := QWord(Info.st_ino);
end;

{ Records in ASpellings that a write created the name ANameBytes (with its
  terminating NUL) in the open directory ADirectory. }
procedure SpellingCreated(const ASpellings: THostSpellingCache;
  const ADirectory: cint; const ANameBytes: TBytes);
var
  Device, Inode: QWord;
  Name: RawByteString;
begin
  if (ASpellings = nil) or not HeldDirectoryKey(ADirectory, Device, Inode) then
    Exit;
  SetString(Name, PAnsiChar(@ANameBytes[0]), Length(ANameBytes) - 1);
  ASpellings.Add(Device, Inode, Name);
end;

{ '' when the held directory ADirectory lists AName spelled exactly so, byte
  for byte; else why AName, which a lookup in ADirectory found as the entry
  whose inode is AInode, is not written. ASpellings, when given, answers a
  name an earlier listing of the directory held exactly, and keeps the
  listing this makes otherwise. }
function HeldSpellingProblem(const ADirectory: cint; const AName: string;
  const AInode: QWord; const ASpellings: THostSpellingCache): string;
var
  NameBytes: TBytes;
  ErrorOffset, Count: Integer;
  Stream: Pointer;
  Entry: PByte;
  Held, Error: string;
  Name: RawByteString;
  Names: array of RawByteString;
  Device, Inode: QWord;
  Keyed, Found: Boolean;
begin
  if not TryEncodeUTF8NullTerminated(AName, NameBytes, ErrorOffset) then
    Exit(HOST_PATH_MALFORMED_REASON);
  Keyed := (ASpellings <> nil) and
    HeldDirectoryKey(ADirectory, Device, Inode);
  if Keyed then
  begin
    SetString(Name, PAnsiChar(@NameBytes[0]), Length(NameBytes) - 1);
    if ASpellings.Holds(Device, Inode, Name) then
      Exit('');
  end;
  if not OpenHeldStream(ADirectory, Stream, Error) then
    Exit(SpellingUnreadable(AName, Error));
  Held := '';
  Found := False;
  Names := nil;
  Count := 0;
  try
    repeat
      if not NextHeldEntry(Stream, Entry, Error) then
        Exit(SpellingUnreadable(AName, Error));
      if Entry = nil then
        Break;
      if StrComp(HeldEntryName(Entry), PAnsiChar(@NameBytes[0])) = 0 then
      begin
        Found := True;
        { without a cache to fill, the rest of the listing is not needed }
        if not Keyed then
          Exit('');
      end
      else if (Held = '') and (HeldEntryInode(Entry) = AInode) and
         not TryDecodeUTF8(NameBytesOf(HeldEntryName(Entry)), Held,
         ErrorOffset) then
        Held := HostNameBytesForMessage(NameBytesOf(HeldEntryName(Entry)));
      if Keyed then
      begin
        if Count = Length(Names) then
          SetLength(Names, Count * 2 + HOST_DIRECTORY_INITIAL_CAPACITY);
        Names[Count] := HeldEntryName(Entry);
        Inc(Count);
      end;
    until False;
  finally
    HostCloseDir(Stream);
  end;
  if Keyed then
  begin
    SetLength(Names, Count);
    ASpellings.Store(Device, Inode, Names);
  end;
  if Found then
    Exit('');
  Result := HostSpellingProblem(AName, Held);
end;
{$ELSEIF DEFINED(MSWINDOWS)}
const
  { CreateFileW flags (winbase.h), and FILE_LIST_DIRECTORY or
    FILE_READ_ATTRIBUTES. }
  HELD_INVALID_FILE_ATTRIBUTES = DWORD($FFFFFFFF);
  HELD_OPEN_REPARSE_POINT = $00200000;
  HELD_BACKUP_SEMANTICS = $02000000;
  HELD_DIRECTORY_ACCESS = $00000001 or $00000080;

{ True when AFinalPath, a final path an open handle reported, names an
  entry directly in the directory whose final path is AParentFinalPath. }
function DirectlyInHeldDirectory(const AFinalPath,
  AParentFinalPath: string): Boolean;
begin
  Result := (AFinalPath <> '') and (ExcludeTrailingPathDelimiter(
    ExtractFileDir(AFinalPath)) = AParentFinalPath);
end;

{ Opens APath as a held directory. With AParentFinalPath given, the
  directory opened must lie directly in that directory: one reached through
  a junction or other reparse point on the way is refused as a link. }
function OpenHeldDirectoryPath(const APath, AParentFinalPath: string;
  out AHold: THostDirectoryHold; out AError: string): THostDirectoryOpen;
var
  Handle: THandle;
  Information: BY_HANDLE_FILE_INFORMATION;
  FinalPath: string;
begin
  AHold.Path := APath;
  AHold.Handle := INVALID_HANDLE_VALUE;
  AHold.FinalPath := '';
  AError := '';
  if HostPathIsMalformed(APath) then
  begin
    AError := HOST_PATH_MALFORMED_REASON;
    Exit(hdoFailed);
  end;
  { Without FILE_SHARE_DELETE: while the handle is held, nobody can rename
    or delete the directory. That does not stop its contents being changed,
    so what is opened below it is checked against its final path. }
  Handle := CreateFileW(PWideChar(UnicodeString(
    ExcludeTrailingHostPathDelimiter(APath))), HELD_DIRECTORY_ACCESS,
    FILE_SHARE_READ or FILE_SHARE_WRITE, nil, OPEN_EXISTING,
    HELD_BACKUP_SEMANTICS or HELD_OPEN_REPARSE_POINT, 0);
  if Handle = INVALID_HANDLE_VALUE then
  begin
    AError := SysErrorMessage(GetLastError);
    Exit(hdoFailed);
  end;
  if not GetFileInformationByHandle(Handle, Information) then
  begin
    AError := SysErrorMessage(GetLastError);
    CloseHandle(Handle);
    Exit(hdoFailed);
  end;
  if (Information.dwFileAttributes and FILE_ATTRIBUTE_REPARSE_POINT) <> 0 then
  begin
    CloseHandle(Handle);
    AError := 'a symbolic link';
    Exit(hdoLink);
  end;
  if (Information.dwFileAttributes and FILE_ATTRIBUTE_DIRECTORY) = 0 then
  begin
    CloseHandle(Handle);
    AError := 'not a directory';
    Exit(hdoFailed);
  end;
  FinalPath := ExcludeTrailingPathDelimiter(FinalPathOfHandle(Handle));
  if FinalPath = '' then
  begin
    CloseHandle(Handle);
    AError := 'the system did not report where the directory is';
    Exit(hdoFailed);
  end;
  if (AParentFinalPath <> '') and
     not DirectlyInHeldDirectory(FinalPath, AParentFinalPath) then
  begin
    CloseHandle(Handle);
    AError := 'a symbolic link';
    Exit(hdoLink);
  end;
  AHold.Handle := Handle;
  AHold.FinalPath := FinalPath;
  Result := hdoOpened;
end;

function OpenHostDirectory(const APath: string; out AHold: THostDirectoryHold;
  out AError: string): THostDirectoryOpen;
begin
  Result := OpenHeldDirectoryPath(APath, '', AHold, AError);
end;

function OpenHostDirectoryBeneath(const AParent: THostDirectoryHold;
  const AName: string; out AHold: THostDirectoryHold;
  out AError: string): THostDirectoryOpen;
begin
  if not IsSingleHostName(AName) then
  begin
    AHold.Path := AParent.Path;
    AHold.Handle := INVALID_HANDLE_VALUE;
    AHold.FinalPath := '';
    AError := 'not a single name';
    Exit(hdoFailed);
  end;
  Result := OpenHeldDirectoryPath(IncludeTrailingPathDelimiter(AParent.Path) +
    AName, AParent.FinalPath, AHold, AError);
end;

procedure CloseHostDirectory(var AHold: THostDirectoryHold);
begin
  if AHold.Handle <> INVALID_HANDLE_VALUE then
    CloseHandle(AHold.Handle);
  AHold.Handle := INVALID_HANDLE_VALUE;
end;

function ReadRegularHostFileBytesBeneath(const AParent: THostDirectoryHold;
  const AName: string; out ABytes: TBytes;
  out AError: string): TRegularHostFileRead;
var
  Path: string;
  Handle: THandle;
  Information: BY_HANDLE_FILE_INFORMATION;
  Attributes: DWORD;
begin
  ABytes := nil;
  AError := '';
  if not IsSingleHostName(AName) or HostPathIsMalformed(AName) then
  begin
    AError := HOST_PATH_MALFORMED_REASON;
    Exit(rhfFailed);
  end;
  Path := IncludeTrailingPathDelimiter(AParent.Path) + AName;
  { The file object itself, a reparse point as itself: what is checked is
    what is read. }
  Handle := CreateFileW(PWideChar(UnicodeString(Path)), GENERIC_READ,
    FILE_SHARE_READ or FILE_SHARE_WRITE or FILE_SHARE_DELETE, nil,
    OPEN_EXISTING, HELD_OPEN_REPARSE_POINT, 0);
  if Handle = INVALID_HANDLE_VALUE then
  begin
    AError := SysErrorMessage(GetLastError);
    Attributes := GetFileAttributesW(PWideChar(UnicodeString(Path)));
    if Attributes = HELD_INVALID_FILE_ATTRIBUTES then
      Exit(rhfFailed);
    if (Attributes and FILE_ATTRIBUTE_REPARSE_POINT) <> 0 then
    begin
      AError := 'a symbolic link';
      Exit(rhfLink);
    end;
    if (Attributes and FILE_ATTRIBUTE_DIRECTORY) <> 0 then
    begin
      AError := 'not a regular file';
      Exit(rhfNotRegularFile);
    end;
    Exit(rhfFailed);
  end;
  try
    if not GetFileInformationByHandle(Handle, Information) then
    begin
      AError := SysErrorMessage(GetLastError);
      Exit(rhfFailed);
    end;
    if (Information.dwFileAttributes and FILE_ATTRIBUTE_REPARSE_POINT) <> 0 then
    begin
      AError := 'a symbolic link';
      Exit(rhfLink);
    end;
    if (Information.dwFileAttributes and FILE_ATTRIBUTE_DIRECTORY) <> 0 then
    begin
      AError := 'not a regular file';
      Exit(rhfNotRegularFile);
    end;
    { The file must lie directly in the held directory: one reached through
      a junction put in on the way is refused, not read. }
    if not DirectlyInHeldDirectory(FinalPathOfHandle(Handle),
       AParent.FinalPath) then
    begin
      AError := 'a symbolic link';
      Exit(rhfLink);
    end;
    if not ReadHostHandleBytes(Handle, ABytes, AError) then
      Exit(rhfFailed);
    Result := rhfRead;
  finally
    CloseHandle(Handle);
  end;
end;
{$ELSE}
function OpenHostDirectory(const APath: string; out AHold: THostDirectoryHold;
  out AError: string): THostDirectoryOpen;
begin
  AHold.Path := APath;
  AError := '';
  if HostDirectoryExists(APath) then
    Exit(hdoOpened);
  AError := 'not a directory';
  Result := hdoFailed;
end;

function OpenHostDirectoryBeneath(const AParent: THostDirectoryHold;
  const AName: string; out AHold: THostDirectoryHold;
  out AError: string): THostDirectoryOpen;
begin
  if not IsSingleHostName(AName) then
  begin
    AHold.Path := AParent.Path;
    AError := 'not a single name';
    Exit(hdoFailed);
  end;
  Result := OpenHostDirectory(IncludeTrailingPathDelimiter(AParent.Path) +
    AName, AHold, AError);
end;

procedure CloseHostDirectory(var AHold: THostDirectoryHold);
begin
end;

function ReadRegularHostFileBytesBeneath(const AParent: THostDirectoryHold;
  const AName: string; out ABytes: TBytes;
  out AError: string): TRegularHostFileRead;
begin
  if not IsSingleHostName(AName) then
  begin
    ABytes := nil;
    AError := 'not a single name';
    Exit(rhfFailed);
  end;
  Result := ReadRegularHostFileBytes(IncludeTrailingPathDelimiter(
    AParent.Path) + AName, ABytes, AError);
end;
{$IFEND}

{$IF NOT DEFINED(UNIX) OR DEFINED(LAKON)}
{ '' when APath does not exist, or exists spelled as AName, its last name:
  FindFirst on a name without a wildcard answers the name as the directory
  holds it, also when the lookup found it under another spelling (letter
  case, a short 8.3 name, trailing dots or spaces Windows drops). Else why a
  write to AName there is refused, also when the directory could not be
  asked: only "not found" means the name is free. }
function FoundSpellingProblem(const APath, AName: string): string;
{$IFDEF MSWINDOWS}
const
  SPELLING_FILE_NOT_FOUND = 2;
  SPELLING_PATH_NOT_FOUND = 3;
{$ENDIF}
var
  SearchRec: TSearchRec;
  Code: Integer;
begin
  Result := '';
  Code := FindFirst(APath, faAnyFile, SearchRec);
  if Code <> 0 then
  begin
    {$IFDEF MSWINDOWS}
    if (Code <> SPELLING_FILE_NOT_FOUND) and
       (Code <> SPELLING_PATH_NOT_FOUND) then
      Result := SpellingUnreadable(AName, SysErrorMessage(Code));
    {$ELSE}
    { FindFirst gives no reason here: a name that exists and could not be
      asked about is refused. }
    if FileExists(APath) or DirectoryExists(APath) then
      Result := SpellingUnreadable(AName, 'the system gave no reason');
    {$ENDIF}
    Exit;
  end;
  try
    if SearchRec.Name <> AName then
      Result := HostSpellingProblem(AName, SearchRec.Name);
  finally
    FindClose(SearchRec);
  end;
end;

{ Windows and the WebAssembly builds list through FindFirst, by the held
  directory's path. On Windows every name listed is then opened through
  OpenHostDirectoryBeneath or ReadRegularHostFileBytesBeneath, which refuse
  what does not lie directly in the held directory; the WebAssembly builds
  have no links. FindFirst and FindNext answer the
  system's error code, so the end of the listing (ERROR_NO_MORE_FILES) is
  told apart from a failure; an empty directory with no `.` entry, such as
  the root of some volumes, answers ERROR_FILE_NOT_FOUND at once. }
function ListHeldHostDirectory(const AHold: THostDirectoryHold;
  out AEntries: THostDirectoryEntries; out AError: string): Boolean;
const
  HELD_FILE_NOT_FOUND = 2;
  HELD_NO_MORE_FILES = 18;
var
  SearchRec: TSearchRec;
  Count, Code: Integer;
begin
  AEntries := nil;
  AError := '';
  if HostPathIsMalformed(AHold.Path) then
  begin
    AError := HOST_PATH_MALFORMED_REASON;
    Exit(False);
  end;
  Code := FindFirst(IncludeTrailingPathDelimiter(AHold.Path) + '*',
    faAnyFile, SearchRec);
  if Code <> 0 then
  begin
    {$IFDEF MSWINDOWS}
    if Code = HELD_FILE_NOT_FOUND then
      Exit(True);
    AError := SysErrorMessage(Code);
    Exit(False);
    {$ELSE}
    Exit(True);
    {$ENDIF}
  end;
  Count := 0;
  try
    repeat
      if (SearchRec.Name <> '.') and (SearchRec.Name <> '..') then
      begin
        if Count = Length(AEntries) then
          SetLength(AEntries, Count * 2 + HOST_DIRECTORY_INITIAL_CAPACITY);
        AEntries[Count].Name := SearchRec.Name;
        AEntries[Count].HasText := True;
        if (SearchRec.Attr and faSymLink) <> 0 then
          AEntries[Count].Kind := hekLink
        else if (SearchRec.Attr and faDirectory) <> 0 then
          AEntries[Count].Kind := hekDirectory
        else
          AEntries[Count].Kind := hekRegularFile;
        Inc(Count);
      end;
      Code := FindNext(SearchRec);
    until Code <> 0;
  finally
    FindClose(SearchRec);
  end;
  {$IFDEF MSWINDOWS}
  if Code <> HELD_NO_MORE_FILES then
  begin
    AError := SysErrorMessage(Code);
    AEntries := nil;
    Exit(False);
  end;
  {$ENDIF}
  SetLength(AEntries, Count);
  Result := True;
end;
{$IFEND}

function ListHostDirectory(const ADirectory: string;
  out AEntries: THostDirectoryEntries): Boolean;
var
  Hold: THostDirectoryHold;
  Error: string;
begin
  AEntries := nil;
  if HostPathIsMalformed(ADirectory) or
     (OpenHostDirectory(ADirectory, Hold, Error) <> hdoOpened) then
    Exit(False);
  try
    Result := ListHeldHostDirectory(Hold, AEntries, Error);
  finally
    CloseHostDirectory(Hold);
  end;
end;

{$IFDEF MSWINDOWS}
type
  { FILE_ID_INFO: a 64-bit volume serial number and a 128-bit file ID. }
  THostFileIdInfo = record
    VolumeSerialNumber: QWord;
    FileId: array[0..15] of Byte;
  end;

const
  { FileIdInfo in FILE_INFO_BY_HANDLE_CLASS. }
  HOST_FILE_ID_INFO_CLASS = 18;

function HostGetFileInformationByHandleEx(AFile: THandle;
  AInformationClass: DWORD; AInformation: Pointer;
  ABufferSize: DWORD): BOOL; stdcall;
  external 'kernel32.dll' name 'GetFileInformationByHandleEx';
{$ENDIF}

function TryHostDirectoryIdentity(const APath: string;
  out AIdentity: THostDirectoryIdentity): Boolean;
{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
var
  Info: Stat;
  PathBytes: TBytes;
  ErrorOffset: Integer;
begin
  AIdentity := Default(THostDirectoryIdentity);
  Result := False;
  if not TryEncodeUTF8NullTerminated(APath, PathBytes, ErrorOffset) then
    Exit;
  if (fpStat(PAnsiChar(@PathBytes[0]), Info) <> 0) or
     not fpS_ISDIR(Info.st_mode) then
    Exit;
  AIdentity.Known := True;
  AIdentity.Device := QWord(Info.st_dev);
  AIdentity.Inode := QWord(Info.st_ino);
  Result := True;
end;
{$ELSEIF DEFINED(MSWINDOWS)}
var
  Handle: THandle;
  Information: THostFileIdInfo;
begin
  AIdentity := Default(THostDirectoryIdentity);
  Result := False;
  if HostPathIsMalformed(APath) or not DirectoryExists(APath) then
    Exit;
  { Opened for no access at all, only to ask which file it is; backup
    semantics lets a directory be opened. }
  Handle := CreateFileW(PWideChar(UnicodeString(APath)), 0,
    FILE_SHARE_READ or FILE_SHARE_WRITE or FILE_SHARE_DELETE, nil,
    OPEN_EXISTING, FILE_FLAG_BACKUP_SEMANTICS, 0);
  if Handle = INVALID_HANDLE_VALUE then
    Exit;
  try
    Result := True;
    { The 64-bit file index BY_HANDLE_FILE_INFORMATION gives is not unique
      on ReFS, so there is no falling back to it: a directory without a
      FileIdInfo answer is marked Unavailable and nothing is written under
      it. }
    Information := Default(THostFileIdInfo);
    if not HostGetFileInformationByHandleEx(Handle, HOST_FILE_ID_INFO_CLASS,
       @Information, SizeOf(Information)) then
    begin
      AIdentity.Unavailable := True;
      Exit;
    end;
    AIdentity.Known := True;
    AIdentity.Device := Information.VolumeSerialNumber;
    Move(Information.FileId[0], AIdentity.Inode, SizeOf(AIdentity.Inode));
    Move(Information.FileId[8], AIdentity.InodeHigh,
      SizeOf(AIdentity.InodeHigh));
  finally
    CloseHandle(Handle);
  end;
end;
{$ELSE}
begin
  AIdentity := Default(THostDirectoryIdentity);
  Result := HostDirectoryExists(APath);
end;
{$ENDIF}

function SameDirectoryIdentity(const AIdentity,
  AExpected: THostDirectoryIdentity): Boolean;
begin
  if AIdentity.Unavailable or AExpected.Unavailable then
    Exit(False);
  Result := (not AExpected.Known) or (AIdentity.Known and
    (AIdentity.Device = AExpected.Device) and
    (AIdentity.Inode = AExpected.Inode) and
    (AIdentity.InodeHigh = AExpected.InodeHigh));
end;

{ The identity of the file at APath, following links along it, when it exists,
  is not a directory, and the host says which file it is. }
function TryHostFileIdentity(const APath: string;
  out AIdentity: THostDirectoryIdentity): Boolean;
{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
var
  Info: Stat;
  PathBytes: TBytes;
  ErrorOffset: Integer;
begin
  AIdentity := Default(THostDirectoryIdentity);
  Result := False;
  if not TryEncodeUTF8NullTerminated(APath, PathBytes, ErrorOffset) then
    Exit;
  if (fpStat(PAnsiChar(@PathBytes[0]), Info) <> 0) or
     fpS_ISDIR(Info.st_mode) then
    Exit;
  AIdentity.Known := True;
  AIdentity.Device := QWord(Info.st_dev);
  AIdentity.Inode := QWord(Info.st_ino);
  Result := True;
end;
{$ELSEIF DEFINED(MSWINDOWS)}
var
  Handle: THandle;
  Information: THostFileIdInfo;
begin
  AIdentity := Default(THostDirectoryIdentity);
  Result := False;
  if HostPathIsMalformed(APath) or not FileExists(APath) or DirectoryExists(APath) then
    Exit;
  { Opened for no access at all, only to ask which file it is. }
  Handle := CreateFileW(PWideChar(UnicodeString(APath)), 0,
    FILE_SHARE_READ or FILE_SHARE_WRITE or FILE_SHARE_DELETE, nil,
    OPEN_EXISTING, 0, 0);
  if Handle = INVALID_HANDLE_VALUE then
    Exit;
  try
    { FileIdInfo only, as TryHostDirectoryIdentity: the 64-bit file index is
      not unique on ReFS. }
    Information := Default(THostFileIdInfo);
    if not HostGetFileInformationByHandleEx(Handle, HOST_FILE_ID_INFO_CLASS,
       @Information, SizeOf(Information)) then
      Exit;
    AIdentity.Known := True;
    AIdentity.Device := Information.VolumeSerialNumber;
    Move(Information.FileId[0], AIdentity.Inode, SizeOf(AIdentity.Inode));
    Move(Information.FileId[8], AIdentity.InodeHigh,
      SizeOf(AIdentity.InodeHigh));
    Result := True;
  finally
    CloseHandle(Handle);
  end;
end;
{$ELSE}
begin
  AIdentity := Default(THostDirectoryIdentity);
  Result := False;
end;
{$ENDIF}

{ On POSIX the two identity functions above already look a path up by its
  UTF-8 bytes and tell a directory from a file, so these ask them. }
function UTF8HostDirectoryExists(const APath: string): Boolean;
{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
var
  Identity: THostDirectoryIdentity;
begin
  Result := TryHostDirectoryIdentity(APath, Identity);
end;
{$ELSE}
begin
  Result := HostDirectoryExists(APath);
end;
{$IFEND}

function UTF8HostFileExists(const APath: string): Boolean;
{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
var
  Identity: THostDirectoryIdentity;
begin
  Result := TryHostFileIdentity(APath, Identity);
end;
{$ELSE}
begin
  Result := HostFileExists(APath);
end;
{$IFEND}

function SameHostFileIdentity(const APath, AOther: string): Boolean;
var
  Left, Right: THostDirectoryIdentity;
begin
  Result := TryHostFileIdentity(APath, Left) and
    TryHostFileIdentity(AOther, Right) and
    (Left.Device = Right.Device) and (Left.Inode = Right.Inode) and
    (Left.InodeHigh = Right.InodeHigh);
end;

function HostDirectoryIdentityProblem(const ADirectory: string;
  const AIdentity: THostDirectoryIdentity): string;
begin
  if AIdentity.Unavailable then
    Result := 'Windows gives no file ID for ' + ADirectory +
      ' (GetFileInformationByHandleEx FileIdInfo failed), so it cannot be ' +
      'checked for replacement; refusing to write under it'
  else
    Result := '';
end;

function TrySplitRelativeHostPath(const APath: string;
  out AParts: TStringList; out AError: string): Boolean;
var
  Part: string;
  I, Start: Integer;
begin
  AParts := nil;
  if not HostPathIsWellFormed(APath) then
  begin
    AError := HOST_PATH_MALFORMED_REASON;
    Exit(False);
  end;
  AParts := TStringList.Create;
  Start := 1;
  for I := 1 to Length(APath) + 1 do
    if (I > Length(APath)) or (APath[I] = PathDelim) or
       (APath[I] = '/') then
    begin
      Part := Copy(APath, Start, I - Start);
      if Part <> '' then
        AParts.Add(Part);
      Start := I + 1;
    end;
  Result := True;
end;

function ReplaceHostFileBeneath(const ARoot: string;
  const ARootIdentity: THostDirectoryIdentity;
  const ARelativePath, ATemporarySuffix: string; const ABytes: TBytes;
  out AError: string): Boolean;
begin
  Result := ReplaceHostFileBeneath(ARoot, ARootIdentity, ARelativePath,
    ATemporarySuffix, MaxInt, nil, ABytes, AError);
end;

function ReplaceHostFileBeneath(const ARoot: string;
  const ARootIdentity: THostDirectoryIdentity;
  const ARelativePath, ATemporarySuffix: string;
  const AFirstExactName: Integer; const ASpellings: THostSpellingCache;
  const ABytes: TBytes; out AError: string): Boolean;
{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
var
  Parts: TStringList;
  Directory, Next, Handle: cint;
  Info: Stat;
  NameBytes, TemporaryBytes: TBytes;
  ErrorOffset, I: Integer;
  Leaf: string;
  Offset: SizeInt;
  Written: TSsize;
  Created, DirectoryMade: Boolean;

  function Encode(const AText: string; out ABytes: TBytes): Boolean;
  begin
    Result := TryEncodeUTF8NullTerminated(AText, ABytes, ErrorOffset);
    if not Result then
      AError := 'path cannot be encoded for the host';
  end;

begin
  Result := False;
  AError := '';
  Created := False;
  { The relative path is checked by TrySplitRelativeHostPath. }
  if HostPathIsMalformed(ARoot) or HostPathIsMalformed(ATemporarySuffix) then
  begin
    AError := HOST_PATH_MALFORMED_REASON;
    Exit;
  end;
  if not TrySplitRelativeHostPath(ARelativePath, Parts, AError) then
    Exit;
  Directory := -1;
  try
    for I := 0 to Parts.Count - 1 do
      if (Parts[I] = '.') or (Parts[I] = '..') then
      begin
        AError := 'the path climbs out of ' + ARoot;
        Exit;
      end;
    if Parts.Count = 0 then
    begin
      AError := 'no file name';
      Exit;
    end;
    AError := HostDirectoryIdentityProblem(ARoot, ARootIdentity);
    if AError <> '' then
      Exit;
    if not Encode(ARoot, NameBytes) then
      Exit;
    Directory := fpOpen(PAnsiChar(@NameBytes[0]),
      O_RDONLY or HOST_O_DIRECTORY or HOST_O_NOFOLLOW);
    if Directory < 0 then
    begin
      AError := ARoot + ' is no longer the copied directory (' +
        SysErrorMessage(fpgeterrno) + ')';
      Exit;
    end;
    if ARootIdentity.Known and ((fpFStat(Directory, Info) <> 0) or
       (QWord(Info.st_dev) <> ARootIdentity.Device) or
       (QWord(Info.st_ino) <> ARootIdentity.Inode)) then
    begin
      AError := ARoot + ' was replaced after it was copied';
      Exit;
    end;

    for I := 0 to Parts.Count - 2 do
    begin
      if not Encode(Parts[I], NameBytes) then
        Exit;
      Next := HostOpenAt(Directory, PAnsiChar(@NameBytes[0]),
        O_RDONLY or HOST_O_DIRECTORY or HOST_O_NOFOLLOW);
      DirectoryMade := False;
      if (Next < 0) and (fpgetCerrno = ESysENOENT) then
      begin
        DirectoryMade := HostMkdirAt(Directory, PAnsiChar(@NameBytes[0]),
          BENEATH_DIRECTORY_MODE) = 0;
        if DirectoryMade then
          SpellingCreated(ASpellings, Directory, NameBytes);
        Next := HostOpenAt(Directory, PAnsiChar(@NameBytes[0]),
          O_RDONLY or HOST_O_DIRECTORY or HOST_O_NOFOLLOW);
      end;
      if Next < 0 then
      begin
        AError := Parts[I] + ' is a symbolic link or not a directory';
        Exit;
      end;
      { a directory this call made is spelled as it asked, whatever form
        the volume stored the name in }
      if (I >= AFirstExactName) and not DirectoryMade then
      begin
        if fpFStat(Next, Info) <> 0 then
          AError := SysErrorMessage(fpgeterrno)
        else
          AError := HeldSpellingProblem(Directory, Parts[I],
            QWord(Info.st_ino), ASpellings);
        if AError <> '' then
        begin
          fpClose(Next);
          Exit;
        end;
      end;
      fpClose(Directory);
      Directory := Next;
    end;

    Leaf := Parts[Parts.Count - 1];
    if not Encode(Leaf, NameBytes) or
       not Encode(Leaf + ATemporarySuffix, TemporaryBytes) then
      Exit;
    Handle := HostOpenAt(Directory, PAnsiChar(@NameBytes[0]),
      O_RDONLY or HOST_O_NOFOLLOW or O_NONBLOCK);
    if Handle >= 0 then
    begin
      if fpFStat(Handle, Info) <> 0 then
        AError := SysErrorMessage(fpgeterrno)
      else if not fpS_ISREG(Info.st_mode) then
        AError := 'the target is not a regular file'
      else if Parts.Count - 1 >= AFirstExactName then
        AError := HeldSpellingProblem(Directory, Leaf, QWord(Info.st_ino),
          ASpellings);
      fpClose(Handle);
      if AError <> '' then
        Exit;
    end
    else if fpgetCerrno <> ESysENOENT then
    begin
      AError := 'the target is a symbolic link or cannot be opened';
      Exit;
    end;

    { A link at the temporary's name is refused; a leftover file from an
      interrupted write is removed. }
    Handle := HostOpenAt(Directory, PAnsiChar(@TemporaryBytes[0]),
      O_RDONLY or HOST_O_NOFOLLOW or O_NONBLOCK);
    if Handle >= 0 then
    begin
      fpClose(Handle);
      HostUnlinkAt(Directory, PAnsiChar(@TemporaryBytes[0]), 0);
    end
    else if fpgetCerrno <> ESysENOENT then
    begin
      AError := IncludeTrailingPathDelimiter(ARoot) + ARelativePath +
        ATemporarySuffix + ' is a symlink';
      Exit;
    end;
    Handle := HostOpenAt(Directory, PAnsiChar(@TemporaryBytes[0]),
      O_WRONLY or O_CREAT or O_EXCL or HOST_O_NOFOLLOW,
      cint(BENEATH_FILE_MODE));
    if Handle < 0 then
    begin
      AError := SysErrorMessage(fpgetCerrno);
      Exit;
    end;
    Created := True;
    try
      Offset := 0;
      while Offset < Length(ABytes) do
      begin
        Written := fpWrite(Handle, ABytes[Offset], Length(ABytes) - Offset);
        if Written < 0 then
        begin
          if fpgeterrno = ESysEINTR then
            Continue;
          AError := SysErrorMessage(fpgeterrno);
          Break;
        end;
        Inc(Offset, Written);
      end;
      if (AError = '') and not FileFlush(Handle) then
        AError := SysErrorMessage(fpgeterrno);
    finally
      if (fpClose(Handle) <> 0) and (AError = '') then
        AError := SysErrorMessage(fpgeterrno);
    end;
    if AError = '' then
    begin
      if HostRenameAt(Directory, PAnsiChar(@TemporaryBytes[0]), Directory,
         PAnsiChar(@NameBytes[0])) = 0 then
      begin
        Result := True;
        SpellingCreated(ASpellings, Directory, NameBytes);
      end
      else
        AError := SysErrorMessage(fpgetCerrno);
    end;
    if Created and not Result then
      HostUnlinkAt(Directory, PAnsiChar(@TemporaryBytes[0]), 0);
  finally
    if Directory >= 0 then
      fpClose(Directory);
    Parts.Free;
  end;
end;
{$ELSE}
var
  Parts: TStringList;
  Path: string;
  I: Integer;
  Identity: THostDirectoryIdentity;
begin
  Result := False;
  AError := '';
  { The relative path is checked by TrySplitRelativeHostPath. }
  if HostPathIsMalformed(ARoot) or HostPathIsMalformed(ATemporarySuffix) then
  begin
    AError := HOST_PATH_MALFORMED_REASON;
    Exit;
  end;
  if not TrySplitRelativeHostPath(ARelativePath, Parts, AError) then
    Exit;
  try
    if Parts.Count = 0 then
    begin
      AError := 'no file name';
      Exit;
    end;
    AError := HostDirectoryIdentityProblem(ARoot, ARootIdentity);
    if AError <> '' then
      Exit;
    Path := ExcludeTrailingHostPathDelimiter(ARoot);
    if HostPathIsSymlink(Path) or not HostDirectoryExists(Path) then
    begin
      AError := ARoot + ' is no longer the copied directory';
      Exit;
    end;
    if not TryHostDirectoryIdentity(Path, Identity) then
    begin
      AError := ARoot + ' was replaced after it was copied';
      Exit;
    end;
    AError := HostDirectoryIdentityProblem(ARoot, Identity);
    if AError <> '' then
      Exit;
    if not SameDirectoryIdentity(Identity, ARootIdentity) then
    begin
      AError := ARoot + ' was replaced after it was copied';
      Exit;
    end;
    for I := 0 to Parts.Count - 1 do
    begin
      if (Parts[I] = '.') or (Parts[I] = '..') then
      begin
        AError := 'the path climbs out of ' + ARoot;
        Exit;
      end;
      Path := IncludeTrailingPathDelimiter(Path) + Parts[I];
      if HostPathIsSymlink(Path) then
      begin
        AError := Parts[I] + ' is a symbolic link';
        Exit;
      end;
      if I >= AFirstExactName then
      begin
        AError := FoundSpellingProblem(Path, Parts[I]);
        if AError <> '' then
          Exit;
      end;
      if I < Parts.Count - 1 then
      begin
        if not HostDirectoryExists(Path) and not CreateDir(Path) then
        begin
          { the reason the system gave, read before any other call }
          AError := 'cannot create ' + Path + ' (' + LastOSErrorMessage + ')';
          Exit;
        end;
        if HostPathIsSymlink(Path) or not HostDirectoryExists(Path) then
        begin
          AError := Parts[I] + ' is a symbolic link or not a directory';
          Exit;
        end;
      end;
    end;
    Result := ReplaceHostFile(Path, Path + ATemporarySuffix, ABytes, AError);
  finally
    Parts.Free;
  end;
end;
{$ENDIF}


function TryHostDirectoryIdentityBeneath(const ARoot: string;
  const ARootIdentity: THostDirectoryIdentity; const ARoute: string;
  out AIdentity: THostDirectoryIdentity; out AError: string): Boolean;
{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
var
  Parts: TStringList;
  Directory, Next: cint;
  Info: Stat;
  NameBytes: TBytes;
  ErrorOffset, I: Integer;
begin
  Result := False;
  AError := '';
  AIdentity := Default(THostDirectoryIdentity);
  { The route is checked by TrySplitRelativeHostPath. }
  if HostPathIsMalformed(ARoot) then
  begin
    AError := HOST_PATH_MALFORMED_REASON;
    Exit;
  end;
  if not TrySplitRelativeHostPath(ARoute, Parts, AError) then
    Exit;
  Directory := -1;
  try
    AError := HostDirectoryIdentityProblem(ARoot, ARootIdentity);
    if AError <> '' then
      Exit;
    if not TryEncodeUTF8NullTerminated(ARoot, NameBytes, ErrorOffset) then
    begin
      AError := 'path cannot be encoded for the host';
      Exit;
    end;
    Directory := fpOpen(PAnsiChar(@NameBytes[0]),
      O_RDONLY or HOST_O_DIRECTORY or HOST_O_NOFOLLOW);
    if (Directory < 0) or (fpFStat(Directory, Info) <> 0) or
       (ARootIdentity.Known and
        ((QWord(Info.st_dev) <> ARootIdentity.Device) or
         (QWord(Info.st_ino) <> ARootIdentity.Inode))) then
    begin
      AError := ARoot + ' was replaced';
      Exit;
    end;
    for I := 0 to Parts.Count - 1 do
    begin
      if (Parts[I] = '.') or (Parts[I] = '..') or
         not TryEncodeUTF8NullTerminated(Parts[I], NameBytes, ErrorOffset) then
      begin
        AError := 'the route climbs out of ' + ARoot;
        Exit;
      end;
      Next := HostOpenAt(Directory, PAnsiChar(@NameBytes[0]),
        O_RDONLY or HOST_O_DIRECTORY or HOST_O_NOFOLLOW);
      if Next < 0 then
      begin
        AError := Parts[I] + ' is a symbolic link or not a directory';
        Exit;
      end;
      fpClose(Directory);
      Directory := Next;
    end;
    if fpFStat(Directory, Info) <> 0 then
    begin
      AError := SysErrorMessage(fpgeterrno);
      Exit;
    end;
    AIdentity.Known := True;
    AIdentity.Device := QWord(Info.st_dev);
    AIdentity.Inode := QWord(Info.st_ino);
    Result := True;
  finally
    if Directory >= 0 then
      fpClose(Directory);
    Parts.Free;
  end;
end;
{$ELSE}
var
  Parts: TStringList;
  Path: string;
  I: Integer;
begin
  Result := False;
  AError := '';
  AIdentity := Default(THostDirectoryIdentity);
  { The route is checked by TrySplitRelativeHostPath. }
  if HostPathIsMalformed(ARoot) then
  begin
    AError := HOST_PATH_MALFORMED_REASON;
    Exit;
  end;
  if not TrySplitRelativeHostPath(ARoute, Parts, AError) then
    Exit;
  try
    AError := HostDirectoryIdentityProblem(ARoot, ARootIdentity);
    if AError <> '' then
      Exit;
    Path := ExcludeTrailingHostPathDelimiter(ARoot);
    if HostPathIsSymlink(Path) or
       not TryHostDirectoryIdentity(Path, AIdentity) then
    begin
      AError := ARoot + ' was replaced';
      Exit;
    end;
    AError := HostDirectoryIdentityProblem(ARoot, AIdentity);
    if AError <> '' then
      Exit;
    if not SameDirectoryIdentity(AIdentity, ARootIdentity) then
    begin
      AError := ARoot + ' was replaced';
      Exit;
    end;
    for I := 0 to Parts.Count - 1 do
    begin
      Path := IncludeTrailingPathDelimiter(Path) + Parts[I];
      if (Parts[I] = '.') or (Parts[I] = '..') or HostPathIsSymlink(Path) or
         not HostDirectoryExists(Path) then
      begin
        AError := Parts[I] + ' is a symbolic link or not a directory';
        Exit;
      end;
    end;
    Result := TryHostDirectoryIdentity(Path, AIdentity);
  finally
    Parts.Free;
  end;
end;
{$ENDIF}

function ReadSharedHostFileBytes(const APath: string): TBytes;
{$IFDEF MSWINDOWS}
var
  Handle: THandle;
  LastError: DWORD;
  Attempt: Integer;
  ReadError: string;
begin
  if HostPathIsMalformed(APath) then
    raise HostPathMalformedOpenError(APath);
  Attempt := 0;
  repeat
    Handle := CreateFileW(PWideChar(UnicodeString(APath)), GENERIC_READ,
      FILE_SHARE_READ or FILE_SHARE_WRITE or FILE_SHARE_DELETE, nil,
      OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, 0);
    if Handle <> INVALID_HANDLE_VALUE then
      Break;
    LastError := GetLastError;
    if not IsTransientSharingError(LastError) or
       (Attempt >= SHARING_RETRY_ATTEMPTS) then
      raise EFOpenError.CreateFmt('Unable to open file "%s": %s',
        [APath, SysErrorMessage(LastError)]);
    Inc(Attempt);
    SysUtils.Sleep(SHARING_RETRY_MILLISECONDS);
  until False;
  try
    if not ReadHostHandleBytes(Handle, Result, ReadError) then
      raise EReadError.CreateFmt('Unable to read file "%s": %s',
        [APath, ReadError]);
  finally
    CloseHandle(Handle);
  end;
end;
{$ELSE}
begin
  Result := ReadFileBytes(APath);
end;
{$ENDIF}

function TryHostFileMode(const APath: string; out AMode: Cardinal): Boolean;
{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
const
  PERMISSION_BITS = &7777;
var
  Info: Stat;
  PathBytes: TBytes;
  ErrorOffset: Integer;
begin
  AMode := 0;
  Result := TryEncodeUTF8NullTerminated(APath, PathBytes, ErrorOffset) and
    (fpStat(PAnsiChar(@PathBytes[0]), Info) = 0);
  if Result then
    AMode := Info.st_mode and PERMISSION_BITS;
end;
{$ELSE}
begin
  AMode := 0;
  Result := False;
end;
{$IFEND}

const
  NANOSECONDS_PER_SECOND = 1000000000;

{ One rounding per step, so a later time never gives an earlier TDateTime. }
function UnixTimeToUTCDateTime(const ASeconds,
  ANanoseconds: Int64): TDateTime;
var
  Seconds: Double;
begin
  Seconds := ASeconds;
  Seconds := Seconds + ANanoseconds / NANOSECONDS_PER_SECOND;
  Result := UnixDateDelta + Seconds / SecsPerDay;
end;

function TryHostFileModifiedTime(const APath: string;
  out AModified: TDateTime): Boolean;
{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
var
  Info: Stat;
  PathBytes: TBytes;
  ErrorOffset: Integer;
begin
  AModified := 0;
  Result := TryEncodeUTF8NullTerminated(APath, PathBytes, ErrorOffset) and
    (fpStat(PAnsiChar(@PathBytes[0]), Info) = 0) and
    fpS_ISREG(Info.st_mode);
  if Result then
    AModified := UnixTimeToUTCDateTime(Int64(Info.st_mtime),
      Info.{$IFDEF LINUX}st_mtime_nsec{$ELSE}st_mtimensec{$ENDIF});
end;
{$ELSEIF DEFINED(MSWINDOWS)}
const
  { a FILETIME counts 100 ns from 1601-01-01 }
  TICKS_PER_SECOND = 10000000;
  NANOSECONDS_PER_TICK = 100;
  UNIX_EPOCH_TICKS = Int64(116444736000000000);
var
  Info: TWin32FileAttributeData;
  Ticks: Int64;
begin
  AModified := 0;
  Result := not HostPathIsMalformed(APath) and
    GetFileAttributesExW(PWideChar(UnicodeString(APath)),
    GetFileExInfoStandard, @Info) and
    ((Info.dwFileAttributes and FILE_ATTRIBUTE_DIRECTORY) = 0);
  if not Result then
    Exit;
  Ticks := (Int64(Info.ftLastWriteTime.dwHighDateTime) shl 32 or
    Info.ftLastWriteTime.dwLowDateTime) - UNIX_EPOCH_TICKS;
  AModified := UnixTimeToUTCDateTime(Ticks div TICKS_PER_SECOND,
    Ticks mod TICKS_PER_SECOND * NANOSECONDS_PER_TICK);
end;
{$ELSEIF DEFINED(WASI)}
var
  Info: __wasi_filestat_t;
  Directory: LongInt;
  RelativePath: RawByteString;
begin
  AModified := 0;
  Result := not HostPathIsMalformed(APath) and
    (ConvertToFdRelativePath(ToSingleByteFileSystemEncodedFileName(APath),
    Directory, RelativePath) = 0) and
    (__wasi_path_filestat_get(Directory, __WASI_LOOKUPFLAGS_SYMLINK_FOLLOW,
    PAnsiChar(RelativePath), Length(RelativePath), @Info) =
    __WASI_ERRNO_SUCCESS) and
    (Info.filetype = __WASI_FILETYPE_REGULAR_FILE);
  if Result then
    AModified := UnixTimeToUTCDateTime(Info.mtim div NANOSECONDS_PER_SECOND,
      Info.mtim mod NANOSECONDS_PER_SECOND);
end;
{$ELSE}
begin
  AModified := 0;
  Result := not HostPathIsMalformed(APath) and FileAge(APath, AModified);
end;
{$ENDIF}

function RemoveHostTreeBeneath(const ARoot, ARelativePath: string;
  out AError: string): Boolean;
{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
var
  Parts: TStringList;
  Directory, Next: cint;
  NameBytes: TBytes;
  ErrorOffset, I: Integer;
  ListingPath: string;

  function Encode(const AText: string; out ABytes: TBytes): Boolean;
  begin
    Result := TryEncodeUTF8NullTerminated(AText, ABytes, ErrorOffset);
    if not Result then
      AError := 'path cannot be encoded for the host';
  end;

  { Removes AName in the directory AParent. The names below a directory are
    listed by path, which may name something else if a link was swapped in,
    but every removal is relative to the descriptor opened without following
    a link, so nothing outside the tree can be removed. }
  function RemoveEntry(const AParent: cint; const AName,
    APath: string): Boolean;
  var
    Child: cint;
    Entry: PDirent;
    Listing: PDir;
    Names: TStringList;
    Bytes: TBytes;
    J: Integer;
  begin
    Result := False;
    if not Encode(AName, Bytes) then
      Exit;
    Child := HostOpenAt(AParent, PAnsiChar(@Bytes[0]),
      O_RDONLY or HOST_O_DIRECTORY or HOST_O_NOFOLLOW);
    if Child < 0 then
    begin
      { A file or a link: removed itself. }
      if (HostUnlinkAt(AParent, PAnsiChar(@Bytes[0]), 0) <> 0) and
         (fpgetCerrno <> ESysENOENT) then
      begin
        AError := Format('cannot remove %s: %s', [APath,
          SysErrorMessage(fpgetCerrno)]);
        Exit;
      end;
      Exit(True);
    end;
    Names := TStringList.Create;
    try
      Listing := fpOpenDir(APath);
      if Assigned(Listing) then
      try
        repeat
          Entry := fpReadDir(Listing^);
          if Assigned(Entry) and (StrPas(PAnsiChar(@Entry^.d_name[0])) <> '.')
             and (StrPas(PAnsiChar(@Entry^.d_name[0])) <> '..') then
            Names.Add(StrPas(PAnsiChar(@Entry^.d_name[0])));
        until not Assigned(Entry);
      finally
        fpCloseDir(Listing^);
      end;
      for J := 0 to Names.Count - 1 do
        if not RemoveEntry(Child, Names[J], APath + PathDelim + Names[J]) then
          Exit;
    finally
      Names.Free;
      fpClose(Child);
    end;
    if (HostUnlinkAt(AParent, PAnsiChar(@Bytes[0]), HOST_AT_REMOVEDIR) <> 0)
       and (fpgetCerrno <> ESysENOENT) then
    begin
      AError := Format('cannot remove %s: %s', [APath,
        SysErrorMessage(fpgetCerrno)]);
      Exit;
    end;
    Result := True;
  end;

begin
  Result := False;
  AError := '';
  { The relative path is checked by TrySplitRelativeHostPath. }
  if HostPathIsMalformed(ARoot) then
  begin
    AError := HOST_PATH_MALFORMED_REASON;
    Exit;
  end;
  if not TrySplitRelativeHostPath(ARelativePath, Parts, AError) then
    Exit;
  Directory := -1;
  try
    if Parts.Count = 0 then
    begin
      AError := 'no path below ' + ARoot;
      Exit;
    end;
    for I := 0 to Parts.Count - 1 do
      if (Parts[I] = '.') or (Parts[I] = '..') then
      begin
        AError := 'the path climbs out of ' + ARoot;
        Exit;
      end;
    if not Encode(ARoot, NameBytes) then
      Exit;
    Directory := fpOpen(PAnsiChar(@NameBytes[0]),
      O_RDONLY or HOST_O_DIRECTORY or HOST_O_NOFOLLOW);
    if Directory < 0 then
    begin
      AError := ARoot + ' is a symbolic link or not a directory';
      Exit;
    end;
    ListingPath := ExcludeTrailingPathDelimiter(ARoot);
    for I := 0 to Parts.Count - 2 do
    begin
      if not Encode(Parts[I], NameBytes) then
        Exit;
      Next := HostOpenAt(Directory, PAnsiChar(@NameBytes[0]),
        O_RDONLY or HOST_O_DIRECTORY or HOST_O_NOFOLLOW);
      if Next < 0 then
      begin
        if fpgetCerrno = ESysENOENT then
          Exit(True);
        AError := Parts[I] + ' is a symbolic link or not a directory';
        Exit;
      end;
      fpClose(Directory);
      Directory := Next;
      ListingPath := ListingPath + PathDelim + Parts[I];
    end;
    Result := RemoveEntry(Directory, Parts[Parts.Count - 1],
      ListingPath + PathDelim + Parts[Parts.Count - 1]);
  finally
    if Directory >= 0 then
      fpClose(Directory);
    Parts.Free;
  end;
end;
{$ELSEIF DEFINED(MSWINDOWS)}
const
  { CreateFileW flags and FILE_INFO_BY_HANDLE_CLASS values (winbase.h). }
  OPEN_REPARSE_POINT_FLAG = $00200000;
  BACKUP_SEMANTICS_FLAG = $02000000;
  FILE_DISPOSITION_INFO_CLASS = 4;
  FILE_DISPOSITION_INFO_EX_CLASS = 21;
  FILE_DISPOSITION_FLAG_DELETE = $00000001;
  FILE_DISPOSITION_FLAG_POSIX_SEMANTICS = $00000002;
  FILE_DISPOSITION_FLAG_IGNORE_READONLY_ATTRIBUTE = $00000010;
  { FILE_LIST_DIRECTORY or FILE_READ_ATTRIBUTES; DELETE for what is
    removed. }
  HOLD_ACCESS = $00000001 or $00000080;
  ENTRY_ACCESS = HOLD_ACCESS or DELETE_ACCESS;
var
  Held: array of THandle;
  Parts: TStringList;
  Path: string;
  Handle: THandle;
  Attributes: DWORD;
  I: Integer;

  { Opens APath itself, a reparse point as itself, and holds it: without
    FILE_SHARE_DELETE nobody can rename, delete, or replace it, or any
    directory on its path, while the handle is open. }
  function OpenHeld(const APath: string; const AAccess: DWORD;
    out AHandle: THandle; out AAttributes: DWORD;
    out AMissing: Boolean): Boolean;
  var
    Information: BY_HANDLE_FILE_INFORMATION;
    LastError: DWORD;
  begin
    Result := False;
    AMissing := False;
    AAttributes := 0;
    AHandle := CreateFileW(PWideChar(UnicodeString(APath)), AAccess,
      FILE_SHARE_READ or FILE_SHARE_WRITE, nil, OPEN_EXISTING,
      BACKUP_SEMANTICS_FLAG or OPEN_REPARSE_POINT_FLAG, 0);
    if AHandle = INVALID_HANDLE_VALUE then
    begin
      LastError := GetLastError;
      AMissing := (LastError = ERROR_FILE_NOT_FOUND) or
        (LastError = ERROR_PATH_NOT_FOUND);
      if not AMissing then
        AError := Format('cannot open %s: %s', [APath,
          SysErrorMessage(LastError)]);
      Exit;
    end;
    if not GetFileInformationByHandle(AHandle, Information) then
    begin
      AError := Format('cannot examine %s: %s', [APath,
        SysErrorMessage(GetLastError)]);
      CloseHandle(AHandle);
      AHandle := INVALID_HANDLE_VALUE;
      Exit;
    end;
    AAttributes := Information.dwFileAttributes;
    Result := True;
  end;

  { Marks the object AHandle holds for deletion, which happens when the
    handle closes: the object checked is the object deleted. POSIX
    semantics where the system has them (Windows 10 1709 and later, NTFS),
    else the classic disposition. }
  function DeleteHeld(const AHandle: THandle; const APath: string): Boolean;
  var
    Flags: DWORD;
    Dispose: ByteBool;
  begin
    Flags := FILE_DISPOSITION_FLAG_DELETE or
      FILE_DISPOSITION_FLAG_POSIX_SEMANTICS or
      FILE_DISPOSITION_FLAG_IGNORE_READONLY_ATTRIBUTE;
    Result := SetFileInformationByHandle(AHandle,
      FILE_DISPOSITION_INFO_EX_CLASS, @Flags, SizeOf(Flags));
    if Result then
      Exit;
    Dispose := True;
    Result := SetFileInformationByHandle(AHandle, FILE_DISPOSITION_INFO_CLASS,
      @Dispose, SizeOf(Dispose));
    if not Result then
      AError := Format('cannot remove %s: %s', [APath,
        SysErrorMessage(GetLastError)]);
  end;

  function RemoveEntry(const APath: string): Boolean;
  var
    EntryHandle: THandle;
    EntryAttributes: DWORD;
    Missing: Boolean;
    SearchRecord: TSearchRec;
  begin
    Result := False;
    if not OpenHeld(APath, ENTRY_ACCESS, EntryHandle, EntryAttributes,
       Missing) then
      Exit(Missing);
    try
      { A directory is entered only when it is not a reparse point; while
        it is held its children are listed by a path that cannot change. }
      if ((EntryAttributes and FILE_ATTRIBUTE_DIRECTORY) <> 0) and
         ((EntryAttributes and FILE_ATTRIBUTE_REPARSE_POINT) = 0) then
      begin
        if FindFirst(IncludeTrailingPathDelimiter(APath) + '*', faAnyFile,
           SearchRecord) = 0 then
        try
          repeat
            if (SearchRecord.Name = '.') or (SearchRecord.Name = '..') then
              Continue;
            if not RemoveEntry(IncludeTrailingPathDelimiter(APath) +
               SearchRecord.Name) then
              Exit;
          until FindNext(SearchRecord) <> 0;
        finally
          FindClose(SearchRecord);
        end;
      end;
      Result := DeleteHeld(EntryHandle, APath);
    finally
      CloseHandle(EntryHandle);
    end;
  end;

  procedure Hold(const AHandle: THandle);
  begin
    SetLength(Held, Length(Held) + 1);
    Held[High(Held)] := AHandle;
  end;

var
  Missing: Boolean;
begin
  Result := False;
  AError := '';
  Held := nil;
  { The relative path is checked by TrySplitRelativeHostPath. }
  if HostPathIsMalformed(ARoot) then
  begin
    AError := HOST_PATH_MALFORMED_REASON;
    Exit;
  end;
  if not TrySplitRelativeHostPath(ARelativePath, Parts, AError) then
    Exit;
  try
    if Parts.Count = 0 then
    begin
      AError := 'no path below ' + ARoot;
      Exit;
    end;
    for I := 0 to Parts.Count - 1 do
      if (Parts[I] = '.') or (Parts[I] = '..') then
      begin
        AError := 'the path climbs out of ' + ARoot;
        Exit;
      end;
    { The root and every directory on the way are held for the whole
      removal, and none may be a reparse point. }
    Path := ExcludeTrailingHostPathDelimiter(ARoot);
    for I := -1 to Parts.Count - 2 do
    begin
      if I >= 0 then
        Path := IncludeTrailingPathDelimiter(Path) + Parts[I];
      if not OpenHeld(Path, HOLD_ACCESS, Handle, Attributes, Missing) then
      begin
        if Missing and (I >= 0) then
          Result := True
        else if Missing then
          AError := ARoot + ' does not exist';
        Exit;
      end;
      Hold(Handle);
      if (Attributes and FILE_ATTRIBUTE_REPARSE_POINT) <> 0 then
      begin
        AError := Path + ' is a reparse point';
        Exit;
      end;
      if (Attributes and FILE_ATTRIBUTE_DIRECTORY) = 0 then
      begin
        AError := Path + ' is not a directory';
        Exit;
      end;
    end;
    Result := RemoveEntry(IncludeTrailingPathDelimiter(Path) +
      Parts[Parts.Count - 1]);
  finally
    for I := High(Held) downto 0 do
      CloseHandle(Held[I]);
    Parts.Free;
  end;
end;
{$ELSE}
begin
  AError := 'this build cannot remove a directory tree';
  Result := False;
end;
{$IFEND}

{ ABytes read as UTF-8, a malformed sequence as U+FFFD }
function TextOfUTF8Bytes(const ABytes: RawByteString): string;
var
  Bytes: RawByteString;
begin
  Bytes := ABytes;
  SetCodePage(Bytes, CP_UTF8, False);
  Result := string(Bytes);
end;

function HostTempDirectory: string;
begin
  {$IFDEF UNIX}
  { GetTempDir gives TMPDIR's bytes as an AnsiString, which the cast keeps as
    they are }
  Result := TextOfUTF8Bytes(RawByteString(GetTempDir(False)));
  {$ELSE}
  Result := GetTempDir(False);
  {$ENDIF}
end;

function HostPathFromBytes(const ABytes: RawByteString;
  out APath: string): Boolean;
var
  Bytes: TBytes;
  ErrorOffset: Integer;
begin
  SetLength(Bytes, Length(ABytes));
  if Length(ABytes) > 0 then
    Move(ABytes[1], Bytes[0], Length(ABytes));
  Result := TryDecodeUTF8(Bytes, APath, ErrorOffset);
  if not Result then
    APath := '';
end;

function ParamHostPath(const AIndex: Integer; out APath: string): Boolean;
begin
  {$IFDEF UNIX}
  Result := HostPathFromBytes(ParamBytes(AIndex), APath);
  {$ELSE}
  APath := LocaleParamStr(AIndex);
  Result := True;
  {$ENDIF}
end;

const
  { how HostWorkingDirectoryProblem begins when the system did not give the
    name }
  WORKING_DIRECTORY_UNREAD = 'the working directory''s name cannot be read';

function HostWorkingDirectoryRefusal: string;
begin
  Result := HostWorkingDirectoryProblem;
  if Result = '' then
    Exit;
  if Copy(Result, 1, Length(WORKING_DIRECTORY_UNREAD)) =
     WORKING_DIRECTORY_UNREAD then
    Result := Result + '; run from another directory'
  else
    Result := Result + '; run from a directory whose name is UTF-8';
end;

function HostPathNotUTF8Message(const AOption: string;
  const ABytes: RawByteString): string;
var
  Bytes: TBytes;
begin
  SetLength(Bytes, Length(ABytes));
  if Length(ABytes) > 0 then
    Move(ABytes[1], Bytes[0], Length(ABytes));
  Result := HostNameBytesForMessage(Bytes);
  if AOption <> '' then
    Result := AOption + ' ' + Result;
  Result := Result + ': the path''s bytes are not UTF-8, and a file name is ' +
    'UTF-8 in every locale';
end;

function HostWorkingDirectoryProblem: string;
{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
const
  { PATH_MAX on Linux, the most its getcwd answers }
  WORKING_DIRECTORY_CAPACITY = 4096;
var
  Buffer: array[0..WORKING_DIRECTORY_CAPACITY] of AnsiChar;
  Answer: PAnsiChar;
  Bytes: TBytes;
  Text: string;
  ErrorOffset, Count: Integer;
begin
  Result := '';
  { on Linux fpGetCwd is the system call, which answers the name's length or
    -1; elsewhere it is libc's, which answers the buffer or nil }
  Answer := fpGetCwd(@Buffer[0], SizeOf(Buffer));
  if (Answer = nil) or (PtrInt(Answer) = -1) then
    Exit(WORKING_DIRECTORY_UNREAD + ': ' + SysErrorMessage(fpGetErrno));
  Buffer[High(Buffer)] := #0;
  Count := StrLen(PAnsiChar(@Buffer[0]));
  SetLength(Bytes, Count);
  if Count > 0 then
    Move(Buffer[0], Bytes[0], Count);
  if not TryDecodeUTF8(Bytes, Text, ErrorOffset) then
    Result := 'the working directory''s name is not UTF-8: ' +
      HostNameBytesForMessage(Bytes);
end;
{$ELSE}
begin
  Result := '';
end;
{$IFEND}

end.
