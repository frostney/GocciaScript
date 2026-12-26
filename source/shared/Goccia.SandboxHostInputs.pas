unit Goccia.SandboxHostInputs;

{ Host files copied into a sandbox virtual filesystem, and the host-applied
  write-back of what a run changed in them.

  A copy is an import baseline, never a mount: the guest reads and writes its
  own filesystem, and nothing it does reaches the host. Each copy is recorded
  as an origin, the sandbox path it landed at and the host path it came from,
  so that the host can decide after the run to keep what the run produced
  ([ADR 0119](../../docs/adr/0119-host-applied-sandbox-write-back.md)). An
  origin copied with --copy-rw may be written back; a --copy one never is.

  Symbolic links are refused wherever a copy meets one
  ([ADR 0071](../../docs/adr/0071-reject-symlinks-in-sandbox-seed-imports.md)): a
  link inside a copied directory would otherwise let the copy read, and the
  write-back write, outside the tree the user named. So is anything else that
  is not a regular file or a directory, such as a FIFO, a socket or a device:
  reading a FIFO would wait for a writer, and none of them has contents to
  copy. }

{$I Goccia.inc}

interface

uses
  Classes,
  SysUtils,

  Goccia.FileUtils,
  Goccia.SandboxVirtualFileSystem;

type
  { A copy the host could not make: a missing path, a symbolic link or other
    file that is not a regular file, or a sandbox target that does not fit. }
  ESandboxHostInputError = class(Exception);

  { Where a sandbox path came from on the host. }
  TSandboxHostOrigin = record
    SandboxPath: string;
    HostPath: string;
    IsDirectory: Boolean;
    { Copied with --copy-rw: changed files under it may be written back. }
    ReadWrite: Boolean;
    { The directory write-back writes under — the input itself, or a file
      input's directory — canonical, and which directory it was, both taken
      before the copy read anything. A write goes through this recorded
      directory, never through the input's path looked up again, so a
      directory swapped for a link during the run cannot redirect it. }
    WriteRoot: string;
    WriteRootIdentity: THostDirectoryIdentity;
    { The route from WriteRoot to the input's directory: '' for a
      command-line input, which is pinned at itself; the route from the
      config's directory for a config-named one (TSandboxHostPin). }
    WriteRoute: string;
    { For a pinned input, which directory the route led to just before the
      input was copied: a directory put in its place later is a different
      one. }
    WriteRouteIdentity: THostDirectoryIdentity;
    { Why the input's directory could not be pinned just before the copy, or
      ''. A write-back with changes under such an input writes nothing: an
      identity that was never taken would match whatever directory has the
      name later. }
    IdentityProblem: string;
  end;
  TSandboxHostOriginArray = array of TSandboxHostOrigin;

  TSandboxWriteBackAction = (
    { Written to HostPath. }
    swaWrite,
    { The file came from, or lies in, an input copied without write-back. }
    swaSkipReadOnly,
    { Nothing was copied to this sandbox path, so it has no host path. }
    swaSkipNoOrigin,
    { The host path is a symbolic link, or resolves outside its input. Copy-in
      refuses links, so one met here was planted during the run: refused,
      and the run fails. }
    swaSkipOutside,
    { The host path lies below a path whose real path is unknown
      (HostRealPathIsUnknown) for a reason other than its length: a link
      loop, a subdirectory of a directory the process may not search, a real
      path with no text form. Nothing shows the write stays inside its input:
      refused, and the run fails. }
    swaSkipUnknownRealPath,
    { The sandbox path below the input holds an unpaired surrogate, which
      no host file name spells. Skipped, and the run fails. }
    swaSkipNameUnpairedSurrogate,
    { The sandbox path below the input holds a character the process's file
      system code page lacks (an ASCII, ISO-8859-1 or ISO-8859-15 locale,
      HostPathSurvivesCodePage). RTL path helpers, fallbacks, and console
      output convert through DefaultFileSystemCodePage, turning unspellable
      characters into '?', so write-back skips the file per ADR 0265 and the
      run fails. }
    swaSkipNameNotInCodePage,
    { The input's own path below the directory write-back writes under (a
      file input's name, a config input's route) holds such a character.
      Copy-in reads a host name as its UTF-8 bytes in every locale, so it
      copied the file; write-back skips it under the same ADR 0265 code-page
      rule, and the run fails. }
    swaSkipHostPathNotInCodePage
  );

  TSandboxWriteBackItem = record
    SandboxPath: string;
    HostPath: string;
    Action: TSandboxWriteBackAction;
    { The origin's index, and the path under its WriteRoot. }
    OriginIndex: Integer;
    RelativePath: string;
  end;
  TSandboxWriteBackPlan = array of TSandboxWriteBackItem;

  { A host path a config named for writing, pinned at the moment the config
    is checked: the config's directory (canonical, and which directory it
    was) and the route from it. Every later use walks the route from that
    directory without following a link, so nothing swapped in after the
    check, an ancestor on the route included, can lead elsewhere. }
  TSandboxHostPin = record
    Root: string;
    RootIdentity: THostDirectoryIdentity;
    { Components below Root, separated by PathDelim; '' for Root itself. }
    Route: string;
    function IsSet: Boolean;
  end;

  { A host file written after the run from a config's `diff-file`: written
    through its pin, refusing a route that no longer leads where it did and
    a link at the file itself. }
  TSandboxHostOutputFile = record
    Path: string;
    Pin: TSandboxHostPin;
    class function Create(const APath: string;
      const APin: TSandboxHostPin): TSandboxHostOutputFile; static;
    function Write(const ABytes: TBytes; out AError: string): Boolean;
  end;

  TSandboxHostInputs = class
  private
    FFs: TSandboxVirtualFileSystem;
    FOrigins: TSandboxHostOriginArray;
    { The host directories one write-back has listed, so that writing many
      files into one directory lists it once (THostSpellingCache). }
    FSpellings: THostSpellingCache;
    procedure CopyFile(const AHostPath, ASandboxPath: string);
    procedure CopyDirectory(const AHostPath, ASandboxDirectory: string);
    procedure CopyHeldDirectoryContents(const AHold: THostDirectoryHold;
      const ASandboxDirectory: string);
    function BestOrigin(const ASandboxPath: string): Integer;
    function OriginRootUnchanged(const AOrigin: TSandboxHostOrigin): Boolean;
  protected
    { Lists a held directory for the copy (ListHeldHostDirectory). Virtual
      so that a test can make a listing fail part of the way, which no file
      system does on request. }
    function ListDirectory(const AHold: THostDirectoryHold;
      out AEntries: THostDirectoryEntries; out AError: string): Boolean;
      virtual;
    { Taking and recording an origin are steps of CopyIn. They are
      protected so that a test can record an input no test can copy, such
      as a whole filesystem root, and check how it maps and pins. }
    function TakeOrigin(const AHostPath, ASandboxPath: string;
      const AIsDirectory, AReadWrite: Boolean;
      const APin: TSandboxHostPin): TSandboxHostOrigin;
    procedure AddOrigin(const AOrigin: TSandboxHostOrigin);
  public
    constructor Create(const AFs: TSandboxVirtualFileSystem);
    destructor Destroy; override;

    { Copies the host file or directory AHostPath into the sandbox and returns
      the sandbox path it landed at. A directory's contents are copied into
      ASandboxPath. A file is copied to ASandboxPath, or inside it when
      ASandboxPath is '/', ends in '/', or names an existing directory. }
    function CopyIn(const AHostPath, ASandboxPath: string;
      const AReadWrite: Boolean): string; overload;
    { As CopyIn, for an input a config named: write-back reaches it only
      through APin, which leads to the input's directory (the input itself,
      or a file input's directory). }
    function CopyIn(const AHostPath, ASandboxPath: string;
      const AReadWrite: Boolean; const APin: TSandboxHostPin): string;
      overload;

    { The sandbox path at which the host file AHostPath was copied, when it is
      one of the inputs or lies inside a copied directory. Paths are compared
      canonically, so a spelling through `..` or a symlinked parent matches.
      The longest match wins. }
    function SandboxPathOfHostFile(const AHostPath: string;
      out ASandboxPath: string): Boolean;

    { The origin that supplied ASandboxPath and the host path it maps to. The
      longest matching origin wins, so an input copied inside another resolves
      against the one that actually supplied the path. False when no origin
      covers it. }
    function HostPathForSandboxPath(const ASandboxPath: string;
      out AOrigin: TSandboxHostOrigin; out AHostPath: string): Boolean;

    function HasReadWriteInput: Boolean;

    { Every file of the current filesystem that differs from ABaseline (or is
      new), sorted by sandbox path (CompareSandboxNames, the letters A to Z
      folded to a to z), with what write-back does with it. The
      plan is complete before anything is written, so a path that cannot be
      written is reported rather than discovered halfway. Deletions are never
      part of it. }
    function PlanWriteBack(
      const ABaseline: TSandboxVirtualFileSystem): TSandboxWriteBackPlan;

    { Carries out APlan's writes, each an atomic replacement, and appends one
      report line per file and a summary to AReport. Before writing anything
      it checks that every read-write input it writes under is still the
      directory that was copied; when one is not, nothing is written. Returns
      False when a write failed or was refused. }
    function ApplyWriteBack(const APlan: TSandboxWriteBackPlan;
      const AReport: TStrings): Boolean;

    property Origins: TSandboxHostOriginArray read FOrigins;
  end;

{ Pins APath under the directory ARoot as it is now: ARoot canonical, which
  directory it is, and the route to APath's canonical form (its existing part
  resolved, the rest appended). False, with AError, when APath does not lie
  within ARoot, or when its existing part has a real path that is unknown
  (ResolveHostRealPath: no text form here, or the host could not resolve
  it), which no spelling of it describes. }
function TryPinBeneath(const ARoot, APath: string; out APin: TSandboxHostPin;
  out AError: string): Boolean;

{ The directory write-back writes AOrigin's files under, as a path: the
  input itself, or a file input's directory. A root stays a root, so a file
  directly under `/` (or `C:\`) has `/` (or `C:\`) as its directory. }
function OriginRootPath(const AOrigin: TSandboxHostOrigin): string;

{ The part of APath below ARoot, '' for ARoot itself. APath lies within
  ARoot, and both are written as HostPathIsWithin takes them: without a
  trailing separator, except a root, which keeps its own, so a path directly
  under `/` keeps its first character. }
function HostPathBelow(const APath, ARoot: string): string;

{ Writes ABytes to APath, a path the user named on the command line: a
  regular file (or none) is replaced atomically, through a temporary beside
  it; anything else the user chose — a link, /dev/null, a FIFO — is opened
  and written as it is. }
procedure WriteCommandLineOutputFile(const APath: string;
  const ABytes: TBytes);

const
  OUTPUT_TEMPORARY_SUFFIX = '.goccia-output';
  WRITE_BACK_REPORT_PREFIX = 'write-back: ';
  WRITE_BACK_TEMPORARY_SUFFIX = '.goccia-write-back';

implementation

{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
uses
  BaseUnix,

  Goccia.TextEncoding;
{$ENDIF}

const
  SANDBOX_SEPARATOR = '/';
  { Added to twice the count when the write-back's path array grows. }
  PATH_CAPACITY_STEP = 16;

function EnsureSandboxAbsolute(const APath: string): string;
var
  Path: string;
begin
  Path := NormalizeSandboxPathSeparators(APath);
  if Path = '' then
    Exit(SANDBOX_SEPARATOR);
  if Path[1] = SANDBOX_SEPARATOR then
    Result := Path
  else
    Result := SANDBOX_SEPARATOR + Path;
end;

function SandboxPathHasTrailingSeparator(const APath: string): Boolean;
var
  Path: string;
begin
  Path := NormalizeSandboxPathSeparators(APath);
  Result := (Path <> '') and (Path[Length(Path)] = SANDBOX_SEPARATOR);
end;

function SandboxJoinPath(const ABase, AName: string): string;
begin
  if ABase = SANDBOX_SEPARATOR then
    Result := SANDBOX_SEPARATOR + AName
  else
    Result := ABase + SANDBOX_SEPARATOR + AName;
end;

function SandboxParentPath(const APath: string): string;
var
  SlashIndex: Integer;
begin
  Result := SANDBOX_SEPARATOR;
  SlashIndex := Length(APath);
  while (SlashIndex > 1) and (APath[SlashIndex] <> SANDBOX_SEPARATOR) do
    Dec(SlashIndex);
  if SlashIndex > 1 then
    Result := Copy(APath, 1, SlashIndex - 1);
end;

{ True when APath is ARoot or lies under it. Both are absolute host paths
  without a trailing separator, except a root, which keeps its own. }
function HostPathIsWithin(const APath, ARoot: string): Boolean;
var
  Root: string;
begin
  {$IF DEFINED(DARWIN) OR DEFINED(MSWINDOWS)}
  if SameText(APath, ARoot) then
    Exit(True);
  Root := IncludeTrailingPathDelimiter(ARoot);
  Result := SameText(Copy(APath, 1, Length(Root)), Root);
  {$ELSE}
  if APath = ARoot then
    Exit(True);
  Root := IncludeTrailingPathDelimiter(ARoot);
  Result := Copy(APath, 1, Length(Root)) = Root;
  {$ENDIF}
end;

function HostPathBelow(const APath, ARoot: string): string;
begin
  Result := Copy(APath, Length(IncludeTrailingPathDelimiter(ARoot)) + 1,
    MaxInt);
end;

{ APath canonical when the host can say, else its lexical expansion. }
function CanonicalOrExpanded(const APath: string): string;
begin
  Result := CanonicalHostPath(APath);
  if Result = '' then
    Result := ExpandHostFileName(APath);
  Result := ExcludeTrailingHostPathDelimiter(Result);
end;

type
  { What a host name is to copy-in. }
  TCopyEntryKind = (cekMissing, cekLink, cekDirectory, cekRegularFile,
    cekOther);

{ What the input path APath is, judged from the name itself without
  following a link or opening anything, and looked up by its UTF-8 bytes,
  the bytes write-back writes it as. One judgement decides a link, a
  directory, a regular file and anything else, so the refusals cannot
  disagree about a name. Names below a directory input are judged from its
  held listing instead. }
function CopyEntryKind(const APath: string): TCopyEntryKind;
{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
var
  Info: Stat;
  PathBytes: TBytes;
  ErrorOffset: Integer;
begin
  if not TryEncodeUTF8NullTerminated(APath, PathBytes, ErrorOffset) or
     (fpLStat(PAnsiChar(@PathBytes[0]), Info) <> 0) then
    Result := cekMissing
  else if fpS_ISLNK(Info.st_mode) then
    Result := cekLink
  else if fpS_ISDIR(Info.st_mode) then
    Result := cekDirectory
  else if fpS_ISREG(Info.st_mode) then
    Result := cekRegularFile
  else
    Result := cekOther;
end;
{$ELSE}
begin
  if HostPathIsSymlink(APath) then
    Result := cekLink
  else if HostDirectoryExists(APath) then
    Result := cekDirectory
  else if HostFileExists(APath) then
    Result := cekRegularFile
  else
    Result := cekMissing;
end;
{$ENDIF}

{ Copy-in refuses anything that is neither a regular file nor a directory
  (CopyEntryKind's cekOther). }
procedure RefuseSpecialFile(const APath: string);
begin
  raise ESandboxHostInputError.Create(
    'Copy path is not a regular file (not supported): ' + APath);
end;

procedure RefuseLink(const APath: string);
begin
  raise ESandboxHostInputError.Create(
    'Copy path is a symlink (not supported): ' + APath);
end;

{ A file or directory copy-in could not read: the copy ends with the
  system's reason, as it does for a file, rather than copy less than it was
  given. }
procedure RefuseUnreadable(const APath, AReason: string);
begin
  raise ESandboxHostInputError.Create('Copy path could not be read: ' +
    APath + ' (' + AReason + ')');
end;

{ The bytes a read gave, or the refusal for what it found at APath. The
  copy checked the type without opening it; on POSIX the read checks again
  on what it opened, so a FIFO swapped in since is refused the same way
  rather than waited on, and a link is not followed. }
function ReadBytesOrRefuse(const ARead: TRegularHostFileRead;
  const ABytes: TBytes; const APath, AErrorMessage: string): TBytes;
begin
  case ARead of
    rhfRead:
      Result := ABytes;
    rhfNotRegularFile:
      RefuseSpecialFile(APath);
    rhfLink:
      RefuseLink(APath);
  else
    RefuseUnreadable(APath, AErrorMessage);
  end;
end;

function ReadHostBytes(const APath: string): TBytes;
var
  Bytes: TBytes;
  ErrorMessage: string;
begin
  Result := ReadBytesOrRefuse(ReadRegularHostFileBytes(APath, Bytes,
    ErrorMessage), Bytes, APath, ErrorMessage);
end;

{ APath canonical where it exists, the missing rest appended, so a path
  that does not exist yet compares against a canonical root. The walk steps
  up only past a name the host reports missing (ResolveHostRealPath), and
  the answer is '' when the first one that exists has a real path that is
  unknown. }
function CanonicalWithMissingTail(const APath: string): string;
var
  Existing, Tail: string;
  Kind: THostRealPathKind;
begin
  Existing := ExcludeTrailingHostPathDelimiter(ExpandHostFileName(APath));
  Tail := '';
  Kind := ResolveHostRealPath(Existing, Result);
  while (Kind = hrpMissing) and (Existing <> '') and
     (ExtractFileDir(Existing) <> Existing) do
  begin
    if Tail = '' then
      Tail := ExtractFileName(Existing)
    else
      Tail := ExtractFileName(Existing) + PathDelim + Tail;
    Existing := ExcludeTrailingHostPathDelimiter(ExtractFileDir(Existing));
    Kind := ResolveHostRealPath(Existing, Result);
  end;
  if HostRealPathIsUnknown(Kind) then
    Exit('');
  if Kind = hrpResolved then
    Result := ExcludeTrailingHostPathDelimiter(Result)
  else
    Result := ExcludeTrailingHostPathDelimiter(ExpandHostFileName(Existing));
  if Tail <> '' then
    Result := IncludeTrailingPathDelimiter(Result) + Tail;
end;

function TryPinBeneath(const ARoot, APath: string; out APin: TSandboxHostPin;
  out AError: string): Boolean;
var
  Target: string;
begin
  APin := Default(TSandboxHostPin);
  AError := '';
  APin.Root := CanonicalOrExpanded(ARoot);
  if not TryHostDirectoryIdentity(APin.Root, APin.RootIdentity) then
  begin
    AError := ARoot + ' is not a directory';
    Exit(False);
  end;
  Target := CanonicalWithMissingTail(APath);
  if Target = '' then
  begin
    AError := HOST_PATH_REAL_PATH_UNKNOWN;
    Exit(False);
  end;
  if not HostPathIsWithin(Target, APin.Root) then
  begin
    AError := 'is outside ' + APin.Root;
    Exit(False);
  end;
  APin.Route := HostPathBelow(Target, APin.Root);
  Result := True;
end;


{ Writes ABytes to what APath names, as it is: opened write-only, never for
  reading. The open does not wait: a FIFO nobody is reading fails at once
  instead of hanging; once open, writes block as usual. }
procedure WriteHostPathDirectly(const APath: string; const ABytes: TBytes);
{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
const
  OUTPUT_FILE_MODE = $1B6;
var
  Handle: cint;
  Offset: SizeInt;
  Written: TSsize;
begin
  Handle := fpOpen(APath, O_WRONLY or O_CREAT or O_TRUNC or O_NONBLOCK,
    OUTPUT_FILE_MODE);
  if Handle < 0 then
  begin
    if fpgeterrno = ESysENXIO then
      raise EInOutError.Create(APath + ': no process is reading this FIFO');
    raise EInOutError.Create(APath + ': ' + SysErrorMessage(fpgeterrno));
  end;
  fpFcntl(Handle, F_SETFL, fpFcntl(Handle, F_GETFL) and not O_NONBLOCK);
  try
    Offset := 0;
    while Offset < Length(ABytes) do
    begin
      Written := fpWrite(Handle, ABytes[Offset], Length(ABytes) - Offset);
      if Written < 0 then
      begin
        if fpgeterrno = ESysEINTR then
          Continue;
        raise EInOutError.Create(APath + ': ' + SysErrorMessage(fpgeterrno));
      end;
      Inc(Offset, Written);
    end;
  finally
    fpClose(Handle);
  end;
end;
{$ELSE}
var
  Stream: TFileStream;
begin
  Stream := TFileStream.Create(APath, fmCreate);
  try
    if Length(ABytes) > 0 then
      Stream.WriteBuffer(ABytes[0], Length(ABytes));
  finally
    Stream.Free;
  end;
end;
{$ENDIF}

{ The name exists and is not a regular file, or is a link: judged without
  opening it. }
function IsLinkOrSpecialFile(const APath: string): Boolean;
{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
var
  Info: Stat;
begin
  if fpLStat(APath, Info) <> 0 then
    Exit(False);
  Result := fpS_ISLNK(Info.st_mode) or not fpS_ISREG(Info.st_mode);
end;
{$ELSE}
begin
  Result := HostPathIsSymlink(ExcludeTrailingPathDelimiter(APath)) or
    (HostFileExists(APath) and not HostPathNamesRegularFile(APath));
end;
{$ENDIF}

procedure WriteCommandLineOutputFile(const APath: string;
  const ABytes: TBytes);
var
  ErrorMessage: string;
begin
  if IsLinkOrSpecialFile(APath) then
  begin
    WriteHostPathDirectly(APath, ABytes);
    Exit;
  end;
  if not ReplaceHostFile(APath, APath + OUTPUT_TEMPORARY_SUFFIX, ABytes,
     ErrorMessage) then
    raise EInOutError.Create(APath + ': ' + ErrorMessage);
end;

{ TSandboxHostPin }

function TSandboxHostPin.IsSet: Boolean;
begin
  Result := Root <> '';
end;

{ TSandboxHostOutputFile }

class function TSandboxHostOutputFile.Create(const APath: string;
  const APin: TSandboxHostPin): TSandboxHostOutputFile;
begin
  Result.Path := APath;
  Result.Pin := APin;
end;

function TSandboxHostOutputFile.Write(const ABytes: TBytes;
  out AError: string): Boolean;
begin
  Result := ReplaceHostFileBeneath(Pin.Root, Pin.RootIdentity, Pin.Route,
    OUTPUT_TEMPORARY_SUFFIX, ABytes, AError);
  if not Result and (Pos('was replaced', AError) > 0) then
    AError := Pin.Root + ' was replaced during the run';
end;

{ TSandboxHostInputs }

constructor TSandboxHostInputs.Create(const AFs: TSandboxVirtualFileSystem);
begin
  inherited Create;
  FFs := AFs;
  FOrigins := nil;
end;

destructor TSandboxHostInputs.Destroy;
begin
  FSpellings.Free;
  inherited Destroy;
end;

{ The canonical directory of an input as pinned: its WriteRoot, or for a
  config input the route's end below the config's directory. }
function OriginWriteDirectory(const AOrigin: TSandboxHostOrigin): string;
begin
  if AOrigin.WriteRoute = '' then
    Result := AOrigin.WriteRoot
  else
    Result := IncludeTrailingPathDelimiter(AOrigin.WriteRoot) +
      AOrigin.WriteRoute;
end;

function OriginRootPath(const AOrigin: TSandboxHostOrigin): string;
begin
  if AOrigin.IsDirectory then
    Result := AOrigin.HostPath
  else
    Result := ExcludeTrailingHostPathDelimiter(ExtractFileDir(
      AOrigin.HostPath));
end;

{ The origin of an input about to be copied, with which directory its
  write-back goes under. It is taken before a byte of the input is read: an
  identity taken after the copy would belong to whatever directory had the
  name by then, so an input swapped during the copy would be written back
  into its replacement. When the directory cannot be pinned now, the origin
  records why (IdentityProblem) and a write-back that would write under it
  writes nothing at all, rather than recording an identity that would match
  any directory. }
function TSandboxHostInputs.TakeOrigin(const AHostPath,
  ASandboxPath: string; const AIsDirectory, AReadWrite: Boolean;
  const APin: TSandboxHostPin): TSandboxHostOrigin;
var
  Identified: Boolean;
  Problem: string;
begin
  Result := Default(TSandboxHostOrigin);
  Result.SandboxPath := ASandboxPath;
  Result.HostPath := ExcludeTrailingHostPathDelimiter(AHostPath);
  Result.IsDirectory := AIsDirectory;
  Result.ReadWrite := AReadWrite;
  Problem := '';
  if APin.IsSet then
  begin
    Result.WriteRoot := APin.Root;
    Result.WriteRootIdentity := APin.RootIdentity;
    Result.WriteRoute := APin.Route;
    { The route is walked one name at a time, split through the code page
      (TryHostDirectoryIdentityBeneath, as the write): a name it cannot
      spell would be looked up as another one. }
    if not HostPathSurvivesCodePage(APin.Route) then
    begin
      Identified := False;
      Problem := 'its path has a character that this locale''s encoding ' +
        'cannot spell; run under a UTF-8 locale to write it back';
    end
    else
      Identified := TryHostDirectoryIdentityBeneath(APin.Root,
        APin.RootIdentity, APin.Route, Result.WriteRouteIdentity, Problem);
    { The pin was taken for the input as the config check found it: the
      input itself for a directory, its directory for a file. An input that
      has since turned from one into the other has a route that leads
      elsewhere, so paths under it would be written in the wrong place. }
    if Identified and not SameFileName(
       CanonicalOrExpanded(OriginRootPath(Result)),
       OriginWriteDirectory(Result)) then
    begin
      Identified := False;
      Problem := 'it is not the directory its config entry was checked ' +
        'against';
    end;
    { A config directory Windows gave no file ID for keeps its own refusal
      of each file under it (OriginIdentityProblem). }
    if not Identified and (HostDirectoryIdentityProblem(APin.Root,
       APin.RootIdentity) <> '') then
      Identified := True;
  end
  else
  begin
    Result.WriteRoot := CanonicalOrExpanded(OriginRootPath(Result));
    Result.WriteRoute := '';
    Identified := TryHostDirectoryIdentity(Result.WriteRoot,
      Result.WriteRootIdentity);
  end;
  if not Identified then
  begin
    if Problem = '' then
      Problem := 'it could not be identified';
    Result.IdentityProblem := Problem;
  end;
end;

procedure TSandboxHostInputs.AddOrigin(const AOrigin: TSandboxHostOrigin);
begin
  SetLength(FOrigins, Length(FOrigins) + 1);
  FOrigins[High(FOrigins)] := AOrigin;
end;

{ The input's directory still resolves to the one recorded before the copy,
  and is still that directory. }
function TSandboxHostInputs.OriginRootUnchanged(
  const AOrigin: TSandboxHostOrigin): Boolean;
var
  Identity: THostDirectoryIdentity;
  Problem: string;
begin
  { A pinned input: its route from the pinned directory must still lead,
    link-free, to a directory. }
  if AOrigin.WriteRoute <> '' then
    Exit(TryHostDirectoryIdentityBeneath(AOrigin.WriteRoot,
      AOrigin.WriteRootIdentity, AOrigin.WriteRoute, Identity, Problem) and
      SameDirectoryIdentity(Identity, AOrigin.WriteRouteIdentity));
  if CanonicalOrExpanded(OriginRootPath(AOrigin)) <> AOrigin.WriteRoot then
    Exit(False);
  if not TryHostDirectoryIdentity(AOrigin.WriteRoot, Identity) then
    Exit(False);
  Result := SameDirectoryIdentity(Identity, AOrigin.WriteRootIdentity);
end;

{ Why nothing is written back under AOrigin whatever the run did, or '':
  Windows would not identify its directory when it was copied, so a
  replacement could not be noticed. }
function OriginIdentityProblem(const AOrigin: TSandboxHostOrigin): string;
begin
  if AOrigin.IdentityProblem <> '' then
    Exit(AOrigin.IdentityProblem);
  Result := HostDirectoryIdentityProblem(OriginWriteDirectory(AOrigin),
    AOrigin.WriteRootIdentity);
  if Result = '' then
    Result := HostDirectoryIdentityProblem(OriginWriteDirectory(AOrigin),
      AOrigin.WriteRouteIdentity);
end;

procedure TSandboxHostInputs.CopyFile(const AHostPath, ASandboxPath: string);
begin
  FFs.MakeDirectory(SandboxParentPath(ASandboxPath), True);
  FFs.WriteAllBytes(ASandboxPath, ReadHostBytes(AHostPath));
end;

function TSandboxHostInputs.ListDirectory(const AHold: THostDirectoryHold;
  out AEntries: THostDirectoryEntries; out AError: string): Boolean;
begin
  Result := ListHeldHostDirectory(AHold, AEntries, AError);
end;

{ The directory AHostPath and everything below it, copied into
  ASandboxDirectory. Each directory is opened without following a link and
  held while it is listed and its entries are read, and each entry is opened
  in the held directory it was listed in, never by its path again
  (OpenHostDirectoryBeneath, ReadRegularHostFileBytesBeneath): a directory
  swapped for a link at any time during the copy is refused, or not found,
  instead of followed out of the tree
  ([ADR 0071](../../docs/adr/0071-reject-symlinks-in-sandbox-seed-imports.md)).
  A directory that cannot be opened or listed whole ends the copy with the
  system's reason, as an unreadable file does; an empty one is copied empty. }
procedure TSandboxHostInputs.CopyDirectory(const AHostPath,
  ASandboxDirectory: string);
var
  Hold: THostDirectoryHold;
  ErrorMessage: string;
begin
  FFs.MakeDirectory(ASandboxDirectory, True);
  case OpenHostDirectory(AHostPath, Hold, ErrorMessage) of
    hdoLink:
      RefuseLink(AHostPath);
    hdoFailed:
      RefuseUnreadable(AHostPath, ErrorMessage);
  end;
  try
    CopyHeldDirectoryContents(Hold, ASandboxDirectory);
  finally
    CloseHostDirectory(Hold);
  end;
end;

{ Each name is read as its UTF-8 bytes in every locale
  (ListHeldHostDirectory), the bytes write-back writes it as, so a file
  written back is the file that was copied. A name whose bytes are not
  UTF-8 has no such text: it is refused, as a link is, rather than copied
  under a name write-back would spell differently. }
procedure TSandboxHostInputs.CopyHeldDirectoryContents(
  const AHold: THostDirectoryHold; const ASandboxDirectory: string);
var
  Entries: THostDirectoryEntries;
  Child: THostDirectoryHold;
  HostChild, SandboxChild, ErrorMessage: string;
  Bytes: TBytes;
  I: Integer;
begin
  if not ListDirectory(AHold, Entries, ErrorMessage) then
    RefuseUnreadable(AHold.Path, ErrorMessage);
  for I := 0 to High(Entries) do
  begin
    HostChild := IncludeTrailingPathDelimiter(AHold.Path) + Entries[I].Name;
    if not Entries[I].HasText then
      raise ESandboxHostInputError.Create('Copy path has a name that is ' +
        'not UTF-8 (not supported): ' + HostChild);
    SandboxChild := SandboxJoinPath(ASandboxDirectory, Entries[I].Name);
    case Entries[I].Kind of
      hekLink:
        RefuseLink(HostChild);
      hekOther:
        RefuseSpecialFile(HostChild);
      hekDirectory:
      begin
        FFs.MakeDirectory(SandboxChild, True);
        case OpenHostDirectoryBeneath(AHold, Entries[I].Name, Child,
           ErrorMessage) of
          hdoLink:
            RefuseLink(HostChild);
          hdoFailed:
            RefuseUnreadable(HostChild, ErrorMessage);
        end;
        try
          CopyHeldDirectoryContents(Child, SandboxChild);
        finally
          CloseHostDirectory(Child);
        end;
      end;
    else
      { A regular file, or one the listing could not judge or that is gone
        since, which the read decides. }
      FFs.WriteAllBytes(SandboxChild, ReadBytesOrRefuse(
        ReadRegularHostFileBytesBeneath(AHold, Entries[I].Name, Bytes,
        ErrorMessage), Bytes, HostChild, ErrorMessage));
    end;
  end;
end;

function TSandboxHostInputs.CopyIn(const AHostPath, ASandboxPath: string;
  const AReadWrite: Boolean): string;
begin
  Result := CopyIn(AHostPath, ASandboxPath, AReadWrite,
    Default(TSandboxHostPin));
end;

function TSandboxHostInputs.CopyIn(const AHostPath, ASandboxPath: string;
  const AReadWrite: Boolean; const APin: TSandboxHostPin): string;
var
  HostPath: string;
  Kind: TCopyEntryKind;
  Origin: TSandboxHostOrigin;
begin
  { Strip any trailing separator before the symlink check: POSIX lstat()
    follows a final symlink when the path ends in '/', so without this a
    symlinked leaf would be rejected as `linkdir` but dereferenced as
    `linkdir/`. A root keeps its separator, which no link can be. }
  HostPath := ExcludeTrailingHostPathDelimiter(ExpandHostFileName(AHostPath));
  Kind := CopyEntryKind(HostPath);
  if Kind = cekLink then
    RefuseLink(HostPath);
  if Kind = cekMissing then
    raise ESandboxHostInputError.Create('Copy path does not exist: ' +
      HostPath);

  Result := FFs.Normalize(EnsureSandboxAbsolute(ASandboxPath));
  if Kind = cekDirectory then
  begin
    if FFs.IsFile(Result) then
      raise ESandboxHostInputError.CreateFmt(
        'Cannot copy directory %s to %s: the sandbox already has a file ' +
        'there', [HostPath, Result]);
    Origin := TakeOrigin(HostPath, Result, True, AReadWrite, APin);
    CopyDirectory(HostPath, Result);
    AddOrigin(Origin);
    Exit;
  end;

  if Kind = cekOther then
    RefuseSpecialFile(HostPath);
  if (Result = SANDBOX_SEPARATOR) or
     SandboxPathHasTrailingSeparator(ASandboxPath) or
     FFs.IsDirectory(Result) then
    Result := FFs.Normalize(SandboxJoinPath(Result,
      ExtractFileName(HostPath)));
  Origin := TakeOrigin(HostPath, Result, False, AReadWrite, APin);
  CopyFile(HostPath, Result);
  AddOrigin(Origin);
end;

function TSandboxHostInputs.SandboxPathOfHostFile(const AHostPath: string;
  out ASandboxPath: string): Boolean;
var
  FilePath, OriginPath, BestPath, Relative: string;
  I, Best, BestLength: Integer;
begin
  Result := False;
  ASandboxPath := '';
  FilePath := CanonicalOrExpanded(AHostPath);
  Best := -1;
  BestLength := -1;
  BestPath := '';
  for I := 0 to High(FOrigins) do
  begin
    OriginPath := CanonicalOrExpanded(FOrigins[I].HostPath);
    if FOrigins[I].IsDirectory then
    begin
      if (FilePath = OriginPath) or not HostPathIsWithin(FilePath,
         OriginPath) then
        Continue;
    end
    else if not HostPathIsWithin(FilePath, OriginPath) or
      (Length(FilePath) <> Length(OriginPath)) then
      Continue;
    if Length(OriginPath) > BestLength then
    begin
      Best := I;
      BestLength := Length(OriginPath);
      BestPath := OriginPath;
    end;
  end;
  if Best < 0 then
    Exit;

  if not FOrigins[Best].IsDirectory then
  begin
    ASandboxPath := FOrigins[Best].SandboxPath;
    Exit(True);
  end;
  Relative := HostPathBelow(FilePath, BestPath);
  Relative := StringReplace(Relative, PathDelim, SANDBOX_SEPARATOR,
    [rfReplaceAll]);
  ASandboxPath := FFs.Normalize(SandboxJoinPath(FOrigins[Best].SandboxPath,
    Relative));
  Result := True;
end;

function TSandboxHostInputs.BestOrigin(const ASandboxPath: string): Integer;
var
  I: Integer;
  Origin: TSandboxHostOrigin;
begin
  Result := -1;
  for I := 0 to High(FOrigins) do
  begin
    Origin := FOrigins[I];
    if not Origin.IsDirectory then
    begin
      if Origin.SandboxPath = ASandboxPath then
        if (Result < 0) or (Length(Origin.SandboxPath) >=
           Length(FOrigins[Result].SandboxPath)) then
          Result := I;
      Continue;
    end;

    if (ASandboxPath = Origin.SandboxPath) or
       ((Copy(ASandboxPath, 1, Length(Origin.SandboxPath)) =
         Origin.SandboxPath) and
        ((Origin.SandboxPath = SANDBOX_SEPARATOR) or
         (ASandboxPath[Length(Origin.SandboxPath) + 1] =
          SANDBOX_SEPARATOR))) then
      if (Result < 0) or (Length(Origin.SandboxPath) >
         Length(FOrigins[Result].SandboxPath)) then
        Result := I;
  end;
end;

function TSandboxHostInputs.HostPathForSandboxPath(
  const ASandboxPath: string; out AOrigin: TSandboxHostOrigin;
  out AHostPath: string): Boolean;
var
  Index: Integer;
  Relative: string;
begin
  Result := False;
  AHostPath := '';
  AOrigin := Default(TSandboxHostOrigin);
  Index := BestOrigin(ASandboxPath);
  if Index < 0 then
    Exit;
  AOrigin := FOrigins[Index];
  if not AOrigin.IsDirectory then
  begin
    AHostPath := AOrigin.HostPath;
    Exit(True);
  end;

  Relative := Copy(ASandboxPath, Length(AOrigin.SandboxPath) + 1, MaxInt);
  while (Relative <> '') and (Relative[1] = SANDBOX_SEPARATOR) do
    Delete(Relative, 1, 1);
  if Relative = '' then
    Exit;

  AHostPath := IncludeTrailingPathDelimiter(AOrigin.HostPath) +
    StringReplace(Relative, SANDBOX_SEPARATOR, PathDelim, [rfReplaceAll]);
  { The sandbox normalizes its own paths, so `Relative` cannot climb out on
    its own. Checking the result anyway costs nothing and means the guarantee
    does not depend on a normalizer in another unit. }
  Result := HostPathIsWithin(ExpandHostFileName(AHostPath), AOrigin.HostPath);
  if not Result then
    AHostPath := '';
end;

function TSandboxHostInputs.HasReadWriteInput: Boolean;
var
  I: Integer;
begin
  for I := 0 to High(FOrigins) do
    if FOrigins[I].ReadWrite then
      Exit(True);
  Result := False;
end;

{ What the plan does with AHostPath, a changed file under a read-write
  input whose recorded root is AWriteRoot. swaWrite when the write stays
  inside the root once symbolic links are resolved: the target itself is not
  a link, and its nearest ancestor the host resolves is inside the root.

  The walk steps up past a name the host reports missing, and past one too
  long for the host to resolve (ResolveHostRealPath's hrpTooLong): a
  directory can sit below a path that long, and the write goes one name at a
  time from the pinned root, with no such limit and following no link
  (ReplaceHostFileBeneath). An ancestor whose real path is unknown for
  another reason gives swaSkipUnknownRealPath. The write repeats the check
  component by component and is the one that holds: this one lets the plan
  report a file it can tell will be refused, instead of failing on it. }
function WriteBackActionFor(const AHostPath,
  AWriteRoot: string): TSandboxWriteBackAction;
var
  Ancestor, CanonicalAncestor: string;
  Kind: THostRealPathKind;
begin
  if HostPathIsSymlink(ExcludeTrailingPathDelimiter(AHostPath)) then
    Exit(swaSkipOutside);
  Ancestor := ExcludeTrailingHostPathDelimiter(ExtractFileDir(AHostPath));
  Kind := ResolveHostRealPath(Ancestor, CanonicalAncestor);
  while (Kind in [hrpMissing, hrpTooLong]) and (Ancestor <> '') and
     (ExtractFileDir(Ancestor) <> Ancestor) do
  begin
    Ancestor := ExcludeTrailingHostPathDelimiter(ExtractFileDir(Ancestor));
    Kind := ResolveHostRealPath(Ancestor, CanonicalAncestor);
  end;
  { It exists, or may, and where it leads is unknown. }
  if HostRealPathIsUnknown(Kind) then
    Exit(swaSkipUnknownRealPath);
  { Nothing up to the root resolves, or the host cannot canonicalize
    (Lakon/WASI, no links): the lexical check in HostPathForSandboxPath
    already holds. }
  if Kind <> hrpResolved then
    Exit(swaWrite);
  CanonicalAncestor := ExcludeTrailingHostPathDelimiter(CanonicalAncestor);
  if HostPathIsWithin(CanonicalAncestor, AWriteRoot) or
     HostPathIsWithin(AWriteRoot, CanonicalAncestor) then
    Result := swaWrite
  else
    Result := swaSkipOutside;
end;

function TSandboxHostInputs.PlanWriteBack(
  const ABaseline: TSandboxVirtualFileSystem): TSandboxWriteBackPlan;
var
  { Not a TStringList, whose items are AnsiStrings: a name with a lone
    surrogate would become another one. }
  Paths: TStringArray;
  PathCount: Integer;
  Origin: TSandboxHostOrigin;
  HostPath, BelowInput: string;
  I, Count: Integer;

  procedure Collect(const ADirectory: string);
  var
    Index: Integer;
    Listing: TSandboxFsStatArray;
  begin
    Listing := FFs.SnapshotList(ADirectory);
    for Index := 0 to High(Listing) do
      if Listing[Index].Kind = nkFile then
      begin
        if PathCount = Length(Paths) then
          SetLength(Paths, PathCount * 2 + PATH_CAPACITY_STEP);
        Paths[PathCount] := Listing[Index].Path;
        Inc(PathCount);
      end
      else
        Collect(Listing[Index].Path);
  end;

begin
  Result := nil;
  Paths := nil;
  PathCount := 0;
  Collect(SANDBOX_SEPARATOR);
  SetLength(Paths, PathCount);
  SortSandboxNames(Paths, True);
  SetLength(Result, PathCount);
  Count := 0;
  for I := 0 to PathCount - 1 do
  begin
    if Assigned(ABaseline) and ABaseline.IsFile(Paths[I]) and
       ABaseline.SnapshotSameBytes(Paths[I], FFs, Paths[I]) then
      Continue;

    Result[Count].SandboxPath := Paths[I];
    Result[Count].HostPath := '';
    Result[Count].OriginIndex := -1;
    Result[Count].RelativePath := '';
    if not HostPathForSandboxPath(Paths[I], Origin, HostPath) then
      Result[Count].Action := swaSkipNoOrigin
    else
    begin
      Result[Count].HostPath := HostPath;
      Result[Count].OriginIndex := BestOrigin(Paths[I]);
      Result[Count].RelativePath := HostPathBelow(HostPath,
        OriginRootPath(Origin));
      if Origin.WriteRoute <> '' then
        Result[Count].RelativePath := Origin.WriteRoute + PathDelim +
          Result[Count].RelativePath;
      { The names below the input are the sandbox's, checked as the script
        gave them and before anything converts them for the host. The plan
        records which of the two reasons it met, so the report never judges
        another part of the path than the plan did. }
      BelowInput := Copy(Paths[I], Length(Origin.SandboxPath) + 1, MaxInt);
      if not Origin.ReadWrite then
        Result[Count].Action := swaSkipReadOnly
      else if not HostPathIsWellFormed(BelowInput) then
        Result[Count].Action := swaSkipNameUnpairedSurrogate
      else if not HostPathSurvivesCodePage(BelowInput) then
        Result[Count].Action := swaSkipNameNotInCodePage
      else if not HostPathSurvivesCodePage(Result[Count].RelativePath) then
        Result[Count].Action := swaSkipHostPathNotInCodePage
      else
        Result[Count].Action := WriteBackActionFor(HostPath,
          OriginWriteDirectory(Origin));
    end;
    Inc(Count);
  end;
  SetLength(Result, Count);
end;

{ Where the names the sandbox gave begin in the path a write goes to below
  AOrigin's WriteRoot: after a config input's route, which the config named.
  Those names are written only as the host directory spells them
  (ReplaceHostFileBeneath's AFirstExactName), so a volume that folds letter
  case or Unicode normalisation cannot turn a new file into another spelling
  of a host file nothing wrote. A file input's own name is the one the user
  named and copy-in read, so a file input has no such names. }
function FirstNameBelowInput(const AOrigin: TSandboxHostOrigin): Integer;
var
  Parts: TStringList;
  Error: string;
begin
  if not AOrigin.IsDirectory then
    Exit(MaxInt);
  { counted by the split ReplaceHostFileBeneath makes of the whole path, so
    the index names the same part there; a route it cannot split fails that
    write anyway, and then every name is checked }
  if not TrySplitRelativeHostPath(AOrigin.WriteRoute, Parts, Error) then
    Exit(0);
  try
    Result := Parts.Count;
  finally
    Parts.Free;
  end;
end;

function TSandboxHostInputs.ApplyWriteBack(const APlan: TSandboxWriteBackPlan;
  const AReport: TStrings): Boolean;
var
  I, Written, Skipped: Integer;
  ErrorMessage, ReplacedLine: string;
  Ok, Replaced: Boolean;
  Origin: TSandboxHostOrigin;
begin
  Result := True;
  Written := 0;
  Skipped := 0;
  { each write-back lists afresh what the host directories hold }
  FreeAndNil(FSpellings);
  FSpellings := THostSpellingCache.Create;
  for I := 0 to High(APlan) do
    case APlan[I].Action of
      swaSkipNoOrigin:
      begin
        AReport.Add(WRITE_BACK_REPORT_PREFIX + APlan[I].SandboxPath +
          ' was not copied from the host, skipped');
        Inc(Skipped);
      end;
      swaSkipReadOnly:
      begin
        AReport.Add(WRITE_BACK_REPORT_PREFIX + APlan[I].SandboxPath +
          ' was copied without write-back, skipped (use --copy-rw to ' +
          'write it back)');
        Inc(Skipped);
      end;
      swaSkipOutside:
      begin
        AReport.Add(WRITE_BACK_REPORT_PREFIX + APlan[I].HostPath +
          ' is a symlink or resolves outside its input; refused');
        Inc(Skipped);
        Result := False;
      end;
      swaSkipUnknownRealPath:
      begin
        AReport.Add(WRITE_BACK_REPORT_PREFIX + APlan[I].HostPath +
          ' is below a path whose real path ' +
          HOST_REAL_PATH_UNKNOWN_CLAUSE + '; refused');
        Inc(Skipped);
        Result := False;
      end;
      swaSkipNameUnpairedSurrogate:
      begin
        AReport.Add(WRITE_BACK_REPORT_PREFIX + APlan[I].SandboxPath +
          ' has an unpaired surrogate in its name, which no host file ' +
          'name spells, skipped');
        Inc(Skipped);
        Result := False;
      end;
      swaSkipNameNotInCodePage:
      begin
        AReport.Add(WRITE_BACK_REPORT_PREFIX + APlan[I].SandboxPath +
          ' has a character in its name that this locale''s encoding ' +
          'cannot spell, skipped (run under a UTF-8 locale to write ' +
          'it back)');
        Inc(Skipped);
        Result := False;
      end;
      swaSkipHostPathNotInCodePage:
      begin
        AReport.Add(WRITE_BACK_REPORT_PREFIX + APlan[I].HostPath +
          ' has a character in its path that this locale''s encoding ' +
          'cannot spell, skipped (run under a UTF-8 locale to write ' +
          'it back)');
        Inc(Skipped);
        Result := False;
      end;
    end;

  { Every input written under must still be the directory that was copied.
    One that is not has been moved or swapped for a link while the run was
    going on, and one that could not be pinned when it was copied has no
    directory to compare against; a half-applied write-back is worse than
    none, so nothing is written. An input counts as written under when the
    run changed a file below it, also when that file is refused or skipped
    here: one skipped for its name would have been written under another
    locale, and the other inputs' files are not written beside a replaced
    input either way. }
  Replaced := False;
  for I := 0 to High(APlan) do
    if (APlan[I].Action in [swaWrite, swaSkipOutside,
       swaSkipUnknownRealPath, swaSkipNameUnpairedSurrogate,
       swaSkipNameNotInCodePage, swaSkipHostPathNotInCodePage]) and (APlan[I].OriginIndex >= 0) and
       FOrigins[APlan[I].OriginIndex].ReadWrite then
    begin
      Origin := FOrigins[APlan[I].OriginIndex];
      if Origin.IdentityProblem <> '' then
        ReplacedLine := WRITE_BACK_REPORT_PREFIX + OriginRootPath(Origin) +
          ' could not be pinned when it was copied (' +
          Origin.IdentityProblem + '); nothing written'
      else if (OriginIdentityProblem(Origin) = '') and
         not OriginRootUnchanged(Origin) then
        ReplacedLine := WRITE_BACK_REPORT_PREFIX + OriginRootPath(Origin) +
          ' was replaced during the run; nothing written'
      else
        Continue;
      if AReport.IndexOf(ReplacedLine) < 0 then
        AReport.Add(ReplacedLine);
      Replaced := True;
    end;
  if Replaced then
  begin
    for I := 0 to High(APlan) do
      if APlan[I].Action = swaWrite then
        Inc(Skipped);
    AReport.Add(Format('%s%d file(s) written, %d skipped',
      [WRITE_BACK_REPORT_PREFIX, 0, Skipped]));
    Exit(False);
  end;

  for I := 0 to High(APlan) do
  begin
    if APlan[I].Action <> swaWrite then
      Continue;
    Origin := FOrigins[APlan[I].OriginIndex];
    try
      { An input Windows would not identify gets nothing written. A pinned
        input's directory is checked again just before each write, as a
        command-line input's is by the write itself. }
      ErrorMessage := OriginIdentityProblem(Origin);
      if ErrorMessage <> '' then
        Ok := False
      else if (Origin.WriteRoute <> '') and not OriginRootUnchanged(Origin) then
      begin
        Ok := False;
        ErrorMessage := OriginRootPath(Origin) + ' was replaced during the run';
      end
      else
        Ok := ReplaceHostFileBeneath(Origin.WriteRoot, Origin.WriteRootIdentity,
        APlan[I].RelativePath, WRITE_BACK_TEMPORARY_SUFFIX,
        FirstNameBelowInput(Origin), FSpellings,
        FFs.SnapshotReadAllBytes(APlan[I].SandboxPath), ErrorMessage);
    except
      on E: Exception do
      begin
        ErrorMessage := E.Message;
        Ok := False;
      end;
    end;
    if Ok then
    begin
      AReport.Add(WRITE_BACK_REPORT_PREFIX + APlan[I].HostPath);
      Inc(Written);
    end
    else
    begin
      AReport.Add(WRITE_BACK_REPORT_PREFIX + APlan[I].HostPath + ': ' +
        ErrorMessage);
      Inc(Skipped);
      Result := False;
    end;
  end;

  AReport.Add(Format('%s%d file(s) written, %d skipped',
    [WRITE_BACK_REPORT_PREFIX, Written, Skipped]));
end;

end.
