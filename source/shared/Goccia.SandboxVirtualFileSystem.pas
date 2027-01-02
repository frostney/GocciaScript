{ Goccia.SandboxVirtualFileSystem - embeddable in-memory virtual filesystem.

  A self-contained POSIX-flavoured namespace that never touches the
  host disk. Designed for embedding in native FreePascal applications
  that want to run isolated commands against a private filesystem:

    - case-sensitive, '/'-separated paths; '..' clamps at root
      (chroot-jail semantics - there is no way to address the host)
    - a name is the UTF-16 text it was given, in every locale: names are
      kept and compared as UTF-16, never converted to the process code
      page, so two names that differ in any code unit are two entries
    - files are TBytes: a whole-file write holds exactly its bytes, writes
      through a handle grow the buffer by doubling, and a file made shorter
      gives its buffer back, so between two writes a buffer is never more
      than 64 bytes or twice its file's size, whichever is larger;
      directories are children sorted by name (deterministic listings in
      code point order, CompareSandboxNames)
    - streaming handles (TSandboxFsFile) with seek / truncate / append
    - a byte quota and a limit on the number of files and directories, so a
      sandboxed workload cannot balloon host memory; a name is at most
      MAX_SANDBOX_NAME_LENGTH long and a path MAX_SANDBOX_PATH_LENGTH,
      because they count towards neither. A write that a quota refuses
      changes nothing
    - Fork - deep-clone the whole tree for run-and-discard execution
      (copy-on-write is the optimisation path once the semantics are
      proven; a deep copy keeps the baseline semantics simple)
    - read-only paths (AddReadOnlyPath): subtrees an embedder marks so
      that every mutation in them raises ESandboxFsReadOnly, the way a
      read-only mount refuses writes

  Deliberately unsupported: symlinks, per-file permissions,
  hard links, thread safety, POSIX unlink-while-open (deleting an
  open file raises ESandboxFsBusy instead). }

unit Goccia.SandboxVirtualFileSystem;

{$I Goccia.inc}

interface

uses
  Classes,
  Generics.Collections,
  SysUtils;

const
  { The longest name of a file or directory, in UTF-16 code units: what
    macOS and Windows allow, and at least what Linux does. }
  MAX_SANDBOX_NAME_LENGTH = 255;
  { The longest path of a file or directory, in UTF-16 code units: twice what
    a call can name on Linux, so a deeper tree of the host's can still be
    copied in. A list of what changed holds each path whole. }
  MAX_SANDBOX_PATH_LENGTH = 8192;

type
  TStringArray = array of string;

  TSandboxFsNodeKind = (nkFile, nkDirectory);

  { Optional, non-owned clock used by the VFS.  Embedders can inject a
    deterministic clock; nil selects the host wall clock. }
  TSandboxFsClock = class
  public
    function Now: TDateTime; virtual; abstract;
  end;

  TSandboxFsStat = record
    Path: string;
    Name: string;
    Kind: TSandboxFsNodeKind;
    Size: Int64;
    AccessedAt: TDateTime;
    ModifiedAt: TDateTime;
    ChangedAt: TDateTime;
    BirthTime: TDateTime;
  end;

  TSandboxFsStatArray = array of TSandboxFsStat;

  TSandboxFsOpenMode = (omRead, omWrite, omReadWrite, omAppend);

  { What a caller of ResolvePath does with the path. }
  TSandboxFsPathUse = (
    { finds what is there }
    puFind,
    { deletes a whole tree }
    puDeleteTree,
    { writes a file, new or not }
    puWriteFile,
    { makes a directory, or gives something this name }
    puMakeDirectory);

  ESandboxFsError = class(Exception);
  ESandboxFsInvalidPath = class(ESandboxFsError);
  { A new name longer than MAX_SANDBOX_NAME_LENGTH, or a new path longer than
    MAX_SANDBOX_PATH_LENGTH. }
  ESandboxFsNameTooLong = class(ESandboxFsError);
  ESandboxFsNotFound = class(ESandboxFsError);
  ESandboxFsExists = class(ESandboxFsError);
  ESandboxFsNotADirectory = class(ESandboxFsError);
  ESandboxFsIsADirectory = class(ESandboxFsError);
  { A directory deleted by a call that deletes only files unless it is told to
    delete the tree. }
  ESandboxFsNotRecursive = class(ESandboxFsIsADirectory);
  ESandboxFsNotEmpty = class(ESandboxFsError);
  ESandboxFsBusy = class(ESandboxFsError);
  ESandboxFsQuotaExceeded = class(ESandboxFsError);
  { A mutation at or under a read-only path (AddReadOnlyPath). }
  ESandboxFsReadOnly = class(ESandboxFsError);

  TSandboxFsNode = class;

  { A directory's children, sorted by name with CompareSandboxNames. The
    node frees its children itself, since a move detaches a child and
    attaches it elsewhere, so the list owns none. }
  TSandboxFsNodeList = TObjectList<TSandboxFsNode>;

  TSandboxFsNode = class
  private
    FName: string;
    FKind: TSandboxFsNodeKind;
    FParent: TSandboxFsNode;
    FAccessedAt: TDateTime;
    FModifiedAt: TDateTime;
    FChangedAt: TDateTime;
    FBirthTime: TDateTime;
    FData: TBytes;
    FSize: Int64;
    FOpenCount: Integer;
    FChildren: TSandboxFsNodeList;
    function FullPath: string;
    { Binary search: the index of the child named AName, or where it would
      be inserted when there is none. }
    function FindChildIndex(const AName: string; out AIndex: Integer): Boolean;
    function FindChild(const AName: string): TSandboxFsNode;
    procedure AttachChild(const AChild: TSandboxFsNode;
      const ATime: TDateTime);
    { AttachChild for a child that nothing else holds: frees it when it cannot
      be attached. }
    procedure AdoptChild(const AChild: TSandboxFsNode;
      const ATime: TDateTime);
    procedure DetachChild(const AChild: TSandboxFsNode;
      const ATime: TDateTime);
    procedure CopyContent(const ASource: TSandboxFsNode);
    { A new node with what this one holds itself, without its children, and
      with all its times ATime. }
    function CopyAlone(const ATime: TDateTime): TSandboxFsNode;
    procedure CopyTimes(const ASource: TSandboxFsNode);
    { The entry after this one in the tree below ARoot, each directory before
      what it holds; nil after the last. A path can have thousands of names,
      and a function that calls itself for each would run out of a small
      native stack. }
    function NextIn(const ARoot: TSandboxFsNode): TSandboxFsNode;
  public
    constructor Create(const AName: string; const AKind: TSandboxFsNodeKind;
      const ATime: TDateTime);
    destructor Destroy; override;
  end;

  TSandboxFsFile = class;

  TSandboxRootClampCallback = procedure(const APath, ABase,
    ACanonicalPath: string) of object;

  TSandboxVirtualFileSystem = class
  private
    FRoot: TSandboxFsNode;
    FQuotaBytes: Int64;
    FNodeQuota: Integer;
    FUsedBytes: Int64;
    FNodeCount: Integer;
    FClock: TSandboxFsClock;
    FRootClampCallback: TSandboxRootClampCallback;
    FReadOnlyPaths: TStringArray;
    constructor CreateFork(const ASource: TSandboxVirtualFileSystem);
    function CurrentTime: TDateTime;
    function LookupNode(const ACanonicalPath: string): TSandboxFsNode;
    { Raises what is wrong with ACanonicalPath, which LookupNode does not
      find: ESandboxFsNotADirectory when it goes through a file, otherwise
      ESandboxFsNotFound. }
    procedure RaiseMissing(const ACanonicalPath: string);
    function RequireNode(const APath: string): TSandboxFsNode;
    function RequireDirectory(const APath: string): TSandboxFsNode;
    function RequireFile(const APath: string): TSandboxFsNode;
    function ResolveParent(const ACanonicalPath: string;
      out ALeafName: string): TSandboxFsNode;
    function StatOf(const ANode: TSandboxFsNode): TSandboxFsStat;
    { A copy of the tree. AKeepsTimes: with the times of each entry, as a
      snapshot of it; else all of ATime, which is also when ASource's entries
      were read. }
    function CloneTree(const ASource: TSandboxFsNode;
      const AKeepsTimes: Boolean; const ATime: TDateTime): TSandboxFsNode;
    function SubtreeBytes(const ANode: TSandboxFsNode): Int64;
    function SubtreeNodes(const ANode: TSandboxFsNode): Integer;
    function SubtreePathLength(const ANode: TSandboxFsNode): Integer;
    function SubtreeHasOpenHandles(const ANode: TSandboxFsNode): Boolean;
    procedure EnsureClosed(const ANode: TSandboxFsNode);
    function IsDescendantOf(const ANode, AAncestor: TSandboxFsNode): Boolean;
    procedure EnsureGrowth(const ADelta: Int64);
    procedure EnsureNodeGrowth(const ADelta: Integer);
    procedure GrowFile(const ANode: TSandboxFsNode; const ANewSize: Int64);
    procedure ValidateLeafName(const AName: string);
    { ABelow is the length of the longest path below ACanonicalPath that is
      to come with it. }
    procedure EnsurePathLength(const ACanonicalPath: string;
      const ABelow: Integer);
    { How many of ASegments' last entries do not exist. 0 too when a file is
      where a directory has to be. }
    function MissingSegments(const ASegments: TStringArray): Integer;
    { Refuses to make the last AMissing entries of the path ACanonicalPath,
      whose segments are ASegments. }
    procedure EnsureCreatable(const ACanonicalPath: string;
      const ASegments: TStringArray; const AMissing: Integer);
    { ABytes is what the caller goes on to write, which the byte quota has
      to allow before the file is made. }
    function CreateFileNode(const ACanonicalPath: string;
      const ABytes: Int64): TSandboxFsNode;
    { Open for a caller that goes on to write ABytes: when the byte quota
      refuses them, no file is made and none is emptied. }
    function OpenToWrite(const APath: string;
      const AMode: TSandboxFsOpenMode; const ABytes: Int64): TSandboxFsFile;
    function IsReadOnlyCanonical(const ACanonicalPath: string): Boolean;
    function HoldsReadOnlyCanonical(const ACanonicalPath: string): Boolean;
    procedure EnsureWritable(const ACanonicalPath: string);
    procedure EnsurePathGiven(const APath: string);
    procedure EnsureTreeWritable(const ACanonicalPath: string;
      const AIsDirectory: Boolean);
  public
    constructor Create(const AQuotaBytes: Int64;
      const ANodeQuota: Integer; const AClock: TSandboxFsClock = nil); overload;
    constructor Create(const AQuotaBytes: Int64 = 16 * 1024 * 1024;
      const AClock: TSandboxFsClock = nil); overload;
    destructor Destroy; override;

    { Canonicalize APath against ABase ('/'-rooted). Collapses '.',
      resolves '..' with clamping at root, rejects NUL bytes. }
    function Normalize(const APath: string;
      const ABase: string = '/'): string;
    { Normalize for a path that is only compared, never opened: a '..' that
      stops at root is left to the caller and not reported. }
    function Canonicalize(const APath, ABase: string;
      out AClampedAtRoot: Boolean): string;

    { The canonical path of APath, checked step by step as Linux and macOS
      resolve a path, and so Node there: each name that something follows,
      a name, '.', '..' or a last '/', has to be a directory that is there.
      Normalize only reads the text, so to it '/file.txt/../a' and
      '/missing/../a' are '/a'. Raises ESandboxFsNotADirectory for a file on
      the way, ESandboxFsNotFound for a missing directory or an empty APath,
      ESandboxFsIsADirectory for a file to write whose path is a directory's
      and ESandboxFsInvalidPath for a tree to delete whose path ends in '.'.
      Whether the last name is there is left to the caller's operation. }
    function ResolvePath(const APath, ABase: string;
      const AUse: TSandboxFsPathUse): string;

    function Exists(const APath: string): Boolean;
    function IsFile(const APath: string): Boolean;
    function IsDirectory(const APath: string): Boolean;
    function Stat(const APath: string): TSandboxFsStat;
    function List(const APath: string): TSandboxFsStatArray;

    procedure MakeDirectory(const APath: string;
      const ARecursive: Boolean = False);
    { Makes the directory APath and those missing on the way to it, as a
      recursive mkdir of Node's does: one that a later '..' leaves again is
      made too. The start of APath that names the first one made, '' when
      all were there. }
    function MakeDirectoryTree(const APath, ABase: string): string;
    procedure DeletePath(const APath: string;
      const ARecursive: Boolean = False);
    { Deletes everything in the directory APath, not the root, and keeps the
      directory. A refused call deletes nothing. }
    procedure EmptyDirectory(const APath: string);
    { Gives ASource the path ADestination, as rename does on Linux and macOS
      and so in Node: a file replaces a file and a directory an empty
      directory. Raises ESandboxFsIsADirectory for a file onto a directory,
      ESandboxFsNotADirectory for a directory onto a file and
      ESandboxFsNotEmpty for a directory onto one that holds something, and
      for anything onto a directory that holds it. }
    procedure RenamePath(const ASource, ADestination: string);
    { Gives a copy of ASource the path ADestination. Only a file can be there
      already, for a file to replace. }
    procedure CopyPath(const ASource, ADestination: string;
      const ARecursive: Boolean = False);
    procedure Touch(const APath: string);

    { Marks APath (not empty) and everything under it read-only, whether or
      not it exists yet. Writing, truncating, creating, touching, deleting,
      moving or copying at or under it raises ESandboxFsReadOnly, and so do
      deleting or moving a directory that holds it and moving or copying a
      directory to where it would land under it. Reads are unaffected.
      Marks cannot be removed; forks keep them. }
    procedure AddReadOnlyPath(const APath: string);
    { Whether APath is at or under a read-only path. }
    function IsReadOnly(const APath: string): Boolean;

    procedure WriteAllBytes(const APath: string; const AData: TBytes);
    { WriteAllBytes that also makes the directories the file needs. A refused
      one makes none. }
    procedure StoreAllBytes(const APath: string; const AData: TBytes);
    procedure WriteAllText(const APath: string; const AText: string);
    procedure AppendAllBytes(const APath: string; const AData: TBytes);
    procedure AppendAllText(const APath: string; const AText: string);
    function ReadAllBytes(const APath: string): TBytes;
    function ReadAllText(const APath: string): string;

    { Non-observing reads for baselines, diffing, and diagnostics. }
    function SnapshotList(const APath: string): TSandboxFsStatArray;
    { The path of every entry, the root included, or with AFilesOnly of every
      file. }
    function SnapshotPaths(const AFilesOnly: Boolean): TStringArray;
    function SnapshotReadAllBytes(const APath: string): TBytes;
    function SnapshotReadAllText(const APath: string): string;
    { The bytes the file APath's buffer holds: its size after WriteAllBytes
      or WriteAllText, up to 64 bytes or twice its size, whichever is larger,
      after writes through a handle, which double the buffer. }
    function SnapshotAllocatedBytes(const APath: string): Int64;
    { Whether the file APath and the file AOtherPath in AOther hold the same
      bytes, compared in place a machine word at a time without copying
      either. Non-observing, like the other snapshot reads. }
    function SnapshotSameBytes(const APath: string;
      const AOther: TSandboxVirtualFileSystem;
      const AOtherPath: string): Boolean;

    function Open(const APath: string;
      const AMode: TSandboxFsOpenMode): TSandboxFsFile;

    { Deep-clone the entire tree into an independent filesystem.
      Open handles are not carried across; quota settings are. }
    function Fork: TSandboxVirtualFileSystem;

    property QuotaBytes: Int64 read FQuotaBytes write FQuotaBytes;
    property NodeQuota: Integer read FNodeQuota write FNodeQuota;
    property UsedBytes: Int64 read FUsedBytes;
    property NodeCount: Integer read FNodeCount;
    property RootClampCallback: TSandboxRootClampCallback
      read FRootClampCallback write FRootClampCallback;
  end;

  TSandboxFsFile = class
  private
    FFs: TSandboxVirtualFileSystem;
    FNode: TSandboxFsNode;
    FMode: TSandboxFsOpenMode;
    FPosition: Int64;
    FClosed: Boolean;
    function GetSize: Int64;
    function GetPath: string;
  public
    constructor Create(const AFs: TSandboxVirtualFileSystem; const ANode: TSandboxFsNode;
      const AMode: TSandboxFsOpenMode);
    destructor Destroy; override;

    function Read(var ABuffer; const ACount: Integer): Integer;
    function Write(const ABuffer; const ACount: Integer): Integer;
    function Seek(const AOffset: Int64;
      const AOrigin: TSeekOrigin): Int64;
    procedure Truncate(const ASize: Int64);
    procedure Close;

    function ReadText(const ACount: Integer): string;
    procedure WriteText(const AText: string);

    property Position: Int64 read FPosition;
    property Size: Int64 read GetSize;
    property Path: string read GetPath;
    property Mode: TSandboxFsOpenMode read FMode;
  end;

function SandboxFsKindName(const AKind: TSandboxFsNodeKind): string;
function SandboxHumanBytes(const ABytes: Int64): string;
function SandboxDateTimeToUnixMilliseconds(const AValue: TDateTime): Double;
{ The TDateTime of an instant given in nanoseconds since the Unix epoch, the
  unit host clocks report; a TSandboxFsClock built over such a clock returns
  this from Now. }
function SandboxUnixNanosecondsToDateTime(
  const AEpochNanoseconds: Int64): TDateTime;
{ APath with each '\' replaced by '/', code unit by code unit: the text
  stays UTF-16 and nothing else in it changes. }
function NormalizeSandboxPathSeparators(const APath: string): string;
{ Path texts, with either separator: none of these looks at the files or
  resolves '.' and '..'. APath from the root when it is relative. }
function EnsureSandboxAbsolute(const APath: string): string;
function SandboxPathHasTrailingSeparator(const APath: string): Boolean;
{ The last name in APath as it is written, '.' and '..' included. '' for the
  root. }
function SandboxPathLastName(const APath: string): string;
function SandboxJoinPath(const ABase, AName: string): string;

{ The order of sandbox names and paths: by Unicode code point, which for
  well-formed text is the order of their UTF-8 bytes, compared code unit by
  code unit without converting either string. A surrogate code unit ranks
  above U+FFFF, so a surrogate pair sorts by the code point it encodes. An
  unpaired high surrogate ranks as the first unit of a pair would: with
  the characters above U+FFFF that start with it, and before any of them
  when the next unit is not a low surrogate. An unpaired low surrogate ranks
  above every pair. AFoldASCIICase compares the letters A to Z as a to z,
  and nothing else. Negative, zero or positive, as CompareStr. }
function CompareSandboxNames(const A, B: string;
  const AFoldASCIICase: Boolean = False): Integer;
{ Sorts APaths by CompareSandboxNames, stably. }
procedure SortSandboxNames(var APaths: TStringArray;
  const AFoldASCIICase: Boolean = False);

type
  { Orders two sandbox names or paths. Negative, zero or positive, as
    CompareStr. }
  TSandboxNameComparison = function(const A, B: string): Integer;

{ Sorts AItems by ACompare, stably: items that compare as equal keep the
  order they came in. The one merge sort behind SortSandboxNames and
  Goccia.SandboxGlob's SortSandboxPaths. }
procedure SortSandboxStrings(var AItems: TStringArray;
  const ACompare: TSandboxNameComparison);

implementation

uses
  Math,

  Goccia.TextEncoding,
  Goccia.TimingUtils;

const
  PathSeparator = '/';
  AlternatePathSeparator = '\';
  MillisecondsPerDay = 24 * 60 * 60 * 1000;
  { how much of a name or path that is too long its error shows }
  SHOWN_NAME_LENGTH = 32;

function NormalizeSandboxPathSeparators(const APath: string): string;
var
  Index: Integer;
begin
  { A path with no '\' is returned as it is, without a copy. }
  Result := APath;
  if Pos(AlternatePathSeparator, Result) = 0 then
    Exit;
  UniqueString(Result);
  for Index := 1 to Length(Result) do
    if Result[Index] = AlternatePathSeparator then
      Result[Index] := PathSeparator;
end;

function EnsureSandboxAbsolute(const APath: string): string;
begin
  Result := NormalizeSandboxPathSeparators(APath);
  if (Result = '') or (Result[1] <> PathSeparator) then
    Result := PathSeparator + Result;
end;

function SandboxPathHasTrailingSeparator(const APath: string): Boolean;
var
  Path: string;
begin
  Path := NormalizeSandboxPathSeparators(APath);
  Result := (Path <> '') and (Path[Length(Path)] = PathSeparator);
end;

function SandboxPathLastName(const APath: string): string;
var
  Path: string;
  First: Integer;
  Last: Integer;
begin
  Path := NormalizeSandboxPathSeparators(APath);
  Last := Length(Path);
  while (Last > 0) and (Path[Last] = PathSeparator) do
    Dec(Last);
  First := Last;
  while (First > 0) and (Path[First] <> PathSeparator) do
    Dec(First);
  Result := Copy(Path, First + 1, Last - First);
end;

function SandboxJoinPath(const ABase, AName: string): string;
begin
  Result := NormalizeSandboxPathSeparators(ABase);
  if Result <> PathSeparator then
    Result := Result + PathSeparator;
  Result := Result + AName;
end;

{ '/' for a path at the root, and for the root. }
function SandboxParentPath(const APath: string): string;
var
  Path: string;
  SlashIndex: Integer;
begin
  Path := NormalizeSandboxPathSeparators(APath);
  SlashIndex := Length(Path);
  while (SlashIndex > 1) and (Path[SlashIndex] <> PathSeparator) do
    Dec(SlashIndex);
  if SlashIndex > 1 then
    Result := Copy(Path, 1, SlashIndex - 1)
  else
    Result := PathSeparator;
end;

const
  { Added to twice the count when a path's segment array grows. }
  SEGMENT_CAPACITY_STEP = 4;
  FIRST_SURROGATE = $D800;
  FIRST_AFTER_SURROGATES = $E000;
  { What moves a surrogate above the code units U+E000 to U+FFFF and those
    down into the place the surrogates leave. }
  SURROGATE_RANK_SHIFT = FIRST_AFTER_SURROGATES - FIRST_SURROGATE;
  SURROGATE_RANK_RAISE = $10000 - FIRST_AFTER_SURROGATES;

function CodeUnitRank(const AUnit: Cardinal): Cardinal; inline;
begin
  if AUnit >= FIRST_AFTER_SURROGATES then
    Result := AUnit - SURROGATE_RANK_SHIFT
  else if AUnit >= FIRST_SURROGATE then
    Result := AUnit + SURROGATE_RANK_RAISE
  else
    Result := AUnit;
end;

function CompareSandboxNames(const A, B: string;
  const AFoldASCIICase: Boolean): Integer;
var
  Index, Shorter: Integer;
  Left, Right: Cardinal;
begin
  Shorter := Length(A);
  if Length(B) < Shorter then
    Shorter := Length(B);
  for Index := 1 to Shorter do
  begin
    Left := Ord(A[Index]);
    Right := Ord(B[Index]);
    if Left = Right then
      Continue;
    if AFoldASCIICase then
    begin
      if CharInSet(A[Index], ['A'..'Z']) then
        Inc(Left, Ord('a') - Ord('A'));
      if CharInSet(B[Index], ['A'..'Z']) then
        Inc(Right, Ord('a') - Ord('A'));
      if Left = Right then
        Continue;
    end;
    if CodeUnitRank(Left) < CodeUnitRank(Right) then
      Exit(-1);
    Exit(1);
  end;
  if Length(A) < Length(B) then
    Result := -1
  else if Length(A) > Length(B) then
    Result := 1
  else
    Result := 0;
end;

function CompareSandboxNamesExactly(const A, B: string): Integer;
begin
  Result := CompareSandboxNames(A, B, False);
end;

function CompareSandboxNamesFoldingASCIICase(const A, B: string): Integer;
begin
  Result := CompareSandboxNames(A, B, True);
end;

procedure MergeSortStrings(var AItems, AScratch: TStringArray;
  const ALow, AHigh: Integer; const ACompare: TSandboxNameComparison);
var
  Middle, Left, Right, Target: Integer;
begin
  if AHigh <= ALow then
    Exit;
  Middle := (ALow + AHigh) div 2;
  MergeSortStrings(AItems, AScratch, ALow, Middle, ACompare);
  MergeSortStrings(AItems, AScratch, Middle + 1, AHigh, ACompare);
  Left := ALow;
  Right := Middle + 1;
  Target := ALow;
  while (Left <= Middle) and (Right <= AHigh) do
  begin
    if ACompare(AItems[Right], AItems[Left]) < 0 then
    begin
      AScratch[Target] := AItems[Right];
      Inc(Right);
    end
    else
    begin
      AScratch[Target] := AItems[Left];
      Inc(Left);
    end;
    Inc(Target);
  end;
  while Left <= Middle do
  begin
    AScratch[Target] := AItems[Left];
    Inc(Left);
    Inc(Target);
  end;
  while Right <= AHigh do
  begin
    AScratch[Target] := AItems[Right];
    Inc(Right);
    Inc(Target);
  end;
  for Target := ALow to AHigh do
    AItems[Target] := AScratch[Target];
end;

procedure SortSandboxStrings(var AItems: TStringArray;
  const ACompare: TSandboxNameComparison);
var
  Scratch: TStringArray;
begin
  Scratch := nil;
  SetLength(Scratch, Length(AItems));
  MergeSortStrings(AItems, Scratch, 0, High(AItems), ACompare);
end;

procedure SortSandboxNames(var APaths: TStringArray;
  const AFoldASCIICase: Boolean);
begin
  if AFoldASCIICase then
    SortSandboxStrings(APaths, CompareSandboxNamesFoldingASCIICase)
  else
    SortSandboxStrings(APaths, CompareSandboxNamesExactly);
end;

function SandboxFsKindName(const AKind: TSandboxFsNodeKind): string;
begin
  if AKind = nkDirectory then
    Result := 'directory'
  else
    Result := 'file';
end;

function SandboxHumanBytes(const ABytes: Int64): string;
const
  Units: array[0..4] of string = ('B', 'KiB', 'MiB', 'GiB', 'TiB');
var
  Value: Double;
  UnitIndex: Integer;
begin
  Value := ABytes;
  UnitIndex := 0;
  while (Value >= 1024) and (UnitIndex < High(Units)) do
  begin
    Value := Value / 1024;
    Inc(UnitIndex);
  end;
  if UnitIndex = 0 then
    Result := Format('%d %s', [ABytes, Units[UnitIndex]])
  else
    Result := Format('%.1f %s', [Value, Units[UnitIndex]]);
end;

function SandboxDateTimeToUnixMilliseconds(const AValue: TDateTime): Double;
const
  LAST_MILLISECOND = High(Int64) div 1000000;
var
  Whole: Int64;
begin
  Result := (AValue - EncodeDate(1970, 1, 1)) * MillisecondsPerDay;
  { a TDateTime is a Double of days, which holds an instant of these centuries to about a microsecond. One
    that is stored as a whole millisecond is comes back as that millisecond }
  if not (Abs(Result) < LAST_MILLISECOND) then Exit;
  Whole := Round(Result);
  if SandboxUnixNanosecondsToDateTime(Whole * 1000000) = AValue then
    Result := Whole;
end;

function SandboxUnixNanosecondsToDateTime(
  const AEpochNanoseconds: Int64): TDateTime;
var
  EpochSeconds: Int64;
  WholeDays: Int64;
  SecondsOfDay: Int64;
  SecondsOfDayValue: Double;
  NanosecondRemainderValue: Double;
begin
  EpochSeconds := AEpochNanoseconds div 1000000000;
  WholeDays := EpochSeconds div (24 * 60 * 60);
  SecondsOfDay := EpochSeconds mod (24 * 60 * 60);
  SecondsOfDayValue := SecondsOfDay;
  NanosecondRemainderValue := AEpochNanoseconds mod 1000000000;
  Result := EncodeDate(1970, 1, 1) + WholeDays +
    (SecondsOfDayValue / (24 * 60 * 60)) +
    (NanosecondRemainderValue / (MillisecondsPerDay * 1000000.0));
end;

function SplitPath(const ACanonicalPath: string): TStringArray;
var
  Count: Integer;
  Start: Integer;
  Index: Integer;
begin
  Result := nil;
  Count := 0;
  Start := 2;
  for Index := 2 to Length(ACanonicalPath) + 1 do
    if (Index > Length(ACanonicalPath)) or
      (ACanonicalPath[Index] = PathSeparator) then
    begin
      if Index > Start then
      begin
        SetLength(Result, Count + 1);
        Result[Count] := Copy(ACanonicalPath, Start, Index - Start);
        Inc(Count);
      end;
      Start := Index + 1;
    end;
end;

{ The canonical path of the entry ALeafName in the directory AParent. }
function ChildPath(const AParent: TSandboxFsNode;
  const ALeafName: string): string;
begin
  if AParent.FParent = nil then
    Result := PathSeparator + ALeafName
  else
    Result := AParent.FullPath + PathSeparator + ALeafName;
end;

{ TSandboxFsNode }

constructor TSandboxFsNode.Create(const AName: string;
  const AKind: TSandboxFsNodeKind; const ATime: TDateTime);
begin
  inherited Create;
  FName := AName;
  FKind := AKind;
  FAccessedAt := ATime;
  FModifiedAt := ATime;
  FChangedAt := ATime;
  FBirthTime := ATime;
  { Not a TStringList, whose items are AnsiStrings: names that differ only
    in a lone surrogate would be one key. }
  if AKind = nkDirectory then
    FChildren := TSandboxFsNodeList.Create(False);
end;

destructor TSandboxFsNode.Destroy;
var
  Node, Parent: TSandboxFsNode;
begin
  if Assigned(FChildren) then
  begin
    { From the last entry of the deepest directory up, so that each one that
      is freed holds nothing any more. }
    Node := Self;
    while (Node <> Self) or (FChildren.Count > 0) do
      if Assigned(Node.FChildren) and (Node.FChildren.Count > 0) then
        Node := Node.FChildren[Node.FChildren.Count - 1]
      else
      begin
        Parent := Node.FParent;
        Parent.FChildren.Delete(Parent.FChildren.Count - 1);
        Node.Free;
        Node := Parent;
      end;
    FChildren.Free;
  end;
  inherited Destroy;
end;

function TSandboxFsNode.FullPath: string;
var
  Node: TSandboxFsNode;
  Size, Start: Integer;
begin
  if FParent = nil then
    Exit(PathSeparator);
  Size := 0;
  Node := Self;
  while Node.FParent <> nil do
  begin
    Inc(Size, 1 + Length(Node.FName));
    Node := Node.FParent;
  end;
  SetLength(Result, Size);
  Start := Size + 1;
  Node := Self;
  while Node.FParent <> nil do
  begin
    Dec(Start, Length(Node.FName));
    if Node.FName <> '' then
      System.Move(Node.FName[1], Result[Start],
        Length(Node.FName) * SizeOf(Char));
    Dec(Start);
    Result[Start] := PathSeparator;
    Node := Node.FParent;
  end;
end;

function TSandboxFsNode.NextIn(const ARoot: TSandboxFsNode): TSandboxFsNode;
var
  Node: TSandboxFsNode;
  Index: Integer;
begin
  if Assigned(FChildren) and (FChildren.Count > 0) then
    Exit(FChildren[0]);
  Node := Self;
  while Node <> ARoot do
  begin
    if Node.FParent.FindChildIndex(Node.FName, Index) and
      (Index + 1 < Node.FParent.FChildren.Count) then
      Exit(Node.FParent.FChildren[Index + 1]);
    Node := Node.FParent;
  end;
  Result := nil;
end;

function TSandboxFsNode.FindChildIndex(const AName: string;
  out AIndex: Integer): Boolean;
var
  First, Last, Middle, Order: Integer;
begin
  First := 0;
  Last := FChildren.Count - 1;
  while First <= Last do
  begin
    Middle := (First + Last) div 2;
    Order := CompareSandboxNames(FChildren[Middle].FName, AName);
    if Order = 0 then
    begin
      AIndex := Middle;
      Exit(True);
    end;
    if Order < 0 then
      First := Middle + 1
    else
      Last := Middle - 1;
  end;
  AIndex := First;
  Result := False;
end;

function TSandboxFsNode.FindChild(const AName: string): TSandboxFsNode;
var
  Index: Integer;
begin
  Result := nil;
  if Assigned(FChildren) and FindChildIndex(AName, Index) then
    Result := FChildren[Index];
end;

procedure TSandboxFsNode.AttachChild(const AChild: TSandboxFsNode;
  const ATime: TDateTime);
var
  Index: Integer;
begin
  if FindChildIndex(AChild.FName, Index) then
    raise ESandboxFsExists.CreateFmt('%s: already exists',
      [ChildPath(Self, AChild.FName)]);
  FChildren.Insert(Index, AChild);
  AChild.FParent := Self;
  FModifiedAt := ATime;
  FChangedAt := ATime;
end;

procedure TSandboxFsNode.AdoptChild(const AChild: TSandboxFsNode;
  const ATime: TDateTime);
begin
  try
    AttachChild(AChild, ATime);
  except
    AChild.Free;
    raise;
  end;
end;

procedure TSandboxFsNode.CopyContent(const ASource: TSandboxFsNode);
begin
  FSize := ASource.FSize;
  SetLength(FData, FSize);
  if FSize > 0 then
    System.Move(ASource.FData[0], FData[0], FSize);
end;

function TSandboxFsNode.CopyAlone(const ATime: TDateTime): TSandboxFsNode;
begin
  Result := TSandboxFsNode.Create(FName, FKind, ATime);
  try
    if FKind = nkFile then
      Result.CopyContent(Self);
  except
    Result.Free;
    raise;
  end;
end;

procedure TSandboxFsNode.CopyTimes(const ASource: TSandboxFsNode);
begin
  FAccessedAt := ASource.FAccessedAt;
  FModifiedAt := ASource.FModifiedAt;
  FChangedAt := ASource.FChangedAt;
  FBirthTime := ASource.FBirthTime;
end;

procedure TSandboxFsNode.DetachChild(const AChild: TSandboxFsNode;
  const ATime: TDateTime);
var
  Index: Integer;
begin
  if FindChildIndex(AChild.FName, Index) then
    FChildren.Delete(Index);
  AChild.FParent := nil;
  FModifiedAt := ATime;
  FChangedAt := ATime;
end;

{ TSandboxVirtualFileSystem }

constructor TSandboxVirtualFileSystem.Create(const AQuotaBytes: Int64;
  const ANodeQuota: Integer; const AClock: TSandboxFsClock);
begin
  inherited Create;
  FClock := AClock;
  FRoot := TSandboxFsNode.Create('', nkDirectory, CurrentTime);
  FQuotaBytes := AQuotaBytes;
  FNodeQuota := ANodeQuota;
  FUsedBytes := 0;
  FNodeCount := 0;
end;

constructor TSandboxVirtualFileSystem.Create(const AQuotaBytes: Int64;
  const AClock: TSandboxFsClock);
begin
  Create(AQuotaBytes, 4096, AClock);
end;

constructor TSandboxVirtualFileSystem.CreateFork(
  const ASource: TSandboxVirtualFileSystem);
begin
  inherited Create;
  FClock := ASource.FClock;
  FRoot := CloneTree(ASource.FRoot, True, 0);
  FQuotaBytes := ASource.FQuotaBytes;
  FNodeQuota := ASource.FNodeQuota;
  FUsedBytes := ASource.FUsedBytes;
  FNodeCount := ASource.FNodeCount;
  FReadOnlyPaths := Copy(ASource.FReadOnlyPaths);
end;

function TSandboxVirtualFileSystem.CurrentTime: TDateTime;
begin
  if Assigned(FClock) then
    Result := FClock.Now
  else
    Result := SandboxUnixNanosecondsToDateTime(GetEpochNanoseconds);
end;

destructor TSandboxVirtualFileSystem.Destroy;
begin
  FRoot.Free;
  inherited Destroy;
end;

function TSandboxVirtualFileSystem.Normalize(const APath: string;
  const ABase: string): string;
var
  ClampedAtRoot: Boolean;
begin
  Result := Canonicalize(APath, ABase, ClampedAtRoot);
  if ClampedAtRoot and Assigned(FRootClampCallback) then
    FRootClampCallback(APath, ABase, Result);
end;

function TSandboxVirtualFileSystem.Canonicalize(const APath, ABase: string;
  out AClampedAtRoot: Boolean): string;
var
  Path: string;
  Base: string;
  Combined: string;
  { Not a TStringList, which would hand each name through the process code
    page. }
  Segments: TStringArray;
  SegmentCount: Integer;
  Segment: string;
  Start: Integer;
  Index: Integer;

  procedure PushSegment(const AValue: string);
  begin
    if (AValue = '') or (AValue = '.') then
      Exit;
    if AValue = '..' then
    begin
      if SegmentCount > 0 then
        Dec(SegmentCount)
      else
        AClampedAtRoot := True;
      { at root, '..' clamps - the jail has no upstairs }
      Exit;
    end;
    if SegmentCount = Length(Segments) then
      SetLength(Segments, SegmentCount * 2 + SEGMENT_CAPACITY_STEP);
    Segments[SegmentCount] := AValue;
    Inc(SegmentCount);
  end;

begin
  AClampedAtRoot := False;
  Path := NormalizeSandboxPathSeparators(APath);
  Base := NormalizeSandboxPathSeparators(ABase);
  if (Pos(#0, Path) > 0) or (Pos(#0, Base) > 0) then
    raise ESandboxFsInvalidPath.Create('path contains a NUL byte');
  if (Length(Path) > 0) and (Path[1] = PathSeparator) then
    Combined := Path
  else if Path = '' then
    Combined := Base
  else
    Combined := Base + PathSeparator + Path;

  Segments := nil;
  SegmentCount := 0;
  Start := 1;
  for Index := 1 to Length(Combined) + 1 do
    if (Index > Length(Combined)) or
      (Combined[Index] = PathSeparator) then
    begin
      Segment := Copy(Combined, Start, Index - Start);
      PushSegment(Segment);
      Start := Index + 1;
    end;

  Result := '';
  for Index := 0 to SegmentCount - 1 do
    Result := Result + PathSeparator + Segments[Index];
  if Result = '' then
    Result := PathSeparator;
end;

function TSandboxVirtualFileSystem.ResolvePath(const APath, ABase: string;
  const AUse: TSandboxFsPathUse): string;
const
  MAKING_USES = [puWriteFile, puMakeDirectory];
var
  Path: string;
  Segment: string;
  { nil when the last name so far is not there }
  Node: TSandboxFsNode;
  Start: Integer;
  Index: Integer;

  { Before a refusal, since what is made at a read-only path is refused as
    that, whatever is missing on the way. }
  procedure RefuseReadOnly;
  begin
    if AUse in MAKING_USES then
      EnsureWritable(Result);
  end;

  procedure RequireDirectorySoFar;
  begin
    if Assigned(Node) and (Node.FKind = nkDirectory) then
      Exit;
    RefuseReadOnly;
    if Node = nil then
      raise ESandboxFsNotFound.CreateFmt('%s: no such file or directory',
        [Result]);
    raise ESandboxFsNotADirectory.CreateFmt('%s: not a directory',
      [Node.FullPath]);
  end;

begin
  Result := Normalize(APath, ABase);
  EnsurePathGiven(APath);
  Path := NormalizeSandboxPathSeparators(APath);
  if Path[1] <> PathSeparator then
    Path := NormalizeSandboxPathSeparators(ABase) + PathSeparator + Path;

  Node := FRoot;
  Segment := '';
  Start := 1;
  for Index := 1 to Length(Path) + 1 do
    if (Index > Length(Path)) or (Path[Index] = PathSeparator) then
    begin
      if Index > Start then
      begin
        RequireDirectorySoFar;
        Segment := Copy(Path, Start, Index - Start);
        if Segment = '..' then
        begin
          if Node <> FRoot then
            Node := Node.FParent;
        end
        else if Segment <> '.' then
          Node := Node.FindChild(Segment);
      end;
      Start := Index + 1;
    end;

  if (AUse = puDeleteTree) and (Segment = '.') then
    raise ESandboxFsInvalidPath.CreateFmt(
      '%s: cannot delete a directory by the name "."', [Result]);
  case AUse of
    puFind, puDeleteTree:
      if Assigned(Node) and SandboxPathHasTrailingSeparator(Path) then
        RequireDirectorySoFar;
    puWriteFile:
    begin
      if Assigned(Node) and (Node.FKind = nkDirectory) then
        raise ESandboxFsIsADirectory.CreateFmt('%s: is a directory',
          [Result]);
      if SandboxPathHasTrailingSeparator(Path) then
      begin
        RefuseReadOnly;
        raise ESandboxFsIsADirectory.CreateFmt('%s: is a directory',
          [Result]);
      end;
    end;
  end;
end;

procedure TSandboxVirtualFileSystem.EnsurePathGiven(const APath: string);
begin
  if APath = '' then
    raise ESandboxFsNotFound.Create('empty path: no such file or directory');
end;

function TSandboxVirtualFileSystem.LookupNode(
  const ACanonicalPath: string): TSandboxFsNode;
var
  Segments: TStringArray;
  Index: Integer;
begin
  Result := FRoot;
  Segments := SplitPath(ACanonicalPath);
  for Index := 0 to High(Segments) do
  begin
    if Result.FKind <> nkDirectory then
      Exit(nil);
    Result := Result.FindChild(Segments[Index]);
    if Result = nil then
      Exit;
  end;
end;

procedure TSandboxVirtualFileSystem.RaiseMissing(
  const ACanonicalPath: string);
var
  LeafName: string;
begin
  { Raises for a parent that is a file or missing. }
  ResolveParent(ACanonicalPath, LeafName);
  raise ESandboxFsNotFound.CreateFmt('%s: no such file or directory',
    [ACanonicalPath]);
end;

function TSandboxVirtualFileSystem.RequireNode(const APath: string): TSandboxFsNode;
var
  Canonical: string;
begin
  Canonical := Normalize(APath);
  Result := LookupNode(Canonical);
  if Result = nil then
    RaiseMissing(Canonical);
end;

function TSandboxVirtualFileSystem.RequireDirectory(const APath: string): TSandboxFsNode;
begin
  Result := RequireNode(APath);
  if Result.FKind <> nkDirectory then
    raise ESandboxFsNotADirectory.CreateFmt('%s: not a directory',
      [Normalize(APath)]);
end;

function TSandboxVirtualFileSystem.RequireFile(const APath: string): TSandboxFsNode;
begin
  Result := RequireNode(APath);
  if Result.FKind <> nkFile then
    raise ESandboxFsIsADirectory.CreateFmt('%s: is a directory',
      [Normalize(APath)]);
end;

function TSandboxVirtualFileSystem.ResolveParent(const ACanonicalPath: string;
  out ALeafName: string): TSandboxFsNode;
var
  Segments: TStringArray;
  Index: Integer;
begin
  Segments := SplitPath(ACanonicalPath);
  if Length(Segments) = 0 then
    raise ESandboxFsInvalidPath.Create('/: operation not permitted on root');
  ALeafName := Segments[High(Segments)];
  Result := FRoot;
  for Index := 0 to High(Segments) - 1 do
  begin
    if Result.FKind <> nkDirectory then
      raise ESandboxFsNotADirectory.CreateFmt('%s: not a directory',
        [Result.FullPath]);
    Result := Result.FindChild(Segments[Index]);
    if Result = nil then
      raise ESandboxFsNotFound.CreateFmt('%s: no such file or directory',
        [ACanonicalPath]);
  end;
  if Result.FKind <> nkDirectory then
    raise ESandboxFsNotADirectory.CreateFmt('%s: not a directory',
      [Result.FullPath]);
end;

procedure TSandboxVirtualFileSystem.ValidateLeafName(const AName: string);
begin
  if (AName = '') or (AName = '.') or (AName = '..') or
    (Pos(PathSeparator, AName) > 0) or (Pos(#0, AName) > 0) then
    raise ESandboxFsInvalidPath.CreateFmt('%s: invalid name', [AName]);
  if Length(AName) > MAX_SANDBOX_NAME_LENGTH then
    raise ESandboxFsNameTooLong.CreateFmt(
      '%s...: name too long: %d UTF-16 code units, at most %d are allowed',
      [Copy(AName, 1, SHOWN_NAME_LENGTH), Length(AName),
      MAX_SANDBOX_NAME_LENGTH]);
end;

procedure TSandboxVirtualFileSystem.EnsurePathLength(
  const ACanonicalPath: string; const ABelow: Integer);
begin
  if Length(ACanonicalPath) + ABelow > MAX_SANDBOX_PATH_LENGTH then
    raise ESandboxFsNameTooLong.CreateFmt(
      '%s...: path too long: %d UTF-16 code units, at most %d are allowed',
      [Copy(ACanonicalPath, 1, SHOWN_NAME_LENGTH),
      Length(ACanonicalPath) + ABelow, MAX_SANDBOX_PATH_LENGTH]);
end;

procedure TSandboxVirtualFileSystem.EnsureGrowth(const ADelta: Int64);
begin
  if (FQuotaBytes > 0) and (ADelta > 0) and
    (FUsedBytes + ADelta > FQuotaBytes) then
    raise ESandboxFsQuotaExceeded.CreateFmt(
      'quota exceeded: %s used + %s requested > %s limit',
      [SandboxHumanBytes(FUsedBytes), SandboxHumanBytes(ADelta),
      SandboxHumanBytes(FQuotaBytes)]);
end;

procedure TSandboxVirtualFileSystem.EnsureNodeGrowth(const ADelta: Integer);
begin
  if (FNodeQuota > 0) and (ADelta > 0) and
     (FNodeCount > FNodeQuota - ADelta) then
    raise ESandboxFsQuotaExceeded.CreateFmt(
      'node quota exceeded: %d used + %d requested > %d limit',
      [FNodeCount, ADelta, FNodeQuota]);
end;

procedure TSandboxVirtualFileSystem.GrowFile(const ANode: TSandboxFsNode;
  const ANewSize: Int64);
var
  Capacity: Int64;
begin
  EnsureGrowth(ANewSize - ANode.FSize);
  if ANewSize > Length(ANode.FData) then
  begin
    Capacity := Length(ANode.FData);
    if Capacity < 64 then
      Capacity := 64;
    while Capacity < ANewSize do
      Capacity := Capacity * 2;
    SetLength(ANode.FData, Capacity);
  end;
  if ANewSize > ANode.FSize then
    FillChar(ANode.FData[ANode.FSize], ANewSize - ANode.FSize, 0);
  FUsedBytes := FUsedBytes + (ANewSize - ANode.FSize);
  ANode.FSize := ANewSize;
end;

function TSandboxVirtualFileSystem.IsReadOnlyCanonical(
  const ACanonicalPath: string): Boolean;
var
  ReadOnlyPath: string;
begin
  for ReadOnlyPath in FReadOnlyPaths do
    if (ReadOnlyPath = PathSeparator) or (ACanonicalPath = ReadOnlyPath) or
      (Copy(ACanonicalPath, 1, Length(ReadOnlyPath) + 1) =
        ReadOnlyPath + PathSeparator) then
      Exit(True);
  Result := False;
end;

{ Whether a read-only path lies strictly below ACanonicalPath, so that
  deleting or moving ACanonicalPath would take it along. }
function TSandboxVirtualFileSystem.HoldsReadOnlyCanonical(
  const ACanonicalPath: string): Boolean;
var
  ReadOnlyPath: string;
begin
  for ReadOnlyPath in FReadOnlyPaths do
    if (ReadOnlyPath <> ACanonicalPath) and
      ((ACanonicalPath = PathSeparator) or
       (Copy(ReadOnlyPath, 1, Length(ACanonicalPath) + 1) =
         ACanonicalPath + PathSeparator)) then
      Exit(True);
  Result := False;
end;

procedure TSandboxVirtualFileSystem.EnsureWritable(
  const ACanonicalPath: string);
begin
  if IsReadOnlyCanonical(ACanonicalPath) then
    raise ESandboxFsReadOnly.CreateFmt('%s: read-only file system',
      [ACanonicalPath]);
end;

{ For a file or directory that is deleted, moved away, or moved or copied
  in. A directory takes the whole subtree below its path, so a read-only
  path anywhere there refuses it too, whether that path exists or not and
  whatever the directory holds. }
procedure TSandboxVirtualFileSystem.EnsureTreeWritable(
  const ACanonicalPath: string; const AIsDirectory: Boolean);
begin
  if IsReadOnlyCanonical(ACanonicalPath) or
    (AIsDirectory and HoldsReadOnlyCanonical(ACanonicalPath)) then
    raise ESandboxFsReadOnly.CreateFmt('%s: read-only file system',
      [ACanonicalPath]);
end;

procedure TSandboxVirtualFileSystem.AddReadOnlyPath(const APath: string);
var
  Canonical: string;
begin
  { Normalize would read '' as the root and mark everything. }
  if APath = '' then
    raise ESandboxFsInvalidPath.Create('read-only path is empty');
  Canonical := Normalize(APath);
  if IsReadOnlyCanonical(Canonical) then
    Exit;
  SetLength(FReadOnlyPaths, Length(FReadOnlyPaths) + 1);
  FReadOnlyPaths[High(FReadOnlyPaths)] := Canonical;
end;

function TSandboxVirtualFileSystem.IsReadOnly(const APath: string): Boolean;
begin
  Result := IsReadOnlyCanonical(Normalize(APath));
end;

function TSandboxVirtualFileSystem.CreateFileNode(
  const ACanonicalPath: string; const ABytes: Int64): TSandboxFsNode;
var
  Parent: TSandboxFsNode;
  LeafName: string;
  Time: TDateTime;
begin
  EnsureWritable(ACanonicalPath);
  EnsureNodeGrowth(1);
  Parent := ResolveParent(ACanonicalPath, LeafName);
  ValidateLeafName(LeafName);
  EnsurePathLength(ACanonicalPath, 0);
  EnsureGrowth(ABytes);
  Time := CurrentTime;
  Result := TSandboxFsNode.Create(LeafName, nkFile, Time);
  Parent.AttachChild(Result, Time);
  Inc(FNodeCount);
end;

function TSandboxVirtualFileSystem.StatOf(const ANode: TSandboxFsNode): TSandboxFsStat;
begin
  Result.Path := ANode.FullPath;
  Result.Name := ANode.FName;
  Result.Kind := ANode.FKind;
  if ANode.FKind = nkFile then
    Result.Size := ANode.FSize
  else
    Result.Size := ANode.FChildren.Count;
  Result.AccessedAt := ANode.FAccessedAt;
  Result.ModifiedAt := ANode.FModifiedAt;
  Result.ChangedAt := ANode.FChangedAt;
  Result.BirthTime := ANode.FBirthTime;
end;

function TSandboxVirtualFileSystem.Exists(const APath: string): Boolean;
begin
  Result := LookupNode(Normalize(APath)) <> nil;
end;

function TSandboxVirtualFileSystem.IsFile(const APath: string): Boolean;
var
  Node: TSandboxFsNode;
begin
  Node := LookupNode(Normalize(APath));
  Result := Assigned(Node) and (Node.FKind = nkFile);
end;

function TSandboxVirtualFileSystem.IsDirectory(const APath: string): Boolean;
var
  Node: TSandboxFsNode;
begin
  Node := LookupNode(Normalize(APath));
  Result := Assigned(Node) and (Node.FKind = nkDirectory);
end;

function TSandboxVirtualFileSystem.Stat(const APath: string): TSandboxFsStat;
begin
  Result := StatOf(RequireNode(APath));
end;

function TSandboxVirtualFileSystem.List(const APath: string): TSandboxFsStatArray;
var
  Node: TSandboxFsNode;
  Index: Integer;
begin
  Result := nil;
  Node := RequireDirectory(APath);
  Node.FAccessedAt := CurrentTime;
  SetLength(Result, Node.FChildren.Count);
  for Index := 0 to Node.FChildren.Count - 1 do
    Result[Index] := StatOf(Node.FChildren[Index]);
end;

function TSandboxVirtualFileSystem.MissingSegments(
  const ASegments: TStringArray): Integer;
var
  Current: TSandboxFsNode;
  Index: Integer;
begin
  Current := FRoot;
  for Index := 0 to High(ASegments) do
  begin
    if Current.FKind <> nkDirectory then
      Break;
    Current := Current.FindChild(ASegments[Index]);
    if Current = nil then
      Exit(Length(ASegments) - Index);
  end;
  Result := 0;
end;

procedure TSandboxVirtualFileSystem.EnsureCreatable(
  const ACanonicalPath: string; const ASegments: TStringArray;
  const AMissing: Integer);
var
  Index: Integer;
begin
  if AMissing = 0 then
    Exit;
  { A path under a read-only one is read-only too, so checking the deepest
    path checks every entry. }
  EnsureWritable(ACanonicalPath);
  EnsureNodeGrowth(AMissing);
  for Index := Length(ASegments) - AMissing to High(ASegments) do
    ValidateLeafName(ASegments[Index]);
  EnsurePathLength(ACanonicalPath, 0);
end;

function TSandboxVirtualFileSystem.MakeDirectoryTree(const APath,
  ABase: string): string;
var
  Path: string;
  Segment: string;
  { the canonical path so far while its last names are not there, else '' }
  Missing: string;
  Node: TSandboxFsNode;
  Child: TSandboxFsNode;
  Makes: Boolean;
  Start: Integer;
  Index: Integer;

  procedure MakeMissing;
  begin
    if Missing = '' then
      Exit;
    MakeDirectory(Missing, True);
    Node := LookupNode(Missing);
    Missing := '';
  end;

begin
  { Refuses a NUL and reports a '..' at the root. }
  Normalize(APath, ABase);
  EnsurePathGiven(APath);
  Path := NormalizeSandboxPathSeparators(APath);
  if Path[1] = PathSeparator then
    Node := FRoot
  else
    Node := RequireDirectory(ABase);

  Result := '';
  Missing := '';
  Makes := False;
  Start := 1;
  for Index := 1 to Length(Path) + 1 do
    if (Index > Length(Path)) or (Path[Index] = PathSeparator) then
    begin
      Segment := Copy(Path, Start, Index - Start);
      Start := Index + 1;
      if Segment = '' then
        Continue;
      { up to the separator before the name that follows the first made }
      if Makes and (Result = '') then
        Result := Copy(APath, 1, Index - Length(Segment) - 2);
      if (Missing = '') and (Node.FKind <> nkDirectory) then
      begin
        EnsureWritable(Node.FullPath);
        raise ESandboxFsNotADirectory.CreateFmt('%s: not a directory',
          [Node.FullPath]);
      end;
      if Segment = '.' then
        Continue;
      if Segment = '..' then
      begin
        MakeMissing;
        if Node <> FRoot then
          Node := Node.FParent;
        Continue;
      end;
      if Missing <> '' then
      begin
        Missing := Missing + PathSeparator + Segment;
        Continue;
      end;
      Child := Node.FindChild(Segment);
      if Assigned(Child) then
        Node := Child
      else
      begin
        Missing := ChildPath(Node, Segment);
        Makes := True;
      end;
    end;
  MakeMissing;
  if Makes and (Result = '') then
    Result := APath;

  if Node.FKind = nkDirectory then
    Exit;
  if SandboxPathHasTrailingSeparator(Path) then
    raise ESandboxFsNotADirectory.CreateFmt('%s: not a directory',
      [Node.FullPath]);
  raise ESandboxFsExists.CreateFmt('%s: already exists', [Node.FullPath]);
end;

procedure TSandboxVirtualFileSystem.MakeDirectory(const APath: string;
  const ARecursive: Boolean);
var
  Canonical: string;
  Segments: TStringArray;
  Current: TSandboxFsNode;
  Next: TSandboxFsNode;
  Index: Integer;
  Time: TDateTime;
begin
  Canonical := Normalize(APath);
  if Canonical = PathSeparator then
  begin
    if ARecursive then
      Exit;
    raise ESandboxFsExists.Create('/: already exists');
  end;

  Segments := SplitPath(Canonical);
  if ARecursive then
    EnsureCreatable(Canonical, Segments, MissingSegments(Segments))
  else if MissingSegments(Segments) > 0 then
  begin
    EnsureWritable(Canonical);
    EnsureNodeGrowth(1);
  end;

  Current := FRoot;
  for Index := 0 to High(Segments) do
  begin
    if Current.FKind <> nkDirectory then
      raise ESandboxFsNotADirectory.CreateFmt('%s: not a directory',
        [Current.FullPath]);
    Next := Current.FindChild(Segments[Index]);
    if Next = nil then
    begin
      if (Index < High(Segments)) and not ARecursive then
        raise ESandboxFsNotFound.CreateFmt(
          '%s: no such file or directory', [Canonical]);
      ValidateLeafName(Segments[Index]);
      EnsurePathLength(Canonical, 0);
      Time := CurrentTime;
      Next := TSandboxFsNode.Create(Segments[Index], nkDirectory, Time);
      Current.AttachChild(Next, Time);
      Inc(FNodeCount);
    end
    else if (Index = High(Segments)) and not ARecursive then
      raise ESandboxFsExists.CreateFmt('%s: already exists', [Canonical]);
    Current := Next;
  end;
  if Current.FKind <> nkDirectory then
    raise ESandboxFsExists.CreateFmt('%s: already exists', [Canonical]);
end;

function TSandboxVirtualFileSystem.SubtreeBytes(const ANode: TSandboxFsNode): Int64;
var
  Node: TSandboxFsNode;
begin
  Result := 0;
  Node := ANode;
  while Assigned(Node) do
  begin
    Inc(Result, Node.FSize);
    Node := Node.NextIn(ANode);
  end;
end;

function TSandboxVirtualFileSystem.SubtreeNodes(const ANode: TSandboxFsNode): Integer;
var
  Node: TSandboxFsNode;
begin
  Result := 0;
  Node := ANode;
  while Assigned(Node) do
  begin
    Inc(Result);
    Node := Node.NextIn(ANode);
  end;
end;

{ The length of the longest path below ANode, from ANode on. }
function TSandboxVirtualFileSystem.SubtreePathLength(
  const ANode: TSandboxFsNode): Integer;
var
  Node, Next: TSandboxFsNode;
  Below: Integer;
begin
  Result := 0;
  Below := 0;
  Node := ANode;
  repeat
    Next := Node.NextIn(ANode);
    if Next = nil then
      Exit;
    while Node <> Next.FParent do
    begin
      Dec(Below, 1 + Length(Node.FName));
      Node := Node.FParent;
    end;
    Inc(Below, 1 + Length(Next.FName));
    Result := Max(Result, Below);
    Node := Next;
  until False;
end;

function TSandboxVirtualFileSystem.SubtreeHasOpenHandles(
  const ANode: TSandboxFsNode): Boolean;
var
  Node: TSandboxFsNode;
begin
  Node := ANode;
  while Assigned(Node) and (Node.FOpenCount = 0) do
    Node := Node.NextIn(ANode);
  Result := Assigned(Node);
end;

procedure TSandboxVirtualFileSystem.EnsureClosed(const ANode: TSandboxFsNode);
begin
  if SubtreeHasOpenHandles(ANode) then
    raise ESandboxFsBusy.CreateFmt('%s: resource busy (open handle)',
      [ANode.FullPath]);
end;

function TSandboxVirtualFileSystem.IsDescendantOf(const ANode,
  AAncestor: TSandboxFsNode): Boolean;
var
  Current: TSandboxFsNode;
begin
  Current := ANode;
  while Assigned(Current) do
  begin
    if Current = AAncestor then
      Exit(True);
    Current := Current.FParent;
  end;
  Result := False;
end;

procedure TSandboxVirtualFileSystem.DeletePath(const APath: string;
  const ARecursive: Boolean);
var
  Node: TSandboxFsNode;
  Time: TDateTime;
begin
  Node := RequireNode(APath);
  if Node = FRoot then
    raise ESandboxFsInvalidPath.Create('/: cannot delete the root');
  EnsureTreeWritable(Node.FullPath, Node.FKind = nkDirectory);
  if (Node.FKind = nkDirectory) and (Node.FChildren.Count > 0) and
    not ARecursive then
    raise ESandboxFsNotEmpty.CreateFmt('%s: directory not empty',
      [Node.FullPath]);
  EnsureClosed(Node);
  { before the counts change: a host's clock can raise }
  Time := CurrentTime;
  FUsedBytes := FUsedBytes - SubtreeBytes(Node);
  FNodeCount := FNodeCount - SubtreeNodes(Node);
  Node.FParent.DetachChild(Node, Time);
  Node.Free;
end;

procedure TSandboxVirtualFileSystem.EmptyDirectory(const APath: string);
var
  Node: TSandboxFsNode;
begin
  Node := RequireDirectory(APath);
  if Node = FRoot then
    raise ESandboxFsInvalidPath.Create('/: cannot empty the root');
  EnsureTreeWritable(Node.FullPath, True);
  EnsureClosed(Node);
  while Node.FChildren.Count > 0 do
    DeletePath(Node.FChildren[Node.FChildren.Count - 1].FullPath, True);
end;

procedure TSandboxVirtualFileSystem.RenamePath(const ASource, ADestination: string);
var
  SourceNode: TSandboxFsNode;
  DestNode: TSandboxFsNode;
  DestParent: TSandboxFsNode;
  DestCanonical: string;
  LeafName: string;
  Time: TDateTime;
begin
  SourceNode := RequireNode(ASource);
  if SourceNode = FRoot then
    raise ESandboxFsInvalidPath.Create('/: cannot move the root');
  EnsureTreeWritable(SourceNode.FullPath,
    SourceNode.FKind = nkDirectory);
  EnsureClosed(SourceNode);

  DestCanonical := Normalize(ADestination);
  DestNode := LookupNode(DestCanonical);
  if DestNode = SourceNode then
    Exit;
  { Before the parent is resolved, so a read-only destination is EROFS even
    when its parent is missing, as a write there is. }
  EnsureTreeWritable(DestCanonical, SourceNode.FKind = nkDirectory);
  if DestNode = FRoot then
    raise ESandboxFsInvalidPath.Create('/: cannot replace the root');
  DestParent := ResolveParent(DestCanonical, LeafName);
  ValidateLeafName(LeafName);

  if IsDescendantOf(DestParent, SourceNode) then
    raise ESandboxFsInvalidPath.CreateFmt(
      '%s: cannot move a directory into itself',
      [SourceNode.FullPath]);
  EnsurePathLength(ChildPath(DestParent, LeafName),
    SubtreePathLength(SourceNode));

  if Assigned(DestNode) then
  begin
    if IsDescendantOf(SourceNode, DestNode) then
      raise ESandboxFsNotEmpty.CreateFmt('%s: directory not empty',
        [DestCanonical]);
    if (SourceNode.FKind = nkFile) and (DestNode.FKind = nkDirectory) then
      raise ESandboxFsIsADirectory.CreateFmt('%s: is a directory',
        [DestCanonical]);
    if (SourceNode.FKind = nkDirectory) and (DestNode.FKind = nkFile) then
      raise ESandboxFsNotADirectory.CreateFmt('%s: not a directory',
        [DestCanonical]);
    { It refuses a directory that holds something. }
    DeletePath(DestCanonical);
  end;

  Time := CurrentTime;
  SourceNode.FParent.DetachChild(SourceNode, Time);
  SourceNode.FName := LeafName;
  SourceNode.FChangedAt := Time;
  DestParent.AttachChild(SourceNode, Time);
end;

function TSandboxVirtualFileSystem.CloneTree(const ASource: TSandboxFsNode;
  const AKeepsTimes: Boolean; const ATime: TDateTime): TSandboxFsNode;
var
  Source, Next, Parent, Child: TSandboxFsNode;
begin
  if not AKeepsTimes then
    ASource.FAccessedAt := ATime;
  Result := ASource.CopyAlone(ATime);
  try
    if AKeepsTimes then
      Result.CopyTimes(ASource);
    { The copy of Source. }
    Parent := Result;
    Source := ASource;
    repeat
      Next := Source.NextIn(ASource);
      if Next = nil then
        Exit;
      while Source <> Next.FParent do
      begin
        Source := Source.FParent;
        Parent := Parent.FParent;
      end;
      if not AKeepsTimes then
        Next.FAccessedAt := ATime;
      Child := Next.CopyAlone(ATime);
      Parent.AdoptChild(Child, ATime);
      if AKeepsTimes then
      begin
        Child.CopyTimes(Next);
        { A new entry changes the times of its directory. }
        Parent.CopyTimes(Source);
      end;
      Source := Next;
      Parent := Child;
    until False;
  except
    Result.Free;
    raise;
  end;
end;

procedure TSandboxVirtualFileSystem.CopyPath(const ASource, ADestination: string;
  const ARecursive: Boolean);
var
  SourceNode: TSandboxFsNode;
  DestNode: TSandboxFsNode;
  DestParent: TSandboxFsNode;
  DestCanonical: string;
  LeafName: string;
  Clone: TSandboxFsNode;
  ReplacedBytes: Int64;
  ReplacedNodes: Integer;
  Time: TDateTime;
begin
  SourceNode := RequireNode(ASource);
  if (SourceNode.FKind = nkDirectory) and not ARecursive then
    raise ESandboxFsIsADirectory.CreateFmt(
      '%s: is a directory (use recursive copy)',
      [SourceNode.FullPath]);

  DestCanonical := Normalize(ADestination);
  DestNode := LookupNode(DestCanonical);

  { Before the parent is resolved, so a read-only destination is EROFS even
    when its parent is missing, as a write there is. }
  EnsureTreeWritable(DestCanonical, SourceNode.FKind = nkDirectory);
  if (SourceNode.FKind = nkFile) and Assigned(DestNode) and
    (DestNode.FKind = nkDirectory) then
    raise ESandboxFsIsADirectory.CreateFmt('%s: is a directory',
      [DestCanonical]);
  DestParent := ResolveParent(DestCanonical, LeafName);
  ValidateLeafName(LeafName);

  if IsDescendantOf(DestParent, SourceNode) then
    raise ESandboxFsInvalidPath.CreateFmt(
      '%s: cannot copy a directory into itself',
      [SourceNode.FullPath]);
  EnsurePathLength(ChildPath(DestParent, LeafName),
    SubtreePathLength(SourceNode));

  ReplacedBytes := 0;
  ReplacedNodes := 0;
  if Assigned(DestNode) then
  begin
    if DestNode = SourceNode then
      Exit;
    if (DestNode.FKind = nkFile) and (SourceNode.FKind = nkFile) then
    begin
      ReplacedBytes := SubtreeBytes(DestNode);
      ReplacedNodes := SubtreeNodes(DestNode);
    end
    else
      raise ESandboxFsExists.CreateFmt('%s: already exists',
        [DestNode.FullPath]);
  end;

  { Before the copy is made, which a refusal to delete the file it replaces
    would leave to nobody. }
  if Assigned(DestNode) then
    EnsureClosed(DestNode);
  EnsureGrowth(SubtreeBytes(SourceNode) - ReplacedBytes);
  EnsureNodeGrowth(SubtreeNodes(SourceNode) - ReplacedNodes);
  Time := CurrentTime;
  Clone := CloneTree(SourceNode, False, Time);
  if Assigned(DestNode) then
    try
      DeletePath(DestNode.FullPath);
    except
      { It reads the clock, which can raise. }
      Clone.Free;
      raise;
    end;
  Clone.FName := LeafName;
  DestParent.AdoptChild(Clone, Time);
  FUsedBytes := FUsedBytes + SubtreeBytes(Clone);
  FNodeCount := FNodeCount + SubtreeNodes(Clone);
end;

procedure TSandboxVirtualFileSystem.Touch(const APath: string);
var
  Canonical: string;
  Node: TSandboxFsNode;
  Time: TDateTime;
begin
  Canonical := Normalize(APath);
  Node := LookupNode(Canonical);
  if Assigned(Node) then
  begin
    EnsureWritable(Canonical);
    Time := CurrentTime;
    Node.FAccessedAt := Time;
    Node.FModifiedAt := Time;
    Node.FChangedAt := Time;
  end
  else
    CreateFileNode(Canonical, 0);
end;

procedure TSandboxVirtualFileSystem.WriteAllBytes(const APath: string;
  const AData: TBytes);
var
  Handle: TSandboxFsFile;
begin
  Handle := OpenToWrite(APath, omWrite, Length(AData));
  try
    { The whole content is known, so the buffer holds exactly its bytes
      rather than the power of two GrowFile rounds a growing file up to. }
    SetLength(Handle.FNode.FData, Length(AData));
    if Length(AData) > 0 then
      Handle.Write(AData[0], Length(AData));
  finally
    Handle.Free;
  end;
end;

procedure TSandboxVirtualFileSystem.StoreAllBytes(const APath: string;
  const AData: TBytes);
var
  Canonical: string;
  Segments: TStringArray;
  Missing: Integer;
begin
  Canonical := Normalize(APath);
  Segments := SplitPath(Canonical);
  Missing := MissingSegments(Segments);
  { With its directory there, WriteAllBytes checks all of it. }
  if Missing > 1 then
  begin
    EnsureCreatable(Canonical, Segments, Missing);
    EnsureGrowth(Length(AData));
    MakeDirectory(SandboxParentPath(Canonical), True);
  end;
  WriteAllBytes(Canonical, AData);
end;

procedure TSandboxVirtualFileSystem.WriteAllText(const APath: string;
  const AText: string);
begin
  WriteAllBytes(APath, EncodeUTF8WithReplacement(AText));
end;

procedure TSandboxVirtualFileSystem.AppendAllBytes(const APath: string;
  const AData: TBytes);
var
  Handle: TSandboxFsFile;
begin
  Handle := OpenToWrite(APath, omAppend, Length(AData));
  try
    if Length(AData) > 0 then
      Handle.Write(AData[0], Length(AData));
  finally
    Handle.Free;
  end;
end;

procedure TSandboxVirtualFileSystem.AppendAllText(const APath: string;
  const AText: string);
begin
  AppendAllBytes(APath, EncodeUTF8WithReplacement(AText));
end;

function TSandboxVirtualFileSystem.ReadAllBytes(const APath: string): TBytes;
var
  Node: TSandboxFsNode;
begin
  Result := nil;
  Node := RequireFile(APath);
  Node.FAccessedAt := CurrentTime;
  SetLength(Result, Node.FSize);
  if Node.FSize > 0 then
    System.Move(Node.FData[0], Result[0], Node.FSize);
end;

function TSandboxVirtualFileSystem.ReadAllText(const APath: string): string;
var
  Bytes: TBytes;
begin
  Bytes := ReadAllBytes(APath);
  Result := DecodeUTF8WithReplacement(Bytes);
end;

function TSandboxVirtualFileSystem.SnapshotList(
  const APath: string): TSandboxFsStatArray;
var
  Node: TSandboxFsNode;
  Index: Integer;
begin
  Result := nil;
  Node := RequireDirectory(APath);
  SetLength(Result, Node.FChildren.Count);
  for Index := 0 to Node.FChildren.Count - 1 do
    Result[Index] := StatOf(Node.FChildren[Index]);
end;

function TSandboxVirtualFileSystem.SnapshotPaths(
  const AFilesOnly: Boolean): TStringArray;
var
  Node: TSandboxFsNode;
  Count: Integer;
begin
  Result := nil;
  SetLength(Result, SubtreeNodes(FRoot));
  Count := 0;
  Node := FRoot;
  while Assigned(Node) do
  begin
    if (Node.FKind = nkFile) or not AFilesOnly then
    begin
      Result[Count] := Node.FullPath;
      Inc(Count);
    end;
    Node := Node.NextIn(FRoot);
  end;
  SetLength(Result, Count);
end;

function TSandboxVirtualFileSystem.SnapshotReadAllBytes(
  const APath: string): TBytes;
var
  Node: TSandboxFsNode;
begin
  Result := nil;
  Node := RequireFile(APath);
  SetLength(Result, Node.FSize);
  if Node.FSize > 0 then
    System.Move(Node.FData[0], Result[0], Node.FSize);
end;

function TSandboxVirtualFileSystem.SnapshotReadAllText(
  const APath: string): string;
var
  Bytes: TBytes;
begin
  Bytes := SnapshotReadAllBytes(APath);
  Result := DecodeUTF8WithReplacement(Bytes);
end;

function TSandboxVirtualFileSystem.SnapshotAllocatedBytes(
  const APath: string): Int64;
begin
  Result := Length(RequireFile(APath).FData);
end;

function TSandboxVirtualFileSystem.SnapshotSameBytes(const APath: string;
  const AOther: TSandboxVirtualFileSystem;
  const AOtherPath: string): Boolean;
var
  Node, OtherNode: TSandboxFsNode;
  Left, Right: PByte;
  Remaining: Int64;
begin
  Node := RequireFile(APath);
  OtherNode := AOther.RequireFile(AOtherPath);
  if Node.FSize <> OtherNode.FSize then
    Exit(False);
  Remaining := Node.FSize;
  if Remaining = 0 then
    Exit(True);
  Left := @Node.FData[0];
  Right := @OtherNode.FData[0];
  if Left = Right then
    Exit(True);
  // FPC 3.2.2's CompareByte and CompareMem cost about five instructions a
  // byte on x86-64; a word loop costs about that much per eight bytes.
  while Remaining >= SizeOf(NativeUInt) do
  begin
    if PNativeUInt(Left)^ <> PNativeUInt(Right)^ then
      Exit(False);
    Inc(Left, SizeOf(NativeUInt));
    Inc(Right, SizeOf(NativeUInt));
    Dec(Remaining, SizeOf(NativeUInt));
  end;
  while Remaining > 0 do
  begin
    if Left^ <> Right^ then
      Exit(False);
    Inc(Left);
    Inc(Right);
    Dec(Remaining);
  end;
  Result := True;
end;

function TSandboxVirtualFileSystem.Open(const APath: string;
  const AMode: TSandboxFsOpenMode): TSandboxFsFile;
begin
  Result := OpenToWrite(APath, AMode, 0);
end;

function TSandboxVirtualFileSystem.OpenToWrite(const APath: string;
  const AMode: TSandboxFsOpenMode; const ABytes: Int64): TSandboxFsFile;
var
  Canonical: string;
  Node: TSandboxFsNode;
begin
  Canonical := Normalize(APath);
  Node := LookupNode(Canonical);

  if Assigned(Node) and (Node.FKind = nkDirectory) then
    raise ESandboxFsIsADirectory.CreateFmt('%s: is a directory',
      [Canonical]);
  if AMode <> omRead then
    EnsureWritable(Canonical);

  if Node = nil then
  begin
    if AMode = omRead then
      RaiseMissing(Canonical);
    Node := CreateFileNode(Canonical, ABytes);
  end
  else if AMode = omWrite then
    EnsureGrowth(ABytes - Node.FSize)
  else
    EnsureGrowth(ABytes);

  Result := TSandboxFsFile.Create(Self, Node, AMode);
end;

function TSandboxVirtualFileSystem.Fork: TSandboxVirtualFileSystem;
begin
  Result := TSandboxVirtualFileSystem.CreateFork(Self);
end;

{ TSandboxFsFile }

constructor TSandboxFsFile.Create(const AFs: TSandboxVirtualFileSystem;
  const ANode: TSandboxFsNode; const AMode: TSandboxFsOpenMode);
begin
  inherited Create;
  FFs := AFs;
  FNode := ANode;
  FMode := AMode;
  Inc(FNode.FOpenCount);
  case AMode of
    omWrite:
    begin
      FFs.FUsedBytes := FFs.FUsedBytes - FNode.FSize;
      FNode.FSize := 0;
      { the quota counts the bytes no longer, so they are not kept either }
      FNode.FData := nil;
      FNode.FModifiedAt := FFs.CurrentTime;
      FNode.FChangedAt := FNode.FModifiedAt;
      FPosition := 0;
    end;
    omAppend:
      FPosition := FNode.FSize;
  else
    FPosition := 0;
  end;
end;

destructor TSandboxFsFile.Destroy;
begin
  Close;
  inherited Destroy;
end;

procedure TSandboxFsFile.Close;
begin
  if not FClosed then
  begin
    FClosed := True;
    Dec(FNode.FOpenCount);
  end;
end;

function TSandboxFsFile.GetSize: Int64;
begin
  Result := FNode.FSize;
end;

function TSandboxFsFile.GetPath: string;
begin
  Result := FNode.FullPath;
end;

function TSandboxFsFile.Read(var ABuffer; const ACount: Integer): Integer;
begin
  if FClosed then
    raise ESandboxFsError.Create('read on a closed handle');
  Result := ACount;
  if FPosition + Result > FNode.FSize then
    Result := FNode.FSize - FPosition;
  if Result <= 0 then
    Exit(0);
  System.Move(FNode.FData[FPosition], ABuffer, Result);
  FPosition := FPosition + Result;
  FNode.FAccessedAt := FFs.CurrentTime;
end;

function TSandboxFsFile.Write(const ABuffer;
  const ACount: Integer): Integer;
begin
  if FClosed then
    raise ESandboxFsError.Create('write on a closed handle');
  if FMode = omRead then
    raise ESandboxFsError.CreateFmt('%s: handle is read-only',
      [FNode.FullPath]);
  if ACount <= 0 then
    Exit(0);
  { A handle opened before its path was marked read-only. }
  if Length(FFs.FReadOnlyPaths) > 0 then
    FFs.EnsureWritable(FNode.FullPath);
  if FMode = omAppend then
    FPosition := FNode.FSize;
  if FPosition + ACount > FNode.FSize then
    FFs.GrowFile(FNode, FPosition + ACount);
  System.Move(ABuffer, FNode.FData[FPosition], ACount);
  FPosition := FPosition + ACount;
  FNode.FModifiedAt := FFs.CurrentTime;
  FNode.FChangedAt := FNode.FModifiedAt;
  Result := ACount;
end;

function TSandboxFsFile.Seek(const AOffset: Int64;
  const AOrigin: TSeekOrigin): Int64;
var
  Target: Int64;
begin
  case AOrigin of
    soCurrent: Target := FPosition + AOffset;
    soEnd: Target := FNode.FSize + AOffset;
  else
    Target := AOffset;
  end;
  if Target < 0 then
    raise ESandboxFsError.Create('seek before start of file');
  FPosition := Target;
  Result := FPosition;
end;

procedure TSandboxFsFile.Truncate(const ASize: Int64);
begin
  if FMode = omRead then
    raise ESandboxFsError.CreateFmt('%s: handle is read-only',
      [FNode.FullPath]);
  if ASize < 0 then
    raise ESandboxFsError.Create('truncate to a negative size');
  if Length(FFs.FReadOnlyPaths) > 0 then
    FFs.EnsureWritable(FNode.FullPath);
  if ASize > FNode.FSize then
    FFs.GrowFile(FNode, ASize)
  else
  begin
    FFs.FUsedBytes := FFs.FUsedBytes - (FNode.FSize - ASize);
    FNode.FSize := ASize;
    { at a half and not at every cut, so that cutting a large file shorter
      step by step does not move it each time }
    if ASize <= Length(FNode.FData) div 2 then
      SetLength(FNode.FData, ASize);
  end;
  if FPosition > FNode.FSize then
    FPosition := FNode.FSize;
  FNode.FModifiedAt := FFs.CurrentTime;
  FNode.FChangedAt := FNode.FModifiedAt;
end;

function TSandboxFsFile.ReadText(const ACount: Integer): string;
var
  Actual: Integer;
  Bytes: TBytes;
begin
  if ACount <= 0 then
    Exit('');
  SetLength(Bytes, ACount);
  Actual := Read(Bytes[0], ACount);
  SetLength(Bytes, Actual);
  Result := DecodeUTF8WithReplacement(Bytes);
end;

procedure TSandboxFsFile.WriteText(const AText: string);
var
  Bytes: TBytes;
begin
  Bytes := EncodeUTF8WithReplacement(AText);
  if Length(Bytes) > 0 then
    Write(Bytes[0], Length(Bytes));
end;

end.
