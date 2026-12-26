unit TestingPascalLibrary;

{$I Goccia.inc}

interface

uses
  Generics.Collections,
  SysUtils,

  Goccia.DetailedError;

type
  // Forward declarations
  TTestSuite = class;
  TTestRunner = class;

  // Test method procedure type
  TTestMethod = procedure of object;

  // Test result types
  TTestStatus = (tsPass, tsFail, tsSkip);

  TTestResult = record
    Name: string;
    SuiteName: string;
    Status: TTestStatus;
    ErrorMessage: string;
    // the failure's host-side context (EDetailedError.Detail), '' for none
    ErrorDetail: string;
    Duration: Int64; // milliseconds
  end;

  // Test registration record
  TTestRegistration = record
    Name: string;
    Method: TTestMethod;
    Skip: Boolean;
    SkipReason: string;
  end;

  // Exception for test assertions
  ETestAssertionError = class(Exception);

  // Generic expect record for fluent assertions
  // Using a record (not a class) so Expect<T>('hello').ToBe('hello') needs no Free.
  // Defined as a standalone type (not a method on TTestSuite) to avoid
  // FPC 3.2.2 AArch64 compiler crash with cross-unit generic method specialization.
  TExpect<T> = record
  private
    FActual: T;
    class function FormatValue(const AValue: T): string; static;
  public
    procedure ToBe(const AExpected: T);
  end;

  // Base test suite class
  TTestSuite = class
  private
    FName: string;
    FRunner: TTestRunner;
    FCurrentTestName: string;
    FTests: TList<TTestRegistration>;
    FHasAssertions: Boolean;
  protected
    // Lifecycle hooks
    procedure BeforeAll; virtual;
    procedure AfterAll; virtual;
    procedure BeforeEach; virtual;
    procedure AfterEach; virtual;

    // Test registration
    procedure Test(const AName: string; const AMethod: TTestMethod);
    procedure Skip(const AName: string; const AMethod: TTestMethod; const AReason: string = '');


    // Override this to register your tests
    procedure SetupTests; virtual; abstract;
  public
    constructor Create(const AName: string);
    destructor Destroy; override;
    property Name: string read FName;
    property Tests: TList<TTestRegistration> read FTests;

    // Assertion helper
    procedure Fail(const AMessage: string);
  end;

  TTestSuiteClass = class of TTestSuite;

  // Test runner
  TTestRunner = class
  private
    FSuites: TObjectList<TTestSuite>;
    FResults: TList<TTestResult>;
    FStartTime: TDateTime;
    FSilent: Boolean;

    procedure RunTest(const ASuite: TTestSuite; const ATest: TTestRegistration);
    procedure PrintResults;
    procedure PrintSummary;
  public
    constructor Create;
    destructor Destroy; override;

    procedure AddSuite(const ASuiteClass: TTestSuiteClass); overload;
    procedure AddSuite(const ASuite: TTestSuite); overload;
    procedure Run;

    property Results: TList<TTestResult> read FResults;
    property Silent: Boolean read FSilent write FSilent;
  end;

// Standalone generic function for fluent assertions: Expect<string>('hello').ToBe('hello')
function Expect<T>(const AValue: T): TExpect<T>;

// Global test runner instance
var
  TestRunnerProgram: TTestRunner;
  _ActiveTestSuite: TTestSuite;

function TestResultToExitCode: Integer;

// A new, empty directory under the system temp directory, named APrefix, the
// process id and a count of the names this process has tried, so no other
// running process can pick it. A random name is not enough: Randomize seeds
// from the clock in whole seconds on Linux and macOS, so processes started in
// the same second draw the same numbers, and GetTempFileName's Unix names
// (TMP00000.tmp, TMP00001.tmp, ...) are the first free one for every process.
// CreateDir claims the name, so a directory already there (one a run that died
// left behind under a pid now reused) is never used; the next name is tried.
function CreateUniqueTempDir(const APrefix: string): string;

// A path under the system temp directory for a test file, named as
// CreateUniqueTempDir names a directory, that nothing is at yet; the caller
// creates the file and deletes it.
function UniqueTempFileName(const APrefix: string): string;

// Removes APath and everything below it, and returns True when nothing is left
// at APath, also when nothing was there. A link is removed as a link and never
// followed, so whatever it points at keeps its content. On Linux and macOS the
// names below APath are read and removed as the bytes the system has them by,
// so a name the locale's code page cannot spell, or one that is no text at all,
// goes too. Elsewhere the listing asks for faSymLink, so a link is listed as
// the link it is. A directory a test took its owner's read, write
// or search permission from gets them back before it is listed, and on Windows
// a file or directory with the read-only attribute loses it first. False when
// something is still at APath, or cannot be shown to be gone. A path that is
// not absolute ('.', 'build'), that is a root ('/', 'C:\'), or that has a
// '.' or '..' among its names ('/.', '<dir>/sub/..', '<link>/.') is never a
// test's temp tree: nothing is removed and the answer is False. An empty
// path names nothing, so there the answer is True.
function RemoveTempTree(const APath: string): Boolean;

type
  // The code pages the applications set from the locale (Goccia.ProcessEncoding), as
  // UseProcessCodePage found them.
  TProcessCodePages = record
    System, FileSystem, RTLFileSystem, Locale: TSystemCodePage;
  end;

// Makes ACodePage the locale's code page (Goccia.ProcessEncoding.LocaleCodePage), as a
// process started under that locale has it, and gives back the code pages as
// they were. The system code page stays UTF-8 (ADR 0280) and so do the
// file-system ones (ADR 0340): the locale's code page is the console's, the
// command line's and the environment's. A test sets it for its own duration
// and puts it back with RestoreProcessCodePages in a finally.
function UseProcessCodePage(const ACodePage: TSystemCodePage): TProcessCodePages;

// Makes ACodePage the file-system code pages and gives back the code pages as
// they were, for a test of a guard against a file-system code page other than
// UTF-8: no locale gives a process one since ADR 0340, while a guard still
// refuses what such a code page would mangle. Put them back with
// RestoreProcessCodePages in a finally.
function UseFileSystemCodePage(
  const ACodePage: TSystemCodePage): TProcessCodePages;
procedure RestoreProcessCodePages(const ASaved: TProcessCodePages);

{$IFDEF UNIX}
// Creates the file ADirectory/<ANameBytes>, named by exactly those bytes
// whatever the locale's code page is, holding AContent. For a test that needs a
// name the code page cannot spell, or one that is not UTF-8: joining a path as
// strings takes the name through the code page, which turns a byte that is not
// UTF-8 into U+FFFD under a UTF-8 locale and every byte above 7F into `?`
// under an ASCII one. False when the host refuses the name, as macOS does for
// one that is not UTF-8, when something has that name already (a link
// included: it is never followed), or when the content cannot be written.
function CreateFileNamedByBytes(const ADirectory: string;
  const ANameBytes: array of Byte; const AContent: RawByteString = ''): Boolean;
{$ENDIF}

implementation

uses
  {$IFDEF UNIX}BaseUnix,{$ENDIF}
  DateUtils,
  Generics.Defaults,
  TypInfo,

  { Goccia.FileUtils brings in Goccia.ProcessEncoding, so every test program holds text as
    the applications do (ADR 0280) }
  Goccia.FileUtils,
  Goccia.NumericText,
  Goccia.OSErrors,
  Goccia.ProcessEncoding;

var
  CurrentDescribeSuite: TTestSuite;
  UniqueTempDirCount: Integer = 0;

const
  UNIQUE_TEMP_ATTEMPTS = 100;

function NextUniqueTempName(const APrefix: string): string;
begin
  Inc(UniqueTempDirCount);
  Result := IncludeTrailingPathDelimiter(HostTempDirectory) + APrefix +
    IntToStr(GetProcessID) + '-' + IntToStr(UniqueTempDirCount);
end;

function UseProcessCodePage(const ACodePage: TSystemCodePage): TProcessCodePages;
begin
  Result.System := DefaultSystemCodePage;
  Result.FileSystem := DefaultFileSystemCodePage;
  Result.RTLFileSystem := DefaultRTLFileSystemCodePage;
  Result.Locale := LocaleCodePage;
  { the process holds text and file names as UTF-8 under every locale (ADR
    0280, ADR 0340); only the console, and the command line and environment
    read through Goccia.ProcessEncoding.TextFromLocaleBytes, take the locale's }
  SetLocaleCodePage(ACodePage);
end;

function UseFileSystemCodePage(
  const ACodePage: TSystemCodePage): TProcessCodePages;
begin
  Result.System := DefaultSystemCodePage;
  Result.FileSystem := DefaultFileSystemCodePage;
  Result.RTLFileSystem := DefaultRTLFileSystemCodePage;
  Result.Locale := LocaleCodePage;
  DefaultFileSystemCodePage := ACodePage;
  DefaultRTLFileSystemCodePage := ACodePage;
end;

procedure RestoreProcessCodePages(const ASaved: TProcessCodePages);
begin
  DefaultSystemCodePage := ASaved.System;
  DefaultFileSystemCodePage := ASaved.FileSystem;
  DefaultRTLFileSystemCodePage := ASaved.RTLFileSystem;
  SetLocaleCodePage(ASaved.Locale);
end;

function UniqueTempFileName(const APrefix: string): string;
var
  Attempt: Integer;
begin
  for Attempt := 1 to UNIQUE_TEMP_ATTEMPTS do
  begin
    Result := NextUniqueTempName(APrefix);
    if not FileExists(Result) and not DirectoryExists(Result) then
      Exit;
  end;
  raise Exception.CreateFmt('Could not name a temp file %s... in %s: ' +
    'every name tried was taken', [APrefix, HostTempDirectory]);
end;

function CreateUniqueTempDir(const APrefix: string): string;
var
  Attempt, Error: Integer;
begin
  for Attempt := 1 to UNIQUE_TEMP_ATTEMPTS do
  begin
    Result := NextUniqueTempName(APrefix);
    if CreateDir(Result) then
      Exit;
    // only a name that is taken is worth another try; anything else (a
    // missing or read-only temp directory) fails the same way every time
    Error := LastOSErrorCode;
    if not DirectoryExists(Result) then
      raise Exception.CreateFmt('Could not create the temp directory %s: %s',
        [Result, OSErrorMessage(Error)]);
  end;
  raise Exception.CreateFmt('Could not create a temp directory named %s... in %s: ' +
    'every name tried was taken', [APrefix, HostTempDirectory]);
end;

const
  NOTHING_AT_PATH = -1;
  // an entry that may be there and cannot be read: removed as a file is, and
  // RemoveTempTree answers False while it still cannot be shown to be gone
  UNREADABLE_ENTRY = 0;

// The attributes of the entry at APath itself, a link not followed:
// faSymLink for a link, faDirectory for a directory, as FindFirst gives them
// with faSymLink asked for. NOTHING_AT_PATH only when the system says no such
// entry exists; any other failure (a parent without search permission, a
// link loop above it) is UNREADABLE_ENTRY, since the entry may exist
function EntryAttributes(const APath: string): LongInt;
{$IFDEF UNIX}
var
  Info: Stat;
begin
  if fpLstat(ToSingleByteFileSystemEncodedFileName(APath), Info) <> 0 then
  begin
    if (fpGetErrno = ESysENOENT) or (fpGetErrno = ESysENOTDIR) then
      Exit(NOTHING_AT_PATH);
    Exit(UNREADABLE_ENTRY);
  end;
  if fpS_ISLNK(Info.st_mode) then
    Result := faSymLink
  else if fpS_ISDIR(Info.st_mode) then
    Result := faDirectory
  else
    Result := 0;
end;
{$ELSE}
const
  // the Windows error codes for a file or a directory on the way that does not
  // exist
  ERROR_FILE_NOT_FOUND = 2;
  ERROR_PATH_NOT_FOUND = 3;
var
  Error: Integer;
begin
  // GetFileAttributes reads a junction or a symbolic link itself, never its
  // target, and gives FILE_ATTRIBUTE_REPARSE_POINT, which is faSymLink; it
  // answers -1 when it fails
  Result := FileGetAttr(APath);
  if Result <> -1 then
    Exit;
  Error := GetLastOSError;
  if (Error = ERROR_FILE_NOT_FOUND) or (Error = ERROR_PATH_NOT_FOUND) then
    Result := NOTHING_AT_PATH
  else
    Result := UNREADABLE_ENTRY;
end;
{$ENDIF}

{$IFDEF UNIX}
const
  // the first room RemoveDirectoryByBytes makes for a directory's names; it
  // doubles from there
  DIRECTORY_NAMES_INITIAL_CAPACITY = 16;

// ADirectory, a separator and AName as one path of bytes. They are not joined
// as strings: that takes them through the locale's code page, which gives a
// name it cannot spell other bytes
function ChildPathBytes(const ADirectory: RawByteString;
  const AName: PAnsiChar): RawByteString;
var
  NameLength: SizeInt;
begin
  NameLength := StrLen(AName);
  SetLength(Result, Length(ADirectory) + 1 + NameLength);
  Move(ADirectory[1], Result[1], Length(ADirectory));
  Result[Length(ADirectory) + 1] := PathDelim;
  Move(AName^, Result[Length(ADirectory) + 2], NameLength);
end;

// Removes the directory at APath, a path as the bytes the system has it by,
// with everything in it. The owner gets read, write and search permission
// first. The names are read before any is removed: removing entries while a
// directory is read may leave some out. An entry that is no directory, or
// that cannot be read, is removed as a file is, so a link goes and its
// target stays
procedure RemoveDirectoryByBytes(const APath: RawByteString);
var
  Directory: pDir;
  Entry: pDirent;
  Name: PAnsiChar;
  Children: array of RawByteString;
  Info: Stat;
  Count, I: Integer;
begin
  fpChmod(PAnsiChar(APath), S_IRWXU);
  Children := nil;
  Count := 0;
  Directory := fpOpenDir(PAnsiChar(APath));
  if Directory <> nil then
  try
    repeat
      Entry := fpReadDir(Directory^);
      if Entry = nil then
        Break;
      Name := PAnsiChar(@Entry^.d_name[0]);
      if (Name[0] = '.') and ((Name[1] = #0) or
         ((Name[1] = '.') and (Name[2] = #0))) then
        Continue;
      if Count = Length(Children) then
        SetLength(Children, Count * 2 + DIRECTORY_NAMES_INITIAL_CAPACITY);
      Children[Count] := ChildPathBytes(APath, Name);
      Inc(Count);
    until False;
  finally
    fpCloseDir(Directory^);
  end;
  for I := 0 to Count - 1 do
    if (fpLstat(PAnsiChar(Children[I]), @Info) = 0) and
       fpS_ISDIR(Info.st_mode) then
      RemoveDirectoryByBytes(Children[I])
    else
      fpUnlink(PAnsiChar(Children[I]));
  fpRmdir(PAnsiChar(APath));
end;

// AAttributes are EntryAttributes' answer for APath: faDirectory for a
// directory, and anything else (a link, a file, an entry that cannot be read)
// is removed as a file is
procedure RemoveTreeEntry(const APath: string; const AAttributes: LongInt);
var
  Path: RawByteString;
begin
  Path := ToSingleByteFileSystemEncodedFileName(APath);
  if AAttributes = faDirectory then
    RemoveDirectoryByBytes(Path)
  else
    fpUnlink(PAnsiChar(Path));
end;

function CreateFileNamedByBytes(const ADirectory: string;
  const ANameBytes: array of Byte; const AContent: RawByteString): Boolean;
const
  OWNER_READ_WRITE_OTHERS_READ = &644;
var
  Directory: UTF8String;
  Path: RawByteString;
  Handle: cint;
begin
  Directory := UTF8Encode(IncludeTrailingPathDelimiter(ADirectory));
  SetLength(Path, Length(Directory) + Length(ANameBytes));
  Move(Directory[1], Path[1], Length(Directory));
  if Length(ANameBytes) > 0 then
    Move(ANameBytes[0], Path[Length(Directory) + 1], Length(ANameBytes));
  Handle := fpOpen(PAnsiChar(Path), O_WRONLY or O_CREAT or O_EXCL,
    OWNER_READ_WRITE_OTHERS_READ);
  if Handle < 0 then
    Exit(False);
  Result := (AContent = '') or
    (fpWrite(Handle, AContent[1], Length(AContent)) = Length(AContent));
  fpClose(Handle);
end;
{$ELSE}
procedure RemoveTreeEntry(const APath: string; const AAttributes: LongInt);
var
  Search: TSearchRec;
  {$IFDEF MSWINDOWS}
  Writable: LongInt;
  {$ENDIF}
begin
  if (AAttributes and faSymLink) <> 0 then
  begin
    {$IFDEF MSWINDOWS}
    // a junction or a link to a directory goes with RemoveDir, which removes
    // the link and leaves its target
    if (AAttributes and faDirectory) <> 0 then
    begin
      RemoveDir(APath);
      Exit;
    end;
    {$ENDIF}
    DeleteFile(APath);
    Exit;
  end;
  {$IFDEF MSWINDOWS}
  // Windows removes neither a file nor a directory that has the read-only
  // attribute, which git gives every object file it writes. A link keeps its
  // attributes: it went above, and setting them could reach its target.
  if (AAttributes and faReadOnly) <> 0 then
  begin
    Writable := AAttributes and not (faReadOnly or faDirectory);
    if Writable = 0 then
      Writable := faNormal;
    FileSetAttr(APath, Writable);
  end;
  {$ENDIF}
  if (AAttributes and faDirectory) = 0 then
  begin
    DeleteFile(APath);
    Exit;
  end;
  if FindFirst(IncludeTrailingPathDelimiter(APath) + '*',
    faAnyFile or faSymLink, Search) = 0 then
  try
    repeat
      if (Search.Name <> '.') and (Search.Name <> '..') then
        RemoveTreeEntry(IncludeTrailingPathDelimiter(APath) + Search.Name,
          Search.Attr);
    until FindNext(Search) <> 0;
  finally
    FindClose(Search);
  end;
  RemoveDir(APath);
end;
{$ENDIF}

// Whether AChar separates the names of a path: on Linux and macOS a backslash
// is a character of a name
function IsPathSeparator(const AChar: Char): Boolean;
begin
  {$IFDEF UNIX}
  Result := AChar = PathDelim;
  {$ELSE}
  Result := CharInSet(AChar, AllowDirectorySeparators);
  {$ENDIF}
end;

// Whether APath, which ends in no separator, names something below a root:
// an absolute path with at least one name in it
function IsBelowARoot(const APath: string): Boolean;
{$IFDEF UNIX}
begin
  Result := (Length(APath) > 1) and IsPathSeparator(APath[1]);
end;
{$ELSE}
var
  Drive: string;
begin
  // 'C:' or '\\server\share'; empty for a path relative to the working
  // directory or to the current drive
  Drive := ExtractFileDrive(APath);
  Result := (Drive <> '') and (Length(APath) > Length(Drive) + 1) and
    IsPathSeparator(APath[Length(Drive) + 1]);
end;
{$ENDIF}

// Whether AName is '.' or '..', the two names that stand for a directory
// and its parent
function IsDotName(const AName: string): Boolean;
{$IFDEF UNIX}
begin
  Result := (AName = '.') or (AName = '..');
end;
{$ELSE}
var
  Last: Integer;
begin
  // Windows drops the dots and spaces a name ends in, so '...' and '.. '
  // name a directory or its parent too
  Last := Length(AName);
  while (Last > 0) and ((AName[Last] = '.') or (AName[Last] = ' ')) do
    Dec(Last);
  Result := (AName <> '') and (Last = 0);
end;
{$ENDIF}

// Whether one of APath's names is a dot name. Such a path can name a root
// ('/.'), a tree other than the one its last name suggests ('<dir>/sub/..'),
// or what a link points at ('<link>/.')
function HasDotName(const APath: string): Boolean;
var
  NameStart, I: Integer;
begin
  Result := False;
  NameStart := 1;
  for I := 1 to Length(APath) + 1 do
    if (I > Length(APath)) or IsPathSeparator(APath[I]) then
    begin
      if IsDotName(Copy(APath, NameStart, I - NameStart)) then
        Exit(True);
      NameStart := I + 1;
    end;
end;

function RemoveTempTree(const APath: string): Boolean;
var
  Path: string;
  Attributes: LongInt;
begin
  if APath = '' then
    Exit(True);
  // every trailing separator goes, so '//' is seen as the root it is
  Path := APath;
  while (Path <> '') and IsPathSeparator(Path[Length(Path)]) do
    SetLength(Path, Length(Path) - 1);
  if not IsBelowARoot(Path) or HasDotName(Path) then
    Exit(False);
  Attributes := EntryAttributes(Path);
  if Attributes <> NOTHING_AT_PATH then
    RemoveTreeEntry(Path, Attributes);
  Result := EntryAttributes(Path) = NOTHING_AT_PATH;
end;

function TestResultToExitCode: Integer;
var
  TestResult: TTestResult;
begin
  Result := 0;
  for TestResult in TestRunnerProgram.Results do
  begin
    if TestResult.Status = tsFail then
      Result := 1;
  end;
end;

{ TExpect<T> }

class function TExpect<T>.FormatValue(const AValue: T): string;
var
  P: Pointer;
  FS: TFormatSettings;
begin
  P := @AValue;
  case PTypeInfo(TypeInfo(T))^.Kind of
    tkUString:
      Result := '"' + string(PUnicodeString(P)^) + '"';
    tkWString:
      Result := '"' + string(PWideString(P)^) + '"';
    tkLString, tkAString:
      Result := '"' + string(PAnsiString(P)^) + '"';
    tkSString:
      Result := '"' + string(PShortString(P)^) + '"';
    tkFloat:
      begin
        FS := CreateInvariantFormatSettings;
        Result := FloatToStr(PDouble(P)^, FS);
      end;
    tkInteger:
      Result := IntToStr(PInteger(P)^);
    tkInt64:
      Result := IntToStr(PInt64(P)^);
    tkBool:
      if PBoolean(P)^ then Result := 'True'
      else Result := 'False';
    tkEnumeration:
      Result := IntToStr(PByte(P)^);
  else
    Result := '<value>';
  end;
end;

procedure TExpect<T>.ToBe(const AExpected: T);
var
  Comparer: IEqualityComparer<T>;
begin
  if Assigned(_ActiveTestSuite) then
    _ActiveTestSuite.FHasAssertions := True;
  Comparer := TEqualityComparer<T>.Default;
  if not Comparer.Equals(FActual, AExpected) then
    raise ETestAssertionError.CreateFmt('Expected %s to be %s',
      [FormatValue(FActual), FormatValue(AExpected)]);
end;

function Expect<T>(const AValue: T): TExpect<T>;
begin
  Result.FActual := AValue;
end;

{ TTestSuite }

constructor TTestSuite.Create(const AName: string);
begin
  inherited Create;
  FName := AName;
  FTests := TList<TTestRegistration>.Create;
  FHasAssertions := False;
end;

destructor TTestSuite.Destroy;
begin
  FTests.Free;
  inherited Destroy;
end;

procedure TTestSuite.BeforeAll;
begin
  // Override in derived classes
end;

procedure TTestSuite.AfterAll;
begin
  // Override in derived classes
end;

procedure TTestSuite.BeforeEach;
begin
  // Override in derived classes
end;

procedure TTestSuite.AfterEach;
begin
  // Override in derived classes
end;

procedure TTestSuite.Test(const AName: string; const AMethod: TTestMethod);
var
  Registration: TTestRegistration;
begin
  Registration.Name := AName;
  Registration.Method := AMethod;
  Registration.Skip := False;
  Registration.SkipReason := '';
  FTests.Add(Registration);
end;

procedure TTestSuite.Skip(const AName: string; const AMethod: TTestMethod; const AReason: string);
var
  Registration: TTestRegistration;
begin
  Registration.Name := AName;
  Registration.Method := AMethod;
  Registration.Skip := True;
  Registration.SkipReason := AReason;
  FTests.Add(Registration);
end;

procedure TTestSuite.Fail(const AMessage: string);
begin
  raise ETestAssertionError.Create(AMessage);
end;

{ TTestRunner }

procedure RecordTestFailure(var AResult: TTestResult; const AError: TObject);
begin
  AResult.Status := tsFail;
  if AError is Exception then
    AResult.ErrorMessage := Exception(AError).Message
  else
    AResult.ErrorMessage := AError.ClassName;
  if AError is EDetailedError then
    AResult.ErrorDetail := EDetailedError(AError).Detail
  else
    AResult.ErrorDetail := '';
end;

constructor TTestRunner.Create;
begin
  inherited Create;
  FSuites := TObjectList<TTestSuite>.Create;
  FResults := TList<TTestResult>.Create;
  FSilent := False;
end;

destructor TTestRunner.Destroy;
begin
  FSuites.Free;
  FResults.Free;
  inherited Destroy;
end;

procedure TTestRunner.AddSuite(const ASuiteClass: TTestSuiteClass);
var
  Suite: TTestSuite;
begin
  Suite := ASuiteClass.Create(ASuiteClass.ClassName);
  Suite.FRunner := Self;
  Suite.SetupTests;
  FSuites.Add(Suite);
end;

procedure TTestRunner.AddSuite(const ASuite: TTestSuite);
begin
  ASuite.FRunner := Self;
  ASuite.SetupTests;
  FSuites.Add(ASuite);
end;

procedure TTestRunner.RunTest(const ASuite: TTestSuite; const ATest: TTestRegistration);
var
  StartTime: TDateTime;
  Result: TTestResult;
  PreviousSuite: TTestSuite;
  BeforeEachSucceeded: Boolean;
  TestFailed: Boolean;
begin
  Result := Default(TTestResult);
  if ATest.Skip then
  begin
    Result.Name := ATest.Name;
    Result.SuiteName := ASuite.Name;
    Result.Status := tsSkip;
    Result.ErrorMessage := ATest.SkipReason;
    Result.Duration := 0;
    FResults.Add(Result);
    Exit;
  end;

  ASuite.FCurrentTestName := ATest.Name;
  ASuite.FHasAssertions := False;
  PreviousSuite := _ActiveTestSuite;
  _ActiveTestSuite := ASuite;
  BeforeEachSucceeded := False;
  TestFailed := False;

  StartTime := Now;
  try
    try
      try
        ASuite.BeforeEach;
        BeforeEachSucceeded := True;
        ATest.Method;
      except
        on E: Exception do
        begin
          TestFailed := True;
          RecordTestFailure(Result, E);
        end;
      end;
    finally
      if BeforeEachSucceeded then
      begin
        try
          ASuite.AfterEach;
        except
          on E: TObject do
            if not TestFailed then
            begin
              TestFailed := True;
              RecordTestFailure(Result, E);
            end;
        end;
      end;
    end;

    if BeforeEachSucceeded and not TestFailed then
    begin
      if ASuite.FHasAssertions then
        Result.Status := tsPass
      else
      begin
        Result.Status := tsFail;
        Result.ErrorMessage := 'Test has no assertions';
      end;
    end;
  finally
    _ActiveTestSuite := PreviousSuite;
  end;

  Result.Name := ATest.Name;
  Result.SuiteName := ASuite.Name;
  Result.Duration := MilliSecondsBetween(Now, StartTime);
  FResults.Add(Result);
end;

procedure TTestRunner.Run;
var
  Suite: TTestSuite;
  Test: TTestRegistration;
begin
  if not FSilent then
  begin
    WriteLn;
    WriteLn('Running tests...');
    WriteLn;
  end;

  FStartTime := Now;

  for Suite in FSuites do
  begin
    if not FSilent then
      WriteLn('  ', Suite.Name);

    Suite.BeforeAll;
    try
      for Test in Suite.Tests do
      begin
        Suite.FCurrentTestName := Test.Name;
        RunTest(Suite, Test);
      end;
    finally
      Suite.AfterAll;
    end;
  end;

  if not FSilent then
  begin
    PrintResults;
    PrintSummary;
  end;
end;

procedure TTestRunner.PrintResults;
var
  Result: TTestResult;
  StatusString: string;
  StatusColor: string;
begin
  WriteLn;
  WriteLn('Test Results:');
  WriteLn('=============');

  for Result in FResults do
  begin
    case Result.Status of
      tsPass:
        begin
          StatusString := '✓';
          StatusColor := #27 + '[32m'; // Green
        end;
      tsFail:
        begin
          StatusString := '✗';
          StatusColor := #27 + '[31m'; // Red
        end;
      tsSkip:
        begin
          StatusString := '○';
          StatusColor := #27 + '[33m'; // Yellow
        end;
    end;

    Write(StatusColor, '  ', StatusString, ' ', #27 + '[0m');
    Write(Result.SuiteName, ' › ', Result.Name);

    if Result.Duration > 0 then
      Write(Format(' (%d ms)', [Result.Duration]));

    WriteLn;

    if Result.Status = tsFail then
    begin
      WriteLn('    Error: ', Result.ErrorMessage);
      if Result.ErrorDetail <> '' then
        WriteLn('    Detail: ', Result.ErrorDetail);
    end;

    if (Result.Status = tsSkip) and (Result.ErrorMessage <> '') then
      WriteLn('    Skipped: ', Result.ErrorMessage);
  end;
end;

procedure TTestRunner.PrintSummary;
var
  TotalTests, PassedTests, FailedTests, SkippedTests: Integer;
  Duration: Int64;
  Result: TTestResult;
begin
  TotalTests := 0;
  PassedTests := 0;
  FailedTests := 0;
  SkippedTests := 0;

  for Result in FResults do
  begin
    Inc(TotalTests);
    case Result.Status of
      tsPass: Inc(PassedTests);
      tsFail: Inc(FailedTests);
      tsSkip: Inc(SkippedTests);
    end;
  end;

  Duration := MilliSecondsBetween(Now, FStartTime);

  WriteLn;
  WriteLn('Summary:');
  WriteLn('========');
  WriteLn(Format('Total:   %d tests', [TotalTests]));

  if PassedTests > 0 then
    WriteLn(Format(#27'[32mPassed:  %d'#27'[0m', [PassedTests]));

  if FailedTests > 0 then
    WriteLn(Format(#27'[31mFailed:  %d'#27'[0m', [FailedTests]));

  if SkippedTests > 0 then
    WriteLn(Format(#27'[33mSkipped: %d'#27'[0m', [SkippedTests]));

  WriteLn(Format('Time:    %d ms', [Duration]));
  WriteLn;

  if FailedTests > 0 then
    WriteLn(#27'[31mTESTS FAILED'#27'[0m')
  else
    WriteLn(#27'[32mALL TESTS PASSED'#27'[0m');
end;

initialization
  TestRunnerProgram := TTestRunner.Create;

finalization
  TestRunnerProgram.Free;

end.
