program Goccia.Packages.Store.Test;

{$I Goccia.inc}

uses
  {$IFDEF UNIX}
  cthreads,
  BaseUnix,
  {$ENDIF}
  Classes,
  SysUtils,

  Goccia.FileUtils,
  HTTPClient.Types,
  Goccia.SHA256,
  TestingPascalLibrary,
  TestingPascalLibrary.FileSystem,
  Goccia.TextEncoding,
  Goccia.TimingUtils,

  Goccia.NativeLimits,
  Goccia.Packages.Address,
  Goccia.Packages.Store,
  Goccia.Packages.Transport,
  Goccia.TestSetup;

const
  COMMIT = '0123456789abcdef0123456789abcdef01234567';
  PACKAGE_KEY = 'github:frostney/GocciaScript-Raylib@v0.10.0';
  ENTRY_PATH = 'bindings/raylib.ts';
  DATA_PATH = 'vendor/raylib.json';
  LINUX_LIBRARY_PATH = 'native/linux-x86_64/libraylib.so';
  WINDOWS_LIBRARY_PATH = 'native/windows-x86_64/raylib.dll';
  ENTRY_TEXT = 'export const version = "6.0";';
  DATA_TEXT = '{"structs": []}';
  LINUX_LIBRARY_TEXT = 'linux native bytes';
  WINDOWS_LIBRARY_TEXT = 'windows native bytes';

type
  { Serves fixture bytes for URLs and records every request. }
  TFixtureTransport = class(TGocciaProviderTransport)
  private
    FFailOnFetch: Boolean;
    FRequests: TStringList;
    FHosts: TStringList;
    FResponses: TStringList;
    FStatusCode: Integer;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Serve(const APath, AText: string);
    function Get(const AURL, AHost: string;
      const AMaxBytes: Integer): TGocciaProviderResponse; override;
    property FailOnFetch: Boolean read FFailOnFetch write FFailOnFetch;
    property Hosts: TStringList read FHosts;
    property Requests: TStringList read FRequests;
    property StatusCode: Integer read FStatusCode write FStatusCode;
  end;

  { A real request that answers 200 without sending anything. }
  TCapturingRequest = class(TGocciaProviderRequest)
  private
    FSent: Boolean;
  protected
    function Send: THTTPResponse; override;
  end;

  { The real transport with its last request kept, its answer captured. }
  TCapturingHTTPTransport = class(TGocciaHTTPProviderTransport)
  private
    FLast: TCapturingRequest;
    FURL: string;
    function GetOptions: THTTPRequestOptions;
    function GetSent: Boolean;
    function GetTimeout: Integer;
  protected
    function NewRequest(const AURL, APinnedHost: string;
      const ATimeoutMilliseconds, AMaxBytes: Integer):
      TGocciaProviderRequest; override;
  public
    destructor Destroy; override;
    property Options: THTTPRequestOptions read GetOptions;
    property Sent: Boolean read GetSent;
    property Timeout: Integer read GetTimeout;
    { the URL of the request, '' when none was made }
    property URL: string read FURL;
  end;

  TPackageStoreTests = class(TTestSuite)
  private
    FTempDirectories: TStringList;
    FAudit: TStringList;
    procedure RecordAudit(const AAllowed: Boolean;
      const ASubject, AReason: string);
    function Bytes(const AText: string): TBytes;
    function CreateProject: string;
    procedure WriteProject(const AProject: string);
    function CachePath(const AProject, AArtifactPath: string): string;
    function DeepProject(const ATemporaryLength: Integer): string;
    function TemporaryPath(const AProject: string): string;
    procedure ExpectWindowsCreates(const ALength: Integer;
      const AExpected: Boolean);
    function NewStore(const ATransport: TFixtureTransport):
      TGocciaProviderPackageStore;
    function PackageAddress: TGocciaProviderAddress;
    function ServeAll: TFixtureTransport;
    function MaterializeFails(const AStore: TGocciaProviderPackageStore;
      const AProject: string; out AMessage: string): Boolean;
    procedure WriteLock(const AProject: string);
    procedure WriteText(const APath, AText: string);

    procedure TestMaterializesEveryPinnedFile;
    procedure TestReusesVerifiedCacheWithoutNetwork;
    procedure TestRefetchesATamperedCacheFile;
    procedure TestHashMismatchIsNotCommitted;
    procedure TestNonSuccessResponseIsRefused;
    procedure TestUnpinnedPackageAndMissingLockfile;
    procedure TestCachedOnlyRefusesTheNetwork;
    procedure TestVerifyOnLoad;
    procedure TestMaterializesBelowADeepDirectory;
    procedure TestRefusesACachePathAtTheLengthLimit;
    procedure TestRefusesWhatWindowsRefusesWithoutLongPaths;
    procedure TestTransportPinsHostAndRefusesPrivateRanges;
    procedure TestTransportRefusesOtherURLs;
    procedure TestTransportDropsTabsAndLineBreaks;
    procedure TestTransportStopsWithTheRun;
    procedure TestNoPinnedHostAllowsNone;
    procedure TestTransportWaitsNoLongerThanTheRunDeadline;
    {$IFDEF UNIX}
    procedure TestRefusesSymlinkedCacheDirectory;
    procedure TestRefusesPlantedSymlinkInCache;
    procedure TestRefusesPlantedFileSymlink;
    procedure TestVerifiesThroughASymlinkedSpelling;
    {$ENDIF}
  protected
    procedure BeforeAll; override;
    procedure AfterAll; override;
    procedure BeforeEach; override;
  public
    procedure SetupTests; override;
  end;

{ TFixtureTransport }

constructor TFixtureTransport.Create;
begin
  inherited Create;
  FRequests := TStringList.Create;
  FHosts := TStringList.Create;
  FResponses := TStringList.Create;
  FStatusCode := 200;
end;

destructor TFixtureTransport.Destroy;
begin
  FResponses.Free;
  FHosts.Free;
  FRequests.Free;
  inherited;
end;

procedure TFixtureTransport.Serve(const APath, AText: string);
begin
  FResponses.Values[PackageArtifactURL('frostney', 'GocciaScript-Raylib',
    COMMIT, APath)] := AText;
end;

function TFixtureTransport.Get(const AURL, AHost: string;
  const AMaxBytes: Integer): TGocciaProviderResponse;
var
  ErrorOffset, Index: Integer;
begin
  FRequests.Add(AURL);
  FHosts.Add(AHost);
  if FFailOnFetch then
    raise EGocciaProviderTransportError.Create('unexpected provider GET');
  Index := FResponses.IndexOfName(AURL);
  if Index < 0 then
    raise EGocciaProviderTransportError.Create('no fixture for ' + AURL);
  Result.StatusCode := FStatusCode;
  if not TryEncodeUTF8(FResponses.ValueFromIndex[Index], Result.Body,
     ErrorOffset) then
    raise Exception.Create('fixture encoding');
end;

{ TCapturingRequest }

function TCapturingRequest.Send: THTTPResponse;
begin
  FSent := True;
  Result := Default(THTTPResponse);
  Result.StatusCode := 200;
end;

{ TCapturingHTTPTransport }

function TCapturingHTTPTransport.NewRequest(const AURL, APinnedHost: string;
  const ATimeoutMilliseconds, AMaxBytes: Integer): TGocciaProviderRequest;
begin
  if Assigned(FLast) then
    FLast.Release;
  FLast := TCapturingRequest.Create(AURL, APinnedHost, ATimeoutMilliseconds,
    AMaxBytes);
  FURL := AURL;
  FLast.AddReference;
  Result := FLast;
end;

destructor TCapturingHTTPTransport.Destroy;
begin
  if Assigned(FLast) then
    FLast.Release;
  inherited Destroy;
end;

function TCapturingHTTPTransport.GetOptions: THTTPRequestOptions;
begin
  Result := FLast.Options;
end;

{ read after Get returned, when the worker has finished }
function TCapturingHTTPTransport.GetSent: Boolean;
begin
  Result := Assigned(FLast) and FLast.Finished and FLast.FSent;
end;

function TCapturingHTTPTransport.GetTimeout: Integer;
begin
  if Assigned(FLast) then
    Result := FLast.TimeoutMilliseconds
  else
    Result := 0;
end;

{ The timeout the HTTP transport gives its request under ADeadline; False
  in ASent when it refused to send one. }
function RequestTimeout(const ADeadline: QWord; out ASent: Boolean): Integer;
var
  Transport: TCapturingHTTPTransport;
begin
  Transport := TCapturingHTTPTransport.Create;
  try
    Transport.Deadline := ADeadline;
    try
      Transport.Get('https://raw.githubusercontent.com/o/r/' + COMMIT +
        '/x.ts', GITHUB_RAW_HOST, PROVIDER_MAX_ARTIFACT_BYTES);
    except
      on EGocciaProviderTransportError do
        ;
    end;
    ASent := Transport.Sent;
    Result := Transport.Timeout;
  finally
    Transport.Free;
  end;
end;

{ TPackageStoreTests }

procedure TPackageStoreTests.SetupTests;
begin
  Test('Materializes every pinned file, every platform included',
    TestMaterializesEveryPinnedFile);
  Test('Reuses a verified cache without network access',
    TestReusesVerifiedCacheWithoutNetwork);
  Test('Refetches a cached file that does not match its pin',
    TestRefetchesATamperedCacheFile);
  Test('A fetched file with the wrong hash is never committed',
    TestHashMismatchIsNotCommitted);
  Test('A non-200 response is refused', TestNonSuccessResponseIsRefused);
  Test('An unpinned package or a missing lockfile is refused',
    TestUnpinnedPackageAndMissingLockfile);
  Test('Cached-only refuses the network', TestCachedOnlyRefusesTheNetwork);
  Test('Verify on load hashes the bytes about to be used', TestVerifyOnLoad);
  { Windows takes paths of 260 characters and more only with long paths
    enabled, and the programs declare themselves long-path aware (#2904).
    GOCCIA_REQUIRE_LONG_PATHS, which CI's Windows runners set (their system
    enables long paths), runs the test whatever this program says, so a
    program that lost its manifest fails rather than skips it. }
  {$IFDEF MSWINDOWS}
  if HostLongPathsEnabled or (GetEnvironmentVariable('GOCCIA_REQUIRE_LONG_PATHS') <> '') then
    Test('Materializes below a directory deep enough for paths over 260 characters',
      TestMaterializesBelowADeepDirectory)
  else
    Skip('Materializes below a directory deep enough for paths over 260 characters',
      TestMaterializesBelowADeepDirectory,
      'this system does not take long paths (the LongPathsEnabled policy)');
  {$ELSE}
  Skip('Materializes below a directory deep enough for paths over 260 characters',
    TestMaterializesBelowADeepDirectory, 'only Windows limits a path''s length');
  {$ENDIF}
  Test('A cache path at the path length limit is refused, naming it and its length',
    TestRefusesACachePathAtTheLengthLimit);
  { GOCCIA_EXPECT_NO_LONG_PATHS says this system has long paths off: CI's
    Windows runners set it in a step that turns the policy off (#2904) }
  {$IFDEF MSWINDOWS}
  if GetEnvironmentVariable('GOCCIA_EXPECT_NO_LONG_PATHS') <> '' then
    Test('Without long paths the store takes and refuses the paths Windows does',
      TestRefusesWhatWindowsRefusesWithoutLongPaths)
  else
    Skip('Without long paths the store takes and refuses the paths Windows does',
      TestRefusesWhatWindowsRefusesWithoutLongPaths,
      'set GOCCIA_EXPECT_NO_LONG_PATHS where the LongPathsEnabled policy is off');
  {$ELSE}
  Skip('Without long paths the store takes and refuses the paths Windows does',
    TestRefusesWhatWindowsRefusesWithoutLongPaths, 'only Windows limits a path''s length');
  {$ENDIF}
  Test('The HTTP transport pins the host and refuses private ranges',
    TestTransportPinsHostAndRefusesPrivateRanges);
  Test('The HTTP transport refuses URLs on another host or scheme',
    TestTransportRefusesOtherURLs);
  Test('The HTTP transport requests the URL without its tabs and line breaks',
    TestTransportDropsTabsAndLineBreaks);
  Test('The HTTP transport passes on the end of a run', TestTransportStopsWithTheRun);
  Test('A request without a pinned host reaches no host',
    TestNoPinnedHostAllowsNone);
  Test('The HTTP transport waits no longer than the run deadline',
    TestTransportWaitsNoLongerThanTheRunDeadline);
  {$IFDEF UNIX}
  Test('A symbolic-link .goccia directory is refused',
    TestRefusesSymlinkedCacheDirectory);
  Test('A symbolic link planted in the cache is refused',
    TestRefusesPlantedSymlinkInCache);
  Test('A symbolic link planted as a cache file is refused',
    TestRefusesPlantedFileSymlink);
  Test('Verify on load recognizes a package reached through a link',
    TestVerifiesThroughASymlinkedSpelling);
  {$ENDIF}
end;

procedure TPackageStoreTests.BeforeAll;
begin
  inherited BeforeAll;
  FTempDirectories := TStringList.Create;
  FAudit := TStringList.Create;
end;

procedure TPackageStoreTests.AfterAll;
var
  I: Integer;
begin
  for I := 0 to FTempDirectories.Count - 1 do
    RemoveTempTree(FTempDirectories[I]);
  FTempDirectories.Free;
  FAudit.Free;
  inherited AfterAll;
end;

procedure TPackageStoreTests.BeforeEach;
begin
  inherited BeforeEach;
  FAudit.Clear;
end;

procedure TPackageStoreTests.RecordAudit(const AAllowed: Boolean;
  const ASubject, AReason: string);
begin
  if AAllowed then
    FAudit.Add('allow ' + ASubject + ' ' + AReason)
  else
    FAudit.Add('deny ' + ASubject + ' ' + AReason);
end;

function TPackageStoreTests.Bytes(const AText: string): TBytes;
var
  ErrorOffset: Integer;
begin
  if not TryEncodeUTF8(AText, Result, ErrorOffset) then
    raise Exception.Create('fixture encoding');
end;

function TPackageStoreTests.CreateProject: string;
begin
  Result := CreateUniqueTempDir('goccia-package-store-');
  FTempDirectories.Add(Result);
  WriteProject(Result);
end;

{ The project's config and lockfile in AProject }
procedure TPackageStoreTests.WriteProject(const AProject: string);
begin
  WriteText(IncludeTrailingPathDelimiter(AProject) + 'goccia.json',
    '{"imports": {"raylib": "github:frostney/GocciaScript-Raylib@v0.10.0/' +
    ENTRY_PATH + '"}}');
  WriteLock(AProject);
end;

procedure TPackageStoreTests.WriteText(const APath, AText: string);
begin
  ForceDirectories(ExtractFileDir(APath));
  WriteUTF8FileText(APath, AText);
end;

procedure TPackageStoreTests.WriteLock(const AProject: string);

  function Pin(const APath, AText: string): string;
  begin
    Result := '"' + APath + '": {"sha256": "' + SHA256Hex(Bytes(AText)) + '"}';
  end;

begin
  WriteText(IncludeTrailingPathDelimiter(AProject) + 'goccia.lock.json',
    '{"version": 1, "packages": {"' + PACKAGE_KEY + '": {"ref": "tag", ' +
    '"commit": "' + COMMIT + '", "artifacts": {' +
    Pin(ENTRY_PATH, ENTRY_TEXT) + ', ' + Pin(DATA_PATH, DATA_TEXT) + ', ' +
    Pin(LINUX_LIBRARY_PATH, LINUX_LIBRARY_TEXT) + ', ' +
    Pin(WINDOWS_LIBRARY_PATH, WINDOWS_LIBRARY_TEXT) + '}}}}');
end;

function TPackageStoreTests.CachePath(const AProject,
  AArtifactPath: string): string;
begin
  Result := IncludeTrailingPathDelimiter(AProject) + '.goccia' + PathDelim +
    'packages' + PathDelim + 'github' + PathDelim + 'frostney' + PathDelim +
    'gocciascript-raylib' + PathDelim + COMMIT;
  if AArtifactPath <> '' then
    Result := Result + PathDelim + ToHostRelativePath(AArtifactPath);
end;

function TPackageStoreTests.ServeAll: TFixtureTransport;
begin
  Result := TFixtureTransport.Create;
  Result.Serve(ENTRY_PATH, ENTRY_TEXT);
  Result.Serve(DATA_PATH, DATA_TEXT);
  Result.Serve(LINUX_LIBRARY_PATH, LINUX_LIBRARY_TEXT);
  Result.Serve(WINDOWS_LIBRARY_PATH, WINDOWS_LIBRARY_TEXT);
end;

function TPackageStoreTests.NewStore(
  const ATransport: TFixtureTransport): TGocciaProviderPackageStore;
begin
  Result := TGocciaProviderPackageStore.Create(ATransport, False);
  Result.OnAudit := RecordAudit;
end;

function TPackageStoreTests.PackageAddress: TGocciaProviderAddress;
var
  Error: string;
begin
  if not TryParseProviderAddress(
     'github:frostney/GocciaScript-Raylib@v0.10.0/' + ENTRY_PATH, Result,
     Error) then
    raise Exception.Create(Error);
end;

function TPackageStoreTests.MaterializeFails(
  const AStore: TGocciaProviderPackageStore; const AProject: string;
  out AMessage: string): Boolean;
begin
  AMessage := '';
  try
    AStore.Materialize(PackageAddress,
      IncludeTrailingPathDelimiter(AProject) + 'goccia.json');
    Result := False;
  except
    on E: EGocciaProviderPackageError do
    begin
      AMessage := E.Message;
      Result := True;
    end;
  end;
end;

procedure TPackageStoreTests.TestMaterializesEveryPinnedFile;
var
  Project: string;
  Transport: TFixtureTransport;
  Store: TGocciaProviderPackageStore;
  Package: TGocciaMaterializedPackage;
  I: Integer;
begin
  Project := CreateProject;
  Transport := ServeAll;
  Store := NewStore(Transport);
  try
    Package := Store.Materialize(PackageAddress,
      IncludeTrailingPathDelimiter(Project) + 'goccia.json');
    Expect<string>(Package.Key).ToBe(PACKAGE_KEY);
    Expect<string>(Package.Root).ToBe(CachePath(Project, ''));
    Expect<Integer>(Transport.Requests.Count).ToBe(4);
    for I := 0 to Transport.Hosts.Count - 1 do
      Expect<string>(Transport.Hosts[I]).ToBe(GITHUB_RAW_HOST);
    Expect<string>(ReadUTF8FileText(CachePath(Project, ENTRY_PATH)))
      .ToBe(ENTRY_TEXT);
    { Every platform's library is materialized, not only this host's. }
    Expect<string>(ReadUTF8FileText(CachePath(Project, WINDOWS_LIBRARY_PATH)))
      .ToBe(WINDOWS_LIBRARY_TEXT);
    Expect<string>(ReadUTF8FileText(CachePath(Project, LINUX_LIBRARY_PATH)))
      .ToBe(LINUX_LIBRARY_TEXT);
    Expect<Boolean>(FAudit.IndexOf('allow ' + PackageArtifactURL('frostney',
      'GocciaScript-Raylib', COMMIT, ENTRY_PATH) + ' sha256 ok') >= 0)
      .ToBe(True);
    { A second resolution reuses the materialized package. }
    Expect<Boolean>(Store.Materialize(PackageAddress,
      IncludeTrailingPathDelimiter(Project) + 'goccia.json') = Package)
      .ToBe(True);
    Expect<Integer>(Transport.Requests.Count).ToBe(4);
  finally
    Store.Free;
    Transport.Free;
  end;
end;

{ A project whose longest cache path, the temporary of a native library,
  is ATemporaryLength characters long. }
function TPackageStoreTests.DeepProject(const ATemporaryLength: Integer): string;
var
  Base: string;
  Pad: Integer;
begin
  Base := CreateUniqueTempDir('goccia-package-store-');
  FTempDirectories.Add(Base);
  Pad := ATemporaryLength - Length(TemporaryPath(Base)) - 1;
  if Pad < 1 then
    raise Exception.Create('the temp directory is too deep for this test: ' + Base);
  Result := IncludeTrailingPathDelimiter(Base) + StringOfChar('p', Pad);
  WriteProject(Result);
end;

function TPackageStoreTests.TemporaryPath(const AProject: string): string;
begin
  Result := CachePath(AProject, LINUX_LIBRARY_PATH) + CacheFileTemporarySuffix;
end;

procedure TPackageStoreTests.TestMaterializesBelowADeepDirectory;
const
  LENGTHS: array[0..2] of Integer = (259, 260, 300);
var
  Project: string;
  Transport: TFixtureTransport;
  Store: TGocciaProviderPackageStore;
  I: Integer;
begin
  for I := Low(LENGTHS) to High(LENGTHS) do
  begin
    Project := DeepProject(LENGTHS[I]);
    Expect<Integer>(Length(TemporaryPath(Project))).ToBe(LENGTHS[I]);
    Transport := ServeAll;
    Store := NewStore(Transport);
    try
      Store.Materialize(PackageAddress,
        IncludeTrailingPathDelimiter(Project) + 'goccia.json');
      Expect<string>(ReadUTF8FileText(CachePath(Project, LINUX_LIBRARY_PATH)))
        .ToBe(LINUX_LIBRARY_TEXT);
      Expect<string>(ReadUTF8FileText(CachePath(Project, WINDOWS_LIBRARY_PATH)))
        .ToBe(WINDOWS_LIBRARY_TEXT);
    finally
      Store.Free;
      Transport.Free;
    end;
  end;
end;

{ The limit is Windows' MAX_PATH where long paths are not enabled; the store
  takes any, so the refusal runs on every host. }
procedure TPackageStoreTests.TestRefusesACachePathAtTheLengthLimit;
var
  Project, Message, Detail: string;
  Transport: TFixtureTransport;
  Store: TGocciaProviderPackageStore;
  Limit: Integer;
begin
  { one character under the limit is taken }
  Project := CreateProject;
  Transport := ServeAll;
  Store := NewStore(Transport);
  try
    Store.PathLengthLimit := Length(TemporaryPath(Project)) + 1;
    Store.Materialize(PackageAddress,
      IncludeTrailingPathDelimiter(Project) + 'goccia.json');
    Expect<string>(ReadUTF8FileText(CachePath(Project, LINUX_LIBRARY_PATH)))
      .ToBe(LINUX_LIBRARY_TEXT);
  finally
    Store.Free;
    Transport.Free;
  end;
  { at the limit it is refused }
  Project := CreateProject;
  Limit := Length(TemporaryPath(Project));
  Transport := ServeAll;
  Store := NewStore(Transport);
  try
    Store.PathLengthLimit := Limit;
    Message := '';
    Detail := '';
    try
      Store.Materialize(PackageAddress,
        IncludeTrailingPathDelimiter(Project) + 'goccia.json');
    except
      on E: EGocciaProviderPackageError do
      begin
        Message := E.Message;
        Detail := E.Detail;
      end;
    end;
    { the first of the two native libraries, whose temporaries are equally
      long, to be written; the message, which a script sees, has no host path }
    Expect<Boolean>(Pos(PACKAGE_KEY + ': native/', Message) = 1).ToBe(True);
    Expect<Boolean>(Pos(' could not be written to the package cache: its path ' +
      'is too long for this system', Message) > 0).ToBe(True);
    Expect<Boolean>(Pos(Project, Message) = 0).ToBe(True);
    Expect<Boolean>(Pos(CachePath(Project, 'native' + PathDelim), Detail) = 1).ToBe(True);
    Expect<Boolean>(Pos(' is ' + IntToStr(Limit) + ' characters long; this system takes ' +
      'paths of at most ' + IntToStr(Limit - 1) + ' characters', Detail) > 0).ToBe(True);
    { neither library file, its directory nor its temporary was made }
    Expect<Boolean>(FileExists(CachePath(Project, LINUX_LIBRARY_PATH))).ToBe(False);
    Expect<Boolean>(FileExists(CachePath(Project, WINDOWS_LIBRARY_PATH))).ToBe(False);
    Expect<Boolean>(DirectoryExists(CachePath(Project, 'native'))).ToBe(False);
    Expect<Boolean>(FileExists(TemporaryPath(Project))).ToBe(False);
  finally
    Store.Free;
    Transport.Free;
  end;
end;

{ Raises, naming the path and its length, unless the host makes a file at
  the temporary path of a project whose temporary is ALength characters long
  exactly when AExpected; its directories are made first. }
procedure TPackageStoreTests.ExpectWindowsCreates(const ALength: Integer;
  const AExpected: Boolean);
var
  Path: string;
  Handle: THandle;
  Created: Boolean;
begin
  Path := TemporaryPath(DeepProject(ALength));
  Expect<Integer>(Length(Path)).ToBe(ALength);
  if not ForceDirectories(ExtractFileDir(Path)) then
    raise Exception.Create('the directories of ' + Path + ' (' +
      IntToStr(Length(Path)) + ' characters) could not be made');
  Handle := FileCreate(Path);
  Created := Handle <> feInvalidHandle;
  if Created then
  begin
    FileClose(Handle);
    DeleteFile(Path);
  end;
  if Created <> AExpected then
    raise Exception.Create('the system ' + BoolToStr(Created, 'made', 'did not make') +
      ' a file at ' + Path + ' (' + IntToStr(Length(Path)) + ' characters)');
end;

{ With the policy off, the limit is the one Windows answers, not one the test
  sets: Windows creates a file at a path of 259 characters and refuses one of
  260, and the store with its own limit writes the first and refuses the
  second. }
procedure TPackageStoreTests.TestRefusesWhatWindowsRefusesWithoutLongPaths;
var
  Project, Message, Detail: string;
  Transport: TFixtureTransport;
  Store: TGocciaProviderPackageStore;
begin
  if HostLongPathsEnabled then
    raise Exception.Create('this program sees long paths enabled although ' +
      'GOCCIA_EXPECT_NO_LONG_PATHS says the LongPathsEnabled policy is off');
  Expect<Integer>(HostPathLengthLimit).ToBe(260);

  { Windows itself: a file at 259 characters is made, at 260 it is not }
  ExpectWindowsCreates(259, True);
  ExpectWindowsCreates(260, False);

  { the store: 259 is written }
  Project := DeepProject(259);
  Expect<Integer>(Length(TemporaryPath(Project))).ToBe(259);
  Transport := ServeAll;
  Store := NewStore(Transport);
  try
    Expect<Integer>(Store.PathLengthLimit).ToBe(260);
    Store.Materialize(PackageAddress,
      IncludeTrailingPathDelimiter(Project) + 'goccia.json');
    Expect<string>(ReadUTF8FileText(CachePath(Project, LINUX_LIBRARY_PATH)))
      .ToBe(LINUX_LIBRARY_TEXT);
  finally
    Store.Free;
    Transport.Free;
  end;

  { 260 is refused before its native directory is made, naming the path and
    the policy }
  Project := DeepProject(260);
  Expect<Integer>(Length(TemporaryPath(Project))).ToBe(260);
  Transport := ServeAll;
  Store := NewStore(Transport);
  try
    Message := '';
    Detail := '';
    try
      Store.Materialize(PackageAddress,
        IncludeTrailingPathDelimiter(Project) + 'goccia.json');
    except
      on E: EGocciaProviderPackageError do
      begin
        Message := E.Message;
        Detail := E.Detail;
      end;
    end;
    Expect<Boolean>(Pos(PACKAGE_KEY + ': native/', Message) = 1).ToBe(True);
    Expect<Boolean>(Pos(' could not be written to the package cache: its path ' +
      'is too long for this system', Message) > 0).ToBe(True);
    Expect<Boolean>(Pos(CachePath(Project, 'native' + PathDelim), Detail) = 1).ToBe(True);
    Expect<Boolean>(Pos(' is 260 characters long; this system takes paths of ' +
      'at most 259 characters unless long paths are enabled (the ' +
      'LongPathsEnabled policy)', Detail) > 0).ToBe(True);
    Expect<Boolean>(DirectoryExists(CachePath(Project, 'native'))).ToBe(False);
  finally
    Store.Free;
    Transport.Free;
  end;
end;

procedure TPackageStoreTests.TestReusesVerifiedCacheWithoutNetwork;
var
  Project: string;
  Transport: TFixtureTransport;
  Store: TGocciaProviderPackageStore;
begin
  Project := CreateProject;
  Transport := ServeAll;
  Store := NewStore(Transport);
  try
    Store.Materialize(PackageAddress, Project + PathDelim + 'goccia.json');
  finally
    Store.Free;
  end;
  Transport.FailOnFetch := True;
  Transport.Requests.Clear;
  Store := NewStore(Transport);
  try
    Store.Materialize(PackageAddress, Project + PathDelim + 'goccia.json');
    Expect<Integer>(Transport.Requests.Count).ToBe(0);
  finally
    Store.Free;
    Transport.Free;
  end;
end;

procedure TPackageStoreTests.TestRefetchesATamperedCacheFile;
var
  Project: string;
  Transport: TFixtureTransport;
  Store: TGocciaProviderPackageStore;
begin
  Project := CreateProject;
  WriteText(CachePath(Project, ENTRY_PATH), 'export const version = "evil";');
  Transport := ServeAll;
  Store := NewStore(Transport);
  try
    Store.Materialize(PackageAddress, Project + PathDelim + 'goccia.json');
    Expect<string>(ReadUTF8FileText(CachePath(Project, ENTRY_PATH)))
      .ToBe(ENTRY_TEXT);
    Expect<Boolean>(FAudit.IndexOf('deny ' + PACKAGE_KEY + '/' + ENTRY_PATH +
      ' the cached file does not match its pin') >= 0).ToBe(True);
  finally
    Store.Free;
    Transport.Free;
  end;
end;

procedure TPackageStoreTests.TestHashMismatchIsNotCommitted;
var
  Message, Project: string;
  Transport: TFixtureTransport;
  Store: TGocciaProviderPackageStore;
begin
  Project := CreateProject;
  Transport := ServeAll;
  Transport.Serve(DATA_PATH, '{"structs": ["tampered"]}');
  Store := NewStore(Transport);
  try
    Expect<Boolean>(MaterializeFails(Store, Project, Message)).ToBe(True);
    Expect<Boolean>(Pos('does not match its SHA-256', Message) > 0).ToBe(True);
    Expect<Boolean>(FileExists(CachePath(Project, DATA_PATH))).ToBe(False);
  finally
    Store.Free;
    Transport.Free;
  end;
end;

procedure TPackageStoreTests.TestNonSuccessResponseIsRefused;
var
  Message, Project: string;
  Transport: TFixtureTransport;
  Store: TGocciaProviderPackageStore;
begin
  Project := CreateProject;
  Transport := ServeAll;
  Transport.StatusCode := 404;
  Store := NewStore(Transport);
  try
    Expect<Boolean>(MaterializeFails(Store, Project, Message)).ToBe(True);
    Expect<Boolean>(Pos('HTTP 404', Message) > 0).ToBe(True);
    Expect<Boolean>(FileExists(CachePath(Project, ENTRY_PATH))).ToBe(False);
  finally
    Store.Free;
    Transport.Free;
  end;
end;

procedure TPackageStoreTests.TestUnpinnedPackageAndMissingLockfile;
var
  Address: TGocciaProviderAddress;
  Error, Message, Project: string;
  Transport: TFixtureTransport;
  Store: TGocciaProviderPackageStore;
begin
  Project := CreateProject;
  Transport := ServeAll;
  Transport.FailOnFetch := True;
  Store := NewStore(Transport);
  try
    TryParseProviderAddress('github:frostney/GocciaScript-Raylib@v0.11.0',
      Address, Error);
    try
      Store.Materialize(Address, Project + PathDelim + 'goccia.json');
      Message := '';
    except
      on E: EGocciaProviderPackageError do
        Message := E.Message;
    end;
    Expect<string>(Message).ToBe(
      'github:frostney/GocciaScript-Raylib@v0.11.0 is not pinned in ' +
      'goccia.lock.json; run GocciaRunner --install');
  finally
    Store.Free;
  end;
  DeleteFile(Project + PathDelim + 'goccia.lock.json');
  Store := NewStore(Transport);
  try
    Expect<Boolean>(MaterializeFails(Store, Project, Message)).ToBe(True);
    { The guest-visible message names no host path. }
    Expect<Boolean>(Pos(Project, Message) = 0).ToBe(True);
    Expect<Integer>(Transport.Requests.Count).ToBe(0);
  finally
    Store.Free;
    Transport.Free;
  end;
end;

procedure TPackageStoreTests.TestCachedOnlyRefusesTheNetwork;
var
  Message, Project: string;
  Transport: TFixtureTransport;
  Store: TGocciaProviderPackageStore;
begin
  Project := CreateProject;
  Transport := ServeAll;
  Store := NewStore(Transport);
  Store.CachedOnly := True;
  try
    Expect<Boolean>(MaterializeFails(Store, Project, Message)).ToBe(True);
    Expect<Boolean>(Pos('--cached-only', Message) > 0).ToBe(True);
    Expect<Integer>(Transport.Requests.Count).ToBe(0);
    Expect<Boolean>(DirectoryExists(Project + PathDelim + '.goccia'))
      .ToBe(False);
  finally
    Store.Free;
  end;

  { A complete cache runs; a tampered one fails without a fetch. }
  Store := NewStore(Transport);
  try
    Store.Materialize(PackageAddress, Project + PathDelim + 'goccia.json');
  finally
    Store.Free;
  end;
  Transport.Requests.Clear;
  Store := NewStore(Transport);
  Store.CachedOnly := True;
  try
    Store.Materialize(PackageAddress, Project + PathDelim + 'goccia.json');
  finally
    Store.Free;
  end;
  WriteText(CachePath(Project, LINUX_LIBRARY_PATH), 'tampered');
  Store := NewStore(Transport);
  Store.CachedOnly := True;
  try
    Expect<Boolean>(MaterializeFails(Store, Project, Message)).ToBe(True);
    Expect<Integer>(Transport.Requests.Count).ToBe(0);
  finally
    Store.Free;
    Transport.Free;
  end;
end;

procedure TPackageStoreTests.TestVerifyOnLoad;
var
  Message, Project: string;
  Transport: TFixtureTransport;
  Store: TGocciaProviderPackageStore;
  Refused: Boolean;
begin
  Project := CreateProject;
  Transport := ServeAll;
  Store := NewStore(Transport);
  try
    Store.Materialize(PackageAddress, Project + PathDelim + 'goccia.json');
    Expect<Boolean>(Store.OwnsPath(CachePath(Project, ENTRY_PATH))).ToBe(True);
    Expect<Boolean>(Store.OwnsPath(Project + PathDelim + 'app.js'))
      .ToBe(False);

    Store.VerifyContent(CachePath(Project, ENTRY_PATH), Bytes(ENTRY_TEXT));

    Refused := False;
    try
      Store.VerifyContent(CachePath(Project, ENTRY_PATH),
        Bytes('export const version = "swapped";'));
    except
      on E: EGocciaProviderVerificationError do
      begin
        Refused := True;
        Message := E.Message;
      end;
    end;
    Expect<Boolean>(Refused).ToBe(True);
    Expect<string>(Message).ToBe('Provider package file ' + PACKAGE_KEY + '/' +
      ENTRY_PATH + ' changed after it was verified');

    { A file in the package that the lockfile does not pin is refused. }
    Refused := False;
    try
      Store.VerifyContent(CachePath(Project, 'bindings/extra.ts'),
        Bytes('export {};'));
    except
      on E: EGocciaProviderVerificationError do
        Refused := True;
    end;
    Expect<Boolean>(Refused).ToBe(True);

    { Files outside every package are not the store's concern. }
    Store.VerifyContent(Project + PathDelim + 'app.js', Bytes('anything'));
  finally
    Store.Free;
    Transport.Free;
  end;
end;

procedure TPackageStoreTests.TestTransportPinsHostAndRefusesPrivateRanges;
var
  Transport: TCapturingHTTPTransport;
  Reason: string;
begin
  Transport := TCapturingHTTPTransport.Create;
  try
    Transport.Get('https://raw.githubusercontent.com/o/r/' + COMMIT + '/x.ts',
      GITHUB_RAW_HOST, PROVIDER_MAX_ARTIFACT_BYTES);
    Expect<Boolean>(Transport.Sent).ToBe(True);
    Expect<Integer>(Length(Transport.Options.Destination.AllowedHosts))
      .ToBe(1);
    Expect<string>(Transport.Options.Destination.AllowedHosts[0])
      .ToBe(GITHUB_RAW_HOST);
    Expect<Integer>(Transport.Timeout)
      .ToBe(PROVIDER_REQUEST_TIMEOUT_MILLISECONDS);
    Expect<Boolean>(Transport.Options.Destination.PrivateAddressPolicy =
      papDeny).ToBe(True);
    Expect<Int64>(Transport.Options.MaxResponseBodyBytes)
      .ToBe(PROVIDER_MAX_ARTIFACT_BYTES);
    { Every hop is judged: another host, or the pinned host on another
      port (a downgrade to http), is refused. }
    Expect<Boolean>(Assigned(Transport.Options.HostCheck)).ToBe(True);
    Expect<Boolean>(Transport.Options.HostCheck(GITHUB_RAW_HOST, 443, '',
      Reason)).ToBe(True);
    Expect<Boolean>(Transport.Options.HostCheck('evil.example', 443, '',
      Reason)).ToBe(False);
    Expect<Boolean>(Transport.Options.HostCheck(GITHUB_RAW_HOST, 80, '',
      Reason)).ToBe(False);
  finally
    Transport.Free;
  end;
end;

procedure TPackageStoreTests.TestTransportWaitsNoLongerThanTheRunDeadline;
var
  Sent: Boolean;
  Store: TGocciaProviderPackageStore;
  Timeout: Integer;
  Transport: TCapturingHTTPTransport;
begin
  { No run deadline: the request's own bound. }
  Expect<Integer>(RequestTimeout(0, Sent))
    .ToBe(PROVIDER_REQUEST_TIMEOUT_MILLISECONDS);
  Expect<Boolean>(Sent).ToBe(True);
  { A deadline sooner than the bound is the request's timeout. }
  Timeout := RequestTimeout(GetTickMilliseconds + 250, Sent);
  Expect<Boolean>(Sent).ToBe(True);
  Expect<Boolean>((Timeout > 0) and (Timeout <= 250)).ToBe(True);
  { A later one leaves the bound in force. }
  Expect<Integer>(RequestTimeout(GetTickMilliseconds +
    PROVIDER_REQUEST_TIMEOUT_MILLISECONDS * 2, Sent))
    .ToBe(PROVIDER_REQUEST_TIMEOUT_MILLISECONDS);
  { Once it has passed, no request starts: a package's later files are not
    fetched for a run that has ended. }
  RequestTimeout(GetTickMilliseconds, Sent);
  Expect<Boolean>(Sent).ToBe(False);
  RequestTimeout(1, Sent);
  Expect<Boolean>(Sent).ToBe(False);
  { The store's deadline is its transport's. }
  Transport := TCapturingHTTPTransport.Create;
  try
    Store := TGocciaProviderPackageStore.Create(Transport, False);
    try
      Store.Deadline := 12345;
      Expect<Boolean>(Transport.Deadline = 12345).ToBe(True);
    finally
      Store.Free;
    end;
  finally
    Transport.Free;
  end;
end;

procedure TPackageStoreTests.TestTransportRefusesOtherURLs;

  function Refused(const AURL: string): Boolean;
  var
    Transport: TCapturingHTTPTransport;
  begin
    Transport := TCapturingHTTPTransport.Create;
    try
      try
        Transport.Get(AURL, GITHUB_RAW_HOST, PROVIDER_MAX_ARTIFACT_BYTES);
        Result := False;
      except
        on EGocciaProviderTransportError do
          Result := not Transport.Sent;
      end;
    finally
      Transport.Free;
    end;
  end;

begin
  Expect<Boolean>(Refused('https://evil.example/o/r/x.ts')).ToBe(True);
  Expect<Boolean>(Refused('http://raw.githubusercontent.com/o/r/x.ts'))
    .ToBe(True);
  Expect<Boolean>(Refused('https://raw.githubusercontent.com:8443/x.ts'))
    .ToBe(True);
  Expect<Boolean>(Refused('not a url')).ToBe(True);
  { a host new URL() refuses, and user information }
  Expect<Boolean>(Refused('https://raw.githubusercontent.com%00/x.ts'))
    .ToBe(True);
  Expect<Boolean>(Refused('https://u@raw.githubusercontent.com/x.ts'))
    .ToBe(True);
end;

{ A run whose limits end the IDNA of a host stops: that is no URL's fault. }
function RefuseNativeWork(const AUnits: QWord): Boolean;
begin
  Result := False;
end;

procedure TPackageStoreTests.TestTransportStopsWithTheRun;
var
  Transport: TGocciaHTTPProviderTransport;
  Outcome: string;
begin
  Transport := TGocciaHTTPProviderTransport.Create;
  NativeWorkHook := RefuseNativeWork;
  try
    try
      Transport.Get('https://b' + WideChar($FC) + 'cher.example/',
        GITHUB_RAW_HOST, PROVIDER_MAX_ARTIFACT_BYTES);
      Outcome := 'answered';
    except
      on E: Exception do
        Outcome := E.ClassName;
    end;
  finally
    NativeWorkHook := nil;
    Transport.Free;
  end;
  Expect<string>(Outcome).ToBe('ENativeWorkStopped');
end;

{ The request is for the URL as the URL parser reads it, and an error names
  none of its control characters. }
procedure TPackageStoreTests.TestTransportDropsTabsAndLineBreaks;
var
  Transport: TCapturingHTTPTransport;
  Message: string;
begin
  Transport := TCapturingHTTPTransport.Create;
  try
    try
      Transport.Get(' https://raw.github'#9'usercontent.com/o/r'#13#10'/x.ts',
        GITHUB_RAW_HOST, PROVIDER_MAX_ARTIFACT_BYTES);
    except
      on EGocciaProviderTransportError do
        ;
    end;
    Expect<string>(Transport.URL)
      .ToBe('https://' + GITHUB_RAW_HOST + '/o/r/x.ts');
    Message := '';
    try
      Transport.Get('https://a'#10'b%00/'#9, GITHUB_RAW_HOST,
        PROVIDER_MAX_ARTIFACT_BYTES);
    except
      on E: EGocciaProviderTransportError do
        Message := E.Message;
    end;
    Expect<string>(Message)
      .ToBe('not a provider URL: https://a\u000Ab%00/\u0009');
  finally
    Transport.Free;
  end;
end;

{ The client reads an empty list of hosts as every host. }
procedure TPackageStoreTests.TestNoPinnedHostAllowsNone;
var
  Request: TGocciaProviderRequest;
begin
  Request := TGocciaProviderRequest.Create('https://127.0.0.1/', '', 1000, 1);
  try
    Request.Perform;
    Expect<Boolean>(Request.Failed).ToBe(True);
    Expect<string>(Request.ErrorMessage)
      .ToBe('fetch host not allowed: 127.0.0.1');
  finally
    Request.Release;
  end;
end;

{$IFDEF UNIX}
procedure TPackageStoreTests.TestRefusesSymlinkedCacheDirectory;
var
  Message, Outside, Project: string;
  Transport: TFixtureTransport;
  Store: TGocciaProviderPackageStore;
begin
  Project := CreateProject;
  Outside := CreateProject;
  fpSymlink(PAnsiChar(AnsiString(Outside)),
    PAnsiChar(AnsiString(Project + PathDelim + '.goccia')));
  Transport := ServeAll;
  Store := NewStore(Transport);
  try
    Expect<Boolean>(MaterializeFails(Store, Project, Message)).ToBe(True);
    Expect<Boolean>(Pos('symbolic link', Message) > 0).ToBe(True);
    Expect<Integer>(Transport.Requests.Count).ToBe(0);
  finally
    Store.Free;
    Transport.Free;
  end;
end;

procedure TPackageStoreTests.TestRefusesPlantedSymlinkInCache;
var
  Message, Outside, Project: string;
  Transport: TFixtureTransport;
  Store: TGocciaProviderPackageStore;
begin
  { A link planted where a package directory belongs would let the cache
    write, or hand a run bytes, outside .goccia. }
  Project := CreateProject;
  Outside := CreateProject;
  ForceDirectories(CachePath(Project, ''));
  fpSymlink(PAnsiChar(AnsiString(Outside)),
    PAnsiChar(AnsiString(CachePath(Project, 'bindings'))));
  Transport := ServeAll;
  Store := NewStore(Transport);
  try
    Expect<Boolean>(MaterializeFails(Store, Project, Message)).ToBe(True);
    Expect<Boolean>(Pos('symbolic link', Message) > 0).ToBe(True);
    Expect<Boolean>(FileExists(Outside + PathDelim + 'raylib.ts')).ToBe(False);
  finally
    Store.Free;
    Transport.Free;
  end;
end;

procedure TPackageStoreTests.TestRefusesPlantedFileSymlink;
var
  Message, Outside, Project: string;
  Transport: TFixtureTransport;
  Store: TGocciaProviderPackageStore;
begin
  { Even a link to a file holding exactly the pinned bytes is refused. }
  Project := CreateProject;
  Outside := CreateProject + PathDelim + 'entry.ts';
  WriteText(Outside, ENTRY_TEXT);
  ForceDirectories(CachePath(Project, 'bindings'));
  fpSymlink(PAnsiChar(AnsiString(Outside)),
    PAnsiChar(AnsiString(CachePath(Project, ENTRY_PATH))));
  Transport := ServeAll;
  Store := NewStore(Transport);
  try
    Expect<Boolean>(MaterializeFails(Store, Project, Message)).ToBe(True);
    Expect<Boolean>(Pos('symbolic link', Message) > 0).ToBe(True);
  finally
    Store.Free;
    Transport.Free;
  end;
end;

procedure TPackageStoreTests.TestVerifiesThroughASymlinkedSpelling;
var
  Link, Project: string;
  Transport: TFixtureTransport;
  Store: TGocciaProviderPackageStore;
  Refused: Boolean;
begin
  { The loader may reach a package file through a spelling that is not the
    store's; the canonical path still finds the package. }
  Project := CreateProject;
  Link := CreateProject + PathDelim + 'alias';
  fpSymlink(PAnsiChar(AnsiString(CachePath(Project, ''))),
    PAnsiChar(AnsiString(Link)));
  Transport := ServeAll;
  Store := NewStore(Transport);
  try
    Store.Materialize(PackageAddress, Project + PathDelim + 'goccia.json');
    Refused := False;
    try
      Store.VerifyContent(Link + PathDelim + 'bindings' + PathDelim +
        'raylib.ts', Bytes('tampered'));
    except
      on EGocciaProviderVerificationError do
        Refused := True;
    end;
    Expect<Boolean>(Refused).ToBe(True);
  finally
    Store.Free;
    Transport.Free;
  end;
end;
{$ENDIF}

begin
  TestRunnerProgram.AddSuite(TPackageStoreTests.Create(
    'Provider package store'));
  RunGocciaTests;

  ExitCode := TestResultToExitCode;
end.
