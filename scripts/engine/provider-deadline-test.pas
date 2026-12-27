program ProviderDeadlineTest;

{ A provider package's download under the run's deadline (--timeout) and its host's abort (CaptureAbortHandle): a
  request waits no longer than the deadline has left, a stalled one ends the run as its timeout or the abort does (not
  with an error an import() handler sees), and no download starts once the deadline has passed, so a package of many
  files does not run on past it. A download stalled where no cancellation reaches it (a name lookup) ends the run at
  the deadline or the abort too: its worker is left to finish, after the engine and the transport are gone, and
  writes nothing to the package cache. Without a deadline a request keeps its own 60 s bound. The stalled server is a
  loopback listener that accepts connections and never answers. Prints "Provider deadline: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils, Sockets,
  HTTPClient, HTTPClient.Types, Goccia.SHA256,
  Goccia.Capabilities,
  Goccia.Core,
  Goccia.Embed,
  Goccia.Packages.Address,
  Goccia.Packages.Transport,
  Goccia.Modules.Resolver;

const
  PACKAGE_KEY = 'github:acme/lib@v1.0.0';
  COMMIT = '3f9c2a1e5b7d0c4a8e6f1b2d3c4e5f6a7b8c9d0e';
  FILE_TEXT = 'export default 1;';
  TIMEOUT_MS = 300;

type
  TServe = (sStall, sAnswer, sLookup);

  { A request sent to the loopback listener (sStall), answered after Delay with FILE_TEXT (sAnswer), or answered after
    Delay without looking at its cancellation, as a name lookup blocks (sLookup). It uses only its own fields and the
    counters below, as the worker of an abandoned request must. }
  TFixtureRequest = class(TGocciaProviderRequest)
  protected
    function Send: THTTPResponse; override;
  public
    Serve: TServe;
    Port, Delay: Integer;
  end;

  { The HTTP transport with its requests the fixture's. It records each request's timeout. }
  TFixtureTransport = class(TGocciaHTTPProviderTransport)
  protected
    function NewRequest(const AURL, APinnedHost: string; const ATimeoutMilliseconds, AMaxBytes: Integer):
      TGocciaProviderRequest; override;
  public
    Serve: TServe;
    Port, AnswerDelay, Calls, LastTimeout: Integer;
  end;

  { requests its handle AAfter ms after it starts }
  TAborter = class(TThread)
  private
    FHandle: IGocciaAbortHandle;
    FAfter: Integer;
  protected
    procedure Execute; override;
  public
    constructor Create(const AHandle: IGocciaAbortHandle; const AAfter: Integer);
  end;

  THost = class
  public
    Lines: TStringList;
    constructor Create;
    destructor Destroy; override;
    procedure Grant(const ASpecifier: string; const AAddress: TGocciaProviderAddress);
    procedure Console(const AMethod, ALine: UnicodeString);
  end;

var
  { the sLookup requests that have begun and that have ended }
  LookupsStarted, LookupsEnded: LongInt;

function TFixtureRequest.Send: THTTPResponse;
var
  RequestOptions: THTTPRequestOptions;
begin
  if Serve = sStall then
  begin
    { the request's own cancellation is kept: the run's end cancels it }
    RequestOptions := Options;
    RequestOptions.Destination.AllowedHosts := ['127.0.0.1'];
    RequestOptions.Destination.PrivateAddressPolicy := papAllow;
    RequestOptions.HostCheck := nil;
    Exit(HTTPGet('https://127.0.0.1:' + IntToStr(Port) + '/', nil, RequestOptions));
  end;
  if Serve = sLookup then InterlockedIncrement(LookupsStarted);
  Sleep(Delay);
  Result := Default(THTTPResponse);
  Result.StatusCode := 200;
  Result.Body := TEncoding.UTF8.GetBytes(FILE_TEXT);
  if Serve = sLookup then InterlockedIncrement(LookupsEnded);
end;

function TFixtureTransport.NewRequest(const AURL, APinnedHost: string; const ATimeoutMilliseconds,
  AMaxBytes: Integer): TGocciaProviderRequest;
var
  Request: TFixtureRequest;
begin
  Inc(Calls);
  LastTimeout := ATimeoutMilliseconds;
  Request := TFixtureRequest.Create(AURL, APinnedHost, ATimeoutMilliseconds, AMaxBytes);
  Request.Serve := Serve;
  Request.Port := Port;
  Request.Delay := AnswerDelay;
  Result := Request;
end;

constructor TAborter.Create(const AHandle: IGocciaAbortHandle; const AAfter: Integer);
begin
  FHandle := AHandle;
  FAfter := AAfter;
  inherited Create(False);
end;

procedure TAborter.Execute;
begin
  Sleep(FAfter);
  FHandle.Request;
end;

constructor THost.Create;
begin
  inherited Create;
  Lines := TStringList.Create;
end;

destructor THost.Destroy;
begin
  Lines.Free;
  inherited Destroy;
end;

procedure THost.Grant(const ASpecifier: string; const AAddress: TGocciaProviderAddress);
begin
end;

procedure THost.Console(const AMethod, ALine: UnicodeString);
begin
  Lines.Add(UTF8Encode(ALine));
end;

procedure Check(ACondition: Boolean; const AMessage: string);
begin
  if not ACondition then raise Exception.Create(AMessage);
end;

{ a listener on a loopback port that never accepts: a connection completes in its backlog and is never answered }
function ListenSilently(out APort: Integer): TSocket;
var
  Address: TInetSockAddr;
  Length_: TSockLen;
begin
  Result := fpSocket(AF_INET, SOCK_STREAM, 0);
  Check(Result >= 0, 'socket failed');
  FillChar(Address, SizeOf(Address), 0);
  Address.sin_family := AF_INET;
  Address.sin_port := 0;
  Address.sin_addr := StrToNetAddr('127.0.0.1');
  Check(fpBind(Result, @Address, SizeOf(Address)) = 0, 'bind failed');
  Check(fpListen(Result, 16) = 0, 'listen failed');
  Length_ := SizeOf(Address);
  Check(fpGetSockName(Result, @Address, @Length_) = 0, 'getsockname failed');
  APort := ntohs(Address.sin_port);
end;

{ a project whose import map maps "lib" to the package, pinned with AFiles files of FILE_TEXT (index.js first) }
function MakeProject(const AFiles: Integer): string;
var
  Artifacts, Hash: string;
  I: Integer;
  Text: TStringList;
begin
  Result := IncludeTrailingPathDelimiter(GetTempDir(False)) + 'provider-deadline-' + IntToStr(GetProcessID) + '-' +
    IntToStr(Random(1000000));
  ForceDirectories(Result);
  Hash := SHA256Hex(TEncoding.UTF8.GetBytes(FILE_TEXT));
  Artifacts := '"index.js":{"sha256":"' + Hash + '"}';
  for I := 1 to AFiles - 1 do
    Artifacts := Artifacts + ',"part' + IntToStr(I) + '.js":{"sha256":"' + Hash + '"}';
  Text := TStringList.Create;
  try
    Text.Text := '{ "imports": { "lib": "' + PACKAGE_KEY + '/index.js" } }';
    Text.SaveToFile(Result + PathDelim + 'goccia.json');
    Text.Text := '{"packages":{"' + PACKAGE_KEY + '":{"artifacts":{' + Artifacts + '},"commit":"' + COMMIT +
      '","ref":"tag"}},"version":1}';
    Text.SaveToFile(Result + PathDelim + 'goccia.lock.json');
  finally
    Text.Free;
  end;
end;

procedure RemoveTree(const APath: string);
var
  Entry: TSearchRec;
begin
  if FindFirst(APath + PathDelim + '*', faAnyFile or faDirectory, Entry) = 0 then
  try
    repeat
      if (Entry.Name = '.') or (Entry.Name = '..') then Continue;
      if (Entry.Attr and faDirectory) <> 0 then RemoveTree(APath + PathDelim + Entry.Name)
      else DeleteFile(APath + PathDelim + Entry.Name);
    until FindNext(Entry) <> 0;
  finally
    FindClose(Entry);
  end;
  RemoveDir(APath);
end;

{ the files under APath, its subdirectories' included }
function CountFiles(const APath: string): Integer;
var
  Entry: TSearchRec;
begin
  Result := 0;
  if FindFirst(APath + PathDelim + '*', faAnyFile or faDirectory, Entry) = 0 then
  try
    repeat
      if (Entry.Name = '.') or (Entry.Name = '..') then Continue;
      if (Entry.Attr and faDirectory) <> 0 then Inc(Result, CountFiles(APath + PathDelim + Entry.Name))
      else Inc(Result);
    until FindNext(Entry) <> 0;
  finally
    FindClose(Entry);
  end;
end;

function FileText(const APath: string): string;
var
  Stream: TFileStream;
  Bytes: TBytes;
begin
  Stream := TFileStream.Create(APath, fmOpenRead or fmShareDenyNone);
  try
    SetLength(Bytes, Stream.Size);
    if Length(Bytes) > 0 then Stream.ReadBuffer(Bytes[0], Length(Bytes));
  finally
    Stream.Free;
  end;
  Result := TEncoding.UTF8.GetString(Bytes);
end;

{ every file under APath other than the project's goccia.json and goccia.lock.json holds FILE_TEXT }
function CachedWhole(const APath: string): Boolean;
var
  Entry: TSearchRec;
  Name: string;
begin
  Result := True;
  if FindFirst(APath + PathDelim + '*', faAnyFile or faDirectory, Entry) = 0 then
  try
    repeat
      if (Entry.Name = '.') or (Entry.Name = '..') then Continue;
      Name := APath + PathDelim + Entry.Name;
      if (Entry.Attr and faDirectory) <> 0 then
      begin
        if not CachedWhole(Name) then Exit(False);
      end
      else if (Entry.Name <> 'goccia.json') and (Entry.Name <> 'goccia.lock.json') and
        (FileText(Name) <> FILE_TEXT) then
        Exit(False);
    until FindNext(Entry) <> 0;
  finally
    FindClose(Entry);
  end;
end;

{ runs Source as Dir/entry.mjs with the fixture transport under ATimeout (0: none), its abort handle requested
  AAbortAfter ms in (0: never); AElapsed its wall time }
function RunProject(const ADir: string; ATransport: TFixtureTransport; AHost: THost; const ATimeout: Int64;
  const AAbortAfter: Integer; const ASource: UnicodeString; out AElapsed: QWord;
  AReadGrant: Boolean = True): TGocciaRunResult;
var
  Aborter: TAborter;
  Engine: TGocciaEngine;
  Resolver: TGocciaModuleResolver;
  Start: QWord;
begin
  Resolver := TGocciaModuleResolver.Create(IncludeTrailingPathDelimiter(ADir));
  try
    Resolver.LoadImportMap(ADir + PathDelim + 'goccia.json');
    Resolver.ProviderGrant := AHost.Grant;
    Resolver.ProviderTransport := ATransport;
    Engine := TGocciaEngine.Create;
    try
      { the host has no provider package check (ProviderGraph), so a read grant covers the packages }
      if AReadGrant then Engine.Capabilities := TGocciaCapabilities.None.Allow(gcRead);
      Engine.Resolver := Resolver;
      Engine.TimeoutMs := ATimeout;
      Engine.OnConsole := AHost.Console;
      Aborter := nil;
      Start := GetTickCount64;
      if AAbortAfter > 0 then Aborter := TAborter.Create(Engine.CaptureAbortHandle, AAbortAfter);
      try
        Result := Engine.Run(ADir + PathDelim + 'entry.mjs', ASource);
        AElapsed := GetTickCount64 - Start;
      finally
        if Aborter <> nil then
        begin
          Aborter.WaitFor;
          Aborter.Free;
        end;
      end;
    finally
      Engine.Free;
    end;
  finally
    Resolver.Free;
  end;
end;

procedure Expect(const AName: string; const AFiles: Integer; const AServe: TServe; const AAnswerDelay: Integer;
  const ATimeout: Int64; const AAbortAfter: Integer; const ASource: UnicodeString; const AAborted: TGocciaAbort;
  const AMaxElapsed: QWord; const AMaxCalls, ATimeoutLow, ATimeoutHigh: Integer; const AOutput: string;
  const APort: Integer);
var
  Dir: string;
  Elapsed, Until_: QWord;
  Host: THost;
  RunResult: TGocciaRunResult;
  Transport: TFixtureTransport;
begin
  Dir := MakeProject(AFiles);
  Host := THost.Create;
  Transport := TFixtureTransport.Create;
  try
    Transport.Serve := AServe;
    Transport.Port := APort;
    Transport.AnswerDelay := AAnswerDelay;
    RunResult := RunProject(Dir, Transport, Host, ATimeout, AAbortAfter, ASource, Elapsed);
    Check(RunResult.Aborted = AAborted, AName + ': the run ended as ' + IntToStr(Ord(RunResult.Aborted)) + ', ' +
      UTF8Encode(RunResult.ErrorMessage));
    Check(Elapsed <= AMaxElapsed, AName + ': the run took ' + IntToStr(Elapsed) + ' ms');
    Check((Transport.Calls >= 1) and (Transport.Calls <= AMaxCalls),
      AName + ': ' + IntToStr(Transport.Calls) + ' requests were made');
    Check((Transport.LastTimeout >= ATimeoutLow) and (Transport.LastTimeout <= ATimeoutHigh),
      AName + ': a request was given ' + IntToStr(Transport.LastTimeout) + ' ms');
    Check(Trim(Host.Lines.Text) = AOutput, AName + ': the script printed "' + Trim(Host.Lines.Text) + '"');
    { a download the run stopped waiting for finishes after the engine and the transport are gone, and leaves the
      package cache as it was: the project's two files and nothing else }
    if AServe = sLookup then
    begin
      Transport.Free;
      Transport := nil;
      Until_ := GetTickCount64 + QWord(AAnswerDelay) + 5000;
      while (InterlockedCompareExchange(LookupsEnded, 0, 0) < InterlockedCompareExchange(LookupsStarted, 0, 0)) and
        (GetTickCount64 < Until_) do
        Sleep(10);
      Check(LookupsEnded = LookupsStarted, AName + ': a stalled lookup never ended');
      { its worker's own teardown }
      Sleep(50);
    end;
    { what is cached is whole: a download the run ended is not written at all }
    Check(CachedWhole(Dir), AName + ': the package cache holds a partial file');
    if AServe in [sStall, sLookup] then
      Check(CountFiles(Dir) = 2, AName + ': ' + IntToStr(CountFiles(Dir) - 2) + ' files were cached')
    else if AAborted = gaNone then
      Check(CountFiles(Dir) > 2, AName + ': the download was not cached');
  finally
    Transport.Free;
    Host.Free;
    RemoveTree(Dir);
  end;
end;

{ without the grant, and with no provider package check, a downloaded package is refused as any other file }
procedure CheckNeedsReadGrant(const APort: Integer);
var
  Dir: string;
  Elapsed: QWord;
  Host: THost;
  RunResult: TGocciaRunResult;
  Transport: TFixtureTransport;
begin
  Dir := MakeProject(1);
  Host := THost.Create;
  Transport := TFixtureTransport.Create;
  try
    Transport.Serve := sAnswer;
    Transport.Port := APort;
    RunResult := RunProject(Dir, Transport, Host, 0, 0, 'import x from "lib"; console.log("loaded " + x);', Elapsed, False);
    Check(not RunResult.Ok and (RunResult.ErrorName = 'PermissionDenied') and (Host.Lines.Count = 0),
      'no read grant: ' + UTF8Encode(RunResult.ErrorMessage) + Host.Lines.Text);
    Check(Transport.Calls >= 1, 'no read grant: the package was not downloaded');
  finally
    Transport.Free;
    Host.Free;
    RemoveTree(Dir);
  end;
end;

var
  Listener: TSocket;
  Port: Integer;
begin
  Randomize;
  Listener := ListenSilently(Port);
  try
    { a stalled download for a static import ends at the deadline (plus the socket's slack), as the timeout }
    Expect('static import', 1, sStall, 0, TIMEOUT_MS, 0, 'import x from "lib"; console.log("loaded");', gaTimeout,
      2000, 1, 1, TIMEOUT_MS + 100, '', Port);
    { an import() whose download stalls: its rejection handler never runs }
    Expect('dynamic import', 1, sStall, 0, TIMEOUT_MS, 0,
      'import("lib").then(() => console.log("loaded"), (e) => console.log("handled " + e));', gaTimeout, 2000, 1, 1,
      TIMEOUT_MS + 100, '', Port);
    { twenty files answered in 90 ms each: the downloads stop at the deadline instead of each getting slack anew }
    Expect('many files', 20, sAnswer, 90, TIMEOUT_MS, 0, 'import x from "lib"; console.log("loaded");', gaTimeout,
      1000, 6, 1, TIMEOUT_MS + 100, '', Port);
    { the host's abort ends a run whose download stalls, at once rather than at the request's own 60 s bound }
    Expect('abort, static import', 1, sStall, 0, 0, TIMEOUT_MS, 'import x from "lib"; console.log("loaded");',
      gaHostAbort, 2000, 1, PROVIDER_REQUEST_TIMEOUT_MILLISECONDS, PROVIDER_REQUEST_TIMEOUT_MILLISECONDS, '', Port);
    Expect('abort, dynamic import', 1, sStall, 0, 0, TIMEOUT_MS,
      'import("lib").then(() => console.log("loaded"), (e) => console.log("handled " + e));', gaHostAbort, 2000, 1,
      PROVIDER_REQUEST_TIMEOUT_MILLISECONDS, PROVIDER_REQUEST_TIMEOUT_MILLISECONDS, '', Port);
    { a download stalled where its cancellation cannot reach it (a name lookup, here 4 s) still ends the run at the
      deadline or at the abort, and its late answer is not cached }
    Expect('timeout, stalled lookup', 1, sLookup, 4000, TIMEOUT_MS, 0, 'import x from "lib"; console.log("loaded");',
      gaTimeout, 2000, 1, 1, TIMEOUT_MS + 100, '', Port);
    Expect('abort, stalled lookup', 1, sLookup, 4000, 0, TIMEOUT_MS, 'import x from "lib"; console.log("loaded");',
      gaHostAbort, 2000, 1, PROVIDER_REQUEST_TIMEOUT_MILLISECONDS, PROVIDER_REQUEST_TIMEOUT_MILLISECONDS, '', Port);
    { without a deadline or an abort a request keeps its own bound, and its answer is cached }
    Expect('no deadline', 1, sAnswer, 0, 0, 0, 'import x from "lib"; console.log("loaded " + x);', gaNone, 5000, 1,
      PROVIDER_REQUEST_TIMEOUT_MILLISECONDS, PROVIDER_REQUEST_TIMEOUT_MILLISECONDS, 'loaded 1', Port);
    CheckNeedsReadGrant(Port);
  finally
    CloseSocket(Listener);
  end;
  WriteLn('Provider deadline: passed');
end.
