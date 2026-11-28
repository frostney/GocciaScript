program ProviderDeadlineTest;

{ A provider package's download under the run's deadline (--timeout): a request waits no longer than the deadline
  has left, a stalled one ends the run as its timeout does (not with an error an import() handler sees), and no
  download starts once the deadline has passed, so a package of many files does not run on past it. Without a
  deadline a request keeps its own 60 s bound. The stalled server is a loopback listener that accepts connections
  and never answers. Prints "Provider deadline: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils, Sockets,
  HTTPClient, HTTPTypes, SHA256,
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
  TServe = (sStall, sAnswer);

  { The HTTP transport with the request itself sent to the loopback listener (sStall) or answered after AnswerDelay
    with FILE_TEXT (sAnswer). It records each request's timeout. }
  TFixtureTransport = class(TGocciaHTTPProviderTransport)
  protected
    function Send(const AURL: string; const AAllowedHosts: TStrings; const ATimeoutMilliseconds: Integer;
      const APolicy: THTTPRequestPolicy): THTTPResponse; override;
  public
    Serve: TServe;
    Port, AnswerDelay, Calls, LastTimeout: Integer;
  end;

  THost = class
  public
    Lines: TStringList;
    constructor Create;
    destructor Destroy; override;
    procedure Grant(const ASpecifier: string; const AAddress: TGocciaProviderAddress);
    procedure Console(const AMethod, ALine: UnicodeString);
  end;

function TFixtureTransport.Send(const AURL: string; const AAllowedHosts: TStrings;
  const ATimeoutMilliseconds: Integer; const APolicy: THTTPRequestPolicy): THTTPResponse;
var
  Headers: THTTPHeaders;
  Policy: THTTPRequestPolicy;
begin
  Inc(Calls);
  LastTimeout := ATimeoutMilliseconds;
  if Serve = sAnswer then
  begin
    Sleep(AnswerDelay);
    Result := Default(THTTPResponse);
    Result.StatusCode := 200;
    Result.Body := TEncoding.UTF8.GetBytes(FILE_TEXT);
    Exit;
  end;
  SetLength(Headers, 0);
  Policy := APolicy;
  Policy.DenyPrivateRanges := False;
  Policy.HostCheck := nil;
  Result := HTTPGet('https://127.0.0.1:' + IntToStr(Port) + '/', Headers, nil, ATimeoutMilliseconds, Policy);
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

{ runs Source as Dir/entry.mjs with the fixture transport under ATimeout (0: none); AElapsed its wall time }
function RunProject(const ADir: string; ATransport: TFixtureTransport; AHost: THost; const ATimeout: Int64;
  const ASource: UnicodeString; out AElapsed: QWord): TGocciaRunResult;
var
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
      Engine.Resolver := Resolver;
      Engine.TimeoutMs := ATimeout;
      Engine.OnConsole := AHost.Console;
      Start := GetTickCount64;
      Result := Engine.Run(ADir + PathDelim + 'entry.mjs', ASource);
      AElapsed := GetTickCount64 - Start;
    finally
      Engine.Free;
    end;
  finally
    Resolver.Free;
  end;
end;

procedure Expect(const AName: string; const AFiles: Integer; const AServe: TServe; const AAnswerDelay: Integer;
  const ATimeout: Int64; const ASource: UnicodeString; const AAborted: TGocciaAbort; const AMaxElapsed: QWord;
  const AMaxCalls, ATimeoutLow, ATimeoutHigh: Integer; const AOutput: string; const APort: Integer);
var
  Dir: string;
  Elapsed: QWord;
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
    RunResult := RunProject(Dir, Transport, Host, ATimeout, ASource, Elapsed);
    Check(RunResult.Aborted = AAborted, AName + ': the run ended as ' + IntToStr(Ord(RunResult.Aborted)) + ', ' +
      UTF8Encode(RunResult.ErrorMessage));
    Check(Elapsed <= AMaxElapsed, AName + ': the run took ' + IntToStr(Elapsed) + ' ms');
    Check((Transport.Calls >= 1) and (Transport.Calls <= AMaxCalls),
      AName + ': ' + IntToStr(Transport.Calls) + ' requests were made');
    Check((Transport.LastTimeout >= ATimeoutLow) and (Transport.LastTimeout <= ATimeoutHigh),
      AName + ': a request was given ' + IntToStr(Transport.LastTimeout) + ' ms');
    Check(Trim(Host.Lines.Text) = AOutput, AName + ': the script printed "' + Trim(Host.Lines.Text) + '"');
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
    Expect('static import', 1, sStall, 0, TIMEOUT_MS, 'import x from "lib"; console.log("loaded");', gaTimeout,
      2000, 1, 1, TIMEOUT_MS + 100, '', Port);
    { an import() whose download stalls: its rejection handler never runs }
    Expect('dynamic import', 1, sStall, 0, TIMEOUT_MS,
      'import("lib").then(() => console.log("loaded"), (e) => console.log("handled " + e));', gaTimeout, 2000, 1, 1,
      TIMEOUT_MS + 100, '', Port);
    { twenty files answered in 90 ms each: the downloads stop at the deadline instead of each getting slack anew }
    Expect('many files', 20, sAnswer, 90, TIMEOUT_MS, 'import x from "lib"; console.log("loaded");', gaTimeout,
      1000, 6, 1, TIMEOUT_MS + 100, '', Port);
    { without a deadline a request keeps its own bound }
    Expect('no deadline', 1, sAnswer, 0, 0, 'import x from "lib"; console.log("loaded " + x);', gaNone, 5000, 1,
      PROVIDER_REQUEST_TIMEOUT_MILLISECONDS, PROVIDER_REQUEST_TIMEOUT_MILLISECONDS, 'loaded 1', Port);
  finally
    CloseSocket(Listener);
  end;
  WriteLn('Provider deadline: passed');
end.
