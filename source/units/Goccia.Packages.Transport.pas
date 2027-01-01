unit Goccia.Packages.Transport;

{ The network seam of provider packages (ADR 0122).

  A provider fetches from hosts its implementation fixes, never from a host
  a script, an import map, or a lockfile names. Every request is a GET with
  no body and no credentials, pinned to one host on every hop (a redirect to
  any other host, or to another port, is refused before it is sent), with
  private, loopback, and link-local destinations refused, a body ceiling,
  and a deadline: its own, or the run's (Deadline) when that comes first.

  The request runs on a worker thread of its own, which the requesting
  thread waits for (WaitForNativeEvent, so a host's abort wakes it). The
  run's deadline or its host's abort ends that wait at once, whatever the request is waiting on, its name lookup included;
  the request is then cancelled and left to end on its own. The worker
  shares only a counted TGocciaProviderRequest with the thread that gave up
  on it, which owns everything the request uses, so it never reaches the
  transport, the package store or the engine. The package cache is written
  by the requesting thread alone, with an answer it received.

  Tests substitute a fixture transport, or a request of their own through
  NewRequest. Nothing in a shipped binary can redirect a provider host:
  there is no option or environment variable for it. }

{$I Goccia.inc}

interface

uses
  Classes,
  SysUtils,

  HTTPClient.Cancellation,
  HTTPClient.Types;

const
  { Bounds one request, connect through body. }
  PROVIDER_REQUEST_TIMEOUT_MILLISECONDS = 60000;
  { Ceiling on one package file. }
  PROVIDER_MAX_ARTIFACT_BYTES = 64 * 1024 * 1024;
  PROVIDER_HTTPS_PORT = 443;
  { The longest the requesting thread waits before it looks at the deadline
    again. The request's end and a host's abort wake it at once. }
  PROVIDER_WAIT_SLICE_MILLISECONDS = 1000;

type
  EGocciaProviderTransportError = class(Exception);

  TGocciaProviderResponse = record
    StatusCode: Integer;
    Body: TBytes;
  end;

  TGocciaProviderTransport = class
  private
    FDeadline: QWord;
  public
    { One GET of AURL, which must be an https URL on AHost. Raises
      EGocciaProviderTransportError when the request cannot be made or is
      refused; any HTTP status is returned. }
    function Get(const AURL, AHost: string;
      const AMaxBytes: Integer): TGocciaProviderResponse; virtual; abstract;
    { The GetTickMilliseconds tick no request may wait past, for the run the
      requests are made for; 0 for none. }
    property Deadline: QWord read FDeadline write FDeadline;
  end;

  { One provider request, shared by the thread that waits for it and the
    worker that makes it; the last of them to release it frees it. It owns
    everything the request uses: its URL, its pinned host and the check that
    holds every hop to it, its cancellation, and its answer. }
  TGocciaProviderRequest = class
  private
    FReferenceCount: Integer;
    FFinished: Integer;
    FDone: PRTLEvent;
    FCancellation: TNetworkCancellation;
    FURL: string;
    FPinnedHost: string;
    FTimeoutMilliseconds: Integer;
    FOptions: THTTPRequestOptions;
    FResponse: THTTPResponse;
    FFailed: Boolean;
    FErrorMessage: string;
    function CheckHost(const AHost: string; const APort: Integer;
      const AResolvedAddress: string; out AReason: string): Boolean;
  protected
    { The request itself, on the worker. Tests override it to send the
      request elsewhere or to observe it without network access. It may use
      only the request's own state. }
    function Send: THTTPResponse; virtual;
  public
    { One GET of AURL, pinned to APinnedHost on PROVIDER_HTTPS_PORT, with a
      body of at most AMaxBytes, bounded by ATimeoutMilliseconds. }
    constructor Create(const AURL, APinnedHost: string;
      const ATimeoutMilliseconds, AMaxBytes: Integer);
    destructor Destroy; override;
    procedure AddReference;
    procedure Release;
    { On the worker: Send, its answer or its failure kept, then Finished set
      and Done signalled. }
    procedure Perform;
    { The waiting thread no longer waits: the request ends wherever it waits
      on the network within one poll, or when its name lookup returns. }
    procedure Cancel;
    function Finished: Boolean;
    property Done: PRTLEvent read FDone;
    property URL: string read FURL;
    property PinnedHost: string read FPinnedHost;
    property TimeoutMilliseconds: Integer read FTimeoutMilliseconds;
    property Options: THTTPRequestOptions read FOptions;
    { Read once Finished. }
    property Response: THTTPResponse read FResponse;
    property Failed: Boolean read FFailed;
    property ErrorMessage: string read FErrorMessage;
  end;

  TGocciaHTTPProviderTransport = class(TGocciaProviderTransport)
  private
    function RequestTimeoutMilliseconds: Integer;
    function Await(const ARequest: TGocciaProviderRequest;
      out AReason: string): Boolean;
  protected
    { The request for one GET, made on the requesting thread. Tests override
      it to return a request of their own. }
    function NewRequest(const AURL, APinnedHost: string;
      const ATimeoutMilliseconds, AMaxBytes: Integer):
      TGocciaProviderRequest; virtual;
  public
    function Get(const AURL, AHost: string;
      const AMaxBytes: Integer): TGocciaProviderResponse; override;
  end;

implementation

uses
  HTTPClient,

  Goccia.CriticalSections,
  Goccia.EngineFault,
  Goccia.FloatingPoint,
  Goccia.HTTP,
  Goccia.NativeLimits,
  Goccia.ThreadLaunch,
  Goccia.TimingUtils;

const
  HTTPS_SCHEME = 'https';

type
  { Makes one request and lets it go. It holds a reference of its own, so it
    may outlive the thread that started it and everything that thread
    owns. }
  TGocciaProviderWorker = class(TThread)
  private
    FRequest: TGocciaProviderRequest;
  protected
    procedure Execute; override;
  public
    constructor Create(const ARequest: TGocciaProviderRequest);
  end;

{ TGocciaProviderRequest }

constructor TGocciaProviderRequest.Create(const AURL, APinnedHost: string;
  const ATimeoutMilliseconds, AMaxBytes: Integer);
begin
  inherited Create;
  FReferenceCount := 1;
  FURL := AURL;
  FPinnedHost := LowerCase(APinnedHost);
  FTimeoutMilliseconds := ATimeoutMilliseconds;
  FCancellation := TNetworkCancellation.Create;
  FDone := RTLEventCreate;
  FOptions := GocciaHTTPRequestOptions(ATimeoutMilliseconds);
  FOptions.MaxResponseBodyBytes := AMaxBytes;
  { never an empty list, which would allow every host: an empty name in it
    allows none }
  FOptions.Destination.AllowedHosts := [FPinnedHost];
  FOptions.Destination.PrivateAddressPolicy := papDeny;
  FOptions.Destination.RequireHTTPS := True;
  FOptions.HostCheck := CheckHost;
  FOptions.Cancellation := FCancellation;
end;

{ also after a constructor that failed part way }
destructor TGocciaProviderRequest.Destroy;
begin
  if FDone <> nil then
    RTLEventDestroy(FDone);
  if FCancellation <> nil then
    FCancellation.Release;
  inherited Destroy;
end;

procedure TGocciaProviderRequest.AddReference;
begin
  AtomicIncrementInt32(FReferenceCount);
end;

{ The count drops through the fenced compare-exchange: on a weakly ordered
  target (AArch64) a plain atomic decrement has no fence, so the waiting
  thread's last read of the answer could follow the worker's free. }
procedure TGocciaProviderRequest.Release;
var
  Count: Integer;
begin
  repeat
    Count := AtomicLoadInt32(FReferenceCount);
  until AtomicCompareExchangeInt32(FReferenceCount, Count - 1, Count) = Count;
  if Count = 1 then
    Free;
end;

function TGocciaProviderRequest.CheckHost(const AHost: string;
  const APort: Integer; const AResolvedAddress: string;
  out AReason: string): Boolean;
begin
  Result := SameText(AHost, FPinnedHost) and
    (APort = PROVIDER_HTTPS_PORT);
  if not Result then
    AReason := 'a provider request may reach only ' + FPinnedHost + ':' +
      IntToStr(PROVIDER_HTTPS_PORT);
end;

function TGocciaProviderRequest.Send: THTTPResponse;
begin
  Result := HTTPGet(FURL, WithGocciaUserAgent(nil), FOptions);
end;

procedure TGocciaProviderRequest.Perform;
begin
  try
    FResponse := Send;
  except
    on E: Exception do
    begin
      { a fault stops the process (ADR 0201); escaping the worker, it would
        end the thread silently }
      if IsEngineFault(E) then
        AbortOnEngineFault('<provider download>', E);
      FFailed := True;
      FErrorMessage := E.Message;
    end;
  end;
  { the answer before the flag: the waiting thread reads it once the flag is
    set }
  WriteMemoryBarrier;
  AtomicExchangeInt32(FFinished, 1);
  RTLEventSetEvent(FDone);
end;

procedure TGocciaProviderRequest.Cancel;
begin
  FCancellation.Cancel;
end;

function TGocciaProviderRequest.Finished: Boolean;
begin
  Result := AtomicLoadInt32(FFinished) <> 0;
  if Result then
    ReadMemoryBarrier;
end;

{ TGocciaProviderWorker }

constructor TGocciaProviderWorker.Create(
  const ARequest: TGocciaProviderRequest);
begin
  FRequest := ARequest;
  inherited Create(True);
  FreeOnTerminate := True;
end;

procedure TGocciaProviderWorker.Execute;
var
  Started: TGocciaFloatingPointState;
begin
  { For the thread's whole life: it may have started with the host's
    exceptions enabled, and the system's TLS library and resolver, which the
    request goes through, expect the usual settings. }
  EnterGocciaFloatingPointScope(Started);
  try
    FRequest.Perform;
  finally
    FRequest.Release;
  end;
end;

{ TGocciaHTTPProviderTransport }

{ PROVIDER_REQUEST_TIMEOUT_MILLISECONDS, or what is left before Deadline when
  that is less. A request is not started once Deadline has passed: the run
  it is for has ended. }
function TGocciaHTTPProviderTransport.RequestTimeoutMilliseconds: Integer;
var
  Now: QWord;
begin
  Result := PROVIDER_REQUEST_TIMEOUT_MILLISECONDS;
  if Deadline = 0 then
    Exit;
  Now := GetTickMilliseconds;
  if Now >= Deadline then
    raise EGocciaProviderTransportError.Create(
      'the run''s deadline has passed');
  if Deadline - Now < QWord(Result) then
    Result := Integer(Deadline - Now);
end;

function TGocciaHTTPProviderTransport.NewRequest(const AURL,
  APinnedHost: string; const ATimeoutMilliseconds, AMaxBytes: Integer):
  TGocciaProviderRequest;
begin
  Result := TGocciaProviderRequest.Create(AURL, APinnedHost,
    ATimeoutMilliseconds, AMaxBytes);
end;

{ Waits for ARequest's answer: False, with the reason, when Deadline passes
  or the run is aborted first. }
function TGocciaHTTPProviderTransport.Await(
  const ARequest: TGocciaProviderRequest; out AReason: string): Boolean;
var
  Now: QWord;
  Slice: Cardinal;
begin
  while not ARequest.Finished do
  begin
    Now := GetTickMilliseconds;
    if (Deadline <> 0) and (Now >= Deadline) then
    begin
      AReason := 'the run''s deadline has passed';
      Exit(False);
    end;
    Slice := PROVIDER_WAIT_SLICE_MILLISECONDS;
    if (Deadline <> 0) and (Deadline - Now < Slice) then
      Slice := Cardinal(Deadline - Now);
    if not WaitForNativeEvent(ARequest.Done, Slice) then
    begin
      AReason := 'the run was aborted';
      Exit(False);
    end;
  end;
  Result := True;
end;

function TGocciaHTTPProviderTransport.Get(const AURL, AHost: string;
  const AMaxBytes: Integer): TGocciaProviderResponse;
var
  Parsed: THTTPParsedURL;
  Reason, URL: string;
  Request: TGocciaProviderRequest;
  Timeout: Integer;
  Worker: TGocciaProviderWorker;
begin
  try
    URL := NormalizeHTTPRequestURL(AURL);
    Parsed := ParseHTTPRequestURL(URL);
  except
    { a limit of the run ended the host's IDNA: the engine's error is pending }
    on ENativeWorkStopped do
      raise;
    on E: Exception do
    begin
      if IsEngineFault(E) then
        raise;
      raise EGocciaProviderTransportError.CreateFmt(
        'not a provider URL: %s', [EscapeControlCharacters(AURL)]);
    end;
  end;
  if (LowerCase(Parsed.Scheme) <> HTTPS_SCHEME) or
     not SameText(Parsed.Host, AHost) or
     (Parsed.Port <> PROVIDER_HTTPS_PORT) then
    raise EGocciaProviderTransportError.CreateFmt(
      'a provider request may reach only https://%s/: %s', [AHost, URL]);

  { no request starts for a run that has been aborted }
  if not WaitForNativeEvent(nil, 0) then
    raise EGocciaProviderTransportError.Create('the run was aborted');
  Timeout := RequestTimeoutMilliseconds;
  Request := NewRequest(URL, AHost, Timeout, AMaxBytes);
  try
    { the worker's reference, which it releases as it ends }
    Request.AddReference;
    try
      Worker := TGocciaProviderWorker.Create(Request);
    except
      on E: Exception do
      begin
        Request.Release;
        if IsEngineFault(E) then
          raise;
        raise EGocciaProviderTransportError.Create(
          'the request could not start: ' + E.Message);
      end;
    end;
    { on a host without threads the request runs now, to its end (Goccia.ThreadLaunch) }
    LaunchThread(Worker);
    if not Await(Request, Reason) then
    begin
      { the worker ends within one poll, or when its name lookup returns,
        and frees what it holds }
      Request.Cancel;
      raise EGocciaProviderTransportError.Create(Reason);
    end;
    if Request.Failed then
      raise EGocciaProviderTransportError.Create(Request.ErrorMessage);
    Result.StatusCode := Request.Response.StatusCode;
    Result.Body := Request.Response.Body;
  finally
    Request.Release;
  end;
end;

end.
