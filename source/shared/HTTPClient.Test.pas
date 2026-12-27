program HTTPClientTest;

{$I Goccia.inc}

uses
  {$IFDEF UNIX}cthreads, BaseUnix, Sockets,{$ENDIF}
  {$IF DEFINED(UNIX) AND NOT DEFINED(DARWIN)}ctypes, OpenSSL,{$IFEND}

  Classes,
  SysUtils,

  Goccia.CriticalSections,
  HPACK,
  HTTP2Connection,
  HTTPClient,
  HTTPConnection,
  HTTPConnections,
  HTTPTypes,
  NetworkAddress,
  NetworkCancellation,
  Goccia.ProcessEncoding,
  TestingPascalLibrary,
  TestingPascalLibrary.FileSystem,
  Goccia.TimingUtils,
  TransportSecurity;

type
  THTTPClientTests = class(TTestSuite)
  public
    procedure SetupTests; override;
    procedure TestCanonicalAuthorityParsing;
    procedure TestNonASCIIHostKeepsItsWholeAuthority;
    procedure TestAuditAuthorityOmitsUserInfo;
    procedure TestConnectionDeadlineBoundsBlockingWork;
    {$IFDEF UNIX}
    procedure TestReadCutShortByDeadlineIsATimeout;
    procedure TestReadsAWellFormedChunkedBody;
    procedure TestChunkCutShortIsAnError;
    procedure TestMissingLastChunkIsAnError;
    procedure TestMalformedChunkedBodyIsAnError;
    procedure TestContentLengthCutShortIsAnError;
    procedure TestTricklingTLSHandshakeTimesOut;
    procedure ExpectCancelEndsTheRequest(const AURL: string;
      const ATimeoutMilliseconds: Integer; const AUnblock: TThreadMethod);
    procedure TestCancelEndsASilentRead;
    procedure TestCancelEndsAStalledPostUpload;
    procedure TestCancelEndsASilentTLSHandshake;
    {$ENDIF}
    {$IFDEF LINUX}
    procedure TestCancelEndsAConnectionAttempt;
    procedure TestCancelEndsAConnectionAttemptOnItsOwnThread;
    {$ENDIF}
    {$IF DEFINED(UNIX) AND NOT DEFINED(DARWIN)}
    procedure TestSilentTLSPeerTimesOut;
    procedure TestCancelEndsASilentTLSRead;
    procedure ExpectResetFailsTheRequestOnly(const ABlockSigPipe: Boolean);
    procedure TestTLSPeerThatResetsDoesNotRaiseSigPipe;
    procedure TestResetWithSigPipeBlockedLeavesNoneToDeliver;
    procedure ExpectResetReusedTLSConnectionIsReplaced(
      const AResetBeforeNextRequest: Boolean);
    procedure TestResetReusedTLSConnectionIsReplaced;
    procedure TestSendOnResetTLSConnectionIsRetried;
    procedure TestChangedTrustStoreIsUsed;
    procedure TestIdleTLSConnectionAfterAFailedHandshake;
    procedure TestBrotliIsAcceptedOverTLS;
    procedure TestRequestsShareATLSConnection;
    procedure TestRequestsShareAnHTTP2Connection;
    procedure TestRequestsAtOnceShareAnHTTP2Connection;
    procedure TestRequestsAtOnceWithoutHTTP2;
    procedure TestHTTP2RequestTheServerRefused;
    procedure TestLostHTTP2Connection;
    procedure TestHTTP2ServerThatGoesAway;
    procedure TestHTTP2RequestThatEndsEarly;
    procedure TestHTTP2ReaderEndsEarly;
    procedure TestSharedHTTP2ConnectionIsChecked;
    procedure TestHTTP2StreamLimit;
    procedure TestHTTP2RequestRefusedAfterItsAnswerBegan;
    procedure TestHTTP2RequestLostAndRefused;
    procedure TestHTTP2IsForSharedConnections;
    procedure TestIdleHTTP2ConnectionsAreLimited;
    procedure TestHTTP2StreamLimitIsRemembered;
    procedure TestWaitingForAnotherConnection;
    {$IFEND}
    procedure TestRejectsAmbiguousAuthority;
    procedure TestAcceptsValidIPv6Literals;
    procedure TestRejectsNonIPv6BracketedAuthority;
    procedure TestAcceptsValidSchemes;
    procedure TestRejectsMalformedScheme;
    procedure TestRejectsRequestTargetControls;
    procedure TestNormalizesRequestURL;
    procedure TestHostRefusals;
    procedure TestResolvesRedirectLocation;
    {$IFDEF UNIX}
    procedure TestHeaderValuesAreSentOneBytePerCodeUnit;
    procedure TestHeaderValueAboveU00FFIsRefused;
    procedure TestHeaderNameAboveU00FFIsRefused;
    procedure TestSameOriginRedirectKeepsCredentials;
    procedure TestCrossOriginRedirectDropsCredentials;
    procedure TestReturnToOriginDoesNotRestoreCredentials;
    procedure TestManualRedirectModeAnswersWithTheRedirect;
    procedure TestErrorRedirectModeRefusesAnyRedirect;
    procedure TestRedirectToNonASCIIHostChecksItsASCIIForm;
    procedure TestTwentyRedirectsAreFollowed;
    procedure TestTwentyFirstRedirectIsANetworkError;
    procedure TestOnlyRedirectStatusesAreFollowed;
    procedure TestRedirectStatusesAreFollowed;
    procedure TestSeeOtherKeepsHead;
    procedure TestResponseBodyIsDecoded;
    procedure TestUndecodableBodyIsAnError;
    procedure TestDecodedBodyKeepsTheResponseLimit;
    procedure TestDeadlineEndsTheDecoding;
    procedure TestCancelEndsTheDecoding;
    procedure TestAcceptEncoding;
    procedure TestPostSendsBodyAndContentLength;
    procedure TestPostRedirectDropsBodyOn301_302_303;
    procedure TestPostRedirectPreservesBodyOn307_308;
    procedure TestPutPatchDeleteOptionsFraming;
    procedure TestPutPatchDeleteOptionsRedirects;
    procedure TestRequestRefusesOtherMethods;
    procedure TestEmptyLocationIsFollowed;
    procedure TestSameOriginRedirectsShareAConnection;
    procedure TestOtherMethodsNeverReuseAConnection;
    procedure TestSilentlyClosedConnectionIsReplaced;
    procedure TestAmbiguousFramingIsNotReused;
    procedure TestLeftoverBytesAreNotAResponse;
    procedure TestCrossOriginRedirectOpensAConnection;
    procedure TestLateLeftoverBytesAreNotAResponse;
    procedure TestArrivedResponseIsNotRequestedTwice;
    procedure TestInterimResponsesAreReadPast;
    procedure TestInterimResponsesShareTheHeaderLimit;
    procedure TestInterimResponsesKeepTheDeadline;
    procedure TestCancelAfterAnInterimResponse;
    procedure TestInterimResponsesOnReusedConnections;
    procedure TestResponsesWithoutHeaderLines;
    procedure TestConnectionCloseWhenNoReuseCanFollow;
    procedure TestSendOnResetConnectionIsRetried;
    procedure TestReusedHopChecksThePinnedAddress;
    procedure TestMethodHostCheckRefusesDisallowedName;
    procedure TestMethodHostCheckRefusesDisallowedAddress;
    procedure TestMethodHostCheckRechecksGetAfter303OnReusedConnection;
    procedure TestMethodHostCheckRefusesPostAfter307Redirect;
    procedure TestHostCheckFallbackWhenMethodHostCheckUnset;
    procedure TestRequestsShareAConnection;
    procedure TestRequestsThatFollowNothingShareAConnection;
    procedure TestConnectionsOfARedirectAreShared;
    procedure TestPostNeverTakesAnIdleConnection;
    procedure TestClosedIdleConnectionIsNotUsed;
    procedure TestLostRequestOnAnIdleConnectionIsSentAgain;
    procedure TestIdleConnectionWithStrayBytesIsNotUsed;
    procedure TestIdleConnectionServesItsOriginOnly;
    procedure TestIdleConnectionIsCheckedAgain;
    procedure TestIdleConnectionDropsItsOldTimeout;
    procedure TestIdleConnectionsAreLimited;
    procedure TestClosedConnectionsKeepNothing;
    {$IFDEF LINUX}
    procedure TestReusedHopChecksTheApprovedIPv6Winner;
    {$ENDIF}
    procedure TestReportsEachHop;
    procedure TestReportsAReplacedConnectionOnce;
    procedure TestReportsAHopRefusedAsItIsMadeAgain;
    procedure TestReportsACancelBetweenHops;
    procedure TestReportsNoHopForAURLThatDoesNotParse;
    procedure TestReportsAFailedHop;
    procedure TestReportsARefusedHop;
    procedure TestReportsWhyARequestEndedAtAHop;
    procedure TestReportsTheHeadersOfEachOrigin;
    {$ENDIF}
    procedure TestComparesOrigins;
    procedure TestClassifiesPrivateAddressRanges;
    procedure TestClassifiesPublicAddressesAsRoutable;
    procedure TestRejectsObfuscatedLoopbackForms;
    procedure TestResolvesLiteralAddressWithoutLookup;
    procedure TestResolvesLocalhostNamesToLoopback;
    procedure TestRefusesInvalidNamesWithoutALookup;
    procedure TestResolvesAHostNameToAnAddress;
    {$IFDEF UNIX}
    procedure TestResolvesAHostsFileName;
    {$ENDIF}
    procedure TestDefaultPolicyPreservesHistoricalBehavior;
  end;

{$IFDEF UNIX}
var
  GHostsFileName: string;
  GHostsFileAddresses: TStringList;
  GSigPipeCount: LongInt;

procedure CountSigPipe(ASignal: cint); cdecl;
begin
  InterlockedIncrement(GSigPipeCount);
end;

const
  { The name CI adds to /etc/hosts for the resolver checks
    (.github/scripts/add-hosts-file-fixtures.sh). }
  HOSTS_FILE_FIXTURE_NAME = 'goccia-hosts-file.test';

{ The hosts-file name the resolver test uses, and every address the file lists
  for it. When the environment variable GOCCIA_HOSTS_FILE_FIXTURE names one,
  CI has added it: that name is used even when the file does not list it, so
  the test fails instead of skipping. Otherwise HOSTS_FILE_FIXTURE_NAME is used
  when the file lists it under a loopback address, because another name could
  also resolve through DNS and would not show that the hosts file was read.
  Failing both, any loopback name other than localhost (which the client
  answers itself) is used, so the test also runs locally: Debian and Ubuntu
  list the machine's own hostname under 127.0.1.1. False when there is none. }
function FindLoopbackHostsFileName(out AName: string;
  const AAddresses: TStringList): Boolean;
var
  Lines, Fields: TStringList;
  Address, Candidate, Line, Required: string;
  CommentAt, I, J: Integer;
  Octets: array[0..3] of Byte;

  function IsLocalhost(const AValue: string): Boolean;
  begin
    Result := (AValue = 'localhost') or (AValue = 'localhost.') or
      (Pos('.localhost', AValue) > 0);
  end;

  function SplitLine(const AValue: string): Boolean;
  begin
    Fields.Clear;
    Line := AValue;
    CommentAt := Pos('#', Line);
    if CommentAt > 0 then
      Line := Copy(Line, 1, CommentAt - 1);
    Line := StringReplace(Trim(Line), #9, ' ', [rfReplaceAll]);
    Fields.DelimitedText := Line;
    Result := Fields.Count > 1;
  end;

  { Fills AAddresses with every address the file lists for ACandidate. }
  procedure CollectAddresses(const ACandidate: string);
  var
    LineIndex, FieldIndex: Integer;
  begin
    AAddresses.Clear;
    for LineIndex := 0 to Lines.Count - 1 do
      if SplitLine(Lines[LineIndex]) then
        for FieldIndex := 1 to Fields.Count - 1 do
          if LowerCase(Fields[FieldIndex]) = ACandidate then
            AAddresses.Add(Fields[0]);
  end;

  function IsLoopbackIPv4(const AValue: string): Boolean;
  begin
    Result := TryParseIPv4(AValue, Octets) and (Octets[0] = 127);
  end;
begin
  Result := False;
  AName := '';
  Required := LowerCase(Trim(GetEnvironmentVariable('GOCCIA_HOSTS_FILE_FIXTURE')));
  if (Required = '') and not FileExists('/etc/hosts') then
    Exit;
  Lines := TStringList.Create;
  Fields := TStringList.Create;
  try
    Fields.Delimiter := ' ';
    Fields.StrictDelimiter := False;
    if FileExists('/etc/hosts') then
      Lines.LoadFromFile('/etc/hosts');

    if Required <> '' then
    begin
      AName := Required;
      CollectAddresses(AName);
      Exit(True);
    end;

    CollectAddresses(HOSTS_FILE_FIXTURE_NAME);
    for I := 0 to AAddresses.Count - 1 do
      if IsLoopbackIPv4(AAddresses[I]) then
      begin
        AName := HOSTS_FILE_FIXTURE_NAME;
        Exit(True);
      end;

    for I := 0 to Lines.Count - 1 do
    begin
      if not SplitLine(Lines[I]) then
        Continue;
      Address := Fields[0];
      if not IsLoopbackIPv4(Address) then
        Continue;
      for J := 1 to Fields.Count - 1 do
      begin
        Candidate := LowerCase(Fields[J]);
        if (Candidate <> '') and not IsLocalhost(Candidate) then
        begin
          AName := Candidate;
          Break;
        end;
      end;
      if AName <> '' then
        Break;
    end;
    if AName = '' then
      Exit;
    CollectAddresses(AName);
    Result := True;
  finally
    Fields.Free;
    Lines.Free;
  end;
end;

{ A TCP socket bound to 127.0.0.1 on ARequestedPort, or on an ephemeral
  port for 0, and listening when AListen. -1 when another socket already
  holds ARequestedPort on 127.0.0.1. }
function TryCreateLoopbackListener(out APort: Word;
  const ARequestedPort: Word; const AListen: Boolean): cint;
var
  Address: TInetSockAddr;
  AddressLength: TSockLen;
  BindError: cint;
begin
  Result := fpSocket(AF_INET, SOCK_STREAM, 0);
  if Result < 0 then
    raise Exception.Create('socket failed');
  FillChar(Address, SizeOf(Address), 0);
  Address.sin_family := AF_INET;
  Address.sin_port := htons(ARequestedPort);
  Address.sin_addr := StrToNetAddr('127.0.0.1');
  AddressLength := SizeOf(Address);
  if fpBind(Result, @Address, SizeOf(Address)) <> 0 then
  begin
    BindError := SocketError;
    CloseSocket(Result);
    if BindError = ESysEADDRINUSE then
      Exit(-1);
    raise Exception.Create('loopback listener failed');
  end;
  if (AListen and (fpListen(Result, 1) <> 0)) or
     (fpGetSockName(Result, @Address, @AddressLength) <> 0) then
  begin
    CloseSocket(Result);
    raise Exception.Create('loopback listener failed');
  end;
  APort := ntohs(Address.sin_port);
end;

{ A TCP socket on an ephemeral 127.0.0.1 port, listening unless AListen is
  False. }
function CreateLoopbackListener(out APort: Word;
  const AListen: Boolean = True): cint;
begin
  Result := TryCreateLoopbackListener(APort, 0, AListen);
  if Result < 0 then
    raise Exception.Create('loopback listener failed');
end;

{ Closes a server's listener unless it was never opened. Each server sets
  its listener to -1 before anything in its constructor can raise: left at
  its initial 0, it would close the process's standard input. }
procedure CloseListener(const AListener: cint);
begin
  if AListener >= 0 then
    CloseSocket(AListener);
end;

{$IFDEF LINUX}
{ A TCP listener bound to ::1 on ARequestedPort. -1 when another socket
  already holds that port on ::1. }
function TryCreateIPv6LoopbackListener(const ARequestedPort: Word): cint;
var
  Address: TInetSockAddr6;
  BindError: cint;
begin
  Result := fpSocket(AF_INET6, SOCK_STREAM, 0);
  if Result < 0 then
    raise Exception.Create('IPv6 socket failed');
  FillChar(Address, SizeOf(Address), 0);
  Address.sin6_family := AF_INET6;
  Address.sin6_port := htons(ARequestedPort);
  Address.sin6_addr := StrToNetAddr6('::1');
  if fpBind(Result, @Address, SizeOf(Address)) <> 0 then
  begin
    BindError := SocketError;
    CloseSocket(Result);
    if BindError = ESysEADDRINUSE then
      Exit(-1);
    raise Exception.Create('IPv6 loopback listener failed');
  end;
  if fpListen(Result, 1) <> 0 then
  begin
    CloseSocket(Result);
    raise Exception.Create('IPv6 loopback listener failed');
  end;
end;

{ Binds 127.0.0.1 and ::1 on one port number, so a client that resolves
  localhost to both reaches either address on the same port. ::1 listens;
  127.0.0.1 listens only when AListenIPv4, so without it a connection there
  is refused. The kernel picks the IPv4 port, one that nothing on 127.0.0.1
  holds, where a test run's other sockets are. ::1 then takes the same
  number, and a pair whose IPv6 half is taken is dropped and a fresh one
  tried, up to ATTEMPTS times. }
procedure CreateLoopbackPortPair(out AIPv4Listener, AIPv6Listener: cint;
  out APort: Word; const AListenIPv4: Boolean);
const
  ATTEMPTS = 1000;
var
  Attempt: Integer;
begin
  for Attempt := 1 to ATTEMPTS do
  begin
    AIPv4Listener := TryCreateLoopbackListener(APort, 0, AListenIPv4);
    if AIPv4Listener < 0 then
      raise Exception.Create('loopback listener failed');
    try
      AIPv6Listener := TryCreateIPv6LoopbackListener(APort);
    except
      CloseSocket(AIPv4Listener);
      raise;
    end;
    if AIPv6Listener >= 0 then
      Exit;
    CloseSocket(AIPv4Listener);
  end;
  raise Exception.CreateFmt(
    'found no port free on both 127.0.0.1 and ::1 in %d tries', [ATTEMPTS]);
end;
{$ENDIF}

{ Accepts one connection within 10 s, or returns -1, so a server thread
  whose client never connected still ends and the test can join it. The
  connection's receives and sends are bounded by 10 s each too. }
function AcceptWithin(const AListener: cint;
  const AGivenUp: PBoolean = nil): cint;
const
  FIXTURE_TIMEOUT_MILLISECONDS = 10000;
  POLL_MILLISECONDS = 10;
var
  Descriptor: TPollFd;
  Timeout: TTimeVal;
  Waited: Integer;
begin
  Result := -1;
  Descriptor.fd := AListener;
  Descriptor.events := POLLIN;
  Descriptor.revents := 0;
  Waited := 0;
  while fpPoll(@Descriptor, 1, POLL_MILLISECONDS) <= 0 do
  begin
    Inc(Waited, POLL_MILLISECONDS);
    if (Waited >= FIXTURE_TIMEOUT_MILLISECONDS) or
       (Assigned(AGivenUp) and AGivenUp^) then
      Exit;
  end;
  Result := fpAccept(AListener, nil, nil);
  if Result < 0 then
    Exit;
  Timeout.tv_sec := FIXTURE_TIMEOUT_MILLISECONDS div 1000;
  Timeout.tv_usec := 0;
  fpSetSockOpt(Result, SOL_SOCKET, SO_RCVTIMEO, @Timeout, SizeOf(Timeout));
  fpSetSockOpt(Result, SOL_SOCKET, SO_SNDTIMEO, @Timeout, SizeOf(Timeout));
end;

{ Reads one request head from AConnection. }
function ReceiveRequestHead(const AConnection: cint): RawByteString;
var
  Buffer: array[0..4095] of Byte;
  Count: ssize_t;
begin
  Result := '';
  repeat
    Count := fpRecv(AConnection, @Buffer[0], SizeOf(Buffer), 0);
    if Count <= 0 then
      Exit;
    SetLength(Result, Length(Result) + Count);
    Move(Buffer[0], Result[Length(Result) - Count + 1], Count);
  until Pos(#13#10#13#10, Result) > 0;
end;

function FindHeader(const AHeaders: THTTPHeaders; const AName: string): string;
var
  I: Integer;
begin
  for I := 0 to High(AHeaders) do
    if SameText(AHeaders[I].Name, AName) then
      Exit(AHeaders[I].Value);
  Result := '';
end;

{ Closes AConnection with a reset (RST) rather than a FIN. }
procedure ResetOnClose(const AConnection: cint);
var
  Linger: TLinger;
begin
  Linger.l_onoff := 1;
  Linger.l_linger := 0;
  fpSetSockOpt(AConnection, SOL_SOCKET, SO_LINGER, @Linger, SizeOf(Linger));
end;

{ AConnection has bytes, or the peer's close, waiting to be read. }
function HasPendingInput(const AConnection: cint): Boolean;
var
  Readable: TPollFd;
begin
  Readable.fd := AConnection;
  Readable.events := POLLIN;
  Readable.revents := 0;
  Result := fpPoll(@Readable, 1, 0) <> 0;
end;

const
  { A redirect within the origin, and the answer that ends a chain. Typed, so
    a TLS server writes their bytes. }
  KEEP_ALIVE_HOP: RawByteString = 'HTTP/1.1 302 Found'#13#10 +
    'Location: /next'#13#10'Content-Length: 0'#13#10#13#10;
  KEEP_ALIVE_DONE: RawByteString = 'HTTP/1.1 200 OK'#13#10 +
    'Content-Length: 2'#13#10#13#10'ok';

type
  { A test server thread that can reset a kept connection when the client
    asks it to, between the client reading a redirect and writing its next
    request: the client's write is then the one that fails. }
  TResettableServer = class(TThread)
  private
    FResetRequested: Boolean;
    FResetNow: PRTLEvent;
    FResetDone: PRTLEvent;
  protected
    { In the server thread: waits for RequestReset and checks that the client
      kept AConnection (it has sent nothing since and not closed it), then
      resets it. False, with Failure set, when either did not happen. The
      caller frees any TLS session on AConnection first, which sends
      nothing, and must not use AConnection again. }
    function ResetWhenAsked(const AConnection: cint): Boolean;
    { Lets a client waiting in RequestReset go; called on every exit. }
    procedure ReleaseResetWaiter;
  public
    Failure: string;
    constructor Create;
    destructor Destroy; override;
    { In the client thread: asks for the reset and returns once it is done. }
    procedure RequestReset;
  end;

  { Observes each hop's name and address checks. On the second name check
    it calls OnRedirectHop. It refuses the address check numbered
    DenyAddressCheck. }
  THopGate = class
  public
    NameChecks: Integer;
    AddressChecks: Integer;
    DenyNameCheck: Integer;
    DenyAddressCheck: Integer;
    CheckedNames: string;
    CheckedAddresses: string;
    OnRedirectHop: TThreadMethod;
    function Check(const AHost: string; const APort: Integer;
      const AResolvedAddress: string; out AReason: string): Boolean;
  end;

constructor TResettableServer.Create;
begin
  FResetNow := RTLEventCreate;
  FResetDone := RTLEventCreate;
  inherited Create(False);
end;

destructor TResettableServer.Destroy;
begin
  inherited Destroy;
  { A descendant constructor that raises before it calls this one leaves
    both events unset. }
  if FResetNow <> nil then
    RTLEventDestroy(FResetNow);
  if FResetDone <> nil then
    RTLEventDestroy(FResetDone);
end;

procedure TResettableServer.RequestReset;
begin
  FResetRequested := True;
  RTLEventSetEvent(FResetNow);
  RTLEventWaitFor(FResetDone, 10000);
  { Loopback delivers the reset as the server closes; the pause only keeps a
    slow machine from writing first. }
  Sleep(50);
end;

function TResettableServer.ResetWhenAsked(const AConnection: cint): Boolean;
begin
  Result := False;
  RTLEventWaitFor(FResetNow, 10000);
  if not FResetRequested then
    Failure := 'the client did not check the redirect hop'
  { A client that did not keep the connection has closed it, and one that
    sent its next request has written to it. }
  else if HasPendingInput(AConnection) then
    Failure := 'the client did not keep the connection'
  else
  begin
    ResetOnClose(AConnection);
    CloseSocket(AConnection);
    Result := True;
  end;
  ReleaseResetWaiter;
end;

procedure TResettableServer.ReleaseResetWaiter;
begin
  RTLEventSetEvent(FResetDone);
end;

function THopGate.Check(const AHost: string; const APort: Integer;
  const AResolvedAddress: string; out AReason: string): Boolean;
begin
  AReason := '';
  Result := True;
  if AResolvedAddress = '' then
  begin
    Inc(NameChecks);
    CheckedNames := CheckedNames + AHost + ';';
    if NameChecks = DenyNameCheck then
    begin
      AReason := 'denied by the test';
      Exit(False);
    end;
    if (NameChecks = 2) and Assigned(OnRedirectHop) then
      OnRedirectHop;
  end
  else
  begin
    Inc(AddressChecks);
    CheckedAddresses := CheckedAddresses + AResolvedAddress + ';';
    if AddressChecks = DenyAddressCheck then
    begin
      AReason := 'denied by the test';
      Result := False;
    end;
  end;
end;

type
  { Keeps every exchange a request reports. }
  TExchangeLog = class
  public
    Exchanges: array of THTTPExchange;
    MarkedTime: Int64;
    { Cancelled as the first exchange is reported, when given. }
    Cancellation: TNetworkCancellation;
    procedure MarkTime;
    procedure Add(const AExchange: THTTPExchange);
    { A line for each: the method, the status, whether the connection was new
      or reused, and a letter for each step made, "-" for one not made. Checks
      that the steps fit in the exchange's whole time. }
    function Summary: string;
  end;

procedure TExchangeLog.MarkTime;
begin
  MarkedTime := GetNanoseconds;
end;

procedure TExchangeLog.Add(const AExchange: THTTPExchange);
begin
  SetLength(Exchanges, Length(Exchanges) + 1);
  Exchanges[High(Exchanges)] := AExchange;
  if Assigned(Cancellation) then
    Cancellation.Cancel;
end;

function TExchangeLog.Summary: string;
const
  STEP_LETTERS: array[THTTPExchangeStep] of Char = (
    'L', 'C', 'T', 'S', 'W', 'R');
  CONNECTION: array[Boolean] of string = (' new ', ' reused ');
var
  Exchange: THTTPExchange;
  Step: THTTPExchangeStep;
  Total: Int64;
begin
  Result := '';
  for Exchange in Exchanges do
  begin
    if Result <> '' then
      Result := Result + '|';
    Result := Result + Exchange.Method + ' ' + IntToStr(Exchange.StatusCode) +
      CONNECTION[Exchange.ReusedConnection];
    Total := 0;
    for Step := Low(THTTPExchangeStep) to High(THTTPExchangeStep) do
      if Exchange.StepNanoseconds[Step] = HTTP_STEP_NOT_MADE then
        Result := Result + '-'
      else
      begin
        Result := Result + STEP_LETTERS[Step];
        Inc(Total, Exchange.StepNanoseconds[Step]);
      end;
    if (Exchange.StartedNanoseconds = 0) or
       (Total > Exchange.FinishedNanoseconds - Exchange.StartedNanoseconds) then
      Result := Result + ' (its steps do not fit in its time)';
  end;
end;

type
  { Reads each request and writes its canned answer, closing after every
    response so tests can observe redirect hops. A port marker in an answer
    is replaced with this listener's port. }
  TCannedResponseServer = class(TThread)
  private
    FListener: cint;
    FResponses: array of RawByteString;
    FRequestHeads: array of RawByteString;
    FRequestBodies: array of RawByteString;
  protected
    procedure Execute; override;
  public
    Port: Word;
    constructor Create(const AResponses: array of RawByteString);
    destructor Destroy; override;
    function RequestHead(const AConnection: Integer): RawByteString;
    function RequestBody(const AConnection: Integer): RawByteString;
  end;

constructor TCannedResponseServer.Create(
  const AResponses: array of RawByteString);
var
  I: Integer;
begin
  FListener := -1;
  SetLength(FResponses, Length(AResponses));
  SetLength(FRequestHeads, Length(AResponses));
  SetLength(FRequestBodies, Length(AResponses));
  for I := 0 to High(AResponses) do
    FResponses[I] := AResponses[I];
  FListener := CreateLoopbackListener(Port);
  inherited Create(False);
end;

destructor TCannedResponseServer.Destroy;
begin
  CloseListener(FListener);
  inherited Destroy;
end;

function TCannedResponseServer.RequestHead(
  const AConnection: Integer): RawByteString;
begin
  Result := FRequestHeads[AConnection - 1];
end;

function TCannedResponseServer.RequestBody(
  const AConnection: Integer): RawByteString;
begin
  Result := FRequestBodies[AConnection - 1];
end;

procedure ReceiveRequestMessage(const AConnection: cint;
  out AHead, ABody: RawByteString);
var
  Raw: RawByteString;
  Buffer: array[0..4095] of Byte;
  Count: ssize_t;
  HeadEnd, ContentLen, LinePos, ColonPos, EndPos: Integer;
  HeadLower, LenStr: string;
begin
  Raw := ReceiveRequestHead(AConnection);
  HeadEnd := Pos(#13#10#13#10, Raw);
  if HeadEnd = 0 then
  begin
    AHead := Raw;
    ABody := '';
    Exit;
  end;
  AHead := Copy(Raw, 1, HeadEnd + 3);
  ABody := Copy(Raw, HeadEnd + 4, MaxInt);
  ContentLen := 0;
  HeadLower := LowerCase(string(AHead));
  LinePos := Pos(#13#10'content-length:', HeadLower);
  if LinePos > 0 then
  begin
    ColonPos := LinePos + Length(#13#10'content-length:');
    EndPos := Pos(#13#10, Copy(HeadLower, ColonPos, MaxInt));
    if EndPos > 0 then
      LenStr := Trim(Copy(HeadLower, ColonPos, EndPos - 1))
    else
      LenStr := Trim(Copy(HeadLower, ColonPos, MaxInt));
    ContentLen := StrToIntDef(LenStr, 0);
  end;
  while Length(ABody) < ContentLen do
  begin
    Count := fpRecv(AConnection, @Buffer[0], SizeOf(Buffer), 0);
    if Count <= 0 then
      Break;
    SetLength(ABody, Length(ABody) + Count);
    Move(Buffer[0], ABody[Length(ABody) - Count + 1], Count);
  end;
  if Length(ABody) > ContentLen then
    SetLength(ABody, ContentLen);
end;

procedure TCannedResponseServer.Execute;
var
  Connection: cint;
  I: Integer;
  Reply: RawByteString;
begin
  for I := 0 to High(FResponses) do
  begin
    Connection := AcceptWithin(FListener);
    if Connection < 0 then
      Exit;
    try
      ReceiveRequestMessage(Connection, FRequestHeads[I], FRequestBodies[I]);
      Reply := FResponses[I];
      if Pos('{port}', Reply) > 0 then
        Reply := RawByteString(StringReplace(string(Reply),
          '{port}', IntToStr(Port), [rfReplaceAll]));
      if Reply <> '' then
        fpSend(Connection, @Reply[1], Length(Reply),
          {$IFDEF LINUX}MSG_NOSIGNAL{$ELSE}0{$ENDIF});
    finally
      CloseSocket(Connection);
    end;
  end;
end;

{ Fetches http://127.0.0.1/ from a server that answers ARawResponse, and
  returns the body as text, or the client's error message after 'error: '. }
function FetchCanned(const ARawResponse: RawByteString): string;
var
  Body: RawByteString;
  Headers: THTTPHeaders;
  Response: THTTPResponse;
  Server: TCannedResponseServer;
begin
  SetLength(Headers, 0);
  Server := TCannedResponseServer.Create([ARawResponse]);
  try
    try
      Response := HTTPGet(Format('http://127.0.0.1:%d/', [Server.Port]),
        Headers, nil, 5000);
      SetLength(Body, Length(Response.Body));
      if Length(Response.Body) > 0 then
        Move(Response.Body[0], Body[1], Length(Response.Body));
      Result := string(Body);
    except
      on E: EHTTPError do
        Result := 'error: ' + E.Message;
    end;
    Server.WaitFor;
  finally
    Server.Free;
  end;
end;

const
  CHUNKED_HEAD = 'HTTP/1.1 200 OK'#13#10 +
    'Transfer-Encoding: chunked'#13#10 +
    'Connection: close'#13#10#13#10;
  TRUNCATED_BODY = 'error: HTTP response body ended before its declared length';
  MALFORMED_CHUNKED_BODY = 'error: Invalid HTTP response: malformed chunked body';

type
  { Runs one HTTPGet off the test thread, so a client that never returns
    fails the test instead of hanging it. }
  TClientRequest = class(TThread)
  private
    FURL: string;
    FTimeoutMilliseconds: Integer;
    FCancellation: TNetworkCancellation;
    FIsPost: Boolean;
    FPostBody: TBytes;
    FDone: PRTLEvent;
  protected
    procedure Execute; override;
  public
    { An embedder that blocks SIGPIPE on the thread that fetches: the signal
      a failed write raises must not stay pending to end the process when the
      block is lifted. }
    BlockSigPipe: Boolean;
    ErrorMessage: string;
    { ACancellation (nil for none) is the request policy's; the caller keeps
      it until the request has ended. }
    constructor Create(const AURL: string;
      const ATimeoutMilliseconds: Integer;
      const ABlockSigPipe: Boolean = False;
      const ACancellation: TNetworkCancellation = nil;
      const AIsPost: Boolean = False;
      const APostBody: TBytes = nil);
    destructor Destroy; override;
    function WaitDone(const AMilliseconds: Cardinal): Boolean;
  end;

  { Accepts one connection, reads the client's hello, then answers with the
    header of a 16 KiB TLS handshake record and trickles its body one byte
    every 100 ms until Release: every receive gets a byte before any receive
    timeout, so only a deadline over the whole handshake ends it. }
  TTricklingTLSServer = class(TThread)
  private
    FListener: cint;
    FReleased: Boolean;
  protected
    procedure Execute; override;
  public
    Port: Word;
    constructor Create;
    destructor Destroy; override;
    procedure Release;
  end;

constructor TClientRequest.Create(const AURL: string;
  const ATimeoutMilliseconds: Integer; const ABlockSigPipe: Boolean;
  const ACancellation: TNetworkCancellation; const AIsPost: Boolean;
  const APostBody: TBytes);
begin
  BlockSigPipe := ABlockSigPipe;
  FCancellation := ACancellation;
  FIsPost := AIsPost;
  FPostBody := APostBody;
  FURL := AURL;
  FTimeoutMilliseconds := ATimeoutMilliseconds;
  FDone := RTLEventCreate;
  inherited Create(False);
end;

destructor TClientRequest.Destroy;
begin
  RTLEventDestroy(FDone);
  inherited Destroy;
end;

procedure TClientRequest.Execute;
var
  Headers: THTTPHeaders;
  PipeSet: TSigSet;
  Policy: THTTPRequestPolicy;
begin
  SetLength(Headers, 0);
  Policy := DefaultHTTPPolicy;
  Policy.Cancellation := FCancellation;
  fpSigEmptySet(PipeSet);
  fpSigAddSet(PipeSet, SIGPIPE);
  try
    if BlockSigPipe then
      fpSigProcMask(SIG_BLOCK, @PipeSet, nil);
    try
      if FIsPost then
        HTTPPost(FURL, Headers, FPostBody, nil, FTimeoutMilliseconds, Policy)
      else
        HTTPGet(FURL, Headers, nil, FTimeoutMilliseconds, Policy);
      ErrorMessage := '(no error)';
    except
      on E: Exception do
        ErrorMessage := E.Message;
    end;
    { Lifting the block delivers a SIGPIPE left pending, which the handler
      counts. }
    if BlockSigPipe then
      fpSigProcMask(SIG_UNBLOCK, @PipeSet, nil);
  finally
    RTLEventSetEvent(FDone);
  end;
end;

function TClientRequest.WaitDone(const AMilliseconds: Cardinal): Boolean;
var
  Deadline: Int64;
begin
  Deadline := GetNanoseconds + Int64(AMilliseconds) * 1000000;
  repeat
    RTLEventWaitFor(FDone, 50);
    if Finished then
      Exit(True);
  until GetNanoseconds >= Deadline;
  Result := Finished;
end;

constructor TTricklingTLSServer.Create;
begin
  FListener := -1;
  FListener := CreateLoopbackListener(Port);
  inherited Create(False);
end;

destructor TTricklingTLSServer.Destroy;
begin
  CloseListener(FListener);
  inherited Destroy;
end;

procedure TTricklingTLSServer.Release;
begin
  FReleased := True;
end;

procedure TTricklingTLSServer.Execute;
const
  RECORD_HEADER: array[0..4] of Byte = ($16, $03, $03, $40, $00);
var
  Buffer: array[0..4095] of Byte;
  Connection: cint;
  Filler: Byte;
begin
  Connection := AcceptWithin(FListener);
  if Connection < 0 then
    Exit;
  try
    if fpRecv(Connection, @Buffer[0], SizeOf(Buffer), 0) <= 0 then
      Exit;
    if fpSend(Connection, @RECORD_HEADER[0], SizeOf(RECORD_HEADER),
      {$IFDEF LINUX}MSG_NOSIGNAL{$ELSE}0{$ENDIF}) <> SizeOf(RECORD_HEADER) then
      Exit;
    Filler := 0;
    while not FReleased do
    begin
      Sleep(100);
      if fpSend(Connection, @Filler, 1,
        {$IFDEF LINUX}MSG_NOSIGNAL{$ELSE}0{$ENDIF}) <> 1 then
        Exit;
    end;
  finally
    CloseSocket(Connection);
  end;
end;
{$ENDIF}

{$IF DEFINED(UNIX) AND NOT DEFINED(DARWIN)}
{ A self-signed certificate for the name localhost and its key, used only by
  the loopback TLS test below, which trusts it through SSL_CERT_FILE. }
const
  TEST_CERTIFICATE =
    '-----BEGIN CERTIFICATE-----'#10 +
    'MIIDQjCCAiqgAwIBAgIUI0gsQc8cnyWxwWtIsgACcbZoZT4wDQYJKoZIhvcNAQEL'#10 +
    'BQAwFDESMBAGA1UEAwwJbG9jYWxob3N0MCAXDTI2MTAxOTE2NTc1MVoYDzIxMjYw'#10 +
    'OTI1MTY1NzUxWjAUMRIwEAYDVQQDDAlsb2NhbGhvc3QwggEiMA0GCSqGSIb3DQEB'#10 +
    'AQUAA4IBDwAwggEKAoIBAQCuinMenuiQID5kibcniRxTBa+EtJLjCJIckBPihDOl'#10 +
    'hT81WiNU7aFApq67YbAyahuh/frqX6UVQIa/r86epWVGK5v2wghPHUZL3YNqKpnQ'#10 +
    'B5XhoHMlqSLhCMfEALAwfwSCk5e26viN7pviR5TK4gmpqNEctoeaWnNKEdgdbGML'#10 +
    'JJj7TOW0ouA+/HswaQSAqTkBCKOB3CBIaVifS2iXFGsvS1xS/msUWT9QeyJhqBHZ'#10 +
    'AoqKdlr/8bGmo8KcmRGZqVlC9pyBqVt9UpsoHnQyw+Z7YeroWmVLXcAsCB205nwv'#10 +
    'IkqJ1Xc9/v0GpnCeSGfao9PvptkaYa4uUKAgG8EMc0+XAgMBAAGjgYkwgYYwHQYD'#10 +
    'VR0OBBYEFOcKRG8bTau3gzzukPiPolHj6duGMB8GA1UdIwQYMBaAFOcKRG8bTau3'#10 +
    'gzzukPiPolHj6duGMBQGA1UdEQQNMAuCCWxvY2FsaG9zdDAMBgNVHRMBAf8EAjAA'#10 +
    'MAsGA1UdDwQEAwIFoDATBgNVHSUEDDAKBggrBgEFBQcDATANBgkqhkiG9w0BAQsF'#10 +
    'AAOCAQEADw+DTaDBzapIgViL02R4sXEWkjVSF17O+Oj9PJupS16Nc1CUaIxCPQJC'#10 +
    'qAyTdQ9SKxueyr93hBeLxTBOmE9YG6EaKSX0KYu45bvb4IC79Z6DRryrk4jbk+3h'#10 +
    '2uuoH8dO2l8PQ5Lqb09nSPBX+C2NqJq8OxJyHEppiVJxBSIxhlgi+8L1BU0NtqBI'#10 +
    '0OqDlFFP4vxJhXpPXPIg/YmcYTGZZPJriBMe4tg8FiKCJxpjs630t3BfAS5+uBE9'#10 +
    'AFgSWj0NyE/XWiQQJq+s37w9lx+u/+CLltYwR/nLcEixcwpSqEUGH3Hzqc0ZEwM5'#10 +
    'ANhrWTY2cjksKbkOn8qfrsLixzGjsw=='#10 +
    '-----END CERTIFICATE-----'#10;
  TEST_PRIVATE_KEY =
    '-----BEGIN PRIVATE KEY-----'#10 +
    'MIIEvQIBADANBgkqhkiG9w0BAQEFAASCBKcwggSjAgEAAoIBAQCuinMenuiQID5k'#10 +
    'ibcniRxTBa+EtJLjCJIckBPihDOlhT81WiNU7aFApq67YbAyahuh/frqX6UVQIa/'#10 +
    'r86epWVGK5v2wghPHUZL3YNqKpnQB5XhoHMlqSLhCMfEALAwfwSCk5e26viN7pvi'#10 +
    'R5TK4gmpqNEctoeaWnNKEdgdbGMLJJj7TOW0ouA+/HswaQSAqTkBCKOB3CBIaVif'#10 +
    'S2iXFGsvS1xS/msUWT9QeyJhqBHZAoqKdlr/8bGmo8KcmRGZqVlC9pyBqVt9Upso'#10 +
    'HnQyw+Z7YeroWmVLXcAsCB205nwvIkqJ1Xc9/v0GpnCeSGfao9PvptkaYa4uUKAg'#10 +
    'G8EMc0+XAgMBAAECggEAOrdquM9ejzW5p5rIma0/cRKFlFAm5ed5N9CkT9yHf1RP'#10 +
    'CkSzhBuY1qX8PB9F5f/aIenOIlBgucCGVC/xg19CrZN4GU/2+Z5wio8PaYTBT8Ft'#10 +
    'g4S1l+LJUAjjIyXUH8xrGP5L2IY9bYnquPm5rXLTK1cWWeFxxtRM2oscN/HBc/qi'#10 +
    'Ckjw4G6xFINF2FYqFDmd4CQYeAtp/Q6uYbaQrJ+GbCeH+Kr84+51NFC4xUeLrtu8'#10 +
    'FW63wBHOJt52SeDFgwQhUN/mkfdin3TKTqPiQqylQRPOrRSauN9FZrbK34+JUkz+'#10 +
    'lKB7ZoD0oyNO8zbOudkCBK+A0wvbVFy58NCH59jwCQKBgQDnZZnSW3d+5Ky2/Eyw'#10 +
    'ZfJcD8voXyk7xPHiV0DEcDVnpAZtivpc4P+8wS2ZZnQv+tqoBWtU+K2FOBcOY8yg'#10 +
    'bN8UHz4fp5ex0+o3JqpQoRfJiMD0T8V7GUX4oBXUNozJ65LjjEq5yiI55akk5fFz'#10 +
    'XVdQv3nzpmmq0/2crRiQovMUYwKBgQDBGUgqhUlp1qTf/prAFloV5luHhUJRdZVD'#10 +
    'iMnJQpvdGhSRs2TpoAefrC6CDJTcyfJkHUXbcI2vCtt2nl070oOw8PDYVEf5ihwd'#10 +
    '+KxRGmNMPq8KEeVfpBtaSDbG3v0VfI7A4T5tt1g28/vR8ZBxzi0spptxqvQGpeFJ'#10 +
    'T0oycJL8PQKBgQDdwRqW450y+Eck3clIy4pl+6V4PaowY19DgEbLepVTi3e1hxjD'#10 +
    '5cRvydm/RtZWHNtrZjYkKmVwY/6EhdPWcj+e8woAIAZaHzI4RE+4EYnQU8RG3iPt'#10 +
    'Ap1x1UjWJKjr4VzVwN7kCfie758Xg13PJ0bEVZuziml9ksdbXO9LvT2i7QKBgHBg'#10 +
    'QjtcrkjF/dXN2kmHuI2eLg5EYz/86g0Pgj96YDLghq/0cvnzg/xMvBQ7Njb33/Sb'#10 +
    'hJgcfJgt/WKe7ytta+6Bieibw/dZhNt8aOwaK0eoAz4dBBwQ6Uo1VIuQIkFq57kg'#10 +
    'XLCFTvVMMHUR3Doe/vNJUpVoI/PqfZ2oY0nPcfsRAoGAOXkllTJbcmy27tINnzZY'#10 +
    'S0lszZf8BBMA0CDrYzleSFKoMqtpTwoNq4EudP5apb4sD0849xy7V+ZmtpMDayr/'#10 +
    'GwZo15b9OMd6kjX8hxX/qur4hLbRU58s3y1J1/E79o9zl7xPXA4fW3TnDjt7CcKy'#10 +
    'kX40r/v9DFO7lVURC0cx+bM='#10 +
    '-----END PRIVATE KEY-----'#10;

function Setenv(AName, AValue: PAnsiChar; AOverwrite: cint): cint; cdecl;
  external 'c' name 'setenv';

procedure WriteTestFile(const AFileName: string; const AText: RawByteString);
var
  Stream: TFileStream;
begin
  Stream := TFileStream.Create(AFileName, fmCreate);
  try
    if AText <> '' then
      Stream.WriteBuffer(AText[1], Length(AText));
  finally
    Stream.Free;
  end;
end;

{ Writes the test certificate and key to temporary files and has the client
  trust the certificate through SSL_CERT_FILE. The caller deletes both. }
procedure TrustTestCertificate(out ACertificateFile, AKeyFile: string);
begin
  ACertificateFile := UniqueTempFileName('goccia-tls-cert-');
  AKeyFile := UniqueTempFileName('goccia-tls-key-');
  WriteTestFile(ACertificateFile, TEST_CERTIFICATE);
  WriteTestFile(AKeyFile, TEST_PRIVATE_KEY);
  Setenv('SSL_CERT_FILE', PAnsiChar(AnsiString(ACertificateFile)), 1);
end;

{ A TLS 1.2 server context with the test certificate and key, for a server
  thread, or nil with AFailure set. The client loads OpenSSL before it sends
  its hello, so the hello waits in the socket until the library this server
  shares is ready. }
function CreateTestServerContext(const ACertificateFile, AKeyFile: string;
  var AFailure: string): PSSL_CTX;
const
  LOAD_WAIT_NANOSECONDS = Int64(10) * 1000 * 1000 * 1000;
var
  Deadline: Int64;
begin
  Result := nil;
  Deadline := GetNanoseconds + LOAD_WAIT_NANOSECONDS;
  while not IsSSLloaded and (GetNanoseconds < Deadline) do
    Sleep(5);
  if not IsSSLloaded then
  begin
    AFailure := 'the client never loaded OpenSSL';
    Exit;
  end;
  { SslCtxUsePrivateKeyFile binds SSL_CTX_use_RSAPrivateKey_file, hence the
    RSA key. }
  Result := SslCtxNew(SslMethodTLSV1_2);
  if not Assigned(Result) or
     (SslCtxUseCertificateFile(Result, ACertificateFile,
       SSL_FILETYPE_PEM) <> 1) or
     (SslCtxUsePrivateKeyFile(Result, AKeyFile, SSL_FILETYPE_PEM) <> 1) then
  begin
    if Assigned(Result) then
      SslCtxFree(Result);
    Result := nil;
    AFailure := 'the server could not load its certificate and key';
  end;
end;

type
  { Accepts one connection, completes a TLS handshake on it and then sends
    nothing until Release: a peer that goes silent after the handshake. }
  TSilentTLSServer = class(TThread)
  private
    FListener: cint;
    FCertificateFile: string;
    FKeyFile: string;
    FRelease: PRTLEvent;
  protected
    procedure Execute; override;
  public
    Port: Word;
    HandshakeCompleted: Boolean;
    { Reads the client's first record, then resets the connection (RST, no
      close_notify) instead of going silent. }
    ResetAfterRequest: Boolean;
    Failure: string;
    constructor Create(const ACertificateFile, AKeyFile: string);
    destructor Destroy; override;
    procedure Release;
  end;


constructor TSilentTLSServer.Create(const ACertificateFile, AKeyFile: string);
begin
  FListener := -1;
  FCertificateFile := ACertificateFile;
  FKeyFile := AKeyFile;
  FRelease := RTLEventCreate;
  FListener := CreateLoopbackListener(Port);
  inherited Create(False);
end;

destructor TSilentTLSServer.Destroy;
begin
  CloseListener(FListener);
  if FRelease <> nil then
    RTLEventDestroy(FRelease);
  inherited Destroy;
end;

procedure TSilentTLSServer.Release;
begin
  RTLEventSetEvent(FRelease);
end;

procedure TSilentTLSServer.Execute;
var
  Connection: cint;
  Context: PSSL_CTX;
  Request: array[0..4095] of Byte;
  Session: PSSL;
begin
  Connection := AcceptWithin(FListener);
  if Connection < 0 then
    Exit;
  Context := nil;
  Session := nil;
  try
    Context := CreateTestServerContext(FCertificateFile, FKeyFile, Failure);
    if not Assigned(Context) then
      Exit;
    Session := SslNew(Context);
    SslSetFd(Session, Connection);
    HandshakeCompleted := SslAccept(Session) = 1;
    if not HandshakeCompleted then
      Failure := 'the TLS handshake failed'
    else if ResetAfterRequest then
    begin
      if SslRead(Session, @Request[0], SizeOf(Request)) <= 0 then
        Failure := 'the client sent no request';
      ResetOnClose(Connection);
      Exit;
    end;
    RTLEventWaitFor(FRelease, 60000);
  finally
    if Assigned(Session) then
      SslFree(Session);
    if Assigned(Context) then
      SslCtxFree(Context);
    CloseSocket(Connection);
  end;
end;

{$IFEND}

procedure THTTPClientTests.SetupTests;
begin
  Test('Canonical authority parsing', TestCanonicalAuthorityParsing);
  Test('A non-ASCII host keeps its whole authority', TestNonASCIIHostKeepsItsWholeAuthority);
  Test('Audit authority omits userinfo', TestAuditAuthorityOmitsUserInfo);
  Test('Connection deadline bounds blocking work',
    TestConnectionDeadlineBoundsBlockingWork);
  {$IFDEF UNIX}
  Test('A read cut short by the deadline is reported as a timeout',
    TestReadCutShortByDeadlineIsATimeout);
  Test('Reads a well-formed chunked body', TestReadsAWellFormedChunkedBody);
  Test('A chunk cut short by the connection closing is an error',
    TestChunkCutShortIsAnError);
  Test('A chunked body without its last chunk is an error',
    TestMissingLastChunkIsAnError);
  Test('A malformed chunked body is an error',
    TestMalformedChunkedBodyIsAnError);
  Test('A body shorter than its Content-Length is an error',
    TestContentLengthCutShortIsAnError);
  Test('A TLS handshake trickled byte by byte ends at the deadline',
    TestTricklingTLSHandshakeTimesOut);
  Test('A cancellation ends a read from a silent peer at once',
    TestCancelEndsASilentRead);
  Test('A cancellation ends a stalled POST upload at once',
    TestCancelEndsAStalledPostUpload);
  Test('A cancellation ends a TLS handshake with a silent peer at once',
    TestCancelEndsASilentTLSHandshake);
  {$ENDIF}
  {$IFDEF LINUX}
  Test('A cancellation ends a connection attempt at once',
    TestCancelEndsAConnectionAttempt);
  Test('A cancellation ends a connection attempt on its own thread at once',
    TestCancelEndsAConnectionAttemptOnItsOwnThread);
  {$ENDIF}
  {$IF DEFINED(UNIX) AND NOT DEFINED(DARWIN)}
  Test('A TLS peer that goes silent after the handshake times out',
    TestSilentTLSPeerTimesOut);
  Test('A cancellation ends a TLS read from a silent peer at once',
    TestCancelEndsASilentTLSRead);
  Test('A TLS peer that resets the connection fails the request, not the process',
    TestTLSPeerThatResetsDoesNotRaiseSigPipe);
  Test('A reset leaves no SIGPIPE pending for a thread that blocks it',
    TestResetWithSigPipeBlockedLeavesNoneToDeliver);
  Test('A reused TLS connection the server resets is replaced once',
    TestResetReusedTLSConnectionIsReplaced);
  Test('A send that fails on a reset reused TLS connection is retried once',
    TestSendOnResetTLSConnectionIsRetried);
  Test('A changed SSL_CERT_FILE is the trust store of the next connection',
    TestChangedTrustStoreIsUsed);
  Test('A failed TLS handshake does not end an idle connection''s request',
    TestIdleTLSConnectionAfterAFailedHandshake);
  Test('A request over TLS accepts br too', TestBrotliIsAcceptedOverTLS);
  Test('Requests share an idle TLS connection',
    TestRequestsShareATLSConnection);
  Test('Requests share an HTTP/2 connection',
    TestRequestsShareAnHTTP2Connection);
  Test('Requests made at once share the first one''s HTTP/2 connection',
    TestRequestsAtOnceShareAnHTTP2Connection);
  Test('Requests made at once to a server without HTTP/2 use a connection each',
    TestRequestsAtOnceWithoutHTTP2);
  Test('A request an HTTP/2 server refused is sent again',
    TestHTTP2RequestTheServerRefused);
  Test('Only GET, HEAD and OPTIONS are sent again when an HTTP/2 connection is lost',
    TestLostHTTP2Connection);
  Test('An HTTP/2 connection the server ends takes no more requests',
    TestHTTP2ServerThatGoesAway);
  Test('A request that ends early leaves its HTTP/2 connection to others',
    TestHTTP2RequestThatEndsEarly);
  Test('A request that reads for another one may end first',
    TestHTTP2ReaderEndsEarly);
  Test('A request on a shared HTTP/2 connection has its address checked',
    TestSharedHTTP2ConnectionIsChecked);
  Test('An HTTP/2 connection takes as many requests as the server allows',
    TestHTTP2StreamLimit);
  Test('An HTTP/2 request refused after its answer began is not sent again',
    TestHTTP2RequestRefusedAfterItsAnswerBegan);
  Test('An HTTP/2 request can be lost once and refused as well',
    TestHTTP2RequestLostAndRefused);
  Test('Only requests that share connections offer HTTP/2',
    TestHTTP2IsForSharedConnections);
  Test('A pool keeps a limited number of idle HTTP/2 connections',
    TestIdleHTTP2ConnectionsAreLimited);
  Test('A pool remembers how many HTTP/2 requests a server allows',
    TestHTTP2StreamLimitIsRemembered);
  Test('Requests wait only while the first one opens its connection',
    TestWaitingForAnotherConnection);
  {$IFEND}
  Test('Rejects ambiguous authority', TestRejectsAmbiguousAuthority);
  Test('Accepts valid IPv6 literals', TestAcceptsValidIPv6Literals);
  Test('Rejects non-IPv6 bracketed authority',
    TestRejectsNonIPv6BracketedAuthority);
  Test('Accepts valid URI schemes', TestAcceptsValidSchemes);
  Test('Rejects malformed URI scheme', TestRejectsMalformedScheme);
  Test('Rejects request-target controls', TestRejectsRequestTargetControls);
  Test('Normalizes a request URL by the URL Standard',
    TestNormalizesRequestURL);
  Test('Refuses the hosts it cannot resolve before resolving them',
    TestHostRefusals);
  Test('Resolves a redirect Location against the response URL',
    TestResolvesRedirectLocation);
  {$IFDEF UNIX}
  Test('Header values are sent one byte per code unit',
    TestHeaderValuesAreSentOneBytePerCodeUnit);
  Test('A header value above U+00FF is refused before any of the request is sent',
    TestHeaderValueAboveU00FFIsRefused);
  Test('A header name above U+00FF is refused before any of the request is sent',
    TestHeaderNameAboveU00FFIsRefused);
  Test('Same-origin redirects retain request credentials',
    TestSameOriginRedirectKeepsCredentials);
  Test('Cross-origin redirects drop request credentials',
    TestCrossOriginRedirectDropsCredentials);
  Test('A later redirect back does not restore credentials',
    TestReturnToOriginDoesNotRestoreCredentials);
  Test('Redirect mode "manual" answers with the redirect response',
    TestManualRedirectModeAnswersWithTheRedirect);
  Test('Redirect mode "error" refuses any redirect status',
    TestErrorRedirectModeRefusesAnyRedirect);
  Test('A redirect to a non-ASCII host checks its ToASCII form',
    TestRedirectToNonASCIIHostChecksItsASCIIForm);
  Test('Twenty redirects are followed', TestTwentyRedirectsAreFollowed);
  Test('A twenty-first redirect is a network error',
    TestTwentyFirstRedirectIsANetworkError);
  Test('Only 301, 302, 303, 307 and 308 are followed',
    TestOnlyRedirectStatusesAreFollowed);
  Test('301, 302, 303, 307 and 308 are followed',
    TestRedirectStatusesAreFollowed);
  Test('A 303 keeps a HEAD request HEAD', TestSeeOtherKeepsHead);
  Test('A gzip, deflate or br body is decoded, its headers unchanged',
    TestResponseBodyIsDecoded);
  Test('A body that does not decode is an error',
    TestUndecodableBodyIsAnError);
  Test('A decoded body keeps the response limit',
    TestDecodedBodyKeepsTheResponseLimit);
  Test('A deadline ends the decoding of a body', TestDeadlineEndsTheDecoding);
  Test('A cancel ends the decoding of a body', TestCancelEndsTheDecoding);
  Test('Accept-Encoding is the client''s, the caller''s, or identity for a Range',
    TestAcceptEncoding);
  Test('HTTPPost sends body bytes and owns Content-Length',
    TestPostSendsBodyAndContentLength);
  Test('POST redirects 301, 302 and 303 become GET without body or content headers',
    TestPostRedirectDropsBodyOn301_302_303);
  Test('POST redirects 307 and 308 preserve POST, body and content headers',
    TestPostRedirectPreservesBodyOn307_308);
  Test('PUT, PATCH, DELETE and OPTIONS send their body, and only PUT and PATCH state a length without one',
    TestPutPatchDeleteOptionsFraming);
  Test('PUT, PATCH, DELETE and OPTIONS keep method and body across a redirect but a 303',
    TestPutPatchDeleteOptionsRedirects);
  Test('HTTPRequest refuses a method it does not send',
    TestRequestRefusesOtherMethods);
  Test('An empty Location resolves to the response URL and is followed',
    TestEmptyLocationIsFollowed);
  Test('Redirects within the origin share one connection',
    TestSameOriginRedirectsShareAConnection);
  Test('A method other than GET, HEAD and OPTIONS never rides a used connection',
    TestOtherMethodsNeverReuseAConnection);
  Test('A reused connection the server closed is replaced once',
    TestSilentlyClosedConnectionIsReplaced);
  Test('A response with ambiguous framing ends its connection',
    TestAmbiguousFramingIsNotReused);
  Test('Bytes left after a response are not read as the next one',
    TestLeftoverBytesAreNotAResponse);
  Test('A redirect to another origin opens its own connection',
    TestCrossOriginRedirectOpensAConnection);
  Test('Bytes arriving late after a response are not read as the next one',
    TestLateLeftoverBytesAreNotAResponse);
  Test('A response that arrived on a reused connection is not requested again',
    TestArrivedResponseIsNotRequestedTwice);
  Test('Interim responses are read past to the final one',
    TestInterimResponsesAreReadPast);
  Test('Interim responses and the final one share the header limit',
    TestInterimResponsesShareTheHeaderLimit);
  Test('A final response that never follows is a timeout',
    TestInterimResponsesKeepTheDeadline);
  Test('A cancel ends the wait for the final response',
    TestCancelAfterAnInterimResponse);
  Test('Interim responses on reused connections',
    TestInterimResponsesOnReusedConnections);
  Test('Responses without header lines have none',
    TestResponsesWithoutHeaderLines);
  Test('Connection: close is sent when no redirect can reuse the connection',
    TestConnectionCloseWhenNoReuseCanFollow);
  Test('A send that fails on a reset reused connection is retried once',
    TestSendOnResetConnectionIsRetried);
  Test('A reused connection''s hop checks the address it was opened to',
    TestReusedHopChecksThePinnedAddress);
  Test('MethodHostCheck refuses a disallowed name before connecting',
    TestMethodHostCheckRefusesDisallowedName);
  Test('MethodHostCheck refuses a disallowed resolved address before connecting',
    TestMethodHostCheckRefusesDisallowedAddress);
  Test('MethodHostCheck receives GET after a 303 redirect on a reused connection',
    TestMethodHostCheckRechecksGetAfter303OnReusedConnection);
  Test('MethodHostCheck receives POST after a 307 redirect and refuses when disallowed',
    TestMethodHostCheckRefusesPostAfter307Redirect);
  Test('HostCheck remains active when MethodHostCheck is unset',
    TestHostCheckFallbackWhenMethodHostCheckUnset);
  Test('Requests share an idle connection',
    TestRequestsShareAConnection);
  Test('Requests that can follow no redirect share a connection too',
    TestRequestsThatFollowNothingShareAConnection);
  Test('A redirect leaves its connections to later requests',
    TestConnectionsOfARedirectAreShared);
  Test('A POST request never takes an idle connection',
    TestPostNeverTakesAnIdleConnection);
  Test('An idle connection the server closed is not used',
    TestClosedIdleConnectionIsNotUsed);
  Test('A request lost on an idle connection is sent once more',
    TestLostRequestOnAnIdleConnectionIsSentAgain);
  Test('An idle connection with bytes no request asked for is not used',
    TestIdleConnectionWithStrayBytesIsNotUsed);
  Test('An idle connection serves its own origin only',
    TestIdleConnectionServesItsOriginOnly);
  Test('A request on an idle connection has its name and address checked',
    TestIdleConnectionIsCheckedAgain);
  Test('A request on an idle connection has its own timeout',
    TestIdleConnectionDropsItsOldTimeout);
  Test('Idle connections are limited in number and time',
    TestIdleConnectionsAreLimited);
  Test('Closed connections keep nothing',
    TestClosedConnectionsKeepNothing);
  {$IFDEF LINUX}
  Test('A refused IPv4 candidate is skipped and the reused hop checks IPv6',
    TestReusedHopChecksTheApprovedIPv6Winner);
  {$ENDIF}
  Test('Reports each hop it makes', TestReportsEachHop);
  Test('Reports a hop made again on a new connection once',
    TestReportsAReplacedConnectionOnce);
  Test('Reports a hop refused as it is made again without its first attempt',
    TestReportsAHopRefusedAsItIsMadeAgain);
  Test('Reports a cancel between two hops', TestReportsACancelBetweenHops);
  Test('Reports no hop for a URL that does not parse',
    TestReportsNoHopForAURLThatDoesNotParse);
  Test('Reports a failed hop', TestReportsAFailedHop);
  Test('Reports a refused hop', TestReportsARefusedHop);
  Test('Reports why a request ended at a hop',
    TestReportsWhyARequestEndedAtAHop);
  Test('Reports the headers each origin was sent',
    TestReportsTheHeadersOfEachOrigin);
  {$ENDIF}
  Test('Compares origins by scheme, host and port', TestComparesOrigins);
  Test('Classifies private address ranges',
    TestClassifiesPrivateAddressRanges);
  Test('Classifies public addresses as routable',
    TestClassifiesPublicAddressesAsRoutable);
  Test('Rejects obfuscated loopback forms',
    TestRejectsObfuscatedLoopbackForms);
  Test('Resolves localhost names to loopback without a lookup',
    TestResolvesLocalhostNamesToLoopback);
  Test('Refuses .invalid names without a lookup',
    TestRefusesInvalidNamesWithoutALookup);
  Test('Resolves a host name to an IP address',
    TestResolvesAHostNameToAnAddress);
  Test('Resolves literal address without lookup',
    TestResolvesLiteralAddressWithoutLookup);
  {$IFDEF UNIX}
  if FindLoopbackHostsFileName(GHostsFileName, GHostsFileAddresses) then
    Test('Resolves a name only the hosts file lists',
      TestResolvesAHostsFileName)
  else
    Skip('Resolves a name only the hosts file lists',
      TestResolvesAHostsFileName,
      'no loopback name other than localhost in /etc/hosts');
  {$ENDIF}
  Test('Default policy preserves historical behavior',
    TestDefaultPolicyPreservesHistoricalBehavior);
end;

procedure THTTPClientTests.TestCanonicalAuthorityParsing;
begin
  Expect<string>(HTTPURLHost(
    'http://API.Example.COM:8080/path?q=1')).ToBe('api.example.com');
  Expect<string>(HTTPURLHost(
    'https://[2001:db8::1]/resource')).ToBe('2001:db8::1');
end;

{ under the applications' string manager (Goccia.ProcessEncoding, which this program uses) a character outside the code
  page converts to '?' in an `in` test, so a non-ASCII host once ended at its first non-ASCII character }
procedure THTTPClientTests.TestNonASCIIHostKeepsItsWholeAuthority;
var
  Parsed: THTTPParsedURL;
begin
  Parsed := ParseHTTPURL('http://ex' + #$00E4 + 'mple.test/a?b#c');
  Expect<string>(Parsed.Host).ToBe('ex' + #$00E4 + 'mple.test');
  Expect<string>(Parsed.Path).ToBe('/a?b');
  Expect<string>(ParseHTTPURL('http://ex' + #$0100 + 'mple.test/').Host).ToBe('ex' + #$0100 + 'mple.test');
  Expect<string>(ParseHTTPURL('http://' + #$65E5 + #$672C + '.test:8080/').Host).ToBe(#$65E5 + #$672C + '.test');
  Expect<Integer>(ParseHTTPURL('http://' + #$65E5 + #$672C + '.test:8080/').Port).ToBe(8080);
  // the userinfo ends at the authority's last '@', counted in the string's own code units
  Expect<string>(HTTPURLAuditHost('http://us' + #$00E4 + 'er:p' + #$00E4 + 'ss@Blocked.Test/x')).ToBe('blocked.test');
end;

procedure THTTPClientTests.TestAuditAuthorityOmitsUserInfo;
begin
  Expect<string>(HTTPURLAuditHost(
    'http://user:password@Blocked.Test/private?token=secret')).ToBe(
    'blocked.test');
end;

procedure THTTPClientTests.TestConnectionDeadlineBoundsBlockingWork;
const
  DEADLINE_MILLISECONDS = 25;
  MAX_TEST_DURATION_MILLISECONDS = 2000;
  WORKER_DRAIN_TIMEOUT_MILLISECONDS = 120000;
var
  ElapsedMilliseconds: Int64;
  Headers: THTTPHeaders;
  Raised: Boolean;
  StartNanoseconds: Int64;
  WorkersDrained: Boolean;
begin
  SetLength(Headers, 0);
  Raised := False;
  StartNanoseconds := GetNanoseconds;
  try
    HTTPGet('http://203.0.113.1/', Headers, nil,
      DEADLINE_MILLISECONDS);
  except
    on E: EHTTPError do
      Raised := True;
  end;
  ElapsedMilliseconds := (GetNanoseconds - StartNanoseconds) div 1000000;
  WorkersDrained := WaitForHTTPConnectionWorkers(
    WORKER_DRAIN_TIMEOUT_MILLISECONDS);
  Expect<Boolean>(Raised).ToBe(True);
  Expect<Boolean>(
    ElapsedMilliseconds < MAX_TEST_DURATION_MILLISECONDS).ToBe(True);
  Expect<Boolean>(WorkersDrained).ToBe(True);
end;

{$IFDEF UNIX}
{ A listener that is never accepted: the kernel completes the connection and
  takes the request, and nothing ever answers. The read is then ended by the
  request's deadline, which used to be reported as a malformed response
  ("no header terminator"). Sockets are created here directly, so the test is
  compiled where that API is the same as the client's. }
procedure THTTPClientTests.TestReadCutShortByDeadlineIsATimeout;
const
  DEADLINE_MILLISECONDS = 150;
var
  Address: TInetSockAddr;
  AddressLength: TSockLen;
  ErrorMessage: string;
  Headers: THTTPHeaders;
  Listener: cint;
begin
  SetLength(Headers, 0);
  ErrorMessage := '';
  Listener := fpSocket(AF_INET, SOCK_STREAM, 0);
  Expect<Boolean>(Listener >= 0).ToBe(True);
  try
    FillChar(Address, SizeOf(Address), 0);
    Address.sin_family := AF_INET;
    Address.sin_port := 0;
    Address.sin_addr := StrToNetAddr('127.0.0.1');
    Expect<Integer>(fpBind(Listener, @Address, SizeOf(Address))).ToBe(0);
    Expect<Integer>(fpListen(Listener, 1)).ToBe(0);
    AddressLength := SizeOf(Address);
    Expect<Integer>(fpGetSockName(Listener, @Address,
      @AddressLength)).ToBe(0);
    try
      HTTPGet(Format('http://127.0.0.1:%d/', [ntohs(Address.sin_port)]),
        Headers, nil, DEADLINE_MILLISECONDS);
    except
      on E: EHTTPError do
        ErrorMessage := E.Message;
    end;
  finally
    CloseSocket(Listener);
  end;
  Expect<string>(ErrorMessage).ToBe('HTTP request timed out');
end;
{$ENDIF}

{$IFDEF UNIX}
procedure THTTPClientTests.TestReadsAWellFormedChunkedBody;
begin
  Expect<string>(FetchCanned(CHUNKED_HEAD +
    '5;name=value'#13#10'hello'#13#10 +
    '6'#13#10' world'#13#10 +
    '0'#13#10#13#10)).ToBe('hello world');
  Expect<string>(FetchCanned(CHUNKED_HEAD + '5'#13#10'hello'#13#10 +
    '0'#13#10'X-Trailer: 1'#13#10#13#10)).ToBe('hello');
end;

{ The chunk declares 4,000 bytes and one arrives before the connection
  closes. The client used to copy the declared size out of a buffer holding
  only what arrived, returning its own heap memory as the body. }
procedure THTTPClientTests.TestChunkCutShortIsAnError;
begin
  Expect<string>(FetchCanned(CHUNKED_HEAD + 'fa0'#13#10'A')).ToBe(
    TRUNCATED_BODY);
  Expect<string>(FetchCanned(CHUNKED_HEAD + '4000'#13#10'A')).ToBe(
    TRUNCATED_BODY);
  Expect<string>(FetchCanned(CHUNKED_HEAD + '5'#13#10'hello')).ToBe(
    TRUNCATED_BODY);
end;

procedure THTTPClientTests.TestMissingLastChunkIsAnError;
begin
  Expect<string>(FetchCanned(CHUNKED_HEAD + '5'#13#10'hello'#13#10)).ToBe(
    TRUNCATED_BODY);
  Expect<string>(FetchCanned(CHUNKED_HEAD + '5'#13#10'hello'#13#10'6')).ToBe(
    TRUNCATED_BODY);
  { The last chunk without the empty line that ends the trailer section. }
  Expect<string>(FetchCanned(CHUNKED_HEAD +
    '5'#13#10'hello'#13#10'0'#13#10)).ToBe(TRUNCATED_BODY);
  Expect<string>(FetchCanned(CHUNKED_HEAD +
    '5'#13#10'hello'#13#10'0'#13#10'X-Trailer: 1'#13#10)).ToBe(TRUNCATED_BODY);
end;

procedure THTTPClientTests.TestMalformedChunkedBodyIsAnError;
begin
  Expect<string>(FetchCanned(CHUNKED_HEAD + 'zz'#13#10'hello'#13#10 +
    '0'#13#10#13#10)).ToBe(MALFORMED_CHUNKED_BODY);
  Expect<string>(FetchCanned(CHUNKED_HEAD + #13#10'0'#13#10#13#10)).ToBe(
    MALFORMED_CHUNKED_BODY);
  Expect<string>(FetchCanned(CHUNKED_HEAD + '-1'#13#10'0'#13#10#13#10)).ToBe(
    MALFORMED_CHUNKED_BODY);
  Expect<string>(FetchCanned(CHUNKED_HEAD + '3'#13#10'hello'#13#10 +
    '0'#13#10#13#10)).ToBe(MALFORMED_CHUNKED_BODY);
  Expect<string>(FetchCanned(CHUNKED_HEAD + '5'#13#10'hello'#13#10 +
    '0'#13#10'not a field'#13#10#13#10)).ToBe(MALFORMED_CHUNKED_BODY);
  Expect<string>(FetchCanned(CHUNKED_HEAD + 'ffffffffffff'#13#10'A')).ToBe(
    'error: HTTP response body exceeds 8388608 byte limit');
end;

{ The client used to return a body of the declared length padded with
  zeros. }
procedure THTTPClientTests.TestContentLengthCutShortIsAnError;
begin
  Expect<string>(FetchCanned('HTTP/1.1 200 OK'#13#10 +
    'Content-Length: 10'#13#10'Connection: close'#13#10#13#10'abc')).ToBe(
    TRUNCATED_BODY);
  Expect<string>(FetchCanned('HTTP/1.1 200 OK'#13#10 +
    'Content-Length: 3'#13#10'Connection: close'#13#10#13#10'abc')).ToBe(
    'abc');
  Expect<string>(FetchCanned('HTTP/1.1 200 OK'#13#10 +
    'Content-Length: 2147483648'#13#10'Connection: close'#13#10#13#10 +
    'abc')).ToBe('error: HTTP response body exceeds 8388608 byte limit');
  Expect<string>(FetchCanned('HTTP/1.1 200 OK'#13#10 +
    'Content-Length: 3x'#13#10'Connection: close'#13#10#13#10'abc')).ToBe(
    'error: Invalid HTTP response: malformed Content-Length');
  Expect<string>(FetchCanned('HTTP/1.1 200 OK'#13#10 +
    'Content-Length: 3'#13#10'Content-Length: 10'#13#10 +
    'Connection: close'#13#10#13#10'abc')).ToBe(
    'error: Invalid HTTP response: malformed Content-Length');
  Expect<string>(FetchCanned('HTTP/1.1 200 OK'#13#10 +
    'Content-Length: 3'#13#10'Content-Length: 3'#13#10 +
    'Connection: close'#13#10#13#10'abc')).ToBe('abc');
  Expect<string>(FetchCanned('HTTP/1.1 200 OK'#13#10 +
    'Connection: close'#13#10#13#10'until close')).ToBe('until close');
end;

{ Each receive gets a byte well within the receive timeout, so a timeout per
  receive never fires; the request's deadline must still end the handshake. }
procedure THTTPClientTests.TestTricklingTLSHandshakeTimesOut;
const
  DEADLINE_MILLISECONDS = 1000;
  WAIT_MILLISECONDS = 10000;
var
  Client: TClientRequest;
  Finished: Boolean;
  Server: TTricklingTLSServer;
begin
  Server := TTricklingTLSServer.Create;
  try
    Client := TClientRequest.Create(
      Format('https://localhost:%d/', [Server.Port]), DEADLINE_MILLISECONDS);
    try
      Finished := Client.WaitDone(WAIT_MILLISECONDS);
      Server.Release;
      Client.WaitFor;
      Server.WaitFor;
      Expect<Boolean>(Finished).ToBe(True);
      Expect<string>(Client.ErrorMessage).ToBe('HTTP request timed out');
    finally
      Client.Free;
    end;
  finally
    Server.Free;
  end;
end;
{$ENDIF}

{$IFDEF UNIX}
const
  { How long a request waits on its silent peer before it is cancelled: long
    enough that it is blocked, which the test checks. }
  CANCEL_AFTER_MILLISECONDS = 300;
  { A cancelled request ends within one poll of
    NETWORK_CANCELLATION_POLL_MILLISECONDS; a loaded runner gets room. }
  CANCELLED_WITHIN_MILLISECONDS = 2000;
  { No deadline: only the cancellation can end the request. }
  NO_REQUEST_TIMEOUT = 0;
  { A deadline far past the test: it ends nothing here, but sends the
    connection attempt through a thread of its own (ConnectSocket). }
  DISTANT_REQUEST_TIMEOUT_MILLISECONDS = 60000;

type
  { Owns a fixture socket, which Close closes (once) to end a request that a
    cancellation failed to end, so a regression fails the test instead of
    hanging it. }
  TFixtureSocket = class
  public
    Socket: cint;
    constructor Create(const ASocket: cint);
    destructor Destroy; override;
    procedure Close;
  end;

constructor TFixtureSocket.Create(const ASocket: cint);
begin
  inherited Create;
  Socket := ASocket;
end;

destructor TFixtureSocket.Destroy;
begin
  Close;
  inherited Destroy;
end;

procedure TFixtureSocket.Close;
begin
  if Socket >= 0 then
    CloseSocket(Socket);
  Socket := -1;
end;

{ A request to AURL, which blocks on a silent peer, is cancelled from another
  thread: it ends within CANCELLED_WITHIN_MILLISECONDS with the cancellation's
  error, and leaves no connection attempt running (#2216). A request still
  running then is ended by AUnblock, which takes its peer away, or by itself
  where that is nil. }
procedure THTTPClientTests.ExpectCancelEndsTheRequest(const AURL: string;
  const ATimeoutMilliseconds: Integer; const AUnblock: TThreadMethod);
var
  Cancellation: TNetworkCancellation;
  Client: TClientRequest;
  BlockedBeforeCancel, Finished: Boolean;
  CancelledAtNanoseconds, ElapsedMilliseconds: Int64;
begin
  Cancellation := TNetworkCancellation.Create;
  try
    Client := TClientRequest.Create(AURL, ATimeoutMilliseconds, False,
      Cancellation);
    try
      BlockedBeforeCancel := not Client.WaitDone(CANCEL_AFTER_MILLISECONDS);
      CancelledAtNanoseconds := GetNanoseconds;
      Cancellation.Cancel;
      Finished := Client.WaitDone(CANCELLED_WITHIN_MILLISECONDS);
      ElapsedMilliseconds := (GetNanoseconds - CancelledAtNanoseconds) div
        1000000;
      if not Finished and Assigned(AUnblock) then
        AUnblock;
      Client.WaitFor;
      Expect<Boolean>(BlockedBeforeCancel).ToBe(True);
      Expect<Boolean>(Finished).ToBe(True);
      Expect<Boolean>(
        ElapsedMilliseconds < CANCELLED_WITHIN_MILLISECONDS).ToBe(True);
      Expect<string>(Client.ErrorMessage).ToBe(HTTP_REQUEST_CANCELLED_MESSAGE);
    finally
      Client.Free;
    end;
  finally
    Cancellation.Release;
  end;
  { The attempt's thread gave its slot back before the request ended, so a
    request started next finds it free. }
  Expect<Boolean>(WaitForHTTPConnectionWorkers(0)).ToBe(True);
end;

{ A listener that is never accepted: the kernel completes the connection and
  takes the request, and nothing ever answers, so the read has no end but the
  cancellation. }
procedure THTTPClientTests.TestCancelEndsASilentRead;
var
  Listener: TFixtureSocket;
  Port: Word;
begin
  Listener := TFixtureSocket.Create(CreateLoopbackListener(Port));
  try
    ExpectCancelEndsTheRequest(Format('http://127.0.0.1:%d/', [Port]),
      NO_REQUEST_TIMEOUT, Listener.Close);
  finally
    Listener.Free;
  end;
end;

{ A peer accepts a connection and never reads: a large POST fills the send
  buffer and blocks inside SendAll. Cancellation without a deadline must end
  the upload promptly so the worker slot is freed. }
procedure THTTPClientTests.TestCancelEndsAStalledPostUpload;
const
  STALLED_BODY_BYTES = 4 * 1024 * 1024;
var
  Listener: TFixtureSocket;
  Port: Word;
  Body: TBytes;
  Cancellation: TNetworkCancellation;
  Client: TClientRequest;
  BlockedBeforeCancel, Finished: Boolean;
  CancelledAtNanoseconds, ElapsedMilliseconds: Int64;
begin
  SetLength(Body, STALLED_BODY_BYTES);
  FillChar(Body[0], STALLED_BODY_BYTES, Ord('x'));
  Listener := TFixtureSocket.Create(CreateLoopbackListener(Port));
  try
    Cancellation := TNetworkCancellation.Create;
    try
      Client := TClientRequest.Create(Format('http://127.0.0.1:%d/', [Port]),
        NO_REQUEST_TIMEOUT, False, Cancellation, True, Body);
      try
        BlockedBeforeCancel := not Client.WaitDone(CANCEL_AFTER_MILLISECONDS);
        CancelledAtNanoseconds := GetNanoseconds;
        Cancellation.Cancel;
        Finished := Client.WaitDone(CANCELLED_WITHIN_MILLISECONDS);
        ElapsedMilliseconds := (GetNanoseconds - CancelledAtNanoseconds) div
          1000000;
        if not Finished then
          Listener.Close;
        Client.WaitFor;
        Expect<Boolean>(BlockedBeforeCancel).ToBe(True);
        Expect<Boolean>(Finished).ToBe(True);
        Expect<Boolean>(
          ElapsedMilliseconds < CANCELLED_WITHIN_MILLISECONDS).ToBe(True);
        Expect<string>(Client.ErrorMessage).ToBe(HTTP_REQUEST_CANCELLED_MESSAGE);
      finally
        Client.Free;
      end;
    finally
      Cancellation.Release;
    end;
  finally
    Listener.Free;
  end;
  Expect<Boolean>(WaitForHTTPConnectionWorkers(0)).ToBe(True);
end;

{ The same silent listener over https: the client's hello goes out and the
  handshake waits for the server's, in the platform's TLS backend. }
procedure THTTPClientTests.TestCancelEndsASilentTLSHandshake;
var
  Listener: TFixtureSocket;
  Port: Word;
begin
  Listener := TFixtureSocket.Create(CreateLoopbackListener(Port));
  try
    ExpectCancelEndsTheRequest(Format('https://127.0.0.1:%d/', [Port]),
      NO_REQUEST_TIMEOUT, Listener.Close);
  finally
    Listener.Free;
  end;
end;
{$ENDIF}

{$IFDEF LINUX}
const
  { Connections that fill a listener's accept queue (backlog 0) before the
    client's: Linux then drops the client's SYN, so its connection attempt
    never completes. }
  ACCEPT_QUEUE_FILLERS = 4;

{ A request to a listener whose accept queue is full; closing the listener
  resets the attempt when the cancellation did not end it. }
procedure ExpectCancelEndsAConnectionAttempt(
  const ATests: THTTPClientTests; const ATimeoutMilliseconds: Integer);
var
  Fillers: array[0..ACCEPT_QUEUE_FILLERS - 1] of cint;
  Address: TInetSockAddr;
  Listener: TFixtureSocket;
  Port: Word;
  I: Integer;
begin
  Listener := TFixtureSocket.Create(CreateLoopbackListener(Port, False));
  for I := 0 to High(Fillers) do
    Fillers[I] := -1;
  try
    if fpListen(Listener.Socket, 0) <> 0 then
      raise Exception.Create('listen failed');
    FillChar(Address, SizeOf(Address), 0);
    Address.sin_family := AF_INET;
    Address.sin_port := htons(Port);
    Address.sin_addr := StrToNetAddr('127.0.0.1');
    for I := 0 to High(Fillers) do
    begin
      Fillers[I] := fpSocket(AF_INET, SOCK_STREAM, 0);
      fpFcntl(Fillers[I], F_SETFL, fpFcntl(Fillers[I], F_GETFL) or O_NONBLOCK);
      fpConnect(Fillers[I], @Address, SizeOf(Address));
    end;
    ATests.ExpectCancelEndsTheRequest(
      Format('http://127.0.0.1:%d/', [Port]), ATimeoutMilliseconds,
      Listener.Close);
  finally
    for I := 0 to High(Fillers) do
      if Fillers[I] >= 0 then
        CloseSocket(Fillers[I]);
    Listener.Free;
  end;
end;

procedure THTTPClientTests.TestCancelEndsAConnectionAttempt;
begin
  ExpectCancelEndsAConnectionAttempt(Self, NO_REQUEST_TIMEOUT);
end;

procedure THTTPClientTests.TestCancelEndsAConnectionAttemptOnItsOwnThread;
begin
  ExpectCancelEndsAConnectionAttempt(Self,
    DISTANT_REQUEST_TIMEOUT_MILLISECONDS);
end;
{$ENDIF}

{$IF DEFINED(UNIX) AND NOT DEFINED(DARWIN)}
{ The peer completes the handshake and then sends nothing. The socket's
  receive timeout ended each read, OpenSSL asked to be called again, and the
  client did, for ever: the request never returned. }
procedure THTTPClientTests.TestSilentTLSPeerTimesOut;
const
  DEADLINE_MILLISECONDS = 1000;
  WAIT_MILLISECONDS = 10000;
var
  CertificateFile, KeyFile: string;
  Client: TClientRequest;
  Finished: Boolean;
  Server: TSilentTLSServer;
begin
  TrustTestCertificate(CertificateFile, KeyFile);
  try
    Server := TSilentTLSServer.Create(CertificateFile, KeyFile);
    try
      Client := TClientRequest.Create(
        Format('https://localhost:%d/', [Server.Port]),
        DEADLINE_MILLISECONDS);
      try
        Finished := Client.WaitDone(WAIT_MILLISECONDS);
        Server.Release;
        Client.WaitFor;
        Server.WaitFor;
        Expect<string>(Server.Failure).ToBe('');
        Expect<Boolean>(Server.HandshakeCompleted).ToBe(True);
        Expect<Boolean>(Finished).ToBe(True);
        Expect<string>(Client.ErrorMessage).ToBe('HTTP request timed out');
      finally
        Client.Free;
      end;
    finally
      Server.Free;
    end;
  finally
    DeleteFile(CertificateFile);
    DeleteFile(KeyFile);
  end;
end;

{ The peer completes the handshake and then sends nothing: the read after it
  waits in OpenSSL's wait for the socket, which the cancellation ends. }
procedure THTTPClientTests.TestCancelEndsASilentTLSRead;
var
  CertificateFile, KeyFile: string;
  Server: TSilentTLSServer;
begin
  TrustTestCertificate(CertificateFile, KeyFile);
  try
    Server := TSilentTLSServer.Create(CertificateFile, KeyFile);
    try
      try
        ExpectCancelEndsTheRequest(
          Format('https://localhost:%d/', [Server.Port]), NO_REQUEST_TIMEOUT,
          Server.Release);
      finally
        { Joined before it is freed, whatever the request reported. }
        Server.Release;
        Server.WaitFor;
      end;
      Expect<string>(Server.Failure).ToBe('');
      Expect<Boolean>(Server.HandshakeCompleted).ToBe(True);
    finally
      Server.Free;
    end;
  finally
    DeleteFile(CertificateFile);
    DeleteFile(KeyFile);
  end;
end;

{ The peer reads the request and resets the connection. The client's read
  fails with ECONNRESET, which consumes the socket's pending error, so the
  close_notify that CloseOpenSSL's SSL_shutdown then writes hits a broken
  pipe: with SIGPIPE at its default that write ended the process (issue
  #1815). The request must fail with an error and raise no SIGPIPE; the
  handler counts one instead of ending the run, so a regression fails here. }
procedure THTTPClientTests.ExpectResetFailsTheRequestOnly(
  const ABlockSigPipe: Boolean);
const
  DEADLINE_MILLISECONDS = 10000;
  WAIT_MILLISECONDS = 15000;
var
  CertificateFile, KeyFile: string;
  Client: TClientRequest;
  Finished: Boolean;
  Server: TSilentTLSServer;
  SigPipesBefore: LongInt;
begin
  TrustTestCertificate(CertificateFile, KeyFile);
  try
    Server := TSilentTLSServer.Create(CertificateFile, KeyFile);
    Server.ResetAfterRequest := True;
    try
      SigPipesBefore := GSigPipeCount;
      Client := TClientRequest.Create(
        Format('https://localhost:%d/', [Server.Port]),
        DEADLINE_MILLISECONDS, ABlockSigPipe);
      try
        Finished := Client.WaitDone(WAIT_MILLISECONDS);
        Server.Release;
        Client.WaitFor;
        Server.WaitFor;
        Expect<string>(Server.Failure).ToBe('');
        Expect<Boolean>(Server.HandshakeCompleted).ToBe(True);
        Expect<Boolean>(Finished).ToBe(True);
        Expect<Boolean>(Client.ErrorMessage <> '(no error)').ToBe(True);
        Expect<Integer>(GSigPipeCount - SigPipesBefore).ToBe(0);
      finally
        Client.Free;
      end;
    finally
      Server.Free;
    end;
  finally
    DeleteFile(CertificateFile);
    DeleteFile(KeyFile);
  end;
end;

procedure THTTPClientTests.TestTLSPeerThatResetsDoesNotRaiseSigPipe;
begin
  ExpectResetFailsTheRequestOnly(False);
end;

{ The same reset on a thread whose embedder blocks SIGPIPE: the signal the
  failed write raises must not stay pending, or lifting the block (the
  client thread does, after the request) delivers it. }
procedure THTTPClientTests.TestResetWithSigPipeBlockedLeavesNoneToDeliver;
begin
  ExpectResetFailsTheRequestOnly(True);
end;

type
  { A TLS server that answers the first request on a connection with a
    redirect. Then, by default, it reads the next request on that connection
    and resets the connection (RST, no close_notify) instead of answering;
    with AResetBeforeNextRequest it resets the connection when the client
    asks (RequestReset), before the client writes its next request. On its
    next connection it answers 200. Counts its connections. }
  TResettingTLSServer = class(TResettableServer)
  private
    FListener: cint;
    FCertificateFile: string;
    FKeyFile: string;
    FResetBeforeNextRequest: Boolean;
  protected
    procedure Execute; override;
  public
    Port: Word;
    Connections: Integer;
    constructor Create(const ACertificateFile, AKeyFile: string;
      const AResetBeforeNextRequest: Boolean);
    destructor Destroy; override;
  end;

constructor TResettingTLSServer.Create(const ACertificateFile,
  AKeyFile: string; const AResetBeforeNextRequest: Boolean);
begin
  FListener := -1;
  FCertificateFile := ACertificateFile;
  FKeyFile := AKeyFile;
  FResetBeforeNextRequest := AResetBeforeNextRequest;
  FListener := CreateLoopbackListener(Port);
  inherited Create;
end;

destructor TResettingTLSServer.Destroy;
begin
  CloseListener(FListener);
  inherited Destroy;
end;

procedure TResettingTLSServer.Execute;
var
  Connection: cint;
  Context: PSSL_CTX;
  Request: array[0..4095] of Byte;
  Session: PSSL;
  I: Integer;
begin
  Context := nil;
  try
    for I := 1 to 2 do
    begin
      Connection := AcceptWithin(FListener);
      if Connection < 0 then
        Exit;
      Inc(Connections);
      Session := nil;
      try
        if not Assigned(Context) then
        begin
          Context := CreateTestServerContext(FCertificateFile, FKeyFile,
            Failure);
          if not Assigned(Context) then
            Exit;
        end;
        Session := SslNew(Context);
        SslSetFd(Session, Connection);
        if SslAccept(Session) <> 1 then
        begin
          Failure := 'the TLS handshake failed';
          Exit;
        end;
        if SslRead(Session, @Request[0], SizeOf(Request)) <= 0 then
        begin
          Failure := 'the client sent no request';
          Exit;
        end;
        if I = 2 then
          SslWrite(Session, @KEEP_ALIVE_DONE[1], Length(KEEP_ALIVE_DONE))
        else
        begin
          SslWrite(Session, @KEEP_ALIVE_HOP[1], Length(KEEP_ALIVE_HOP));
          if FResetBeforeNextRequest then
          begin
            SslFree(Session);
            Session := nil;
            if not ResetWhenAsked(Connection) then
              Exit;
            Connection := -1;
          end
          else if SslRead(Session, @Request[0], SizeOf(Request)) <= 0 then
          begin
            Failure := 'the client did not reuse the connection';
            Exit;
          end
          else
            ResetOnClose(Connection);
        end;
      finally
        if Assigned(Session) then
          SslFree(Session);
        if Connection >= 0 then
          CloseSocket(Connection);
      end;
    end;
  finally
    if Assigned(Context) then
      SslCtxFree(Context);
    ReleaseResetWaiter;
  end;
end;

{ A redirect hop on a reused TLS connection the server resets: as the hop's
  request is read (the read before the first byte fails), or before the hop
  writes it (AResetBeforeNextRequest: the write fails). Either way the hop
  is made once more, on a connection of its own. }
procedure THTTPClientTests.ExpectResetReusedTLSConnectionIsReplaced(
  const AResetBeforeNextRequest: Boolean);
var
  CertificateFile, KeyFile: string;
  Gate: THopGate;
  Headers: THTTPHeaders;
  Policy: THTTPRequestPolicy;
  Response: THTTPResponse;
  Server: TResettingTLSServer;
  Outcome: string;
begin
  TrustTestCertificate(CertificateFile, KeyFile);
  SetLength(Headers, 0);
  Gate := THopGate.Create;
  try
    Server := TResettingTLSServer.Create(CertificateFile, KeyFile,
      AResetBeforeNextRequest);
    try
      Policy := DefaultHTTPPolicy;
      if AResetBeforeNextRequest then
        Gate.OnRedirectHop := Server.RequestReset;
      Policy.HostCheck := Gate.Check;
      try
        Response := HTTPGet(Format('https://localhost:%d/', [Server.Port]),
          Headers, nil, 10000, Policy);
        Outcome := IntToStr(Response.StatusCode);
      except
        on E: Exception do
          Outcome := 'error: ' + E.Message;
      end;
      Server.WaitFor;
      Expect<string>(Server.Failure).ToBe('');
      Expect<string>(Outcome).ToBe('200');
      Expect<Integer>(Server.Connections).ToBe(2);
    finally
      Server.Free;
    end;
  finally
    Gate.Free;
    DeleteFile(CertificateFile);
    DeleteFile(KeyFile);
  end;
end;

procedure THTTPClientTests.TestResetReusedTLSConnectionIsReplaced;
begin
  ExpectResetReusedTLSConnectionIsReplaced(False);
end;

procedure THTTPClientTests.TestSendOnResetTLSConnectionIsRetried;
begin
  ExpectResetReusedTLSConnectionIsReplaced(True);
end;

type
  { A TLS server that answers ARequests requests 200 on each of its
    connections and closes it.
    Counts the handshakes that failed, as one the client refuses does. }
  TAnsweringTLSServer = class(TThread)
  private
    FListener: cint;
    FCertificateFile: string;
    FKeyFile: string;
    FConnections: Integer;
    FRequests: Integer;
  protected
    procedure Execute; override;
  public
    Port: Word;
    { How long it waits before each answer. }
    AnswerMilliseconds: Integer;
    FailedHandshakes: Integer;
    Failure: string;
    LastRequest: RawByteString;
    constructor Create(const ACertificateFile, AKeyFile: string;
      const AConnections: Integer; const ARequests: Integer = 1);
    destructor Destroy; override;
  end;

constructor TAnsweringTLSServer.Create(const ACertificateFile,
  AKeyFile: string; const AConnections: Integer; const ARequests: Integer);
begin
  FListener := -1;
  FCertificateFile := ACertificateFile;
  FKeyFile := AKeyFile;
  FConnections := AConnections;
  FRequests := ARequests;
  FListener := CreateLoopbackListener(Port);
  inherited Create(False);
end;

destructor TAnsweringTLSServer.Destroy;
begin
  CloseListener(FListener);
  inherited Destroy;
end;

procedure TAnsweringTLSServer.Execute;
var
  Connection: cint;
  Context: PSSL_CTX;
  Request: array[0..4095] of Byte;
  Session: PSSL;
  Count, I, J: Integer;
begin
  Context := nil;
  try
    for I := 1 to FConnections do
    begin
      Connection := AcceptWithin(FListener);
      if Connection < 0 then
        Exit;
      Session := nil;
      try
        if not Assigned(Context) then
        begin
          Context := CreateTestServerContext(FCertificateFile, FKeyFile,
            Failure);
          if not Assigned(Context) then
            Exit;
        end;
        Session := SslNew(Context);
        SslSetFd(Session, Connection);
        if SslAccept(Session) <> 1 then
          Inc(FailedHandshakes)
        else
          for J := 1 to FRequests do
          begin
            Count := SslRead(Session, @Request[0], SizeOf(Request));
            if Count <= 0 then
              Break;
            SetString(LastRequest, PAnsiChar(@Request[0]), Count);
            Sleep(AnswerMilliseconds);
            SslWrite(Session, @KEEP_ALIVE_DONE[1], Length(KEEP_ALIVE_DONE));
          end;
      finally
        if Assigned(Session) then
          SslFree(Session);
        CloseSocket(Connection);
      end;
    end;
  finally
    if Assigned(Context) then
      SslCtxFree(Context);
  end;
end;

{ The client's OpenSSL context is built once and shared by the connections
  that follow, and built again when SSL_CERT_FILE changes: a certificate the
  first file trusts is refused once the variable names a file without it. }
procedure THTTPClientTests.TestChangedTrustStoreIsUsed;
var
  CertificateFile, KeyFile, EmptyFile: string;
  Headers: THTTPHeaders;
  Server: TAnsweringTLSServer;
  First, Second, Untrusted: string;
  ContextsAfterFirst, ContextsAfterSecond, ContextsAfterChange: Integer;

  function Fetch: string;
  begin
    try
      Result := IntToStr(HTTPGet(Format('https://localhost:%d/',
        [Server.Port]), Headers, nil, 10000).StatusCode);
    except
      on E: Exception do
        Result := 'error: ' + E.Message;
    end;
  end;

begin
  TrustTestCertificate(CertificateFile, KeyFile);
  EmptyFile := UniqueTempFileName('goccia-tls-none-');
  WriteTestFile(EmptyFile, '');
  SetLength(Headers, 0);
  try
    Server := TAnsweringTLSServer.Create(CertificateFile, KeyFile, 3);
    try
      First := Fetch;
      ContextsAfterFirst := OpenSSLClientContextsBuilt;
      Second := Fetch;
      ContextsAfterSecond := OpenSSLClientContextsBuilt;
      Setenv('SSL_CERT_FILE', PAnsiChar(AnsiString(EmptyFile)), 1);
      Untrusted := Fetch;
      ContextsAfterChange := OpenSSLClientContextsBuilt;
      Server.WaitFor;
      Expect<string>(Server.Failure).ToBe('');
      Expect<string>(First).ToBe('200');
      Expect<string>(Second).ToBe('200');
      Expect<Integer>(ContextsAfterSecond).ToBe(ContextsAfterFirst);
      Expect<Boolean>(Pos('error: ', Untrusted) = 1).ToBe(True);
      Expect<Integer>(ContextsAfterChange).ToBe(ContextsAfterFirst + 1);
      Expect<Integer>(Server.FailedHandshakes).ToBe(1);
    finally
      Server.Free;
    end;
  finally
    DeleteFile(CertificateFile);
    DeleteFile(KeyFile);
    DeleteFile(EmptyFile);
  end;
end;

{ A failed handshake leaves its error in the thread's OpenSSL queue, where the
  next request on an open connection must not take it for its own when it has
  to wait. The first server takes one connection, so a request sent again
  would fail. }
procedure THTTPClientTests.TestIdleTLSConnectionAfterAFailedHandshake;
var
  CertificateFile, KeyFile, EmptyFile, Untrusted, URL: string;
  Other, Server: TAnsweringTLSServer;
  Policy: THTTPRequestPolicy;
begin
  TrustTestCertificate(CertificateFile, KeyFile);
  EmptyFile := UniqueTempFileName('goccia-tls-none-');
  WriteTestFile(EmptyFile, '');
  Policy := DefaultHTTPPolicy;
  Policy.Connections := CreateHTTPConnections;
  Server := TAnsweringTLSServer.Create(CertificateFile, KeyFile, 1, 2);
  Other := TAnsweringTLSServer.Create(CertificateFile, KeyFile, 1);
  try
    Server.AnswerMilliseconds := 50;
    URL := 'https://localhost:%d/';
    Expect<Integer>(HTTPGet(Format(URL, [Server.Port]), nil, nil, 10000,
      Policy).StatusCode).ToBe(200);
    Setenv('SSL_CERT_FILE', PAnsiChar(AnsiString(EmptyFile)), 1);
    Untrusted := '';
    try
      HTTPGet(Format(URL, [Other.Port]), nil, nil, 10000, Policy);
    except
      on E: Exception do
        Untrusted := E.Message;
    end;
    Expect<Boolean>(Untrusted <> '').ToBe(True);
    Expect<Integer>(HTTPGet(Format(URL, [Server.Port]), nil, nil, 10000,
      Policy).StatusCode).ToBe(200);
  finally
    Policy.Connections.Free;
    Other.Free;
    Server.Free;
    DeleteFile(CertificateFile);
    DeleteFile(KeyFile);
    DeleteFile(EmptyFile);
  end;
end;

procedure THTTPClientTests.TestBrotliIsAcceptedOverTLS;
var
  CertificateFile, KeyFile: string;
  Log: TExchangeLog;
  Policy: THTTPRequestPolicy;
  Server: TAnsweringTLSServer;
begin
  Log := TExchangeLog.Create;
  TrustTestCertificate(CertificateFile, KeyFile);
  try
    Server := TAnsweringTLSServer.Create(CertificateFile, KeyFile, 1);
    try
      Policy := DefaultHTTPPolicy;
      Policy.OnExchange := Log.Add;
      HTTPGet(Format('https://localhost:%d/', [Server.Port]), nil, nil, 10000,
        Policy);
      Server.WaitFor;
      Expect<string>(Log.Summary).ToBe('GET 200 new LCTSWR');
      Expect<Boolean>(Pos('Accept-Encoding: gzip, deflate, br'#13#10,
        Server.LastRequest) > 0).ToBe(True);
    finally
      Server.Free;
    end;
  finally
    DeleteFile(CertificateFile);
    DeleteFile(KeyFile);
    Log.Free;
  end;
end;

procedure THTTPClientTests.TestRequestsShareATLSConnection;
var
  CertificateFile, KeyFile: string;
  I: Integer;
  Log: TExchangeLog;
  Policy: THTTPRequestPolicy;
  Server: TAnsweringTLSServer;
begin
  Log := TExchangeLog.Create;
  TrustTestCertificate(CertificateFile, KeyFile);
  Policy := DefaultHTTPPolicy;
  Policy.OnExchange := Log.Add;
  Policy.Connections := CreateHTTPConnections;
  try
    Server := TAnsweringTLSServer.Create(CertificateFile, KeyFile, 1, 3);
    try
      for I := 1 to 3 do
        HTTPGet(Format('https://localhost:%d/', [Server.Port]), nil, nil,
          10000, Policy);
      Server.WaitFor;
      Expect<string>(Log.Summary).ToBe('GET 200 new LCTSWR|' +
        'GET 200 reused ---SWR|GET 200 reused ---SWR');
    finally
      Server.Free;
    end;
  finally
    Policy.Connections.Free;
    DeleteFile(CertificateFile);
    DeleteFile(KeyFile);
    Log.Free;
  end;
end;

const
  HTTP2_FRAME_HEADER_BYTES = 9;
  HTTP2_PREFACE_BYTES = 24;
  HTTP2_DATA = 0;
  HTTP2_HEADERS = 1;
  HTTP2_RESET = 3;
  HTTP2_SETTINGS = 4;
  HTTP2_GOAWAY = 7;
  HTTP2_ENDS_STREAM = $01;
  HTTP2_ACKNOWLEDGED = $01;
  HTTP2_ENDS_HEADERS = $04;
  HTTP2_REFUSED_STREAM = 7;
  HTTP2_CANCEL = 8;
  { How many requests at once a server of a few allows later. }
  MORE_STREAMS = 7;
  { a field block of one ":status: 200" }
  HPACK_STATUS_200 = $88;
  TEST_TIMEOUT_MILLISECONDS = 10000;

type
  { An HTTP/2 server over TLS that serves one connection after another until
    Stop. What it does with a request depends on the path: "/together" is
    answered once TogetherCount of them are open, the last one first; "/echo"
    with its body; "/moved" with a redirect to "/ok"; "/refused" is refused,
    "/excluded" is left out by a server that goes away and "/lost" loses the
    connection, the first time each; "/refusing" and "/losing" do so every
    time; "/steps" does what the next letter of Steps says, "r" for the one and
    "l" for the other; "/half" is refused after its status; "/more" is
    answered by a server that allows more requests from now on, and "/away" by
    one that goes away; "/late" is answered when the client resets
    another request; "/silent" is not answered; anything else is answered with
    "ok". }
  THTTP2TestServer = class(TThread)
  private
    FListener: cint;
    FCertificateFile, FKeyFile: string;
    FStreamsMaximum: Integer;
    FIsStopping: Boolean;
    FSession: PSSL;
    FTogether: array of Integer;
    FHasRefused, FHasExcluded, FHasLost: Boolean;
    { The client of the connection offered HTTP/2. }
    FIsOffered: Boolean;
    FLateStream: Integer;
    FEchoStream: Integer;
    FEchoBody: TBytes;
    function ReadBytes(const ALength: Integer; out ABytes: TBytes): Boolean;
    procedure WriteFrame(const AKind, AFlags: Byte;
      const AIdentifier: Integer; const APayload: TBytes);
    procedure Answer(const AIdentifier: Integer; const ABody: TBytes;
      const AStatus: string = '200'; const ALocation: string = '');
    { False when the connection is to be closed. }
    function ServeRequest(const AIdentifier: Integer;
      const AHeaders: THTTPHeaders): Boolean;
    procedure AllowStreams(const ACount: Integer);
    procedure ServeFrames;
  protected
    procedure Execute; override;
  public
    Port: Word;
    TogetherCount: Integer;
    Steps: string;
    StepCount: Integer;
    { The requests that arrived so far. }
    RequestCount: Integer;
    { What happened, once the server has stopped: the connections made, those
      that offered HTTP/2, the requests as "<method> <path>;" and the error codes of the client's
      resets. }
    Connections: Integer;
    OfferCount: Integer;
    Requests: string;
    Resets: string;
    Failure: string;
    { AStreamsMaximum: the requests at once it allows, 0 for no limit. }
    constructor Create(const ACertificateFile, AKeyFile: string;
      const AStreamsMaximum: Integer = 0);
    destructor Destroy; override;
    procedure Stop;
  end;

const
  CHOSEN_PROTOCOL: array[0..1] of AnsiChar = 'h2';

{ RFC 7301: the server chooses from the client's offer. }
function ChooseHTTP2(ASession: PSSL; AChosen: PPByte; AChosenLength: PByte;
  AOffer: PByte; AOfferLength: cuint; AData: Pointer): cint; cdecl;
const
  EXPECTED_OFFER: RawByteString = #2'h2'#8'http/1.1';
  PROTOCOL_CHOSEN = 0;
  NO_PROTOCOL = 3;
var
  Offer: RawByteString;
begin
  SetString(Offer, PAnsiChar(AOffer), AOfferLength);
  if Offer <> EXPECTED_OFFER then
    Exit(NO_PROTOCOL);
  THTTP2TestServer(AData).FIsOffered := True;
  Inc(THTTP2TestServer(AData).OfferCount);
  AChosen^ := @CHOSEN_PROTOCOL[0];
  AChosenLength^ := Length(CHOSEN_PROTOCOL);
  Result := PROTOCOL_CHOSEN;
end;

function BigEndianBytes(const AValue: Cardinal): TBytes;
begin
  Result := TBytes.Create(Byte(AValue shr 24), Byte(AValue shr 16),
    Byte(AValue shr 8), Byte(AValue));
end;

function BigEndianValue(const ABytes: TBytes; const AOffset: Integer): Cardinal;
begin
  Result := Cardinal(ABytes[AOffset]) shl 24 or
    Cardinal(ABytes[AOffset + 1]) shl 16 or
    Cardinal(ABytes[AOffset + 2]) shl 8 or ABytes[AOffset + 3];
end;

constructor THTTP2TestServer.Create(const ACertificateFile, AKeyFile: string;
  const AStreamsMaximum: Integer);
begin
  FListener := -1;
  FCertificateFile := ACertificateFile;
  FKeyFile := AKeyFile;
  FStreamsMaximum := AStreamsMaximum;
  FListener := CreateLoopbackListener(Port);
  inherited Create(False);
end;

destructor THTTP2TestServer.Destroy;
begin
  CloseListener(FListener);
  inherited Destroy;
end;

{ The client has closed its connections. }
procedure THTTP2TestServer.Stop;
begin
  FIsStopping := True;
  WaitFor;
end;

function THTTP2TestServer.ReadBytes(const ALength: Integer;
  out ABytes: TBytes): Boolean;
var
  Count, Offset: Integer;
begin
  ABytes := nil;
  SetLength(ABytes, ALength);
  Offset := 0;
  while Offset < ALength do
  begin
    Count := SslRead(FSession, @ABytes[Offset], ALength - Offset);
    if Count <= 0 then
      Exit(False);
    Inc(Offset, Count);
  end;
  Result := True;
end;

procedure THTTP2TestServer.WriteFrame(const AKind, AFlags: Byte;
  const AIdentifier: Integer; const APayload: TBytes);
var
  Bytes: TBytes;
begin
  Bytes := Concat(TBytes.Create(Byte(Length(APayload) shr 16),
    Byte(Length(APayload) shr 8), Byte(Length(APayload)), AKind, AFlags),
    BigEndianBytes(AIdentifier), APayload);
  SslWrite(FSession, @Bytes[0], Length(Bytes));
end;

procedure THTTP2TestServer.Answer(const AIdentifier: Integer;
  const ABody: TBytes; const AStatus, ALocation: string);
var
  Headers: THTTPHeaders;
begin
  Headers := nil;
  SetLength(Headers, 1);
  Headers[0].Name := ':status';
  Headers[0].Value := AStatus;
  if ALocation <> '' then
  begin
    SetLength(Headers, 2);
    Headers[1].Name := 'location';
    Headers[1].Value := ALocation;
  end;
  WriteFrame(HTTP2_HEADERS, HTTP2_ENDS_HEADERS, AIdentifier,
    EncodeHPACK(Headers));
  WriteFrame(HTTP2_DATA, HTTP2_ENDS_STREAM, AIdentifier, ABody);
end;

function THTTP2TestServer.ServeRequest(const AIdentifier: Integer;
  const AHeaders: THTTPHeaders): Boolean;
var
  Index: Integer;
  OK: TBytes;
  Path: string;
  Step: Char;
begin
  Result := True;
  Step := #0;
  OK := TEncoding.UTF8.GetBytes('ok');
  Path := FindHeader(AHeaders, ':path');
  Requests := Requests + FindHeader(AHeaders, ':method') + ' ' + Path +
    ';';
  AtomicIncrementInt32(RequestCount);
  if (Path = '/steps') and (StepCount < Length(Steps)) then
  begin
    Inc(StepCount);
    Step := Steps[StepCount];
  end;
  if Path = '/more' then
    AllowStreams(MORE_STREAMS);
  { Before the answer: the client's next request could overtake it. }
  if Path = '/away' then
    WriteFrame(HTTP2_GOAWAY, 0, 0, Concat(BigEndianBytes(AIdentifier),
      BigEndianBytes(0)));
  if Path = '/together' then
  begin
    SetLength(FTogether, Length(FTogether) + 1);
    FTogether[High(FTogether)] := AIdentifier;
    if Length(FTogether) = TogetherCount then
      for Index := High(FTogether) downto 0 do
        Answer(FTogether[Index], OK);
  end
  else if Path = '/echo' then
  begin
    FEchoStream := AIdentifier;
    FEchoBody := nil;
  end
  else if Path = '/moved' then
    Answer(AIdentifier, nil, '302', '/ok')
  else if Path = '/half' then
  begin
    WriteFrame(HTTP2_HEADERS, HTTP2_ENDS_HEADERS, AIdentifier,
      TBytes.Create(HPACK_STATUS_200));
    WriteFrame(HTTP2_RESET, 0, AIdentifier,
      BigEndianBytes(HTTP2_REFUSED_STREAM));
  end
  else if (Path = '/refusing') or (Step = 'r') or
    ((Path = '/refused') and not FHasRefused) then
  begin
    FHasRefused := True;
    WriteFrame(HTTP2_RESET, 0, AIdentifier,
      BigEndianBytes(HTTP2_REFUSED_STREAM));
  end
  else if (Path = '/excluded') and not FHasExcluded then
  begin
    FHasExcluded := True;
    WriteFrame(HTTP2_GOAWAY, 0, 0, Concat(BigEndianBytes(AIdentifier - 2),
      BigEndianBytes(0)));
  end
  else if (Path = '/losing') or (Step = 'l') or
    ((Path = '/lost') and not FHasLost) then
  begin
    FHasLost := True;
    Result := False;
  end
  else if Path = '/late' then
    FLateStream := AIdentifier
  else if Path <> '/silent' then
    Answer(AIdentifier, OK);
end;

procedure THTTP2TestServer.AllowStreams(const ACount: Integer);
const
  MAX_CONCURRENT_STREAMS = 3;
begin
  WriteFrame(HTTP2_SETTINGS, 0, 0, Concat(
    TBytes.Create(0, MAX_CONCURRENT_STREAMS), BigEndianBytes(ACount)));
end;

procedure THTTP2TestServer.ServeFrames;
const
  HEADERS_MAXIMUM = 65536;
var
  Decoder: THPACKDecoder;
  Head, Payload: TBytes;
  Headers: THTTPHeaders;
  Identifier: Integer;
begin
  Decoder := THPACKDecoder.Create;
  try
    if not ReadBytes(HTTP2_PREFACE_BYTES, Payload) then
      Exit;
    if FStreamsMaximum = 0 then
      WriteFrame(HTTP2_SETTINGS, 0, 0, nil)
    else
      AllowStreams(FStreamsMaximum);
    while ReadBytes(HTTP2_FRAME_HEADER_BYTES, Head) and
      ReadBytes(BigEndianValue(Head, 0) shr 8, Payload) do
    begin
      Identifier := Integer(BigEndianValue(Head, 5));
      case Head[3] of
        HTTP2_SETTINGS:
          if Head[4] and HTTP2_ACKNOWLEDGED = 0 then
            WriteFrame(HTTP2_SETTINGS, HTTP2_ACKNOWLEDGED, 0, nil);
        HTTP2_HEADERS:
          if not Decoder.Decode(Payload, HEADERS_MAXIMUM, Headers) or
            not ServeRequest(Identifier, Headers) then
            Exit;
        HTTP2_DATA:
          if Identifier = FEchoStream then
          begin
            FEchoBody := Concat(FEchoBody, Payload);
            if Head[4] and HTTP2_ENDS_STREAM <> 0 then
              Answer(Identifier, FEchoBody);
          end;
        HTTP2_RESET:
          begin
            Resets := Resets + IntToStr(BigEndianValue(Payload, 0)) + ';';
            if FLateStream <> 0 then
              Answer(FLateStream, TEncoding.UTF8.GetBytes('ok'));
            FLateStream := 0;
          end;
      end;
    end;
  finally
    Decoder.Free;
  end;
end;

procedure THTTP2TestServer.Execute;
var
  Connection: cint;
  Context: PSSL_CTX;
begin
  Context := nil;
  try
    while not FIsStopping do
    begin
      Connection := AcceptWithin(FListener, @FIsStopping);
      if Connection < 0 then
        Continue;
      FSession := nil;
      try
        if not Assigned(Context) then
        begin
          Context := CreateTestServerContext(FCertificateFile, FKeyFile,
            Failure);
          if not Assigned(Context) then
            Exit;
          SslCtxSetAlpnSelectCb(Context, @ChooseHTTP2, Self);
        end;
        FSession := SslNew(Context);
        SslSetFd(FSession, Connection);
        FIsOffered := False;
        if SslAccept(FSession) = 1 then
        begin
          Inc(Connections);
          if FIsOffered then
            ServeFrames;
        end
        else
          Failure := 'the TLS handshake failed';
      finally
        if Assigned(FSession) then
          SslFree(FSession);
        CloseSocket(Connection);
      end;
    end;
  finally
    if Assigned(Context) then
      SslCtxFree(Context);
  end;
end;

type
  { Runs one request, or asks a pool for a connection, on a thread. }
  TConcurrentRequest = class(TThread)
  protected
    procedure Execute; override;
  public
    URL: string;
    Policy: THTTPRequestPolicy;
    TimeoutMilliseconds: Integer;
    Outcome: string;
    constructor Create(const AURL: string; const APolicy: THTTPRequestPolicy;
      const ATimeoutMilliseconds: Integer = TEST_TIMEOUT_MILLISECONDS);
  end;

{ The status and the body of a response, or the error. }
function RequestOutcome(const AMethod, AURL: string; const ABody: TBytes;
  const APolicy: THTTPRequestPolicy;
  const ATimeoutMilliseconds: Integer = TEST_TIMEOUT_MILLISECONDS): string;
var
  Response: THTTPResponse;
begin
  try
    Response := HTTPRequest(AMethod, AURL, nil, ABody, nil,
      ATimeoutMilliseconds, APolicy);
    Result := IntToStr(Response.StatusCode) + ' ' +
      TEncoding.UTF8.GetString(Response.Body);
  except
    on E: Exception do
      Result := 'error: ' + E.Message;
  end;
end;

constructor TConcurrentRequest.Create(const AURL: string;
  const APolicy: THTTPRequestPolicy; const ATimeoutMilliseconds: Integer);
begin
  URL := AURL;
  Policy := APolicy;
  TimeoutMilliseconds := ATimeoutMilliseconds;
  inherited Create(False);
end;

procedure TConcurrentRequest.Execute;
begin
  Outcome := RequestOutcome('GET', URL, nil, Policy, TimeoutMilliseconds);
end;

{ The outcomes of ACount requests to AURL made at the same time. }
function OutcomesAtOnce(const ACount: Integer; const AURL: string;
  const APolicy: THTTPRequestPolicy): string;
var
  Index: Integer;
  Threads: array of TConcurrentRequest;
begin
  Result := '';
  Threads := nil;
  SetLength(Threads, ACount);
  for Index := 0 to High(Threads) do
    Threads[Index] := TConcurrentRequest.Create(AURL, APolicy);
  for Index := 0 to High(Threads) do
  begin
    Threads[Index].WaitFor;
    Result := Result + Threads[Index].Outcome + ';';
    Threads[Index].Free;
  end;
end;

type
  { What each HTTP/2 test needs: a server, and a policy whose requests share
    their connections and are logged. }
  THTTP2Fixture = class
  private
    FCertificateFile, FKeyFile: string;
  public
    Log: TExchangeLog;
    Policy: THTTPRequestPolicy;
    Server: THTTP2TestServer;
    constructor Create(const AStreamsMaximum: Integer = 0);
    destructor Destroy; override;
    function URL(const APath: string): string;
    function Fetch(const APath: string; const AMethod: string = 'GET';
      const ABody: TBytes = nil): string;
    { Closes the connections and the server; what the server saw:
      "<connections> <requests>". }
    function Finish: string;
  end;

constructor THTTP2Fixture.Create(const AStreamsMaximum: Integer);
begin
  inherited Create;
  Log := TExchangeLog.Create;
  TrustTestCertificate(FCertificateFile, FKeyFile);
  Policy := DefaultHTTPPolicy;
  Policy.OnExchange := Log.Add;
  Policy.Connections := CreateHTTPConnections;
  Server := THTTP2TestServer.Create(FCertificateFile, FKeyFile,
    AStreamsMaximum);
end;

destructor THTTP2Fixture.Destroy;
begin
  if Assigned(Server) then
    Finish;
  Server.Free;
  Policy.Connections.Free;
  DeleteFile(FCertificateFile);
  DeleteFile(FKeyFile);
  Log.Free;
  inherited;
end;

function THTTP2Fixture.URL(const APath: string): string;
begin
  Result := Format('https://localhost:%d%s', [Server.Port, APath]);
end;

function THTTP2Fixture.Fetch(const APath, AMethod: string;
  const ABody: TBytes): string;
begin
  Result := RequestOutcome(AMethod, URL(APath), ABody, Policy);
end;

function THTTP2Fixture.Finish: string;
begin
  Policy.Connections.Close;
  Server.Stop;
  Result := IntToStr(Server.Connections) + ' ' + Server.Requests +
    Server.Failure;
end;

procedure THTTPClientTests.TestRequestsShareAnHTTP2Connection;
var
  Body: TBytes;
  Exchange: THTTPExchange;
  Fixture: THTTP2Fixture;
begin
  Body := TEncoding.UTF8.GetBytes('sent');
  Fixture := THTTP2Fixture.Create;
  try
    Expect<string>(Fixture.Fetch('/moved')).ToBe('200 ok');
    { A method that changes something is sent on it too. }
    Expect<string>(Fixture.Fetch('/echo', 'POST', Body)).ToBe('200 sent');
    Expect<string>(Fixture.Finish)
      .ToBe('1 GET /moved;GET /ok;POST /echo;');
    Expect<string>(Fixture.Log.Summary).ToBe('GET 302 new LCTSWR|' +
      'GET 200 reused ---SWR|POST 200 reused ---SWR');

    Exchange := Fixture.Log.Exchanges[2];
    Expect<string>(Exchange.ResponseProtocol).ToBe('HTTP/2');
    Expect<string>(Exchange.StatusText).ToBe('');
    Expect<Integer>(Exchange.RequestBodyBytes).ToBe(Length(Body));
    Expect<Integer>(Exchange.ResponseBodyBytes).ToBe(Length(Body));
    Expect<string>(FindHeader(Exchange.RequestHeaders, ':authority'))
      .ToBe(Format('localhost:%d', [Fixture.Server.Port]));
    Expect<string>(FindHeader(Exchange.RequestHeaders, 'content-length'))
      .ToBe('4');
    Expect<string>(FindHeader(Exchange.RequestHeaders, 'host')).ToBe('');
    Expect<string>(FindHeader(Exchange.RequestHeaders, 'connection')).ToBe('');
  finally
    Fixture.Free;
  end;
end;

procedure THTTPClientTests.TestRequestsAtOnceShareAnHTTP2Connection;
const
  COUNT = 8;
var
  Expected: string;
  Fixture: THTTP2Fixture;
  Index: Integer;
begin
  Expected := '';
  for Index := 1 to COUNT do
    Expected := Expected + '200 ok;';
  Fixture := THTTP2Fixture.Create;
  try
    Fixture.Policy.OnExchange := nil;
    { The server answers none of them before it has them all. }
    Fixture.Server.TogetherCount := COUNT;
    Expect<string>(OutcomesAtOnce(COUNT, Fixture.URL('/together'),
      Fixture.Policy)).ToBe(Expected);
    Fixture.Finish;
    Expect<Integer>(Fixture.Server.Connections).ToBe(1);
  finally
    Fixture.Free;
  end;
end;

{ Each connection serves one request only, one after another, so requests that
  shared one, or kept waiting for one, would fail. }
procedure THTTPClientTests.TestRequestsAtOnceWithoutHTTP2;
const
  COUNT = 3;
var
  CertificateFile, KeyFile: string;
  Policy: THTTPRequestPolicy;
  Server: TAnsweringTLSServer;
begin
  TrustTestCertificate(CertificateFile, KeyFile);
  Policy := DefaultHTTPPolicy;
  Policy.Connections := CreateHTTPConnections;
  try
    Server := TAnsweringTLSServer.Create(CertificateFile, KeyFile, COUNT);
    try
      Expect<string>(OutcomesAtOnce(COUNT,
        Format('https://localhost:%d/', [Server.Port]), Policy))
        .ToBe('200 ok;200 ok;200 ok;');
      Server.WaitFor;
      Expect<string>(Server.Failure).ToBe('');
      Expect<Integer>(Server.FailedHandshakes).ToBe(0);
    finally
      Server.Free;
    end;
  finally
    Policy.Connections.Free;
    DeleteFile(CertificateFile);
    DeleteFile(KeyFile);
  end;
end;

procedure THTTPClientTests.TestHTTP2RequestTheServerRefused;
var
  Fixture: THTTP2Fixture;
begin
  Fixture := THTTP2Fixture.Create;
  try
    Expect<string>(Fixture.Fetch('/refused', 'POST',
      TEncoding.UTF8.GetBytes('sent'))).ToBe('200 ok');
    Expect<string>(Fixture.Finish).ToBe('1 POST /refused;POST /refused;');
    { One hop, on the connection its first attempt opened. }
    Expect<string>(Fixture.Log.Summary).ToBe('POST 200 reused ---SWR');
  finally
    Fixture.Free;
  end;

  { It asks a server that refuses every time six times in all. }
  Fixture := THTTP2Fixture.Create;
  try
    Expect<string>(Fixture.Fetch('/refusing'))
      .ToBe('error: HTTP/2 stream reset by the server: REFUSED_STREAM');
    Expect<string>(Fixture.Finish).ToBe('1 GET /refusing;GET /refusing;' +
      'GET /refusing;GET /refusing;GET /refusing;GET /refusing;');
  finally
    Fixture.Free;
  end;
end;

procedure THTTPClientTests.TestLostHTTP2Connection;
var
  Fixture: THTTP2Fixture;
begin
  Fixture := THTTP2Fixture.Create;
  try
    Expect<string>(Fixture.Fetch('/ok')).ToBe('200 ok');
    Expect<string>(Fixture.Fetch('/lost')).ToBe('200 ok');
    Expect<string>(Fixture.Finish).ToBe('2 GET /ok;GET /lost;GET /lost;');
  finally
    Fixture.Free;
  end;

  Fixture := THTTP2Fixture.Create;
  try
    Expect<string>(Fixture.Fetch('/ok')).ToBe('200 ok');
    Expect<string>(Copy(Fixture.Fetch('/lost', 'POST'), 1, 6))
      .ToBe('error:');
    Expect<string>(Fixture.Finish).ToBe('1 GET /ok;POST /lost;');
  finally
    Fixture.Free;
  end;

  Fixture := THTTP2Fixture.Create;
  try
    Expect<string>(Fixture.Fetch('/ok')).ToBe('200 ok');
    Expect<string>(Fixture.Fetch('/lost', 'OPTIONS')).ToBe('200 ok');
    Expect<string>(Fixture.Finish)
      .ToBe('2 GET /ok;OPTIONS /lost;OPTIONS /lost;');
  finally
    Fixture.Free;
  end;

  { Not on a connection that never answered, and only once. }
  Fixture := THTTP2Fixture.Create;
  try
    Expect<string>(Copy(Fixture.Fetch('/lost'), 1, 6)).ToBe('error:');
    Expect<string>(Fixture.Fetch('/ok')).ToBe('200 ok');
    Expect<string>(Copy(Fixture.Fetch('/losing'), 1, 6)).ToBe('error:');
    Expect<string>(Fixture.Finish)
      .ToBe('3 GET /lost;GET /ok;GET /losing;GET /losing;');
  finally
    Fixture.Free;
  end;
end;

procedure THTTPClientTests.TestHTTP2ServerThatGoesAway;
var
  Fixture: THTTP2Fixture;
begin
  Fixture := THTTP2Fixture.Create;
  try
    Expect<string>(Fixture.Fetch('/away')).ToBe('200 ok');
    Expect<string>(Fixture.Fetch('/ok', 'POST')).ToBe('200 ok');
    Expect<string>(Fixture.Finish).ToBe('2 GET /away;POST /ok;');
  finally
    Fixture.Free;
  end;

  { A request it did nothing with, as it went away. }
  Fixture := THTTP2Fixture.Create;
  try
    Expect<string>(Fixture.Fetch('/ok')).ToBe('200 ok');
    Expect<string>(Fixture.Fetch('/excluded', 'POST')).ToBe('200 ok');
    Expect<string>(Fixture.Finish)
      .ToBe('2 GET /ok;POST /excluded;POST /excluded;');
  finally
    Fixture.Free;
  end;
end;

{ The request that times out reads for both until then, and the server answers
  the other one only once it has told it so. }
procedure THTTPClientTests.TestHTTP2ReaderEndsEarly;
const
  SHORT_TIMEOUT_MILLISECONDS = 300;
var
  Fixture: THTTP2Fixture;
  Reader: TConcurrentRequest;
begin
  Fixture := THTTP2Fixture.Create;
  Reader := nil;
  try
    Fixture.Policy.OnExchange := nil;
    Expect<string>(Fixture.Fetch('/ok')).ToBe('200 ok');
    Reader := TConcurrentRequest.Create(Fixture.URL('/silent'),
      Fixture.Policy, SHORT_TIMEOUT_MILLISECONDS);
    while not Reader.Finished and
      (AtomicLoadInt32(Fixture.Server.RequestCount) < 2) do
      Sleep(1);
    Expect<string>(Fixture.Fetch('/late')).ToBe('200 ok');
    Reader.WaitFor;
    Expect<string>(Reader.Outcome).ToBe('error: HTTP request timed out');
    Expect<string>(Fixture.Finish).ToBe('1 GET /ok;GET /silent;GET /late;');
  finally
    Reader.Free;
    Fixture.Free;
  end;
end;

procedure THTTPClientTests.TestHTTP2RequestThatEndsEarly;
const
  SHORT_TIMEOUT_MILLISECONDS = 200;
var
  Fixture: THTTP2Fixture;
  Refusing: THTTPRequestPolicy;
begin
  Fixture := THTTP2Fixture.Create;
  try
    Expect<string>(Fixture.Fetch('/ok')).ToBe('200 ok');
    Expect<string>(RequestOutcome('GET', Fixture.URL('/silent'), nil,
      Fixture.Policy, SHORT_TIMEOUT_MILLISECONDS))
      .ToBe('error: HTTP request timed out');
    Fixture.Log.Cancellation := TNetworkCancellation.Create;
    try
      Refusing := Fixture.Policy;
      Refusing.Cancellation := Fixture.Log.Cancellation;
      { The log cancels it as it reports the first hop. }
      Expect<string>(RequestOutcome('GET', Fixture.URL('/moved'), nil,
        Refusing)).ToBe('error: HTTP request cancelled');
    finally
      Fixture.Log.Cancellation.Release;
      Fixture.Log.Cancellation := nil;
    end;
    Expect<string>(Fixture.Fetch('/ok')).ToBe('200 ok');
    Expect<string>(Fixture.Finish)
      .ToBe('1 GET /ok;GET /silent;GET /moved;GET /ok;');
    Expect<string>(Fixture.Server.Resets).ToBe(IntToStr(HTTP2_CANCEL) + ';');
  finally
    Fixture.Free;
  end;
end;

procedure THTTPClientTests.TestSharedHTTP2ConnectionIsChecked;
var
  Fixture: THTTP2Fixture;
  Gate: THopGate;
begin
  Fixture := THTTP2Fixture.Create;
  Gate := THopGate.Create;
  try
    Fixture.Policy.HostCheck := Gate.Check;
    Expect<string>(Fixture.Fetch('/ok')).ToBe('200 ok');
    { Every address is refused. }
    Fixture.Policy.DenyPrivateRanges := True;
    Expect<string>(Copy(Fixture.Fetch('/ok'), 1, 6)).ToBe('error:');
    Fixture.Policy.DenyPrivateRanges := False;
    Expect<string>(Fixture.Fetch('/ok')).ToBe('200 ok');
    { Only the address of the open connection is refused, so the request opens
      its own, which the server is too busy with the first one to take. }
    Gate.DenyAddressCheck := Gate.AddressChecks + 1;
    Expect<string>(Copy(RequestOutcome('GET', Fixture.URL('/ok'), nil,
      Fixture.Policy, 200), 1, 6)).ToBe('error:');
    Expect<string>(Fixture.Log.Summary).ToBe('GET 200 new LCTSWR|' +
      'GET 0 new L-----|GET 200 reused ---SWR|GET 0 new LCT---');
    Fixture.Finish;
    Expect<string>(Fixture.Server.Requests).ToBe('GET /ok;GET /ok;');
  finally
    Gate.Free;
    Fixture.Free;
  end;
end;

procedure THTTPClientTests.TestHTTP2StreamLimit;
var
  First, Second: THTTP2Connection;
  Fixture: THTTP2Fixture;
  IsOpener: Boolean;
  Origin: string;
  Pool: THTTPConnectionPool;
begin
  Fixture := THTTP2Fixture.Create(1);
  try
    Expect<string>(Fixture.Fetch('/ok')).ToBe('200 ok');
    Pool := Fixture.Policy.Connections as THTTPConnectionPool;
    Origin := Fixture.URL('');
    First := Pool.Share(Origin, 0, nil, IsOpener);
    Expect<Boolean>(Assigned(First)).ToBe(True);
    Second := Pool.Share(Origin, 0, nil, IsOpener);
    Expect<Boolean>(Assigned(Second)).ToBe(False);
    Expect<Boolean>(IsOpener).ToBe(True);
    Pool.Opened(Origin, False);
    Pool.EndUse(First);
    Second := Pool.Share(Origin, 0, nil, IsOpener);
    Expect<Boolean>(Second = First).ToBe(True);
    Pool.EndUse(Second);
  finally
    Fixture.Free;
  end;
end;

procedure THTTPClientTests.TestHTTP2RequestRefusedAfterItsAnswerBegan;
var
  Fixture: THTTP2Fixture;
begin
  Fixture := THTTP2Fixture.Create;
  try
    Expect<string>(Fixture.Fetch('/half', 'POST'))
      .ToBe('error: HTTP/2 stream reset by the server: REFUSED_STREAM');
    Expect<string>(Fixture.Finish).ToBe('1 POST /half;');
  finally
    Fixture.Free;
  end;
end;

type
  { Sends another request on the fixture's connection once the server has done
    AStepCount steps, as the address of that connection is checked for the
    next one. }
  TRequestBetweenSteps = class
  public
    Fixture: THTTP2Fixture;
    StepCount: Integer;
    Outcome: string;
    function Check(const AHost: string; const APort: Integer;
      const AResolvedAddress: string; out AReason: string): Boolean;
  end;

function TRequestBetweenSteps.Check(const AHost: string; const APort: Integer;
  const AResolvedAddress: string; out AReason: string): Boolean;
var
  Policy: THTTPRequestPolicy;
begin
  AReason := '';
  Result := True;
  if (AResolvedAddress = '') or (Outcome <> '') or
     (Fixture.Server.StepCount <> StepCount) then
    Exit;
  Policy := Fixture.Policy;
  Policy.HostCheck := nil;
  Outcome := RequestOutcome('GET', Fixture.URL('/ok'), nil, Policy);
end;

procedure THTTPClientTests.TestHTTP2RequestLostAndRefused;
var
  Between: TRequestBetweenSteps;
  Fixture: THTTP2Fixture;
begin
  { A refusal does not use up the one time a lost request is sent again. }
  Fixture := THTTP2Fixture.Create;
  try
    Fixture.Server.Steps := 'rl';
    Expect<string>(Fixture.Fetch('/ok')).ToBe('200 ok');
    Expect<string>(Fixture.Fetch('/steps')).ToBe('200 ok');
    Expect<string>(Fixture.Finish)
      .ToBe('2 GET /ok;GET /steps;GET /steps;GET /steps;');
  finally
    Fixture.Free;
  end;

  { It is one time, also when the second connection had answered as well. }
  Fixture := THTTP2Fixture.Create;
  Between := TRequestBetweenSteps.Create;
  try
    Fixture.Server.Steps := 'lrl';
    Between.Fixture := Fixture;
    Between.StepCount := 2;
    Expect<string>(Fixture.Fetch('/ok')).ToBe('200 ok');
    Fixture.Policy.HostCheck := Between.Check;
    Expect<string>(Copy(Fixture.Fetch('/steps'), 1, 6)).ToBe('error:');
    Expect<string>(Between.Outcome).ToBe('200 ok');
    Expect<string>(Fixture.Finish).ToBe(
      '2 GET /ok;GET /steps;GET /steps;GET /ok;GET /steps;');
  finally
    Between.Free;
    Fixture.Free;
  end;
end;

{ The server closes a connection that did not offer HTTP/2. }
procedure THTTPClientTests.TestHTTP2IsForSharedConnections;
var
  Fixture: THTTP2Fixture;
begin
  Fixture := THTTP2Fixture.Create;
  try
    Expect<string>(Copy(RequestOutcome('GET', Fixture.URL('/ok'), nil,
      DefaultHTTPPolicy), 1, 6)).ToBe('error:');
    Expect<string>(Fixture.Fetch('/ok')).ToBe('200 ok');
    Expect<string>(Fixture.Finish).ToBe('2 GET /ok;');
    Expect<Integer>(Fixture.Server.OfferCount).ToBe(1);
  finally
    Fixture.Free;
  end;
end;

type
  { Asks a pool for a connection to share. }
  TConcurrentShare = class(TThread)
  protected
    procedure Execute; override;
  public
    Pool: THTTPConnectionPool;
    Deadline: Int64;
    HasReturned, IsOpener: Boolean;
  end;

procedure TConcurrentShare.Execute;
begin
  Pool.Share('https://localhost', Deadline, nil, IsOpener);
  HasReturned := True;
end;

procedure THTTPClientTests.TestWaitingForAnotherConnection;
const
  WAIT_MILLISECONDS = 100;
  NANOSECONDS_PER_MILLISECOND = 1000000;
var
  IsOpener: Boolean;
  Pool: THTTPConnectionPool;

  { How a second request fares while the first one opens a connection. It
    waits when it has not returned within AMilliseconds. }
  function Outcome(const ADeadline: Int64; const AHasOwnConnections: Boolean;
    const AMilliseconds: Integer = WAIT_MILLISECONDS): string;
  var
    Limit: Int64;
    Waiting: TConcurrentShare;
  begin
    Pool.Share('https://localhost', 0, nil, IsOpener);
    Result := BoolToStr(IsOpener, 'opens', 'opens its own');
    Waiting := TConcurrentShare.Create(True);
    try
      Waiting.Pool := Pool;
      Waiting.Deadline := ADeadline;
      Waiting.Start;
      if ADeadline = 0 then
      begin
        Limit := GetNanoseconds +
          Int64(AMilliseconds) * NANOSECONDS_PER_MILLISECOND;
        while not Waiting.HasReturned and (GetNanoseconds < Limit) do
          Sleep(1);
        Result := Result + BoolToStr(Waiting.HasReturned, ', does not wait',
          ', waits');
        Pool.Opened('https://localhost', AHasOwnConnections);
        Waiting.WaitFor;
      end
      else
      begin
        Waiting.WaitFor;
        Pool.Opened('https://localhost', AHasOwnConnections);
      end;
      Result := Result + BoolToStr(Waiting.IsOpener, ', opens for others',
        ', opens its own');
    finally
      Waiting.Free;
    end;
  end;

begin
  Pool := THTTPConnectionPool.Create;
  try
    { the first one fails }
    Expect<string>(Outcome(0, False)).ToBe('opens, waits, opens its own');
    Expect<string>(Outcome(GetNanoseconds +
      WAIT_MILLISECONDS * NANOSECONDS_PER_MILLISECOND, False))
      .ToBe('opens, opens its own');
    { the first one's connection is its own, and so is each later one's }
    Expect<string>(Outcome(0, True)).ToBe('opens, waits, opens its own');
    Expect<string>(Outcome(0, True, TEST_TIMEOUT_MILLISECONDS))
      .ToBe('opens its own, does not wait, opens its own');
  finally
    Pool.Free;
  end;
end;

{$IFEND}

procedure THTTPClientTests.TestRejectsAmbiguousAuthority;
var
  Raised: Boolean;
begin
  Raised := False;
  try
    HTTPURLHost('http://allowed.example@127.0.0.1/');
  except
    on E: EHTTPError do
      Raised := True;
  end;
  Expect<Boolean>(Raised).ToBe(True);
end;

{ Valid IPv6 literals must survive bracket stripping unchanged — including a
  compressed loopback and a percent-encoded zone id (RFC 6874). Regression
  guard for the bracket-content plausibility check. }
procedure THTTPClientTests.TestAcceptsValidIPv6Literals;
begin
  Expect<string>(HTTPURLHost('http://[2001:db8::1]/')).ToBe('2001:db8::1');
  Expect<string>(HTTPURLHost('http://[::1]/')).ToBe('::1');
  Expect<string>(HTTPURLHost(
    'http://[fe80::1%25eth0]/')).ToBe('fe80::1%25eth0');
end;

{ A bracketed authority whose content is not a plausible IPv6 literal must
  raise, so a hostname like [allowed.example] can never masquerade as a valid
  host and slip past the invalid-URL reject+audit path. }
procedure THTTPClientTests.TestRejectsNonIPv6BracketedAuthority;

  function Rejects(const AURL: string): Boolean;
  begin
    Result := False;
    try
      HTTPURLHost(AURL);
    except
      on E: EHTTPError do
        Result := True;
    end;
  end;

begin
  Expect<Boolean>(Rejects('http://[allowed.example]/')).ToBe(True);
  Expect<Boolean>(Rejects('http://[example]/')).ToBe(True);
  Expect<Boolean>(Rejects('http://[]/')).ToBe(True);
  Expect<Boolean>(Rejects('http://[fe80::1%]/')).ToBe(True);
end;

{ A syntactically valid RFC 3986 scheme must parse even when it is not http(s):
  HTTPURLHost passes ARequireSupportedScheme=False, so a non-HTTP scheme like
  `file` or `custom+v1.0` canonicalizes to its host rather than being rejected. }
procedure THTTPClientTests.TestAcceptsValidSchemes;
begin
  Expect<string>(HTTPURLHost('http://allowed.example/')).ToBe('allowed.example');
  Expect<string>(HTTPURLHost(
    'https://allowed.example/')).ToBe('allowed.example');
  Expect<string>(HTTPURLHost('file://allowed.example/')).ToBe('allowed.example');
  Expect<string>(HTTPURLHost(
    'custom+v1.0://allowed.example/')).ToBe('allowed.example');
end;

{ A scheme that violates RFC 3986 syntax — empty, a non-letter first character,
  an illegal character, or absent entirely — must raise before host extraction,
  so a malformed URL can never leak a bare host past the fetch invalid-URL
  reject+audit path. }
procedure THTTPClientTests.TestRejectsMalformedScheme;

  function Rejects(const AURL: string): Boolean;
  begin
    Result := False;
    try
      HTTPURLHost(AURL);
    except
      on E: EHTTPError do
        Result := True;
    end;
  end;

begin
  Expect<Boolean>(Rejects('://allowed.example')).ToBe(True);
  Expect<Boolean>(Rejects('ht*tp://allowed.example')).ToBe(True);
  Expect<Boolean>(Rejects('1http://x')).ToBe(True);
  Expect<Boolean>(Rejects('allowed.example')).ToBe(True);
end;

procedure THTTPClientTests.TestRejectsRequestTargetControls;
var
  Raised: Boolean;
begin
  Raised := False;
  try
    HTTPURLHost('http://example.com/path' + #13 + #10 + 'Injected: yes');
  except
    on E: EHTTPError do
      Raised := True;
  end;
  Expect<Boolean>(Raised).ToBe(True);
end;

procedure THTTPClientTests.TestNormalizesRequestURL;
const
  TWICE_INPUTS: array[0..9] of string = ('http://a%2541/x',
    'http://EX%2541MPLE.test/', 'http://a%252e/', 'http://xn--a%2525/',
    'http://ex%41mple.test/', 'http://0x7f.1/a', 'http://[0:0::1]/',
    'HTTP://Example.COM/a/./b', 'http://caf%C3%A9/a/./b',
    'http://%CC%80x.test/');
var
  I: Integer;
begin
  Expect<string>(NormalizeHTTPRequestURL('HTTP://Example.COM/a/./b/../c?x=1#f'))
    .ToBe('http://example.com/a/c?x=1');
  Expect<string>(NormalizeHTTPRequestURL('http://h/a/%2e/%2E%2e/b'))
    .ToBe('http://h/b');
  // What the client's own checks decide stays as given.
  Expect<string>(NormalizeHTTPRequestURL('ftp://h/a/./b'))
    .ToBe('ftp://h/a/./b');
  Expect<string>(NormalizeHTTPRequestURL('http://h/a/./b' + #10 + 'x'))
    .ToBe('http://h/a/./b' + #10 + 'x');
  Expect<string>(NormalizeHTTPRequestURL('not a url')).ToBe('not a url');
  // Non-ASCII path and query code points are percent-encoded as UTF-8.
  Expect<string>(NormalizeHTTPRequestURL(
    'http://h/caf' + WideChar($00E9) + '/../x/' + WideChar($0100) +
    '?q=' + WideChar($00E9) + '#f')).ToBe('http://h/x/%C4%80?q=%C3%A9');
  // A non-ASCII domain takes its UTS #46 ToASCII form, as new URL() gives it.
  Expect<string>(NormalizeHTTPRequestURL('http://h' + WideChar($00E9) +
    '/a/./b')).ToBe('http://xn--h-bga/a/b');
  Expect<string>(NormalizeHTTPRequestURL('https://B' + WideChar($00DC) +
    'cher.example/')).ToBe('https://xn--bcher-kva.example/');
  // U+012F has the low byte of '/', and is still part of the host.
  Expect<string>(NormalizeHTTPRequestURL('http://h' + WideChar($012F) +
    'x/a/./b')).ToBe('http://xn--hx-bpa/a/b');
  // One ToASCII refuses, a label that starts with a combining mark, keeps its
  // code points for the client to refuse.
  Expect<string>(NormalizeHTTPRequestURL('http://' + WideChar($0300) +
    'x.test/a/./b')).ToBe('http://' + WideChar($0300) + 'x.test/a/b');
  // An IPv4 or IPv6 host is serialized as the URL Standard serializes it.
  Expect<string>(NormalizeHTTPRequestURL('http://0x7f.1/a'))
    .ToBe('http://127.0.0.1/a');
  Expect<string>(NormalizeHTTPRequestURL('http://[0:0::1]:8080/a'))
    .ToBe('http://[::1]:8080/a');
  // A host the parser refuses, such as one that percent-decodes to a
  // forbidden domain code point, stays as given.
  Expect<string>(NormalizeHTTPRequestURL('http://a%2541/x'))
    .ToBe('http://a%2541/x');
  Expect<string>(NormalizeHTTPRequestURL('http://EX%2541MPLE.test/'))
    .ToBe('http://EX%2541MPLE.test/');
  Expect<string>(NormalizeHTTPRequestURL('http://a%252e/'))
    .ToBe('http://a%252e/');
  Expect<string>(NormalizeHTTPRequestURL('http://xn--a%2525/'))
    .ToBe('http://xn--a%2525/');
  // So normalizing a second time changes nothing.
  for I := Low(TWICE_INPUTS) to High(TWICE_INPUTS) do
    Expect<string>(NormalizeHTTPRequestURL(NormalizeHTTPRequestURL(
      TWICE_INPUTS[I]))).ToBe(NormalizeHTTPRequestURL(TWICE_INPUTS[I]));
  Expect<string>(NormalizeHTTPRequestURL('http://ex%41mple.test/'))
    .ToBe('http://example.test/');
  // A percent-encoded non-ASCII host is decoded, then given its ASCII form.
  Expect<string>(NormalizeHTTPRequestURL('http://caf%C3%A9/a/./b'))
    .ToBe('http://xn--caf-dma/a/b');
  Expect<string>(NormalizeHTTPRequestURL('http://%CC%80x.test/'))
    .ToBe('http://' + WideChar($0300) + 'x.test/');
end;

procedure THTTPClientTests.TestHostRefusals;
begin
  Expect<string>(HTTPHostRefusal('')).ToBe('Failed to resolve host: (empty)');
  Expect<string>(HTTPHostRefusal('fe80::1%eth0'))
    .ToBe('Scoped IPv6 literals are not supported by HTTP');
  Expect<string>(HTTPHostRefusal('ex' + WideChar($00E4) + 'mple.test'))
    .ToBe('HTTP host contains a non-ASCII code unit at offset 2');
  // What it resolves, and an address it needs no lookup for.
  Expect<string>(HTTPHostRefusal('example.test')).ToBe('');
  Expect<string>(HTTPHostRefusal('localhost')).ToBe('');
  Expect<string>(HTTPHostRefusal('127.0.0.1')).ToBe('');
  Expect<string>(HTTPHostRefusal('::1')).ToBe('');
end;

procedure THTTPClientTests.TestResolvesRedirectLocation;
const
  BASE = 'http://h:81/dir/page?q=1';
var
  Raised: Boolean;
begin
  Expect<string>(ResolveHTTPRedirectURL(BASE, 'sibling'))
    .ToBe('http://h:81/dir/sibling');
  Expect<string>(ResolveHTTPRedirectURL(BASE, './sibling'))
    .ToBe('http://h:81/dir/sibling');
  Expect<string>(ResolveHTTPRedirectURL(BASE, '../up'))
    .ToBe('http://h:81/up');
  Expect<string>(ResolveHTTPRedirectURL(BASE, '/abs/./p'))
    .ToBe('http://h:81/abs/p');
  Expect<string>(ResolveHTTPRedirectURL(BASE, '//other/x'))
    .ToBe('http://other/x');
  Expect<string>(ResolveHTTPRedirectURL(BASE, '?k=v'))
    .ToBe('http://h:81/dir/page?k=v');
  Expect<string>(ResolveHTTPRedirectURL(BASE, 'https://o/a/../b#f'))
    .ToBe('https://o/b');
  // A header value's bytes: UTF-8 for e-acute.
  Expect<string>(ResolveHTTPRedirectURL(BASE, 'caf' + Chr($C3) + Chr($A9)))
    .ToBe('http://h:81/dir/caf%C3%A9');
  // A non-ASCII host takes its ToASCII form, so the next hop's net check
  // and the client see the name new URL() would.
  Expect<string>(ResolveHTTPRedirectURL(BASE,
    'http://caf' + Chr($C3) + Chr($A9) + '/x'))
    .ToBe('http://xn--caf-dma/x');
  // One ToASCII refuses keeps its code points for the client to refuse.
  Expect<string>(ResolveHTTPRedirectURL(BASE,
    'http://' + Chr($CC) + Chr($80) + 'x.test/x'))
    .ToBe('http://' + WideChar($0300) + 'x.test/x');
  Raised := False;
  try
    ResolveHTTPRedirectURL(BASE, 'http://');
  except
    on E: EHTTPError do
      Raised := True;
  end;
  Expect<Boolean>(Raised).ToBe(True);
end;

{$IFDEF UNIX}
function RedirectTestHeaders: THTTPHeaders;
begin
  SetLength(Result, 4);
  Result[0].Name := 'aUtHoRiZaTiOn';
  Result[0].Value := 'Bearer test-secret';
  Result[1].Name := 'cOoKiE';
  Result[1].Value := 'session=test-secret';
  Result[2].Name := 'pRoXy-AuThOrIzAtIoN';
  Result[2].Value := 'Basic test-secret';
  Result[3].Name := 'X-Trace';
  Result[3].Value := 'keep-me';
end;

procedure THTTPClientTests.TestSameOriginRedirectKeepsCredentials;
var
  Headers: THTTPHeaders;
  Response: THTTPResponse;
  Server: TCannedResponseServer;
  I: Integer;
  RequestHead: RawByteString;
begin
  Headers := RedirectTestHeaders;
  Server := TCannedResponseServer.Create([
    'HTTP/1.1 302 Found'#13#10'Location: /next'#13#10 +
      'Content-Length: 0'#13#10'Connection: close'#13#10#13#10,
    'HTTP/1.1 200 OK'#13#10'Content-Length: 0'#13#10 +
      'Connection: close'#13#10#13#10]);
  try
    Response := HTTPGet(Format('http://127.0.0.1:%d/start', [Server.Port]),
      Headers, nil, 5000);
    Server.WaitFor;
    Expect<Integer>(Response.StatusCode).ToBe(200);
    for I := 1 to 2 do
    begin
      RequestHead := Server.RequestHead(I);
      Expect<Boolean>(Pos('aUtHoRiZaTiOn: Bearer test-secret',
        RequestHead) > 0).ToBe(True);
      Expect<Boolean>(Pos('cOoKiE: session=test-secret',
        RequestHead) > 0).ToBe(True);
      Expect<Boolean>(Pos('pRoXy-AuThOrIzAtIoN: Basic test-secret',
        RequestHead) > 0).ToBe(True);
      Expect<Boolean>(Pos('X-Trace: keep-me', RequestHead) > 0).ToBe(True);
    end;
  finally
    Server.Free;
  end;
end;

{ a ByteString's code units U+0080 to U+00FF are the bytes $80 to $FF on the wire, not their UTF-8 encoding }
procedure THTTPClientTests.TestHeaderValuesAreSentOneBytePerCodeUnit;
var
  Headers: THTTPHeaders;
  Response: THTTPResponse;
  Server: TCannedResponseServer;
  RequestHead: RawByteString;
begin
  SetLength(Headers, 2);
  Headers[0].Name := 'X-B';
  Headers[0].Value := 'caf' + #$00E9 + ' ' + #$00FF;
  Headers[1].Name := 'X-Ascii';
  Headers[1].Value := 'plain';
  Server := TCannedResponseServer.Create([
    'HTTP/1.1 200 OK'#13#10'Content-Length: 0'#13#10 +
      'Connection: close'#13#10#13#10]);
  try
    Response := HTTPGet(Format('http://127.0.0.1:%d/', [Server.Port]),
      Headers, nil, 5000);
    Server.WaitFor;
    Expect<Integer>(Response.StatusCode).ToBe(200);
    RequestHead := Server.RequestHead(1);
    Expect<Boolean>(Pos(RawByteString('X-B: caf'#$E9' '#$FF#13#10), RequestHead) > 0).ToBe(True);
    Expect<Boolean>(Pos(RawByteString(#$C3#$A9), RequestHead) > 0).ToBe(False);
    Expect<Boolean>(Pos(RawByteString('X-Ascii: plain'#13#10), RequestHead) > 0).ToBe(True);
  finally
    Server.Free;
  end;
end;

procedure THTTPClientTests.TestHeaderValueAboveU00FFIsRefused;
var
  Headers: THTTPHeaders;
  Message: string;
  Server: TCannedResponseServer;
begin
  SetLength(Headers, 1);
  Headers[0].Name := 'X-B';
  Headers[0].Value := #$0100;
  Message := '';
  Server := TCannedResponseServer.Create(['']);
  try
    try
      HTTPGet(Format('http://127.0.0.1:%d/', [Server.Port]), Headers, nil, 5000);
    except
      on E: EHTTPError do
        Message := E.Message;
    end;
    Server.WaitFor;
    Expect<string>(Message).ToBe('Invalid HTTP header value');
    // refused while the request is written: not a byte of it reaches the server
    Expect<Integer>(Length(Server.RequestHead(1))).ToBe(0);
  finally
    Server.Free;
  end;
end;

{ a name the client writes byte for byte, so a code unit above U+00FF would otherwise lose its high byte }
procedure THTTPClientTests.TestHeaderNameAboveU00FFIsRefused;
var
  Headers: THTTPHeaders;
  Message: string;
  Server: TCannedResponseServer;
begin
  SetLength(Headers, 1);
  Headers[0].Name := 'X-' + #$0100;
  Headers[0].Value := 'v';
  Message := '';
  Server := TCannedResponseServer.Create(['']);
  try
    try
      HTTPGet(Format('http://127.0.0.1:%d/', [Server.Port]), Headers, nil, 5000);
    except
      on E: EHTTPError do
        Message := E.Message;
    end;
    Server.WaitFor;
    Expect<string>(Message).ToBe('Invalid HTTP header name');
    Expect<Integer>(Length(Server.RequestHead(1))).ToBe(0);
  finally
    Server.Free;
  end;
end;

procedure THTTPClientTests.TestCrossOriginRedirectDropsCredentials;
var
  Headers: THTTPHeaders;
  Response: THTTPResponse;
  Source, Target: TCannedResponseServer;
  RequestHead: RawByteString;
begin
  Headers := RedirectTestHeaders;
  Target := TCannedResponseServer.Create([
    'HTTP/1.1 200 OK'#13#10'Content-Length: 0'#13#10 +
      'Connection: close'#13#10#13#10]);
  Source := TCannedResponseServer.Create([
    'HTTP/1.1 302 Found'#13#10'Location: http://127.0.0.1:' +
      RawByteString(IntToStr(Target.Port)) + '/next'#13#10 +
      'Content-Length: 0'#13#10'Connection: close'#13#10#13#10]);
  try
    Response := HTTPGet(Format('http://127.0.0.1:%d/start', [Source.Port]),
      Headers, nil, 5000);
    Source.WaitFor;
    Target.WaitFor;
    Expect<Integer>(Response.StatusCode).ToBe(200);
    RequestHead := Source.RequestHead(1);
    Expect<Boolean>(Pos('aUtHoRiZaTiOn: Bearer test-secret',
      RequestHead) > 0).ToBe(True);
    Expect<Boolean>(Pos('cOoKiE: session=test-secret',
      RequestHead) > 0).ToBe(True);
    Expect<Boolean>(Pos('pRoXy-AuThOrIzAtIoN: Basic test-secret',
      RequestHead) > 0).ToBe(True);
    RequestHead := Target.RequestHead(1);
    Expect<Boolean>(Pos('aUtHoRiZaTiOn:', RequestHead) > 0).ToBe(False);
    Expect<Boolean>(Pos('cOoKiE:', RequestHead) > 0).ToBe(False);
    Expect<Boolean>(Pos('pRoXy-AuThOrIzAtIoN:', RequestHead) > 0).ToBe(False);
    Expect<Boolean>(Pos('X-Trace: keep-me', RequestHead) > 0).ToBe(True);
  finally
    Source.Free;
    Target.Free;
  end;
end;

procedure THTTPClientTests.TestReturnToOriginDoesNotRestoreCredentials;
var
  Headers: THTTPHeaders;
  Response: THTTPResponse;
  Server: TCannedResponseServer;
  I: Integer;
  RequestHead: RawByteString;
begin
  Headers := RedirectTestHeaders;
  Server := TCannedResponseServer.Create([
    'HTTP/1.1 302 Found'#13#10 +
      'Location: http://localhost:{port}/middle'#13#10 +
      'Content-Length: 0'#13#10'Connection: close'#13#10#13#10,
    'HTTP/1.1 302 Found'#13#10 +
      'Location: http://127.0.0.1:{port}/return'#13#10 +
      'Content-Length: 0'#13#10'Connection: close'#13#10#13#10,
    'HTTP/1.1 200 OK'#13#10'Content-Length: 0'#13#10 +
      'Connection: close'#13#10#13#10]);
  try
    Response := HTTPGet(Format('http://127.0.0.1:%d/start', [Server.Port]),
      Headers, nil, 5000);
    Server.WaitFor;
    Expect<Integer>(Response.StatusCode).ToBe(200);
    RequestHead := Server.RequestHead(1);
    Expect<Boolean>(Pos('aUtHoRiZaTiOn: Bearer test-secret',
      RequestHead) > 0).ToBe(True);
    for I := 2 to 3 do
    begin
      RequestHead := Server.RequestHead(I);
      Expect<Boolean>(Pos('aUtHoRiZaTiOn:', RequestHead) > 0).ToBe(False);
      Expect<Boolean>(Pos('cOoKiE:', RequestHead) > 0).ToBe(False);
      Expect<Boolean>(Pos('pRoXy-AuThOrIzAtIoN:', RequestHead) > 0).ToBe(False);
      Expect<Boolean>(Pos('X-Trace: keep-me', RequestHead) > 0).ToBe(True);
    end;
  finally
    Server.Free;
  end;
end;
{$ENDIF}

{$IFDEF UNIX}
const
  REDIRECT_TO_NEXT = 'HTTP/1.1 302 Found'#13#10'Location: /next'#13#10 +
    'Content-Length: 5'#13#10'Connection: close'#13#10#13#10'moved';
  FINAL_OK = 'HTTP/1.1 200 OK'#13#10'Content-Length: 4'#13#10 +
    'Connection: close'#13#10#13#10'done';

function RedirectPolicy(const AMode: THTTPRedirectMode): THTTPRequestPolicy;
begin
  Result := DefaultHTTPPolicy;
  Result.RedirectMode := AMode;
end;

{ Fetches /start from AServer under APolicy: the response's status, then
  '|' and the final URL's path, or 'error: ' and the client's message. }
function FetchStart(const AServer: TCannedResponseServer;
  const APolicy: THTTPRequestPolicy; out AResponse: THTTPResponse): string;
var
  Headers: THTTPHeaders;
  Base: string;
begin
  SetLength(Headers, 0);
  AResponse := Default(THTTPResponse);
  Base := Format('http://127.0.0.1:%d', [AServer.Port]);
  try
    AResponse := HTTPGet(Base + '/start', Headers, nil, 5000, APolicy);
    Result := IntToStr(AResponse.StatusCode) + '|' +
      Copy(AResponse.FinalURL, Length(Base) + 1, MaxInt);
  except
    on E: EHTTPError do
      Result := 'error: ' + E.Message;
  end;
end;

{ A chain of AHops redirects, each to the next path, then a 200. }
function RedirectChain(const AHops: Integer;
  const AFinal: Boolean): TStringArray;
var
  I: Integer;
begin
  SetLength(Result, AHops + Ord(AFinal));
  for I := 0 to AHops - 1 do
    Result[I] := 'HTTP/1.1 307 Temporary Redirect'#13#10 +
      'Location: /hop' + IntToStr(I + 1) + #13#10 +
      'Content-Length: 0'#13#10'Connection: close'#13#10#13#10;
  if AFinal then
    Result[AHops] := FINAL_OK;
end;

function CannedServer(const AResponses: TStringArray): TCannedResponseServer;
var
  Raw: array of RawByteString;
  I: Integer;
begin
  SetLength(Raw, Length(AResponses));
  for I := 0 to High(AResponses) do
    Raw[I] := RawByteString(AResponses[I]);
  Result := TCannedResponseServer.Create(Raw);
end;

{ WHATWG Fetch, HTTP fetch: under "manual" a redirect status is the answer.
  Its status, Location and body reach the caller, nothing follows it, and
  the response was not redirected. }
procedure THTTPClientTests.TestManualRedirectModeAnswersWithTheRedirect;
var
  Response: THTTPResponse;
  Server: TCannedResponseServer;
begin
  Server := TCannedResponseServer.Create([REDIRECT_TO_NEXT]);
  try
    Expect<string>(FetchStart(Server, RedirectPolicy(hrmManual), Response))
      .ToBe('302|/start');
    Server.WaitFor;
    Expect<Boolean>(Response.Redirected).ToBe(False);
    Expect<string>(FindHeader(Response.Headers, 'location')).ToBe('/next');
    Expect<Integer>(Length(Response.Body)).ToBe(5);
  finally
    Server.Free;
  end;
end;

{ Under "error" any redirect status is a network error, one without a
  Location included, before a second request is made. }
procedure THTTPClientTests.TestErrorRedirectModeRefusesAnyRedirect;
const
  REFUSED = 'error: redirect refused: the request''s redirect mode is "error"';
var
  Response: THTTPResponse;
  Server: TCannedResponseServer;
begin
  Server := TCannedResponseServer.Create([REDIRECT_TO_NEXT]);
  try
    Expect<string>(FetchStart(Server, RedirectPolicy(hrmError), Response))
      .ToBe(REFUSED);
    Server.WaitFor;
  finally
    Server.Free;
  end;
  Server := TCannedResponseServer.Create([
    'HTTP/1.1 301 Moved Permanently'#13#10'Content-Length: 0'#13#10 +
      'Connection: close'#13#10#13#10]);
  try
    Expect<string>(FetchStart(Server, RedirectPolicy(hrmError), Response))
      .ToBe(REFUSED);
    Server.WaitFor;
  finally
    Server.Free;
  end;
  { Refused from its status line and headers: a body cut short (or one a
    server never finishes) is never waited for. }
  Server := TCannedResponseServer.Create([
    'HTTP/1.1 307 Temporary Redirect'#13#10'Location: /next'#13#10 +
      'Content-Length: 1000'#13#10'Connection: close'#13#10#13#10'part']);
  try
    Expect<string>(FetchStart(Server, RedirectPolicy(hrmError), Response))
      .ToBe(REFUSED);
    Server.WaitFor;
  finally
    Server.Free;
  end;
  // A response that is not a redirect is answered as usual.
  Server := TCannedResponseServer.Create([FINAL_OK]);
  try
    Expect<string>(FetchStart(Server, RedirectPolicy(hrmError), Response))
      .ToBe('200|/start');
    Server.WaitFor;
  finally
    Server.Free;
  end;
end;

{ A Location naming a non-ASCII host, its UTF-8 bytes as the header carries
  them: the hop's name check sees the host's UTS #46 ToASCII form, the name
  the hop would look up. }
procedure THTTPClientTests.TestRedirectToNonASCIIHostChecksItsASCIIForm;
var
  Gate: THopGate;
  Policy: THTTPRequestPolicy;
  Response: THTTPResponse;
  Server: TCannedResponseServer;
  Redirect: RawByteString;
  Marker: Integer;
begin
  { the two bytes are put in place, not concatenated: a concatenation can
    convert them through the system code page, whose UTF-8 they are not }
  Redirect := 'HTTP/1.1 307 Temporary Redirect'#13#10 +
    'Location: http://b__cher.example/x'#13#10 +
    'Content-Length: 0'#13#10'Connection: close'#13#10#13#10;
  Marker := Pos('__', Redirect);
  Redirect[Marker] := AnsiChar($C3);
  Redirect[Marker + 1] := AnsiChar($BC);
  Gate := THopGate.Create;
  try
    Gate.DenyNameCheck := 2;
    Server := TCannedResponseServer.Create([Redirect]);
    try
      Policy := DefaultHTTPPolicy;
      Policy.HostCheck := Gate.Check;
      Expect<Boolean>(Pos('error: ', FetchStart(Server, Policy, Response)) = 1)
        .ToBe(True);
      Server.WaitFor;
      Expect<string>(Gate.CheckedNames)
        .ToBe('127.0.0.1;xn--bcher-kva.example;');
    finally
      Server.Free;
    end;
  finally
    Gate.Free;
  end;
end;

{ HTTP-redirect fetch fails only once the redirect count is 20: twenty
  redirects reach the final response. }
procedure THTTPClientTests.TestTwentyRedirectsAreFollowed;
var
  Response: THTTPResponse;
  Server: TCannedResponseServer;
begin
  Server := CannedServer(RedirectChain(20, True));
  try
    Expect<string>(FetchStart(Server, DefaultHTTPPolicy, Response))
      .ToBe('200|/hop20');
    Server.WaitFor;
    Expect<Boolean>(Response.Redirected).ToBe(True);
  finally
    Server.Free;
  end;
end;

{ The twenty-first redirect is a network error, not a 3xx answer. }
procedure THTTPClientTests.TestTwentyFirstRedirectIsANetworkError;
var
  Response: THTTPResponse;
  Server: TCannedResponseServer;
begin
  Server := CannedServer(RedirectChain(21, False));
  try
    Expect<string>(FetchStart(Server, DefaultHTTPPolicy, Response))
      .ToBe('error: redirect limit exceeded: more than 20 redirects');
    Server.WaitFor;
    { The twenty-first request was the twentieth redirect's target, and the
      error is the limit's, not the timeout a twenty-second request to the
      canned server would end in. }
    Expect<Boolean>(Pos('GET /hop20 ', Server.RequestHead(21)) = 1)
      .ToBe(True);
  finally
    Server.Free;
  end;
end;

{ WHATWG Fetch: a redirect status is 301, 302, 303, 307 or 308. Any other
  status with a Location, 300 and 306 included, is the answer. }
procedure THTTPClientTests.TestOnlyRedirectStatusesAreFollowed;
const
  STATUSES: array[0..2] of Integer = (300, 304, 306);
var
  Response: THTTPResponse;
  Server: TCannedResponseServer;
  I: Integer;
begin
  for I := 0 to High(STATUSES) do
  begin
    Server := TCannedResponseServer.Create([
      RawByteString('HTTP/1.1 ' + IntToStr(STATUSES[I]) + ' Other'#13#10 +
        'Location: /next'#13#10'Content-Length: 0'#13#10 +
        'Connection: close'#13#10#13#10)]);
    try
      Expect<string>(FetchStart(Server, DefaultHTTPPolicy, Response))
        .ToBe(IntToStr(STATUSES[I]) + '|/start');
      Server.WaitFor;
    finally
      Server.Free;
    end;
  end;
end;

procedure THTTPClientTests.TestRedirectStatusesAreFollowed;
const
  STATUSES: array[0..4] of Integer = (301, 302, 303, 307, 308);
var
  Response: THTTPResponse;
  Server: TCannedResponseServer;
  I: Integer;
begin
  for I := 0 to High(STATUSES) do
  begin
    Server := TCannedResponseServer.Create([
      RawByteString('HTTP/1.1 ' + IntToStr(STATUSES[I]) + ' Moved'#13#10 +
        'Location: /next'#13#10'Content-Length: 0'#13#10 +
        'Connection: close'#13#10#13#10), FINAL_OK]);
    try
      Expect<string>(FetchStart(Server, DefaultHTTPPolicy, Response))
        .ToBe('200|/next');
      Server.WaitFor;
      Expect<Boolean>(Response.Redirected).ToBe(True);
    finally
      Server.Free;
    end;
  end;
end;

{ HTTP-redirect fetch: a Location header that is present but empty parses
  to the response's URL, so the request is made again there; only a missing
  Location answers with the redirect response. }
procedure THTTPClientTests.TestEmptyLocationIsFollowed;
var
  Response: THTTPResponse;
  Server: TCannedResponseServer;
begin
  Server := TCannedResponseServer.Create([
    'HTTP/1.1 302 Found'#13#10'Location:'#13#10'Content-Length: 0'#13#10 +
      'Connection: close'#13#10#13#10, FINAL_OK]);
  try
    Expect<string>(FetchStart(Server, DefaultHTTPPolicy, Response))
      .ToBe('200|/start');
    Server.WaitFor;
    Expect<Boolean>(Response.Redirected).ToBe(True);
    Expect<Boolean>(Pos('GET /start ', Server.RequestHead(2)) = 1).ToBe(True);
  finally
    Server.Free;
  end;
end;

{ WHATWG Fetch, HTTP-redirect fetch: a 303 changes the method to GET only
  when it is neither GET nor HEAD. }
procedure THTTPClientTests.TestSeeOtherKeepsHead;
var
  Headers: THTTPHeaders;
  Response: THTTPResponse;
  Server: TCannedResponseServer;
begin
  SetLength(Headers, 0);
  Server := TCannedResponseServer.Create([
    'HTTP/1.1 303 See Other'#13#10'Location: /next'#13#10 +
      'Content-Length: 0'#13#10'Connection: close'#13#10#13#10,
    'HTTP/1.1 200 OK'#13#10'Content-Length: 4'#13#10 +
      'Connection: close'#13#10#13#10]);
  try
    Response := HTTPHead(Format('http://127.0.0.1:%d/start', [Server.Port]),
      Headers, nil, 5000);
    Server.WaitFor;
    Expect<Integer>(Response.StatusCode).ToBe(200);
    Expect<Boolean>(Pos('HEAD /next ', Server.RequestHead(2)) = 1).ToBe(True);
  finally
    Server.Free;
  end;
end;

const
  CODED_TEXT = 'decoded';
  CODED_TEXT_GZIP = '1f8b08000000000000034b494dce4f494d0100f69af01a07000000';
  CODED_TEXT_ZLIB = '789c4b494dce4f494d01000b2602c9';
  CODED_TEXT_BROTLI = '0b03806465636f64656403';
  { CODED_TEXT_GZIP, coded again as Brotli }
  CODED_TEXT_GZIP_BROTLI =
    '0b0d801f8b08000000000000034b494dce4f494d0100f69af01a0700000003';

function BytesFromHex(const AHex: string): RawByteString;
var
  I: Integer;
begin
  Result := '';
  SetLength(Result, Length(AHex) div 2);
  for I := 1 to Length(Result) do
    Result[I] := AnsiChar(StrToInt('$' + Copy(AHex, I * 2 - 1, 2)));
end;

{ AHead is converted as it runs: a literal cast to RawByteString has a code
  page of its own, for which the concatenation would convert ABody. }
function RawResponse(const AHead: string;
  const ABody: RawByteString): RawByteString;
begin
  Result := RawByteString(AHead) + ABody;
end;

{ A 200 with ACoding's Content-Encoding and the bytes ABodyHex writes. }
function CodedResponse(const ACoding, ABodyHex: string): RawByteString;
var
  Body: RawByteString;
begin
  Body := BytesFromHex(ABodyHex);
  Result := RawResponse(Format('HTTP/1.1 200 OK'#13#10 +
    'Content-Encoding: %s'#13#10'Content-Length: %d'#13#10 +
    'Connection: close'#13#10#13#10, [ACoding, Length(Body)]), Body);
end;

procedure THTTPClientTests.TestResponseBodyIsDecoded;
var
  Response: THTTPResponse;
  Server: TCannedResponseServer;
begin
  Expect<string>(FetchCanned(CodedResponse('gzip', CODED_TEXT_GZIP)))
    .ToBe(CODED_TEXT);
  Expect<string>(FetchCanned(CodedResponse('deflate', CODED_TEXT_ZLIB)))
    .ToBe(CODED_TEXT);
  Expect<string>(FetchCanned(CodedResponse('br', CODED_TEXT_BROTLI)))
    .ToBe(CODED_TEXT);
  Expect<string>(FetchCanned(CodedResponse('zstd', '6b657074')))
    .ToBe('kept');
  { a list in two fields }
  Expect<string>(FetchCanned(CodedResponse(
    'gzip'#13#10'content-encoding: br', CODED_TEXT_GZIP_BROTLI)))
    .ToBe(CODED_TEXT);
  { in chunks of 10, 10 and 7 bytes }
  Expect<string>(FetchCanned(RawResponse(
    'HTTP/1.1 200 OK'#13#10'Content-Encoding: gzip'#13#10 +
    'Transfer-Encoding: chunked'#13#10#13#10, BytesFromHex(
    '610d0a' + Copy(CODED_TEXT_GZIP, 1, 20) + '0d0a' +
    '610d0a' + Copy(CODED_TEXT_GZIP, 21, 20) + '0d0a' +
    '370d0a' + Copy(CODED_TEXT_GZIP, 41, 14) + '0d0a' + '300d0a0d0a'))))
    .ToBe(CODED_TEXT);
  { a 205 has no body to decode }
  Expect<string>(FetchCanned(RawByteString(
    'HTTP/1.1 205 Reset Content'#13#10'Content-Encoding: gzip'#13#10 +
    'Content-Length: 4'#13#10#13#10'kept'))).ToBe('kept');

  Server := TCannedResponseServer.Create([
    CodedResponse('gzip', CODED_TEXT_GZIP), CodedResponse('gzip', '')]);
  try
    Response := HTTPGet(Format('http://127.0.0.1:%d/', [Server.Port]), nil,
      nil, 5000);
    Expect<string>(FindHeader(Response.Headers, 'content-encoding'))
      .ToBe('gzip');
    Expect<string>(FindHeader(Response.Headers, 'content-length'))
      .ToBe(IntToStr(Length(CODED_TEXT_GZIP) div 2));
    // a HEAD's answer names the coding of a body it does not carry
    Response := HTTPHead(Format('http://127.0.0.1:%d/', [Server.Port]), nil,
      nil, 5000);
    Expect<Integer>(Response.StatusCode).ToBe(200);
    Expect<Integer>(Length(Response.Body)).ToBe(0);
    Server.WaitFor;
  finally
    Server.Free;
  end;
end;

procedure THTTPClientTests.TestUndecodableBodyIsAnError;
begin
  Expect<string>(FetchCanned(CodedResponse('gzip', '706c61696e20746578742c206e6f7420677a6970')))
    .ToBe('error: HTTP response body could not be decoded: ' +
      'the gzip header is malformed');
  Expect<string>(FetchCanned(CodedResponse('br',
    Copy(CODED_TEXT_BROTLI, 1, Length(CODED_TEXT_BROTLI) - 2))))
    .ToBe('error: HTTP response body could not be decoded: ' +
      'the data ends too early');
end;

procedure THTTPClientTests.TestDecodedBodyKeepsTheResponseLimit;
const
  LIMIT = 1000;
  { 100,000 zero bytes }
  ZEROS_BROTLI = '5b9f86817f02201e0b04b2fc0200';
var
  Policy: THTTPRequestPolicy;
  Response: THTTPResponse;
  Server: TCannedResponseServer;
begin
  Policy := DefaultHTTPPolicy;
  Policy.MaxResponseBytes := LIMIT;
  Server := TCannedResponseServer.Create([CodedResponse('br', ZEROS_BROTLI)]);
  try
    Expect<string>(FetchStart(Server, Policy, Response)).ToBe(
      Format('error: HTTP response body exceeds %d byte limit', [LIMIT]));
    Server.WaitFor;
  finally
    Server.Free;
  end;
end;

const
  { A few bytes that decode to nothing and take far longer than either test
    below lets them: 680,000 empty deflate blocks, each with Huffman tables of
    its own, compressed with Brotli. }
  EMPTY_BLOCKS_DEFLATE_BROTLI =
    '9bdd117af89f05e5961b2b823c61aa93bf8f206ff7d84c335994822cd4248845fe43' +
    'c2f54a6b2dbfbefafaab56929c183eecb304bd72a34107d14ef07cccc1afa12ed8ab0c';

procedure THTTPClientTests.TestDeadlineEndsTheDecoding;
var
  Outcome: string;
  Server: TCannedResponseServer;
begin
  Server := TCannedResponseServer.Create(
    [CodedResponse('deflate, br', EMPTY_BLOCKS_DEFLATE_BROTLI)]);
  try
    Outcome := 'decoded';
    try
      HTTPGet(Format('http://127.0.0.1:%d/', [Server.Port]), nil, nil, 50);
    except
      on E: EHTTPError do
        Outcome := E.Message;
    end;
    Server.WaitFor;
    Expect<string>(Outcome).ToBe('HTTP request timed out');
  finally
    Server.Free;
  end;
end;

type
  { Cancels a request a moment after Server has answered it. }
  TCancelThread = class(TThread)
  protected
    procedure Execute; override;
  public
    Cancellation: TNetworkCancellation;
    Server: TCannedResponseServer;
  end;

procedure TCancelThread.Execute;
const
  DELAY_MILLISECONDS = 50;
begin
  while not Server.Finished do
    Sleep(1);
  Sleep(DELAY_MILLISECONDS);
  Cancellation.Cancel;
end;

{ A cancel ends a body that is still being decoded, and the hop, whose
  response had arrived, is reported with it. }
procedure THTTPClientTests.TestCancelEndsTheDecoding;
var
  Canceller: TCancelThread;
  Log: TExchangeLog;
  Policy: THTTPRequestPolicy;
  Response: THTTPResponse;
  Server: TCannedResponseServer;
begin
  Log := TExchangeLog.Create;
  Canceller := TCancelThread.Create(True);
  Canceller.Cancellation := TNetworkCancellation.Create;
  Policy := DefaultHTTPPolicy;
  Policy.Cancellation := Canceller.Cancellation;
  Policy.OnExchange := Log.Add;
  Server := TCannedResponseServer.Create(
    [CodedResponse('deflate, br', EMPTY_BLOCKS_DEFLATE_BROTLI)]);
  Canceller.Server := Server;
  try
    Canceller.Start;
    Expect<string>(FetchStart(Server, Policy, Response))
      .ToBe('error: HTTP request cancelled');
    Server.WaitFor;
    Canceller.WaitFor;
    Expect<string>(Log.Summary).ToBe('GET 200 new LC-SWR');
    { the body had been read whole }
    Expect<Integer>(Log.Exchanges[0].ResponseBodyBytes)
      .ToBe(Length(EMPTY_BLOCKS_DEFLATE_BROTLI) div 2);
    Expect<string>(Log.Exchanges[0].Error).ToBe('HTTP request cancelled');
  finally
    Server.Free;
    Canceller.Cancellation.Release;
    Canceller.Free;
    Log.Free;
  end;
end;

procedure THTTPClientTests.TestAcceptEncoding;
var
  Server: TCannedResponseServer;
  URL: string;

  procedure Fetch(const AName, AValue: string);
  var
    Headers: THTTPHeaders;
  begin
    SetLength(Headers, 1);
    Headers[0].Name := AName;
    Headers[0].Value := AValue;
    HTTPGet(URL, Headers, nil, 5000);
  end;

begin
  Server := TCannedResponseServer.Create([FINAL_OK, FINAL_OK, FINAL_OK,
    RawByteString('HTTP/1.1 302 Found'#13#10'Location: /moved'#13#10 +
      'Content-Length: 0'#13#10'Connection: close'#13#10#13#10), FINAL_OK]);
  try
    URL := Format('http://127.0.0.1:%d/', [Server.Port]);
    Fetch('Accept', '*/*');
    Fetch('accept-encoding', 'br');
    Fetch('Range', 'bytes=0-3');
    { again after a redirect }
    Fetch('Range', 'bytes=0-3');
    Server.WaitFor;
    Expect<Boolean>(Pos('Accept-Encoding: gzip, deflate'#13#10,
      Server.RequestHead(1)) > 0).ToBe(True);
    Expect<Boolean>(Pos('Accept-Encoding:', Server.RequestHead(2)) = 0)
      .ToBe(True);
    Expect<Boolean>(Pos('accept-encoding: br'#13#10, Server.RequestHead(2)) > 0)
      .ToBe(True);
    Expect<Boolean>(Pos('Accept-Encoding: identity'#13#10,
      Server.RequestHead(3)) > 0).ToBe(True);
    Expect<Boolean>(Pos('Accept-Encoding: identity'#13#10,
      Server.RequestHead(5)) > 0).ToBe(True);
  finally
    Server.Free;
  end;
end;

procedure THTTPClientTests.TestPostSendsBodyAndContentLength;
var
  Headers: THTTPHeaders;
  Body: TBytes;
  Response: THTTPResponse;
  Server: TCannedResponseServer;
begin
  SetLength(Headers, 3);
  Headers[0].Name := 'Content-Type';
  Headers[0].Value := 'application/octet-stream';
  Headers[1].Name := 'Content-Length';
  Headers[1].Value := '999';
  Headers[2].Name := 'Transfer-Encoding';
  Headers[2].Value := 'chunked';
  Body := TBytes.Create($00, $41, $7F, $80, $FF);
  Server := TCannedResponseServer.Create([FINAL_OK, FINAL_OK]);
  try
    Response := HTTPPost(Format('http://127.0.0.1:%d/submit', [Server.Port]),
      Headers, Body, nil, 5000);
    Expect<Integer>(Response.StatusCode).ToBe(200);
    Response := HTTPPost(Format('http://127.0.0.1:%d/empty', [Server.Port]),
      nil, nil, nil, 5000);
    Expect<Integer>(Response.StatusCode).ToBe(200);
    Server.WaitFor;
    Expect<Boolean>(Pos('POST /submit HTTP/1.1', Server.RequestHead(1)) = 1)
      .ToBe(True);
    Expect<Boolean>(Pos('Content-Length: 5'#13#10, Server.RequestHead(1)) > 0)
      .ToBe(True);
    Expect<Boolean>(Pos('Content-Length: 999', Server.RequestHead(1)) = 0)
      .ToBe(True);
    Expect<Boolean>(Pos('Transfer-Encoding:', Server.RequestHead(1)) = 0)
      .ToBe(True);
    Expect<RawByteString>(Server.RequestBody(1)).ToBe(#0'A'#$7F#$80#$FF);
    Expect<Boolean>(Pos('POST /empty HTTP/1.1', Server.RequestHead(2)) = 1)
      .ToBe(True);
    Expect<Boolean>(Pos('Content-Length: 0'#13#10, Server.RequestHead(2)) > 0)
      .ToBe(True);
    Expect<RawByteString>(Server.RequestBody(2)).ToBe('');
  finally
    Server.Free;
  end;
end;

procedure THTTPClientTests.TestPostRedirectDropsBodyOn301_302_303;
const
  CODES: array[0..2] of Integer = (301, 302, 303);
var
  I: Integer;
  Headers: THTTPHeaders;
  Body: TBytes;
  Response: THTTPResponse;
  Server: TCannedResponseServer;
begin
  SetLength(Headers, 5);
  Headers[0].Name := 'Content-Type';
  Headers[0].Value := 'application/json';
  Headers[1].Name := 'Content-Encoding';
  Headers[1].Value := 'identity';
  Headers[2].Name := 'Content-Language';
  Headers[2].Value := 'en';
  Headers[3].Name := 'Content-Location';
  Headers[3].Value := '/orig';
  Headers[4].Name := 'X-Keep';
  Headers[4].Value := 'yes';
  Body := TEncoding.UTF8.GetBytes('{"a":1}');
  for I := 0 to High(CODES) do
  begin
    Server := TCannedResponseServer.Create([
      RawByteString(Format('HTTP/1.1 %d Redirect'#13#10'Location: /next'#13#10 +
        'Content-Length: 0'#13#10'Connection: close'#13#10#13#10, [CODES[I]])),
      FINAL_OK]);
    try
      Response := HTTPPost(Format('http://127.0.0.1:%d/start', [Server.Port]),
        Headers, Body, nil, 5000);
      Server.WaitFor;
      Expect<Integer>(Response.StatusCode).ToBe(200);
      Expect<Boolean>(Response.Redirected).ToBe(True);
      Expect<Boolean>(Pos('GET /next HTTP/1.1', Server.RequestHead(2)) = 1)
        .ToBe(True);
      Expect<RawByteString>(Server.RequestBody(2)).ToBe('');
      Expect<Boolean>(Pos('Content-Length:', Server.RequestHead(2)) = 0)
        .ToBe(True);
      Expect<Boolean>(Pos('Content-Type:', Server.RequestHead(2)) = 0)
        .ToBe(True);
      Expect<Boolean>(Pos('Content-Encoding:', Server.RequestHead(2)) = 0)
        .ToBe(True);
      Expect<Boolean>(Pos('Content-Language:', Server.RequestHead(2)) = 0)
        .ToBe(True);
      Expect<Boolean>(Pos('Content-Location:', Server.RequestHead(2)) = 0)
        .ToBe(True);
      Expect<Boolean>(Pos('X-Keep: yes'#13#10, Server.RequestHead(2)) > 0)
        .ToBe(True);
    finally
      Server.Free;
    end;
  end;
end;

procedure THTTPClientTests.TestPostRedirectPreservesBodyOn307_308;
const
  CODES: array[0..1] of Integer = (307, 308);
var
  I: Integer;
  Headers: THTTPHeaders;
  Body: TBytes;
  Response: THTTPResponse;
  Server: TCannedResponseServer;
begin
  SetLength(Headers, 2);
  Headers[0].Name := 'Content-Type';
  Headers[0].Value := 'application/json';
  Headers[1].Name := 'X-Keep';
  Headers[1].Value := 'yes';
  Body := TEncoding.UTF8.GetBytes('{"a":1}');
  for I := 0 to High(CODES) do
  begin
    Server := TCannedResponseServer.Create([
      RawByteString(Format('HTTP/1.1 %d Redirect'#13#10'Location: /next'#13#10 +
        'Content-Length: 0'#13#10#13#10, [CODES[I]])),
      FINAL_OK]);
    try
      Response := HTTPPost(Format('http://127.0.0.1:%d/start', [Server.Port]),
        Headers, Body, nil, 5000);
      Server.WaitFor;
      Expect<Integer>(Response.StatusCode).ToBe(200);
      Expect<Boolean>(Response.Redirected).ToBe(True);
      Expect<Boolean>(Pos('POST /next HTTP/1.1', Server.RequestHead(2)) = 1)
        .ToBe(True);
      Expect<Boolean>(Pos('Content-Type: application/json'#13#10,
        Server.RequestHead(2)) > 0).ToBe(True);
      Expect<Boolean>(Pos('Content-Length: 7'#13#10, Server.RequestHead(2)) > 0)
        .ToBe(True);
      Expect<RawByteString>(Server.RequestBody(2)).ToBe('{"a":1}');
    finally
      Server.Free;
    end;
  end;
end;

procedure THTTPClientTests.TestPutPatchDeleteOptionsFraming;
const
  METHODS: array[0..3] of string = ('PUT', 'PATCH', 'DELETE', 'OPTIONS');
var
  Method: string;
  Response: THTTPResponse;
  Server: TCannedResponseServer;
begin
  for Method in METHODS do
  begin
    Server := TCannedResponseServer.Create([FINAL_OK, FINAL_OK]);
    try
      Response := HTTPRequest(Method,
        Format('http://127.0.0.1:%d/item', [Server.Port]), nil,
        TBytes.Create($00, $FF), nil, 5000, DefaultHTTPPolicy);
      Expect<Integer>(Response.StatusCode).ToBe(200);
      HTTPRequest(Method, Format('http://127.0.0.1:%d/empty', [Server.Port]),
        nil, nil, nil, 5000, DefaultHTTPPolicy);
      Server.WaitFor;
      Expect<Boolean>(Pos(RawByteString(Method + ' /item HTTP/1.1'),
        Server.RequestHead(1)) = 1).ToBe(True);
      Expect<Boolean>(Pos('Content-Length: 2'#13#10,
        Server.RequestHead(1)) > 0).ToBe(True);
      Expect<RawByteString>(Server.RequestBody(1)).ToBe(#0#$FF);
      { RFC 9110 section 8.6 }
      Expect<Boolean>(Pos('Content-Length: 0'#13#10,
        Server.RequestHead(2)) > 0).ToBe((Method = 'PUT') or (Method = 'PATCH'));
      Expect<Boolean>(Pos('Content-Length:', Server.RequestHead(2)) > 0)
        .ToBe((Method = 'PUT') or (Method = 'PATCH'));
    finally
      Server.Free;
    end;
  end;
end;

{ WHATWG Fetch, HTTP-redirect fetch: 301 and 302 change only a POST. }
procedure THTTPClientTests.TestPutPatchDeleteOptionsRedirects;
const
  METHODS: array[0..3] of string = ('PUT', 'PATCH', 'DELETE', 'OPTIONS');
  CODES: array[0..4] of Integer = (301, 302, 303, 307, 308);
var
  Code: Integer;
  Headers: THTTPHeaders;
  Method, Sent: string;
  Response: THTTPResponse;
  Server: TCannedResponseServer;
begin
  SetLength(Headers, 1);
  Headers[0].Name := 'Content-Type';
  Headers[0].Value := 'application/json';
  for Method in METHODS do
    for Code in CODES do
    begin
      Server := TCannedResponseServer.Create([
        RawByteString(Format('HTTP/1.1 %d Redirect'#13#10'Location: /next' +
          #13#10'Content-Length: 0'#13#10#13#10, [Code])), FINAL_OK]);
      try
        Response := HTTPRequest(Method,
          Format('http://127.0.0.1:%d/start', [Server.Port]), Headers,
          TEncoding.UTF8.GetBytes('{"a":1}'), nil, 5000, DefaultHTTPPolicy);
        Server.WaitFor;
        Expect<Integer>(Response.StatusCode).ToBe(200);
        if Code = 303 then
          Sent := 'GET'
        else
          Sent := Method;
        Expect<Boolean>(Pos(RawByteString(Sent + ' /next HTTP/1.1'),
          Server.RequestHead(2)) = 1).ToBe(True);
        Expect<Boolean>(Pos('Content-Type:', Server.RequestHead(2)) > 0)
          .ToBe(Code <> 303);
        if Code = 303 then
          Expect<RawByteString>(Server.RequestBody(2)).ToBe('')
        else
          Expect<RawByteString>(Server.RequestBody(2)).ToBe('{"a":1}');
      finally
        Server.Free;
      end;
    end;
end;

procedure THTTPClientTests.TestRequestRefusesOtherMethods;
var
  Method: string;
  Refused: Boolean;
begin
  for Method in ['', 'options', 'TRACE', 'put', 'GET / HTTP/1.1'#13#10'X: y'] do
  begin
    Refused := False;
    try
      HTTPRequest(Method, 'http://127.0.0.1:1/', nil, nil, nil, 1000,
        DefaultHTTPPolicy);
    except
      on E: EHTTPError do
        Refused := E.Message = 'Unsupported HTTP method';
    end;
    Expect<Boolean>(Refused).ToBe(True);
  end;
end;
{$ENDIF}

{$IFDEF UNIX}
type
  { Serves its canned answers in order, several on one connection: it reads
    the next request on the same connection until the client closes it, then
    accepts another. A marker at the start of an answer ends its connection
    once the answer is sent: the close marker closes it without saying so,
    and the reset marker resets it when the client asks (RequestReset). The
    part of an answer after the late marker is sent LateMilliseconds after
    the rest. An empty answer sends nothing.
    Counts the connections it accepted and the answers it sent.
    TCannedResponseServer instead takes one request per connection and
    records each request. }
  TKeepAliveServer = class(TResettableServer)
  private
    FListener: cint;
    FGivenUp: Boolean;
    FResponses: array of RawByteString;
  protected
    procedure Execute; override;
  public
    Port: Word;
    Connections: Integer;
    Served: Integer;
    { The parts after a late marker it sent, and the connections it closed. }
    LateParts: Integer;
    Closes: Integer;
    { 20 unless set. }
    LateMilliseconds: Integer;
    { Serves on an ephemeral 127.0.0.1 port. }
    constructor Create(const AResponses: array of RawByteString); overload;
    { Serves on AListener, a listening socket on APort, which it takes over:
      AListener is -1 once this constructor runs, and the server closes the
      socket when freed, also when this constructor raises. }
    constructor Create(const AResponses: array of RawByteString;
      var AListener: cint; const APort: Word); overload;
    destructor Destroy; override;
  end;

constructor TKeepAliveServer.Create(
  const AResponses: array of RawByteString);
var
  Listener: cint;
begin
  FListener := -1;
  Listener := CreateLoopbackListener(Port);
  Create(AResponses, Listener, Port);
end;

constructor TKeepAliveServer.Create(const AResponses: array of RawByteString;
  var AListener: cint; const APort: Word);
var
  I: Integer;
begin
  FListener := AListener;
  AListener := -1;
  Port := APort;
  LateMilliseconds := 20;
  SetLength(FResponses, Length(AResponses));
  for I := 0 to High(AResponses) do
    FResponses[I] := AResponses[I];
  inherited Create;
end;

destructor TKeepAliveServer.Destroy;
begin
  { it may still wait for a connection no test makes }
  FGivenUp := True;
  inherited Destroy;
  CloseListener(FListener);
end;

procedure TKeepAliveServer.Execute;

  function TakeMarker(var AReply: RawByteString;
    const AMarker: RawByteString): Boolean;
  begin
    Result := Copy(AReply, 1, Length(AMarker)) = AMarker;
    if Result then
      Delete(AReply, 1, Length(AMarker));
  end;

var
  Connection: cint;
  Head, Reply, Late: RawByteString;
  CloseAfter, ResetAfter: Boolean;
begin
  try
    while Served <= High(FResponses) do
    begin
      Connection := AcceptWithin(FListener, @FGivenUp);
      if Connection < 0 then
        Exit;
      Inc(Connections);
      try
        while Served <= High(FResponses) do
        begin
          Head := ReceiveRequestHead(Connection);
          if Head = '' then
            Break;
          Reply := FResponses[Served];
          Inc(Served);
          CloseAfter := TakeMarker(Reply, '{close}');
          ResetAfter := TakeMarker(Reply, '{reset}');
          if Pos('{port}', Reply) > 0 then
            Reply := RawByteString(StringReplace(string(Reply),
              '{port}', IntToStr(Port), [rfReplaceAll]));
          { The part after a late marker follows later, in a segment of its
            own. }
          Late := '';
          if Pos('{late}', Reply) > 0 then
          begin
            Late := Copy(Reply, Pos('{late}', Reply) + 6, MaxInt);
            Reply := Copy(Reply, 1, Pos('{late}', Reply) - 1);
          end;
          if Reply <> '' then
            fpSend(Connection, @Reply[1], Length(Reply),
              {$IFDEF LINUX}MSG_NOSIGNAL{$ELSE}0{$ENDIF});
          if Late <> '' then
          begin
            Sleep(LateMilliseconds);
            fpSend(Connection, @Late[1], Length(Late),
              {$IFDEF LINUX}MSG_NOSIGNAL{$ELSE}0{$ENDIF});
            Inc(LateParts);
          end;
          if ResetAfter then
          begin
            if not ResetWhenAsked(Connection) then
              Exit;
            Connection := -1;
            Break;
          end;
          if CloseAfter then
            Break;
        end;
      finally
        if Connection >= 0 then
          CloseSocket(Connection);
        Inc(Closes);
      end;
    end;
  finally
    ReleaseResetWaiter;
  end;
end;

{ GETs (or with AHead, HEADs) http://127.0.0.1:<port>/ from AServer under
  APolicy and answers 'status|body', or 'error: <message>'. }
function FetchKeepAlive(const AServer: TKeepAliveServer;
  const APolicy: THTTPRequestPolicy; const AHead: Boolean = False;
  const AHost: string = '127.0.0.1'): string; overload;
var
  Body: RawByteString;
  Headers: THTTPHeaders;
  Response: THTTPResponse;
  URL: string;
begin
  SetLength(Headers, 0);
  URL := Format('http://%s:%d/', [AHost, AServer.Port]);
  try
    if AHead then
      Response := HTTPHead(URL, Headers, nil, 5000, APolicy)
    else
      Response := HTTPGet(URL, Headers, nil, 5000, APolicy);
    SetLength(Body, Length(Response.Body));
    if Length(Response.Body) > 0 then
      Move(Response.Body[0], Body[1], Length(Response.Body));
    Result := IntToStr(Response.StatusCode) + '|' + string(Body);
  except
    on E: EHTTPError do
      Result := 'error: ' + E.Message;
  end;
end;

function FetchKeepAlive(const AServer: TKeepAliveServer;
  const AHead: Boolean = False): string; overload;
begin
  Result := FetchKeepAlive(AServer, DefaultHTTPPolicy, AHead);
end;

{ Fetches from a TKeepAliveServer serving AResponses, and expects AOutcome
  over AConnections connections. }
procedure ExpectAnswerOver(const AResponses: array of RawByteString;
  const AHead: Boolean; const AOutcome: string; const AConnections: Integer);
var
  Server: TKeepAliveServer;
begin
  Server := TKeepAliveServer.Create(AResponses);
  try
    Expect<string>(FetchKeepAlive(Server, AHead)).ToBe(AOutcome);
    Server.WaitFor;
    Expect<Integer>(Server.Connections).ToBe(AConnections);
  finally
    Server.Free;
  end;
end;

procedure THTTPClientTests.TestSameOriginRedirectsShareAConnection;
var
  Server: TKeepAliveServer;
begin
  Server := TKeepAliveServer.Create([KEEP_ALIVE_HOP, KEEP_ALIVE_HOP,
    'HTTP/1.1 307 Temporary Redirect'#13#10'Location: /last'#13#10 +
    'Transfer-Encoding: chunked'#13#10#13#10'5'#13#10'moved'#13#10'0'#13#10#13#10,
    KEEP_ALIVE_DONE]);
  try
    Expect<string>(FetchKeepAlive(Server)).ToBe('200|ok');
    Server.WaitFor;
    Expect<Integer>(Server.Served).ToBe(4);
    Expect<Integer>(Server.Connections).ToBe(1);
  finally
    Server.Free;
  end;
  { A response to HEAD has no body, whatever its Content-Length says. }
  ExpectAnswerOver(['HTTP/1.1 302 Found'#13#10'Location: /next'#13#10 +
    'Content-Length: 7'#13#10#13#10,
    'HTTP/1.1 200 OK'#13#10'Content-Length: 2'#13#10#13#10], True, '200|', 1);
end;

{ A reused connection may have closed, and a request lost on one is sent once
  more, so only GET, HEAD and OPTIONS may ride one. The last two cases show that
  the server would have taken the second request on the first connection. }
procedure THTTPClientTests.TestOtherMethodsNeverReuseAConnection;
const
  REDIRECT: RawByteString = 'HTTP/1.1 307 Temporary Redirect'#13#10 +
    'Location: /next'#13#10'Content-Length: 0'#13#10#13#10;
var
  Connections: Integer;
  Method: string;
  Response: THTTPResponse;
  Server: TKeepAliveServer;
begin
  for Method in ['POST', 'PUT', 'PATCH', 'DELETE', 'GET', 'OPTIONS'] do
  begin
    Server := TKeepAliveServer.Create([REDIRECT, KEEP_ALIVE_DONE]);
    try
      Response := HTTPRequest(Method,
        Format('http://127.0.0.1:%d/', [Server.Port]), nil, nil, nil, 5000,
        DefaultHTTPPolicy);
      Server.WaitFor;
      Expect<Integer>(Response.StatusCode).ToBe(200);
      Expect<Integer>(Server.Served).ToBe(2);
      if (Method = 'GET') or (Method = 'OPTIONS') then
        Connections := 1
      else
        Connections := 2;
      Expect<string>(Format('%s over %d', [Method, Server.Connections]))
        .ToBe(Format('%s over %d', [Method, Connections]));
    finally
      Server.Free;
    end;
  end;
end;

procedure THTTPClientTests.TestSilentlyClosedConnectionIsReplaced;
var
  Server: TKeepAliveServer;
begin
  Server := TKeepAliveServer.Create(['{close}' + KEEP_ALIVE_HOP,
    '{close}' + KEEP_ALIVE_HOP, KEEP_ALIVE_DONE]);
  try
    Expect<string>(FetchKeepAlive(Server)).ToBe('200|ok');
    Server.WaitFor;
    Expect<Integer>(Server.Served).ToBe(3);
    Expect<Integer>(Server.Connections).ToBe(3);
  finally
    Server.Free;
  end;
end;

procedure THTTPClientTests.TestAmbiguousFramingIsNotReused;
var
  Server: TKeepAliveServer;
begin
  { Transfer-Encoding beside Content-Length (RFC 9112 section 6.3), whether
    it names chunked or another coding, Connection: close, a second
    Transfer-Encoding field, a final coding that only contains the word
    chunked, and HTTP/1.0: each answer ends its connection. }
  Server := TKeepAliveServer.Create([
    'HTTP/1.1 302 Found'#13#10'Location: /next'#13#10 +
    'Transfer-Encoding: chunked'#13#10'Content-Length: 5'#13#10#13#10 +
    '0'#13#10#13#10,
    'HTTP/1.1 302 Found'#13#10'Location: /next'#13#10 +
    'Transfer-Encoding: gzip'#13#10'Content-Length: 0'#13#10#13#10,
    'HTTP/1.1 302 Found'#13#10'Location: /next'#13#10 +
    'Content-Length: 0'#13#10'Connection: close'#13#10#13#10,
    'HTTP/1.1 302 Found'#13#10'Location: /next'#13#10 +
    'Transfer-Encoding: chunked'#13#10'Transfer-Encoding: identity'#13#10#13#10 +
    '0'#13#10#13#10,
    'HTTP/1.1 302 Found'#13#10'Location: /next'#13#10 +
    'Transfer-Encoding: xchunked'#13#10#13#10'0'#13#10#13#10,
    'HTTP/1.0 302 Found'#13#10'Location: /next'#13#10 +
    'Content-Length: 0'#13#10#13#10,
    KEEP_ALIVE_DONE]);
  try
    Expect<string>(FetchKeepAlive(Server)).ToBe('200|ok');
    Server.WaitFor;
    Expect<Integer>(Server.Connections).ToBe(7);
  finally
    Server.Free;
  end;
end;

procedure THTTPClientTests.TestLeftoverBytesAreNotAResponse;
const
  STRAY = 'HTTP/1.1 200 OK'#13#10'Content-Length: 4'#13#10#13#10'EVIL';
begin
  { Bytes past the end of a message would be taken for the next response on
    a reused connection: past Content-Length in the read with the head (an
    empty body included), past it in a later read of the body, past the last
    chunk, and a body sent to a HEAD request. Each ends its connection. }
  ExpectAnswerOver(['HTTP/1.1 302 Found'#13#10'Location: /next'#13#10 +
    'Content-Length: 2'#13#10#13#10'ok' + STRAY, KEEP_ALIVE_DONE], False,
    '200|ok', 2);
  ExpectAnswerOver([KEEP_ALIVE_HOP + STRAY, KEEP_ALIVE_DONE], False,
    '200|ok', 2);
  ExpectAnswerOver(['HTTP/1.1 302 Found'#13#10'Location: /next'#13#10 +
    'Content-Length: 4'#13#10#13#10'ok{late}ok' + STRAY, KEEP_ALIVE_DONE],
    False, '200|ok', 2);
  ExpectAnswerOver(['HTTP/1.1 302 Found'#13#10'Location: /next'#13#10 +
    'Transfer-Encoding: chunked'#13#10#13#10'0'#13#10#13#10 + STRAY,
    KEEP_ALIVE_DONE], False, '200|ok', 2);
  ExpectAnswerOver(['HTTP/1.1 302 Found'#13#10'Location: /next'#13#10 +
    'Content-Length: 4'#13#10#13#10'junk',
    'HTTP/1.1 200 OK'#13#10'Content-Length: 2'#13#10#13#10], True, '200|', 2);
end;

procedure THTTPClientTests.TestCrossOriginRedirectOpensAConnection;
var
  Server: TKeepAliveServer;
begin
  Server := TKeepAliveServer.Create(['HTTP/1.1 302 Found'#13#10 +
    'Location: http://localhost:{port}/other'#13#10 +
    'Content-Length: 0'#13#10#13#10, KEEP_ALIVE_DONE]);
  try
    Expect<string>(FetchKeepAlive(Server)).ToBe('200|ok');
    Server.WaitFor;
    Expect<Integer>(Server.Connections).ToBe(2);
  finally
    Server.Free;
  end;
end;

procedure THTTPClientTests.TestLateLeftoverBytesAreNotAResponse;
var
  Server: TKeepAliveServer;
  Started: Int64;
begin
  { Stray bytes with a blank line in them, after a complete redirect: read
    as the next hop's response they would be one without a length, read
    until the server closes. }
  Server := TKeepAliveServer.Create([
    'HTTP/1.1 302 Found'#13#10'Location: /next'#13#10 +
    'Content-Length: 2'#13#10#13#10'ok{late}junk'#13#10#13#10,
    KEEP_ALIVE_DONE, KEEP_ALIVE_DONE]);
  try
    Started := GetNanoseconds;
    Expect<string>(FetchKeepAlive(Server)).ToBe('200|ok');
    Expect<Boolean>(GetNanoseconds - Started < Int64(3000) * 1000000)
      .ToBe(True);
    Server.WaitFor;
    Expect<Integer>(Server.Connections).ToBe(2);
  finally
    Server.Free;
  end;
end;

procedure THTTPClientTests.TestArrivedResponseIsNotRequestedTwice;
var
  Server: TKeepAliveServer;
begin
  { The second hop's answer is cut short on the reused connection: an error,
    not a third request. }
  Server := TKeepAliveServer.Create([KEEP_ALIVE_HOP,
    '{close}HTTP/1.1 200 OK'#13#10'Content-Length: 10'#13#10#13#10'abc',
    KEEP_ALIVE_DONE]);
  try
    Expect<Boolean>(Pos('error: ', FetchKeepAlive(Server)) = 1).ToBe(True);
    Expect<Integer>(Server.Served).ToBe(2);
    { A retry would have taken this answer; the next fetch drains it. }
    Expect<string>(FetchKeepAlive(Server)).ToBe('200|ok');
    Server.WaitFor;
  finally
    Server.Free;
  end;
end;

const
  CONTINUE_RESPONSE: RawByteString = 'HTTP/1.1 100 Continue'#13#10#13#10;
  EARLY_HINTS: RawByteString = 'HTTP/1.1 103 Early Hints'#13#10 +
    'Link: </a.css>; rel=preload'#13#10'Set-Cookie: a=b'#13#10#13#10;
  RESPONSE_LIMIT = 'error: HTTP response exceeds 65536 byte limit';

procedure THTTPClientTests.TestInterimResponsesAreReadPast;
var
  Response: THTTPResponse;
  Server: TCannedResponseServer;
begin
  Server := TCannedResponseServer.Create([CONTINUE_RESPONSE + EARLY_HINTS +
    EARLY_HINTS + 'HTTP/1.1 201 Made'#13#10'X-A: b'#13#10 +
    'Content-Length: 5'#13#10#13#10'hello']);
  try
    FetchStart(Server, DefaultHTTPPolicy, Response);
    Server.WaitFor;
    Expect<Integer>(Response.StatusCode).ToBe(201);
    Expect<string>(Response.StatusText).ToBe('Made');
    Expect<Integer>(Length(Response.Body)).ToBe(5);
    Expect<Integer>(Length(Response.Headers)).ToBe(2);
    Expect<string>(FindHeader(Response.Headers, 'x-a')).ToBe('b');
    Expect<Boolean>(Response.Redirected).ToBe(False);
  finally
    Server.Free;
  end;

  // the client asks for no other protocol
  Expect<string>(FetchCanned('HTTP/1.1 101 Switching Protocols'#13#10 +
    'Upgrade: websocket'#13#10#13#10 + KEEP_ALIVE_DONE)).ToBe(
    'error: Invalid HTTP response: an upgrade no request asked for');
  Expect<string>(FetchCanned(EARLY_HINTS)).ToBe(
    'error: Invalid HTTP response: no header terminator');
end;

procedure THTTPClientTests.TestInterimResponsesShareTheHeaderLimit;
var
  Interim: RawByteString;
begin
  Interim := 'HTTP/1.1 103 Early Hints'#13#10'X-A: ' +
    RawByteString(StringOfChar('a', 20000)) + #13#10#13#10;
  Expect<string>(FetchCanned(Interim + Interim + KEEP_ALIVE_DONE)).ToBe('ok');
  Expect<string>(FetchCanned(Interim + Interim + Interim + Interim +
    KEEP_ALIVE_DONE)).ToBe(RESPONSE_LIMIT);
end;

{ The interim response arrives and the final one does not. }
procedure THTTPClientTests.TestInterimResponsesKeepTheDeadline;
var
  Error: string;
  Server: TKeepAliveServer;
begin
  Error := '';
  Server := TKeepAliveServer.Create([EARLY_HINTS, KEEP_ALIVE_DONE]);
  try
    try
      HTTPGet(Format('http://127.0.0.1:%d/', [Server.Port]), nil, nil, 300);
    except
      on E: EHTTPError do
        Error := E.Message;
    end;
    Expect<string>(Error).ToBe('HTTP request timed out');
    // the server's last answer
    Expect<string>(FetchKeepAlive(Server)).ToBe('200|ok');
    Server.WaitFor;
  finally
    Server.Free;
  end;
end;

{ As above; the server ends an unanswered connection itself. }
procedure THTTPClientTests.TestCancelAfterAnInterimResponse;
var
  Server: TKeepAliveServer;
begin
  Server := TKeepAliveServer.Create([EARLY_HINTS, KEEP_ALIVE_DONE]);
  try
    ExpectCancelEndsTheRequest(Format('http://127.0.0.1:%d/', [Server.Port]),
      NO_REQUEST_TIMEOUT, nil);
    Expect<Integer>(Server.Served).ToBe(1);
    Expect<string>(FetchKeepAlive(Server)).ToBe('200|ok');
    Server.WaitFor;
  finally
    Server.Free;
  end;
end;

procedure THTTPClientTests.TestInterimResponsesOnReusedConnections;
var
  Log: TExchangeLog;
  Policy: THTTPRequestPolicy;
  Server: TKeepAliveServer;
begin
  // the connection goes on after the final response, which alone is reported
  Log := TExchangeLog.Create;
  Server := TKeepAliveServer.Create([EARLY_HINTS + KEEP_ALIVE_HOP,
    CONTINUE_RESPONSE + KEEP_ALIVE_DONE]);
  try
    Policy := DefaultHTTPPolicy;
    Policy.OnExchange := Log.Add;
    Expect<string>(FetchKeepAlive(Server, Policy)).ToBe('200|ok');
    Server.WaitFor;
    Expect<Integer>(Server.Connections).ToBe(1);
    Expect<string>(Log.Summary).ToBe(
      'GET 302 new LC-SWR|GET 200 reused ---SWR');
    Expect<Integer>(Log.Exchanges[1].ResponseHeaderBytes)
      .ToBe(Length(KEEP_ALIVE_DONE) - Length('ok'));
  finally
    Server.Free;
    Log.Free;
  end;

  // the final head follows later, the interim one in two parts
  ExpectAnswerOver([EARLY_HINTS + '{late}' + KEEP_ALIVE_DONE], False,
    '200|ok', 1);
  ExpectAnswerOver(['HTTP/1.1 103 Early Hints'#13'{late}'#10#13#10 +
    KEEP_ALIVE_DONE], False, '200|ok', 1);

  // the server has the request: it is not sent again
  Server := TKeepAliveServer.Create([KEEP_ALIVE_HOP, '{close}' + EARLY_HINTS,
    KEEP_ALIVE_DONE]);
  try
    Expect<string>(FetchKeepAlive(Server)).ToBe(
      'error: Invalid HTTP response: no header terminator');
    Expect<Integer>(Server.Served).ToBe(2);
    // a second try would have taken this answer
    Expect<string>(FetchKeepAlive(Server)).ToBe('200|ok');
    Server.WaitFor;
  finally
    Server.Free;
  end;
  ExpectAnswerOver([KEEP_ALIVE_HOP, EARLY_HINTS +
    'HTTP/1.1 408 Request Timeout'#13#10'Content-Length: 0'#13#10#13#10],
    False, '408|', 1);
end;

procedure THTTPClientTests.TestResponsesWithoutHeaderLines;
var
  Response: THTTPResponse;
  Server: TCannedResponseServer;
begin
  Server := TCannedResponseServer.Create([
    'HTTP/1.1 204 No Content'#13#10#13#10]);
  try
    FetchStart(Server, DefaultHTTPPolicy, Response);
    Server.WaitFor;
    Expect<Integer>(Response.StatusCode).ToBe(204);
    Expect<string>(Response.StatusText).ToBe('No Content');
    Expect<Integer>(Length(Response.Headers)).ToBe(0);
  finally
    Server.Free;
  end;
  // a body that ends with the connection
  Expect<string>(FetchCanned('HTTP/1.1 200 OK'#13#10#13#10'hello'))
    .ToBe('hello');
end;

{ Redirect modes "manual" and "error", and the request that reaches the
  redirect limit, can follow no redirect, so they ask the server to close;
  a request in "follow" mode below the limit does not. }
procedure THTTPClientTests.TestConnectionCloseWhenNoReuseCanFollow;
var
  Response: THTTPResponse;
  Server: TCannedResponseServer;

  function AsksToClose(const AConnection: Integer): Boolean;
  begin
    Result := Pos('Connection: close',
      string(Server.RequestHead(AConnection))) > 0;
  end;

begin
  Server := TCannedResponseServer.Create([REDIRECT_TO_NEXT]);
  try
    FetchStart(Server, RedirectPolicy(hrmManual), Response);
    Server.WaitFor;
    Expect<Boolean>(AsksToClose(1)).ToBe(True);
  finally
    Server.Free;
  end;
  Server := TCannedResponseServer.Create([REDIRECT_TO_NEXT]);
  try
    FetchStart(Server, RedirectPolicy(hrmError), Response);
    Server.WaitFor;
    Expect<Boolean>(AsksToClose(1)).ToBe(True);
  finally
    Server.Free;
  end;
  Server := CannedServer(RedirectChain(20, True));
  try
    FetchStart(Server, DefaultHTTPPolicy, Response);
    Server.WaitFor;
    Expect<Boolean>(AsksToClose(1)).ToBe(False);
    Expect<Boolean>(AsksToClose(20)).ToBe(False);
    Expect<Boolean>(AsksToClose(21)).ToBe(True);
  finally
    Server.Free;
  end;
end;

{ The server resets the kept connection after its redirect, before the client
  writes the next request on it: the failed write sends the hop again, once,
  on a connection of its own. }
procedure THTTPClientTests.TestSendOnResetConnectionIsRetried;
var
  Gate: THopGate;
  Policy: THTTPRequestPolicy;
  Server: TKeepAliveServer;
begin
  Gate := THopGate.Create;
  try
    Server := TKeepAliveServer.Create(['{reset}' + KEEP_ALIVE_HOP,
      KEEP_ALIVE_DONE]);
    try
      Gate.OnRedirectHop := Server.RequestReset;
      Policy := DefaultHTTPPolicy;
      Policy.HostCheck := Gate.Check;
      Expect<string>(FetchKeepAlive(Server, Policy)).ToBe('200|ok');
      Server.WaitFor;
      Expect<string>(Server.Failure).ToBe('');
      Expect<Integer>(Server.Connections).ToBe(2);
    finally
      Server.Free;
    end;
  finally
    Gate.Free;
  end;
end;

{ A hop that reuses the connection checks the address the connection was
  opened to, before it sends anything: refusing that address refuses the hop,
  and the server never hears it. }
procedure THTTPClientTests.TestReusedHopChecksThePinnedAddress;
var
  Gate: THopGate;
  Policy: THTTPRequestPolicy;
  Server: TKeepAliveServer;
begin
  Gate := THopGate.Create;
  try
    Gate.DenyAddressCheck := 2;
    Server := TKeepAliveServer.Create([KEEP_ALIVE_HOP, KEEP_ALIVE_DONE]);
    try
      Policy := DefaultHTTPPolicy;
      Policy.HostCheck := Gate.Check;
      Expect<Boolean>(Pos('error: ', FetchKeepAlive(Server, Policy)) = 1)
        .ToBe(True);
      Expect<string>(Gate.CheckedAddresses).ToBe('127.0.0.1;127.0.0.1;');
      Expect<Integer>(Server.Served).ToBe(1);
      { The refused hop's answer is still waiting: this fetch takes it. }
      Expect<string>(FetchKeepAlive(Server)).ToBe('200|ok');
      Server.WaitFor;
    finally
      Server.Free;
    end;
  finally
    Gate.Free;
  end;
end;

type
  TMethodHopGate = class
  public
    AllowNamePost: Boolean;
    AllowAddressPost: Boolean;
    AllowGet: Boolean;
    ReportMethodDenied: Boolean;
    DenySecondPostHop: Boolean;
    AddressChecks: Integer;
    ObservedCalls: string;
    constructor Create;
    function Check(const AMethod, AHost: string; const APort: Integer;
      const AResolvedAddress: string; out AReason: string;
      out AMethodDenied: Boolean): Boolean;
  end;

constructor TMethodHopGate.Create;
begin
  AllowNamePost := True;
  AllowAddressPost := True;
  AllowGet := True;
  ReportMethodDenied := True;
  DenySecondPostHop := False;
  AddressChecks := 0;
  ObservedCalls := '';
end;

function TMethodHopGate.Check(const AMethod, AHost: string;
  const APort: Integer; const AResolvedAddress: string; out AReason: string;
  out AMethodDenied: Boolean): Boolean;
begin
  AReason := '';
  AMethodDenied := False;
  ObservedCalls := ObservedCalls + AMethod + ':' + AHost + ':' +
    AResolvedAddress + ';';
  if AResolvedAddress = '' then
  begin
    if (AMethod = 'POST') and not AllowNamePost then
    begin
      AReason := 'POST disallowed on host';
      AMethodDenied := ReportMethodDenied;
      Exit(False);
    end;
    if (AMethod = 'GET') and not AllowGet then
    begin
      AReason := 'GET disallowed on host';
      AMethodDenied := ReportMethodDenied;
      Exit(False);
    end;
    if DenySecondPostHop and (AMethod = 'POST') and (AddressChecks > 0) then
    begin
      AReason := 'POST disallowed on redirect target';
      AMethodDenied := True;
      Exit(False);
    end;
    Exit(True);
  end;
  Inc(AddressChecks);
  if (AMethod = 'POST') and not AllowAddressPost then
  begin
    AReason := 'POST disallowed on resolved address';
    AMethodDenied := ReportMethodDenied;
    Exit(False);
  end;
  Result := True;
end;

procedure THTTPClientTests.TestMethodHostCheckRefusesDisallowedName;
var
  Gate: TMethodHopGate;
  Policy: THTTPRequestPolicy;
  Headers: THTTPHeaders;
  Body: TBytes;
  DeniedScope: string;
begin
  SetLength(Headers, 0);
  SetLength(Body, 0);
  Gate := TMethodHopGate.Create;
  try
    Gate.AllowNamePost := False;
    Gate.ReportMethodDenied := True;
    Policy := DefaultHTTPPolicy;
    Policy.MethodHostCheck := Gate.Check;
    DeniedScope := '';
    try
      HTTPPost('http://127.0.0.1:18080/submit', Headers, Body, nil, 5000,
        Policy);
    except
      on E: EHTTPDestinationDenied do
        DeniedScope := E.Scope;
    end;
    Expect<string>(DeniedScope).ToBe('POST 127.0.0.1:18080');
    Expect<Integer>(Gate.AddressChecks).ToBe(0);

    Gate.ReportMethodDenied := False;
    DeniedScope := '';
    try
      HTTPPost('http://127.0.0.1:18080/submit', Headers, Body, nil, 5000,
        Policy);
    except
      on E: EHTTPDestinationDenied do
        DeniedScope := E.Scope;
    end;
    Expect<string>(DeniedScope).ToBe('127.0.0.1:18080');
  finally
    Gate.Free;
  end;
end;

procedure THTTPClientTests.TestMethodHostCheckRefusesDisallowedAddress;
var
  Gate: TMethodHopGate;
  Policy: THTTPRequestPolicy;
  Headers: THTTPHeaders;
  Body: TBytes;
  Server: TKeepAliveServer;
  DeniedScope: string;
begin
  SetLength(Headers, 0);
  SetLength(Body, 0);
  Gate := TMethodHopGate.Create;
  try
    Gate.AllowAddressPost := False;
    Server := TKeepAliveServer.Create([KEEP_ALIVE_DONE]);
    try
      Policy := DefaultHTTPPolicy;
      Policy.MethodHostCheck := Gate.Check;
      DeniedScope := '';
      try
        HTTPPost(Format('http://127.0.0.1:%d/submit', [Server.Port]), Headers,
          Body, nil, 5000, Policy);
      except
        on E: EHTTPDestinationDenied do
          DeniedScope := E.Scope;
      end;
      Expect<string>(DeniedScope).ToBe(Format('POST 127.0.0.1:%d',
        [Server.Port]));
      Expect<Integer>(Gate.AddressChecks).ToBe(1);
      Expect<Integer>(Server.Served).ToBe(0);
      { Drain the waiting test server so WaitFor finishes cleanly. }
      Expect<string>(FetchKeepAlive(Server)).ToBe('200|ok');
      Server.WaitFor;
    finally
      Server.Free;
    end;
  finally
    Gate.Free;
  end;
end;

procedure THTTPClientTests.TestMethodHostCheckRechecksGetAfter303OnReusedConnection;
const
  REDIRECT_303 = 'HTTP/1.1 303 See Other'#13#10 +
    'Location: /next'#13#10 +
    'Content-Length: 0'#13#10#13#10;
var
  Gate: TMethodHopGate;
  Policy: THTTPRequestPolicy;
  Headers: THTTPHeaders;
  Body: TBytes;
  Response: THTTPResponse;
  Server: TKeepAliveServer;
begin
  SetLength(Headers, 0);
  SetLength(Body, 2);
  Body[0] := Ord('h');
  Body[1] := Ord('i');

  Gate := TMethodHopGate.Create;
  try
    Gate.DenySecondPostHop := True;
    Server := TKeepAliveServer.Create([REDIRECT_303, KEEP_ALIVE_DONE]);
    try
      Policy := DefaultHTTPPolicy;
      Policy.MethodHostCheck := Gate.Check;
      Response := HTTPPost(Format('http://127.0.0.1:%d/start', [Server.Port]),
        Headers, Body, nil, 5000, Policy);
      Server.WaitFor;
      Expect<Integer>(Response.StatusCode).ToBe(200);
      Expect<Integer>(Server.Connections).ToBe(1);
      Expect<string>(Gate.ObservedCalls).ToBe(
        'POST:127.0.0.1:;POST:127.0.0.1:127.0.0.1;' +
        'GET:127.0.0.1:;GET:127.0.0.1:127.0.0.1;');
    finally
      Server.Free;
    end;
  finally
    Gate.Free;
  end;
end;

procedure THTTPClientTests.TestMethodHostCheckRefusesPostAfter307Redirect;
const
  REDIRECT_307 = 'HTTP/1.1 307 Temporary Redirect'#13#10 +
    'Location: /next'#13#10 +
    'Content-Length: 0'#13#10#13#10;
var
  Gate: TMethodHopGate;
  Policy: THTTPRequestPolicy;
  Headers: THTTPHeaders;
  Body: TBytes;
  Server: TKeepAliveServer;
  DeniedScope: string;
begin
  SetLength(Headers, 0);
  SetLength(Body, 2);
  Body[0] := Ord('h');
  Body[1] := Ord('i');

  Gate := TMethodHopGate.Create;
  try
    Gate.DenySecondPostHop := True;
    Server := TKeepAliveServer.Create([REDIRECT_307, KEEP_ALIVE_DONE]);
    try
      Policy := DefaultHTTPPolicy;
      Policy.MethodHostCheck := Gate.Check;
      DeniedScope := '';
      try
        HTTPPost(Format('http://127.0.0.1:%d/start', [Server.Port]), Headers,
          Body, nil, 5000, Policy);
      except
        on E: EHTTPDestinationDenied do
          DeniedScope := E.Scope;
      end;
      Expect<string>(DeniedScope).ToBe(Format('POST 127.0.0.1:%d',
        [Server.Port]));
      Expect<Integer>(Server.Served).ToBe(1);
      Expect<string>(FetchKeepAlive(Server)).ToBe('200|ok');
      Server.WaitFor;
    finally
      Server.Free;
    end;
  finally
    Gate.Free;
  end;
end;

procedure THTTPClientTests.TestHostCheckFallbackWhenMethodHostCheckUnset;
var
  Gate: THopGate;
  Policy: THTTPRequestPolicy;
  Headers: THTTPHeaders;
  Body: TBytes;
  DeniedScope: string;
begin
  SetLength(Headers, 0);
  SetLength(Body, 0);
  Gate := THopGate.Create;
  try
    Gate.DenyAddressCheck := 1;
    Policy := DefaultHTTPPolicy;
    Policy.HostCheck := Gate.Check;
    DeniedScope := '';
    try
      HTTPPost('http://127.0.0.1:18081/submit', Headers, Body, nil, 5000,
        Policy);
    except
      on E: EHTTPDestinationDenied do
        DeniedScope := E.Scope;
    end;
    Expect<string>(DeniedScope).ToBe('127.0.0.1:18081');
  finally
    Gate.Free;
  end;
end;

{ Requests that share their connections (THTTPRequestPolicy.Connections). }

type
  { A server, and requests to it that share their connections and are logged. }
  TSharedConnections = class
  public
    Log: TExchangeLog;
    Policy: THTTPRequestPolicy;
    Server: TKeepAliveServer;
    constructor Create(const AResponses: array of RawByteString);
    destructor Destroy; override;
    { The outcomes of ARequests GET requests, one after another. }
    function Get(const ARequests: Integer): string;
  end;

constructor TSharedConnections.Create(
  const AResponses: array of RawByteString);
begin
  inherited Create;
  Log := TExchangeLog.Create;
  Policy := DefaultHTTPPolicy;
  Policy.OnExchange := Log.Add;
  Policy.Connections := CreateHTTPConnections;
  Server := TKeepAliveServer.Create(AResponses);
end;

destructor TSharedConnections.Destroy;
begin
  { closes what is idle, so the server's thread ends }
  Policy.Connections.Free;
  Server.Free;
  Log.Free;
  inherited;
end;

function TSharedConnections.Get(const ARequests: Integer): string;
var
  I: Integer;
begin
  Result := '';
  for I := 1 to ARequests do
    Result := Result + FetchKeepAlive(Server, Policy) + ';';
end;

const
  { How often, and at what interval, a wait looks for what another thread or
    the system does: 10 s in all. }
  WAIT_LOOKS = 1000;
  WAIT_INTERVAL_MILLISECONDS = 10;

{ Waits, at most 10 s, until the server's thread counted ACounter to AValue. }
function Reaches(const ACounter: PInteger; const AValue: Integer): Boolean;
var
  I: Integer;
begin
  for I := 1 to WAIT_LOOKS do
  begin
    if ACounter^ >= AValue then
      Exit(True);
    Sleep(WAIT_INTERVAL_MILLISECONDS);
  end;
  Result := False;
end;

{ The idle connection to AShared's server sees what the server did last: its
  close, or bytes no request asked for. macOS shows either to the other end of
  a loopback connection only after close or send has returned, up to 0.1 s
  later on a busy machine, so the server's counter alone does not say it. }
function IdleConnectionStirs(const AShared: TSharedConnections): Boolean;
var
  Connection: THTTPConnection;
  Pool: THTTPConnectionPool;
  I: Integer;
begin
  Pool := AShared.Policy.Connections as THTTPConnectionPool;
  Connection := Pool.Take(Format('http://127.0.0.1:%d',
    [AShared.Server.Port]));
  { No longer quiet when it was taken, so the pool closed it. }
  if Connection = nil then
    Exit(True);
  for I := 1 to WAIT_LOOKS do
  begin
    if not Connection.IsQuiet then
      Break;
    Sleep(WAIT_INTERVAL_MILLISECONDS);
  end;
  Result := not Connection.IsQuiet;
  Pool.Give(Connection);
end;

procedure THTTPClientTests.TestRequestsShareAConnection;
var
  Shared: TSharedConnections;
begin
  Shared := TSharedConnections.Create([KEEP_ALIVE_DONE, KEEP_ALIVE_DONE,
    'HTTP/1.1 200 OK'#13#10'Content-Length: 2'#13#10#13#10]);
  try
    Expect<string>(Shared.Get(2)).ToBe('200|ok;200|ok;');
    Expect<string>(FetchKeepAlive(Shared.Server, Shared.Policy, True))
      .ToBe('200|');
    Expect<string>(Shared.Log.Summary).ToBe('GET 200 new LC-SWR|' +
      'GET 200 reused ---SWR|HEAD 200 reused ---SWR');
    { The server keeps the connection open only when it is not told to close
      it. }
    Expect<string>(FindHeader(Shared.Log.Exchanges[0].RequestHeaders,
      'connection')).ToBe('');
    Expect<Integer>(Shared.Server.Connections).ToBe(1);
  finally
    Shared.Free;
  end;
end;

procedure THTTPClientTests.TestConnectionsOfARedirectAreShared;
const
  SEE_OTHER: RawByteString = 'HTTP/1.1 303 See Other'#13#10 +
    'Location: /next'#13#10'Content-Length: 0'#13#10#13#10;
var
  Shared: TSharedConnections;
begin
  { The connection of a POST is used again too, by a GET. }
  Shared := TSharedConnections.Create([SEE_OTHER, KEEP_ALIVE_HOP,
    KEEP_ALIVE_DONE, KEEP_ALIVE_DONE]);
  try
    HTTPPost(Format('http://127.0.0.1:%d/', [Shared.Server.Port]), nil, nil,
      nil, 5000, Shared.Policy);
    Expect<string>(Shared.Get(1)).ToBe('200|ok;');
    Expect<string>(Shared.Log.Summary).ToBe('POST 303 new LC-SWR|' +
      'GET 302 reused ---SWR|GET 200 reused ---SWR|GET 200 reused ---SWR');
  finally
    Shared.Free;
  end;
end;

{ A request that can follow no redirect keeps its connection too. }
procedure THTTPClientTests.TestRequestsThatFollowNothingShareAConnection;
var
  Shared: TSharedConnections;
begin
  Shared := TSharedConnections.Create([KEEP_ALIVE_HOP, KEEP_ALIVE_HOP]);
  try
    Shared.Policy.RedirectMode := hrmManual;
    Expect<string>(Shared.Get(2)).ToBe('302|;302|;');
    Expect<string>(FindHeader(Shared.Log.Exchanges[0].RequestHeaders,
      'connection')).ToBe('');
    Expect<Integer>(Shared.Server.Connections).ToBe(1);
  finally
    Shared.Free;
  end;
end;

{ A request that changes something is sent once, so it never risks a
  connection that may turn out dead. The server is busy with its first
  connection, so the POST request's own waits unanswered. }
procedure THTTPClientTests.TestPostNeverTakesAnIdleConnection;
var
  Outcome: string;
  Shared: TSharedConnections;
begin
  Shared := TSharedConnections.Create([KEEP_ALIVE_DONE, KEEP_ALIVE_DONE]);
  try
    Shared.Get(1);
    Outcome := 'answered';
    try
      HTTPPost(Format('http://127.0.0.1:%d/', [Shared.Server.Port]), nil, nil,
        nil, 200, Shared.Policy);
    except
      on E: EHTTPError do
        Outcome := 'unanswered';
    end;
    Expect<string>(Outcome).ToBe('unanswered');
    Expect<string>(Shared.Log.Summary).ToBe('GET 200 new LC-SWR|' +
      'POST 0 new LC-SW-');
    Expect<Integer>(Shared.Server.Served).ToBe(1);
  finally
    Shared.Free;
  end;
end;

procedure THTTPClientTests.TestClosedIdleConnectionIsNotUsed;
var
  Shared: TSharedConnections;
begin
  Shared := TSharedConnections.Create(['{close}' + KEEP_ALIVE_DONE,
    KEEP_ALIVE_DONE]);
  try
    Shared.Get(1);
    Expect<Boolean>(Reaches(@Shared.Server.Closes, 1)).ToBe(True);
    Expect<Boolean>(IdleConnectionStirs(Shared)).ToBe(True);
    Expect<Boolean>((Shared.Policy.Connections as THTTPConnectionPool).Take(
      Format('http://127.0.0.1:%d', [Shared.Server.Port])) = nil).ToBe(True);
  finally
    Shared.Free;
  end;
end;

procedure THTTPClientTests.TestLostRequestOnAnIdleConnectionIsSentAgain;
var
  Shared: TSharedConnections;
begin
  { The server reads the second request and closes without an answer. }
  Shared := TSharedConnections.Create([KEEP_ALIVE_DONE, '{close}',
    KEEP_ALIVE_DONE]);
  try
    Expect<string>(Shared.Get(2)).ToBe('200|ok;200|ok;');
    Expect<Integer>(Shared.Server.Served).ToBe(3);
    Expect<Integer>(Shared.Server.Connections).ToBe(2);
    Expect<string>(Shared.Log.Summary).ToBe('GET 200 new LC-SWR|' +
      'GET 200 new LC-SWR');
  finally
    Shared.Free;
  end;
  { The same for one a 408 answers: the server had ended the connection. }
  Shared := TSharedConnections.Create([KEEP_ALIVE_DONE,
    '{close}HTTP/1.1 408 Request Timeout'#13#10'Connection: close'#13#10 +
    'Content-Length: 0'#13#10#13#10, KEEP_ALIVE_DONE]);
  try
    Expect<string>(Shared.Get(2)).ToBe('200|ok;200|ok;');
    Expect<Integer>(Shared.Server.Connections).ToBe(2);
  finally
    Shared.Free;
  end;
  { Once: the second loss is the request's error. }
  Shared := TSharedConnections.Create([KEEP_ALIVE_DONE, '{close}', '{close}',
    KEEP_ALIVE_DONE]);
  try
    Expect<Boolean>(Pos('200|ok;error: ', Shared.Get(2)) = 1).ToBe(True);
    Expect<Integer>(Shared.Server.Served).ToBe(3);
  finally
    Shared.Free;
  end;
end;

procedure THTTPClientTests.TestIdleConnectionWithStrayBytesIsNotUsed;
var
  Shared: TSharedConnections;
begin
  { A second response no request asked for, which would answer the next
    request: with the first one, and after it. }
  Shared := TSharedConnections.Create([KEEP_ALIVE_DONE +
    'HTTP/1.1 200 OK'#13#10'Content-Length: 5'#13#10#13#10'stray',
    KEEP_ALIVE_DONE + '{late}HTTP/1.1 200 OK'#13#10'Content-Length: 5' +
    #13#10#13#10'stray', KEEP_ALIVE_DONE]);
  try
    Expect<string>(Shared.Get(2)).ToBe('200|ok;200|ok;');
    Expect<Boolean>(Reaches(@Shared.Server.LateParts, 1)).ToBe(True);
    Expect<Boolean>(IdleConnectionStirs(Shared)).ToBe(True);
    Expect<string>(Shared.Get(1)).ToBe('200|ok;');
    Expect<Integer>(Shared.Server.Connections).ToBe(3);
  finally
    Shared.Free;
  end;
end;

procedure THTTPClientTests.TestIdleConnectionServesItsOriginOnly;
var
  Other: TKeepAliveServer;
  Shared: TSharedConnections;
begin
  Shared := TSharedConnections.Create([KEEP_ALIVE_DONE, KEEP_ALIVE_DONE]);
  try
    Other := TKeepAliveServer.Create(
      ['HTTP/1.1 200 OK'#13#10'Content-Length: 5'#13#10#13#10'other']);
    try
      Expect<string>(Shared.Get(1)).ToBe('200|ok;');
      Expect<string>(FetchKeepAlive(Other, Shared.Policy)).ToBe('200|other');
      Expect<string>(Shared.Get(1)).ToBe('200|ok;');
      Expect<string>(Shared.Log.Summary).ToBe('GET 200 new LC-SWR|' +
        'GET 200 new LC-SWR|GET 200 reused ---SWR');
    finally
      { its thread ends with its last answer }
      Other.Free;
    end;
  finally
    Shared.Free;
  end;
end;

{ The request that takes a connection runs its own checks. }
procedure THTTPClientTests.TestIdleConnectionIsCheckedAgain;
var
  Gate: THopGate;
  Shared: TSharedConnections;
begin
  { The name is refused before anything is looked up. }
  Gate := THopGate.Create;
  Shared := TSharedConnections.Create([KEEP_ALIVE_DONE, KEEP_ALIVE_DONE]);
  try
    Shared.Get(1);
    Gate.DenyNameCheck := 1;
    Shared.Policy.HostCheck := Gate.Check;
    Expect<string>(Shared.Get(1)).ToBe(Format('error: fetch destination not ' +
      'allowed: 127.0.0.1:%d (denied by the test);', [Shared.Server.Port]));
    Expect<Integer>(Gate.AddressChecks).ToBe(0);
    Expect<Integer>(Shared.Server.Served).ToBe(1);
  finally
    Shared.Free;
    Gate.Free;
  end;
  { The address of the connection is refused, the one the lookup finds is
    not. }
  Gate := THopGate.Create;
  Shared := TSharedConnections.Create([KEEP_ALIVE_DONE, KEEP_ALIVE_DONE]);
  try
    Shared.Get(1);
    Gate.DenyAddressCheck := 1;
    Shared.Policy.HostCheck := Gate.Check;
    Expect<string>(Shared.Get(1)).ToBe('200|ok;');
    Expect<Integer>(Gate.NameChecks).ToBe(1);
    Expect<Integer>(Gate.AddressChecks).ToBe(2);
    Expect<Integer>(Shared.Server.Connections).ToBe(2);
  finally
    Shared.Free;
    Gate.Free;
  end;
  { Every address is refused. }
  Shared := TSharedConnections.Create([KEEP_ALIVE_DONE, KEEP_ALIVE_DONE]);
  try
    Shared.Get(1);
    Shared.Policy.DenyPrivateRanges := True;
    Expect<string>(Shared.Get(1)).ToBe('error: fetch destination not allowed: '
      + '127.0.0.1 resolves to private address 127.0.0.1;');
    Expect<Integer>(Shared.Server.Served).ToBe(1);
  finally
    Shared.Free;
  end;
end;

procedure THTTPClientTests.TestIdleConnectionDropsItsOldTimeout;
var
  Response: THTTPResponse;
  Shared: TSharedConnections;
  URL: string;
begin
  { The second request has no timeout, and its answer comes later than the
    first one's timeout allowed. The third answer is for a request sent
    again, which would show as a second connection. }
  Shared := TSharedConnections.Create([KEEP_ALIVE_DONE,
    '{late}' + KEEP_ALIVE_DONE, KEEP_ALIVE_DONE]);
  try
    Shared.Server.LateMilliseconds := 1500;
    URL := Format('http://127.0.0.1:%d/', [Shared.Server.Port]);
    HTTPGet(URL, nil, nil, 1000, Shared.Policy);
    Response := HTTPGet(URL, nil, nil, 0, Shared.Policy);
    Expect<Integer>(Response.StatusCode).ToBe(200);
    Expect<Integer>(Shared.Server.Connections).ToBe(1);
  finally
    Shared.Free;
  end;
end;

type
  { A connection to a socket of the test's own. }
  TPairedConnection = record
    Connection: THTTPConnection;
    Peer: cint;
    { The connection was closed. }
    function IsClosed: Boolean;
  end;

function TPairedConnection.IsClosed: Boolean;
var
  Received: Byte;
begin
  Result := HasPendingInput(Peer) and
    (fpRecv(Peer, @Received, SizeOf(Received), 0) = 0);
end;

function PairConnection(const AOrigin: string): TPairedConnection;
var
  Pair: array[0..1] of cint;
begin
  if fpSocketPair(AF_UNIX, SOCK_STREAM, 0, @Pair[0]) <> 0 then
    raise Exception.Create('socketpair failed');
  Result.Connection := THTTPConnection.Create(AOrigin, '127.0.0.1', Pair[0]);
  Result.Peer := Pair[1];
end;

procedure THTTPClientTests.TestIdleConnectionsAreLimited;
const
  A_SECOND = Int64(1000000000);
var
  I: Integer;
  Pairs: array[0..IDLE_CONNECTIONS_MAXIMUM] of TPairedConnection;
  Pool: THTTPConnectionPool;
begin
  Pool := THTTPConnectionPool.Create;
  try
    for I := 0 to High(Pairs) do
    begin
      Pairs[I] := PairConnection('http://' + IntToStr(I));
      Pool.Give(Pairs[I].Connection);
    end;
    { One too many: the one idle the longest is closed. }
    Expect<Boolean>(Pairs[0].IsClosed).ToBe(True);
    Expect<Boolean>(Pairs[1].IsClosed).ToBe(False);
    Expect<Boolean>(Pool.Take('http://0') = nil).ToBe(True);

    { Two that were idle too long are closed by the next request, whatever
      its origin. }
    for I := 1 to 2 do
      Pairs[I].Connection.IdleSinceNanoseconds := GetNanoseconds -
        (IDLE_CONNECTION_LIMIT_SECONDS + 1) * A_SECOND;
    Expect<Boolean>(Pool.Take('http://1') = nil).ToBe(True);
    Expect<Boolean>(Pairs[1].IsClosed).ToBe(True);
    Expect<Boolean>(Pairs[2].IsClosed).ToBe(True);

    { One idle for almost as long as it may be is used. }
    Pairs[3].Connection.IdleSinceNanoseconds := GetNanoseconds -
      (IDLE_CONNECTION_LIMIT_SECONDS - 5) * A_SECOND;
    Expect<Boolean>(Pool.Take('http://3') = Pairs[3].Connection).ToBe(True);
    Expect<Boolean>(Pool.Take('http://3') = nil).ToBe(True);

    { A request that leaves its connection closes them too. }
    Pairs[4].Connection.IdleSinceNanoseconds := GetNanoseconds -
      (IDLE_CONNECTION_LIMIT_SECONDS + 1) * A_SECOND;
    Pool.Give(Pairs[3].Connection);
    Expect<Boolean>(Pairs[4].IsClosed).ToBe(True);
    Expect<Boolean>(Pairs[3].IsClosed).ToBe(False);
  finally
    Pool.Free;
    for I := 0 to High(Pairs) do
      CloseSocket(Pairs[I].Peer);
  end;
end;

{$IF DEFINED(UNIX) AND NOT DEFINED(DARWIN)}
procedure THTTPClientTests.TestIdleHTTP2ConnectionsAreLimited;
var
  Index: Integer;
  Pairs: array[0..IDLE_CONNECTIONS_MAXIMUM] of TPairedConnection;
  Pool: THTTPConnectionPool;
  Shared: array[0..IDLE_CONNECTIONS_MAXIMUM] of THTTP2Connection;
begin
  Pool := THTTPConnectionPool.Create;
  try
    for Index := 0 to High(Pairs) do
    begin
      Pairs[Index] := PairConnection('https://' + IntToStr(Index));
      Shared[Index] := THTTP2Connection.Create(Pairs[Index].Connection);
      Pool.Offer(Shared[Index]);
    end;
    { As many as are in use at once stay open; the one that is idle first is
      closed when the last one becomes idle too. }
    for Index := 0 to High(Pairs) - 1 do
      Pool.EndUse(Shared[Index]);
    Expect<Boolean>(Pairs[0].IsClosed).ToBe(False);
    Pool.EndUse(Shared[High(Pairs)]);
    Expect<Boolean>(Pairs[0].IsClosed).ToBe(True);
    Expect<Boolean>(Pairs[1].IsClosed).ToBe(False);
    Expect<Boolean>(Pairs[High(Pairs)].IsClosed).ToBe(False);
  finally
    Pool.Free;
    for Index := 0 to High(Pairs) do
      CloseSocket(Pairs[Index].Peer);
  end;
end;

{ A connection starts with what the last one to its server learnt. }
procedure THTTPClientTests.TestHTTP2StreamLimitIsRemembered;
var
  Fixture: THTTP2Fixture;

  { The limit another connection starts with, once a request on the open one
    was answered. }
  function StartLimit(const APath: string): Int64;
  var
    IsOpener, IsSettled: Boolean;
    Other: THTTP2Connection;
    Pair: TPairedConnection;
    Pool: THTTPConnectionPool;
  begin
    Expect<string>(Fixture.Fetch(APath)).ToBe('200 ok');
    Pool := Fixture.Policy.Connections as THTTPConnectionPool;
    Pool.EndUse(Pool.Share(Fixture.URL(''), 0, nil, IsOpener));
    Pair := PairConnection(Fixture.URL(''));
    Other := THTTP2Connection.Create(Pair.Connection);
    Pool.Offer(Other);
    Result := Other.StreamsMaximum(IsSettled);
    Expect<Boolean>(IsSettled).ToBe(False);
    Pool.EndUse(Other);
    CloseSocket(Pair.Peer);
  end;

begin
  Fixture := THTTP2Fixture.Create(1);
  try
    Expect<Int64>(StartLimit('/ok')).ToBe(1);
  finally
    Fixture.Free;
  end;
  { The server allowed one, and then more. }
  Fixture := THTTP2Fixture.Create(1);
  try
    Expect<string>(Fixture.Fetch('/ok')).ToBe('200 ok');
    Expect<Int64>(StartLimit('/more')).ToBe(MORE_STREAMS);
  finally
    Fixture.Free;
  end;
end;

{$IFEND}

procedure THTTPClientTests.TestClosedConnectionsKeepNothing;
var
  Idle, Used: TPairedConnection;
  Pool: THTTPConnectionPool;
begin
  Pool := THTTPConnectionPool.Create;
  try
    Idle := PairConnection('http://idle');
    Used := PairConnection('http://used');
    Pool.Give(Idle.Connection);
    Pool.Close;
    Expect<Boolean>(Idle.IsClosed).ToBe(True);
    { The request that still used one gives it back to a closed pool. }
    Expect<Boolean>(Used.IsClosed).ToBe(False);
    Pool.Give(Used.Connection);
    Expect<Boolean>(Used.IsClosed).ToBe(True);
    CloseSocket(Idle.Peer);
    CloseSocket(Used.Peer);
  finally
    Pool.Free;
  end;
end;

{$IFDEF LINUX}
procedure THTTPClientTests.TestReusedHopChecksTheApprovedIPv6Winner;
var
  Gate: THopGate;
  Policy: THTTPRequestPolicy;
  Server: TKeepAliveServer;
  IPv4Listener, IPv6Listener: cint;
  Port: Word;
  DenyIPv4: Boolean;
begin
  for DenyIPv4 := False to True do
  begin
    { With a grant, bind IPv4 without listening so it fails and IPv6
      wins the race. Without a grant, a listening IPv4 socket would
      reveal any connection attempted before the denial. }
    CreateLoopbackPortPair(IPv4Listener, IPv6Listener, Port, DenyIPv4);
    try
      Server := TKeepAliveServer.Create([KEEP_ALIVE_HOP, KEEP_ALIVE_DONE],
        IPv6Listener, Port);
      try
        Gate := THopGate.Create;
        try
          if DenyIPv4 then
            Gate.DenyAddressCheck := 1;
          Policy := DefaultHTTPPolicy;
          Policy.HostCheck := Gate.Check;
          Expect<string>(FetchKeepAlive(Server, Policy, False, 'localhost'))
            .ToBe('200|ok');
          Server.WaitFor;
          Expect<string>(Gate.CheckedAddresses).ToBe('127.0.0.1;::1;::1;');
          Expect<Integer>(Server.Connections).ToBe(1);
          if DenyIPv4 then
            Expect<Boolean>(HasPendingInput(IPv4Listener)).ToBe(False);
        finally
          Gate.Free;
        end;
      finally
        Server.Free;
      end;
    finally
      CloseSocket(IPv4Listener);
      { Still open only when the server never took it over }
      if IPv6Listener >= 0 then
        CloseSocket(IPv6Listener);
    end;
  end;
end;
{$ENDIF}

procedure THTTPClientTests.TestReportsEachHop;
const
  URL = 'http://127.0.0.1:%d/%s';
var
  Answer: RawByteString;
  Exchange: THTTPExchange;
  Log: TExchangeLog;
  Policy: THTTPRequestPolicy;
  Server: TKeepAliveServer;
begin
  Answer := CodedResponse('gzip', CODED_TEXT_GZIP);
  Log := TExchangeLog.Create;
  Server := TKeepAliveServer.Create(['HTTP/1.1 303 See Other'#13#10 +
    'Location: /next'#13#10'Content-Length: 0'#13#10#13#10,
    KEEP_ALIVE_HOP, Answer]);
  try
    Policy := DefaultHTTPPolicy;
    Policy.OnExchange := Log.Add;
    HTTPPost(Format(URL + '#part', [Server.Port, 'start']), nil,
      TBytes.Create(1, 2, 3), nil, 5000, Policy);
    Server.WaitFor;
    Expect<string>(Log.Summary).ToBe(
      'POST 303 new LC-SWR|GET 302 reused ---SWR|GET 200 reused ---SWR');

    Exchange := Log.Exchanges[0];
    Expect<string>(Exchange.URL).ToBe(Format(URL, [Server.Port, 'start']));
    Expect<string>(FindHeader(Exchange.RequestHeaders, 'host'))
      .ToBe(Format('127.0.0.1:%d', [Server.Port]));
    Expect<string>(FindHeader(Exchange.RequestHeaders, 'accept-encoding'))
      .ToBe('gzip, deflate');
    Expect<string>(FindHeader(Exchange.RequestHeaders, 'content-length'))
      .ToBe('3');
    Expect<Integer>(Exchange.RequestBodyBytes).ToBe(3);
    Expect<string>(FindHeader(Exchange.ResponseHeaders, 'location'))
      .ToBe('/next');

    Exchange := Log.Exchanges[2];
    Expect<string>(Exchange.RemoteAddress).ToBe('127.0.0.1');
    Expect<string>(Exchange.ResponseProtocol).ToBe('HTTP/1.1');
    Expect<string>(Exchange.StatusText).ToBe('OK');
    // the body as it was received: the script's is longer
    Expect<Integer>(Exchange.ResponseBodyBytes)
      .ToBe(Length(CODED_TEXT_GZIP) div 2);
    Expect<Integer>(Exchange.ResponseHeaderBytes)
      .ToBe(Length(Answer) - Exchange.ResponseBodyBytes);
    Expect<string>(Exchange.Error).ToBe('');
  finally
    Server.Free;
    Log.Free;
  end;
end;

procedure THTTPClientTests.TestReportsAReplacedConnectionOnce;
var
  Gate: THopGate;
  Log: TExchangeLog;
  Policy: THTTPRequestPolicy;
  Server: TKeepAliveServer;
  StartedAt: Int64;
begin
  Log := TExchangeLog.Create;
  Gate := THopGate.Create;
  { called as the second hop is first tried, on the connection it lost }
  Gate.OnRedirectHop := Log.MarkTime;
  Server := TKeepAliveServer.Create(['{close}' + KEEP_ALIVE_HOP,
    KEEP_ALIVE_DONE]);
  try
    Policy := DefaultHTTPPolicy;
    Policy.HostCheck := Gate.Check;
    Policy.OnExchange := Log.Add;
    StartedAt := GetEpochNanoseconds;
    HTTPGet(Format('http://127.0.0.1:%d/', [Server.Port]), nil, nil, 5000,
      Policy);
    Server.WaitFor;
    Expect<string>(Log.Summary).ToBe(
      'GET 302 new LC-SWR|GET 200 new LC-SWR');
    Expect<Boolean>(Log.Exchanges[1].StartedNanoseconds <= Log.MarkedTime)
      .ToBe(True);
    Expect<Boolean>((Log.Exchanges[0].StartedEpochNanoseconds >= StartedAt) and
      (Log.Exchanges[1].StartedEpochNanoseconds <= GetEpochNanoseconds))
      .ToBe(True);
  finally
    Server.Free;
    Gate.Free;
    Log.Free;
  end;
end;

procedure THTTPClientTests.TestReportsAHopRefusedAsItIsMadeAgain;
var
  Gate: THopGate;
  Log: TExchangeLog;
  Outcome: string;
  Policy: THTTPRequestPolicy;
  Server: TKeepAliveServer;
begin
  Log := TExchangeLog.Create;
  Gate := THopGate.Create;
  { the first hop, the second on the connection it lost, and that one again }
  Gate.DenyAddressCheck := 3;
  Server := TKeepAliveServer.Create(['{close}' + KEEP_ALIVE_HOP]);
  try
    Policy := DefaultHTTPPolicy;
    Policy.HostCheck := Gate.Check;
    Policy.OnExchange := Log.Add;
    Outcome := 'answered';
    try
      HTTPGet(Format('http://127.0.0.1:%d/', [Server.Port]), nil, nil, 5000,
        Policy);
    except
      on E: EHTTPDestinationDenied do
        Outcome := E.Scope;
    end;
    Server.WaitFor;
    Expect<string>(Log.Summary).ToBe('GET 302 new LC-SWR|GET 0 new L-----');
    Expect<string>(Log.Exchanges[1].DeniedScope).ToBe(Outcome);
    { its name was not asked for again }
    Expect<Integer>(Gate.NameChecks).ToBe(2);
    Expect<Integer>(Length(Log.Exchanges[1].RequestHeaders)).ToBe(0);
    Expect<Integer>(Log.Exchanges[1].RequestHeaderBytes).ToBe(0);
    Expect<string>(Log.Exchanges[1].RemoteAddress).ToBe('');
  finally
    Server.Free;
    Gate.Free;
    Log.Free;
  end;
end;

procedure THTTPClientTests.TestReportsACancelBetweenHops;
var
  Log: TExchangeLog;
  Policy: THTTPRequestPolicy;
  Response: THTTPResponse;
  Server: TCannedResponseServer;
begin
  Log := TExchangeLog.Create;
  Log.Cancellation := TNetworkCancellation.Create;
  Policy := DefaultHTTPPolicy;
  Policy.Cancellation := Log.Cancellation;
  Policy.OnExchange := Log.Add;
  Server := TCannedResponseServer.Create([
    'HTTP/1.1 302 Found'#13#10'Location: /next'#13#10 +
    'Content-Length: 0'#13#10'Connection: close'#13#10#13#10]);
  try
    Expect<string>(FetchStart(Server, Policy, Response))
      .ToBe('error: HTTP request cancelled');
    Server.WaitFor;
    Expect<string>(Log.Summary).ToBe('GET 302 new LC-SWR|GET 0 new ------');
    Expect<string>(Log.Exchanges[0].Error).ToBe('');
    Expect<string>(Log.Exchanges[1].Error).ToBe('HTTP request cancelled');
  finally
    Server.Free;
    Log.Cancellation.Release;
    Log.Free;
  end;
end;

procedure THTTPClientTests.TestReportsNoHopForAURLThatDoesNotParse;
const
  URLS: array[0..1] of string = ('not a url', 'ftp://127.0.0.1/file');
var
  Log: TExchangeLog;
  Outcome: string;
  Policy: THTTPRequestPolicy;
  URLIndex: Integer;
begin
  Log := TExchangeLog.Create;
  try
    Policy := DefaultHTTPPolicy;
    Policy.OnExchange := Log.Add;
    for URLIndex := Low(URLS) to High(URLS) do
    begin
      Outcome := 'answered';
      try
        HTTPGet(URLS[URLIndex], nil, nil, 5000, Policy);
      except
        on E: EHTTPError do
          Outcome := 'refused';
      end;
      Expect<string>(Outcome).ToBe('refused');
    end;
    Expect<string>(Log.Summary).ToBe('');
  finally
    Log.Free;
  end;
end;

procedure THTTPClientTests.TestReportsAFailedHop;
var
  Log: TExchangeLog;
  Policy: THTTPRequestPolicy;
  Response: THTTPResponse;
  Server: TCannedResponseServer;
begin
  Log := TExchangeLog.Create;
  try
    Policy := DefaultHTTPPolicy;
    Policy.OnExchange := Log.Add;
    Server := TCannedResponseServer.Create([
      'HTTP/1.1 200 OK'#13#10'Content-Length: 10'#13#10#13#10'abc', '']);
    try
      Expect<string>(FetchStart(Server, Policy, Response))
        .ToBe('error: HTTP response body ended before its declared length');
      Expect<string>(Log.Summary).ToBe('GET 200 new LC-SWR');
      Expect<string>(Log.Exchanges[0].Error)
        .ToBe('HTTP response body ended before its declared length');
      Expect<Integer>(Log.Exchanges[0].ResponseBodyBytes).ToBe(0);

      FetchStart(Server, Policy, Response);
      Server.WaitFor;
      Expect<string>(Log.Summary).ToBe(
        'GET 200 new LC-SWR|GET 0 new LC-SW-');
    finally
      Server.Free;
    end;
  finally
    Log.Free;
  end;
end;

procedure THTTPClientTests.TestReportsARefusedHop;
var
  Gate: TMethodHopGate;
  Log: TExchangeLog;
  Policy: THTTPRequestPolicy;
begin
  Log := TExchangeLog.Create;
  Gate := TMethodHopGate.Create;
  try
    Gate.AllowNamePost := False;
    Gate.ReportMethodDenied := True;
    Policy := DefaultHTTPPolicy;
    Policy.MethodHostCheck := Gate.Check;
    Policy.OnExchange := Log.Add;
    try
      HTTPPost('http://127.0.0.1:18080/submit', nil, nil, nil, 5000, Policy);
    except
      on E: EHTTPDestinationDenied do
        Expect<string>(Log.Exchanges[0].Error).ToBe(E.Message);
    end;
    Expect<string>(Log.Summary).ToBe('POST 0 new ------');
    Expect<string>(Log.Exchanges[0].DeniedScope)
      .ToBe('POST 127.0.0.1:18080');
    Expect<string>(Log.Exchanges[0].RemoteAddress).ToBe('');
    Expect<Integer>(Length(Log.Exchanges[0].RequestHeaders)).ToBe(0);

    // refused by its address: the lookup was made and is timed
    Log.Exchanges := nil;
    Gate.AllowNamePost := True;
    Gate.AllowAddressPost := False;
    try
      HTTPPost('http://127.0.0.1:18080/submit', nil, nil, nil, 5000, Policy);
    except
      on E: EHTTPDestinationDenied do
        Expect<string>(Log.Exchanges[0].Error).ToBe(E.Message);
    end;
    Expect<string>(Log.Summary).ToBe('POST 0 new L-----');
    Expect<string>(Log.Exchanges[0].DeniedScope)
      .ToBe('POST 127.0.0.1:18080');
    Expect<string>(Log.Exchanges[0].RemoteAddress).ToBe('');
  finally
    Gate.Free;
    Log.Free;
  end;
end;

procedure THTTPClientTests.TestReportsWhyARequestEndedAtAHop;
const
  UNPARSABLE_LOCATION = 'HTTP/1.1 302 Found'#13#10'Location: http://['#13#10 +
    'Content-Length: 0'#13#10'Connection: close'#13#10#13#10;
  REDIRECTS = 21;
var
  Response: THTTPResponse;

  { Fetches from AServer, which it frees, under AMode, expecting the last hop
    alone to carry the request's error. }
  procedure ExpectLastHop(const AServer: TCannedResponseServer;
    const AMode: THTTPRedirectMode; const AHops: Integer;
    const ALast, AError: string);
  var
    I: Integer;
    Last: THTTPExchange;
    Log: TExchangeLog;
    Policy: THTTPRequestPolicy;
  begin
    Log := TExchangeLog.Create;
    try
      Policy := RedirectPolicy(AMode);
      Policy.OnExchange := Log.Add;
      Expect<string>(FetchStart(AServer, Policy, Response))
        .ToBe('error: ' + AError);
      AServer.WaitFor;
      Expect<Integer>(Length(Log.Exchanges)).ToBe(AHops);
      for I := 0 to AHops - 2 do
        Expect<string>(Log.Exchanges[I].Error).ToBe('');
      Last := Log.Exchanges[AHops - 1];
      Expect<string>(Last.Error).ToBe(AError);
      Expect<Integer>(Last.RequestHeaderBytes)
        .ToBe(Length(AServer.RequestHead(AHops)));
      Log.Exchanges := [Last];
      Expect<string>(Log.Summary).ToBe(ALast);
    finally
      Log.Free;
      AServer.Free;
    end;
  end;

begin
  ExpectLastHop(TCannedResponseServer.Create([REDIRECT_TO_NEXT]), hrmError, 1,
    'GET 302 new LC-SWR',
    'redirect refused: the request''s redirect mode is "error"');
  ExpectLastHop(CannedServer(RedirectChain(REDIRECTS, False)), hrmFollow,
    REDIRECTS, 'GET 307 new LC-SWR',
    'redirect limit exceeded: more than 20 redirects');
  ExpectLastHop(TCannedResponseServer.Create([UNPARSABLE_LOCATION]),
    hrmFollow, 1, 'GET 302 new LC-SWR', 'Invalid URL: malformed redirect location');
  ExpectLastHop(TCannedResponseServer.Create([CodedResponse('gzip', '00')]),
    hrmFollow, 1, 'GET 200 new LC-SWR',
    'HTTP response body could not be decoded: the data ends too early');
end;

{ The credentials a redirect to another origin leaves behind are in the
  record of the hop that carried them and in no other. }
procedure THTTPClientTests.TestReportsTheHeadersOfEachOrigin;
var
  Headers: THTTPHeaders;
  Log: TExchangeLog;
  Policy: THTTPRequestPolicy;
  Server: TKeepAliveServer;
begin
  Log := TExchangeLog.Create;
  Server := TKeepAliveServer.Create(['HTTP/1.1 302 Found'#13#10 +
    'Location: http://localhost:{port}/other'#13#10 +
    'X-Mixed-Case:  kept  '#13#10'Content-Length: 0'#13#10#13#10,
    KEEP_ALIVE_DONE]);
  try
    SetLength(Headers, 1);
    Headers[0].Name := 'Authorization';
    Headers[0].Value := 'Bearer secret';
    Policy := DefaultHTTPPolicy;
    Policy.OnExchange := Log.Add;
    HTTPGet(Format('http://127.0.0.1:%d/', [Server.Port]), Headers, nil, 5000,
      Policy);
    Server.WaitFor;
    Expect<string>(Log.Summary).ToBe('GET 302 new LC-SWR|GET 200 new LC-SWR');
    Expect<string>(FindHeader(Log.Exchanges[0].RequestHeaders,
      'authorization')).ToBe('Bearer secret');
    Expect<string>(FindHeader(Log.Exchanges[1].RequestHeaders,
      'authorization')).ToBe('');
    Expect<string>(Log.Exchanges[0].ResponseHeaders[1].Name)
      .ToBe('x-mixed-case');
    Expect<string>(Log.Exchanges[0].ResponseHeaders[1].Value).ToBe('kept');
  finally
    Server.Free;
    Log.Free;
  end;
end;
{$ENDIF}

{ HTML Standard, same origin: scheme, host and port. An HTTPS-to-HTTP
  redirect changes the scheme, so it is another origin even on the same
  host and port. }
procedure THTTPClientTests.TestComparesOrigins;
begin
  Expect<Boolean>(IsSameHTTPOrigin('https://h.example/a',
    'https://H.EXAMPLE:443/b?c')).ToBe(True);
  Expect<Boolean>(IsSameHTTPOrigin('http://h.example/a',
    'http://h.example:80/')).ToBe(True);
  Expect<Boolean>(IsSameHTTPOrigin('https://h.example/a',
    'http://h.example/a')).ToBe(False);
  Expect<Boolean>(IsSameHTTPOrigin('https://h.example:8443/a',
    'http://h.example:8443/a')).ToBe(False);
  Expect<Boolean>(IsSameHTTPOrigin('http://h.example/a',
    'https://h.example/a')).ToBe(False);
  Expect<Boolean>(IsSameHTTPOrigin('https://h.example/a',
    'https://h.example:8443/a')).ToBe(False);
  Expect<Boolean>(IsSameHTTPOrigin('https://h.example/a',
    'https://other.example/a')).ToBe(False);
  Expect<Boolean>(IsSameHTTPOrigin('https://h.example/a',
    'https://sub.h.example/a')).ToBe(False);
end;

{ The ranges the net capability refuses unless `private` or an explicit
  address names them (ADR 0122).
  169.254.169.254 is called out explicitly because the cloud
  instance-metadata endpoint is the payload SSRF is usually aiming at. }
procedure THTTPClientTests.TestClassifiesPrivateAddressRanges;
begin
  Expect<Boolean>(IsPrivateNetworkAddress('10.0.0.1')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('10.255.255.255')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('172.16.0.1')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('172.31.255.254')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('192.168.1.1')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('127.0.0.1')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('169.254.169.254')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('100.64.0.1')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('0.0.0.0')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('224.0.0.1')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('::1')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('fd00::1')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('fe80::1')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('[::1]')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('::')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('::127.0.0.1')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('::ffff:7f00:1')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('::ffff:169.254.169.254')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('fc00::1')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('fdff:ffff::1')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('febf::1')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('fec0::1')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('ff02::1')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('64:ff9b::192.168.0.1')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('64:ff9b:1::1')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('2002:a9fe:a9fe::1')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('100::1')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('100:0:0:1::1')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('2001::1')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('2001:1::4')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('2001:2::1')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('2001:4:113::1')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('2001:10::1')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('2001:40::1')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('2001:db8::1')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('3fff:fff::1')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('3ffe::1')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('5f00::1')).ToBe(True);
end;

{ The boundaries matter as much as the ranges: 172.15 and 172.32 sit just
  outside 172.16/12, and 11.x / 192.169.x are the neighbours of 10/8 and
  192.168/16. An off-by-one here silently blocks legitimate traffic. }
procedure THTTPClientTests.TestClassifiesPublicAddressesAsRoutable;
begin
  Expect<Boolean>(IsPrivateNetworkAddress('8.8.8.8')).ToBe(False);
  Expect<Boolean>(IsPrivateNetworkAddress('1.1.1.1')).ToBe(False);
  Expect<Boolean>(IsPrivateNetworkAddress('172.15.255.255')).ToBe(False);
  Expect<Boolean>(IsPrivateNetworkAddress('172.32.0.1')).ToBe(False);
  Expect<Boolean>(IsPrivateNetworkAddress('11.0.0.1')).ToBe(False);
  Expect<Boolean>(IsPrivateNetworkAddress('192.169.0.1')).ToBe(False);
  Expect<Boolean>(IsPrivateNetworkAddress('100.63.255.255')).ToBe(False);
  Expect<Boolean>(IsPrivateNetworkAddress('100.128.0.1')).ToBe(False);
  Expect<Boolean>(IsPrivateNetworkAddress('2606:4700::1111')).ToBe(False);
  Expect<Boolean>(IsPrivateNetworkAddress('::ffff:8.8.8.8')).ToBe(False);
  Expect<Boolean>(IsPrivateNetworkAddress('64:ff9b::8.8.8.8')).ToBe(False);
  Expect<Boolean>(IsPrivateNetworkAddress('2002:0808:0808::1')).ToBe(False);
  Expect<Boolean>(IsPrivateNetworkAddress('2001:1::1')).ToBe(False);
  Expect<Boolean>(IsPrivateNetworkAddress('2001:1::2')).ToBe(False);
  Expect<Boolean>(IsPrivateNetworkAddress('2001:1::3')).ToBe(False);
  Expect<Boolean>(IsPrivateNetworkAddress('2001:3::1')).ToBe(False);
  Expect<Boolean>(IsPrivateNetworkAddress('2001:4:112::1')).ToBe(False);
  Expect<Boolean>(IsPrivateNetworkAddress('2001:2f::1')).ToBe(False);
  Expect<Boolean>(IsPrivateNetworkAddress('2001:3f::1')).ToBe(False);
  Expect<Boolean>(IsPrivateNetworkAddress('2001:200::1')).ToBe(False);
  Expect<Boolean>(IsPrivateNetworkAddress('2001:db9::1')).ToBe(False);
  Expect<Boolean>(IsPrivateNetworkAddress('2620:4f:8000::1')).ToBe(False);
  Expect<Boolean>(IsPrivateNetworkAddress('3fff:1000::1')).ToBe(False);
end;

{ Shortened and hex IPv4 forms are the classic way to smuggle loopback past
  a textual filter. The classifier must not silently reinterpret them as
  routable — anything it cannot parse as four decimal octets is refused. }
procedure THTTPClientTests.TestRejectsObfuscatedLoopbackForms;
begin
  Expect<Boolean>(IsPrivateNetworkAddress('127.1')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('0x7f.0.0.1')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('2130706433')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('localhost')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('999.1.1.1')).ToBe(True);
  Expect<Boolean>(IsPrivateNetworkAddress('1.2.3.4.5')).ToBe(True);
end;

{ A literal target must round-trip unchanged and perform no lookup, so
  pinning never introduces DNS traffic for a request that had none. }
{ RFC 6761 section 6.3: `localhost` and every name under it are loopback,
  answered without asking the platform resolver, whose view of them differs
  per platform (and is absent for subdomains). }
procedure THTTPClientTests.TestResolvesLocalhostNamesToLoopback;
begin
  Expect<string>(ResolveHostToAddress('localhost')).ToBe('127.0.0.1');
  Expect<string>(ResolveHostToAddress('LOCALHOST.')).ToBe('127.0.0.1');
  Expect<string>(ResolveHostToAddress('app.localhost')).ToBe('127.0.0.1');
  Expect<Boolean>(IsPrivateNetworkAddress(
    ResolveHostToAddress('app.localhost'))).ToBe(True);
end;

{ RFC 6761 section 6.4: an .invalid name fails with the client's own
  message, the one ResolveHostAddresses raises before it calls getaddrinfo,
  rather than the platform resolver's. A resolver asked for the name can take
  as long as its DNS servers do to answer (issue #2357). Which names count is
  checked on IsInvalidHostName itself, so no case needs the network. }
procedure THTTPClientTests.TestRefusesInvalidNamesWithoutALookup;

  function RefusalOf(const AHost: string): string;
  begin
    Result := '';
    try
      ResolveHostToAddress(AHost);
    except
      on E: EHTTPError do
        Result := E.Message;
    end;
  end;

  function RequestRefusalOf(const AURL: string): string;
  var
    Headers: THTTPHeaders;
  begin
    Result := '';
    SetLength(Headers, 0);
    try
      HTTPGet(AURL, Headers, nil, 0);
    except
      on E: EHTTPError do
        Result := E.Message;
    end;
  end;

begin
  Expect<string>(RefusalOf('cli.invalid')).ToBe(
    'Failed to resolve host: cli.invalid (an .invalid name never resolves)');
  Expect<string>(RefusalOf('invalid')).ToBe(
    'Failed to resolve host: invalid (an .invalid name never resolves)');
  Expect<string>(RefusalOf('A.B.INVALID.')).ToBe(
    'Failed to resolve host: A.B.INVALID. (an .invalid name never resolves)');
  Expect<string>(RequestRefusalOf('http://cli.invalid/')).ToBe(
    'Failed to resolve host: cli.invalid (an .invalid name never resolves)');
  Expect<Boolean>(IsInvalidHostName('invalid')).ToBe(True);
  Expect<Boolean>(IsInvalidHostName('invalid.')).ToBe(True);
  Expect<Boolean>(IsInvalidHostName('cli.invalid')).ToBe(True);
  Expect<Boolean>(IsInvalidHostName('A.B.INVALID.')).ToBe(True);
  { only a whole last label counts }
  Expect<Boolean>(IsInvalidHostName('')).ToBe(False);
  Expect<Boolean>(IsInvalidHostName('notinvalid')).ToBe(False);
  Expect<Boolean>(IsInvalidHostName('cli-invalid')).ToBe(False);
  Expect<Boolean>(IsInvalidHostName('invalidx')).ToBe(False);
  Expect<Boolean>(IsInvalidHostName('invalid.example')).ToBe(False);
  Expect<Boolean>(IsInvalidHostName('example.invalid.test')).ToBe(False);
  Expect<Boolean>(IsInvalidHostName('cli.invalid..')).ToBe(False);
end;

{ On Windows, check that the system resolver returns a parseable numeric
  address for the computer's name. Either address family is valid. }
procedure THTTPClientTests.TestResolvesAHostNameToAnAddress;
var
  Address, Name: string;
  IP: TNetworkAddress;
begin
  {$IFDEF MSWINDOWS}
  Name := GetEnvironmentVariable('COMPUTERNAME');
  {$ELSE}
  Name := '';
  {$ENDIF}
  if Name = '' then
  begin
    Expect<Boolean>(True).ToBe(True);
    Exit;
  end;
  Address := ResolveHostToAddress(Name);
  Expect<Boolean>(TryParseIPAddress(Address, IP)).ToBe(True);
end;

{$IFDEF UNIX}
{ Resolution goes through the platform resolver, which consults the hosts
  file; FPC's NetDB DNS client did not, so this name failed to resolve
  (issue #1565). }
procedure THTTPClientTests.TestResolvesAHostsFileName;
var
  Resolved, Listed: TNetworkAddress;
  AddressText: string;
  Found: Boolean;
begin
  if GHostsFileAddresses.Count = 0 then
    raise Exception.CreateFmt(
      'GOCCIA_HOSTS_FILE_FIXTURE names %s, which /etc/hosts does not list',
      [GHostsFileName]);
  Found := False;
  if TryParseIPAddress(ResolveHostToAddress(GHostsFileName), Resolved) then
    for AddressText in GHostsFileAddresses do
      if TryParseIPAddress(AddressText, Listed) and
         AddressesEqual(Resolved, Listed) then
      begin
        Found := True;
        Break;
      end;
  Expect<Boolean>(Found).ToBe(True);
end;
{$ENDIF}

procedure THTTPClientTests.TestResolvesLiteralAddressWithoutLookup;
begin
  Expect<string>(ResolveHostToAddress('93.184.216.34')).ToBe('93.184.216.34');
  Expect<string>(ResolveHostToAddress('127.0.0.1')).ToBe('127.0.0.1');
  Expect<string>(ResolveHostToAddress('::1')).ToBe('::1');
end;

{ A host that never sets a policy must see exactly the previous behavior:
  private ranges reachable, 8 MiB body ceiling. }
procedure THTTPClientTests.TestDefaultPolicyPreservesHistoricalBehavior;
var
  Policy: THTTPRequestPolicy;
begin
  Policy := DefaultHTTPPolicy;
  Expect<Boolean>(Policy.DenyPrivateRanges).ToBe(False);
  Expect<Integer>(Policy.MaxResponseBytes).ToBe(8 * 1024 * 1024);
  Expect<Boolean>(Policy.RedirectMode = hrmFollow).ToBe(True);
end;

begin
  {$IFDEF UNIX}
  { A test that regresses should fail, not end the process with SIGPIPE:
    the handler keeps the run alive and counts the signal. }
  fpSignal(SIGPIPE, SignalHandler(@CountSigPipe));
  GHostsFileAddresses := TStringList.Create;
  try
  {$ENDIF}
    TestRunnerProgram.AddSuite(THTTPClientTests.Create('HTTP client'));
    TestRunnerProgram.Run;
    ExitCode := TestResultToExitCode;
  {$IFDEF UNIX}
  finally
    GHostsFileAddresses.Free;
  end;
  {$ENDIF}
end.
