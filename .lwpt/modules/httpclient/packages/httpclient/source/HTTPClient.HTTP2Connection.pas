unit HTTPClient.HTTP2Connection;

{ An HTTP/2 connection that several requests use at the same time, each on the
  thread that performs it. The connection has no thread of its own: of the
  threads that wait for a response, one waits for the socket and reads for all
  of them, and hands that role on when its own response has arrived. }

{$I Shared.inc}

interface

uses
  SyncObjs,
  SysUtils,

  HTTPClient.Addresses,
  HTTPClient.Connection,
  HTTPClient.HTTP2Session,
  HTTPClient.Limits,
  HTTPClient.Types;

type
  THTTP2Outcome = (
    { The response arrived whole; or its status did, when it is a redirect the
      request stops at. }
    hoAnswered,
    { The server did nothing with the request: any request may be sent
      again. }
    hoRefused,
    { The connection ended before the response began. }
    hoLost,
    { The request's limits ended it. }
    hoEnded,
    hoFailed);

  THTTP2Response = record
    Outcome: THTTP2Outcome;
    { Why the outcome is hoRefused, hoLost or hoFailed. }
    Error: string;
    { The error is a body larger than the request takes. }
    IsTooLarge: Boolean;
    { These are as THTTP2Stream has them. }
    RequestHeaders: THTTPHeaders;
    RequestHeaderBytes: Integer;
    StatusCode: Integer;
    Headers: THTTPHeaders;
    HeaderBytes: Integer;
    Body: TBytes;
    SentNanoseconds, AnsweredNanoseconds, FinishedNanoseconds: Int64;
    { The connection had answered another request before this one began. }
    FollowedAnother: Boolean;
  end;

  { A thread that waits for its response. }
  THTTP2Waiter = class
  public
    Stream: THTTP2Stream;
    StopsAtRedirect: Boolean;
    { nil until the thread waits for another one that reads: a program with one
      thread needs no thread manager. }
    Event: TEvent;
    destructor Destroy; override;

    function IsDone: Boolean;
    procedure Wake;
  end;

  THTTP2Use = (
    { The caller has the connection until EndUse. }
    huGranted,
    { As many requests use it as the server allows. }
    huFull,
    { It takes no more requests. }
    huEnding);

  { Counted references: a pool holds one while it offers the connection, and
    each use another. The last Release closes it. }
  THTTP2Connection = class
  private
    FReferenceCount: Integer;
    { Guards everything below. }
    FLock: TRTLCriticalSection;
    FConnection: THTTPConnection;
    FSession: THTTP2Session;
    FUses: Integer;
    FHasAnswered: Boolean;
    FIdleSinceNanoseconds: Int64;
    FWaiters: array of THTTP2Waiter;
    { A thread waits for the socket, without the lock, and will read. }
    FIsAwaited: Boolean;
    { The bytes being sent. }
    FOutput: TBytes;
    FOutputOffset: Integer;
    { The last write, or read, ended because the socket had no room. }
    FWriteNeedsRoom, FReadNeedsRoom: Boolean;
    FInput: TBytes;
    procedure Lose(const AError: string);
    procedure SendOutput;
    function ReadInput: Boolean;
    procedure WakeWaiters;
    procedure Await(const AWaiter: THTTP2Waiter;
      const AMilliseconds: Integer);
  public
    { Takes over AConnection, whose TLS handshake chose HTTP/2. The caller has
      the first use. AMaximumHeaderBytes limits each response's fields. }
    constructor Create(const AConnection: THTTPConnection;
      const AMaximumHeaderBytes: Integer);
    destructor Destroy; override;
    procedure AddReference;
    procedure Release;

    { Reads what arrived since the last use, and asks for another one. }
    function TryUse: THTTP2Use;
    { The requests at once that the server allows: AIsSettled once it has said
      so, and before what an earlier connection to it says about that. }
    function StreamsMaximum(out AIsSettled: Boolean): Int64;
    procedure ExpectStreamsMaximum(const ACount: Int64);
    { Ends a use and releases its reference. }
    procedure EndUse;
    { Performs one request of a use. AStopsAtRedirect: a redirect status is
      the answer, whose body is not waited for. }
    function Perform(const ARequest: THTTP2Request;
      const AStopsAtRedirect: Boolean;
      const ALimits: THTTPRequestLimits): THTTP2Response;

    { When its last use ended, or 0 while it has one. }
    function IdleSinceNanoseconds: Int64;
    function Address: THTTPAddress;
    {$IFDEF HTTPCLIENT_TESTING}
    { Test-only: it was idle for ASeconds longer. }
    procedure Age(const ASeconds: Integer);
    {$ENDIF}
  end;

implementation

uses
  HTTPClient.Clock;

const
  { As much as one TLS record holds, and how many are read before the output
    they led to is sent. }
  INPUT_BYTES = 16 * 1024;
  READS_BEFORE_SENDING = 16;
  { While the server takes no bytes, this many are kept for it before nothing
    more is read from it: it could ask for an answer to every frame. }
  UNSENT_OUTPUT_MAXIMUM = 1024 * 1024;

  { A thread that waits only to send looks this often whether it has to read,
    because no other one is left to. }
  ROLE_POLL_MILLISECONDS = 50;

  CONNECTION_CLOSED_ERROR = 'the server closed the HTTP/2 connection';
  CONNECTION_STALLED_ERROR = 'the HTTP/2 connection cannot go on';
  NO_STREAM_ERROR = 'the HTTP/2 connection takes no more requests';

{ THTTP2Waiter }

destructor THTTP2Waiter.Destroy;
begin
  Event.Free;
  inherited;
end;

function THTTP2Waiter.IsDone: Boolean;
begin
  Result := Stream.IsFinished or
    (StopsAtRedirect and IsHTTPRedirectStatus(Stream.StatusCode));
end;

procedure THTTP2Waiter.Wake;
begin
  if Assigned(Event) then
    Event.SetEvent;
end;

{ THTTP2Connection }

constructor THTTP2Connection.Create(const AConnection: THTTPConnection;
  const AMaximumHeaderBytes: Integer);
begin
  inherited Create;
  FReferenceCount := 1;
  FUses := 1;
  InitCriticalSection(FLock);
  FConnection := AConnection;
  FSession := THTTP2Session.Create(AMaximumHeaderBytes);
  SetLength(FInput, INPUT_BYTES);
end;

destructor THTTP2Connection.Destroy;
begin
  FSession.Free;
  FConnection.Free;
  DoneCriticalSection(FLock);
  inherited;
end;

procedure THTTP2Connection.AddReference;
begin
  InterlockedIncrement(FReferenceCount);
end;

{ The barriers are as in TNetworkCancellation.Release. }
procedure THTTP2Connection.Release;
var
  Remaining: Integer;
begin
  ReadWriteBarrier;
  Remaining := InterlockedDecrement(FReferenceCount);
  ReadWriteBarrier;
  if Remaining = 0 then
    Free;
end;

{ The socket is of no more use. Shutting it down ends the wait of the thread
  that reads, when this is another one. }
procedure THTTP2Connection.Lose(const AError: string);
begin
  FOutput := nil;
  FOutputOffset := 0;
  FSession.EndConnection(AError);
  FConnection.ShutDown;
  WakeWaiters;
end;

{ Sends what the session has to send, as far as the socket takes it. }
procedure THTTP2Connection.SendOutput;
var
  Count: Integer;
begin
  FWriteNeedsRoom := False;
  try
    repeat
      if FOutputOffset = Length(FOutput) then
      begin
        FOutput := FSession.TakeOutput;
        FOutputOffset := 0;
        if Length(FOutput) = 0 then
          Exit;
      end;
      Count := FConnection.SendNow(@FOutput[FOutputOffset],
        Length(FOutput) - FOutputOffset);
      if Count > 0 then
        Inc(FOutputOffset, Count);
    until Count <= 0;
    FWriteNeedsRoom := Count = HTTP_WANTS_WRITE;
    if Count = 0 then
      Lose(CONNECTION_CLOSED_ERROR);
  except
    on E: EHTTPError do
      Lose(E.Message);
  end;
end;

{ Reads what has arrived, without waiting; False when nothing had. }
function THTTP2Connection.ReadInput: Boolean;
var
  Count, Reads: Integer;
begin
  Result := False;
  Reads := 0;
  FReadNeedsRoom := False;
  try
    while (Reads < READS_BEFORE_SENDING) and (FSession.Error = '') and
      (FSession.OutputLength < UNSENT_OUTPUT_MAXIMUM) do
    begin
      Count := FConnection.ReceiveNow(FInput);
      FReadNeedsRoom := Count = HTTP_WANTS_WRITE;
      if Count < 0 then
        Break;
      Result := True;
      if Count = 0 then
        Lose(CONNECTION_CLOSED_ERROR)
      else
        FSession.Receive(FInput, Count);
      Inc(Reads);
    end;
  except
    on E: EHTTPError do
    begin
      Result := True;
      Lose(E.Message);
    end;
  end;
  if Result then
    WakeWaiters;
end;

procedure THTTP2Connection.WakeWaiters;
var
  Waiter: THTTP2Waiter;
begin
  for Waiter in FWaiters do
    if Waiter.IsDone then
      Waiter.Wake;
end;

{ Waits, for AMilliseconds at most, until there may be something for AWaiter's
  thread to do. }
procedure THTTP2Connection.Await(const AWaiter: THTTP2Waiter;
  const AMilliseconds: Integer);
var
  Milliseconds: Integer;
  ForRead, ForWrite, WillRead: Boolean;
begin
  if FIsAwaited and not FWriteNeedsRoom then
  begin
    if not Assigned(AWaiter.Event) then
      AWaiter.Event := TEvent.Create(nil, False, False, '');
    LeaveCriticalSection(FLock);
    try
      AWaiter.Event.WaitFor(Cardinal(AMilliseconds));
    finally
      EnterCriticalSection(FLock);
    end;
    Exit;
  end;

  WillRead := not FIsAwaited;
  ForRead := WillRead and (FSession.OutputLength < UNSENT_OUTPUT_MAXIMUM);
  ForWrite := FWriteNeedsRoom or FReadNeedsRoom;
  if not ForRead and not ForWrite then
  begin
    { Its output is full, and TLS wants to read before it writes. }
    Lose(CONNECTION_STALLED_ERROR);
    Exit;
  end;
  Milliseconds := AMilliseconds;
  if WillRead then
    FIsAwaited := True
  else if Milliseconds > ROLE_POLL_MILLISECONDS then
    Milliseconds := ROLE_POLL_MILLISECONDS;
  LeaveCriticalSection(FLock);
  try
    FConnection.WaitUntilReady(ForRead, ForWrite, Milliseconds);
  finally
    EnterCriticalSection(FLock);
    if WillRead then
      FIsAwaited := False;
  end;
end;

function THTTP2Connection.TryUse: THTTP2Use;
begin
  EnterCriticalSection(FLock);
  try
    if not FIsAwaited then
    begin
      ReadInput;
      SendOutput;
    end;
    if FSession.IsEnding then
      Exit(huEnding);
    if FUses >= FSession.StreamsMaximum then
      Exit(huFull);
    Inc(FUses);
    AddReference;
    Result := huGranted;
  finally
    LeaveCriticalSection(FLock);
  end;
end;

function THTTP2Connection.StreamsMaximum(out AIsSettled: Boolean): Int64;
begin
  EnterCriticalSection(FLock);
  AIsSettled := FSession.HasPeerSettings;
  Result := FSession.StreamsMaximum;
  LeaveCriticalSection(FLock);
end;

procedure THTTP2Connection.ExpectStreamsMaximum(const ACount: Int64);
begin
  EnterCriticalSection(FLock);
  FSession.ExpectStreamsMaximum(ACount);
  LeaveCriticalSection(FLock);
end;

procedure THTTP2Connection.EndUse;
begin
  EnterCriticalSection(FLock);
  try
    Dec(FUses);
    if FUses = 0 then
      FIdleSinceNanoseconds := MonotonicNanoseconds;
  finally
    LeaveCriticalSection(FLock);
  end;
  Release;
end;

function THTTP2Connection.Perform(const ARequest: THTTP2Request;
  const AStopsAtRedirect: Boolean;
  const ALimits: THTTPRequestLimits): THTTP2Response;
var
  IsOver: Boolean;
  Stream: THTTP2Stream;
  Waiter: THTTP2Waiter;

  procedure DropWaiter;
  var
    Index: Integer;
  begin
    for Index := High(FWaiters) downto 0 do
      if FWaiters[Index] = Waiter then
        Delete(FWaiters, Index, 1);
    Waiter.Free;
  end;

begin
  Result := Default(THTTP2Response);
  EnterCriticalSection(FLock);
  try
    if not FSession.CanOpenStream then
    begin
      Result.Outcome := hoRefused;
      Result.Error := NO_STREAM_ERROR;
      Exit;
    end;
    Result.FollowedAnother := FHasAnswered;
    Stream := FSession.OpenStream(ARequest);
    Waiter := THTTP2Waiter.Create;
    Waiter.Stream := Stream;
    Waiter.StopsAtRedirect := AStopsAtRedirect;
    IsOver := False;
    try
      Insert(Waiter, FWaiters, Length(FWaiters));
      repeat
        SendOutput;
        if Waiter.IsDone then
          Break;
        IsOver := ALimits.AreOver;
        if IsOver then
          Break;
        if FIsAwaited or not ReadInput then
          Await(Waiter, ALimits.WaitMilliseconds);
      until Waiter.IsDone;

      Result.RequestHeaders := Stream.RequestHeaders;
      Result.RequestHeaderBytes := Stream.RequestHeaderBytes;
      Result.StatusCode := Stream.StatusCode;
      FHasAnswered := FHasAnswered or (Stream.StatusCode <> 0);
      Result.Headers := Stream.ResponseHeaders;
      Result.HeaderBytes := Stream.ResponseHeaderBytes;
      Result.SentNanoseconds := Stream.SentNanoseconds;
      Result.AnsweredNanoseconds := Stream.AnsweredNanoseconds;
      Result.FinishedNanoseconds := Stream.FinishedNanoseconds;
      Result.Error := Stream.Error;
      Result.IsTooLarge := Stream.IsTooLarge;
      if Stream.IsFinished then
        Result.Body := Stream.ResponseBody;
      if IsOver then
        Result.Outcome := hoEnded
      else if Result.Error = '' then
        Result.Outcome := hoAnswered
      else if Stream.IsRefused then
        Result.Outcome := hoRefused
      else if (Stream.AnsweredNanoseconds = 0) and (FSession.Error <> '') then
        Result.Outcome := hoLost
      else
        Result.Outcome := hoFailed;
    finally
      DropWaiter;
      { Tells the server to stop when the response is not whole. }
      FSession.CloseStream(Stream);
      SendOutput;
      { Another thread reads from now on. When one reads already, no waiting
        thread has unsent bytes: only what is read lets more of a request go,
        and the thread that read it waits until they are written. }
      if not FIsAwaited and (Length(FWaiters) > 0) then
        FWaiters[0].Wake;
    end;
  finally
    LeaveCriticalSection(FLock);
  end;
end;

function THTTP2Connection.IdleSinceNanoseconds: Int64;
begin
  EnterCriticalSection(FLock);
  if FUses = 0 then
    Result := FIdleSinceNanoseconds
  else
    Result := 0;
  LeaveCriticalSection(FLock);
end;

{$IFDEF HTTPCLIENT_TESTING}
procedure THTTP2Connection.Age(const ASeconds: Integer);
begin
  EnterCriticalSection(FLock);
  Dec(FIdleSinceNanoseconds, Int64(ASeconds) * 1000000000);
  LeaveCriticalSection(FLock);
end;
{$ENDIF}

function THTTP2Connection.Address: THTTPAddress;
begin
  Result := FConnection.Address;
end;

end.
