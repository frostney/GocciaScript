unit NetworkCancellation;

// A request's cancellation, which the network client observes between its
// steps and in every wait on a socket. Socket-free, so HTTPTypes can carry
// one in a request policy.

{$I Goccia.inc}

interface

const
  { The longest a socket wait of a request that can be cancelled lasts
    before it observes the cancellation again. }
  NETWORK_CANCELLATION_POLL_MILLISECONDS = 50;

type
  { Cancel is set once, from any thread, and never cleared. The client never
    waits on a socket for longer than NETWORK_CANCELLATION_POLL_MILLISECONDS
    without looking at it, so a cancelled request ends within one poll,
    however silent its server, and closes its sockets as it ends.

    Counted references: the request's owner holds one, and a connection
    attempt that runs on a thread of its own holds another, since that
    thread can outlive the request by up to one poll. The last Release frees
    it. }
  TNetworkCancellation = class
  private
    FCancelled: Integer;
    FReferenceCount: Integer;
  public
    constructor Create;
    procedure AddReference;
    procedure Release;
    procedure Cancel;
    function Cancelled: Boolean;
  end;

{ True when ACancellation is assigned and cancelled. }
function NetworkCancelled(
  const ACancellation: TNetworkCancellation): Boolean;

{ The time a socket wait of AMilliseconds (-1: no limit) may block before it
  next observes ACancellation: AMilliseconds itself without a cancellation,
  and at most NETWORK_CANCELLATION_POLL_MILLISECONDS with one. }
function CancellableWaitMilliseconds(
  const ACancellation: TNetworkCancellation;
  const AMilliseconds: Int64): Int64;
{ Whether ADeadlineNanoseconds (GetNanoseconds; 0: none) has passed. }
function DeadlinePassed(const ADeadlineNanoseconds: Int64): Boolean;
{ Milliseconds left before ADeadlineNanoseconds (GetNanoseconds), rounded up;
  0 when it has passed. Only called with a deadline set. }
function MillisecondsBefore(const ADeadlineNanoseconds: Int64): Int64;
{ The time a wait may block before a request with ADeadlineNanoseconds (0:
  none) and ACancellation has to look at both again; -1: no limit. }
function RequestWaitMilliseconds(const ADeadlineNanoseconds: Int64;
  const ACancellation: TNetworkCancellation): Int64;

implementation

uses
  Goccia.CriticalSections,
  Goccia.TimingUtils;

const
  NANOSECONDS_PER_MILLISECOND = 1000000;

constructor TNetworkCancellation.Create;
begin
  inherited Create;
  FReferenceCount := 1;
end;

procedure TNetworkCancellation.AddReference;
begin
  AtomicIncrementInt32(FReferenceCount);
end;

{ The count drops through the fenced compare-exchange: on a weakly ordered
  target (AArch64) a plain atomic decrement has no fence, so one holder's
  last use could follow the other's free. }
procedure TNetworkCancellation.Release;
var
  Count: Integer;
begin
  repeat
    Count := AtomicLoadInt32(FReferenceCount);
  until AtomicCompareExchangeInt32(FReferenceCount, Count - 1, Count) = Count;
  if Count = 1 then
    Free;
end;

procedure TNetworkCancellation.Cancel;
begin
  AtomicExchangeInt32(FCancelled, 1);
end;

function TNetworkCancellation.Cancelled: Boolean;
begin
  Result := AtomicLoadInt32(FCancelled) <> 0;
end;

function NetworkCancelled(
  const ACancellation: TNetworkCancellation): Boolean;
begin
  Result := Assigned(ACancellation) and ACancellation.Cancelled;
end;

function CancellableWaitMilliseconds(
  const ACancellation: TNetworkCancellation;
  const AMilliseconds: Int64): Int64;
begin
  Result := AMilliseconds;
  if Assigned(ACancellation) and
     ((Result < 0) or (Result > NETWORK_CANCELLATION_POLL_MILLISECONDS)) then
    Result := NETWORK_CANCELLATION_POLL_MILLISECONDS;
end;

function DeadlinePassed(const ADeadlineNanoseconds: Int64): Boolean;
begin
  Result := (ADeadlineNanoseconds <> 0) and
    (GetNanoseconds >= ADeadlineNanoseconds);
end;

function MillisecondsBefore(const ADeadlineNanoseconds: Int64): Int64;
var
  Remaining: Int64;
begin
  Remaining := ADeadlineNanoseconds - GetNanoseconds;
  if Remaining <= 0 then
    Result := 0
  else
    Result := (Remaining + NANOSECONDS_PER_MILLISECOND - 1) div
      NANOSECONDS_PER_MILLISECOND;
end;

function RequestWaitMilliseconds(const ADeadlineNanoseconds: Int64;
  const ACancellation: TNetworkCancellation): Int64;
begin
  if ADeadlineNanoseconds = 0 then
    Result := -1
  else
    Result := MillisecondsBefore(ADeadlineNanoseconds);
  Result := CancellableWaitMilliseconds(ACancellation, Result);
end;

end.
