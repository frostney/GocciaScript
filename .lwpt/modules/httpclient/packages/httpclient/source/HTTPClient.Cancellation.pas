unit HTTPClient.Cancellation;

{ What ends a request before its answer: its deadline, and a cancellation from
  another thread. Every wait on a socket is cut into slices that look at
  both. Uses no sockets, so request options can carry a cancellation. }

{$I Shared.inc}

interface

const
  { The longest a socket wait of a request that can be cancelled lasts before
    it looks at the cancellation again. }
  NETWORK_CANCELLATION_POLL_MILLISECONDS = 50;
  { A deadline that never passes. }
  NO_DEADLINE = High(QWord);

type
  { Cancel is set once, from any thread, and never cleared. A cancelled request
    ends within one poll, however silent its server, and closes its sockets as
    it ends.

    References are counted: whoever creates one holds the first, and each
    holder that may outlive another takes its own. The last Release frees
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
function NetworkCancelled(const ACancellation: TNetworkCancellation): Boolean;

{ How long the next slice of a wait that ends at ADeadline (GetTickCount64)
  may last, given the time ANow: at least 1 ms, at most the poll interval when
  there is a cancellation to watch, and 0 once the deadline has passed. }
function NextWaitMilliseconds(const ANow, ADeadline: QWord;
  const ACancellation: TNetworkCancellation): Integer;

implementation

constructor TNetworkCancellation.Create;
begin
  inherited Create;
  FReferenceCount := 1;
end;

procedure TNetworkCancellation.AddReference;
begin
  InterlockedIncrement(FReferenceCount);
end;

{ The barriers keep one holder's last use before another holder's free on
  processors that reorder memory accesses, where FPC's interlocked calls do
  not order anything themselves. }
procedure TNetworkCancellation.Release;
var
  Remaining: Integer;
begin
  ReadWriteBarrier;
  Remaining := InterlockedDecrement(FReferenceCount);
  ReadWriteBarrier;
  if Remaining = 0 then
    Free;
end;

procedure TNetworkCancellation.Cancel;
begin
  ReadWriteBarrier;
  InterlockedExchange(FCancelled, 1);
end;

function TNetworkCancellation.Cancelled: Boolean;
begin
  Result := InterlockedExchangeAdd(FCancelled, 0) <> 0;
  ReadWriteBarrier;
end;

function NetworkCancelled(const ACancellation: TNetworkCancellation): Boolean;
begin
  Result := Assigned(ACancellation) and ACancellation.Cancelled;
end;

function NextWaitMilliseconds(const ANow, ADeadline: QWord;
  const ACancellation: TNetworkCancellation): Integer;
var
  Longest: Integer;
begin
  if ANow >= ADeadline then
    Exit(0);
  if Assigned(ACancellation) then
    Longest := NETWORK_CANCELLATION_POLL_MILLISECONDS
  else
    Longest := High(Integer);
  if ADeadline - ANow > QWord(Longest) then
    Result := Longest
  else
    Result := Integer(ADeadline - ANow);
end;

end.
