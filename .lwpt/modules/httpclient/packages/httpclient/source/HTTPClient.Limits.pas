unit HTTPClient.Limits;

{ When a request must end without an answer. }

{$I Shared.inc}

interface

uses
  SysUtils,

  HTTPClient.Cancellation,
  HTTPClient.Types;

type
  THTTPRequestLimits = class
  private
    FCancellation: TNetworkCancellation;
    FDeadline: QWord;
    FTimeoutMilliseconds: QWord;
  public
    { The time starts to run. }
    constructor Create(const ATimeoutMilliseconds: QWord;
      const ACancellation: TNetworkCancellation);
    { Raises EHTTPRequestCancelled or EHTTPRequestTimeout once the request is
      over. }
    procedure Check;
    procedure RaiseTimeout;
    { Whether Check would raise. }
    function AreOver: Boolean;
    { How long the next wait of the request may last before it looks at them
      again. }
    function WaitMilliseconds: Integer;
    { NO_DEADLINE without one. }
    property Deadline: QWord read FDeadline;
    property TimeoutMilliseconds: QWord read FTimeoutMilliseconds;
    property Cancellation: TNetworkCancellation read FCancellation;
  end;

{ Whether AError is one that Check raises. }
function IsLimitError(const AError: Exception): Boolean;

implementation

function IsLimitError(const AError: Exception): Boolean;
begin
  Result := (AError is EHTTPRequestTimeout) or
    (AError is EHTTPRequestCancelled);
end;

constructor THTTPRequestLimits.Create(const ATimeoutMilliseconds: QWord;
  const ACancellation: TNetworkCancellation);
var
  StartedAt: QWord;
begin
  inherited Create;
  FTimeoutMilliseconds := ATimeoutMilliseconds;
  FCancellation := ACancellation;
  StartedAt := GetTickCount64;
  if ATimeoutMilliseconds > NO_DEADLINE - StartedAt then
    FDeadline := NO_DEADLINE
  else
    FDeadline := StartedAt + ATimeoutMilliseconds;
end;

procedure THTTPRequestLimits.Check;
begin
  if NetworkCancelled(FCancellation) then
    raise EHTTPRequestCancelled.Create('HTTP request cancelled');
  if GetTickCount64 >= FDeadline then
    RaiseTimeout;
end;

procedure THTTPRequestLimits.RaiseTimeout;
begin
  raise EHTTPRequestTimeout.CreateFmt(
    'HTTP request deadline exceeded after %d ms', [FTimeoutMilliseconds]);
end;

function THTTPRequestLimits.AreOver: Boolean;
begin
  Result := NetworkCancelled(FCancellation) or (GetTickCount64 >= FDeadline);
end;

function THTTPRequestLimits.WaitMilliseconds: Integer;
begin
  Result := NextWaitMilliseconds(GetTickCount64, FDeadline, FCancellation);
end;

end.
