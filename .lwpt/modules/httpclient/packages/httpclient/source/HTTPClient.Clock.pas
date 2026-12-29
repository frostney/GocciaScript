unit HTTPClient.Clock;

{ The clocks an exchange event is timed with. Deadlines use GetTickCount64
  instead, whose milliseconds are enough for them. }

{$I Shared.inc}

interface

{ A clock that never goes back, for intervals. Its start is arbitrary. }
function MonotonicNanoseconds: Int64;
{ The wall clock, since the Unix epoch. }
function EpochNanoseconds: Int64;

implementation

uses
  SysUtils
  {$IFDEF UNIX},
  CTypes
  {$ENDIF}
  {$IFDEF MSWINDOWS},
  Windows
  {$ENDIF}
  {$IF NOT DEFINED(UNIX) AND NOT DEFINED(MSWINDOWS)}
  {$IFDEF WASI},
  wasiapi
  {$ELSE},
  DateUtils
  {$ENDIF}
  {$ENDIF};

const
  NANOSECONDS_PER_SECOND = Int64(1000000000);

{$IFDEF UNIX}
const
  REALTIME_CLOCK = 0;
  {$IF DEFINED(DARWIN) OR DEFINED(FREEBSD) OR DEFINED(DRAGONFLY)}
  { Darwin's CLOCK_MONOTONIC_RAW, as its CLOCK_MONOTONIC counts whole
    microseconds; the CLOCK_MONOTONIC of FreeBSD and DragonFly. }
  MONOTONIC_CLOCK = 4;
  {$ELSE}
  MONOTONIC_CLOCK = {$IF DEFINED(OPENBSD) OR DEFINED(NETBSD)}3{$ELSE}1{$ENDIF};
  {$ENDIF}

type
  { OpenBSD counts 64-bit seconds on 32-bit processors too, unaligned. }
  TClockTime = packed record
    Seconds: {$IFDEF OPENBSD}Int64{$ELSE}clong{$ENDIF};
    Nanoseconds: clong;
  end;

function ClockGetTime(AClock: cint; out ATime: TClockTime): cint; cdecl;
  external 'c' name 'clock_gettime';

function ClockNanoseconds(const AClock: cint): Int64;
var
  Time: TClockTime;
begin
  ClockGetTime(AClock, Time);
  Result := Int64(Time.Seconds) * NANOSECONDS_PER_SECOND + Time.Nanoseconds;
end;

function MonotonicNanoseconds: Int64;
begin
  Result := ClockNanoseconds(MONOTONIC_CLOCK);
end;

function EpochNanoseconds: Int64;
begin
  Result := ClockNanoseconds(REALTIME_CLOCK);
end;
{$ENDIF}

{$IF NOT DEFINED(UNIX) AND NOT DEFINED(MSWINDOWS)}
{ Such a target has no sockets, so a request fails before its first step and
  only the start and the end of its exchange are read here. The run-time
  library's milliseconds and seconds are enough for those. }
const
  NANOSECONDS_PER_MILLISECOND = 1000000;

function MonotonicNanoseconds: Int64;
begin
  Result := Int64(GetTickCount64) * NANOSECONDS_PER_MILLISECOND;
end;

{$IFDEF WASI}
{ Not Now, which is UTC on WASI, while the conversion from local time still
  applies a TZ variable. }
function EpochNanoseconds: Int64;
var
  Time: __wasi_timestamp_t;
begin
  Time := 0;
  __wasi_clock_time_get(__WASI_CLOCKID_REALTIME, NANOSECONDS_PER_MILLISECOND,
    @Time);
  Result := Int64(Time);
end;
{$ELSE}
function EpochNanoseconds: Int64;
begin
  Result := DateTimeToUnix(Now, False) * NANOSECONDS_PER_SECOND;
end;
{$ENDIF}
{$ENDIF}

{$IFDEF MSWINDOWS}
const
  { From 1601, where Windows starts counting, to 1970, in its 100 ns units. }
  UNIX_EPOCH_FILE_TIME = Int64(116444736000000000);

var
  CounterFrequency: Int64;

function MonotonicNanoseconds: Int64;
var
  Counter: Int64;
begin
  QueryPerformanceCounter(Counter);
  Result := Counter div CounterFrequency * NANOSECONDS_PER_SECOND +
    Counter mod CounterFrequency * NANOSECONDS_PER_SECOND div CounterFrequency;
end;

function EpochNanoseconds: Int64;
var
  Time: TFileTime;
begin
  GetSystemTimeAsFileTime(Time);
  Result := (Int64(Time.dwHighDateTime) shl 32 + Int64(Time.dwLowDateTime) -
    UNIX_EPOCH_FILE_TIME) * 100;
end;

initialization
  QueryPerformanceFrequency(CounterFrequency);
{$ENDIF}

end.
