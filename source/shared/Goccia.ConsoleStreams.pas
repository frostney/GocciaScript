{ Where a console line goes when the console writes to the process itself:
  warn, error, assert and trace to standard error, as in Node, and every other
  method to standard output, each line flushed as it is logged.

  Every thread that writes a standard stream takes that stream's lock for
  each write. Standard output and standard error are thread variables in FPC
  (Output and StdOut, ErrOutput and StdErr), so each thread writes the same
  descriptors through buffers of its own, and two threads can write at the
  same moment. Linux serialises those writes on a file's shared offset only
  for a file opened by path: a memfd, which is what Bun's spawnSync gives a
  child for its piped output, takes both writes at one offset, and the second
  overwrites the first (#2352). Standard output and standard error have a
  lock each, one for both when they are the same file, so a writer blocked
  on a full stdout does not hold up stderr.

  The same place says what a failed write means. A reader that has gone wants
  no more output: the write counts as done, whatever the program was writing,
  so it goes on and ends as it would have. Any other failure is remembered
  for the program's end (StandardStreamsExitCode); the RTL gives each the
  text "Disk Full". }

unit Goccia.ConsoleStreams;

{$I Goccia.inc}

interface

uses
  SysUtils;

{ True for the console methods whose lines go to standard error. }
function ConsoleMethodWritesToStderr(const AMethod: string): Boolean;

{ Writes ALine and a line break to standard error or standard output and
  flushes it, so each line reaches a pipe or file as it is logged, not when
  the RTL's buffer fills or the process ends. Before a standard-error line,
  whatever is still in standard output's buffer goes out first, so with both
  streams on one pipe or file the lines keep the order they were logged in. A
  write that fails with an error, to a closed or read-only descriptor, a full
  disk or a pipe whose reader has gone, is dropped, as Node's console drops
  it: Goccia.SigPipeGuard holds off the SIGPIPE such a pipe raises on this thread, so
  the script goes on. }
procedure WriteConsoleLine(const AToStderr: Boolean; const ALine: UnicodeString);

{ Writes AText to F as UTF-8 bytes, whatever code page F converts text to; WriteUTF8Line adds F's line break. A
  report written for another program to read (a JSON report on standard output) is UTF-8 under every locale, as JSON
  exchanged between programs is (RFC 8259, section 8.1), while console text keeps the locale's code page. Each
  unpaired surrogate becomes U+FFFD, as in the UTF-8 files the programs write. }
procedure WriteUTF8(var F: Text; const AText: UnicodeString);
procedure WriteUTF8Line(var F: Text; const AText: UnicodeString);

{ Makes every write of the calling thread's standard output and standard error
  (Output, StdOut, ErrOutput and StdErr) take that stream's lock, the one
  WriteConsoleLine holds for a whole line, so no two threads' writes to a
  stream overlap. The main thread's are set up as this unit starts, and
  WriteConsoleLine sets up its caller's; a thread that writes them otherwise
  while others may calls this before its first write. Calling it again does
  nothing. }
procedure SerializeStandardStreams;

{ True when AException is a failed write of a standard stream, also when it was raised again on another thread. Its text
  is the RTL's "Disk Full", whatever failed, so the program leaves its report to StandardStreamsExitCode. }
function IsStandardStreamFailure(const AException: Exception): Boolean;

{ For a program's last exception handler: tells what ended the program, as `Error: <its message>` on standard error, and
  answers AExitCode. For IsStandardStreamFailure it tells nothing and answers the program's ExitCode as it is; a 0
  becomes the failure's exit code in StandardStreamsExitCode, which reports it. Never raises: a second failed write would end the program with the RTL's
  own report. }
function ReportEndingError(const AException: Exception; const AExitCode: Integer): Integer;

{ The last step of a program that would end with AExitCode: writes out what the calling thread still holds for its
  standard streams, which the RTL would do as the process ends, without a word about a failure. When a write of one has
  failed on any thread, other than because its reader had gone, says so on standard error and answers AFailure in place
  of 0.
  A console line's own failure doesn't count, and a failure told once isn't told again. Never raises. }
function StandardStreamsExitCode(const AExitCode: Integer; const AFailure: Integer = 1): Integer;

{ True when AFirst and ASecond are one open file, as standard output and standard error are after 2>&1: the same
  device and inode on Unix; on Windows the same handle, or the same kernel object (CompareObjectHandles, where the
  system has it) }
function HandlesShareAFile(const AFirst, ASecond: THandle): Boolean;

implementation

uses
  {$IFDEF UNIX}BaseUnix,{$ENDIF}
  {$IFDEF MSWINDOWS}Windows,{$ENDIF}
  {$IFDEF WASI}wasiapi,{$ENDIF}
  SysConst,

  { initialized first: on Windows it replaces the main thread's write functions for a console, which
    SerializeStandardStreams then wraps }
  Goccia.ProcessEncoding,
  Goccia.OSErrors,
  Goccia.SigPipeGuard,
  Goccia.TextEncoding;

type
  TTextFunc = procedure(var ATextRec: TextRec);
  PTextFunc = ^TTextFunc;

const
  { where a serialized text file keeps, in its UserData, the write function it had and its stream's lock: past the
    console writer Goccia.ConsoleOutput keeps at the start }
  SAVED_WRITE_OFFSET = 17;
  SAVED_LOCK_OFFSET = SAVED_WRITE_OFFSET + SizeOf(CodePointer);
  { a failed write for which the system named no error, as one that took a part of the bytes }
  UNNAMED_ERROR = -1;
  { the RTL's I/O error for every failed write of a text file, "Disk Full" (SDiskFull) }
  WRITE_ERROR = 101;

type
  TGocciaStandardStream = (ssOutput, ssError);

const
  STREAM_NAMES: array[TGocciaStandardStream] of string = ('standard output', 'standard error');

var
  { recursive, so a whole line can hold its stream's lock while each flush in it takes it again; never freed, since
    the main thread's output is flushed after the units are finalized }
  GOutputLock, GErrorLock: TRTLCriticalSection;
  { standard error's lock: standard output's when the two are the same file }
  GErrorLockOf: PRTLCriticalSection;
  { the system's error for the last write of each stream that failed, 0 for none; under the stream's lock }
  GFailure: array[TGocciaStandardStream] of Integer;

function StreamOf(var ATextRec: TextRec): TGocciaStandardStream;
begin
  if (@ATextRec = @TextRec(ErrOutput)) or (@ATextRec = @TextRec(StdErr)) then
    Result := ssError
  else
    Result := ssOutput;
end;

{ Writes ATextRec's buffer with the write function it had, and answers the system's error, 0 when everything was
  written. As the RTL, it leaves the buffer empty, and InOutRes set after a failure. }
function WriteBuffer(var ATextRec: TextRec): Integer;
{$IFDEF WASI}
{ the RTL's own function for WASI keeps only that the write failed }
var
  Bytes: __wasi_ciovec_t;
  Offset, Written: LongInt;
begin
  Result := __WASI_ERRNO_SUCCESS;
  Offset := 0;
  while (Offset < ATextRec.BufPos) and (Result = __WASI_ERRNO_SUCCESS) do
  begin
    Bytes.buf := PByte(ATextRec.BufPtr) + Offset;
    Bytes.buf_len := ATextRec.BufPos - Offset;
    Written := 0;
    repeat
      Result := __wasi_fd_write(ATextRec.Handle, @Bytes, 1, @Written);
    until (Result <> __WASI_ERRNO_INTR) and (Result <> __WASI_ERRNO_AGAIN);
    if (Result = __WASI_ERRNO_SUCCESS) and (Written = 0) then
      Result := UNNAMED_ERROR;
    Inc(Offset, Written);
  end;
  ATextRec.BufPos := 0;
  if Result <> __WASI_ERRNO_SUCCESS then
    InOutRes := WRITE_ERROR;
end;
{$ELSE}
begin
  { a write that takes a part of the bytes leaves the last error as it was }
  {$IF DEFINED(UNIX)}
  fpSetErrNo(0);
  {$ELSEIF DEFINED(MSWINDOWS)}
  SetLastError(0);
  {$IFEND}
  PTextFunc(@ATextRec.UserData[SAVED_WRITE_OFFSET])^(ATextRec);
  if InOutRes = 0 then
    Exit(0);
  Result := LastOSErrorCode;
  {$IFDEF MSWINDOWS}
  { after such a write the RTL asks whether the handle is a console, and for a pipe or a file that question leaves an
    error of its own }
  if (Result = ERROR_INVALID_HANDLE) and (GetFileType(ATextRec.Handle) <> FILE_TYPE_UNKNOWN) then
    Result := UNNAMED_ERROR;
  {$ENDIF}
  if Result = 0 then
    Result := UNNAMED_ERROR;
  ATextRec.BufPos := 0;
end;
{$ENDIF}

{ True for the errors of a write to a pipe or socket whose other end is closed. A socket whose peer left with bytes
  unread answers "connection reset" once; Bun gives a child sockets for its piped output. }
function ReaderHasGone(const AError: Integer): Boolean;
begin
  {$IF DEFINED(UNIX)}
  Result := (AError = ESysEPIPE) or (AError = ESysECONNRESET);
  {$ELSEIF DEFINED(MSWINDOWS)}
  Result := (AError = ERROR_NO_DATA) or (AError = ERROR_BROKEN_PIPE) or (AError = ERROR_PIPE_NOT_CONNECTED);
  {$ELSEIF DEFINED(WASI)}
  Result := AError = __WASI_ERRNO_PIPE;
  {$ELSE}
  Result := False;
  {$IFEND}
end;

{ LockedWrite's work, under the stream's lock }
procedure WriteThrough(var ATextRec: TextRec);
var
  Error: Integer;
begin
  Error := WriteBuffer(ATextRec);
  if ReaderHasGone(Error) then
    InOutRes := 0
  else if Error <> 0 then
    GFailure[StreamOf(ATextRec)] := Error;
end;

function LockOf(var ATextRec: TextRec): PRTLCriticalSection;
begin
  Result := PPointer(@ATextRec.UserData[SAVED_LOCK_OFFSET])^;
end;

{ A file's write function and its flush function (the RTL's, a terminal's): an empty buffer writes nothing and takes
  no lock, so a thread flushing nothing never waits for another's write }
procedure LockedWrite(var ATextRec: TextRec);
var
  Lock: PRTLCriticalSection;
begin
  if ATextRec.BufPos = 0 then
  begin
    PTextFunc(@ATextRec.UserData[SAVED_WRITE_OFFSET])^(ATextRec);
    Exit;
  end;
  Lock := LockOf(ATextRec);
  EnterCriticalSection(Lock^);
  try
    WriteThrough(ATextRec);
  finally
    LeaveCriticalSection(Lock^);
  end;
end;

procedure SerializeTextWrites(var F: Text; const ALock: PRTLCriticalSection);
var
  Write: CodePointer;
begin
  if (TextRec(F).Mode <> fmOutput) or (TextRec(F).InOutFunc = @LockedWrite) then
    Exit;
  Write := TextRec(F).InOutFunc;
  PCodePointer(@TextRec(F).UserData[SAVED_WRITE_OFFSET])^ := Write;
  PPointer(@TextRec(F).UserData[SAVED_LOCK_OFFSET])^ := ALock;
  TextRec(F).InOutFunc := @LockedWrite;
  { the RTL flushes a terminal after each WriteLn with the same function (FlushFunc); a file or a pipe has none }
  if TextRec(F).FlushFunc = Write then
    TextRec(F).FlushFunc := @LockedWrite;
end;

procedure SerializeStandardStreams;
begin
  SerializeTextWrites(Output, @GOutputLock);
  SerializeTextWrites(StdOut, @GOutputLock);
  SerializeTextWrites(ErrOutput, GErrorLockOf);
  SerializeTextWrites(StdErr, GErrorLockOf);
end;

function HandlesShareAFile(const AFirst, ASecond: THandle): Boolean;
{$IF DEFINED(UNIX)}
var
  FirstInfo, SecondInfo: Stat;
begin
  Result := (FpFStat(cint(AFirst), FirstInfo) = 0) and (FpFStat(cint(ASecond), SecondInfo) = 0) and
    (FirstInfo.st_dev = SecondInfo.st_dev) and (FirstInfo.st_ino = SecondInfo.st_ino);
end;
{$ELSEIF DEFINED(MSWINDOWS)}
type
  TCompareObjectHandles = function(AFirst, ASecond: THandle): LongBool; stdcall;
var
  Library_: HMODULE;
  Compare: TCompareObjectHandles;
begin
  if AFirst = ASecond then
    Exit(True);
  Library_ := GetModuleHandleW('kernelbase.dll');
  Compare := nil;
  if Library_ <> 0 then
    Compare := TCompareObjectHandles(GetProcAddress(Library_, 'CompareObjectHandles'));
  Result := Assigned(Compare) and Compare(AFirst, ASecond);
end;
{$ELSE}
begin
  Result := AFirst = ASecond;
end;
{$IFEND}

{$IFDEF DARWIN}
const
  { fcntl: a write to the descriptor's pipe whose reader has gone fails with EPIPE and raises no SIGPIPE }
  F_SETNOSIGPIPE = 73;
  F_GETNOSIGPIPE = 74;

{ Darwin raises a pipe write's SIGPIPE for the process, not the writing thread (XNU's dofilewrite), so a console
  line written from an engine's thread would end the process through another thread that does not hold it off.
  The descriptor's own no-SIGPIPE flag covers the write instead; True when it was set here, to be cleared after. }
function HoldOffPipeSignal(const AHandle: THandle): Boolean;
begin
  Result := (FpFcntl(cint(AHandle), F_GETNOSIGPIPE) = 0) and
    (FpFcntl(cint(AHandle), F_SETNOSIGPIPE, 1) = 0);
end;

procedure ReleasePipeSignal(const AHandle: THandle; const ASet: Boolean);
begin
  if ASet then
    FpFcntl(cint(AHandle), F_SETNOSIGPIPE, 0);
end;
{$ENDIF}

function ConsoleMethodWritesToStderr(const AMethod: string): Boolean;
begin
  Result := (AMethod = 'warn') or (AMethod = 'error') or
    (AMethod = 'assert') or (AMethod = 'trace');
end;

{ Writes ALine to F, AStream's text file, whose lock the caller holds. What F still holds is the program's own and goes
  first: its failure counts (StandardStreamsExitCode), and the line's does not. The RTL can keep the unwritten tail of a
  line whose write failed, and would write it before the next line or when the program ends, where nothing holds off
  the SIGPIPE it raises: so it is dropped with the line. }
procedure WriteWholeLine(var F: Text; const AStream: TGocciaStandardStream; const ALine: UnicodeString);
var
  Failure: Integer;
begin
  {$PUSH}{$I-}
  Flush(F);
  InOutRes := 0;
  Failure := GFailure[AStream];
  WriteLn(F, ALine);
  Flush(F);
  if InOutRes <> 0 then
    TextRec(F).BufPos := 0;
  InOutRes := 0;
  GFailure[AStream] := Failure;
  {$POP}
end;

procedure WriteConsoleLine(const AToStderr: Boolean; const ALine: UnicodeString);
var
  Guard: TSigPipeGuard;
  {$IFDEF DARWIN}
  OutHeld, ErrHeld: Boolean;
  {$ENDIF}
begin
  SerializeStandardStreams;
  {$IFDEF DARWIN}
  OutHeld := HoldOffPipeSignal(TextRec(Output).Handle);
  ErrHeld := AToStderr and HoldOffPipeSignal(TextRec(ErrOutput).Handle);
  {$ENDIF}
  BeginSigPipeGuard(Guard);
  try
    if AToStderr then
    begin
      { what this thread still holds for stdout goes first, under stdout's lock (LockedWrite) }
      {$PUSH}{$I-}
      Flush(Output);
      InOutRes := 0;
      {$POP}
      { the streams' own locks, which SerializeStandardStreams gave them; a record not open for output has none }
      EnterCriticalSection(GErrorLockOf^);
      try
        WriteWholeLine(ErrOutput, ssError, ALine);
      finally
        LeaveCriticalSection(GErrorLockOf^);
      end;
    end
    else
    begin
      EnterCriticalSection(GOutputLock);
      try
        WriteWholeLine(Output, ssOutput, ALine);
      finally
        LeaveCriticalSection(GOutputLock);
      end;
    end;
  finally
    { A long line goes out in several writes, and one that succeeds after a
      failed one clears the failure, so a SIGPIPE is looked for whatever the
      last write's status. }
    EndSigPipeGuard(Guard);
    {$IFDEF DARWIN}
    ReleasePipeSignal(TextRec(Output).Handle, OutHeld);
    if AToStderr then
      ReleasePipeSignal(TextRec(ErrOutput).Handle, ErrHeld);
    {$ENDIF}
  end;
end;

{ AStream's recorded failure, 0 for none; AClear forgets it }
function FailureOf(const AStream: TGocciaStandardStream; const AClear: Boolean): Integer;
var
  Lock: PRTLCriticalSection;
begin
  if AStream = ssError then
    Lock := GErrorLockOf
  else
    Lock := @GOutputLock;
  EnterCriticalSection(Lock^);
  Result := GFailure[AStream];
  if AClear then
    GFailure[AStream] := 0;
  LeaveCriticalSection(Lock^);
end;

{ A thread's error is often raised again on the main thread as a new exception of its class and message, without its
  ErrorCode, so the message tells a failed write from other I/O errors, such as one of reading. }
function IsStandardStreamFailure(const AException: Exception): Boolean;
begin
  Result := (AException is EInOutError) and (AException.Message = SDiskFull) and
    ((FailureOf(ssOutput, False) <> 0) or (FailureOf(ssError, False) <> 0));
end;

{ A line of the program's own on standard error. Unlike a console line's, its failure counts, and SIGPIPE at its default
  ends the program. }
procedure WriteDiagnostic(const ALine: UnicodeString);
begin
  {$PUSH}{$I-}
  InOutRes := 0;
  WriteLn(ErrOutput, ALine);
  Flush(ErrOutput);
  InOutRes := 0;
  {$POP}
end;

function ReportEndingError(const AException: Exception; const AExitCode: Integer): Integer;
begin
  if IsStandardStreamFailure(AException) then
    Exit(ExitCode);
  WriteDiagnostic(UnicodeString('Error: ' + AException.Message));
  Result := AExitCode;
end;

function StandardStreamsExitCode(const AExitCode: Integer; const AFailure: Integer): Integer;
var
  Stream: TGocciaStandardStream;
  Failure: Integer;
  Line: string;

  procedure FlushQuietly(var F: Text);
  begin
    {$PUSH}{$I-}
    Flush(F);
    InOutRes := 0;
    {$POP}
  end;

begin
  Result := AExitCode;
  SerializeStandardStreams;
  InOutRes := 0;
  FlushQuietly(Output);
  FlushQuietly(StdOut);
  FlushQuietly(ErrOutput);
  FlushQuietly(StdErr);
  for Stream := Low(TGocciaStandardStream) to High(TGocciaStandardStream) do
  begin
    Failure := FailureOf(Stream, True);
    if Failure = 0 then
      Continue;
    Line := 'Error: cannot write to ' + STREAM_NAMES[Stream];
    if Failure <> UNNAMED_ERROR then
      Line := Line + ': ' + Trim(OSErrorMessage(Failure));
    WriteDiagnostic(UnicodeString(Line));
    if Result = 0 then
      Result := AFailure;
  end;
  { that report's own failure, where standard error takes nothing either }
  FailureOf(ssError, True);
end;

{ The RTL writes a string to a text file as it is when the string's code page is the file's, and converts it to the
  file's code page otherwise: for the write, the file's code page is UTF-8, the code page of the bytes written. The
  text file is the calling thread's own (the standard files are thread variables), so no other write sees the
  change. }
procedure WriteUTF8Text(var F: Text; const AText: UnicodeString; const ALineBreak: Boolean);
var
  Bytes: TBytes;
  Encoded: RawByteString;
  FileCodePage: TSystemCodePage;
begin
  Bytes := EncodeUTF8WithReplacement(AText);
  SetLength(Encoded, Length(Bytes));
  if Length(Bytes) > 0 then
    Move(Bytes[0], Encoded[1], Length(Bytes));
  SetCodePage(Encoded, CP_UTF8, False);
  FileCodePage := TextRec(F).CodePage;
  TextRec(F).CodePage := CP_UTF8;
  try
    if ALineBreak then
      WriteLn(F, Encoded)
    else
      Write(F, Encoded);
  finally
    TextRec(F).CodePage := FileCodePage;
  end;
end;

procedure WriteUTF8(var F: Text; const AText: UnicodeString);
begin
  WriteUTF8Text(F, AText, False);
end;

procedure WriteUTF8Line(var F: Text; const AText: UnicodeString);
begin
  WriteUTF8Text(F, AText, True);
end;

initialization
  InitCriticalSection(GOutputLock);
  InitCriticalSection(GErrorLock);
  if HandlesShareAFile(StdOutputHandle, StdErrorHandle) then
    GErrorLockOf := @GOutputLock
  else
    GErrorLockOf := @GErrorLock;
  SerializeStandardStreams;

end.
