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
  on a full stdout does not hold up stderr. }

unit Goccia.ConsoleStreams;

{$I Goccia.inc}

interface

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

{ True when AFirst and ASecond are one open file, as standard output and standard error are after 2>&1: the same
  device and inode on Unix; on Windows the same handle, or the same kernel object (CompareObjectHandles, where the
  system has it) }
function HandlesShareAFile(const AFirst, ASecond: THandle): Boolean;

implementation

uses
  {$IFDEF UNIX}BaseUnix,{$ENDIF}
  {$IFDEF MSWINDOWS}Windows,{$ENDIF}
  SysUtils,

  { initialized first: on Windows it replaces the main thread's write functions for a console, which
    SerializeStandardStreams then wraps }
  Goccia.ProcessEncoding,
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

var
  { recursive, so a whole line can hold its stream's lock while each flush in it takes it again; never freed, since
    the main thread's output is flushed after the units are finalized }
  GOutputLock, GErrorLock: TRTLCriticalSection;
  { standard error's lock: standard output's when the two are the same file }
  GErrorLockOf: PRTLCriticalSection;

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
    PTextFunc(@ATextRec.UserData[SAVED_WRITE_OFFSET])^(ATextRec);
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

{ Drops what a failed write left in F's buffer: the RTL keeps the unwritten
  tail of a line whose write failed, and would write it before the next line
  or when the program ends, where nothing holds off the SIGPIPE it raises. }
procedure DiscardUnwritten(var F: Text);
begin
  TextRec(F).BufPos := 0;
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
    {$I-}
    if AToStderr then
    begin
      { what this thread still holds for stdout goes first, under stdout's lock (LockedWrite) }
      Flush(Output);
      if InOutRes <> 0 then
        DiscardUnwritten(Output);
      InOutRes := 0;
      { the streams' own locks, which SerializeStandardStreams gave them; a record not open for output has none }
      EnterCriticalSection(GErrorLockOf^);
      try
        WriteLn(ErrOutput, ALine);
        Flush(ErrOutput);
        if InOutRes <> 0 then
          DiscardUnwritten(ErrOutput);
      finally
        LeaveCriticalSection(GErrorLockOf^);
      end;
    end
    else
    begin
      EnterCriticalSection(GOutputLock);
      try
        WriteLn(Output, ALine);
        Flush(Output);
        if InOutRes <> 0 then
          DiscardUnwritten(Output);
      finally
        LeaveCriticalSection(GOutputLock);
      end;
    end;
    {$I+}
    InOutRes := 0;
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
