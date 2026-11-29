{ Where a console line goes when the console writes to the process itself:
  warn, error, assert and trace to standard error, as in Node, and every other
  method to standard output, each line flushed as it is logged.

  Every thread that writes the standard streams takes one process-wide lock
  for each write. Standard output and standard error are thread variables in
  FPC, so each thread writes the same descriptors through a buffer of its own,
  and two threads can write at the same moment. Linux serialises those writes
  on a file's shared offset only for a file opened by path: a memfd, which is
  what Bun's spawnSync gives a child for its piped output, takes both writes
  at one offset, and the second overwrites the first (#2352). }

unit ConsoleStreams;

{$I Shared.inc}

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
  it: SigPipeGuard holds off the SIGPIPE such a pipe raises on this thread, so
  the script goes on. }
procedure WriteConsoleLine(const AToStderr: Boolean; const ALine: UnicodeString);

{ Makes every write of the calling thread's standard output and standard error
  take the lock WriteConsoleLine holds for a whole line, so no two threads'
  writes to them overlap. The main thread's are set up as this unit starts; a
  thread that writes them while others may calls this before its first write.
  Calling it again does nothing. }
procedure SerializeStandardStreams;

implementation

uses
  {$IFDEF DARWIN}BaseUnix,{$ENDIF}
  { initialized first: on Windows it replaces the main thread's write functions for a console, which
    SerializeStandardStreams then wraps }
  ProcessEncoding,
  SigPipeGuard;

type
  TTextFunc = procedure(var ATextRec: TextRec);
  PTextFunc = ^TTextFunc;

const
  { where a serialized text file keeps the write and flush functions it had, in its UserData: past the
    console writer ConsoleOutput keeps at the start }
  SAVED_WRITE_OFFSET = 17;
  SAVED_FLUSH_OFFSET = SAVED_WRITE_OFFSET + SizeOf(CodePointer);

var
  { recursive, so a whole line can hold it while each flush in it takes it again; never freed, since the main
    thread's output is flushed after the units are finalized }
  GStandardStreamLock: TRTLCriticalSection;

procedure LockedWrite(var ATextRec: TextRec);
begin
  EnterCriticalSection(GStandardStreamLock);
  try
    PTextFunc(@ATextRec.UserData[SAVED_WRITE_OFFSET])^(ATextRec);
  finally
    LeaveCriticalSection(GStandardStreamLock);
  end;
end;

procedure LockedFlush(var ATextRec: TextRec);
begin
  EnterCriticalSection(GStandardStreamLock);
  try
    PTextFunc(@ATextRec.UserData[SAVED_FLUSH_OFFSET])^(ATextRec);
  finally
    LeaveCriticalSection(GStandardStreamLock);
  end;
end;

procedure SerializeTextWrites(var F: Text);
begin
  if (TextRec(F).Mode <> fmOutput) or (TextRec(F).InOutFunc = @LockedWrite) then
    Exit;
  PCodePointer(@TextRec(F).UserData[SAVED_WRITE_OFFSET])^ := TextRec(F).InOutFunc;
  TextRec(F).InOutFunc := @LockedWrite;
  { the RTL flushes a terminal after each WriteLn (FlushFunc); a file or a pipe has none }
  if TextRec(F).FlushFunc <> nil then
  begin
    PCodePointer(@TextRec(F).UserData[SAVED_FLUSH_OFFSET])^ := TextRec(F).FlushFunc;
    TextRec(F).FlushFunc := @LockedFlush;
  end;
end;

procedure SerializeStandardStreams;
begin
  SerializeTextWrites(Output);
  SerializeTextWrites(ErrOutput);
end;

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
  {$IFDEF DARWIN}
  OutHeld := HoldOffPipeSignal(TextRec(Output).Handle);
  ErrHeld := AToStderr and HoldOffPipeSignal(TextRec(ErrOutput).Handle);
  {$ENDIF}
  EnterCriticalSection(GStandardStreamLock);
  BeginSigPipeGuard(Guard);
  try
    {$I-}
    if AToStderr then
    begin
      Flush(Output);
      if InOutRes <> 0 then
        DiscardUnwritten(Output);
      InOutRes := 0;
      WriteLn(ErrOutput, ALine);
      Flush(ErrOutput);
      if InOutRes <> 0 then
        DiscardUnwritten(ErrOutput);
    end
    else
    begin
      WriteLn(Output, ALine);
      Flush(Output);
      if InOutRes <> 0 then
        DiscardUnwritten(Output);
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
    LeaveCriticalSection(GStandardStreamLock);
  end;
end;

initialization
  InitCriticalSection(GStandardStreamLock);
  SerializeStandardStreams;

end.
