program Goccia.ConsoleStreams.Test;

{$I Goccia.inc}

uses
  {$IFDEF UNIX}cthreads, BaseUnix,{$ENDIF}
  {$IFDEF LINUX}Syscall,{$ENDIF}
  {$IFDEF MSWINDOWS}Windows,{$ENDIF}
  Classes,
  SysUtils,

  Goccia.ConsoleStreams,
  TestingPascalLibrary,
  TestingPascalLibrary.FileSystem;

const
  WRITER_THREADS = 8;
  LINES_PER_THREAD = 2000;
  { a console line longer than a text file's 256-byte buffer, which the RTL writes in several writes }
  LONG_LINE_PADDING = 700;

type
  TConsoleStreamsTests = class(TTestSuite)
  private
    procedure TestSerializeIsIdempotent;
    procedure TestHandlesShareAFile;
    procedure TestUnopenedStreamsDropTheLine;
    procedure TestUTF8WritesIgnoreTheFileCodePage;
    {$IFDEF LINUX}
    procedure TestThreadsLoseNoLineOnAMemfd;
    {$ENDIF}
  public
    procedure SetupTests; override;
  end;

  { how a writer thread writes its lines: console lines, or WriteLn and Flush to Output or to StdOut, the RTL's other
    standard output record (what Goccia.Compiler's template dump writes, on StdErr) }
  TWriterKind = (wkConsoleLine, wkOutput, wkStdOut);

  { Writes LINES_PER_THREAD numbered lines to its own standard output, pointed at FHandle, as FKind says, its
    standard streams serialized first unless WriteConsoleLine does it }
  TWriterThread = class(TThread)
  private
    FHandle: THandle;
    FIndex: Integer;
    FKind: TWriterKind;
  protected
    procedure Execute; override;
  end;

procedure TWriterThread.Execute;
var
  I: Integer;
begin
  TextRec(Output).Handle := FHandle;
  TextRec(StdOut).Handle := FHandle;
  case FKind of
    wkConsoleLine:
      for I := 1 to LINES_PER_THREAD do
        WriteConsoleLine(False, UnicodeString(Format('t%d l%d %s', [FIndex, I, StringOfChar('x', LONG_LINE_PADDING)])));
    wkOutput:
      begin
        SerializeStandardStreams;
        for I := 1 to LINES_PER_THREAD do
        begin
          WriteLn(Output, Format('t%d l%d', [FIndex, I]));
          Flush(Output);
        end;
      end;
    wkStdOut:
      begin
        SerializeStandardStreams;
        for I := 1 to LINES_PER_THREAD do
        begin
          WriteLn(StdOut, Format('t%d l%d', [FIndex, I]));
          Flush(StdOut);
        end;
      end;
  end;
end;

function DuplicateFileHandle(const AHandle: THandle): THandle;
begin
  {$IFDEF UNIX}
  Result := THandle(FpDup(cint(AHandle)));
  {$ELSE}
  if not DuplicateHandle(GetCurrentProcess, AHandle, GetCurrentProcess, @Result, 0, False, DUPLICATE_SAME_ACCESS) then
    Result := THandle(-1);
  {$ENDIF}
end;

type
  { Logs a console line to each standard stream with both marked not open, as a Windows GUI host's are, before
    anything serialized them }
  TUnopenedWriterThread = class(TThread)
  protected
    procedure Execute; override;
  end;

procedure TUnopenedWriterThread.Execute;
begin
  TextRec(Output).Mode := fmClosed;
  TextRec(ErrOutput).Mode := fmClosed;
  WriteConsoleLine(False, 'dropped');
  WriteConsoleLine(True, 'dropped');
end;

{ a line to a stream that is not open is dropped, as a failed write is; nothing else happens }
procedure TConsoleStreamsTests.TestUnopenedStreamsDropTheLine;
var
  Thread: TUnopenedWriterThread;
begin
  Thread := TUnopenedWriterThread.Create(True);
  try
    Thread.Start;
    Thread.WaitFor;
    Expect<Boolean>(Thread.FatalException = nil).ToBe(True);
  finally
    Thread.Free;
  end;
end;

{ standard error takes standard output's lock when the two are one file (2>&1) }
procedure TConsoleStreamsTests.TestHandlesShareAFile;
var
  FirstPath, SecondPath: string;
  First, Second, Duplicate: THandle;
begin
  FirstPath := UniqueTempFileName('goccia-console-streams-');
  First := FileCreate(FirstPath);
  SecondPath := UniqueTempFileName('goccia-console-streams-');
  Second := FileCreate(SecondPath);
  Duplicate := DuplicateFileHandle(First);
  try
    Expect<Boolean>(HandlesShareAFile(First, First)).ToBe(True);
    Expect<Boolean>(HandlesShareAFile(First, Duplicate)).ToBe(True);
    Expect<Boolean>(HandlesShareAFile(First, Second)).ToBe(False);
  finally
    FileClose(Duplicate);
    FileClose(Second);
    FileClose(First);
    DeleteFile(SecondPath);
    DeleteFile(FirstPath);
  end;
end;

function HexOf(const ABytes: TBytes): string;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to High(ABytes) do
    Result := Result + LowerCase(IntToHex(ABytes[I], 2));
end;

{ A report written with WriteUTF8 is UTF-8 bytes whatever code page the text file converts text to, ASCII's as under
  LC_ALL=C included, where WriteLn writes '?' for each character ASCII lacks (#2893); an unpaired surrogate is
  U+FFFD. The file keeps its code page for the writes after. }
procedure TConsoleStreamsTests.TestUTF8WritesIgnoreTheFileCodePage;
var
  Path: string;
  F: Text;
  Stream: TFileStream;
  Bytes: TBytes;
  CodePageAfter: TSystemCodePage;
  LineBreakHex: string;
begin
  Path := UniqueTempFileName('goccia-console-streams-');
  { the file goes whatever fails on the way }
  try
    AssignFile(F, Path);
    Rewrite(F);
    try
      SetTextCodePage(F, CP_ASCII);
      WriteUTF8(F, UnicodeString('caf'#$00E9' '));
      WriteUTF8Line(F, UnicodeString(#$4E2D' '#$D83D#$DE00' '#$D800));
      CodePageAfter := TextRec(F).CodePage;
    finally
      CloseFile(F);
    end;
    Stream := TFileStream.Create(Path, fmOpenRead);
    try
      SetLength(Bytes, Stream.Size);
      if Length(Bytes) > 0 then
        Stream.ReadBuffer(Bytes[0], Length(Bytes));
    finally
      Stream.Free;
    end;
  finally
    DeleteFile(Path);
  end;
  {$IFDEF MSWINDOWS}
  LineBreakHex := '0d0a';
  {$ELSE}
  LineBreakHex := '0a';
  {$ENDIF}
  Expect<string>(HexOf(Bytes)).ToBe('636166c3a920' + 'e4b8ad20' + 'f09f988020' + 'efbfbd' + LineBreakHex);
  Expect<Integer>(Integer(CodePageAfter)).ToBe(Integer(CP_ASCII));
end;

procedure TConsoleStreamsTests.TestSerializeIsIdempotent;
var
  WriteFunc, FlushFunc: CodePointer;
begin
  SerializeStandardStreams;
  WriteFunc := TextRec(Output).InOutFunc;
  FlushFunc := TextRec(Output).FlushFunc;
  SerializeStandardStreams;
  Expect<Boolean>(TextRec(Output).InOutFunc = WriteFunc).ToBe(True);
  Expect<Boolean>(TextRec(Output).FlushFunc = FlushFunc).ToBe(True);
end;

{$IFDEF LINUX}
const
  {$IF DEFINED(CPUX86_64)}
  SYS_MEMFD_CREATE = 319;
  {$ELSEIF DEFINED(CPUAARCH64)}
  SYS_MEMFD_CREATE = 279;
  {$ELSE}
  SYS_MEMFD_CREATE = -1;
  {$IFEND}

{ Linux takes the offset of a file opened by path under a lock for each write, but not a memfd's, so two threads'
  writes to one can land at the same offset (#2352): what Bun's spawnSync gives a child as its piped output }
procedure TConsoleStreamsTests.TestThreadsLoseNoLineOnAMemfd;
var
  Name: AnsiString;
  Handle: cint;
  Threads: array[0..WRITER_THREADS - 1] of TWriterThread;
  I, Line, Count: Integer;
  Size: off_t;
  Bytes: RawByteString;
  Lines, Expected: TStringList;
begin
  if SYS_MEMFD_CREATE < 0 then
    Exit;
  Name := 'console-streams-test';
  Handle := cint(Do_SysCall(SYS_MEMFD_CREATE, TSysParam(PAnsiChar(Name)), 0));
  Expect<Boolean>(Handle >= 0).ToBe(True);
  try
    for I := 0 to High(Threads) do
    begin
      Threads[I] := TWriterThread.Create(True);
      Threads[I].FHandle := Handle;
      Threads[I].FIndex := I;
      Threads[I].FKind := TWriterKind(I mod 3);
    end;
    for I := 0 to High(Threads) do
      Threads[I].Start;
    for I := 0 to High(Threads) do
    begin
      Threads[I].WaitFor;
      Threads[I].Free;
    end;
    Size := FpLseek(Handle, 0, SEEK_END);
    SetLength(Bytes, Size);
    Count := FpPread(Handle, PAnsiChar(Bytes), Size, 0);
    Expect<Integer>(Count).ToBe(Integer(Size));
    Lines := TStringList.Create;
    Expected := TStringList.Create;
    try
      Lines.Text := Bytes;
      Expect<Integer>(Lines.Count).ToBe(WRITER_THREADS * LINES_PER_THREAD);
      { every line exactly once: the two lists sorted (Sort keeps duplicates) are the same }
      for I := 0 to WRITER_THREADS - 1 do
        for Line := 1 to LINES_PER_THREAD do
          if TWriterKind(I mod 3) = wkConsoleLine then
            Expected.Add(Format('t%d l%d %s', [I, Line, StringOfChar('x', LONG_LINE_PADDING)]))
          else
            Expected.Add(Format('t%d l%d', [I, Line]));
      Lines.Sort;
      Expected.Sort;
      Expect<Boolean>(Lines.Text = Expected.Text).ToBe(True);
    finally
      Expected.Free;
      Lines.Free;
    end;
  finally
    FpClose(Handle);
  end;
end;
{$ENDIF}

procedure TConsoleStreamsTests.SetupTests;
begin
  Test('Serializing the standard streams again changes nothing', TestSerializeIsIdempotent);
  Test('A handle, its duplicate and another file are told apart', TestHandlesShareAFile);
  Test('A console line to a stream that is not open is dropped', TestUnopenedStreamsDropTheLine);
  Test('A UTF-8 write is UTF-8 bytes whatever the file''s code page', TestUTF8WritesIgnoreTheFileCodePage);
  {$IFDEF LINUX}
  Test('Threads writing one memfd through every standard output record lose no line', TestThreadsLoseNoLineOnAMemfd);
  {$ENDIF}
end;

begin
  TestRunnerProgram.AddSuite(TConsoleStreamsTests.Create('ConsoleStreams'));
  TestRunnerProgram.Run;
  ExitCode := TestResultToExitCode;
end.
