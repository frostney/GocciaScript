program Goccia.StandardInput.Test;

{$I Goccia.inc}

uses
  {$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
  cthreads,
  BaseUnix,
  {$IFEND}
  {$IFDEF MSWINDOWS}
  Windows,
  {$ENDIF}
  Classes,
  SysUtils,

  Goccia.StandardInput,
  Goccia.StringBuffer,
  TestingPascalLibrary,
  TestingPascalLibrary.FileSystem;

type
  TStandardInputTests = class(TTestSuite)
  private
    FPath: string;
    function OpenWith(const ABytes: TBytes): THandle;
    procedure TestNonASCIIBytesDecodeAsUTF8;
    procedure TestTextKeepsItsLineBreaks;
    procedure TestEmptyInputIsEmptyText;
    procedure TestInputLongerThanOneReadIsWhole;
    procedure TestInvalidUTF8NamesTheSourceAndOffset;
    procedure TestLinesSplitAtLFAndCRLF;
    procedure TestLastLineWithoutBreakIsALine;
    procedure TestLineReplacesInvalidUTF8;
    procedure TestAtEndOnlyAfterTheLastLine;
    procedure TestConsoleEndOfInputIsTheFirstCtrlZ;
    procedure TestLinesEndAtCRAsReadLnEndsThem;
    procedure TestCRLFAcrossTwoReadsIsOneLineBreak;
    {$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
    procedure TestFailedReadRaisesNamingTheSource;
    procedure TestNonBlockingPipeIsWaitedFor;
    {$IFEND}
    {$IFDEF MSWINDOWS}
    procedure TestConsoleInputIsReadAsCharacters;
    {$ENDIF}
  protected
    procedure BeforeEach; override;
    procedure AfterEach; override;
  public
    procedure SetupTests; override;
  end;

function UTF8(const AText: UnicodeString): TBytes;
begin
  Result := TEncoding.UTF8.GetBytes(AText);
end;

procedure TStandardInputTests.SetupTests;
begin
  Test('Non-ASCII bytes decode as UTF-8', TestNonASCIIBytesDecodeAsUTF8);
  Test('Text keeps its line breaks', TestTextKeepsItsLineBreaks);
  Test('Empty input is empty text', TestEmptyInputIsEmptyText);
  Test('Input longer than one read is read whole',
    TestInputLongerThanOneReadIsWhole);
  Test('Invalid UTF-8 names the source and offset',
    TestInvalidUTF8NamesTheSourceAndOffset);
  Test('Lines split at LF and CR LF', TestLinesSplitAtLFAndCRLF);
  Test('A last line without a break is a line',
    TestLastLineWithoutBreakIsALine);
  Test('A line replaces invalid UTF-8', TestLineReplacesInvalidUTF8);
  Test('AtEnd only after the last line', TestAtEndOnlyAfterTheLastLine);
  Test('Console input ends at the first Ctrl-Z',
    TestConsoleEndOfInputIsTheFirstCtrlZ);
  Test('Lines end at CR, as ReadLn ends them',
    TestLinesEndAtCRAsReadLnEndsThem);
  Test('A CR LF across two reads is one line break',
    TestCRLFAcrossTwoReadsIsOneLineBreak);
  {$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
  Test('A failed read raises, naming the source',
    TestFailedReadRaisesNamingTheSource);
  Test('A non-blocking pipe is waited for, not taken as ended',
    TestNonBlockingPipeIsWaitedFor);
  {$IFEND}
  {$IFDEF MSWINDOWS}
  Test('A Windows console is read as characters',
    TestConsoleInputIsReadAsCharacters);
  {$ENDIF}
end;

procedure TStandardInputTests.BeforeEach;
begin
  FPath := '';
end;

procedure TStandardInputTests.AfterEach;
begin
  if FPath <> '' then
    DeleteFile(FPath);
end;

function TStandardInputTests.OpenWith(const ABytes: TBytes): THandle;
var
  Stream: TFileStream;
begin
  FPath := UniqueTempFileName('goccia-standard-input-');
  Stream := TFileStream.Create(FPath, fmCreate);
  try
    if Length(ABytes) > 0 then
      Stream.WriteBuffer(ABytes[0], Length(ABytes));
  finally
    Stream.Free;
  end;
  Result := FileOpen(FPath, fmOpenRead);
end;

procedure TStandardInputTests.TestNonASCIIBytesDecodeAsUTF8;
var
  Handle: THandle;
begin
  Handle := OpenWith(UTF8('s = "'#$00E9#$00FC#$20AC#$D83D#$DE00'";'));
  try
    Expect<string>(ReadHandleText(Handle, '<stdin>'))
      .ToBe('s = "'#$00E9#$00FC#$20AC#$D83D#$DE00'";');
  finally
    FileClose(Handle);
  end;
end;

procedure TStandardInputTests.TestTextKeepsItsLineBreaks;
var
  Handle: THandle;
begin
  Handle := OpenWith(UTF8('a;'#13#10'b;'#10'c;'#13'd;'));
  try
    Expect<string>(ReadHandleText(Handle, '<stdin>'))
      .ToBe('a;'#13#10'b;'#10'c;'#13'd;');
  finally
    FileClose(Handle);
  end;
end;

procedure TStandardInputTests.TestEmptyInputIsEmptyText;
var
  Handle: THandle;
begin
  Handle := OpenWith(nil);
  try
    Expect<string>(ReadHandleText(Handle, '<stdin>')).ToBe('');
  finally
    FileClose(Handle);
  end;
end;

procedure TStandardInputTests.TestInputLongerThanOneReadIsWhole;
const
  REPEATS = 50000;
var
  Handle: THandle;
  Line, Expected: UnicodeString;
  Buffer: TStringBuffer;
  I: Integer;
begin
  { two-byte characters across every read boundary }
  Line := #$00E9'x'#$4E2D;
  Buffer := TStringBuffer.Create(REPEATS * Length(Line));
  for I := 1 to REPEATS do
    Buffer.Append(Line);
  Expected := Buffer.ToString;
  Handle := OpenWith(UTF8(Expected));
  try
    Expect<Integer>(Length(ReadHandleText(Handle, '<stdin>')))
      .ToBe(Length(Expected));
  finally
    FileClose(Handle);
  end;
  Handle := FileOpen(FPath, fmOpenRead);
  try
    Expect<Boolean>(ReadHandleText(Handle, '<stdin>') = Expected).ToBe(True);
  finally
    FileClose(Handle);
  end;
end;

procedure TStandardInputTests.TestInvalidUTF8NamesTheSourceAndOffset;
var
  Handle: THandle;
  Message: string;
begin
  Handle := OpenWith(TBytes.Create(Ord('a'), Ord('b'), $FF, Ord('c')));
  try
    Message := '';
    try
      ReadHandleText(Handle, '<stdin>');
    except
      on E: EConvertError do
        Message := E.Message;
    end;
    Expect<string>(Message).ToBe('Invalid UTF-8 at byte 2 in file "<stdin>"');
  finally
    FileClose(Handle);
  end;
end;

procedure TStandardInputTests.TestLinesSplitAtLFAndCRLF;
var
  Handle: THandle;
  Reader: TStandardInputLineReader;
  Line: string;
begin
  Handle := OpenWith(UTF8('1 + 1'#10#$00E9#13#10#10'x'#10));
  Reader := TStandardInputLineReader.Create(Handle);
  try
    Expect<Boolean>(Reader.ReadLine(Line)).ToBe(True);
    Expect<string>(Line).ToBe('1 + 1');
    Expect<Boolean>(Reader.ReadLine(Line)).ToBe(True);
    Expect<string>(Line).ToBe(#$00E9);
    Expect<Boolean>(Reader.ReadLine(Line)).ToBe(True);
    Expect<string>(Line).ToBe('');
    Expect<Boolean>(Reader.ReadLine(Line)).ToBe(True);
    Expect<string>(Line).ToBe('x');
    Expect<Boolean>(Reader.ReadLine(Line)).ToBe(False);
    Expect<string>(Line).ToBe('');
  finally
    Reader.Free;
    FileClose(Handle);
  end;
end;

procedure TStandardInputTests.TestLastLineWithoutBreakIsALine;
var
  Handle: THandle;
  Reader: TStandardInputLineReader;
  Line: string;
begin
  Handle := OpenWith(UTF8('a'#10#$4E2D));
  Reader := TStandardInputLineReader.Create(Handle);
  try
    Expect<Boolean>(Reader.ReadLine(Line)).ToBe(True);
    Expect<string>(Line).ToBe('a');
    Expect<Boolean>(Reader.ReadLine(Line)).ToBe(True);
    Expect<string>(Line).ToBe(#$4E2D);
    Expect<Boolean>(Reader.ReadLine(Line)).ToBe(False);
  finally
    Reader.Free;
    FileClose(Handle);
  end;
end;

procedure TStandardInputTests.TestLineReplacesInvalidUTF8;
var
  Handle: THandle;
  Reader: TStandardInputLineReader;
  Line: string;
begin
  Handle := OpenWith(TBytes.Create(Ord('a'), $FF, Ord('b'), 10));
  Reader := TStandardInputLineReader.Create(Handle);
  try
    Expect<Boolean>(Reader.ReadLine(Line)).ToBe(True);
    Expect<string>(Line).ToBe('a'#$FFFD'b');
  finally
    Reader.Free;
    FileClose(Handle);
  end;
end;

procedure TStandardInputTests.TestAtEndOnlyAfterTheLastLine;
var
  Handle: THandle;
  Reader: TStandardInputLineReader;
  Line: string;
begin
  Handle := OpenWith(UTF8('a'#10));
  Reader := TStandardInputLineReader.Create(Handle);
  try
    Expect<Boolean>(Reader.AtEnd).ToBe(False);
    Expect<Boolean>(Reader.ReadLine(Line)).ToBe(True);
    Expect<Boolean>(Reader.AtEnd).ToBe(True);
  finally
    Reader.Free;
    FileClose(Handle);
  end;
end;

procedure TStandardInputTests.TestConsoleEndOfInputIsTheFirstCtrlZ;
begin
  Expect<Integer>(ConsoleEndOfInput('abc')).ToBe(0);
  Expect<Integer>(ConsoleEndOfInput(#26#13#10)).ToBe(1);
  Expect<Integer>(ConsoleEndOfInput('ab'#26'c'#26)).ToBe(3);
end;

procedure TStandardInputTests.TestLinesEndAtCRAsReadLnEndsThem;
var
  Handle: THandle;
  Reader: TStandardInputLineReader;
  Line: string;
begin
  Handle := OpenWith(UTF8('1+1'#13'2+2'#13#10'3+3'#13#13'4'));
  Reader := TStandardInputLineReader.Create(Handle);
  try
    Expect<Boolean>(Reader.ReadLine(Line)).ToBe(True);
    Expect<string>(Line).ToBe('1+1');
    Expect<Boolean>(Reader.ReadLine(Line)).ToBe(True);
    Expect<string>(Line).ToBe('2+2');
    Expect<Boolean>(Reader.ReadLine(Line)).ToBe(True);
    Expect<string>(Line).ToBe('3+3');
    Expect<Boolean>(Reader.ReadLine(Line)).ToBe(True);
    Expect<string>(Line).ToBe('');
    Expect<Boolean>(Reader.ReadLine(Line)).ToBe(True);
    Expect<string>(Line).ToBe('4');
    Expect<Boolean>(Reader.ReadLine(Line)).ToBe(False);
  finally
    Reader.Free;
    FileClose(Handle);
  end;
end;

{ A read takes at most 65536 bytes, so the CR ends the first read and its LF
  starts the second. }
procedure TStandardInputTests.TestCRLFAcrossTwoReadsIsOneLineBreak;
const
  FIRST_READ_BYTES = 65536;
var
  Bytes: TBytes;
  Handle: THandle;
  Reader: TStandardInputLineReader;
  Line: string;
begin
  SetLength(Bytes, FIRST_READ_BYTES + 3);
  FillChar(Bytes[0], FIRST_READ_BYTES - 1, Ord('a'));
  Bytes[FIRST_READ_BYTES - 1] := 13;
  Bytes[FIRST_READ_BYTES] := 10;
  Bytes[FIRST_READ_BYTES + 1] := Ord('b');
  Bytes[FIRST_READ_BYTES + 2] := 10;
  Handle := OpenWith(Bytes);
  Reader := TStandardInputLineReader.Create(Handle);
  try
    Expect<Boolean>(Reader.ReadLine(Line)).ToBe(True);
    Expect<Integer>(Length(Line)).ToBe(FIRST_READ_BYTES - 1);
    Expect<Boolean>(Reader.AtEnd).ToBe(False);
    Expect<Boolean>(Reader.ReadLine(Line)).ToBe(True);
    Expect<string>(Line).ToBe('b');
    Expect<Boolean>(Reader.AtEnd).ToBe(True);
  finally
    Reader.Free;
    FileClose(Handle);
  end;
end;

{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
{ A directory opens but cannot be read (EISDIR): the read is an error, not
  the end of an empty program. }
procedure TStandardInputTests.TestFailedReadRaisesNamingTheSource;
var
  Handle: THandle;
  Message: string;
begin
  { FileOpen refuses a directory, as a shell's redirect does not }
  Handle := FpOpen(RawByteString(GetTempDir(False)), O_RDONLY);
  Expect<Boolean>(cint(Handle) >= 0).ToBe(True);
  try
    Message := '';
    try
      ReadHandleText(Handle, '<stdin>');
    except
      on E: EInOutError do
        Message := E.Message;
    end;
    Expect<Boolean>(Pos('Cannot read <stdin>: ', Message) = 1).ToBe(True);
  finally
    FpClose(cint(Handle));
  end;
end;

type
  { Writes the rest of a program to a pipe after a pause, then closes it. }
  TLateWriter = class(TThread)
  private
    FDescriptor: cint;
  protected
    procedure Execute; override;
  public
    constructor Create(const ADescriptor: cint);
  end;

constructor TLateWriter.Create(const ADescriptor: cint);
begin
  FDescriptor := ADescriptor;
  inherited Create(False);
end;

procedure TLateWriter.Execute;
const
  PAUSE_MILLISECONDS = 200;
  REST: AnsiString = 'second;';
begin
  Sleep(PAUSE_MILLISECONDS);
  FpWrite(FDescriptor, REST[1], Length(REST));
  FpClose(FDescriptor);
end;

procedure TStandardInputTests.TestNonBlockingPipeIsWaitedFor;
const
  FIRST: AnsiString = 'first;';
var
  Descriptors: TFilDes;
  Writer: TLateWriter;
  Text: string;
begin
  Expect<Integer>(FpPipe(Descriptors)).ToBe(0);
  FpFcntl(Descriptors[0], F_SETFL,
    FpFcntl(Descriptors[0], F_GETFL) or O_NONBLOCK);
  FpWrite(Descriptors[1], FIRST[1], Length(FIRST));
  Writer := TLateWriter.Create(Descriptors[1]);
  try
    Text := ReadHandleText(Descriptors[0], '<stdin>');
  finally
    Writer.WaitFor;
    Writer.Free;
    FpClose(Descriptors[0]);
  end;
  Expect<string>(Text).ToBe('first;second;');
end;
{$IFEND}

{$IFDEF MSWINDOWS}
{ Types characters into a console's input buffer, as key presses. }
procedure TypeIntoConsole(const AConsole: THandle; const AText: UnicodeString);
var
  InputRecords: array of TInputRecord;
  Written: DWORD;
  I: Integer;
begin
  SetLength(InputRecords, Length(AText));
  for I := 1 to Length(AText) do
  begin
    FillChar(InputRecords[I - 1], SizeOf(TInputRecord), 0);
    InputRecords[I - 1].EventType := KEY_EVENT;
    InputRecords[I - 1].Event.KeyEvent.bKeyDown := True;
    InputRecords[I - 1].Event.KeyEvent.wRepeatCount := 1;
    InputRecords[I - 1].Event.KeyEvent.UnicodeChar := AText[I];
    case AText[I] of
      #13: InputRecords[I - 1].Event.KeyEvent.wVirtualKeyCode := VK_RETURN;
      #26:
        begin
          InputRecords[I - 1].Event.KeyEvent.wVirtualKeyCode := Ord('Z');
          InputRecords[I - 1].Event.KeyEvent.dwControlKeyState :=
            LEFT_CTRL_PRESSED;
        end;
    end;
  end;
  Written := 0;
  if not WriteConsoleInputW(AConsole, InputRecords[0], Length(InputRecords),
    Written) or (Integer(Written) <> Length(InputRecords)) then
    raise Exception.CreateFmt('WriteConsoleInputW failed: %d',
      [GetLastError]);
end;

{ Characters outside every OEM code page (the euro sign and a CJK character)
  reach the program as typed, up to the Ctrl-Z that ends console input. }
procedure TStandardInputTests.TestConsoleInputIsReadAsCharacters;
const
  CONSOLE_INPUT_NAME: UnicodeString = 'CONIN$';
var
  Console: THandle;
  Allocated: Boolean;
  SavedMode: DWORD;
  Reader: TStandardInputLineReader;
  Line: string;

  function OpenConsoleInput: THandle;
  begin
    Result := CreateFileW(PWideChar(CONSOLE_INPUT_NAME),
      GENERIC_READ or GENERIC_WRITE, FILE_SHARE_READ or FILE_SHARE_WRITE,
      nil, OPEN_EXISTING, 0, 0);
  end;

begin
  Allocated := False;
  Console := OpenConsoleInput;
  if Console = INVALID_HANDLE_VALUE then
  begin
    Allocated := AllocConsole;
    Console := OpenConsoleInput;
  end;
  if Console = INVALID_HANDLE_VALUE then
  begin
    Fail(Format('no console input to test with: %d', [GetLastError]));
    Exit;
  end;
  try
    GetConsoleMode(Console, SavedMode);
    SetConsoleMode(Console, ENABLE_LINE_INPUT or ENABLE_ECHO_INPUT or
      ENABLE_PROCESSED_INPUT);
    try
      FlushConsoleInputBuffer(Console);
      TypeIntoConsole(Console, 'a'#$00E9#$20AC#$4E2D#13'b'#26#13);
      Expect<string>(ReadHandleText(Console, '<stdin>'))
        .ToBe('a'#$00E9#$20AC#$4E2D#13#10'b');

      FlushConsoleInputBuffer(Console);
      TypeIntoConsole(Console, #$20AC'1'#13'x'#26#13);
      Reader := TStandardInputLineReader.Create(Console);
      try
        Expect<Boolean>(Reader.AtEnd).ToBe(False);
        Expect<Boolean>(Reader.ReadLine(Line)).ToBe(True);
        Expect<string>(Line).ToBe(#$20AC'1');
        Expect<Boolean>(Reader.ReadLine(Line)).ToBe(True);
        Expect<string>(Line).ToBe('x');
        Expect<Boolean>(Reader.AtEnd).ToBe(True);
        Expect<Boolean>(Reader.ReadLine(Line)).ToBe(False);
      finally
        Reader.Free;
      end;
    finally
      SetConsoleMode(Console, SavedMode);
    end;
  finally
    CloseHandle(Console);
    if Allocated then
      FreeConsole;
  end;
end;
{$ENDIF}

begin
  TestRunnerProgram.AddSuite(TStandardInputTests.Create('StandardInput'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
