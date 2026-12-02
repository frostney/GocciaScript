{ Standard input as text.

  GocciaScript source is UTF-8 whatever the locale says (ADR 0099), so
  standard input is read as bytes and decoded as UTF-8, as a file named on
  the command line is. The RTL's Text input would decode it with the code
  page of the process instead, which is ASCII under LC_ALL=C or LC_ALL=POSIX
  (every non-ASCII byte then reads as '?'), and on Windows with the
  console's input code page, even when the input is a pipe.

  A Windows console delivers characters rather than bytes, so it is read as
  UTF-16 with ReadConsoleW: every character typed reaches the program
  whatever the console's code page. Console input ends at a Ctrl-Z
  (EndOfInputKeys in Goccia.CLI.Stdin), as the RTL's Text input does there. }

unit StandardInput;

{$I Shared.inc}

interface

uses
  SysUtils;

type
  { Reads a handle one line at a time, for an interactive reader such as the
    REPL: a Windows console's characters, or bytes decoded as UTF-8 with
    U+FFFD in place of any that are not. }
  TStandardInputLineReader = class
  private
    FHandle: THandle;
    FIsConsole: Boolean;
    FPendingBytes: TBytes;
    FPendingText: UnicodeString;
    FEnded: Boolean;
    FSkipLineFeed: Boolean;
    procedure FillPending;
    function PendingCount: Integer;
    function PendingCodeUnit(const AIndex: Integer): Cardinal;
    function TakePending(const ALength, ADropped: Integer): string;
    procedure SkipLineFeed(const AMayRead: Boolean);
  public
    constructor Create(const AHandle: THandle);
    { True when no line is left. A pipe or file is read ahead to find out; a
      console is not asked until the next line is read, so a prompt can be
      shown first. }
    function AtEnd: Boolean;
    { The next line without its line break: CR, LF or CR LF, as ReadLn ends
      a line. False at the end of input, once every line before it has been
      returned. }
    function ReadLine(out ALine: string): Boolean;
  end;

{ The whole of AHandle as text: a Windows console's characters up to the
  Ctrl-Z that ends its input, and anything else's bytes decoded as UTF-8.
  Raises EConvertError naming ASourceName at the first byte that is not
  UTF-8, as ReadUTF8FileText does for a file, and EInOutError naming it when
  a read fails. Input that is not ready yet (a non-blocking pipe) is waited
  for. }
function ReadHandleText(const AHandle: THandle;
  const ASourceName: string): string;

{ ReadHandleText for standard input. }
function ReadStandardInputText(const ASourceName: string): string;

{ The handle of standard input. }
function StandardInputHandle: THandle;

{ The 1-based index of the Ctrl-Z that ends console input in AText, or 0. }
function ConsoleEndOfInput(const AText: UnicodeString): Integer;

implementation

uses
  {$IFDEF MSWINDOWS}
  Windows,
  {$ENDIF}
  {$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
  BaseUnix,
  {$IFEND}
  TextEncoding;

const
  READ_CHUNK_BYTES = 65536;
  CONSOLE_CHUNK_CHARACTERS = 4096;
  CONSOLE_END_OF_INPUT = #26;
  INVALID_UTF8_MESSAGE = 'Invalid UTF-8 at byte %d in file "%s"';
  READ_FAILED_MESSAGE = 'Cannot read %s: %s';
  { the name a read error gives standard input in the line reader }
  STANDARD_INPUT_NAME = 'standard input';

function StandardInputHandle: THandle;
begin
  {$IFDEF MSWINDOWS}
  Result := GetStdHandle(STD_INPUT_HANDLE);
  {$ELSE}
  Result := 0;
  {$ENDIF}
end;

function ConsoleEndOfInput(const AText: UnicodeString): Integer;
begin
  Result := Pos(CONSOLE_END_OF_INPUT, AText);
end;

procedure RaiseReadError(const ASourceName: string; const AError: Integer);
var
  Error: EInOutError;
begin
  Error := EInOutError.CreateFmt(READ_FAILED_MESSAGE,
    [ASourceName, SysErrorMessage(AError)]);
  Error.ErrorCode := AError;
  raise Error;
end;

{$IFDEF MSWINDOWS}
function IsConsoleInput(const AHandle: THandle): Boolean;
var
  Mode: DWORD;
begin
  Result := GetConsoleMode(AHandle, Mode);
end;

{ Appends the characters one ReadConsoleW returns to AText, up to the Ctrl-Z
  that ends console input. False once input has ended: at that Ctrl-Z, or
  when the console returns nothing. }
function ReadConsoleChunk(const AHandle: THandle;
  var AText: UnicodeString; const ASourceName: string): Boolean;
var
  Chunk: UnicodeString;
  CharactersRead: DWORD;
  EndIndex: Integer;
begin
  SetLength(Chunk, CONSOLE_CHUNK_CHARACTERS);
  CharactersRead := 0;
  if not ReadConsoleW(AHandle, PWideChar(Chunk), CONSOLE_CHUNK_CHARACTERS,
    CharactersRead, nil) then
    RaiseReadError(ASourceName, GetLastError);
  if CharactersRead = 0 then
    Exit(False);
  SetLength(Chunk, CharactersRead);
  EndIndex := ConsoleEndOfInput(Chunk);
  if EndIndex > 0 then
  begin
    AText := AText + Copy(Chunk, 1, EndIndex - 1);
    Exit(False);
  end;
  AText := AText + Chunk;
  Result := True;
end;
{$ELSE}
function IsConsoleInput(const AHandle: THandle): Boolean;
begin
  Result := False;
end;

function ReadConsoleChunk(const AHandle: THandle;
  var AText: UnicodeString; const ASourceName: string): Boolean;
begin
  Result := False;
end;
{$ENDIF}

{ Waits until AHandle has input to read, after a read of a non-blocking pipe
  found none yet. False when the read's error was something else. }
function WaitedForInput(const AHandle: THandle; const AError: Integer): Boolean;
{$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
var
  Descriptor: TPollFd;
{$IFEND}
begin
  {$IF DEFINED(UNIX) AND NOT DEFINED(LAKON)}
  if (AError <> ESysEAGAIN) and (AError <> ESysEWOULDBLOCK) then
    Exit(False);
  Descriptor.fd := cint(AHandle);
  Descriptor.events := POLLIN;
  Descriptor.revents := 0;
  { a signal ends the wait early; the read is tried again either way }
  FpPoll(@Descriptor, 1, -1);
  Result := True;
  {$ELSE}
  Result := False;
  {$IFEND}
end;

{ Whether a failed read's error is the end of input: on Windows, a pipe
  whose writer has closed it. }
function IsEndOfInputError(const AError: Integer): Boolean;
begin
  {$IFDEF MSWINDOWS}
  Result := (AError = ERROR_BROKEN_PIPE) or (AError = ERROR_HANDLE_EOF);
  {$ELSE}
  Result := False;
  {$ENDIF}
end;

{ Appends up to READ_CHUNK_BYTES of AHandle to ABytes. False at the end of
  input; a read that fails raises EInOutError naming ASourceName. }
function ReadByteChunk(const AHandle: THandle; var ABytes: TBytes;
  const ASourceName: string): Boolean;
var
  Chunk: array[0..READ_CHUNK_BYTES - 1] of Byte;
  BytesRead, Total, Error: Integer;
begin
  repeat
    BytesRead := FileRead(AHandle, Chunk[0], READ_CHUNK_BYTES);
    if BytesRead >= 0 then
      Break;
    { FPC's WASI RTL keeps no OS error code (it has no GetLastOSError) }
    {$IF DECLARED(GetLastOSError)}
    Error := GetLastOSError;
    {$ELSE}
    Error := 0;
    {$IFEND}
    if IsEndOfInputError(Error) then
      Exit(False);
    if not WaitedForInput(AHandle, Error) then
      RaiseReadError(ASourceName, Error);
  until False;
  if BytesRead = 0 then
    Exit(False);
  Total := Length(ABytes);
  SetLength(ABytes, Total + BytesRead);
  Move(Chunk[0], ABytes[Total], BytesRead);
  Result := True;
end;

function ReadHandleText(const AHandle: THandle;
  const ASourceName: string): string;
var
  Bytes: TBytes;
  Text: UnicodeString;
  ErrorOffset: Integer;
begin
  if IsConsoleInput(AHandle) then
  begin
    Text := '';
    while ReadConsoleChunk(AHandle, Text, ASourceName) do
      ;
    Exit(Text);
  end;
  SetLength(Bytes, 0);
  while ReadByteChunk(AHandle, Bytes, ASourceName) do
    ;
  if not TryDecodeUTF8(Bytes, Result, ErrorOffset) then
    raise EConvertError.CreateFmt(INVALID_UTF8_MESSAGE,
      [ErrorOffset, ASourceName]);
end;

function ReadStandardInputText(const ASourceName: string): string;
begin
  Result := ReadHandleText(StandardInputHandle, ASourceName);
end;

{ TStandardInputLineReader }

constructor TStandardInputLineReader.Create(const AHandle: THandle);
begin
  inherited Create;
  FHandle := AHandle;
  FIsConsole := IsConsoleInput(AHandle);
end;

procedure TStandardInputLineReader.FillPending;
begin
  if FIsConsole then
    FEnded := not ReadConsoleChunk(FHandle, FPendingText, STANDARD_INPUT_NAME)
  else
    FEnded := not ReadByteChunk(FHandle, FPendingBytes, STANDARD_INPUT_NAME);
end;

function TStandardInputLineReader.PendingCount: Integer;
begin
  if FIsConsole then
    Result := Length(FPendingText)
  else
    Result := Length(FPendingBytes);
end;

function TStandardInputLineReader.PendingCodeUnit(
  const AIndex: Integer): Cardinal;
begin
  if FIsConsole then
    Result := Ord(FPendingText[AIndex + 1])
  else
    Result := FPendingBytes[AIndex];
end;

{ The first ALength code units or bytes pending as text, and drops them and
  the ADropped after them. }
function TStandardInputLineReader.TakePending(
  const ALength, ADropped: Integer): string;
begin
  if FIsConsole then
  begin
    Result := Copy(FPendingText, 1, ALength);
    Delete(FPendingText, 1, ALength + ADropped);
  end
  else
  begin
    Result := DecodeUTF8WithReplacement(Copy(FPendingBytes, 0, ALength));
    FPendingBytes := Copy(FPendingBytes, ALength + ADropped,
      Length(FPendingBytes) - ALength - ADropped);
  end;
end;

{ After a line that ended at a CR, drops the LF of a CR LF, which can arrive
  in the next read. AMayRead is False when only what is pending may be
  looked at. }
procedure TStandardInputLineReader.SkipLineFeed(const AMayRead: Boolean);
begin
  if not FSkipLineFeed then
    Exit;
  if AMayRead then
    while (PendingCount = 0) and not FEnded do
      FillPending;
  if PendingCount = 0 then
  begin
    if FEnded then
      FSkipLineFeed := False;
    Exit;
  end;
  if PendingCodeUnit(0) = 10 then
    TakePending(0, 1);
  FSkipLineFeed := False;
end;

function TStandardInputLineReader.AtEnd: Boolean;
begin
  SkipLineFeed(not FIsConsole);
  if not FIsConsole then
    while (PendingCount = 0) and not FEnded do
      FillPending;
  Result := FEnded and (PendingCount = 0);
end;

function TStandardInputLineReader.ReadLine(out ALine: string): Boolean;
var
  Index: Integer;
  CodeUnit: Cardinal;
begin
  ALine := '';
  SkipLineFeed(True);
  Index := 0;
  repeat
    while Index < PendingCount do
    begin
      CodeUnit := PendingCodeUnit(Index);
      if (CodeUnit = 10) or (CodeUnit = 13) then
      begin
        ALine := TakePending(Index, 1);
        FSkipLineFeed := CodeUnit = 13;
        Exit(True);
      end;
      Inc(Index);
    end;
    if FEnded then
      Break;
    FillPending;
  until False;
  if PendingCount = 0 then
    Exit(False);
  ALine := TakePending(PendingCount, 0);
  Result := True;
end;

end.
