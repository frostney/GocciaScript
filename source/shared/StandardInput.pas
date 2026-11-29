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
    procedure FillPending;
  public
    constructor Create(const AHandle: THandle);
    { True when no line is left. A pipe or file is read ahead to find out; a
      console is not asked until the next line is read, so a prompt can be
      shown first. }
    function AtEnd: Boolean;
    { The next line without its line break (LF or CR LF). False at the end
      of input, once every line before it has been returned. }
    function ReadLine(out ALine: string): Boolean;
  end;

{ The whole of AHandle as text: a Windows console's characters up to the
  Ctrl-Z that ends its input, and anything else's bytes decoded as UTF-8.
  Raises EConvertError naming ASourceName at the first byte that is not
  UTF-8, as ReadUTF8FileText does for a file. }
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
  TextEncoding;

const
  READ_CHUNK_BYTES = 65536;
  CONSOLE_CHUNK_CHARACTERS = 4096;
  CONSOLE_END_OF_INPUT = #26;
  INVALID_UTF8_MESSAGE = 'Invalid UTF-8 at byte %d in file "%s"';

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
  var AText: UnicodeString): Boolean;
var
  Chunk: UnicodeString;
  CharactersRead: DWORD;
  EndIndex: Integer;
begin
  SetLength(Chunk, CONSOLE_CHUNK_CHARACTERS);
  CharactersRead := 0;
  if not ReadConsoleW(AHandle, PWideChar(Chunk), CONSOLE_CHUNK_CHARACTERS,
    CharactersRead, nil) or (CharactersRead = 0) then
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
  var AText: UnicodeString): Boolean;
begin
  Result := False;
end;
{$ENDIF}

{ Appends up to READ_CHUNK_BYTES of AHandle to ABytes. False at the end of
  input or on a read error. }
function ReadByteChunk(const AHandle: THandle; var ABytes: TBytes): Boolean;
var
  Chunk: array[0..READ_CHUNK_BYTES - 1] of Byte;
  BytesRead, Total: Integer;
begin
  BytesRead := FileRead(AHandle, Chunk[0], READ_CHUNK_BYTES);
  if BytesRead <= 0 then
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
    while ReadConsoleChunk(AHandle, Text) do
      ;
    Exit(Text);
  end;
  SetLength(Bytes, 0);
  while ReadByteChunk(AHandle, Bytes) do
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
    FEnded := not ReadConsoleChunk(FHandle, FPendingText)
  else
    FEnded := not ReadByteChunk(FHandle, FPendingBytes);
end;

function TStandardInputLineReader.AtEnd: Boolean;
begin
  if FIsConsole then
    Exit(FEnded and (FPendingText = ''));
  while (Length(FPendingBytes) = 0) and not FEnded do
    FillPending;
  Result := Length(FPendingBytes) = 0;
end;

function TStandardInputLineReader.ReadLine(out ALine: string): Boolean;
var
  LineEnd, Index: Integer;
  LineBytes: TBytes;
begin
  ALine := '';
  if FIsConsole then
  begin
    LineEnd := Pos(#10, FPendingText);
    while (LineEnd = 0) and not FEnded do
    begin
      FillPending;
      LineEnd := Pos(#10, FPendingText);
    end;
    if LineEnd = 0 then
    begin
      if FPendingText = '' then
        Exit(False);
      ALine := FPendingText;
      FPendingText := '';
    end
    else
    begin
      ALine := Copy(FPendingText, 1, LineEnd - 1);
      Delete(FPendingText, 1, LineEnd);
    end;
  end
  else
  begin
    LineEnd := -1;
    Index := 0;
    repeat
      while (LineEnd < 0) and (Index < Length(FPendingBytes)) do
      begin
        if FPendingBytes[Index] = 10 then
          LineEnd := Index;
        Inc(Index);
      end;
      if (LineEnd >= 0) or FEnded then
        Break;
      FillPending;
    until False;
    if LineEnd < 0 then
    begin
      if Length(FPendingBytes) = 0 then
        Exit(False);
      LineEnd := Length(FPendingBytes);
      LineBytes := Copy(FPendingBytes, 0, LineEnd);
      SetLength(FPendingBytes, 0);
    end
    else
    begin
      LineBytes := Copy(FPendingBytes, 0, LineEnd);
      FPendingBytes := Copy(FPendingBytes, LineEnd + 1,
        Length(FPendingBytes) - LineEnd - 1);
    end;
    ALine := DecodeUTF8WithReplacement(LineBytes);
  end;
  if (Length(ALine) > 0) and (ALine[Length(ALine)] = #13) then
    SetLength(ALine, Length(ALine) - 1);
  Result := True;
end;

end.
