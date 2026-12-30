{ Goccia.SandboxShellFilters - text-processing, stream, and search builtins for
  Goccia.SandboxShell (head, tail, wc, sort, uniq, cut, tr, xargs, find, sed, grep).

  Zero Goccia.* imports: operates strictly over TSandboxShell, its virtual
  filesystem, Goccia.SandboxGlob, and TSandboxShell's memory/work/regex hooks. }

unit Goccia.SandboxShellFilters;

{$I Goccia.inc}

interface

uses
  SysUtils,

  Goccia.SandboxShell,
  Goccia.SandboxVirtualFileSystem;

procedure ExecHeadCommand(const AShell: TSandboxShell;
  const AArgs: TStringArray; const AStdin: string; const AHasStdin: Boolean;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
procedure ExecTailCommand(const AShell: TSandboxShell;
  const AArgs: TStringArray; const AStdin: string; const AHasStdin: Boolean;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
procedure ExecWcCommand(const AShell: TSandboxShell;
  const AArgs: TStringArray; const AStdin: string; const AHasStdin: Boolean;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
procedure ExecSortCommand(const AShell: TSandboxShell;
  const AArgs: TStringArray; const AStdin: string; const AHasStdin: Boolean;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
procedure ExecUniqCommand(const AShell: TSandboxShell;
  const AArgs: TStringArray; const AStdin: string; const AHasStdin: Boolean;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
procedure ExecCutCommand(const AShell: TSandboxShell;
  const AArgs: TStringArray; const AStdin: string; const AHasStdin: Boolean;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
procedure ExecTrCommand(const AShell: TSandboxShell;
  const AArgs: TStringArray; const AStdin: string; const AHasStdin: Boolean;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
procedure ExecXargsCommand(const AShell: TSandboxShell;
  const AArgs: TStringArray; const AStdin: string; const AHasStdin: Boolean;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
procedure ExecFindCommand(const AShell: TSandboxShell;
  const AArgs: TStringArray; var AOutput, AError: TSandboxShellBuffer;
  var AExitCode: Integer);
procedure ExecSedCommand(const AShell: TSandboxShell;
  const AArgs: TStringArray; const AStdin: string; const AHasStdin: Boolean;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
procedure ExecGrepCommand(const AShell: TSandboxShell;
  const AArgs: TStringArray; const AStdin: string; const AHasStdin: Boolean;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);

implementation

uses
  Goccia.NumericText,
  Goccia.SandboxGlob,
  Goccia.StringIndex,
  Goccia.TextSemantics;

const
  DEFAULT_HEAD_TAIL_LINES = 10;
  DEV_NULL_PATH = '/dev/null';
  BYTES_PER_CHAR = SizeOf(WideChar);

type
  TLineSlice = record
    StartIndex: Integer;
    LineLength: Integer;
    HasNewline: Boolean;
  end;

  TLineSliceArray = array of TLineSlice;

  TIntRange = record
    LowVal: Integer;
    HighVal: Integer;
  end;

  TIntRangeArray = array of TIntRange;

function IsAsciiDigitChar(const AChar: Char): Boolean;
begin
  Result := (AChar >= '0') and (AChar <= '9');
end;

function IsAsciiSpaceChar(const AChar: Char): Boolean;
begin
  case AChar of
    ' ', #9, #10, #11, #12, #13:
      Result := True;
  else
    Result := False;
  end;
end;

function AsciiLowerChar(const AChar: Char): Char;
begin
  if (AChar >= 'A') and (AChar <= 'Z') then
    Result := Char(Ord(AChar) + 32)
  else
    Result := AChar;
end;

function AsciiLowerText(const AText: string): string;
var
  Index: Integer;
begin
  SetLength(Result, Length(AText));
  for Index := 1 to Length(AText) do
    Result[Index] := AsciiLowerChar(AText[Index]);
end;

function TryParseNonNegInt(const AText: string; out AValue: Integer): Boolean;
var
  Parsed: Int64;
begin
  Result := TryStrToInt64(Trim(AText), Parsed) and (Parsed >= 0) and
    (Parsed <= High(Integer));
  if Result then
    AValue := Integer(Parsed);
end;

function SplitLinesToSlices(const AShell: TSandboxShell; const AText: string;
  out AReservedBytes: Int64): TLineSliceArray;
var
  Count, Index, StartPos, LineLen, Cap: Integer;
  TextLen: Integer;
  NewBytes, Delta: Int64;
begin
  Result := nil;
  AReservedBytes := 0;
  TextLen := Length(AText);
  if TextLen = 0 then
    Exit;

  Count := 0;
  Cap := 0;
  StartPos := 1;
  try
    for Index := 1 to TextLen do
    begin
      if (Index and 4095) = 0 then
        AShell.PollWork;
      if AText[Index] = #10 then
      begin
        if Count >= Cap then
        begin
          if Cap = 0 then
            Cap := 64
          else
            Cap := Cap * 2;
          NewBytes := Int64(Cap) * SizeOf(TLineSlice);
          Delta := NewBytes - AReservedBytes;
          AShell.ChargeMemory(Delta, True);
          AReservedBytes := NewBytes;
          SetLength(Result, Cap);
        end;
        LineLen := Index - StartPos;
        Result[Count].StartIndex := StartPos;
        Result[Count].LineLength := LineLen;
        Result[Count].HasNewline := True;
        Inc(Count);
        StartPos := Index + 1;
      end;
    end;

    if StartPos <= TextLen then
    begin
      if Count >= Cap then
      begin
        Inc(Cap, 1);
        NewBytes := Int64(Cap) * SizeOf(TLineSlice);
        Delta := NewBytes - AReservedBytes;
        AShell.ChargeMemory(Delta, True);
        AReservedBytes := NewBytes;
        SetLength(Result, Cap);
      end;
      Result[Count].StartIndex := StartPos;
      Result[Count].LineLength := TextLen - StartPos + 1;
      Result[Count].HasNewline := False;
      Inc(Count);
    end;
    SetLength(Result, Count);
  except
    Result := nil;
    AShell.ChargeMemory(AReservedBytes, False);
    AReservedBytes := 0;
    raise;
  end;
end;

function SliceText(const AText: string; const ASlice: TLineSlice): string;
begin
  Result := Copy(AText, ASlice.StartIndex, ASlice.LineLength);
end;

function StripTrailingCR(const ALine: string): string;
begin
  if (Length(ALine) > 0) and (ALine[Length(ALine)] = #13) then
    Result := Copy(ALine, 1, Length(ALine) - 1)
  else
    Result := ALine;
end;

{ Collects raw inputs from files or stdin; returns False only if a file failed.
  When reading a file, AReservedBytes holds the live memory reservation for
  AText that the caller must release via AShell.ChargeMemory(AReservedBytes, False). }
function ReadSourceText(const AShell: TSandboxShell; const ACommand: string;
  const APath: string; const AStdin: string; const AHasStdin: Boolean;
  out AText: string; out AIsBinary: Boolean; out AReservedBytes: Int64;
  var AError: TSandboxShellBuffer; var AExitCode: Integer): Boolean;
begin
  AText := '';
  AIsBinary := False;
  AReservedBytes := 0;
  if APath = '-' then
  begin
    if AHasStdin then
      AText := AStdin;
    Exit(True);
  end;
  if APath = DEV_NULL_PATH then
    Exit(True);
  try
    AShell.ReadFileTextBounded(APath, AText, AIsBinary, AReservedBytes);
    Result := True;
  except
    on E: ESandboxFsError do
    begin
      AShell.WriteErrLine(AError, ACommand, E.Message);
      AExitCode := SANDBOX_SHELL_EXIT_FAILURE;
      Result := False;
    end;
  end;
end;

// A one-character string whose code unit is not a surrogate: every code
// unit of a text equal to it is that whole character, never half of a pair.
function IsWholeCodeUnitCharacter(const ACharacter: string): Boolean;
begin
  Result := (Length(ACharacter) = 1) and
    (not IsUnicodeSurrogateCodePoint(Ord(ACharacter[1])));
end;

function MatchSimpleGlobSegment(const APattern, AName: string;
  const AIgnoreCase: Boolean; const AShell: TSandboxShell): Boolean;
var
  Pat, Subj: string;
  PatIdx, SubjIdx, StarPat, StarSubj, PatLen, SubjLen: Integer;

  // ACodePoint is the subject's character; a class item and a range's ends
  // are whole characters of the pattern, compared by code point.
  function MatchClass(const APos: Integer; const ACodePoint: Cardinal;
    out ANextPos: Integer; out AIsClass: Boolean): Boolean;
  var
    Cursor, LowLength, HighLength: Integer;
    Negated, FirstItem, Hit: Boolean;
    LowCode, HighCode: Cardinal;
  begin
    Cursor := APos + 1;
    Negated := False;
    if (Cursor <= PatLen) and ((Pat[Cursor] = '!') or (Pat[Cursor] = '^')) then
    begin
      Negated := True;
      Inc(Cursor);
    end;
    FirstItem := True;
    Hit := False;
    while Cursor <= PatLen do
    begin
      if (Pat[Cursor] = ']') and (not FirstItem) then
      begin
        AIsClass := True;
        ANextPos := Cursor + 1;
        if Negated then
          Exit(not Hit)
        else
          Exit(Hit);
      end;
      FirstItem := False;
      TryReadCodePointAtAllowSurrogates(Pat, Cursor, LowCode, LowLength);
      if (Cursor + LowLength + 1 <= PatLen) and
         (Pat[Cursor + LowLength] = '-') and
         (Pat[Cursor + LowLength + 1] <> ']') then
      begin
        TryReadCodePointAtAllowSurrogates(Pat, Cursor + LowLength + 1,
          HighCode, HighLength);
        if (ACodePoint >= LowCode) and (ACodePoint <= HighCode) then
          Hit := True;
        Inc(Cursor, LowLength + 1 + HighLength);
      end
      else
      begin
        if ACodePoint = LowCode then
          Hit := True;
        Inc(Cursor, LowLength);
      end;
    end;
    AIsClass := False;
    ANextPos := APos + 1;
    Result := False;
  end;

var
  NextPat, SubjLength, SameLength: Integer;
  SubjCode: Cardinal;
  ClassMatched, IsClass: Boolean;
begin
  AShell.PollWork;
  if AIgnoreCase then
  begin
    Pat := AsciiLowerText(APattern);
    Subj := AsciiLowerText(AName);
  end
  else
  begin
    Pat := APattern;
    Subj := AName;
  end;
  PatLen := Length(Pat);
  SubjLen := Length(Subj);
  PatIdx := 1;
  SubjIdx := 1;
  StarPat := 0;
  StarSubj := 0;
  while SubjIdx <= SubjLen do
  begin
    if (PatIdx <= PatLen) and (Pat[PatIdx] = '*') then
    begin
      StarPat := PatIdx;
      StarSubj := SubjIdx;
      Inc(PatIdx);
    end
    else if (PatIdx <= PatLen) and (Pat[PatIdx] = '?') then
    begin
      Inc(PatIdx);
      Inc(SubjIdx, CodePointSequenceLengthAt(Subj, SubjIdx));
    end
    else if (PatIdx <= PatLen) and (Pat[PatIdx] = '[') then
    begin
      TryReadCodePointAtAllowSurrogates(Subj, SubjIdx, SubjCode, SubjLength);
      ClassMatched := MatchClass(PatIdx, SubjCode, NextPat, IsClass);
      if ClassMatched then
      begin
        PatIdx := NextPat;
        Inc(SubjIdx, SubjLength);
      end
      else if (not IsClass) and (Subj[SubjIdx] = '[') then
      begin
        Inc(PatIdx);
        Inc(SubjIdx);
      end
      else if StarPat > 0 then
      begin
        PatIdx := StarPat + 1;
        Inc(StarSubj, CodePointSequenceLengthAt(Subj, StarSubj));
        SubjIdx := StarSubj;
      end
      else
        Exit(False);
    end
    else if (PatIdx <= PatLen) and
      SameCharacterAt(Pat, PatIdx, Subj, SubjIdx, SameLength) then
    begin
      Inc(PatIdx, SameLength);
      Inc(SubjIdx, SameLength);
    end
    else if StarPat > 0 then
    begin
      PatIdx := StarPat + 1;
      Inc(StarSubj, CodePointSequenceLengthAt(Subj, StarSubj));
      SubjIdx := StarSubj;
    end
    else
      Exit(False);
  end;
  while (PatIdx <= PatLen) and (Pat[PatIdx] = '*') do
    Inc(PatIdx);
  Result := PatIdx > PatLen;
end;

{ head }

procedure ExecHeadCommand(const AShell: TSandboxShell;
  const AArgs: TStringArray; const AStdin: string; const AHasStdin: Boolean;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
var
  Index, Count, EmitCount, LineIdx: Integer;
  ByteMode: Boolean;
  Files: TStringArray;
  Arg, Content: string;
  IsBinary: Boolean;
  Slices: TLineSliceArray;
  SliceBytes, ContentBytes: Int64;
  RawBytes: TBytes;

  procedure EmitHead(const AText: string);
  var
    KeepBytes, LocalLineIdx: Integer;
  begin
    if ByteMode then
    begin
      RawBytes := TEncoding.UTF8.GetBytes(AText);
      KeepBytes := Count;
      if KeepBytes > Length(RawBytes) then
        KeepBytes := Length(RawBytes);
      if KeepBytes > 0 then
        AOutput.Append(TEncoding.UTF8.GetString(RawBytes, 0, KeepBytes));
      Exit;
    end;
    if Count = 0 then
      Exit;
    Slices := SplitLinesToSlices(AShell, AText, SliceBytes);
    try
      EmitCount := Count;
      if EmitCount > Length(Slices) then
        EmitCount := Length(Slices);
      for LocalLineIdx := 0 to EmitCount - 1 do
      begin
        AShell.PollWork;
        AOutput.Append(SliceText(AText, Slices[LocalLineIdx]));
        if Slices[LocalLineIdx].HasNewline then
          AOutput.AppendChar(#10);
      end;
    finally
      Slices := nil;
      AShell.ChargeMemory(SliceBytes, False);
    end;
  end;

begin
  Count := DEFAULT_HEAD_TAIL_LINES;
  ByteMode := False;
  Files := nil;
  Index := 0;
  while Index <= High(AArgs) do
  begin
    Arg := AArgs[Index];
    if Arg = '--' then
    begin
      Inc(Index);
      while Index <= High(AArgs) do
      begin
        SetLength(Files, Length(Files) + 1);
        Files[High(Files)] := AArgs[Index];
        Inc(Index);
      end;
      Break;
    end;
    if (Arg = '-n') or (Arg = '-c') then
    begin
      ByteMode := Arg = '-c';
      Inc(Index);
      if (Index > High(AArgs)) or (not TryParseNonNegInt(AArgs[Index], Count)) then
      begin
        AShell.WriteUsageError(AError, AExitCode, 'head',
          Arg + ' requires a non-negative integer');
        Exit;
      end;
    end
    else if (Length(Arg) > 2) and ((Copy(Arg, 1, 2) = '-n') or
      (Copy(Arg, 1, 2) = '-c')) then
    begin
      ByteMode := Arg[2] = 'c';
      if not TryParseNonNegInt(Copy(Arg, 3, MaxInt), Count) then
      begin
        AShell.WriteUsageError(AError, AExitCode, 'head',
          'invalid count: ' + Arg);
        Exit;
      end;
    end
    else if (Length(Arg) >= 2) and (Arg[1] = '-') and IsAsciiDigitChar(Arg[2]) then
    begin
      ByteMode := False;
      if not TryParseNonNegInt(Copy(Arg, 2, MaxInt), Count) then
      begin
        AShell.WriteUsageError(AError, AExitCode, 'head',
          'invalid count: ' + Arg);
        Exit;
      end;
    end
    else if (Length(Arg) > 1) and (Arg[1] = '-') then
    begin
      AShell.WriteUsageError(AError, AExitCode, 'head',
        'unknown option ' + Arg);
      Exit;
    end
    else
    begin
      SetLength(Files, Length(Files) + 1);
      Files[High(Files)] := Arg;
    end;
    Inc(Index);
  end;

  if Length(Files) = 0 then
  begin
    if AHasStdin then
      EmitHead(AStdin)
    else
      AShell.WriteUsageError(AError, AExitCode, 'head', 'missing operand');
    Exit;
  end;

  for Index := 0 to High(Files) do
  begin
    AShell.PollWork;
    if not ReadSourceText(AShell, 'head', Files[Index], AStdin, AHasStdin,
      Content, IsBinary, ContentBytes, AError, AExitCode) then
      Continue;
    try
      if Length(Files) > 1 then
      begin
        if Index > 0 then
          AOutput.AppendChar(#10);
        AOutput.AppendLine('==> ' + Files[Index] + ' <==');
      end;
      EmitHead(Content);
    finally
      Content := '';
      AShell.ChargeMemory(ContentBytes, False);
    end;
  end;
end;

{ tail }

procedure ExecTailCommand(const AShell: TSandboxShell;
  const AArgs: TStringArray; const AStdin: string; const AHasStdin: Boolean;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
var
  Index, Count, StartIdx, LineIdx: Integer;
  ByteMode, FromStart: Boolean;
  Files: TStringArray;
  Arg, ValStr, Content: string;
  IsBinary: Boolean;
  Slices: TLineSliceArray;
  SliceBytes, ContentBytes: Int64;
  RawBytes: TBytes;

  function ParseTailCount(const ASpec: string): Boolean;
  begin
    FromStart := False;
    ValStr := ASpec;
    if (Length(ValStr) > 0) and (ValStr[1] = '+') then
    begin
      FromStart := True;
      Delete(ValStr, 1, 1);
    end;
    Result := TryParseNonNegInt(ValStr, Count);
  end;

  procedure EmitTail(const AText: string);
  var
    StartByte, LenBytes, LocalLineIdx: Integer;
  begin
    if ByteMode then
    begin
      RawBytes := TEncoding.UTF8.GetBytes(AText);
      LenBytes := Length(RawBytes);
      if FromStart then
      begin
        if Count <= 1 then
          StartByte := 0
        else
          StartByte := Count - 1;
      end
      else
      begin
        if Count >= LenBytes then
          StartByte := 0
        else
          StartByte := LenBytes - Count;
      end;
      if StartByte < LenBytes then
        AOutput.Append(TEncoding.UTF8.GetString(RawBytes, StartByte,
          LenBytes - StartByte));
      Exit;
    end;

    Slices := SplitLinesToSlices(AShell, AText, SliceBytes);
    try
      if FromStart then
      begin
        if Count <= 1 then
          StartIdx := 0
        else
          StartIdx := Count - 1;
      end
      else
      begin
        if Count = 0 then
          Exit;
        StartIdx := Length(Slices) - Count;
        if StartIdx < 0 then
          StartIdx := 0;
      end;
      for LocalLineIdx := StartIdx to High(Slices) do
      begin
        AShell.PollWork;
        AOutput.Append(SliceText(AText, Slices[LocalLineIdx]));
        if Slices[LocalLineIdx].HasNewline then
          AOutput.AppendChar(#10);
      end;
    finally
      Slices := nil;
      AShell.ChargeMemory(SliceBytes, False);
    end;
  end;

begin
  Count := DEFAULT_HEAD_TAIL_LINES;
  ByteMode := False;
  FromStart := False;
  Files := nil;
  Index := 0;
  while Index <= High(AArgs) do
  begin
    Arg := AArgs[Index];
    if Arg = '--' then
    begin
      Inc(Index);
      while Index <= High(AArgs) do
      begin
        SetLength(Files, Length(Files) + 1);
        Files[High(Files)] := AArgs[Index];
        Inc(Index);
      end;
      Break;
    end;
    if (Arg = '-n') or (Arg = '-c') then
    begin
      ByteMode := Arg = '-c';
      Inc(Index);
      if (Index > High(AArgs)) or (not ParseTailCount(AArgs[Index])) then
      begin
        AShell.WriteUsageError(AError, AExitCode, 'tail',
          Arg + ' requires an integer count');
        Exit;
      end;
    end
    else if (Length(Arg) > 2) and ((Copy(Arg, 1, 2) = '-n') or
      (Copy(Arg, 1, 2) = '-c')) then
    begin
      ByteMode := Arg[2] = 'c';
      if not ParseTailCount(Copy(Arg, 3, MaxInt)) then
      begin
        AShell.WriteUsageError(AError, AExitCode, 'tail',
          'invalid count: ' + Arg);
        Exit;
      end;
    end
    else if (Length(Arg) >= 2) and (Arg[1] = '-') and IsAsciiDigitChar(Arg[2]) then
    begin
      ByteMode := False;
      if not ParseTailCount(Copy(Arg, 2, MaxInt)) then
      begin
        AShell.WriteUsageError(AError, AExitCode, 'tail',
          'invalid count: ' + Arg);
        Exit;
      end;
    end
    else if (Length(Arg) > 1) and (Arg[1] = '-') then
    begin
      AShell.WriteUsageError(AError, AExitCode, 'tail',
        'unknown option ' + Arg);
      Exit;
    end
    else
    begin
      SetLength(Files, Length(Files) + 1);
      Files[High(Files)] := Arg;
    end;
    Inc(Index);
  end;

  if Length(Files) = 0 then
  begin
    if AHasStdin then
      EmitTail(AStdin)
    else
      AShell.WriteUsageError(AError, AExitCode, 'tail', 'missing operand');
    Exit;
  end;

  for Index := 0 to High(Files) do
  begin
    AShell.PollWork;
    if not ReadSourceText(AShell, 'tail', Files[Index], AStdin, AHasStdin,
      Content, IsBinary, ContentBytes, AError, AExitCode) then
      Continue;
    try
      if Length(Files) > 1 then
      begin
        if Index > 0 then
          AOutput.AppendChar(#10);
        AOutput.AppendLine('==> ' + Files[Index] + ' <==');
      end;
      EmitTail(Content);
    finally
      Content := '';
      AShell.ChargeMemory(ContentBytes, False);
    end;
  end;
end;

{ wc }

procedure ExecWcCommand(const AShell: TSandboxShell;
  const AArgs: TStringArray; const AStdin: string; const AHasStdin: Boolean;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
var
  Flags: string;
  Files: TStringArray;
  ShowLines, ShowWords, ShowBytes, ShowChars: Boolean;
  TotalLines, TotalWords, TotalBytes, TotalChars: Int64;
  LinesCount, WordsCount, BytesCount, CharsCount: Int64;
  Index: Integer;
  Content: string;
  IsBinary: Boolean;
  ContentBytes: Int64;

  procedure CountText(const AText: string;
    out ALines, AWords, ABytes, AChars: Int64);
  var
    PosIdx: Integer;
    InWord: Boolean;
    RawBytes: TBytes;
  begin
    ALines := 0;
    AWords := 0;
    AChars := UnicodeCodePointLength(AText);
    InWord := False;
    for PosIdx := 1 to Length(AText) do
    begin
      if (PosIdx and 4095) = 0 then
        AShell.PollWork;
      if AText[PosIdx] = #10 then
        Inc(ALines);
      if IsAsciiSpaceChar(AText[PosIdx]) then
        InWord := False
      else if not InWord then
      begin
        InWord := True;
        Inc(AWords);
      end;
    end;
    RawBytes := TEncoding.UTF8.GetBytes(AText);
    ABytes := Length(RawBytes);
  end;

  procedure PrintCounts(const ALines, AWords, ABytes, AChars: Int64;
    const ALabel: string);
  var
    FirstCol: Boolean;

    procedure EmitNum(const AVal: Int64);
    begin
      if not FirstCol then
        AOutput.AppendChar(' ');
      AOutput.Append(IntegerToString(AVal));
      FirstCol := False;
    end;

  begin
    FirstCol := True;
    if ShowLines then EmitNum(ALines);
    if ShowWords then EmitNum(AWords);
    if ShowChars then EmitNum(AChars);
    if ShowBytes then EmitNum(ABytes);
    if ALabel <> '' then
    begin
      AOutput.AppendChar(' ');
      AOutput.Append(ALabel);
    end;
    AOutput.AppendChar(#10);
  end;

begin
  if not AShell.SplitFlags('wc', AArgs, 'lwcm', Flags, Files, AError,
    AExitCode) then
    Exit;
  ShowLines := Pos('l', Flags) > 0;
  ShowWords := Pos('w', Flags) > 0;
  ShowBytes := Pos('c', Flags) > 0;
  ShowChars := Pos('m', Flags) > 0;
  if not (ShowLines or ShowWords or ShowBytes or ShowChars) then
  begin
    ShowLines := True;
    ShowWords := True;
    ShowBytes := True;
  end;

  if Length(Files) = 0 then
  begin
    if not AHasStdin then
    begin
      AShell.WriteUsageError(AError, AExitCode, 'wc', 'missing operand');
      Exit;
    end;
    CountText(AStdin, LinesCount, WordsCount, BytesCount, CharsCount);
    PrintCounts(LinesCount, WordsCount, BytesCount, CharsCount, '');
    Exit;
  end;

  TotalLines := 0;
  TotalWords := 0;
  TotalBytes := 0;
  TotalChars := 0;
  for Index := 0 to High(Files) do
  begin
    AShell.PollWork;
    if not ReadSourceText(AShell, 'wc', Files[Index], AStdin, AHasStdin,
      Content, IsBinary, ContentBytes, AError, AExitCode) then
      Continue;
    try
      CountText(Content, LinesCount, WordsCount, BytesCount, CharsCount);
      Inc(TotalLines, LinesCount);
      Inc(TotalWords, WordsCount);
      Inc(TotalBytes, BytesCount);
      Inc(TotalChars, CharsCount);
      PrintCounts(LinesCount, WordsCount, BytesCount, CharsCount, Files[Index]);
    finally
      Content := '';
      AShell.ChargeMemory(ContentBytes, False);
    end;
  end;
  if Length(Files) > 1 then
    PrintCounts(TotalLines, TotalWords, TotalBytes, TotalChars, 'total');
end;

{ sort - stable O(n log n) mergesort in deterministic UTF-16 code-unit order }

procedure ExecSortCommand(const AShell: TSandboxShell;
  const AArgs: TStringArray; const AStdin: string; const AHasStdin: Boolean;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
var
  ReverseSort, UniqueSort, NumericSort, FoldCase: Boolean;
  KeyFieldStart, KeyFieldEnd: Integer;
  HasDelimiter: Boolean;
  Delimiter: string;
  DelimiterHead: Char;
  DelimiterIsCodeUnit: Boolean;
  Files: TStringArray;
  Index, LineCount: Integer;
  Arg, KeySpec, Content, LineText: string;
  IsBinary: Boolean;
  Lines, TempLines: TStringArray;
  LineCap: Integer;
  InputBuf: TSandboxShellBuffer;
  Slices: TLineSliceArray;
  FileBytes, ContentBytes, SliceBytes, ArrayBytes, LineStringsBytes, AddedLineBytes: Int64;
  InvFmt: TFormatSettings;

  function ExtractKey(const ALine: string): string;
  var
    PosIdx, FieldNum, FieldStart, FieldEnd, LenLine: Integer;
  begin
    if KeyFieldStart <= 0 then
      Exit(ALine);
    LenLine := Length(ALine);
    FieldNum := 1;
    PosIdx := 1;
    FieldStart := LenLine + 1;
    FieldEnd := LenLine;

    if HasDelimiter then
    begin
      while PosIdx <= LenLine do
      begin
        if FieldNum = KeyFieldStart then
        begin
          FieldStart := PosIdx;
          Break;
        end;
        if (ALine[PosIdx] = DelimiterHead) and (DelimiterIsCodeUnit or
          CharacterMatchesAt(ALine, PosIdx, Delimiter)) then
        begin
          Inc(FieldNum);
          Inc(PosIdx, Length(Delimiter));
        end
        else
          Inc(PosIdx);
      end;
      if FieldStart > LenLine then
        Exit('');
      if KeyFieldEnd > 0 then
      begin
        FieldNum := KeyFieldStart;
        PosIdx := FieldStart;
        while PosIdx <= LenLine do
        begin
          if (ALine[PosIdx] = DelimiterHead) and (DelimiterIsCodeUnit or
            CharacterMatchesAt(ALine, PosIdx, Delimiter)) then
          begin
            if FieldNum = KeyFieldEnd then
            begin
              FieldEnd := PosIdx - 1;
              Break;
            end;
            Inc(FieldNum);
            Inc(PosIdx, Length(Delimiter));
          end
          else
            Inc(PosIdx);
        end;
      end;
      Exit(Copy(ALine, FieldStart, FieldEnd - FieldStart + 1));
    end;

    { Whitespace-delimited fields }
    while (PosIdx <= LenLine) and IsAsciiSpaceChar(ALine[PosIdx]) do
      Inc(PosIdx);
    while PosIdx <= LenLine do
    begin
      if FieldNum = KeyFieldStart then
      begin
        FieldStart := PosIdx;
        Break;
      end;
      while (PosIdx <= LenLine) and (not IsAsciiSpaceChar(ALine[PosIdx])) do
        Inc(PosIdx);
      while (PosIdx <= LenLine) and IsAsciiSpaceChar(ALine[PosIdx]) do
        Inc(PosIdx);
      Inc(FieldNum);
    end;
    if FieldStart > LenLine then
      Exit('');
    if KeyFieldEnd > 0 then
    begin
      FieldNum := KeyFieldStart;
      PosIdx := FieldStart;
      while PosIdx <= LenLine do
      begin
        while (PosIdx <= LenLine) and (not IsAsciiSpaceChar(ALine[PosIdx])) do
          Inc(PosIdx);
        if FieldNum = KeyFieldEnd then
        begin
          FieldEnd := PosIdx - 1;
          Break;
        end;
        while (PosIdx <= LenLine) and IsAsciiSpaceChar(ALine[PosIdx]) do
          Inc(PosIdx);
        Inc(FieldNum);
      end;
    end;
    Result := Copy(ALine, FieldStart, FieldEnd - FieldStart + 1);
  end;

  function ParseLeadingNumber(const AText: string): Double;
  var
    StartPos, EndPos: Integer;
    HasDot, HasDigits: Boolean;
    SubText: string;
  begin
    StartPos := 1;
    while (StartPos <= Length(AText)) and IsAsciiSpaceChar(AText[StartPos]) do
      Inc(StartPos);
    EndPos := StartPos;
    if (EndPos <= Length(AText)) and ((AText[EndPos] = '-') or
      (AText[EndPos] = '+')) then
      Inc(EndPos);
    HasDot := False;
    HasDigits := False;
    while EndPos <= Length(AText) do
    begin
      if IsAsciiDigitChar(AText[EndPos]) then
        HasDigits := True
      else if (AText[EndPos] = '.') and (not HasDot) then
        HasDot := True
      else
        Break;
      Inc(EndPos);
    end;
    if not HasDigits then
      Exit(0.0);
    SubText := Copy(AText, StartPos, EndPos - StartPos);
    if not TryStrToFloat(SubText, Result, InvFmt) then
      Result := 0.0;
  end;

  function CompareSortLines(const ALeft, ARight: string): Integer;
  var
    LeftKey, RightKey: string;
    LeftNum, RightNum: Double;
  begin
    LeftKey := ExtractKey(ALeft);
    RightKey := ExtractKey(ARight);
    if NumericSort then
    begin
      LeftNum := ParseLeadingNumber(LeftKey);
      RightNum := ParseLeadingNumber(RightKey);
      if LeftNum < RightNum then
        Result := -1
      else if LeftNum > RightNum then
        Result := 1
      else
        Result := 0;
    end
    else
    begin
      if FoldCase then
        Result := CompareSandboxPaths(AsciiLowerText(LeftKey),
          AsciiLowerText(RightKey))
      else
        Result := CompareSandboxPaths(LeftKey, RightKey);
    end;
    if (Result = 0) and (KeyFieldStart > 0) and (not UniqueSort) then
      Result := CompareSandboxPaths(ALeft, ARight);
    if ReverseSort then
      Result := -Result;
  end;

  procedure MergeSort(const ALeft, ARight: Integer);
  var
    Mid, LeftIdx, RightIdx, OutIdx: Integer;
  begin
    if ALeft >= ARight then
      Exit;
    AShell.PollWork;
    Mid := ALeft + (ARight - ALeft) div 2;
    MergeSort(ALeft, Mid);
    MergeSort(Mid + 1, ARight);
    LeftIdx := ALeft;
    RightIdx := Mid + 1;
    OutIdx := ALeft;
    while (LeftIdx <= Mid) and (RightIdx <= ARight) do
    begin
      if CompareSortLines(Lines[LeftIdx], Lines[RightIdx]) <= 0 then
      begin
        TempLines[OutIdx] := Lines[LeftIdx];
        Inc(LeftIdx);
      end
      else
      begin
        TempLines[OutIdx] := Lines[RightIdx];
        Inc(RightIdx);
      end;
      Inc(OutIdx);
    end;
    while LeftIdx <= Mid do
    begin
      TempLines[OutIdx] := Lines[LeftIdx];
      Inc(LeftIdx);
      Inc(OutIdx);
    end;
    while RightIdx <= ARight do
    begin
      TempLines[OutIdx] := Lines[RightIdx];
      Inc(RightIdx);
      Inc(OutIdx);
    end;
    for OutIdx := ALeft to ARight do
      Lines[OutIdx] := TempLines[OutIdx];
  end;

var
  CommaPos, FlagIdx: Integer;
begin
  ReverseSort := False;
  UniqueSort := False;
  NumericSort := False;
  FoldCase := False;
  KeyFieldStart := 0;
  KeyFieldEnd := 0;
  HasDelimiter := False;
  Delimiter := '';
  DelimiterHead := #0;
  DelimiterIsCodeUnit := False;
  Files := nil;
  InvFmt := CreateInvariantFormatSettings;

  Index := 0;
  while Index <= High(AArgs) do
  begin
    Arg := AArgs[Index];
    if Arg = '--' then
    begin
      Inc(Index);
      while Index <= High(AArgs) do
      begin
        SetLength(Files, Length(Files) + 1);
        Files[High(Files)] := AArgs[Index];
        Inc(Index);
      end;
      Break;
    end;
    if Arg = '-t' then
    begin
      Inc(Index);
      if (Index > High(AArgs)) or
         (UnicodeCodePointLength(AArgs[Index]) <> 1) then
      begin
        AShell.WriteUsageError(AError, AExitCode, 'sort',
          '-t requires a single character delimiter');
        Exit;
      end;
      HasDelimiter := True;
      Delimiter := AArgs[Index];
      DelimiterHead := Delimiter[1];
      DelimiterIsCodeUnit := IsWholeCodeUnitCharacter(Delimiter);
    end
    else if (Copy(Arg, 1, 2) = '-t') and
      (UnicodeCodePointLength(Arg) = 3) then
    begin
      HasDelimiter := True;
      Delimiter := Copy(Arg, 3, MaxInt);
      DelimiterHead := Delimiter[1];
      DelimiterIsCodeUnit := IsWholeCodeUnitCharacter(Delimiter);
    end
    else if (Arg = '-k') or ((Length(Arg) > 2) and (Copy(Arg, 1, 2) = '-k')) then
    begin
      if Arg = '-k' then
      begin
        Inc(Index);
        if Index > High(AArgs) then
        begin
          AShell.WriteUsageError(AError, AExitCode, 'sort',
            '-k requires a field specification');
          Exit;
        end;
        KeySpec := AArgs[Index];
      end
      else
        KeySpec := Copy(Arg, 3, MaxInt);
      CommaPos := Pos(',', KeySpec);
      if CommaPos > 0 then
      begin
        if (not TryParseNonNegInt(Copy(KeySpec, 1, CommaPos - 1),
              KeyFieldStart)) or (KeyFieldStart < 1) or
           (not TryParseNonNegInt(Copy(KeySpec, CommaPos + 1, MaxInt),
              KeyFieldEnd)) or (KeyFieldEnd < KeyFieldStart) then
        begin
          AShell.WriteUsageError(AError, AExitCode, 'sort',
            'invalid key specification: ' + KeySpec);
          Exit;
        end;
      end
      else
      begin
        if (not TryParseNonNegInt(KeySpec, KeyFieldStart)) or
           (KeyFieldStart < 1) then
        begin
          AShell.WriteUsageError(AError, AExitCode, 'sort',
            'invalid key specification: ' + KeySpec);
          Exit;
        end;
        KeyFieldEnd := 0;
      end;
    end
    else if (Length(Arg) > 1) and (Arg[1] = '-') then
    begin
      for FlagIdx := 2 to Length(Arg) do
        case Arg[FlagIdx] of
          'r': ReverseSort := True;
          'u': UniqueSort := True;
          'n': NumericSort := True;
          'f': FoldCase := True;
        else
          AShell.WriteUsageError(AError, AExitCode, 'sort',
            'unknown option -' + DescribeCharacterAt(Arg, FlagIdx));
          Exit;
        end;
    end
    else
    begin
      SetLength(Files, Length(Files) + 1);
      Files[High(Files)] := Arg;
    end;
    Inc(Index);
  end;

  Content := '';
  ContentBytes := 0;
  try
    AShell.InitBuffer(InputBuf);
    try
      if Length(Files) = 0 then
      begin
        if AHasStdin then
          InputBuf.Append(AStdin)
        else
        begin
          AShell.WriteUsageError(AError, AExitCode, 'sort', 'missing operand');
          Exit;
        end;
      end
      else
      begin
        for Index := 0 to High(Files) do
        begin
          AShell.PollWork;
          if not ReadSourceText(AShell, 'sort', Files[Index], AStdin, AHasStdin,
            Content, IsBinary, FileBytes, AError, AExitCode) then
            Continue;
          try
            InputBuf.Append(Content);
            if (Length(Content) > 0) and (Content[Length(Content)] <> #10) then
              InputBuf.AppendChar(#10);
          finally
            Content := '';
            AShell.ChargeMemory(FileBytes, False);
          end;
        end;
      end;

      Content := InputBuf.ToString;
      if Content <> '' then
      begin
        AddedLineBytes := Int64(Length(Content)) * BYTES_PER_CHAR;
        AShell.ChargeMemory(AddedLineBytes, True);
        ContentBytes := AddedLineBytes;
      end;
    finally
      InputBuf.Release;
    end;

    if Content = '' then
      Exit;

    Slices := SplitLinesToSlices(AShell, Content, SliceBytes);
    try
      LineCount := Length(Slices);
      ArrayBytes := Int64(LineCount) * SizeOf(Pointer) * 2;
      AShell.ChargeMemory(ArrayBytes, True);
      LineStringsBytes := 0;
      try
        SetLength(Lines, LineCount);
        SetLength(TempLines, LineCount);
        LineCap := LineCount;
        for Index := 0 to LineCap - 1 do
        begin
          if (Index and 1023) = 0 then
            AShell.PollWork;
          LineText := StripTrailingCR(SliceText(Content, Slices[Index]));
          AddedLineBytes := Int64(Length(LineText)) * BYTES_PER_CHAR;
          AShell.ChargeMemory(AddedLineBytes, True);
          Inc(LineStringsBytes, AddedLineBytes);
          Lines[Index] := LineText;
        end;
        if LineCap > 1 then
          MergeSort(0, LineCap - 1);

        for Index := 0 to LineCap - 1 do
        begin
          AShell.PollWork;
          if UniqueSort and (Index > 0) and
            (CompareSortLines(Lines[Index - 1], Lines[Index]) = 0) then
            Continue;
          AOutput.AppendLine(Lines[Index]);
        end;
      finally
        Lines := nil;
        TempLines := nil;
        AShell.ChargeMemory(LineStringsBytes, False);
        AShell.ChargeMemory(ArrayBytes, False);
      end;
    finally
      Slices := nil;
      AShell.ChargeMemory(SliceBytes, False);
    end;
  finally
    Content := '';
    AShell.ChargeMemory(ContentBytes, False);
  end;
end;

{ uniq }

procedure ExecUniqCommand(const AShell: TSandboxShell;
  const AArgs: TStringArray; const AStdin: string; const AHasStdin: Boolean;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
var
  Flags: string;
  Files: TStringArray;
  CountMode, OnlyDupes, OnlyUnique, IgnoreCase: Boolean;
  Content, CurrentLine, PrevLine, OutFilePath: string;
  IsBinary: Boolean;
  Slices: TLineSliceArray;
  SliceBytes, ContentBytes: Int64;
  Index, RunCount: Integer;
  ResultBuf: TSandboxShellBuffer;
  InvFmt: TFormatSettings;

  function SameLine(const AFirst, ASecond: string): Boolean;
  begin
    if IgnoreCase then
      Result := AsciiLowerText(AFirst) = AsciiLowerText(ASecond)
    else
      Result := AFirst = ASecond;
  end;

  procedure FlushGroup(var ATarget: TSandboxShellBuffer);
  begin
    if RunCount = 0 then
      Exit;
    if OnlyDupes and (RunCount < 2) then
      Exit;
    if OnlyUnique and (RunCount > 1) then
      Exit;
    if CountMode then
      ATarget.Append(Format('%7d ', [RunCount], InvFmt));
    ATarget.AppendLine(PrevLine);
  end;

begin
  if not AShell.SplitFlags('uniq', AArgs, 'cdui', Flags, Files, AError,
    AExitCode) then
    Exit;
  if Length(Files) > 2 then
  begin
    AShell.WriteUsageError(AError, AExitCode, 'uniq', 'too many operands');
    Exit;
  end;
  CountMode := Pos('c', Flags) > 0;
  OnlyDupes := Pos('d', Flags) > 0;
  OnlyUnique := Pos('u', Flags) > 0;
  IgnoreCase := Pos('i', Flags) > 0;
  InvFmt := CreateInvariantFormatSettings;

  ContentBytes := 0;
  if Length(Files) = 0 then
  begin
    if not AHasStdin then
    begin
      AShell.WriteUsageError(AError, AExitCode, 'uniq', 'missing operand');
      Exit;
    end;
    Content := AStdin;
  end
  else
  begin
    if not ReadSourceText(AShell, 'uniq', Files[0], AStdin, AHasStdin,
      Content, IsBinary, ContentBytes, AError, AExitCode) then
      Exit;
  end;

  OutFilePath := '';
  if Length(Files) = 2 then
    OutFilePath := Files[1];

  try
    AShell.InitBuffer(ResultBuf);
    try
      Slices := SplitLinesToSlices(AShell, Content, SliceBytes);
      try
        RunCount := 0;
        PrevLine := '';
        for Index := 0 to High(Slices) do
        begin
          AShell.PollWork;
          CurrentLine := StripTrailingCR(SliceText(Content, Slices[Index]));
          if RunCount = 0 then
          begin
            PrevLine := CurrentLine;
            RunCount := 1;
          end
          else if SameLine(PrevLine, CurrentLine) then
            Inc(RunCount)
          else
          begin
            FlushGroup(ResultBuf);
            PrevLine := CurrentLine;
            RunCount := 1;
          end;
        end;
        FlushGroup(ResultBuf);

        if OutFilePath <> '' then
        begin
          if OutFilePath <> DEV_NULL_PATH then
            try
              AShell.Fs.WriteAllText(
                AShell.Fs.Normalize(OutFilePath, AShell.WorkingDirectory),
                ResultBuf.ToString);
            except
              on E: ESandboxFsError do
              begin
                AShell.WriteErrLine(AError, 'uniq', E.Message);
                AExitCode := SANDBOX_SHELL_EXIT_FAILURE;
              end;
            end;
        end
        else
          AOutput.Append(ResultBuf.ToString);
      finally
        Slices := nil;
        AShell.ChargeMemory(SliceBytes, False);
      end;
    finally
      ResultBuf.Release;
    end;
  finally
    Content := '';
    AShell.ChargeMemory(ContentBytes, False);
  end;
end;

{ cut }

function ParseCutRangeList(const ASpec: string;
  out ARanges: TIntRangeArray): Boolean;
var
  StartPos, EndPos, DashPos, LowVal, HighVal: Integer;
  Part, LeftStr, RightStr: string;
begin
  ARanges := nil;
  if ASpec = '' then
    Exit(False);
  StartPos := 1;
  while StartPos <= Length(ASpec) do
  begin
    EndPos := StartPos;
    while (EndPos <= Length(ASpec)) and (ASpec[EndPos] <> ',') do
      Inc(EndPos);
    Part := Copy(ASpec, StartPos, EndPos - StartPos);
    if Part = '' then
      Exit(False);
    DashPos := Pos('-', Part);
    if DashPos = 0 then
    begin
      if (not TryParseNonNegInt(Part, LowVal)) or (LowVal < 1) then
        Exit(False);
      HighVal := LowVal;
    end
    else
    begin
      LeftStr := Copy(Part, 1, DashPos - 1);
      RightStr := Copy(Part, DashPos + 1, MaxInt);
      if (LeftStr = '') and (RightStr = '') then
        Exit(False);
      if LeftStr = '' then
        LowVal := 1
      else if (not TryParseNonNegInt(LeftStr, LowVal)) or (LowVal < 1) then
        Exit(False);
      if RightStr = '' then
        HighVal := High(Integer)
      else if (not TryParseNonNegInt(RightStr, HighVal)) or (HighVal < LowVal) then
        Exit(False);
    end;
    SetLength(ARanges, Length(ARanges) + 1);
    ARanges[High(ARanges)].LowVal := LowVal;
    ARanges[High(ARanges)].HighVal := HighVal;
    StartPos := EndPos + 1;
  end;
  Result := Length(ARanges) > 0;
end;

procedure NormalizeCutRanges(const AShell: TSandboxShell;
  var ARanges: TIntRangeArray);
var
  Idx, Inner, OutCount: Integer;
  Current: TIntRange;
begin
  if Length(ARanges) <= 1 then
    Exit;
  for Idx := 1 to High(ARanges) do
  begin
    AShell.PollWork;
    Current := ARanges[Idx];
    Inner := Idx - 1;
    while (Inner >= 0) and (ARanges[Inner].LowVal > Current.LowVal) do
    begin
      ARanges[Inner + 1] := ARanges[Inner];
      Dec(Inner);
    end;
    ARanges[Inner + 1] := Current;
  end;
  OutCount := 0;
  for Idx := 0 to High(ARanges) do
  begin
    if (OutCount > 0) and
       ((ARanges[OutCount - 1].HighVal = High(Integer)) or
        (ARanges[Idx].LowVal <= ARanges[OutCount - 1].HighVal + 1)) then
    begin
      if ARanges[Idx].HighVal > ARanges[OutCount - 1].HighVal then
        ARanges[OutCount - 1].HighVal := ARanges[Idx].HighVal;
    end
    else
    begin
      ARanges[OutCount] := ARanges[Idx];
      Inc(OutCount);
    end;
  end;
  SetLength(ARanges, OutCount);
end;

function AdvanceInCutRanges(const AIndex: Integer;
  const ARanges: TIntRangeArray; var ARangeCursor: Integer): Boolean;
begin
  while (ARangeCursor <= High(ARanges)) and
        (ARanges[ARangeCursor].HighVal < AIndex) do
    Inc(ARangeCursor);
  Result := (ARangeCursor <= High(ARanges)) and
    (AIndex >= ARanges[ARangeCursor].LowVal) and
    (AIndex <= ARanges[ARangeCursor].HighVal);
end;

procedure ExecCutCommand(const AShell: TSandboxShell;
  const AArgs: TStringArray; const AStdin: string; const AHasStdin: Boolean;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
var
  FieldMode, CharMode, OnlyDelimited: Boolean;
  Delimiter: string;
  DelimiterHead: Char;
  DelimiterIsCodeUnit: Boolean;
  Ranges: TIntRangeArray;
  Files: TStringArray;
  Index: Integer;
  Arg, Spec, Content: string;
  IsBinary: Boolean;
  Slices: TLineSliceArray;
  SliceBytes, ContentBytes: Int64;

  // Whether ALine holds the delimiter as a whole character.
  function LineHasDelimiter(const ALine: string): Boolean;
  var
    PosIdx: Integer;
  begin
    PosIdx := Pos(DelimiterHead, ALine);
    while PosIdx > 0 do
    begin
      if DelimiterIsCodeUnit or
         CharacterMatchesAt(ALine, PosIdx, Delimiter) then
        Exit(True);
      PosIdx := Pos(DelimiterHead, ALine, PosIdx + 1);
    end;
    Result := False;
  end;

  procedure ProcessCutText(const AText: string);
  var
    LineIdx, PosIdx, FieldStart, FieldNum, EmittedCount, RangeCursor,
      Steps, CharNum, CharLength: Integer;
    Line: string;
  begin
    Slices := SplitLinesToSlices(AShell, AText, SliceBytes);
    try
      for LineIdx := 0 to High(Slices) do
      begin
        AShell.PollWork;
        Line := StripTrailingCR(SliceText(AText, Slices[LineIdx]));
        RangeCursor := 0;
        if CharMode then
        begin
          // -c counts whole characters: a surrogate pair is one, as is an
          // unpaired surrogate.
          PosIdx := 1;
          CharNum := 0;
          while PosIdx <= Length(Line) do
          begin
            Inc(CharNum);
            if (CharNum and 1023) = 0 then
              AShell.PollWork;
            CharLength := CodePointSequenceLengthAt(Line, PosIdx);
            if AdvanceInCutRanges(CharNum, Ranges, RangeCursor) then
            begin
              if CharLength = 1 then
                AOutput.AppendChar(Line[PosIdx])
              else
                AOutput.Append(Copy(Line, PosIdx, CharLength));
            end;
            Inc(PosIdx, CharLength);
          end;
          AOutput.AppendChar(#10);
          Continue;
        end;

        if not LineHasDelimiter(Line) then
        begin
          if not OnlyDelimited then
            AOutput.AppendLine(Line);
          Continue;
        end;
        FieldNum := 1;
        FieldStart := 1;
        EmittedCount := 0;
        PosIdx := 1;
        Steps := 0;
        while PosIdx <= Length(Line) + 1 do
        begin
          Inc(Steps);
          if (Steps and 1023) = 0 then
            AShell.PollWork;
          if (PosIdx > Length(Line)) or ((Line[PosIdx] = DelimiterHead) and
            (DelimiterIsCodeUnit or
             CharacterMatchesAt(Line, PosIdx, Delimiter))) then
          begin
            if AdvanceInCutRanges(FieldNum, Ranges, RangeCursor) then
            begin
              if EmittedCount > 0 then
                AOutput.Append(Delimiter);
              AOutput.Append(Copy(Line, FieldStart, PosIdx - FieldStart));
              Inc(EmittedCount);
            end;
            Inc(FieldNum);
            Inc(PosIdx, Length(Delimiter));
            FieldStart := PosIdx;
          end
          else
            Inc(PosIdx);
        end;
        AOutput.AppendChar(#10);
      end;
    finally
      Slices := nil;
      AShell.ChargeMemory(SliceBytes, False);
    end;
  end;

begin
  FieldMode := False;
  CharMode := False;
  OnlyDelimited := False;
  Delimiter := #9;
  DelimiterHead := #9;
  DelimiterIsCodeUnit := True;
  Ranges := nil;
  Files := nil;

  Index := 0;
  while Index <= High(AArgs) do
  begin
    Arg := AArgs[Index];
    if Arg = '--' then
    begin
      Inc(Index);
      while Index <= High(AArgs) do
      begin
        SetLength(Files, Length(Files) + 1);
        Files[High(Files)] := AArgs[Index];
        Inc(Index);
      end;
      Break;
    end;
    if Arg = '-s' then
      OnlyDelimited := True
    else if (Arg = '-d') or ((Length(Arg) > 2) and (Copy(Arg, 1, 2) = '-d')) then
    begin
      if Arg = '-d' then
      begin
        Inc(Index);
        if (Index > High(AArgs)) or
           (UnicodeCodePointLength(AArgs[Index]) <> 1) then
        begin
          AShell.WriteUsageError(AError, AExitCode, 'cut',
            '-d requires a single character delimiter');
          Exit;
        end;
        Delimiter := AArgs[Index];
        DelimiterHead := Delimiter[1];
        DelimiterIsCodeUnit := IsWholeCodeUnitCharacter(Delimiter);
      end
      else
      begin
        if UnicodeCodePointLength(Arg) <> 3 then
        begin
          AShell.WriteUsageError(AError, AExitCode, 'cut',
            '-d requires a single character delimiter');
          Exit;
        end;
        Delimiter := Copy(Arg, 3, MaxInt);
        DelimiterHead := Delimiter[1];
        DelimiterIsCodeUnit := IsWholeCodeUnitCharacter(Delimiter);
      end;
    end
    else if (Arg = '-f') or ((Length(Arg) > 2) and (Copy(Arg, 1, 2) = '-f')) then
    begin
      FieldMode := True;
      if Arg = '-f' then
      begin
        Inc(Index);
        if Index > High(AArgs) then
        begin
          AShell.WriteUsageError(AError, AExitCode, 'cut',
            '-f requires a field list');
          Exit;
        end;
        Spec := AArgs[Index];
      end
      else
        Spec := Copy(Arg, 3, MaxInt);
      if not ParseCutRangeList(Spec, Ranges) then
      begin
        AShell.WriteUsageError(AError, AExitCode, 'cut',
          'invalid field list: ' + Spec);
        Exit;
      end;
    end
    else if (Arg = '-c') or ((Length(Arg) > 2) and (Copy(Arg, 1, 2) = '-c')) then
    begin
      CharMode := True;
      if Arg = '-c' then
      begin
        Inc(Index);
        if Index > High(AArgs) then
        begin
          AShell.WriteUsageError(AError, AExitCode, 'cut',
            '-c requires a character list');
          Exit;
        end;
        Spec := AArgs[Index];
      end
      else
        Spec := Copy(Arg, 3, MaxInt);
      if not ParseCutRangeList(Spec, Ranges) then
      begin
        AShell.WriteUsageError(AError, AExitCode, 'cut',
          'invalid character list: ' + Spec);
        Exit;
      end;
    end
    else if (Length(Arg) > 1) and (Arg[1] = '-') then
    begin
      AShell.WriteUsageError(AError, AExitCode, 'cut',
        'unknown option ' + Arg);
      Exit;
    end
    else
    begin
      SetLength(Files, Length(Files) + 1);
      Files[High(Files)] := Arg;
    end;
    Inc(Index);
  end;

  if (not FieldMode) and (not CharMode) then
  begin
    AShell.WriteUsageError(AError, AExitCode, 'cut',
      'you must specify -f or -c');
    Exit;
  end;
  if FieldMode and CharMode then
  begin
    AShell.WriteUsageError(AError, AExitCode, 'cut',
      'only one of -f or -c may be specified');
    Exit;
  end;
  NormalizeCutRanges(AShell, Ranges);

  if Length(Files) = 0 then
  begin
    if AHasStdin then
      ProcessCutText(AStdin)
    else
      AShell.WriteUsageError(AError, AExitCode, 'cut', 'missing operand');
    Exit;
  end;
  for Index := 0 to High(Files) do
  begin
    AShell.PollWork;
    if not ReadSourceText(AShell, 'cut', Files[Index], AStdin, AHasStdin,
      Content, IsBinary, ContentBytes, AError, AExitCode) then
      Continue;
    try
      ProcessCutText(Content);
    finally
      Content := '';
      AShell.ChargeMemory(ContentBytes, False);
    end;
  end;
end;

{ tr }

type
  TTrCodePoints = array of Cardinal;

procedure AppendTrCodePoint(var ABuf: TSandboxShellBuffer;
  const ACodePoint: Cardinal);
var
  Offset: Cardinal;
begin
  if ACodePoint > $FFFF then
  begin
    Offset := ACodePoint - $10000;
    ABuf.AppendChar(Char($D800 + (Offset shr 10)));
    ABuf.AppendChar(Char($DC00 + (Offset and $3FF)));
  end
  else
    ABuf.AppendChar(Char(ACodePoint));
end;

// A tr set's characters in order. The result holds each as its UTF-16 code
// units, as it always has; when a member is a surrogate or outside the BMP,
// whose units the result alone cannot tell apart (two unpaired halves of a
// range read as a pair), ACodePoints also holds every member as one code
// point, and its bytes are charged to the run until the caller releases them
// with ReleaseTrCodePoints. Otherwise ACodePoints is nil.
function ExpandTrSet(const AShell: TSandboxShell; const ASpec: string;
  out ACodePoints: TTrCodePoints): string;
var
  Buf: TSandboxShellBuffer;
  Index, SpecLen, Count: Integer;
  StartCode, EndCode, CurCode: Cardinal;
  ChargedBytes: Int64;
  ClassName: string;

  procedure AddCodePoint(const ACodePoint: Cardinal);
  var
    UnitIdx: Integer;
    NewCapacity: Int64;
    Units: string;
  begin
    if (ACodePoints = nil) and ((ACodePoint > $FFFF) or
       IsUnicodeSurrogateCodePoint(ACodePoint)) then
    begin
      // The first such member: every member before it is one code unit.
      Count := Buf.Length;
      NewCapacity := Count + 16;
      AShell.ChargeMemory(NewCapacity * SizeOf(Cardinal), True);
      ChargedBytes := NewCapacity * SizeOf(Cardinal);
      SetLength(ACodePoints, NewCapacity);
      Units := Buf.ToString;
      for UnitIdx := 1 to Count do
        ACodePoints[UnitIdx - 1] := Ord(Units[UnitIdx]);
    end;
    AppendTrCodePoint(Buf, ACodePoint);
    if ACodePoints = nil then
      Exit;
    if Count >= Length(ACodePoints) then
    begin
      NewCapacity := Int64(Length(ACodePoints)) * 2;
      AShell.ChargeMemory(NewCapacity * SizeOf(Cardinal) - ChargedBytes,
        True);
      ChargedBytes := NewCapacity * SizeOf(Cardinal);
      SetLength(ACodePoints, NewCapacity);
    end;
    ACodePoints[Count] := ACodePoint;
    Inc(Count);
  end;

  // One character of the spec, a surrogate pair or one code unit, or an
  // escape and the character after it.
  function DecodeTrChar(var AIdx: Integer): Cardinal;
  var
    CharLength: Integer;
  begin
    if (ASpec[AIdx] = '\') and (AIdx < SpecLen) then
    begin
      Inc(AIdx);
      case ASpec[AIdx] of
        'n': Result := 10;
        't': Result := 9;
        'r': Result := 13;
        '\': Result := Ord('\');
      else
        begin
          TryReadCodePointAtAllowSurrogates(ASpec, AIdx, Result, CharLength);
          Inc(AIdx, CharLength);
          Exit;
        end;
      end;
      Inc(AIdx);
    end
    else
    begin
      TryReadCodePointAtAllowSurrogates(ASpec, AIdx, Result, CharLength);
      Inc(AIdx, CharLength);
    end;
  end;

  procedure AppendRange(const ALow, AHigh: Char);
  var
    Code: Integer;
  begin
    for Code := Ord(ALow) to Ord(AHigh) do
      AddCodePoint(Code);
  end;

var
  ClosePos, NextIdx: Integer;
begin
  ACodePoints := nil;
  Count := 0;
  ChargedBytes := 0;
  AShell.InitBuffer(Buf);
  try
    try
      SpecLen := Length(ASpec);
      Index := 1;
      while Index <= SpecLen do
      begin
        AShell.PollWork;
        if (Index + 1 <= SpecLen) and (ASpec[Index] = '[') and
           (ASpec[Index + 1] = ':') then
        begin
          ClosePos := Pos(':]', Copy(ASpec, Index + 2, MaxInt));
          if ClosePos > 0 then
          begin
            ClassName := Copy(ASpec, Index + 2, ClosePos - 1);
            if ClassName = 'lower' then
              AppendRange('a', 'z')
            else if ClassName = 'upper' then
              AppendRange('A', 'Z')
            else if ClassName = 'digit' then
              AppendRange('0', '9')
            else if ClassName = 'alpha' then
            begin
              AppendRange('A', 'Z');
              AppendRange('a', 'z');
            end
            else if ClassName = 'alnum' then
            begin
              AppendRange('0', '9');
              AppendRange('A', 'Z');
              AppendRange('a', 'z');
            end
            else if ClassName = 'space' then
            begin
              AddCodePoint(Ord(' '));
              AddCodePoint(9);
              AddCodePoint(10);
              AddCodePoint(11);
              AddCodePoint(12);
              AddCodePoint(13);
            end
            else if ClassName = 'blank' then
            begin
              AddCodePoint(Ord(' '));
              AddCodePoint(9);
            end;
            Inc(Index, ClosePos + 3);
            Continue;
          end;
        end;

        StartCode := DecodeTrChar(Index);
        if (Index <= SpecLen) and (ASpec[Index] = '-') and (Index < SpecLen) then
        begin
          NextIdx := Index + 1;
          EndCode := DecodeTrChar(NextIdx);
          if EndCode >= StartCode then
          begin
            if EndCode - StartCode > 4096 then
              raise ESandboxShellLimitError.Create('tr range too large');
            for CurCode := StartCode to EndCode do
              AddCodePoint(CurCode);
            Index := NextIdx;
            Continue;
          end;
        end;
        AddCodePoint(StartCode);
      end;
      Result := Buf.ToString;
      if ACodePoints <> nil then
      begin
        // What stays charged is what ReleaseTrCodePoints gives back.
        SetLength(ACodePoints, Count);
        AShell.ChargeMemory(ChargedBytes - Int64(Count) * SizeOf(Cardinal),
          False);
        ChargedBytes := Int64(Count) * SizeOf(Cardinal);
      end;
    except
      ACodePoints := nil;
      if ChargedBytes > 0 then
        AShell.ChargeMemory(ChargedBytes, False);
      raise;
    end;
  finally
    Buf.Release;
  end;
end;

// Releases the bytes ExpandTrSet charged for ACodePoints.
procedure ReleaseTrCodePoints(const AShell: TSandboxShell;
  var ACodePoints: TTrCodePoints);
begin
  if ACodePoints = nil then
    Exit;
  AShell.ChargeMemory(Int64(Length(ACodePoints)) * SizeOf(Cardinal), False);
  ACodePoints := nil;
end;

procedure ExecTrCommand(const AShell: TSandboxShell;
  const AArgs: TStringArray; const AStdin: string; const AHasStdin: Boolean;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
var
  Flags: string;
  Positional: TStringArray;
  DeleteMode, SqueezeMode, ComplementMode: Boolean;
  FirstSet, SecondSet, SqueezeSet: string;
  FirstCodes, SecondCodes, SqueezeCodes: TTrCodePoints;
  Index, PosInSet: Integer;
  Ch, OutCh, PrevOut: Char;
  HasPrev, InFirst: Boolean;

  // Each character of the input, a surrogate pair or one code unit, is one
  // character, and the sets are lists of code points.
  procedure TranslateWholeCharacters;
  var
    First, Second, Squeeze: TTrCodePoints;
    CharIdx, CharLength, Steps, SetPos: Integer;
    Code, OutCode, PrevCode: Cardinal;
    HasPrevCode, IsInFirst: Boolean;
    Charged: Int64;

    // A set kept as code units becomes a list of code points here, charged
    // to ACharged until the translation ends.
    function CodesOf(const ACodes: TTrCodePoints; const AUnits: string;
      var ACharged: Int64): TTrCodePoints;
    var
      UnitIdx: Integer;
      Bytes: Int64;
    begin
      if ACodes <> nil then
        Exit(ACodes);
      Result := nil;
      if AUnits = '' then
        Exit;
      Bytes := Int64(Length(AUnits)) * SizeOf(Cardinal);
      AShell.ChargeMemory(Bytes, True);
      Inc(ACharged, Bytes);
      SetLength(Result, Length(AUnits));
      for UnitIdx := 1 to Length(AUnits) do
        Result[UnitIdx - 1] := Ord(AUnits[UnitIdx]);
    end;

    function IndexOfCode(const ACodes: TTrCodePoints;
      const ACode: Cardinal): Integer;
    var
      CodeIdx: Integer;
    begin
      for CodeIdx := 0 to High(ACodes) do
        if ACodes[CodeIdx] = ACode then
          Exit(CodeIdx + 1);
      Result := 0;
    end;

  begin
    Charged := 0;
    try
      First := CodesOf(FirstCodes, FirstSet, Charged);
      Second := CodesOf(SecondCodes, SecondSet, Charged);
      Squeeze := CodesOf(SqueezeCodes, SqueezeSet, Charged);
      HasPrevCode := False;
      PrevCode := 0;
      CharIdx := 1;
      Steps := 0;
      while CharIdx <= Length(AStdin) do
      begin
        Inc(Steps);
        if (Steps and 4095) = 0 then
          AShell.PollWork;
        TryReadCodePointAtAllowSurrogates(AStdin, CharIdx, Code, CharLength);
        Inc(CharIdx, CharLength);
        SetPos := IndexOfCode(First, Code);
        IsInFirst := SetPos > 0;
        if ComplementMode then
          IsInFirst := not IsInFirst;

        if DeleteMode then
        begin
          if IsInFirst then
            Continue;
          OutCode := Code;
        end
        else if Length(Second) > 0 then
        begin
          if IsInFirst then
          begin
            if ComplementMode or (SetPos > Length(Second)) then
              OutCode := Second[High(Second)]
            else
              OutCode := Second[SetPos - 1];
          end
          else
            OutCode := Code;
        end
        else
          OutCode := Code;

        if SqueezeMode and HasPrevCode and (OutCode = PrevCode) and
           (IndexOfCode(Squeeze, OutCode) > 0) then
          Continue;
        AppendTrCodePoint(AOutput, OutCode);
        PrevCode := OutCode;
        HasPrevCode := True;
      end;
    finally
      AShell.ChargeMemory(Charged, False);
    end;
  end;

begin
  if not AShell.SplitFlags('tr', AArgs, 'dsc', Flags, Positional, AError,
    AExitCode) then
    Exit;
  DeleteMode := Pos('d', Flags) > 0;
  SqueezeMode := Pos('s', Flags) > 0;
  ComplementMode := Pos('c', Flags) > 0;
  FirstCodes := nil;
  SecondCodes := nil;
  SqueezeCodes := nil;

  try
    if DeleteMode then
    begin
      if (Length(Positional) < 1) or
         ((not SqueezeMode) and (Length(Positional) > 1)) or
         (SqueezeMode and (Length(Positional) > 2)) then
      begin
        AShell.WriteUsageError(AError, AExitCode, 'tr',
          'expected: tr -d [-s] [-c] SET1 [SET2]');
        Exit;
      end;
      FirstSet := ExpandTrSet(AShell, Positional[0], FirstCodes);
      if SqueezeMode and (Length(Positional) = 2) then
        SqueezeSet := ExpandTrSet(AShell, Positional[1], SqueezeCodes)
      else
        SqueezeSet := '';
    end
    else if SqueezeMode and (Length(Positional) = 1) then
    begin
      FirstSet := ExpandTrSet(AShell, Positional[0], FirstCodes);
      SecondSet := '';
      SqueezeSet := FirstSet;
      // Charged before the copy exists: a refused charge leaves nothing
      // for the finally block to release.
      if FirstCodes <> nil then
      begin
        AShell.ChargeMemory(Int64(Length(FirstCodes)) * SizeOf(Cardinal),
          True);
        SqueezeCodes := Copy(FirstCodes);
      end;
    end
    else
    begin
      if Length(Positional) <> 2 then
      begin
        AShell.WriteUsageError(AError, AExitCode, 'tr',
          'expected: tr [-d] [-s] [-c] SET1 [SET2]');
        Exit;
      end;
      FirstSet := ExpandTrSet(AShell, Positional[0], FirstCodes);
      SecondSet := ExpandTrSet(AShell, Positional[1], SecondCodes);
      SqueezeSet := SecondSet;
      // Charged before the copy exists: a refused charge leaves nothing
      // for the finally block to release.
      if SecondCodes <> nil then
      begin
        AShell.ChargeMemory(Int64(Length(SecondCodes)) * SizeOf(Cardinal),
          True);
        SqueezeCodes := Copy(SecondCodes);
      end;
    end;

    if not AHasStdin then
      Exit;

    // A set member that is a surrogate or outside the BMP, or a complement
    // over input that holds a surrogate, needs whole characters; otherwise
    // every character tr meets is one code unit.
    if (FirstCodes <> nil) or (SecondCodes <> nil) or (SqueezeCodes <> nil) or
       (ComplementMode and HasSurrogateCodeUnit(AStdin)) then
    begin
      TranslateWholeCharacters;
      Exit;
    end;

    HasPrev := False;
    PrevOut := #0;
    for Index := 1 to Length(AStdin) do
    begin
      if (Index and 4095) = 0 then
        AShell.PollWork;
      Ch := AStdin[Index];
      PosInSet := Pos(Ch, FirstSet);
      InFirst := PosInSet > 0;
      if ComplementMode then
        InFirst := not InFirst;

      if DeleteMode then
      begin
        if InFirst then
          Continue;
        OutCh := Ch;
      end
      else if SecondSet <> '' then
      begin
        if InFirst then
        begin
          if ComplementMode then
            OutCh := SecondSet[Length(SecondSet)]
          else if PosInSet <= Length(SecondSet) then
            OutCh := SecondSet[PosInSet]
          else
            OutCh := SecondSet[Length(SecondSet)];
        end
        else
          OutCh := Ch;
      end
      else
        OutCh := Ch;

      if SqueezeMode and HasPrev and (OutCh = PrevOut) and
         (Pos(OutCh, SqueezeSet) > 0) then
        Continue;
      AOutput.AppendChar(OutCh);
      PrevOut := OutCh;
      HasPrev := True;
    end;
  finally
    ReleaseTrCodePoints(AShell, FirstCodes);
    ReleaseTrCodePoints(AShell, SecondCodes);
    ReleaseTrCodePoints(AShell, SqueezeCodes);
  end;
end;

{ xargs }

function BoundedReplaceAll(const AShell: TSandboxShell;
  const ASource, APattern, AReplacement: string): string;
var
  Buf: TSandboxShellBuffer;
  SrcLen, PatLen, Cursor, MatchIdx: Integer;
  Matches: Boolean;
begin
  PatLen := Length(APattern);
  SrcLen := Length(ASource);
  if (PatLen = 0) or (SrcLen < PatLen) then
    Exit(ASource);
  AShell.InitBuffer(Buf);
  try
    Cursor := 1;
    while Cursor <= SrcLen do
    begin
      if (Cursor and 255) = 0 then
        AShell.PollWork;
      Matches := False;
      if (Cursor + PatLen - 1 <= SrcLen) and (ASource[Cursor] = APattern[1]) then
      begin
        Matches := True;
        for MatchIdx := 2 to PatLen do
          if ASource[Cursor + MatchIdx - 1] <> APattern[MatchIdx] then
          begin
            Matches := False;
            Break;
          end;
      end;
      if Matches then
      begin
        Buf.Append(AReplacement);
        Inc(Cursor, PatLen);
      end
      else
      begin
        Buf.AppendChar(ASource[Cursor]);
        Inc(Cursor);
      end;
    end;
    Result := Buf.ToString;
  finally
    Buf.Release;
  end;
end;

procedure ExecXargsCommand(const AShell: TSandboxShell;
  const AArgs: TStringArray; const AStdin: string; const AHasStdin: Boolean;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
var
  MaxArgs: Integer;
  HasReplace, NullSep: Boolean;
  ReplaceStr: string;
  CmdName: string;
  InitialArgs, Items, CallArgs: TStringArray;
  Index, ItemIdx, EndIdx, ArgIdx, Invocations, SubExit: Integer;
  ItemsBytes, CallArgsBytes, AddedBytes: Int64;
  Arg: string;

  procedure AppendParsedItem(const AItem: string);
  var
    ItemBytes: Int64;
  begin
    ItemBytes := Int64(Length(AItem)) * BYTES_PER_CHAR + SizeOf(Pointer);
    if ItemsBytes + ItemBytes > AShell.ActiveMaxOutputBytes then
      raise ESandboxShellLimitError.Create('xargs input size limit exceeded');
    AShell.ChargeMemory(ItemBytes, True);
    Inc(ItemsBytes, ItemBytes);
    SetLength(Items, Length(Items) + 1);
    Items[High(Items)] := AItem;
  end;

  procedure ParseStdinItems;
  var
    PosIdx, StartPos, LenIn: Integer;
    ItemBuf: TSandboxShellBuffer;
    InSingle, InDouble: Boolean;
  begin
    Items := nil;
    if (not AHasStdin) or (AStdin = '') then
      Exit;
    LenIn := Length(AStdin);
    if NullSep then
    begin
      StartPos := 1;
      for PosIdx := 1 to LenIn + 1 do
      begin
        if (PosIdx and 4095) = 0 then
          AShell.PollWork;
        if (PosIdx > LenIn) or (AStdin[PosIdx] = #0) then
        begin
          if PosIdx > StartPos then
            AppendParsedItem(Copy(AStdin, StartPos, PosIdx - StartPos));
          StartPos := PosIdx + 1;
        end;
      end;
      Exit;
    end;

    if HasReplace then
    begin
      StartPos := 1;
      for PosIdx := 1 to LenIn + 1 do
      begin
        if (PosIdx and 4095) = 0 then
          AShell.PollWork;
        if (PosIdx > LenIn) or (AStdin[PosIdx] = #10) then
        begin
          Arg := StripTrailingCR(Copy(AStdin, StartPos, PosIdx - StartPos));
          if Arg <> '' then
            AppendParsedItem(Arg);
          StartPos := PosIdx + 1;
        end;
      end;
      Exit;
    end;

    AShell.InitBuffer(ItemBuf);
    try
      PosIdx := 1;
      while PosIdx <= LenIn do
      begin
        AShell.PollWork;
        while (PosIdx <= LenIn) and IsAsciiSpaceChar(AStdin[PosIdx]) do
          Inc(PosIdx);
        if PosIdx > LenIn then
          Break;
        ItemBuf.Clear;
        InSingle := False;
        InDouble := False;
        while PosIdx <= LenIn do
        begin
          if (not InSingle) and (not InDouble) and
             IsAsciiSpaceChar(AStdin[PosIdx]) then
            Break;
          if (AStdin[PosIdx] = '''') and (not InDouble) then
            InSingle := not InSingle
          else if (AStdin[PosIdx] = '"') and (not InSingle) then
            InDouble := not InDouble
          else if (AStdin[PosIdx] = '\') and (not InSingle) and (PosIdx < LenIn) then
          begin
            Inc(PosIdx);
            ItemBuf.AppendChar(AStdin[PosIdx]);
          end
          else
            ItemBuf.AppendChar(AStdin[PosIdx]);
          Inc(PosIdx);
        end;
        AppendParsedItem(ItemBuf.ToString);
      end;
    finally
      ItemBuf.Release;
    end;
  end;

begin
  MaxArgs := 0;
  HasReplace := False;
  ReplaceStr := '';
  NullSep := False;
  CmdName := 'echo';
  InitialArgs := nil;

  Index := 0;
  while Index <= High(AArgs) do
  begin
    Arg := AArgs[Index];
    if Arg = '-0' then
      NullSep := True
    else if (Arg = '-n') or ((Length(Arg) > 2) and (Copy(Arg, 1, 2) = '-n')) then
    begin
      if Arg = '-n' then
      begin
        Inc(Index);
        if (Index > High(AArgs)) or (not TryParseNonNegInt(AArgs[Index], MaxArgs)) or
           (MaxArgs < 1) then
        begin
          AShell.WriteUsageError(AError, AExitCode, 'xargs',
            '-n requires a positive integer');
          Exit;
        end;
      end
      else if (not TryParseNonNegInt(Copy(Arg, 3, MaxInt), MaxArgs)) or
              (MaxArgs < 1) then
      begin
        AShell.WriteUsageError(AError, AExitCode, 'xargs',
          'invalid -n value: ' + Arg);
        Exit;
      end;
    end
    else if (Arg = '-I') or ((Length(Arg) > 2) and (Copy(Arg, 1, 2) = '-I')) then
    begin
      HasReplace := True;
      if Arg = '-I' then
      begin
        Inc(Index);
        if Index > High(AArgs) then
        begin
          AShell.WriteUsageError(AError, AExitCode, 'xargs',
            '-I requires a replace string');
          Exit;
        end;
        ReplaceStr := AArgs[Index];
      end
      else
        ReplaceStr := Copy(Arg, 3, MaxInt);
    end
    else if Arg = '--' then
    begin
      Inc(Index);
      if Index <= High(AArgs) then
      begin
        CmdName := AArgs[Index];
        Inc(Index);
        while Index <= High(AArgs) do
        begin
          SetLength(InitialArgs, Length(InitialArgs) + 1);
          InitialArgs[High(InitialArgs)] := AArgs[Index];
          Inc(Index);
        end;
      end;
      Break;
    end
    else if (Length(Arg) > 1) and (Arg[1] = '-') then
    begin
      AShell.WriteUsageError(AError, AExitCode, 'xargs',
        'unknown option ' + Arg);
      Exit;
    end
    else
    begin
      CmdName := Arg;
      Inc(Index);
      while Index <= High(AArgs) do
      begin
        SetLength(InitialArgs, Length(InitialArgs) + 1);
        InitialArgs[High(InitialArgs)] := AArgs[Index];
        Inc(Index);
      end;
      Break;
    end;
    Inc(Index);
  end;

  Items := nil;
  ItemsBytes := 0;
  try
    ParseStdinItems;
    if Length(Items) = 0 then
      Exit;

    Invocations := 0;
    if HasReplace then
    begin
      for ItemIdx := 0 to High(Items) do
      begin
        AShell.PollWork;
        Inc(Invocations);
        if Invocations > DEFAULT_SANDBOX_SHELL_MAX_XARGS_INVOCATIONS then
          raise ESandboxShellLimitError.Create('xargs invocation limit exceeded');
        SetLength(CallArgs, Length(InitialArgs));
        CallArgsBytes := 0;
        try
          for ArgIdx := 0 to High(InitialArgs) do
          begin
            AShell.PollWork;
            CallArgs[ArgIdx] := BoundedReplaceAll(AShell, InitialArgs[ArgIdx],
              ReplaceStr, Items[ItemIdx]);
            AddedBytes := Int64(Length(CallArgs[ArgIdx])) * BYTES_PER_CHAR;
            if CallArgsBytes + AddedBytes > AShell.ActiveMaxOutputBytes then
              raise ESandboxShellLimitError.Create('xargs argument size limit exceeded');
            AShell.ChargeMemory(AddedBytes, True);
            Inc(CallArgsBytes, AddedBytes);
          end;
          SubExit := SANDBOX_SHELL_EXIT_OK;
          AShell.InvokeSubcommand(CmdName, CallArgs, '', False, AOutput, AError,
            SubExit);
          if SubExit <> SANDBOX_SHELL_EXIT_OK then
            AExitCode := SubExit;
        finally
          CallArgs := nil;
          AShell.ChargeMemory(CallArgsBytes, False);
        end;
      end;
      Exit;
    end;

    if MaxArgs <= 0 then
      MaxArgs := Length(Items);

    ItemIdx := 0;
    while ItemIdx <= High(Items) do
    begin
      AShell.PollWork;
      Inc(Invocations);
      if Invocations > DEFAULT_SANDBOX_SHELL_MAX_XARGS_INVOCATIONS then
        raise ESandboxShellLimitError.Create('xargs invocation limit exceeded');
      EndIdx := ItemIdx + MaxArgs - 1;
      if EndIdx > High(Items) then
        EndIdx := High(Items);
      CallArgsBytes := Int64(Length(InitialArgs) + (EndIdx - ItemIdx + 1)) *
        SizeOf(Pointer);
      AShell.ChargeMemory(CallArgsBytes, True);
      try
        SetLength(CallArgs, Length(InitialArgs) + (EndIdx - ItemIdx + 1));
        for ArgIdx := 0 to High(InitialArgs) do
          CallArgs[ArgIdx] := InitialArgs[ArgIdx];
        for ArgIdx := ItemIdx to EndIdx do
          CallArgs[Length(InitialArgs) + (ArgIdx - ItemIdx)] := Items[ArgIdx];
        SubExit := SANDBOX_SHELL_EXIT_OK;
        AShell.InvokeSubcommand(CmdName, CallArgs, '', False, AOutput, AError,
          SubExit);
        if SubExit <> SANDBOX_SHELL_EXIT_OK then
          AExitCode := SubExit;
      finally
        CallArgs := nil;
        AShell.ChargeMemory(CallArgsBytes, False);
      end;
      ItemIdx := EndIdx + 1;
    end;
  finally
    Items := nil;
    AShell.ChargeMemory(ItemsBytes, False);
  end;
end;

{ find }

type
  TFindExprKind = (
    fekTrue,
    fekName,
    fekIName,
    fekPath,
    fekType,
    fekNot,
    fekAnd,
    fekOr
  );

  PFindExpr = ^TFindExpr;
  TFindExprArray = array of PFindExpr;
  TFindExpr = record
    Kind: TFindExprKind;
    Pattern: string;
    WantDir: Boolean;
    LeftChild: PFindExpr;
    Children: TFindExprArray;
  end;

procedure ExecFindCommand(const AShell: TSandboxShell;
  const AArgs: TStringArray; var AOutput, AError: TSandboxShellBuffer;
  var AExitCode: Integer);
var
  Roots: TStringArray;
  ExprArgs: TStringArray;
  AllocatedNodes: TFindExprArray;
  Index, Cursor, MaxDepth, MinDepth, NodeCount: Integer;
  RootExpr: PFindExpr;
  ParseErr: string;

  function NewNode(const AKind: TFindExprKind): PFindExpr;
  begin
    AShell.PollWork;
    if NodeCount >= DEFAULT_SANDBOX_SHELL_MAX_EXPR_NODES then
    begin
      ParseErr := 'expression complexity limit exceeded';
      Exit(nil);
    end;
    New(Result);
    Result^ := Default(TFindExpr);
    Result^.Kind := AKind;
    if NodeCount >= Length(AllocatedNodes) then
      SetLength(AllocatedNodes, NodeCount * 2 + 16);
    AllocatedNodes[NodeCount] := Result;
    Inc(NodeCount);
  end;

  function ParseOr(const ADepth: Integer): PFindExpr; forward;

  function ParsePrimary(const ADepth: Integer): PFindExpr;
  var
    Tok: string;
    Sub: PFindExpr;
  begin
    AShell.PollWork;
    Result := nil;
    if ADepth > DEFAULT_SANDBOX_SHELL_MAX_EXPR_DEPTH then
    begin
      ParseErr := 'expression nesting limit exceeded';
      Exit;
    end;
    if Cursor > High(ExprArgs) then
    begin
      ParseErr := 'missing expression';
      Exit;
    end;
    Tok := ExprArgs[Cursor];
    if (Tok = '!') or (Tok = '-not') then
    begin
      Inc(Cursor);
      Sub := ParsePrimary(ADepth + 1);
      if ParseErr <> '' then
        Exit(nil);
      Result := NewNode(fekNot);
      if Result = nil then
        Exit(nil);
      Result^.LeftChild := Sub;
      Exit;
    end;
    if Tok = '(' then
    begin
      Inc(Cursor);
      Result := ParseOr(ADepth + 1);
      if ParseErr <> '' then
        Exit(nil);
      if (Cursor > High(ExprArgs)) or (ExprArgs[Cursor] <> ')') then
      begin
        ParseErr := 'missing '')''';
        Exit(nil);
      end;
      Inc(Cursor);
      Exit;
    end;
    if (Tok = '-name') or (Tok = '-iname') or (Tok = '-path') then
    begin
      Inc(Cursor);
      if Cursor > High(ExprArgs) then
      begin
        ParseErr := Tok + ' requires a pattern';
        Exit(nil);
      end;
      if Tok = '-name' then
        Result := NewNode(fekName)
      else if Tok = '-iname' then
        Result := NewNode(fekIName)
      else
        Result := NewNode(fekPath);
      if Result = nil then
        Exit(nil);
      Result^.Pattern := ExprArgs[Cursor];
      Inc(Cursor);
      Exit;
    end;
    if Tok = '-type' then
    begin
      Inc(Cursor);
      if (Cursor > High(ExprArgs)) or
         ((ExprArgs[Cursor] <> 'f') and (ExprArgs[Cursor] <> 'd')) then
      begin
        ParseErr := '-type requires ''f'' or ''d''';
        Exit(nil);
      end;
      Result := NewNode(fekType);
      if Result = nil then
        Exit(nil);
      Result^.WantDir := ExprArgs[Cursor] = 'd';
      Inc(Cursor);
      Exit;
    end;
    if Tok = '-print' then
    begin
      Inc(Cursor);
      Result := NewNode(fekTrue);
      Exit;
    end;
    if (Tok = '-maxdepth') or (Tok = '-mindepth') then
    begin
      Inc(Cursor);
      if (Cursor > High(ExprArgs)) or
         (not TryParseNonNegInt(ExprArgs[Cursor], Index)) then
      begin
        ParseErr := Tok + ' requires a non-negative integer';
        Exit(nil);
      end;
      if Tok = '-maxdepth' then
        MaxDepth := Index
      else
        MinDepth := Index;
      Inc(Cursor);
      Result := NewNode(fekTrue);
      Exit;
    end;
    ParseErr := 'unknown predicate: ' + Tok;
  end;

  function IsNextPrimaryStart: Boolean;
  var
    Tok: string;
  begin
    if Cursor > High(ExprArgs) then
      Exit(False);
    Tok := ExprArgs[Cursor];
    Result := (Tok <> '-o') and (Tok <> '-or') and (Tok <> ')');
  end;

  function ParseAnd(const ADepth: Integer): PFindExpr;
  var
    FirstNode, NextNode, Combined: PFindExpr;
    Items: TFindExprArray;
    Count: Integer;
  begin
    AShell.PollWork;
    if ADepth > DEFAULT_SANDBOX_SHELL_MAX_EXPR_DEPTH then
    begin
      ParseErr := 'expression nesting limit exceeded';
      Exit(nil);
    end;
    FirstNode := ParsePrimary(ADepth);
    if (ParseErr <> '') or (not IsNextPrimaryStart) then
      Exit(FirstNode);
    Items := nil;
    SetLength(Items, 2);
    Items[0] := FirstNode;
    Count := 1;
    while (ParseErr = '') and IsNextPrimaryStart do
    begin
      AShell.PollWork;
      if (ExprArgs[Cursor] = '-a') or (ExprArgs[Cursor] = '-and') then
        Inc(Cursor);
      NextNode := ParsePrimary(ADepth);
      if ParseErr <> '' then
        Exit(nil);
      if Count >= Length(Items) then
        SetLength(Items, Count * 2);
      Items[Count] := NextNode;
      Inc(Count);
    end;
    SetLength(Items, Count);
    Combined := NewNode(fekAnd);
    if Combined = nil then
      Exit(nil);
    Combined^.Children := Items;
    Result := Combined;
  end;

  function ParseOr(const ADepth: Integer): PFindExpr;
  var
    FirstNode, NextNode, Combined: PFindExpr;
    Items: TFindExprArray;
    Count: Integer;
  begin
    AShell.PollWork;
    if ADepth > DEFAULT_SANDBOX_SHELL_MAX_EXPR_DEPTH then
    begin
      ParseErr := 'expression nesting limit exceeded';
      Exit(nil);
    end;
    FirstNode := ParseAnd(ADepth);
    if (ParseErr <> '') or (Cursor > High(ExprArgs)) or
       ((ExprArgs[Cursor] <> '-o') and (ExprArgs[Cursor] <> '-or')) then
      Exit(FirstNode);
    Items := nil;
    SetLength(Items, 2);
    Items[0] := FirstNode;
    Count := 1;
    while (ParseErr = '') and (Cursor <= High(ExprArgs)) and
      ((ExprArgs[Cursor] = '-o') or (ExprArgs[Cursor] = '-or')) do
    begin
      AShell.PollWork;
      Inc(Cursor);
      NextNode := ParseAnd(ADepth);
      if ParseErr <> '' then
        Exit(nil);
      if Count >= Length(Items) then
        SetLength(Items, Count * 2);
      Items[Count] := NextNode;
      Inc(Count);
    end;
    SetLength(Items, Count);
    Combined := NewNode(fekOr);
    if Combined = nil then
      Exit(nil);
    Combined^.Children := Items;
    Result := Combined;
  end;

  function EvalExpr(const ANode: PFindExpr; const ADisplayPath, ABaseName: string;
    const AIsDir: Boolean): Boolean;
  var
    ChildIdx: Integer;
  begin
    AShell.PollWork;
    if ANode = nil then
      Exit(True);
    case ANode^.Kind of
      fekTrue: Result := True;
      fekName: Result := MatchSimpleGlobSegment(ANode^.Pattern, ABaseName,
        False, AShell);
      fekIName: Result := MatchSimpleGlobSegment(ANode^.Pattern, ABaseName,
        True, AShell);
      fekPath: Result := MatchSimpleGlobSegment(ANode^.Pattern, ADisplayPath,
        False, AShell);
      fekType: Result := AIsDir = ANode^.WantDir;
      fekNot: Result := not EvalExpr(ANode^.LeftChild, ADisplayPath, ABaseName,
        AIsDir);
      fekAnd:
        begin
          Result := True;
          for ChildIdx := 0 to High(ANode^.Children) do
            if not EvalExpr(ANode^.Children[ChildIdx], ADisplayPath, ABaseName,
              AIsDir) then
              Exit(False);
        end;
      fekOr:
        begin
          Result := False;
          for ChildIdx := 0 to High(ANode^.Children) do
            if EvalExpr(ANode^.Children[ChildIdx], ADisplayPath, ABaseName,
              AIsDir) then
              Exit(True);
        end;
    else
      Result := True;
    end;
  end;

  procedure WalkFind(const ACanonicalPath, ADisplayPath, ABaseName: string;
    const AIsDir: Boolean; const ADepth: Integer);
  var
    Entries: TSandboxFsStatArray;
    Idx, Inner: Integer;
    SwapStat: TSandboxFsStat;
    ChildDisplay: string;
  begin
    AShell.PollWork;
    if ADepth > DEFAULT_SANDBOX_SHELL_MAX_TREE_DEPTH then
      raise ESandboxShellLimitError.Create('find recursion limit exceeded');
    if (ADepth >= MinDepth) and (ADepth <= MaxDepth) then
    begin
      if EvalExpr(RootExpr, ADisplayPath, ABaseName, AIsDir) then
        AOutput.AppendLine(ADisplayPath);
    end;
    if (not AIsDir) or (ADepth >= MaxDepth) then
      Exit;

    Entries := AShell.Fs.List(ACanonicalPath);
    for Idx := 1 to High(Entries) do
    begin
      AShell.PollWork;
      SwapStat := Entries[Idx];
      Inner := Idx - 1;
      while (Inner >= 0) and
        (CompareSandboxPaths(Entries[Inner].Name, SwapStat.Name) > 0) do
      begin
        Entries[Inner + 1] := Entries[Inner];
        Dec(Inner);
      end;
      Entries[Inner + 1] := SwapStat;
    end;

    for Idx := 0 to High(Entries) do
    begin
      if (ADisplayPath = '/') or
         ((Length(ADisplayPath) > 0) and
          (ADisplayPath[Length(ADisplayPath)] = '/')) then
        ChildDisplay := ADisplayPath + Entries[Idx].Name
      else
        ChildDisplay := ADisplayPath + '/' + Entries[Idx].Name;
      WalkFind(Entries[Idx].Path, ChildDisplay, Entries[Idx].Name,
        Entries[Idx].Kind = nkDirectory, ADepth + 1);
    end;
  end;

var
  NormRoot, BaseName: string;
  StatInfo: TSandboxFsStat;
begin
  Roots := nil;
  ExprArgs := nil;
  Index := 0;
  while (Index <= High(AArgs)) and (Length(AArgs[Index]) > 0) and
    (AArgs[Index][1] <> '-') and (AArgs[Index] <> '!') and
    (AArgs[Index] <> '(') do
  begin
    SetLength(Roots, Length(Roots) + 1);
    Roots[High(Roots)] := AArgs[Index];
    Inc(Index);
  end;
  if Length(Roots) = 0 then
  begin
    SetLength(Roots, 1);
    Roots[0] := '.';
  end;
  while Index <= High(AArgs) do
  begin
    SetLength(ExprArgs, Length(ExprArgs) + 1);
    ExprArgs[High(ExprArgs)] := AArgs[Index];
    Inc(Index);
  end;

  MaxDepth := DEFAULT_SANDBOX_SHELL_MAX_TREE_DEPTH;
  MinDepth := 0;
  AllocatedNodes := nil;
  NodeCount := 0;
  RootExpr := nil;
  ParseErr := '';
  try
    if Length(ExprArgs) > 0 then
    begin
      Cursor := 0;
      RootExpr := ParseOr(0);
      if (ParseErr = '') and (Cursor <= High(ExprArgs)) then
        ParseErr := 'unexpected argument: ' + ExprArgs[Cursor];
      if ParseErr <> '' then
      begin
        AShell.WriteUsageError(AError, AExitCode, 'find', ParseErr);
        Exit;
      end;
    end;

    for Index := 0 to High(Roots) do
    begin
      AShell.PollWork;
      NormRoot := AShell.Fs.Normalize(Roots[Index], AShell.WorkingDirectory);
      try
        StatInfo := AShell.Fs.Stat(NormRoot);
      except
        on E: ESandboxFsError do
        begin
          AShell.WriteErrLine(AError, 'find', E.Message);
          AExitCode := SANDBOX_SHELL_EXIT_FAILURE;
          Continue;
        end;
      end;
      if StatInfo.Name = '' then
        BaseName := '/'
      else
        BaseName := StatInfo.Name;
      WalkFind(NormRoot, Roots[Index], BaseName, StatInfo.Kind = nkDirectory, 0);
    end;
  finally
    for Index := NodeCount - 1 downto 0 do
      Dispose(AllocatedNodes[Index]);
    AllocatedNodes := nil;
  end;
end;

{ sed }

type
  TSedAddrKind = (
    sakNone,
    sakLine,
    sakLastLine,
    sakRegex
  );

  TSedAddr = record
    Kind: TSedAddrKind;
    LineNumber: Integer;
    RegexHandle: Pointer;
    IsHostHandle: Boolean;
  end;

  TSedCmdKind = (
    sckSubstitute,
    sckPrint,
    sckDelete,
    sckQuit,
    sckLineNumber,
    sckTransliterate
  );

  TSedCommand = record
    HasStart: Boolean;
    HasEnd: Boolean;
    StartAddr: TSedAddr;
    EndAddr: TSedAddr;
    NegateAddr: Boolean;
    InRange: Boolean;
    Kind: TSedCmdKind;
    RegexHandle: Pointer;
    IsHostHandle: Boolean;
    Replacement: string;
    GlobalFlag: Boolean;
    PrintFlag: Boolean;
    NthOccurrence: Integer;
    SrcChars: string;
    DstChars: string;
    MapsCodeUnits: Boolean;
  end;

  TSedCommandArray = array of TSedCommand;

// sed's y: the code unit index in ADstChars of the character that stands
// where the character of AText at AIndex first stands in ASrcChars, with its
// length in ADstLength; both strings are walked a character at a time, a
// surrogate pair or one code unit each. 0 when ASrcChars does not hold the
// character.
function TransliterationTarget(const ASrcChars, ADstChars, AText: string;
  const AIndex: Integer; out ADstLength: Integer): Integer;
var
  SrcIndex, DstIndex, SrcLength, MatchLength: Integer;
begin
  ADstLength := 0;
  SrcIndex := 1;
  DstIndex := 1;
  while (SrcIndex <= Length(ASrcChars)) and (DstIndex <= Length(ADstChars)) do
  begin
    SrcLength := CodePointSequenceLengthAt(ASrcChars, SrcIndex);
    ADstLength := CodePointSequenceLengthAt(ADstChars, DstIndex);
    if SameCharacterAt(ASrcChars, SrcIndex, AText, AIndex, MatchLength) then
      Exit(DstIndex);
    Inc(SrcIndex, SrcLength);
    Inc(DstIndex, ADstLength);
  end;
  ADstLength := 0;
  Result := 0;
end;

procedure ExecSedCommand(const AShell: TSandboxShell;
  const AArgs: TStringArray; const AStdin: string; const AHasStdin: Boolean;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
var
  SuppressPrint, InPlace: Boolean;
  Scripts, Files: TStringArray;
  Commands: TSedCommandArray;
  Index, FlagIdx: Integer;
  Arg, Content, ParseErr, ExtraErr, QuitErr: string;
  IsBinary: Boolean;

  procedure FreeCommands;
  var
    CmdIdx: Integer;
  begin
    for CmdIdx := 0 to High(Commands) do
    begin
      if Commands[CmdIdx].StartAddr.RegexHandle <> nil then
        AShell.FreeRegex(Commands[CmdIdx].StartAddr.RegexHandle,
          Commands[CmdIdx].StartAddr.IsHostHandle);
      if Commands[CmdIdx].EndAddr.RegexHandle <> nil then
        AShell.FreeRegex(Commands[CmdIdx].EndAddr.RegexHandle,
          Commands[CmdIdx].EndAddr.IsHostHandle);
      if Commands[CmdIdx].RegexHandle <> nil then
        AShell.FreeRegex(Commands[CmdIdx].RegexHandle,
          Commands[CmdIdx].IsHostHandle);
    end;
    Commands := nil;
  end;

  // ADelim is one character: a surrogate pair or one code unit.
  function ParseDelimited(const AScript: string; var ACursor: Integer;
    const ADelim: string; out AOutText: string): Boolean;
  var
    Buf: TSandboxShellBuffer;
    EscapedLength: Integer;
  begin
    AOutText := '';
    AShell.InitBuffer(Buf);
    try
      while ACursor <= Length(AScript) do
      begin
        if (AScript[ACursor] = '\') and (ACursor < Length(AScript)) then
        begin
          if CharacterMatchesAt(AScript, ACursor + 1, ADelim) then
          begin
            Buf.Append(ADelim);
            Inc(ACursor, 1 + Length(ADelim));
            Continue;
          end;
          EscapedLength := CodePointSequenceLengthAt(AScript, ACursor + 1);
          Buf.AppendChar('\');
          Buf.Append(Copy(AScript, ACursor + 1, EscapedLength));
          Inc(ACursor, 1 + EscapedLength);
          Continue;
        end;
        if CharacterMatchesAt(AScript, ACursor, ADelim) then
        begin
          Inc(ACursor, Length(ADelim));
          AOutText := Buf.ToString;
          Exit(True);
        end;
        Buf.AppendChar(AScript[ACursor]);
        Inc(ACursor);
      end;
      Result := False;
    finally
      Buf.Release;
    end;
  end;

  function ParseAddress(const AScript: string; var ACursor: Integer;
    out AAddr: TSedAddr; out AErr: string): Boolean;
  var
    NumStart: Integer;
    PatText, RegErr: string;
  begin
    AAddr := Default(TSedAddr);
    AErr := '';
    Result := False;
    while (ACursor <= Length(AScript)) and
      ((AScript[ACursor] = ' ') or (AScript[ACursor] = #9)) do
      Inc(ACursor);
    if ACursor > Length(AScript) then
      Exit(False);
    if AScript[ACursor] = '$' then
    begin
      AAddr.Kind := sakLastLine;
      Inc(ACursor);
      Exit(True);
    end;
    if IsAsciiDigitChar(AScript[ACursor]) then
    begin
      NumStart := ACursor;
      while (ACursor <= Length(AScript)) and IsAsciiDigitChar(AScript[ACursor]) do
        Inc(ACursor);
      if not TryParseNonNegInt(Copy(AScript, NumStart, ACursor - NumStart),
        AAddr.LineNumber) then
      begin
        AErr := 'invalid line address';
        Exit(False);
      end;
      AAddr.Kind := sakLine;
      Exit(True);
    end;
    if AScript[ACursor] = '/' then
    begin
      Inc(ACursor);
      if not ParseDelimited(AScript, ACursor, '/', PatText) then
      begin
        AErr := 'unterminated address regex';
        Exit(False);
      end;
      if not AShell.CompileRegex(PatText, False, False, AAddr.RegexHandle,
        AAddr.IsHostHandle, RegErr) then
      begin
        AErr := 'invalid regex: ' + RegErr;
        Exit(False);
      end;
      AAddr.Kind := sakRegex;
      Exit(True);
    end;
  end;

  procedure FreeSedCommandHandles(var ACmd: TSedCommand);
  begin
    AShell.FreeRegex(ACmd.StartAddr.RegexHandle, ACmd.StartAddr.IsHostHandle);
    ACmd.StartAddr.RegexHandle := nil;
    AShell.FreeRegex(ACmd.EndAddr.RegexHandle, ACmd.EndAddr.IsHostHandle);
    ACmd.EndAddr.RegexHandle := nil;
    AShell.FreeRegex(ACmd.RegexHandle, ACmd.IsHostHandle);
    ACmd.RegexHandle := nil;
  end;

  // AExtraErr names the first command followed, after any blanks, by anything
  // but a ;, a line feed, a carriage return or the end of its script. It carries
  // over from one -e script to the next and is reported only once every script
  // has parsed, so a script refused for what follows such a command, as pz is
  // for its unsupported z, keeps the error it was refused with. AQuitErr is set
  // by a q given two addresses, which GNU sed and macOS sed refuse; it carries
  // over the same way and is reported only when no other error is, so a script
  // refused for another reason, as 1,2q;z is, keeps that error.
  function ParseScript(const AScript: string; var AExtraErr, AQuitErr: string;
    out AErr: string): Boolean;
  var
    Cursor, ScriptLen: Integer;
    Cmd: TSedCommand;
    CmdChar: Char;
    Delim, PatText, RepText, RegErr: string;
    IgnoreCase, CmdOwned, HasCount: Boolean;
    Count: Int64;
    CountStart: Integer;
  begin
    AErr := '';
    Cursor := 1;
    ScriptLen := Length(AScript);
    while Cursor <= ScriptLen do
    begin
      AShell.PollWork;
      while (Cursor <= ScriptLen) and
        ((AScript[Cursor] = ' ') or (AScript[Cursor] = #9) or
         (AScript[Cursor] = ';') or (AScript[Cursor] = #10) or
         (AScript[Cursor] = #13)) do
        Inc(Cursor);
      if Cursor > ScriptLen then
        Break;

      Cmd := Default(TSedCommand);
      CmdOwned := True;
      try
        if ParseAddress(AScript, Cursor, Cmd.StartAddr, AErr) then
        begin
          Cmd.HasStart := True;
          while (Cursor <= ScriptLen) and
            ((AScript[Cursor] = ' ') or (AScript[Cursor] = #9)) do
            Inc(Cursor);
          if (Cursor <= ScriptLen) and (AScript[Cursor] = ',') then
          begin
            Inc(Cursor);
            if not ParseAddress(AScript, Cursor, Cmd.EndAddr, AErr) then
            begin
              if AErr = '' then
                AErr := 'expected second address after '',''';
              Exit(False);
            end;
            Cmd.HasEnd := True;
          end;
        end
        else if AErr <> '' then
          Exit(False);

        while (Cursor <= ScriptLen) and
          ((AScript[Cursor] = ' ') or (AScript[Cursor] = #9)) do
          Inc(Cursor);
        if (Cursor <= ScriptLen) and (AScript[Cursor] = '!') then
        begin
          Cmd.NegateAddr := True;
          Inc(Cursor);
          while (Cursor <= ScriptLen) and
            ((AScript[Cursor] = ' ') or (AScript[Cursor] = #9)) do
            Inc(Cursor);
        end;
        if Cursor > ScriptLen then
        begin
          AErr := 'missing command';
          Exit(False);
        end;

        CmdChar := AScript[Cursor];
        Inc(Cursor);
        case CmdChar of
          'p': Cmd.Kind := sckPrint;
          'd': Cmd.Kind := sckDelete;
          'q':
            begin
              if Cmd.HasEnd then
                AQuitErr := 'q command only uses one address';
              Cmd.Kind := sckQuit;
            end;
          '=': Cmd.Kind := sckLineNumber;
          's':
            begin
              if Cursor > ScriptLen then
              begin
                AErr := 'unterminated s command';
                Exit(False);
              end;
              Delim := Copy(AScript, Cursor,
                CodePointSequenceLengthAt(AScript, Cursor));
              Inc(Cursor, Length(Delim));
              if (not ParseDelimited(AScript, Cursor, Delim, PatText)) or
                 (not ParseDelimited(AScript, Cursor, Delim, RepText)) then
              begin
                AErr := 'unterminated s command';
                Exit(False);
              end;
              IgnoreCase := False;
              HasCount := False;
              Cmd.NthOccurrence := 0;
              // The flags are read as GNU sed reads them: blanks before a
              // flag are skipped, the number is one run of digits taken by
              // its value (02 is 2), and the number, g and p come once each.
              // A carriage return ends them as it did before, alone too, where
              // GNU sed takes one only before a line feed.
              while Cursor <= ScriptLen do
              begin
                while (Cursor <= ScriptLen) and
                  ((AScript[Cursor] = ' ') or (AScript[Cursor] = #9)) do
                  Inc(Cursor);
                if (Cursor > ScriptLen) or (AScript[Cursor] = ';') or
                   (AScript[Cursor] = #10) or (AScript[Cursor] = #13) then
                  Break;
                case AScript[Cursor] of
                  'g':
                    begin
                      if Cmd.GlobalFlag then
                      begin
                        AErr := 'repeated s flag: g';
                        Exit(False);
                      end;
                      Cmd.GlobalFlag := True;
                    end;
                  'i', 'I': IgnoreCase := True;
                  'p':
                    begin
                      if Cmd.PrintFlag then
                      begin
                        AErr := 'repeated s flag: p';
                        Exit(False);
                      end;
                      Cmd.PrintFlag := True;
                    end;
                  '0'..'9':
                    begin
                      CountStart := Cursor;
                      while (Cursor <= ScriptLen) and
                        IsAsciiDigitChar(AScript[Cursor]) do
                        Inc(Cursor);
                      if HasCount then
                      begin
                        AErr := 'repeated s occurrence count: ' +
                          Copy(AScript, CountStart, Cursor - CountStart);
                        Exit(False);
                      end;
                      Count := 0;
                      while CountStart < Cursor do
                      begin
                        Count := Count * 10 +
                          (Ord(AScript[CountStart]) - Ord('0'));
                        if Count > High(Integer) then
                        begin
                          AErr := 's occurrence count overflow';
                          Exit(False);
                        end;
                        Inc(CountStart);
                      end;
                      if Count = 0 then
                      begin
                        AErr := 'invalid s occurrence count: 0';
                        Exit(False);
                      end;
                      Cmd.NthOccurrence := Integer(Count);
                      HasCount := True;
                      Continue;
                    end;
                else
                  AErr := 'unknown s flag: ' +
                    DescribeCharacterAt(AScript, Cursor);
                  Exit(False);
                end;
                Inc(Cursor);
              end;
              if not AShell.CompileRegex(PatText, False, IgnoreCase,
                Cmd.RegexHandle, Cmd.IsHostHandle, RegErr) then
              begin
                AErr := 'invalid regex: ' + RegErr;
                Exit(False);
              end;
              Cmd.Kind := sckSubstitute;
              Cmd.Replacement := RepText;
            end;
          'y':
            begin
              if Cursor > ScriptLen then
              begin
                AErr := 'unterminated y command';
                Exit(False);
              end;
              Delim := Copy(AScript, Cursor,
                CodePointSequenceLengthAt(AScript, Cursor));
              Inc(Cursor, Length(Delim));
              if (not ParseDelimited(AScript, Cursor, Delim, PatText)) or
                 (not ParseDelimited(AScript, Cursor, Delim, RepText)) then
              begin
                AErr := 'unterminated y command';
                Exit(False);
              end;
              if UnicodeCodePointLength(PatText) <>
                 UnicodeCodePointLength(RepText) then
              begin
                AErr := 'y transform strings are not the same length';
                Exit(False);
              end;
              Cmd.Kind := sckTransliterate;
              Cmd.SrcChars := PatText;
              Cmd.DstChars := RepText;
              // With no surrogate in either string no half of a pair can
              // match, so the map goes code unit by code unit.
              Cmd.MapsCodeUnits := (not HasSurrogateCodeUnit(PatText)) and
                (not HasSurrogateCodeUnit(RepText));
            end;
        else
          AErr := 'unsupported sed command: ' +
            DescribeCharacterAt(AScript, Cursor - 1);
          Exit(False);
        end;

        SetLength(Commands, Length(Commands) + 1);
        Commands[High(Commands)] := Cmd;
        CmdOwned := False;
      finally
        if CmdOwned then
          FreeSedCommandHandles(Cmd);
      end;

      while (Cursor <= ScriptLen) and
        ((AScript[Cursor] = ' ') or (AScript[Cursor] = #9)) do
        Inc(Cursor);
      // A carriage return ends a command, alone too, as it ends the flags of s.
      // GNU sed refuses one after any other command, and after s takes one only
      // before a line feed.
      if (AExtraErr = '') and (Cursor <= ScriptLen) and
         not CharInSet(AScript[Cursor], [';', #10, #13]) then
        AExtraErr := 'extra characters after ' + CmdChar + ' command: ' +
          DescribeCharacterAt(AScript, Cursor);
    end;
    Result := True;
  end;

  function MatchAddr(const AAddr: TSedAddr; const ALineNum, ATotalLines: Integer;
    const ALine: string): Boolean;
  var
    MatchRes: TSandboxShellRegexMatchResult;
  begin
    case AAddr.Kind of
      sakLine: Result := ALineNum = AAddr.LineNumber;
      sakLastLine: Result := ALineNum = ATotalLines;
      sakRegex: Result := AShell.MatchRegex(AAddr.RegexHandle,
        AAddr.IsHostHandle, ALine, 1, MatchRes);
    else
      Result := True;
    end;
  end;

  function ExpandSedReplacement(const ARep: string;
    const AMatch: TSandboxShellRegexMatchResult): string;
  var
    RepBuf: TSandboxShellBuffer;
    PosIdx, GroupIdx: Integer;
  begin
    AShell.InitBuffer(RepBuf);
    try
      PosIdx := 1;
      while PosIdx <= Length(ARep) do
      begin
        if ARep[PosIdx] = '&' then
        begin
          if Length(AMatch.Groups) > 0 then
            RepBuf.Append(AMatch.Groups[0]);
          Inc(PosIdx);
        end
        else if (ARep[PosIdx] = '\') and (PosIdx < Length(ARep)) then
        begin
          Inc(PosIdx);
          case ARep[PosIdx] of
            'n': RepBuf.AppendChar(#10);
            't': RepBuf.AppendChar(#9);
            'r': RepBuf.AppendChar(#13);
            '&': RepBuf.AppendChar('&');
            '\': RepBuf.AppendChar('\');
            '0'..'9':
              begin
                GroupIdx := Ord(ARep[PosIdx]) - Ord('0');
                if GroupIdx < Length(AMatch.Groups) then
                  RepBuf.Append(AMatch.Groups[GroupIdx]);
              end;
          else
            RepBuf.AppendChar(ARep[PosIdx]);
          end;
          Inc(PosIdx);
        end
        else
        begin
          RepBuf.AppendChar(ARep[PosIdx]);
          Inc(PosIdx);
        end;
      end;
      Result := RepBuf.ToString;
    finally
      RepBuf.Release;
    end;
  end;

  // s: replaces the NthOccurrence-th match (the first without a number), and
  // with g that match and every one after it, as GNU sed does with both. A
  // step past an empty match takes the whole character after it.
  function ApplySubstitute(var ACmd: TSedCommand; var ALine: string): Boolean;
  var
    OutBuf: TSandboxShellBuffer;
    SearchPos, MatchCount, LastNonEmptyEnd, CharLength: Integer;
    MatchRes: TSandboxShellRegexMatchResult;
    TargetOccurrence: Integer;
  begin
    Result := False;
    TargetOccurrence := ACmd.NthOccurrence;
    if TargetOccurrence <= 0 then
      TargetOccurrence := 1;
    AShell.InitBuffer(OutBuf);
    try
      SearchPos := 1;
      MatchCount := 0;
      LastNonEmptyEnd := -1;
      while SearchPos <= Length(ALine) + 1 do
      begin
        AShell.PollWork;
        if not AShell.MatchRegex(ACmd.RegexHandle, ACmd.IsHostHandle, ALine,
          SearchPos, MatchRes) then
        begin
          if SearchPos <= Length(ALine) then
            OutBuf.Append(Copy(ALine, SearchPos, MaxInt));
          Break;
        end;
        if (MatchRes.MatchLength = 0) and
           (MatchRes.StartIndex = LastNonEmptyEnd) then
        begin
          if SearchPos <= Length(ALine) then
          begin
            CharLength := CodePointSequenceLengthAt(ALine, SearchPos);
            OutBuf.Append(Copy(ALine, SearchPos, CharLength));
            Inc(SearchPos, CharLength);
            Continue;
          end
          else
            Break;
        end;
        Inc(MatchCount);
        if MatchRes.StartIndex > SearchPos then
          OutBuf.Append(Copy(ALine, SearchPos, MatchRes.StartIndex - SearchPos));

        if (MatchCount = TargetOccurrence) or
           (ACmd.GlobalFlag and (MatchCount > TargetOccurrence)) then
        begin
          OutBuf.Append(ExpandSedReplacement(ACmd.Replacement, MatchRes));
          Result := True;
          if not ACmd.GlobalFlag then
          begin
            SearchPos := MatchRes.StartIndex + MatchRes.MatchLength;
            if SearchPos <= Length(ALine) then
              OutBuf.Append(Copy(ALine, SearchPos, MaxInt));
            Break;
          end;
        end
        else
          OutBuf.Append(Copy(ALine, MatchRes.StartIndex, MatchRes.MatchLength));

        if MatchRes.MatchLength = 0 then
        begin
          LastNonEmptyEnd := -1;
          if MatchRes.StartIndex <= Length(ALine) then
          begin
            CharLength := CodePointSequenceLengthAt(ALine,
              MatchRes.StartIndex);
            OutBuf.Append(Copy(ALine, MatchRes.StartIndex, CharLength));
            SearchPos := MatchRes.StartIndex + CharLength;
          end
          else
            Break;
        end
        else
        begin
          SearchPos := MatchRes.StartIndex + MatchRes.MatchLength;
          LastNonEmptyEnd := SearchPos;
        end;
      end;
      if Result then
        ALine := OutBuf.ToString;
    finally
      OutBuf.Release;
    end;
  end;

  // y: each character of ALine that ACmd.SrcChars holds becomes the
  // character at the same place in ACmd.DstChars.
  procedure TransliterateLine(const ACmd: TSedCommand; var ALine: string);
  var
    TransBuf: TSandboxShellBuffer;
    CharIdx, CharLength, MapPos, MapLength, UnitIdx: Integer;
  begin
    AShell.InitBuffer(TransBuf);
    try
      if ACmd.MapsCodeUnits then
        for CharIdx := 1 to Length(ALine) do
        begin
          MapPos := Pos(ALine[CharIdx], ACmd.SrcChars);
          if MapPos > 0 then
            TransBuf.AppendChar(ACmd.DstChars[MapPos])
          else
            TransBuf.AppendChar(ALine[CharIdx]);
        end
      else
      begin
        CharIdx := 1;
        while CharIdx <= Length(ALine) do
        begin
          CharLength := CodePointSequenceLengthAt(ALine, CharIdx);
          MapPos := TransliterationTarget(ACmd.SrcChars, ACmd.DstChars, ALine,
            CharIdx, MapLength);
          if MapPos > 0 then
            for UnitIdx := MapPos to MapPos + MapLength - 1 do
              TransBuf.AppendChar(ACmd.DstChars[UnitIdx])
          else
            for UnitIdx := CharIdx to CharIdx + CharLength - 1 do
              TransBuf.AppendChar(ALine[UnitIdx]);
          Inc(CharIdx, CharLength);
        end;
      end;
      ALine := TransBuf.ToString;
    finally
      TransBuf.Release;
    end;
  end;

  procedure RunSedOnText(const AText: string;
    var ATargetOut: TSandboxShellBuffer);
  var
    Slices: TLineSliceArray;
    SliceBytes: Int64;
    LineIdx, CmdIdx, TotalLines: Integer;
    Line: string;
    Active, Deleted, QuitNow, SubChanged: Boolean;
  begin
    for CmdIdx := 0 to High(Commands) do
      Commands[CmdIdx].InRange := False;
    Slices := SplitLinesToSlices(AShell, AText, SliceBytes);
    try
      TotalLines := Length(Slices);
      QuitNow := False;
      for LineIdx := 0 to TotalLines - 1 do
      begin
        AShell.PollWork;
        Line := StripTrailingCR(SliceText(AText, Slices[LineIdx]));
        Deleted := False;
        for CmdIdx := 0 to High(Commands) do
        begin
          if not Commands[CmdIdx].HasStart then
            Active := True
          else if not Commands[CmdIdx].HasEnd then
            Active := MatchAddr(Commands[CmdIdx].StartAddr, LineIdx + 1,
              TotalLines, Line)
          else
          begin
            if not Commands[CmdIdx].InRange then
            begin
              if MatchAddr(Commands[CmdIdx].StartAddr, LineIdx + 1,
                TotalLines, Line) then
              begin
                Commands[CmdIdx].InRange := True;
                Active := True;
                if (Commands[CmdIdx].EndAddr.Kind = sakLine) and
                   (LineIdx + 1 >= Commands[CmdIdx].EndAddr.LineNumber) then
                  Commands[CmdIdx].InRange := False;
              end
              else
                Active := False;
            end
            else
            begin
              Active := True;
              if MatchAddr(Commands[CmdIdx].EndAddr, LineIdx + 1, TotalLines,
                Line) then
                Commands[CmdIdx].InRange := False;
            end;
          end;

          if Commands[CmdIdx].NegateAddr then
            Active := not Active;
          if not Active then
            Continue;

          case Commands[CmdIdx].Kind of
            sckPrint:
              ATargetOut.AppendLine(Line);
            sckDelete:
              begin
                Deleted := True;
                Break;
              end;
            sckQuit:
              begin
                QuitNow := True;
                Break;
              end;
            sckLineNumber:
              ATargetOut.AppendLine(IntegerToString(LineIdx + 1));
            sckSubstitute:
              begin
                SubChanged := ApplySubstitute(Commands[CmdIdx], Line);
                if SubChanged and Commands[CmdIdx].PrintFlag then
                  ATargetOut.AppendLine(Line);
              end;
            sckTransliterate:
              TransliterateLine(Commands[CmdIdx], Line);
          end;
        end;

        if (not Deleted) and (not SuppressPrint) then
          ATargetOut.AppendLine(Line);
        if QuitNow then
          Break;
      end;
    finally
      Slices := nil;
      AShell.ChargeMemory(SliceBytes, False);
    end;
  end;

var
  InPlaceBuf: TSandboxShellBuffer;
  ContentBytes: Int64;
begin
  SuppressPrint := False;
  InPlace := False;
  Scripts := nil;
  Files := nil;
  Commands := nil;

  Index := 0;
  while Index <= High(AArgs) do
  begin
    Arg := AArgs[Index];
    if Arg = '--' then
    begin
      Inc(Index);
      while Index <= High(AArgs) do
      begin
        if Length(Scripts) = 0 then
        begin
          SetLength(Scripts, 1);
          Scripts[0] := AArgs[Index];
        end
        else
        begin
          SetLength(Files, Length(Files) + 1);
          Files[High(Files)] := AArgs[Index];
        end;
        Inc(Index);
      end;
      Break;
    end;
    if Arg = '-e' then
    begin
      Inc(Index);
      if Index > High(AArgs) then
      begin
        AShell.WriteUsageError(AError, AExitCode, 'sed',
          '-e requires a script argument');
        Exit;
      end;
      SetLength(Scripts, Length(Scripts) + 1);
      Scripts[High(Scripts)] := AArgs[Index];
    end
    else if (Length(Arg) > 1) and (Arg[1] = '-') then
    begin
      for FlagIdx := 2 to Length(Arg) do
        case Arg[FlagIdx] of
          'n': SuppressPrint := True;
          'E', 'r':;
          'i': InPlace := True;
        else
          AShell.WriteUsageError(AError, AExitCode, 'sed',
            'unknown option -' + DescribeCharacterAt(Arg, FlagIdx));
          Exit;
        end;
    end
    else if Length(Scripts) = 0 then
    begin
      SetLength(Scripts, 1);
      Scripts[0] := Arg;
    end
    else
    begin
      SetLength(Files, Length(Files) + 1);
      Files[High(Files)] := Arg;
    end;
    Inc(Index);
  end;

  if Length(Scripts) = 0 then
  begin
    AShell.WriteUsageError(AError, AExitCode, 'sed', 'missing script');
    Exit;
  end;

  try
    ExtraErr := '';
    QuitErr := '';
    for Index := 0 to High(Scripts) do
      if not ParseScript(Scripts[Index], ExtraErr, QuitErr, ParseErr) then
      begin
        AShell.WriteUsageError(AError, AExitCode, 'sed', ParseErr);
        Exit;
      end;
    if ExtraErr <> '' then
    begin
      AShell.WriteUsageError(AError, AExitCode, 'sed', ExtraErr);
      Exit;
    end;
    if QuitErr <> '' then
    begin
      AShell.WriteUsageError(AError, AExitCode, 'sed', QuitErr);
      Exit;
    end;

    if Length(Files) = 0 then
    begin
      if InPlace then
      begin
        AShell.WriteUsageError(AError, AExitCode, 'sed',
          '-i requires at least one file');
        Exit;
      end;
      if AHasStdin then
        RunSedOnText(AStdin, AOutput)
      else
        AShell.WriteUsageError(AError, AExitCode, 'sed', 'missing input');
      Exit;
    end;

    for Index := 0 to High(Files) do
    begin
      AShell.PollWork;
      if not ReadSourceText(AShell, 'sed', Files[Index], AStdin, AHasStdin,
        Content, IsBinary, ContentBytes, AError, AExitCode) then
        Continue;
      try
        if InPlace then
        begin
          AShell.InitBuffer(InPlaceBuf);
          try
            RunSedOnText(Content, InPlaceBuf);
            AShell.Fs.WriteAllText(
              AShell.Fs.Normalize(Files[Index], AShell.WorkingDirectory),
              InPlaceBuf.ToString);
          finally
            InPlaceBuf.Release;
          end;
        end
        else
          RunSedOnText(Content, AOutput);
      finally
        Content := '';
        AShell.ChargeMemory(ContentBytes, False);
      end;
    end;
  finally
    FreeCommands;
  end;
end;

{ grep }

type
  TGrepCompiledPattern = record
    Handle: Pointer;
    IsHostHandle: Boolean;
  end;

procedure ExecGrepCommand(const AShell: TSandboxShell;
  const AArgs: TStringArray; const AStdin: string; const AHasStdin: Boolean;
  var AOutput, AError: TSandboxShellBuffer; var AExitCode: Integer);
var
  FixedStrings, IgnoreCase, InvertMatch, LineNumbers, CountOnly: Boolean;
  FilesWithMatches, FilesWithoutMatches, NoFilename, ForceFilename: Boolean;
  QuietMode, OnlyMatching, RecursiveMode, HasMaxCount: Boolean;
  MaxCount, AfterCtx, BeforeCtx: Integer;
  Patterns, Files, IncludeGlobs, ExcludeDirs: TStringArray;
  CompiledPatterns: array of TGrepCompiledPattern;
  Index, FlagIdx: Integer;
  Arg, RegErr, TargetPath: string;
  AnyMatched, HadError, ShowPrefix: Boolean;
  ExpandedFiles: TStringArray;

  procedure FreePatterns;
  var
    PatIdx: Integer;
  begin
    for PatIdx := 0 to High(CompiledPatterns) do
      if CompiledPatterns[PatIdx].Handle <> nil then
        AShell.FreeRegex(CompiledPatterns[PatIdx].Handle,
          CompiledPatterns[PatIdx].IsHostHandle);
    CompiledPatterns := nil;
  end;

  function MatchesInclude(const AFileName: string): Boolean;
  var
    IncIdx: Integer;
  begin
    if Length(IncludeGlobs) = 0 then
      Exit(True);
    for IncIdx := 0 to High(IncludeGlobs) do
      if MatchSimpleGlobSegment(IncludeGlobs[IncIdx], AFileName, False, AShell) then
        Exit(True);
    Result := False;
  end;

  function IsExcludedDir(const ADirName: string): Boolean;
  var
    ExcIdx: Integer;
  begin
    for ExcIdx := 0 to High(ExcludeDirs) do
      if MatchSimpleGlobSegment(ExcludeDirs[ExcIdx], ADirName, False, AShell) then
        Exit(True);
    Result := False;
  end;

  procedure CollectRecursiveFiles(const ACanonicalDir, ADisplayDir: string;
    const ADepth: Integer);
  var
    Entries: TSandboxFsStatArray;
    Idx, Inner: Integer;
    SwapStat: TSandboxFsStat;
    ChildDisplay: string;
  begin
    AShell.PollWork;
    if ADepth > DEFAULT_SANDBOX_SHELL_MAX_TREE_DEPTH then
      raise ESandboxShellLimitError.Create('grep recursion limit exceeded');
    Entries := AShell.Fs.List(ACanonicalDir);
    for Idx := 1 to High(Entries) do
    begin
      AShell.PollWork;
      SwapStat := Entries[Idx];
      Inner := Idx - 1;
      while (Inner >= 0) and
        (CompareSandboxPaths(Entries[Inner].Name, SwapStat.Name) > 0) do
      begin
        Entries[Inner + 1] := Entries[Inner];
        Dec(Inner);
      end;
      Entries[Inner + 1] := SwapStat;
    end;
    for Idx := 0 to High(Entries) do
    begin
      if (ADisplayDir = '/') or
         ((Length(ADisplayDir) > 0) and
          (ADisplayDir[Length(ADisplayDir)] = '/')) then
        ChildDisplay := ADisplayDir + Entries[Idx].Name
      else
        ChildDisplay := ADisplayDir + '/' + Entries[Idx].Name;
      if Entries[Idx].Kind = nkDirectory then
      begin
        if not IsExcludedDir(Entries[Idx].Name) then
          CollectRecursiveFiles(Entries[Idx].Path, ChildDisplay, ADepth + 1);
      end
      else if MatchesInclude(Entries[Idx].Name) then
      begin
        SetLength(ExpandedFiles, Length(ExpandedFiles) + 1);
        ExpandedFiles[High(ExpandedFiles)] := ChildDisplay;
      end;
    end;
  end;

  function LineMatchesAny(const ALine: string;
    out AFirstMatch: TSandboxShellRegexMatchResult): Boolean;
  var
    PatIdx: Integer;
  begin
    AFirstMatch := Default(TSandboxShellRegexMatchResult);
    for PatIdx := 0 to High(CompiledPatterns) do
      if AShell.MatchRegex(CompiledPatterns[PatIdx].Handle,
        CompiledPatterns[PatIdx].IsHostHandle, ALine, 1, AFirstMatch) then
        Exit(True);
    Result := False;
  end;

  procedure EmitLineWithPrefix(const ALabel: string; const ALineNum: Integer;
    const ASep: Char; const AText: string);
  begin
    if ShowPrefix and (ALabel <> '') then
    begin
      AOutput.Append(ALabel);
      AOutput.AppendChar(ASep);
    end;
    if LineNumbers then
    begin
      AOutput.Append(IntegerToString(ALineNum));
      AOutput.AppendChar(ASep);
    end;
    AOutput.AppendLine(AText);
  end;

  procedure SearchText(const ALabel, AText: string);
  var
    Slices: TLineSliceArray;
    SliceBytes: Int64;
    LineIdx, MatchCount, LastPrinted, CtxStart, CtxIdx, PendingAfter: Integer;
    SearchPos, PatIdx: Integer;
    Line: string;
    Matched, EffectiveMatch, BestFound: Boolean;
    MatchRes, CandidateMatch, BestMatch: TSandboxShellRegexMatchResult;
  begin
    if HasMaxCount and (MaxCount = 0) then
    begin
      if FilesWithoutMatches and (not QuietMode) then
        AOutput.AppendLine(ALabel)
      else if CountOnly and (not QuietMode) then
      begin
        if ShowPrefix and (ALabel <> '') then
        begin
          AOutput.Append(ALabel);
          AOutput.AppendChar(':');
        end;
        AOutput.AppendLine('0');
      end;
      Exit;
    end;
    Slices := SplitLinesToSlices(AShell, AText, SliceBytes);
    try
      MatchCount := 0;
      LastPrinted := -1;
      PendingAfter := 0;
      for LineIdx := 0 to High(Slices) do
      begin
        AShell.PollWork;
        Line := StripTrailingCR(SliceText(AText, Slices[LineIdx]));
        Matched := LineMatchesAny(Line, MatchRes);
        if InvertMatch then
          EffectiveMatch := not Matched
        else
          EffectiveMatch := Matched;

        if EffectiveMatch then
        begin
          Inc(MatchCount);
          AnyMatched := True;
          if QuietMode then
            Exit;
          if FilesWithMatches then
          begin
            AOutput.AppendLine(ALabel);
            Exit;
          end;
          if FilesWithoutMatches or CountOnly then
          begin
            if HasMaxCount and (MatchCount >= MaxCount) then
              Break;
            Continue;
          end;

          if OnlyMatching and (not InvertMatch) then
          begin
            SearchPos := 1;
            while SearchPos <= Length(Line) + 1 do
            begin
              AShell.PollWork;
              BestFound := False;
              BestMatch := Default(TSandboxShellRegexMatchResult);
              for PatIdx := 0 to High(CompiledPatterns) do
              begin
                if AShell.MatchRegex(CompiledPatterns[PatIdx].Handle,
                  CompiledPatterns[PatIdx].IsHostHandle, Line, SearchPos,
                  CandidateMatch) then
                begin
                  if (not BestFound) or
                     (CandidateMatch.StartIndex < BestMatch.StartIndex) or
                     ((CandidateMatch.StartIndex = BestMatch.StartIndex) and
                      (CandidateMatch.MatchLength > BestMatch.MatchLength)) then
                  begin
                    BestFound := True;
                    BestMatch := CandidateMatch;
                  end;
                end;
              end;
              if not BestFound then
                Break;
              if BestMatch.MatchLength > 0 then
              begin
                EmitLineWithPrefix(ALabel, LineIdx + 1, ':',
                  Copy(Line, BestMatch.StartIndex, BestMatch.MatchLength));
                SearchPos := BestMatch.StartIndex + BestMatch.MatchLength;
              end
              else if BestMatch.StartIndex <= Length(Line) then
                SearchPos := BestMatch.StartIndex +
                  CodePointSequenceLengthAt(Line, BestMatch.StartIndex)
              else
                Break;
            end;
          end
          else
          begin
            if BeforeCtx > 0 then
            begin
              CtxStart := LineIdx - BeforeCtx;
              if CtxStart < 0 then
                CtxStart := 0;
              if (LastPrinted >= 0) and (CtxStart > LastPrinted + 1) then
                AOutput.AppendLine('--');
              for CtxIdx := CtxStart to LineIdx - 1 do
                if CtxIdx > LastPrinted then
                begin
                  EmitLineWithPrefix(ALabel, CtxIdx + 1, '-',
                    StripTrailingCR(SliceText(AText, Slices[CtxIdx])));
                  LastPrinted := CtxIdx;
                end;
            end
            else if (AfterCtx > 0) and (LastPrinted >= 0) and
                    (LineIdx > LastPrinted + 1) then
              AOutput.AppendLine('--');

            EmitLineWithPrefix(ALabel, LineIdx + 1, ':', Line);
            LastPrinted := LineIdx;
            PendingAfter := AfterCtx;
          end;

          if HasMaxCount and (MatchCount >= MaxCount) then
            Break;
        end
        else if (PendingAfter > 0) and (not CountOnly) and
                (not FilesWithMatches) and (not FilesWithoutMatches) and
                (not QuietMode) then
        begin
          EmitLineWithPrefix(ALabel, LineIdx + 1, '-', Line);
          LastPrinted := LineIdx;
          Dec(PendingAfter);
        end;
      end;

      if FilesWithoutMatches and (MatchCount = 0) and (not QuietMode) then
        AOutput.AppendLine(ALabel)
      else if CountOnly and (not QuietMode) then
      begin
        if ShowPrefix and (ALabel <> '') then
        begin
          AOutput.Append(ALabel);
          AOutput.AppendChar(':');
        end;
        AOutput.AppendLine(IntegerToString(MatchCount));
      end;
    finally
      Slices := nil;
      AShell.ChargeMemory(SliceBytes, False);
    end;
  end;

var
  Content, NormPath: string;
  IsBinary: Boolean;
  ContentBytes: Int64;
  CtxVal: Integer;
begin
  FixedStrings := False;
  IgnoreCase := False;
  InvertMatch := False;
  LineNumbers := False;
  CountOnly := False;
  FilesWithMatches := False;
  FilesWithoutMatches := False;
  NoFilename := False;
  ForceFilename := False;
  QuietMode := False;
  OnlyMatching := False;
  RecursiveMode := False;
  HasMaxCount := False;
  MaxCount := 0;
  AfterCtx := 0;
  BeforeCtx := 0;
  Patterns := nil;
  Files := nil;
  IncludeGlobs := nil;
  ExcludeDirs := nil;
  CompiledPatterns := nil;

  Index := 0;
  while Index <= High(AArgs) do
  begin
    Arg := AArgs[Index];
    if Arg = '--' then
    begin
      Inc(Index);
      while Index <= High(AArgs) do
      begin
        if Length(Patterns) = 0 then
        begin
          SetLength(Patterns, 1);
          Patterns[0] := AArgs[Index];
        end
        else
        begin
          SetLength(Files, Length(Files) + 1);
          Files[High(Files)] := AArgs[Index];
        end;
        Inc(Index);
      end;
      Break;
    end;
    if Copy(Arg, 1, 10) = '--include=' then
    begin
      SetLength(IncludeGlobs, Length(IncludeGlobs) + 1);
      IncludeGlobs[High(IncludeGlobs)] := Copy(Arg, 11, MaxInt);
    end
    else if Copy(Arg, 1, 14) = '--exclude-dir=' then
    begin
      SetLength(ExcludeDirs, Length(ExcludeDirs) + 1);
      ExcludeDirs[High(ExcludeDirs)] := Copy(Arg, 15, MaxInt);
    end
    else if (Arg = '-e') or ((Length(Arg) > 2) and (Copy(Arg, 1, 2) = '-e')) then
    begin
      if Arg = '-e' then
      begin
        Inc(Index);
        if Index > High(AArgs) then
        begin
          AShell.WriteUsageError(AError, AExitCode, 'grep',
            '-e requires a pattern');
          Exit;
        end;
        SetLength(Patterns, Length(Patterns) + 1);
        Patterns[High(Patterns)] := AArgs[Index];
      end
      else
      begin
        SetLength(Patterns, Length(Patterns) + 1);
        Patterns[High(Patterns)] := Copy(Arg, 3, MaxInt);
      end;
    end
    else if (Arg = '-m') or (Arg = '-A') or (Arg = '-B') or (Arg = '-C') then
    begin
      Inc(Index);
      if (Index > High(AArgs)) or (not TryParseNonNegInt(AArgs[Index], CtxVal)) then
      begin
        AShell.WriteUsageError(AError, AExitCode, 'grep',
          Arg + ' requires a non-negative integer');
        Exit;
      end;
      if Arg = '-m' then
      begin
        HasMaxCount := True;
        MaxCount := CtxVal;
      end
      else if Arg = '-A' then AfterCtx := CtxVal
      else if Arg = '-B' then BeforeCtx := CtxVal
      else
      begin
        AfterCtx := CtxVal;
        BeforeCtx := CtxVal;
      end;
    end
    else if (Length(Arg) > 2) and ((Copy(Arg, 1, 2) = '-m') or
      (Copy(Arg, 1, 2) = '-A') or (Copy(Arg, 1, 2) = '-B') or
      (Copy(Arg, 1, 2) = '-C')) then
    begin
      if not TryParseNonNegInt(Copy(Arg, 3, MaxInt), CtxVal) then
      begin
        AShell.WriteUsageError(AError, AExitCode, 'grep',
          'invalid count: ' + Arg);
        Exit;
      end;
      case Arg[2] of
        'm':
          begin
            HasMaxCount := True;
            MaxCount := CtxVal;
          end;
        'A': AfterCtx := CtxVal;
        'B': BeforeCtx := CtxVal;
        'C':
          begin
            AfterCtx := CtxVal;
            BeforeCtx := CtxVal;
          end;
      end;
    end
    else if (Length(Arg) > 1) and (Arg[1] = '-') then
    begin
      for FlagIdx := 2 to Length(Arg) do
        case Arg[FlagIdx] of
          'E': FixedStrings := False;
          'F': FixedStrings := True;
          'i': IgnoreCase := True;
          'v': InvertMatch := True;
          'n': LineNumbers := True;
          'c': CountOnly := True;
          'l': FilesWithMatches := True;
          'L': FilesWithoutMatches := True;
          'h':
            begin
              NoFilename := True;
              ForceFilename := False;
            end;
          'H':
            begin
              ForceFilename := True;
              NoFilename := False;
            end;
          'q': QuietMode := True;
          'o': OnlyMatching := True;
          'r', 'R': RecursiveMode := True;
        else
          AShell.WriteUsageError(AError, AExitCode, 'grep',
            'unknown option -' + DescribeCharacterAt(Arg, FlagIdx));
          Exit;
        end;
    end
    else if Length(Patterns) = 0 then
    begin
      SetLength(Patterns, 1);
      Patterns[0] := Arg;
    end
    else
    begin
      SetLength(Files, Length(Files) + 1);
      Files[High(Files)] := Arg;
    end;
    Inc(Index);
  end;

  if Length(Patterns) = 0 then
  begin
    AShell.WriteUsageError(AError, AExitCode, 'grep', 'missing pattern');
    Exit;
  end;

  try
    SetLength(CompiledPatterns, Length(Patterns));
    for Index := 0 to High(Patterns) do
    begin
      if not AShell.CompileRegex(Patterns[Index], FixedStrings, IgnoreCase,
        CompiledPatterns[Index].Handle, CompiledPatterns[Index].IsHostHandle,
        RegErr) then
      begin
        AShell.WriteUsageError(AError, AExitCode, 'grep',
          'invalid pattern: ' + RegErr);
        Exit;
      end;
    end;

    AnyMatched := False;
    HadError := False;

    if (Length(Files) = 0) and RecursiveMode then
    begin
      SetLength(Files, 1);
      Files[0] := '.';
    end;

    if Length(Files) = 0 then
    begin
      if not AHasStdin then
      begin
        AShell.WriteUsageError(AError, AExitCode, 'grep', 'missing input');
        Exit;
      end;
      ShowPrefix := ForceFilename;
      SearchText('(standard input)', AStdin);
    end
    else
    begin
      ExpandedFiles := nil;
      for Index := 0 to High(Files) do
      begin
        AShell.PollWork;
        TargetPath := Files[Index];
        if (TargetPath = '-') or (TargetPath = DEV_NULL_PATH) then
        begin
          SetLength(ExpandedFiles, Length(ExpandedFiles) + 1);
          ExpandedFiles[High(ExpandedFiles)] := TargetPath;
          Continue;
        end;
        NormPath := AShell.Fs.Normalize(TargetPath, AShell.WorkingDirectory);
        if AShell.Fs.IsDirectory(NormPath) then
        begin
          if RecursiveMode then
            CollectRecursiveFiles(NormPath, TargetPath, 0)
          else
          begin
            AShell.WriteErrLine(AError, 'grep', TargetPath + ': is a directory');
            HadError := True;
          end;
        end
        else
        begin
          SetLength(ExpandedFiles, Length(ExpandedFiles) + 1);
          ExpandedFiles[High(ExpandedFiles)] := TargetPath;
        end;
      end;

      ShowPrefix := ForceFilename or
        ((not NoFilename) and ((Length(ExpandedFiles) > 1) or RecursiveMode));
      for Index := 0 to High(ExpandedFiles) do
      begin
        AShell.PollWork;
        if not ReadSourceText(AShell, 'grep', ExpandedFiles[Index], AStdin,
          AHasStdin, Content, IsBinary, ContentBytes, AError, AExitCode) then
        begin
          HadError := True;
          Continue;
        end;
        try
          if IsBinary then
            Continue;
          SearchText(ExpandedFiles[Index], Content);
        finally
          Content := '';
          AShell.ChargeMemory(ContentBytes, False);
        end;
        if QuietMode and AnyMatched then
          Break;
      end;
    end;

    if QuietMode and AnyMatched then
      AExitCode := SANDBOX_SHELL_EXIT_OK
    else if HadError then
      AExitCode := SANDBOX_SHELL_EXIT_USAGE
    else if AnyMatched then
      AExitCode := SANDBOX_SHELL_EXIT_OK
    else
      AExitCode := SANDBOX_SHELL_EXIT_FAILURE;
  finally
    FreePatterns;
  end;
end;

end.
