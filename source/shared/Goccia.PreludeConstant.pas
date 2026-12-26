unit Goccia.PreludeConstant;

{ A JS prelude's text as the body of a Pascal string constant, which
  Goccia.PreludeIncludes writes into each prelude's include in source/generated. The
  text is UTF-8, decoded by Goccia.TextEncoding's strict decoder. Its ASCII stays as quoted
  literals, so an ASCII prelude makes the same include as before; every other
  UTF-16 code unit it decodes to becomes #$XXXX (a surrogate pair above
  U+FFFF). Always four hex digits: FPC takes a character constant of more than
  two digits as a wide character, which makes the whole constant UTF-16, while
  #$A7 or #167 is an ANSI character that the conversion to UnicodeString
  turns into '?' (checked with 3.2.4 and 3.3.1). Text that is not UTF-8 is
  refused with the line and column where it stops being so. }

{$I Goccia.inc}

interface

uses
  SysUtils;

type
  { Where a prelude's text stops being UTF-8: Line and Column count from 1,
    Column in characters, and Message says what is wrong there. }
  TPreludeTextProblem = record
    Line: Integer;
    Column: Integer;
    Message: string;
  end;

{ AText's lines as an expression of quoted literals and #$XXXX code units,
  each line followed by #10 and joined to the next by " +" and a line feed,
  with the empty lines at its end left out. A line break is LF, CR LF or CR.
  False, with AProblem set, when AText is not UTF-8. }
function PreludeConstantBody(const AText: TBytes; out ABody: string;
  out AProblem: TPreludeTextProblem): Boolean;

implementation

uses
  Goccia.TextEncoding;

const
  LINE_INDENT = '    ';
  QUOTE = '''';
  INITIAL_LINE_CAPACITY = 16;

{ The line and column of the byte at AOffset, the first one TryDecodeUTF8
  could not decode. Line breaks before it count as PreludeConstantBody counts
  them. The bytes before it decoded, so each character before it on its line
  starts with a byte that is not a continuation byte. }
procedure LocateProblem(const AText: TBytes; const AOffset: Integer;
  out AProblem: TPreludeTextProblem);
var
  Index, LineStart: Integer;
begin
  AProblem.Line := 1;
  LineStart := 0;
  Index := 0;
  while Index < AOffset do
  begin
    if (AText[Index] = 10) or (AText[Index] = 13) then
    begin
      if (AText[Index] = 13) and (Index + 1 < AOffset) and
         (AText[Index + 1] = 10) then
        Inc(Index);
      Inc(AProblem.Line);
      LineStart := Index + 1;
    end;
    Inc(Index);
  end;
  AProblem.Column := 1;
  for Index := LineStart to AOffset - 1 do
    if (AText[Index] and $C0) <> $80 then
      Inc(AProblem.Column);
  AProblem.Message := 'not valid UTF-8';
end;

{ AText[AStart..AStop - 1] as quoted literals for its ASCII and four-digit
  code units for every other code unit }
function LineLiteral(const AText: string; const AStart, AStop: Integer): string;
var
  Index: Integer;
  Quoted: Boolean;
begin
  Result := '';
  Quoted := False;
  for Index := AStart to AStop - 1 do
    if Ord(AText[Index]) < $80 then
    begin
      if not Quoted then
      begin
        Result := Result + QUOTE;
        Quoted := True;
      end;
      if AText[Index] = QUOTE then
        Result := Result + QUOTE + QUOTE
      else
        Result := Result + AText[Index];
    end
    else
    begin
      if Quoted then
      begin
        Result := Result + QUOTE;
        Quoted := False;
      end;
      Result := Result + '#$' + IntToHex(Ord(AText[Index]), 4);
    end;
  if Quoted then
    Result := Result + QUOTE
  else if Result = '' then
    Result := QUOTE + QUOTE;
end;

function PreludeConstantBody(const AText: TBytes; out ABody: string;
  out AProblem: TPreludeTextProblem): Boolean;
var
  Text: string;
  Starts, Stops: array of Integer;
  Count, Capacity, Index, LineStart, ErrorOffset, Last, L: Integer;
begin
  Result := False;
  ABody := '';
  AProblem := Default(TPreludeTextProblem);
  if not TryDecodeUTF8(AText, Text, ErrorOffset) then
  begin
    LocateProblem(AText, ErrorOffset, AProblem);
    Exit;
  end;
  { Split at LF, CR LF and CR; text after the last break is a line too }
  Starts := nil;
  Stops := nil;
  Count := 0;
  LineStart := 1;
  Index := 1;
  while Index <= Length(Text) + 1 do
  begin
    if (Index > Length(Text)) or (Text[Index] = #10) or (Text[Index] = #13) then
    begin
      if (Index <= Length(Text)) or (LineStart < Index) then
      begin
        if Count = Length(Starts) then
        begin
          Capacity := Count * 2 + INITIAL_LINE_CAPACITY;
          SetLength(Starts, Capacity);
          SetLength(Stops, Capacity);
        end;
        Starts[Count] := LineStart;
        Stops[Count] := Index;
        Inc(Count);
      end;
      if (Index < Length(Text)) and (Text[Index] = #13) and
         (Text[Index + 1] = #10) then
        Inc(Index);
      LineStart := Index + 1;
    end;
    Inc(Index);
  end;
  Last := Count - 1;
  while (Last >= 0) and (Starts[Last] = Stops[Last]) do
    Dec(Last);
  for L := 0 to Last do
  begin
    if L > 0 then
      ABody := ABody + ' +'#10;
    ABody := ABody + LINE_INDENT + LineLiteral(Text, Starts[L], Stops[L]) +
      '#10';
  end;
  Result := True;
end;

end.
