unit PreludeConstant;

{ A JS prelude's text as the body of a Pascal string constant, which build.pas
  writes into each prelude's include (source/engine/prelude). The text is
  UTF-8. Its ASCII stays as quoted literals, so an ASCII prelude makes the same
  include as before; every other character becomes the UTF-16 code units it
  stands for, as #$XXXX (a surrogate pair above U+FFFF). Always four hex
  digits: FPC takes a character constant of more than two digits as a wide
  character, which makes the whole constant UTF-16, while #$A7 or #167 is an
  ANSI character that the conversion to UnicodeString turns into '?'
  (checked with 3.2.4 and 3.3.1). Text that is not UTF-8 is refused with the
  line and column where it stops being so. }

{$I Shared.inc}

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
  each line followed by #10 and joined to the next by " +" and a line break,
  with the empty lines at its end left out. A line break is LF, CR LF or CR.
  False, with AProblem set, when AText is not UTF-8. }
function PreludeConstantBody(const AText: TBytes; out ABody: string;
  out AProblem: TPreludeTextProblem): Boolean;

implementation

const
  LINE_INDENT = '    ';

{ The code point of the UTF-8 sequence at AText[AIndex], and the number of
  bytes it takes in ALength; False for a byte that does not start a
  well-formed sequence (RFC 3629, section 4), an overlong form or a
  surrogate included }
function DecodeUTF8(const AText: TBytes; const AIndex, AEnd: Integer;
  out ACodePoint: Cardinal; out ALength: Integer): Boolean;
var
  Lead: Byte;
  Low, High: Byte;
  I: Integer;
begin
  Result := False;
  Lead := AText[AIndex];
  Low := $80;
  High := $BF;
  case Lead of
    $C2..$DF:
      begin
        ALength := 2;
        ACodePoint := Lead and $1F;
      end;
    $E0..$EF:
      begin
        ALength := 3;
        ACodePoint := Lead and $0F;
        if Lead = $E0 then
          Low := $A0
        else if Lead = $ED then
          High := $9F;
      end;
    $F0..$F4:
      begin
        ALength := 4;
        ACodePoint := Lead and $07;
        if Lead = $F0 then
          Low := $90
        else if Lead = $F4 then
          High := $8F;
      end;
  else
    Exit;
  end;
  if AIndex + ALength > AEnd then
    Exit;
  for I := 1 to ALength - 1 do
  begin
    if (I = 1) and ((AText[AIndex + 1] < Low) or (AText[AIndex + 1] > High)) then
      Exit;
    if (AText[AIndex + I] and $C0) <> $80 then
      Exit;
    ACodePoint := (ACodePoint shl 6) or (AText[AIndex + I] and $3F);
  end;
  Result := True;
end;

function CodeUnitLiteral(const AUnit: Cardinal): string;
begin
  Result := '#$' + IntToHex(AUnit, 4);
end;

{ The line AText[AStart..AEnd - 1] as quoted literals and code units; False
  when it is not UTF-8, with AColumn the character where it stops being so }
function LineLiteral(const AText: TBytes; const AStart, AEnd: Integer;
  out ALiteral: string; out AColumn: Integer): Boolean;
var
  Index, SequenceLength: Integer;
  CodePoint: Cardinal;
  Quoted: Boolean;
begin
  Result := False;
  ALiteral := '';
  Quoted := False;
  AColumn := 1;
  Index := AStart;
  while Index < AEnd do
  begin
    if AText[Index] < $80 then
    begin
      if not Quoted then
      begin
        ALiteral := ALiteral + '''';
        Quoted := True;
      end;
      if AText[Index] = Ord('''') then
        ALiteral := ALiteral + ''''''
      else
        ALiteral := ALiteral + Char(AText[Index]);
      Inc(Index);
    end
    else
    begin
      if not DecodeUTF8(AText, Index, AEnd, CodePoint, SequenceLength) then
        Exit;
      if Quoted then
      begin
        ALiteral := ALiteral + '''';
        Quoted := False;
      end;
      if CodePoint > $FFFF then
        ALiteral := ALiteral +
          CodeUnitLiteral($D800 + ((CodePoint - $10000) shr 10)) +
          CodeUnitLiteral($DC00 + ((CodePoint - $10000) and $3FF))
      else
        ALiteral := ALiteral + CodeUnitLiteral(CodePoint);
      Inc(Index, SequenceLength);
    end;
    Inc(AColumn);
  end;
  if Quoted then
    ALiteral := ALiteral + ''''
  else if ALiteral = '' then
    ALiteral := '''''';
  Result := True;
end;

function PreludeConstantBody(const AText: TBytes; out ABody: string;
  out AProblem: TPreludeTextProblem): Boolean;
var
  Starts, Ends: array of Integer;
  Count, Index, LineStart, Last, L, Column: Integer;
  Literal: string;
begin
  Result := False;
  ABody := '';
  AProblem := Default(TPreludeTextProblem);
  Starts := nil;
  Ends := nil;
  { Split at LF, CR LF and CR; text after the last break is a line too }
  Count := 0;
  LineStart := 0;
  Index := 0;
  while Index <= Length(AText) do
  begin
    if (Index = Length(AText)) or (AText[Index] = 10) or (AText[Index] = 13) then
    begin
      if (Index < Length(AText)) or (LineStart < Index) then
      begin
        if Count = Length(Starts) then
        begin
          SetLength(Starts, Count * 2 + 16);
          SetLength(Ends, Count * 2 + 16);
        end;
        Starts[Count] := LineStart;
        Ends[Count] := Index;
        Inc(Count);
      end;
      if (Index < Length(AText) - 1) and (AText[Index] = 13) and
         (AText[Index + 1] = 10) then
        Inc(Index);
      LineStart := Index + 1;
    end;
    Inc(Index);
  end;
  Last := Count - 1;
  while (Last >= 0) and (Starts[Last] = Ends[Last]) do
    Dec(Last);
  for L := 0 to Last do
  begin
    if not LineLiteral(AText, Starts[L], Ends[L], Literal, Column) then
    begin
      AProblem.Line := L + 1;
      AProblem.Column := Column;
      AProblem.Message := 'not valid UTF-8';
      Exit;
    end;
    if L > 0 then
      ABody := ABody + ' +' + LineEnding;
    ABody := ABody + LINE_INDENT + Literal + '#10';
  end;
  Result := True;
end;

end.
