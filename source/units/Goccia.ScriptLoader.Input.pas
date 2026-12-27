unit Goccia.ScriptLoader.Input;

{$I Goccia.inc}

interface

uses
  Classes,
  Generics.Collections,

  Goccia.DiagnosticPaths;

const
  STDIN_FILE_NAME = STDIN_SOURCE_NAME;
  STDIN_PATH_MARKER = '-';

  { A multifile separator is a line whose trimmed content equals exactly
    "---" (three dashes, no more, no less, with optional surrounding
    whitespace). }
  MULTIFILE_SEPARATOR = '---';

function IsStdinPath(const APath: string): Boolean;
{ The program on standard input, decoded as UTF-8 and split into lines as a
  file named on the command line is (Goccia.StandardInput). Raises EConvertError at
  the first byte that is not UTF-8. }
function ReadSourceFromStdin: TStringList;

{ True iff ALine is a multifile separator (its trimmed content equals
  MULTIFILE_SEPARATOR exactly). }
function IsMultifileSeparator(const ALine: string): Boolean;

{ True iff ASource contains at least one separator line.  Used to
  distinguish "input had separators (treat as multifile)" from "input
  had no separators (pass through as a single file)" — relying on the
  number of surviving sections in SplitMultifileSource is wrong when
  separators are present but every produced section trims to empty
  except one. }
function ContainsMultifileSeparator(const ASource: TStringList): Boolean;

{ Splits ASource into independent sections at separator lines.
  Returns a TObjectList<TStringList> with one TStringList per section.
  Sections that are entirely empty (leading separator, trailing
  separator, consecutive separators) are dropped silently.  Caller
  owns the returned list and the TStringLists inside. }
function SplitMultifileSource(const ASource: TStringList): TObjectList<TStringList>;

{ Builds the canonical name for a multifile section.

    BuildMultifileSectionName('/abs/foo.jsx', 2) = '/abs/foo[part2].jsx'
    BuildMultifileSectionName('<stdin>',      1) = '<stdin>[part1]'

  For names with a file extension, "[partN]" is inserted before the
  extension so ExtractFileExt and ChangeFileExt continue to work.
  For names without an extension, "[partN]" is appended.
  APartIndex is 1-based. }
function BuildMultifileSectionName(const AOriginalPath: string;
  const APartIndex: Integer): string;

{ True iff AName has a "[part<digits>]" suffix in the multifile
  section convention.  Recognises both
  "/abs/foo[part2].jsx" and "<stdin>[part1]". }
function IsMultifileSectionName(const AName: string): Boolean;

{ Returns the original (pre-split) name for a multifile section.
  Idempotent on names that are not section names.

    MultifileOriginalPath('/abs/foo[part2].jsx') = '/abs/foo.jsx'
    MultifileOriginalPath('<stdin>[part1]')      = '<stdin>'
    MultifileOriginalPath('/abs/foo.jsx')        = '/abs/foo.jsx'
}
function MultifileOriginalPath(const AName: string): string;
function MultifilePartIndex(const AName: string): Integer;

implementation

uses
  StrUtils,
  SysUtils,

  Goccia.StandardInput,
  Goccia.TextEncoding,
  Goccia.TextSemantics;

const
  PART_INFIX_OPEN  = SECTION_PART_OPEN;
  PART_INFIX_CLOSE = SECTION_PART_CLOSE;

function IsStdinPath(const APath: string): Boolean;
begin
  Result := Trim(APath) = STDIN_PATH_MARKER;
end;

function ReadSourceFromStdin: TStringList;
begin
  Result := CreateFileTextLines(ReadStandardInputText(STDIN_FILE_NAME));
end;

function IsMultifileSeparator(const ALine: string): Boolean;
begin
  Result := Trim(ALine) = MULTIFILE_SEPARATOR;
end;

function ContainsMultifileSeparator(const ASource: TStringList): Boolean;
var
  I: Integer;
begin
  for I := 0 to ASource.Count - 1 do
    if IsMultifileSeparator(ASource[I]) then
      Exit(True);
  Result := False;
end;

function SplitMultifileSource(const ASource: TStringList): TObjectList<TStringList>;
var
  Text: string;
  SectionStart, LineStart, LineEnd, NextLineStart, PreviousLineEnd: Integer;

  { Each section keeps its exact text, so no line passes through the
    system code page (TStringList holds AnsiString). The line break before
    a separator ends the separator's line, not the section. }
  procedure AddSection(const AEnd: Integer);
  var
    SectionText: string;
    I: Integer;
  begin
    SectionText := Copy(Text, SectionStart, AEnd - SectionStart);
    { a section has content when one of its lines does, as
      MultifileSectionLineOffset (Goccia.TestRunner.SnapshotHost) counts
      sections: Trim leaves U+2028 and U+2029, which end lines here }
    for I := 1 to Length(SectionText) do
      if (SectionText[I] > ' ') and
         not IsSourceLineTerminator(SectionText[I]) then
      begin
        Result.Add(CreateFileTextLines(SectionText));
        Exit;
      end;
  end;

begin
  Result := TObjectList<TStringList>.Create(True);
  try
    Text := StringListToEngineSourceText(ASource);
    SectionStart := 1;
    LineStart := 1;
    PreviousLineEnd := 1;
    while LineStart <= Length(Text) do
    begin
      { a line ends where CreateFileTextLines ends it, so a separator is
        found here on the lines ContainsMultifileSeparator reads (#2949) }
      LineEnd := LineStart;
      while (LineEnd <= Length(Text)) and
        not IsSourceLineTerminator(Text[LineEnd]) do
        Inc(LineEnd);
      NextLineStart := LineEnd + 1;
      if (LineEnd < Length(Text)) and (Text[LineEnd] = #13) and
        (Text[LineEnd + 1] = #10) then
        Inc(NextLineStart);
      if IsMultifileSeparator(Copy(Text, LineStart, LineEnd - LineStart)) then
      begin
        if LineStart > SectionStart then
          AddSection(PreviousLineEnd);
        SectionStart := NextLineStart;
      end;
      PreviousLineEnd := LineEnd;
      LineStart := NextLineStart;
    end;
    AddSection(Length(Text) + 1);
  except
    Result.Free;
    raise;
  end;
end;

{ Inserts "[partN]" before the extension when one is present, otherwise
  appends "[partN]".  Uses ExtractFileExt to locate the extension so the
  insertion is exactly at the boundary used by ExtractFileExt /
  ChangeFileExt elsewhere in the codebase. }
function BuildMultifileSectionName(const AOriginalPath: string;
  const APartIndex: Integer): string;
var
  Extension, Stem, Suffix: string;
begin
  Extension := ExtractFileExt(AOriginalPath);
  Suffix := PART_INFIX_OPEN + IntToStr(APartIndex) + PART_INFIX_CLOSE;
  if Extension = '' then
    Result := AOriginalPath + Suffix
  else
  begin
    Stem := Copy(AOriginalPath, 1, Length(AOriginalPath) - Length(Extension));
    Result := Stem + Suffix + Extension;
  end;
end;

{ Locates a "[part<digits>]" group either at the end of AName (no
  extension) or immediately before the file extension.  Returns the
  position of the opening bracket, or 0 if no canonical section
  marker is present. }
function FindSectionMarker(const AName: string): Integer;
var
  Extension: string;
  TailStart, ScanEnd, OpenPos, ClosePos, Digit: Integer;
begin
  Result := 0;
  Extension := ExtractFileExt(AName);
  ScanEnd := Length(AName) - Length(Extension);
  if ScanEnd <= 0 then
    Exit;

  ClosePos := ScanEnd;
  if (ClosePos < 1) or (AName[ClosePos] <> PART_INFIX_CLOSE) then
    Exit;

  TailStart := ClosePos - Length(PART_INFIX_OPEN);
  if TailStart < 1 then
    Exit;

  OpenPos := -1;
  while TailStart >= 1 do
  begin
    if Copy(AName, TailStart, Length(PART_INFIX_OPEN)) = PART_INFIX_OPEN then
    begin
      OpenPos := TailStart;
      Break;
    end;
    Dec(TailStart);
  end;
  if OpenPos < 1 then
    Exit;

  if ClosePos - (OpenPos + Length(PART_INFIX_OPEN)) < 1 then
    Exit;

  for Digit := OpenPos + Length(PART_INFIX_OPEN) to ClosePos - 1 do
    if not (AName[Digit] in ['0'..'9']) then
      Exit;

  Result := OpenPos;
end;

function IsMultifileSectionName(const AName: string): Boolean;
begin
  Result := FindSectionMarker(AName) > 0;
end;

function MultifileOriginalPath(const AName: string): string;
var
  Extension: string;
  OpenPos: Integer;
begin
  OpenPos := FindSectionMarker(AName);
  if OpenPos = 0 then
    Exit(AName);
  Extension := ExtractFileExt(AName);
  Result := Copy(AName, 1, OpenPos - 1) + Extension;
end;

function MultifilePartIndex(const AName: string): Integer;
var
  ClosePos, OpenPos: Integer;
begin
  OpenPos := FindSectionMarker(AName);
  if OpenPos = 0 then
    Exit(0);
  ClosePos := PosEx(PART_INFIX_CLOSE, AName,
    OpenPos + Length(PART_INFIX_OPEN));
  if ClosePos = 0 then
    Exit(0);
  Result := StrToIntDef(Copy(AName, OpenPos + Length(PART_INFIX_OPEN),
    ClosePos - OpenPos - Length(PART_INFIX_OPEN)), 0);
end;

end.
