unit Goccia.DiagnosticPaths;

{$I Goccia.inc}

{ The names diagnostics show for host files when paths are hidden
  (--hide-paths, ADR 0225): a file inside the root as its path relative to
  the root, with '/' separators, and any other file as <external>/<its name>.
  The names the engine and the host keep for themselves (a template's source
  name, a module's address, an error's provenance) are never changed: only
  what a diagnostic prints, and the stack a script reads, are. }

interface

const
  EXTERNAL_DIAGNOSTIC_PATH = '<external>/';

{ ADirectory as a diagnostic root: expanded against the working directory,
  without a trailing separator. '' stays '' (paths are shown as they are). }
function DiagnosticPathRootOf(const ADirectory: string): string;

{ AName as a diagnostic shows it under ARoot; under '' every name is shown as
  it is. A name is a host file's when it is an absolute path, or a relative
  one naming an existing file (an entry as it was typed); any other name
  (<stdin>, a prelude's, a virtual module's address, a URL) is shown as it is.
  A multifile section's [partN] suffix is kept. }
function HiddenDiagnosticPath(const AName, ARoot: string): string;
function HiddenDiagnosticPathW(const AName, ARoot: UnicodeString): UnicodeString;

{ the root this thread's stack traces show paths under, '' for none: the
  running engine's (TGocciaEngine.DiagnosticPathRoot), set when its host is
  installed }
procedure SetStackPathRoot(const ARoot: UnicodeString); noinline;
function StackPathRoot: UnicodeString; noinline;

{ AText with the source of each frame line from line AFirstFrameLine on
  (counting from 0; a line "    at <name> (<source>:<line>:<column>)") shown
  as HiddenDiagnosticPath shows it under this thread's stack root; AText as it
  is without one. }
function StackTextForDisplay(const AText: UnicodeString;
  const AFirstFrameLine: Integer): UnicodeString;

implementation

uses
  SysUtils,

  FileUtils,
  StringBuffer;

threadvar
  CurrentStackPathRoot: UnicodeString;

const
  PART_SUFFIX_OPEN = '[part';
  FRAME_PREFIX = '    at ';

function DiagnosticPathRootOf(const ADirectory: string): string;
begin
  if ADirectory = '' then
    Exit('');
  Result := ExcludeTrailingHostPathDelimiter(ExpandHostFileName(ADirectory));
end;

function SameHostPathText(const A, B: string): Boolean;
begin
  {$IFDEF MSWINDOWS}
  Result := SameText(A, B);
  {$ELSE}
  Result := A = B;
  {$ENDIF}
end;

{ the part of APath below ARoot with '/' separators, when APath is ARoot
  itself or inside it }
function TryRelativeTo(const APath, ARoot: string;
  out ARelative: string): Boolean;
var
  RootLength: Integer;
begin
  ARelative := '';
  Result := False;
  if ARoot = '' then
    Exit;
  RootLength := Length(ARoot);
  { a root that is a filesystem root ('/', 'C:\') ends in its separator }
  if CharInSet(ARoot[RootLength], AllowDirectorySeparators) then
    Dec(RootLength);
  if Length(APath) <= RootLength + 1 then
    Exit;
  if not CharInSet(APath[RootLength + 1], AllowDirectorySeparators) then
    Exit;
  if not SameHostPathText(Copy(APath, 1, RootLength),
     Copy(ARoot, 1, RootLength)) then
    Exit;
  ARelative := Copy(APath, RootLength + 2, MaxInt);
  {$IFDEF MSWINDOWS}
  ARelative := StringReplace(ARelative, '\', '/', [rfReplaceAll]);
  {$ENDIF}
  Result := ARelative <> '';
end;

{ the [partN] suffix GocciaRunner's --multifile gives a section's name }
function SplitPartSuffix(const AName: string; out APath,
  ASuffix: string): Boolean;
var
  Open, I: Integer;
begin
  APath := AName;
  ASuffix := '';
  Result := False;
  if (AName = '') or (AName[Length(AName)] <> ']') then
    Exit;
  Open := LastDelimiter('[', AName);
  if (Open <= 1) or (Copy(AName, Open, Length(PART_SUFFIX_OPEN)) <>
     PART_SUFFIX_OPEN) or (Open + Length(PART_SUFFIX_OPEN) >=
     Length(AName)) then
    Exit;
  for I := Open + Length(PART_SUFFIX_OPEN) to Length(AName) - 1 do
    if not CharInSet(AName[I], ['0'..'9']) then
      Exit;
  APath := Copy(AName, 1, Open - 1);
  ASuffix := Copy(AName, Open, MaxInt);
  Result := True;
end;

function HiddenDiagnosticPath(const AName, ARoot: string): string;
var
  Path, Suffix, Absolute, Relative, RealRoot, RealPath: string;
begin
  Result := AName;
  if (ARoot = '') or (AName = '') or (AName[1] = '<') then
    Exit;
  SplitPartSuffix(AName, Path, Suffix);
  if IsAbsoluteHostPath(Path) then
    Absolute := ExpandHostFileName(Path)
  else if (Pos(':', Path) = 0) and HostFileExists(Path) then
    Absolute := ExpandHostFileName(Path)
  else
    Exit;
  if TryRelativeTo(Absolute, ARoot, Relative) then
    Exit(Relative + Suffix);
  { a path spelled through a link (macOS's /var for /private/var, a Windows
    short name) is inside the root when its real path is inside the root's }
  RealRoot := CanonicalHostPath(ARoot);
  RealPath := CanonicalHostPath(Absolute);
  if (RealRoot <> '') and (TryRelativeTo(Absolute, RealRoot, Relative) or
     ((RealPath <> '') and TryRelativeTo(RealPath, RealRoot, Relative))) then
    Exit(Relative + Suffix);
  Result := EXTERNAL_DIAGNOSTIC_PATH + ExtractFileName(Absolute) + Suffix;
end;

function HiddenDiagnosticPathW(const AName, ARoot: UnicodeString):
  UnicodeString;
begin
  if (ARoot = '') or (AName = '') or (AName[1] = '<') then
    Exit(AName);
  Result := UTF8Decode(HiddenDiagnosticPath(UTF8Encode(AName),
    UTF8Encode(ARoot)));
end;

procedure SetStackPathRoot(const ARoot: UnicodeString);
begin
  CurrentStackPathRoot := ARoot;
end;

function StackPathRoot: UnicodeString;
begin
  Result := CurrentStackPathRoot;
end;

{ ALine's source shown as HiddenDiagnosticPathW shows it, when ALine is a
  frame "    at <name> (<source>:<line>:<column>)" }
function FrameLineForDisplay(const ALine, ARoot: UnicodeString):
  UnicodeString;
var
  Open, Colon, I, Count: Integer;
begin
  Result := ALine;
  if (Copy(ALine, 1, Length(FRAME_PREFIX)) <> FRAME_PREFIX) or
     (Length(ALine) < Length(FRAME_PREFIX) + 4) or
     (ALine[Length(ALine)] <> ')') then
    Exit;
  Open := 0;
  for I := Length(ALine) - 1 downto Length(FRAME_PREFIX) + 1 do
    if (ALine[I] = '(') and (ALine[I - 1] = ' ') then
    begin
      Open := I;
      Break;
    end;
  if Open = 0 then
    Exit;
  { the source ends at the second ':' from the end: a Windows path has a ':'
    of its own }
  Colon := 0;
  Count := 0;
  for I := Length(ALine) - 1 downto Open + 1 do
    if ALine[I] = ':' then
    begin
      Inc(Count);
      if Count = 2 then
      begin
        Colon := I;
        Break;
      end;
    end
    else if (Count < 2) and not CharInSet(ALine[I], ['0'..'9']) then
      Exit;
  if Colon <= Open + 1 then
    Exit;
  Result := Copy(ALine, 1, Open) +
    HiddenDiagnosticPathW(Copy(ALine, Open + 1, Colon - Open - 1), ARoot) +
    Copy(ALine, Colon, MaxInt);
end;

function StackTextForDisplay(const AText: UnicodeString;
  const AFirstFrameLine: Integer): UnicodeString;
var
  Root, Line: UnicodeString;
  Buffer: TStringBuffer;
  Start, I, LineIndex: Integer;
begin
  Root := StackPathRoot;
  if (Root = '') or (Pos(FRAME_PREFIX, AText) = 0) then
    Exit(AText);
  Buffer := TStringBuffer.Create(Length(AText));
  Start := 1;
  LineIndex := 0;
  for I := 1 to Length(AText) + 1 do
    if (I > Length(AText)) or (AText[I] = #10) then
    begin
      Line := Copy(AText, Start, I - Start);
      if LineIndex >= AFirstFrameLine then
        Line := FrameLineForDisplay(Line, Root);
      Buffer.Append(Line);
      if I <= Length(AText) then
        Buffer.AppendChar(#10);
      Start := I + 1;
      Inc(LineIndex);
    end;
  Result := Buffer.ToString;
end;

end.
