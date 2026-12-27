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
  { the name a host gives source it read from standard input, and the
    marks around a --multifile section's number (Goccia.ScriptLoader.Input
    names its sections with them: <stdin>[part2]) }
  STDIN_SOURCE_NAME = '<stdin>';
  SECTION_PART_OPEN = '[part';
  SECTION_PART_CLOSE = ']';

{ ADirectory as a diagnostic root: expanded against the working directory,
  without a trailing separator. '' stays '' (paths are shown as they are). }
function DiagnosticPathRootOf(const ADirectory: string): string;

{ AName as a diagnostic shows it under ARoot; under '' every name is shown as
  it is. A name is a host file's when it is an absolute path, or a relative
  one naming an existing file (an entry as it was typed); any other name
  (<stdin>, a prelude's, a virtual module's address, a URL) is shown as it is.
  A path spelled through a link (macOS's /var for /private/var, a Windows
  short name) is inside the root when its real path is inside the root's. }
function HiddenDiagnosticPath(const AName, ARoot: string): string;

{ the root this thread's stack traces show paths under, '' for none: the
  running engine's (TGocciaEngine.DiagnosticPathRoot), set when it runs }
procedure SetStackPathRoot(const ARoot: UnicodeString); noinline;
function StackPathRoot: UnicodeString; noinline;

{ ASource, a stack frame's file, as this thread's stack root shows it; ASource
  as it is without a root. The last names shown are kept for the thread, so a
  stack of many frames from a few files costs a few lookups. }
function StackSourceForDisplay(const ASource: UnicodeString): UnicodeString;
  noinline;

{ APath, a host file or directory that an error's message or suggestion or a
  warning names, as this thread's stack root shows it (StackSourceForDisplay);
  APath as it is without a root }
function ShownHostPath(const APath: string): string;

{ AText, an error's message that names APath in double quotes (Goccia.FileUtils'
  and the RTL's file errors), naming it "AShown" instead }
function MessageNamingFileAs(const AText, APath, AShown: string): string;

{ AText with the file of each frame line from line AFirstFrameLine on
  (counting from 0; a line "    at <name> (<file>:<line>:<column>)") shown as
  StackSourceForDisplay shows it; AText as it is without a root. For a stack
  made as text (a link error's, an import()'s frames appended to an error's);
  a stack made from its frames maps each file as it writes it. }
function StackTextForDisplay(const AText: UnicodeString;
  const AFirstFrameLine: Integer): UnicodeString;

{ whether AName is the name a host gives source it read from standard input:
  <stdin>, or <stdin>[partN] for a --multifile section. Such source is the
  user's code, though its name is in angle brackets as a prelude's is, so it
  keeps its frames, call sites, coverage and relative imports }
function IsStdinSourceName(const AName: UnicodeString): Boolean;

implementation

uses
  SysUtils,

  Goccia.FileUtils,
  Goccia.StringBuffer,
  Goccia.ThreadCleanupRegistry,
  Goccia.ThreadState;

const
  EXTERNAL_DIAGNOSTIC_PATH = '<external>/';
  FRAME_PREFIX = '    at ';
  { how many shown names a thread keeps (StackSourceForDisplay) }
  SHOWN_NAME_CACHE_SIZE = 16;

type
  TShownName = record
    Source, Shown: UnicodeString;
  end;

threadvar
  CurrentStackPathRoot: UnicodeString;
  { the root's real path, '' when the host cannot say, resolved once per
    root }
  CurrentStackRealRoot: string;
  ShownNames: array[0..SHOWN_NAME_CACHE_SIZE - 1] of TShownName;
  NextShownName: Integer;

function DiagnosticPathRootOf(const ADirectory: string): string;
begin
  if ADirectory = '' then
    Exit('');
  Result := ExcludeTrailingHostPathDelimiter(ExpandHostFileName(ADirectory));
end;

{ as the host compares a path's spelling: without case on Windows and macOS,
  whose file systems ignore it by default (Goccia.SandboxHostInputs'
  HostPathIsWithin) }
function SameHostPathText(const A, B: string): Boolean;
begin
  {$IF DEFINED(DARWIN) OR DEFINED(MSWINDOWS)}
  Result := SameText(A, B);
  {$ELSE}
  Result := A = B;
  {$ENDIF}
end;

{ the part of APath below ARoot with '/' separators, when APath is inside
  ARoot }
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

{ APath as shown under ARoot: '.' for the root itself (a directory a message
  names), its relative path inside it }
function TryShownUnder(const APath, ARoot: string;
  out AShown: string): Boolean;
begin
  if SameHostPathText(ExcludeTrailingHostPathDelimiter(APath),
     ExcludeTrailingHostPathDelimiter(ARoot)) then
  begin
    AShown := '.';
    Exit(True);
  end;
  Result := TryRelativeTo(APath, ARoot, AShown);
end;

{ APath's real path, through its nearest existing ancestor for a file that
  is not there (an absolute specifier or an output path, spelled through a
  link such as macOS's /var): that ancestor's real path and the rest as
  written; '' when no ancestor resolves }
function RealPathOfNearestAncestor(const APath: string): string;
var
  Ancestor, Parent, Rest: string;
begin
  Result := CanonicalHostPath(APath);
  if Result <> '' then
    Exit;
  Ancestor := ExcludeTrailingHostPathDelimiter(APath);
  Rest := '';
  repeat
    Parent := ExtractFileDir(Ancestor);
    if (Parent = '') or (Parent = Ancestor) then
      Exit('');
    Rest := PathDelim + ExtractFileName(Ancestor) + Rest;
    Ancestor := Parent;
    Result := CanonicalHostPath(Ancestor);
  until Result <> '';
  Result := ExcludeTrailingHostPathDelimiter(Result) + Rest;
end;

{ AName under ARoot, whose real path is ARealRoot; AKnowsRealRoot False: it
  is resolved only when the spelling alone does not place AName inside ARoot }
function HiddenPathUnder(const AName, ARoot: string; ARealRoot: string;
  const AKnowsRealRoot: Boolean): string;
var
  Absolute, Relative, RealPath: string;
begin
  Result := AName;
  if (ARoot = '') or (AName = '') or (AName[1] = '<') then
    Exit;
  if IsAbsoluteHostPath(AName) then
    Absolute := ExpandHostFileName(AName)
  else if (Pos(':', AName) = 0) and HostFileExists(AName) then
    Absolute := ExpandHostFileName(AName)
  else
    Exit;
  if TryShownUnder(Absolute, ARoot, Relative) then
    Exit(Relative);
  if not AKnowsRealRoot then
    ARealRoot := CanonicalHostPath(ARoot);
  if (ARealRoot <> '') and TryShownUnder(Absolute, ARealRoot, Relative) then
    Exit(Relative);
  { a path spelled through a link }
  RealPath := RealPathOfNearestAncestor(Absolute);
  if (ARealRoot <> '') and (RealPath <> '') and
     TryShownUnder(RealPath, ARealRoot, Relative) then
    Exit(Relative);
  Result := EXTERNAL_DIAGNOSTIC_PATH + ExtractFileName(Absolute);
end;

function HiddenDiagnosticPath(const AName, ARoot: string): string;
begin
  if (ARoot = '') or (AName = '') or (AName[1] = '<') then
    Exit(AName);
  Result := HiddenPathUnder(AName, ARoot, '', False);
end;

procedure ClearShownNames;
var
  I: Integer;
begin
  for I := 0 to High(ShownNames) do
  begin
    ShownNames[I].Source := '';
    ShownNames[I].Shown := '';
  end;
  NextShownName := 0;
end;

procedure SetStackPathRoot(const ARoot: UnicodeString);
begin
  if ARoot = CurrentStackPathRoot then
    Exit;
  CurrentStackPathRoot := ARoot;
  CurrentStackRealRoot := '';
  if ARoot <> '' then
    CurrentStackRealRoot := CanonicalHostPath(ARoot);
  ClearShownNames;
end;

function StackPathRoot: UnicodeString;
begin
  Result := CurrentStackPathRoot;
end;

{ each threadvar is read in a statement of its own (docs/core-patterns.md,
  Thread Variables on Hot Paths): the VM's stack writer calls this }
function StackSourceForDisplay(const ASource: UnicodeString): UnicodeString;
var
  I, Slot: Integer;
  Root: UnicodeString;
  RealRoot: string;
  Entry: TShownName;
begin
  Root := CurrentStackPathRoot;
  if (Root = '') or (ASource = '') or (ASource[1] = '<') then
    Exit(ASource);
  for I := 0 to High(ShownNames) do
  begin
    Entry := ShownNames[I];
    if (Entry.Source = ASource) and (Entry.Shown <> '') then
      Exit(Entry.Shown);
  end;
  RealRoot := CurrentStackRealRoot;
  Result := HiddenPathUnder(ASource, Root, RealRoot, True);
  Entry.Source := ASource;
  Entry.Shown := Result;
  Slot := NextShownName;
  ShownNames[Slot] := Entry;
  NextShownName := (Slot + 1) mod SHOWN_NAME_CACHE_SIZE;
end;

function ShownHostPath(const APath: string): string;
begin
  Result := StackSourceForDisplay(APath);
end;

function MessageNamingFileAs(const AText, APath, AShown: string): string;
begin
  if (APath = '') or (AShown = APath) then
    Exit(AText);
  Result := StringReplace(AText, '"' + APath + '"', '"' + AShown + '"',
    [rfReplaceAll]);
end;

{ ALine's file shown as StackSourceForDisplay shows it, when ALine is a frame
  "    at <name> (<file>:<line>:<column>)". A name or a file can hold " (":
  the file is the first candidate after a " (" that is an absolute path, and
  otherwise the one after the last " (". }
function FrameLineForDisplay(const ALine: UnicodeString): UnicodeString;
var
  Open, Colon, I, Count: Integer;
begin
  Result := ALine;
  if (Copy(ALine, 1, Length(FRAME_PREFIX)) <> FRAME_PREFIX) or
     (Length(ALine) < Length(FRAME_PREFIX) + 4) or
     (ALine[Length(ALine)] <> ')') then
    Exit;
  { the file ends at the second ':' from the end: a Windows path has a ':' of
    its own }
  Colon := 0;
  Count := 0;
  for I := Length(ALine) - 1 downto Length(FRAME_PREFIX) + 1 do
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
  if Colon = 0 then
    Exit;
  Open := 0;
  for I := Length(FRAME_PREFIX) + 2 to Colon - 1 do
    if (ALine[I] = '(') and (ALine[I - 1] = ' ') then
    begin
      Open := I;
      if IsAbsoluteHostPath(Copy(ALine, I + 1, Colon - I - 1)) then
        Break;
    end;
  if (Open = 0) or (Colon <= Open + 1) then
    Exit;
  Result := Copy(ALine, 1, Open) +
    StackSourceForDisplay(Copy(ALine, Open + 1, Colon - Open - 1)) +
    Copy(ALine, Colon, MaxInt);
end;

function StackTextForDisplay(const AText: UnicodeString;
  const AFirstFrameLine: Integer): UnicodeString;
var
  Line, Root: UnicodeString;
  Buffer: TStringBuffer;
  Start, I, LineIndex: Integer;
begin
  Root := CurrentStackPathRoot;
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
        Line := FrameLineForDisplay(Line);
      Buffer.Append(Line);
      if I <= Length(AText) then
        Buffer.AppendChar(#10);
      Start := I + 1;
      Inc(LineIndex);
    end;
  Result := Buffer.ToString;
end;

procedure ClearStackPathState;
begin
  CurrentStackPathRoot := '';
  CurrentStackRealRoot := '';
  ClearShownNames;
end;

{ The name's characters are compared where they are, with no copy or other
  string made: a stack trace asks this for each frame of a prelude, whose
  source is named <...> too, and a managed temporary would give every call an
  exception frame. }
function IsStdinSourceName(const AName: UnicodeString): Boolean;
const
  PART_PREFIX = STDIN_SOURCE_NAME + SECTION_PART_OPEN;
var
  I, NameLength, PrefixLength: Integer;
begin
  Result := False;
  NameLength := Length(AName);
  { the length and the last character first, which turn away a prelude's
    name: <stdin> alone, or a section's, whose number has a digit at least,
    between the prefix and the closing mark }
  if NameLength = Length(STDIN_SOURCE_NAME) then
    PrefixLength := NameLength
  else if (NameLength < Length(PART_PREFIX) + 1 +
           Length(SECTION_PART_CLOSE)) or
          (Ord(AName[NameLength]) <> Ord(SECTION_PART_CLOSE)) then
    Exit
  else
    PrefixLength := Length(PART_PREFIX);
  { PART_PREFIX begins with <stdin> }
  for I := 1 to PrefixLength do
    if Ord(AName[I]) <> Ord(PART_PREFIX[I]) then
      Exit;
  { no digit to read for <stdin> alone }
  for I := Length(PART_PREFIX) + 1 to NameLength - Length(SECTION_PART_CLOSE) do
    if (AName[I] < '0') or (AName[I] > '9') then
      Exit;
  Result := True;
end;

initialization
  {$I Goccia.DiagnosticPaths.ThreadState.inc}
  RegisterThreadvarCleanup(@ClearStackPathState);

end.
