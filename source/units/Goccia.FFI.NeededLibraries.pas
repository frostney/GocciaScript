unit Goccia.FFI.NeededLibraries;

{$I Goccia.inc}

{ The libraries that a library names as needed and that a run path finds, read
  from the ELF file.

  FFI.open gives the loader a library by its open descriptor, so that the file
  that was judged is the file that loads. The loader then takes /proc/self/fd
  for the library's directory, and a run path that starts at $ORIGIN, "the
  directory I am in", finds nothing. FFI.open therefore loads these libraries
  first: the loader takes a needed library that is already loaded, known by the
  name it gives itself (DT_SONAME).

  The search is glibc's: a library's DT_RUNPATH for what it needs itself,
  or, without one, its DT_RPATH and then those of the libraries that led to it.
  LD_LIBRARY_PATH comes before a DT_RUNPATH, so what it finds is left to the
  loader. }

interface

{ Both functions poll the run's limits: ENativeWorkStopped (CheckNativeWork). }

type
  { What a library says of the libraries it needs. A run path's $ORIGIN is
    already the library's directory. }
  TLibraryNeeds = record
    Names, RunPaths, RPaths: TArray<string>;
    HasRunPath: Boolean;
  end;

{ Reads what the library open as AFile, from ADirectory, needs. False for a file
  that is no library for this processor: the loader says why it refuses one. }
function ReadNeeds(const AFile: THandle; const ADirectory: string;
  out ANeeds: TLibraryNeeds): Boolean;
{ Finds AName, one of ANeeds.Names, and opens it as AFile, for the caller to
  close. AInherited are the DT_RPATH directories of the libraries that led to
  the one with ANeeds. False when it is the loader's to find: it has it already,
  finds it in LD_LIBRARY_PATH first, or no run path has it. }
function OpenNeeded(const AName: string; const ANeeds: TLibraryNeeds;
  const AInherited: TArray<string>; out APath: string;
  out AFile: THandle): Boolean;

implementation

uses
  BaseUnix,
  dl,

  SysUtils,

  Goccia.FileUtils,
  Goccia.NativeLimits,
  Goccia.ProcessEncoding;

const
  ELF_MAGIC: array[0..3] of Byte = ($7F, Ord('E'), Ord('L'), Ord('F'));
  {$IFDEF CPU64}
  ELF_CLASS_OWN = 2;
  {$ELSE}
  ELF_CLASS_OWN = 1;
  {$ENDIF}
  { e_machine of this processor }
  {$IF defined(CPUX86_64)}
  ELF_MACHINE_OWN = 62;
  {$ELSEIF defined(CPUAARCH64)}
  ELF_MACHINE_OWN = 183;
  {$ELSEIF defined(CPUARM)}
  ELF_MACHINE_OWN = 40;
  {$ELSE}
  ELF_MACHINE_OWN = 3;
  {$IFEND}
  ELF_LITTLE_ENDIAN = 1;
  SEGMENT_LOAD = 1;
  SEGMENT_DYNAMIC = 2;
  TAG_END = 0;
  TAG_NEEDED = 1;
  TAG_STRING_TABLE = 5;
  TAG_RPATH = 15;
  TAG_RUNPATH = 29;
  { bounds on what a damaged file can make the reader do }
  MAX_DYNAMIC_ENTRIES = 65536;
  MAX_STRING_BYTES = 65536;
  STRING_CHUNK_BYTES = 256;
  MAX_FILE_OFFSET = High(NativeInt) div 4;
  DLOPEN_NOLOAD = 4;

type
  TElfHeader = packed record
    Magic: array[0..3] of Byte;
    FileClass, Encoding: Byte;
    Identity: array[6..15] of Byte;
    FileType, Machine: Word;
    Version: LongWord;
    Entry, SegmentsOffset, SectionsOffset: NativeUInt;
    Flags: LongWord;
    HeaderSize, SegmentSize, SegmentCount: Word;
  end;

  TElfSegment = packed record
    Kind: LongWord;
    {$IFDEF CPU64}
    Flags: LongWord;
    {$ENDIF}
    Offset, Address, PhysicalAddress, FileSize, MemorySize: NativeUInt;
    {$IFNDEF CPU64}
    Flags: LongWord;
    {$ENDIF}
    Alignment: NativeUInt;
  end;

  TElfDynamicEntry = packed record
    Tag, Value: NativeUInt;
  end;

procedure Append(var AList: TArray<string>; const AText: string);
begin
  SetLength(AList, Length(AList) + 1);
  AList[High(AList)] := AText;
end;

function ReadAt(const AFile: THandle; const AOffset: NativeUInt;
  out ABuffer; const ASize: NativeUInt): Boolean;
begin
  Result := (AOffset <= NativeUInt(High(NativeInt))) and
    (FpPRead(AFile, PAnsiChar(@ABuffer), ASize, TOff(AOffset)) = TSSize(ASize));
end;

{ The text at AOffset up to its NUL; '' when it has no end within bounds or is
  not UTF-8, which names no file here. }
function ReadText(const AFile: THandle; const AOffset: NativeUInt): string;
var
  Bytes: RawByteString;
  Chunk: array[0..STRING_CHUNK_BYTES - 1] of AnsiChar;
  Count, Index: Integer;
begin
  Result := '';
  Bytes := '';
  while Length(Bytes) < MAX_STRING_BYTES do
  begin
    Count := FpPRead(AFile, @Chunk[0], SizeOf(Chunk),
      TOff(AOffset) + Length(Bytes));
    if Count <= 0 then Exit;
    for Index := 0 to Count - 1 do
    begin
      if Chunk[Index] = #0 then Exit(HostPathFromUTF8Bytes(Bytes));
      Bytes := Bytes + Chunk[Index];
    end;
  end;
end;

{ The directories of a search path. An empty entry is the working directory; an
  empty path has none. }
function PathDirectories(const APath: string;
  const ASeparators: array of Char): TArray<string>;
var
  Entry: string;
begin
  Result := nil;
  if APath = '' then Exit;
  for Entry in APath.Split(ASeparators) do
    if Entry = '' then
      Append(Result, '.')
    else
      Append(Result, Entry);
end;

{ The directories of a run path in a library in ADirectory. }
function RunPathDirectories(const ARunPath,
  ADirectory: string): TArray<string>;
begin
  Result := PathDirectories(StringReplace(StringReplace(ARunPath, '${ORIGIN}',
    ADirectory, [rfReplaceAll]), '$ORIGIN', ADirectory, [rfReplaceAll]), [':']);
end;

function ReadNeeds(const AFile: THandle; const ADirectory: string;
  out ANeeds: TLibraryNeeds): Boolean;
var
  Header: TElfHeader;
  Segments: array of TElfSegment;
  Segment: TElfSegment;
  Entries: array of TElfDynamicEntry;
  Entry: TElfDynamicEntry;
  Index: Integer;
  Count, TableAddress, TableOffset: NativeUInt;
begin
  Result := False;
  ANeeds := Default(TLibraryNeeds);
  if not ReadAt(AFile, 0, Header, SizeOf(Header)) or
     not CompareMem(@Header.Magic, @ELF_MAGIC, SizeOf(ELF_MAGIC)) or
     (Header.FileClass <> ELF_CLASS_OWN) or
     (Header.Encoding <> ELF_LITTLE_ENDIAN) or
     (Header.Machine <> ELF_MACHINE_OWN) or
     (Header.SegmentSize <> SizeOf(TElfSegment)) or
     (Header.SegmentCount = 0) then Exit;
  SetLength(Segments, Header.SegmentCount);
  if not ReadAt(AFile, Header.SegmentsOffset, Segments[0],
    NativeUInt(Length(Segments)) * SizeOf(TElfSegment)) then Exit;

  for Segment in Segments do
    if Segment.Kind = SEGMENT_DYNAMIC then
    begin
      Count := Segment.FileSize div SizeOf(TElfDynamicEntry);
      if (Count = 0) or (Count > MAX_DYNAMIC_ENTRIES) then Exit;
      SetLength(Entries, Count);
      if not ReadAt(AFile, Segment.Offset, Entries[0],
        Count * SizeOf(TElfDynamicEntry)) then Exit;
    end;
  for Index := 0 to High(Entries) do
    if Entries[Index].Tag = TAG_END then
    begin
      SetLength(Entries, Index);
      Break;
    end;

  TableAddress := 0;
  for Entry in Entries do
    if Entry.Tag = TAG_STRING_TABLE then TableAddress := Entry.Value;
  TableOffset := 0;
  for Segment in Segments do
    if (Segment.Kind = SEGMENT_LOAD) and (TableAddress >= Segment.Address) and
       (TableAddress - Segment.Address < Segment.FileSize) and
       (Segment.FileSize <= MAX_FILE_OFFSET) and
       (Segment.Offset <= MAX_FILE_OFFSET) then
      TableOffset := TableAddress - Segment.Address + Segment.Offset;
  if TableOffset = 0 then Exit;

  for Entry in Entries do
  begin
    CheckNativeWork;
    if Entry.Value <= MaxInt then
      case Entry.Tag of
        TAG_NEEDED:
          Append(ANeeds.Names, ReadText(AFile, TableOffset + Entry.Value));
        TAG_RPATH:
          ANeeds.RPaths := RunPathDirectories(
            ReadText(AFile, TableOffset + Entry.Value), ADirectory);
        TAG_RUNPATH:
        begin
          ANeeds.HasRunPath := True;
          ANeeds.RunPaths := RunPathDirectories(
            ReadText(AFile, TableOffset + Entry.Value), ADirectory);
        end;
      end;
  end;
  { the loader ignores DT_RPATH beside DT_RUNPATH }
  if ANeeds.HasRunPath then ANeeds.RPaths := nil;
  Result := True;
end;

{ Opens the first library of this name in ADirectories. A file that is none for
  this processor is passed over, as the loader does. }
function OpenFrom(const ADirectories: TArray<string>; const AName: string;
  out APath: string; out AFile: THandle): Boolean;
var
  Directory: string;
  Needs: TLibraryNeeds;
begin
  Result := False;
  for Directory in ADirectories do
  begin
    CheckNativeWork;
    APath := Directory + '/' + AName;
    AFile := FpOpen(RawByteString(UTF8Encode(APath)), O_RDONLY);
    if AFile < 0 then Continue;
    try
      Result := ReadNeeds(AFile, Directory, Needs);
    finally
      if not Result then FpClose(AFile);
    end;
    if Result then Exit;
  end;
end;

{ Whether the loader has a library of this name, which it then takes. }
function IsLoaded(const AName: string): Boolean;
var
  Handle: Pointer;
begin
  Handle := dlopen(PAnsiChar(UTF8Encode(AName)), RTLD_LAZY or DLOPEN_NOLOAD);
  Result := Handle <> nil;
  if Result then dlclose(Handle);
end;

function OpenNeeded(const AName: string; const ANeeds: TLibraryNeeds;
  const AInherited: TArray<string>; out APath: string;
  out AFile: THandle): Boolean;
begin
  if (AName = '') or (Pos('/', AName) > 0) or IsLoaded(AName) then Exit(False);
  if not ANeeds.HasRunPath then
    Exit(OpenFrom(Concat(ANeeds.RPaths, AInherited), AName, APath, AFile));
  if OpenFrom(PathDirectories(HostPathFromUTF8Bytes(
    EnvironmentVariableBytes('LD_LIBRARY_PATH')), [':', ';']), AName, APath,
    AFile) then
  begin
    FpClose(AFile);
    Exit(False);
  end;
  Result := OpenFrom(ANeeds.RunPaths, AName, APath, AFile);
end;

end.
