#!/usr/bin/env instantfpc
{ Checks the shared library that lwpt has linked, before it is published, and makes what a program needs to link with it.
  It reads the file itself, so a cross build is checked like one for this machine:

  - It exports exactly the functions that goccia.h lists in GOCCIA_FUNCTIONS.
  - Its file name has the header's GOCCIA_INTERFACE_VERSION.
  - Linux: its code needs no change when it is loaded (text relocations), which some systems refuse.
  - Windows: Free Pascal writes the name after `library` into the file, and GNU's linker gives it to a program that links
    with the DLL itself. That name comes in capitals and cannot have a hyphen, so the source has an underscore. This
    puts both right.
  - Windows: writes the import library that Microsoft's linker needs beside the published DLL, with the first of
    llvm-lib, lld-link (LLVM's, also with a version at their end) and lib (Microsoft's) on PATH. Without one it leaves
    the import library out, with a note.

    instantfpc scripts/hooks/finish-library.pas     (a postbuild hook: lwpt's variables say what to read)
    instantfpc scripts/hooks/finish-library.pas --exports <library>
                                                    prints what a library exports }

{$mode delphi}
{$H+}

uses
  Classes,
  Process,
  SysUtils;

const
  HEADER = 'source/library/goccia.h';
  OLDEST_LLVM = 14;
  NEWEST_LLVM = 40;

var
  Bytes: TBytes;

procedure Fail(const AMessage: string);
begin
  WriteLn(StdErr, 'finish-library: ', AMessage);
  Halt(1);
end;

{ SysUtils's ForceDirectories gives up at a parent that a hook beside this one has just made (#3035): every try that
  fails so ends one directory further down, and no path here is as deep as the tries. }
function MakeDirectories(const APath: string): Boolean;
const
  TRIES = 32;
var
  Attempt: Integer;
begin
  for Attempt := 1 to TRIES do
    if ForceDirectories(APath) then
      Exit(True);
  Result := False;
end;

procedure ReadLibrary(const AFileName: string);
var
  Content: TMemoryStream;
begin
  Content := TMemoryStream.Create;
  try
    Content.LoadFromFile(AFileName);
    SetLength(Bytes, Content.Size);
    Content.ReadBuffer(Bytes[0], Length(Bytes));
  finally
    Content.Free;
  end;
end;

{ ---- the numbers and names of a file, which are little-endian on every target ---- }

function Number(const AAt: Int64; const ASize: Integer): Int64;
var
  I: Integer;
begin
  if (AAt < 0) or (AAt + ASize > Length(Bytes)) then
    Fail('the library ends in the middle of its tables');
  Result := 0;
  for I := ASize - 1 downto 0 do
    Result := (Result shl 8) or Bytes[AAt + I];
end;

function NameAt(AAt: Int64): string;
begin
  Result := '';
  while Number(AAt, 1) <> 0 do
  begin
    Result := Result + AnsiChar(Bytes[AAt]);
    Inc(AAt);
  end;
end;

{ ---- ELF, 64-bit ---- }

{ where the first section of a type is described, or 0 }
function ElfSection(const AType: Integer): Int64;
var
  I: Integer;
begin
  for I := 0 to Number($3C, 2) - 1 do
  begin
    Result := Number($28, 8) + I * Number($3A, 2);
    if Number(Result + 4, 4) = AType then
      Exit;
  end;
  Result := 0;
end;

procedure ElfExports(const ANames: TStringList);
const
  SHT_DYNSYM = 11;
  STB_LOCAL = 0;
var
  Section, Symbols, Strings, I: Int64;
begin
  Section := ElfSection(SHT_DYNSYM);
  if Section = 0 then
    Fail('the library has no dynamic symbols');
  Symbols := Number(Section + $18, 8);
  Strings := Number(Number($28, 8) + Number(Section + $28, 4) * Number($3A, 2) + $18, 8);
  for I := 1 to Number(Section + $20, 8) div 24 - 1 do
    { one that a section of this file has, and no import, and that is not local: GNU's linker lists sections for ARM64 }
    if (Number(Symbols + I * 24 + 6, 2) <> 0) and (Number(Symbols + I * 24 + 4, 1) shr 4 <> STB_LOCAL) then
      ANames.Add(NameAt(Strings + Number(Symbols + I * 24, 4)));
end;

procedure CheckTextRelocations;
const
  SHT_DYNAMIC = 6;
  DT_TEXTREL = 22;
  DT_FLAGS = 30;
  DF_TEXTREL = 4;
var
  Section, Entry: Int64;
begin
  Section := ElfSection(SHT_DYNAMIC);
  if Section = 0 then
    Fail('the library has no dynamic section');
  Entry := Number(Section + $18, 8);
  while Number(Entry, 8) <> 0 do
  begin
    if (Number(Entry, 8) = DT_TEXTREL) or
      ((Number(Entry, 8) = DT_FLAGS) and (Number(Entry + 8, 8) and DF_TEXTREL <> 0)) then
      Fail('the library has text relocations: code in it is not position-independent');
    Inc(Entry, 16);
  end;
end;

{ ---- Mach-O, 64-bit ---- }

procedure MachExports(const ANames: TStringList);
const
  LC_SYMTAB = 2;
  LC_DYSYMTAB = 11;
var
  Command, Symbols, Strings, First, Count, I: Int64;
begin
  Symbols := 0;
  Strings := 0;
  First := 0;
  Count := 0;
  Command := 32;
  for I := 1 to Number(16, 4) do
  begin
    case Number(Command, 4) of
      LC_SYMTAB:
      begin
        Symbols := Number(Command + 8, 4);
        Strings := Number(Command + 16, 4);
      end;
      LC_DYSYMTAB:
      begin
        First := Number(Command + 16, 4);
        Count := Number(Command + 20, 4);
      end;
    end;
    Inc(Command, Number(Command + 4, 4));
  end;
  { C's names have an underscore in front }
  for I := First to First + Count - 1 do
    ANames.Add(Copy(NameAt(Strings + Number(Symbols + I * 16, 4)), 2, MaxInt));
end;

{ ---- PE ---- }

{ where the file has what is at an address of the loaded library }
function PEOffset(const AAddress: Int64): Int64;
var
  Head, Section: Int64;
  I: Integer;
begin
  Head := Number($3C, 4);
  Section := Head + 24 + Number(Head + 20, 2);
  for I := 1 to Number(Head + 6, 2) do
  begin
    if (AAddress >= Number(Section + 12, 4)) and (AAddress < Number(Section + 12, 4) + Number(Section + 16, 4)) then
      Exit(AAddress - Number(Section + 12, 4) + Number(Section + 20, 4));
    Inc(Section, 40);
  end;
  Fail('the library''s tables are in none of its sections');
  Result := 0;
end;

function PEExportTable: Int64;
const
  PE32_PLUS = $20B;
var
  Optional: Int64;
begin
  Optional := Number($3C, 4) + 24;
  if Number(Optional, 2) = PE32_PLUS then
    Result := Number(Optional + 112, 4)
  else
    Result := Number(Optional + 96, 4);
  if Result = 0 then
    Fail('the library exports nothing');
  Result := PEOffset(Result);
end;

procedure PEExports(const ANames: TStringList);
var
  Table, Names: Int64;
  I: Integer;
begin
  Table := PEExportTable;
  Names := PEOffset(Number(Table + 32, 4));
  for I := 0 to Number(Table + 24, 4) - 1 do
    ANames.Add(NameAt(PEOffset(Number(Names + I * 4, 4))));
end;

{ the name the file gives itself }
procedure NameLibrary(const AFileName, AName: string);
var
  Output: TFileStream;
  Place: Int64;
  Name: string;
begin
  Place := PEOffset(Number(PEExportTable + 12, 4));
  Name := NameAt(Place);
  if Name = AName then
    Exit;
  if not SameText(Name, StringReplace(AName, '-', '_', [rfReplaceAll])) then
    Fail('the source says `library ' + ChangeFileExt(Name, '') + '`, and the output is ' + AName +
      ': it has to say `library ' + StringReplace(ChangeFileExt(AName, ''), '-', '_', [rfReplaceAll]) + '`');
  Output := TFileStream.Create(AFileName, fmOpenReadWrite);
  try
    Output.Position := Place;
    Output.WriteBuffer(AName[1], Length(AName));
  finally
    Output.Free;
  end;
end;

{ ---- the import library ---- }

{ the program that makes one: Result is '' without one }
function LibraryTool: string;
var
  Name: string;
  Version: Integer;
begin
  for Version := NEWEST_LLVM + 1 downto OLDEST_LLVM do
    for Name in ['llvm-lib', 'lld-link'] do
    begin
      Result := Name;
      if Version <= NEWEST_LLVM then
        Result := Result + '-' + IntToStr(Version);
      {$IFDEF MSWINDOWS}
      Result := Result + '.exe';
      {$ENDIF}
      Result := ExeSearch(Result, GetEnvironmentVariable('PATH'));
      if Result <> '' then
        Exit;
    end;
  {$IFDEF MSWINDOWS}
  Result := ExeSearch('lib.exe', GetEnvironmentVariable('PATH'));
  {$ENDIF}
end;

procedure WriteImportLibrary(const ALinked, APublished: string; const ANames: TStringList);
var
  Definition: TStringList;
  Tool, Machine, Made, Output: string;
  Arguments: array of string;
  Content: TMemoryStream;
  I: Integer;
begin
  Tool := LibraryTool;
  if Tool = '' then
  begin
    DeleteFile(ChangeFileExt(APublished, '.lib'));
    WriteLn('No import library for ', ExtractFileName(APublished), ': llvm-lib, lld-link or lib is not on PATH');
    Exit;
  end;
  Definition := TStringList.Create;
  try
    Definition.Add('LIBRARY ' + ExtractFileName(APublished));
    Definition.Add('EXPORTS');
    for I := 0 to ANames.Count - 1 do
      Definition.Add('  ' + ANames[I]);
    Definition.SaveToFile(ALinked + '.def');
  finally
    Definition.Free;
  end;
  Machine := 'x64';
  if GetEnvironmentVariable('LWPT_BUILD_TARGET_ARCHITECTURE') = 'i386' then
    Machine := 'x86';
  Made := ALinked + '.lib';
  Arguments := ['/def:' + ALinked + '.def', '/machine:' + Machine, '/out:' + Made];
  if Pos('lld-link', ExtractFileName(Tool)) = 1 then
    Insert('/lib', Arguments, 0);
  if not RunCommand(Tool, Arguments, Output, [poStderrToOutPut]) or not FileExists(Made) then
    Fail(Tool + ' made no import library:' + LineEnding + Output);
  { lwpt publishes the DLL after this hook, and may not have made its directory yet }
  if not MakeDirectories(ExtractFileDir(APublished)) then
    Fail('cannot make the directory ' + ExtractFileDir(APublished));
  Content := TMemoryStream.Create;
  try
    Content.LoadFromFile(Made);
    Content.SaveToFile(ChangeFileExt(APublished, '.lib'));
  finally
    Content.Free;
  end;
end;

{ ---- the header ---- }

{ GOCCIA_FUNCTIONS: `  X(name) \` for each, and AVersion }
procedure ReadHeader(const ANames: TStringList; out AVersion: string);
const
  VERSION_LINE = '#define GOCCIA_INTERFACE_VERSION ';
var
  Lines: TStringList;
  I: Integer;
begin
  AVersion := '';
  Lines := TStringList.Create;
  try
    Lines.LoadFromFile(HEADER);
    for I := 0 to Lines.Count - 1 do
      if Pos('  X(', Lines[I]) = 1 then
        ANames.Add(Copy(Lines[I], 5, Pos(')', Lines[I]) - 5))
      else if Pos(VERSION_LINE, Lines[I]) = 1 then
        AVersion := Trim(Copy(Lines[I], Length(VERSION_LINE) + 1, MaxInt));
  finally
    Lines.Free;
  end;
  if (ANames.Count = 0) or (AVersion = '') then
    Fail(HEADER + ' lists no functions or no version');
end;

function Missing(const AFrom, AIn: TStringList): string;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to AFrom.Count - 1 do
    if AIn.IndexOf(AFrom[I]) < 0 then
      Result := Result + ' ' + AFrom[I];
end;

procedure ReadExports(const AFileName: string; const ANames: TStringList);
begin
  ReadLibrary(AFileName);
  case Number(0, 4) of
    $464C457F: ElfExports(ANames);
    $FEEDFACF: MachExports(ANames);
  else
    if Number(0, 2) <> $5A4D then
      Fail(AFileName + ' is no library this hook can read');
    PEExports(ANames);
  end;
end;

var
  Linked, Published, Version, Name: string;
  Exported, Listed: TStringList;
begin
  Exported := TStringList.Create;
  Listed := TStringList.Create;
  try
    Exported.CaseSensitive := True;
    Listed.CaseSensitive := True;
    if (ParamCount = 2) and (ParamStr(1) = '--exports') then
    begin
      ReadExports(ParamStr(2), Exported);
      Exported.Sort;
      Write(Exported.Text);
      Exit;
    end;

    Linked := GetEnvironmentVariable('LWPT_BUILD_OUTPUT');
    Published := GetEnvironmentVariable('LWPT_BUILD_PUBLIC_OUTPUT');
    Name := ExtractFileName(Published);
    try
      ReadHeader(Listed, Version);
      ReadExports(Linked, Exported);
      if Missing(Listed, Exported) <> '' then
        Fail(HEADER + ' lists functions that ' + Name + ' does not export:' + Missing(Listed, Exported));
      if Missing(Exported, Listed) <> '' then
        Fail(Name + ' exports what ' + HEADER + ' does not list:' + Missing(Exported, Listed));
      if (Name <> 'libgoccia.so.' + Version) and (Name <> 'libgoccia.' + Version + '.dylib') and
        (Name <> 'goccia-' + Version + '.dll') then
        Fail(HEADER + ' has version ' + Version + ' of the interface, and the library''s name is ' + Name +
          ': set interface-version in lwpt.toml');
      if Number(0, 4) = $464C457F then
        CheckTextRelocations;
      if ExtractFileExt(Name) = '.dll' then
      begin
        NameLibrary(Linked, Name);
        WriteImportLibrary(Linked, Published, Exported);
      end;
    except
      on E: Exception do
        Fail(Name + ': ' + E.Message);
    end;
    WriteLn(Name, ' exports the ', Exported.Count, ' functions of ', HEADER);
  finally
    Listed.Free;
    Exported.Free;
  end;
end.
