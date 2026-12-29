{ The steps a linked program still needs, by its target. lwpt runs it after each engine program and test program links
  (postbuild hooks with link-files), before the program is published or run:

  - 32-bit Windows, programs: writes and checks the program's SafeSEH table (docs/contributing/win32-safeseh.md). The link map and
    the receipt of the inputs go to build/maps/<mode>, for safeseh.pas --check on a copy of the program.
  - x86-64 Linux, engine programs and the shared library: fails on a threadvar reference that is not relative to the thread
    (scripts/engine/tlsscan.py). It is skipped, with a note, where python3 or binutils is missing.
  - WebAssembly, release builds: runs Binaryen's wasm-opt on the module (ADR 0256). GOCCIA_WASM_OPT=0 turns that off,
    1 requires wasm-opt on PATH, and any other value names the program. Unset, a missing wasm-opt is skipped.
  - macOS, programs with --main-stack: gives the main thread the 64 MiB stack a file's thread has, for a program that runs
    a script there (Goccia.ThreadLaunch MainThreadRunsOnlyWork). FPC does not pass $M on to Apple's linker.

    instantfpc -Fusource/shared -Fisource/shared scripts/hooks/finish-program.pas [--engine [--main-stack] | --library] }

{$mode delphi}
{$H+}

uses
  Classes,
  Process,
  SysUtils,

  Goccia.FPCSafeSEH in 'source/shared/Goccia.FPCSafeSEH.pas';

const
  WASM_OPT_NAME = {$IFDEF MSWINDOWS}'wasm-opt.exe'{$ELSE}'wasm-opt'{$ENDIF};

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

procedure Fail(const AMessage: string);
begin
  WriteLn(StdErr, AMessage);
  Halt(1);
end;

procedure CopyFile(const ASource, ATarget: string);
var
  Content: TMemoryStream;
begin
  Content := TMemoryStream.Create;
  try
    Content.LoadFromFile(ASource);
    Content.SaveToFile(ATarget);
  finally
    Content.Free;
  end;
end;

procedure WriteSafeSEH(const AProgram: string);
const
  RECEIPT = '.safeseh-inputs';
var
  Map, Kept, Published: string;
begin
  Map := GetEnvironmentVariable('LWPT_BUILD_LINK_MAP');
  FinalizeFPCExecutable(AProgram, Map, GetEnvironmentVariable('LWPT_BUILD_OBJECT_DIR'));
  { a test program is never published, so nothing checks it again }
  Published := GetEnvironmentVariable('LWPT_BUILD_PUBLIC_OUTPUT');
  if Published <> '' then
  begin
    Kept := 'build/maps/' + GetEnvironmentVariable('LWPT_BUILD_MODE');
    if not MakeDirectories(Kept) then
      Fail('Cannot create ' + Kept);
    Kept := Kept + '/' + ChangeFileExt(ExtractFileName(Published), '.map');
    CopyFile(Map, Kept);
    CopyFile(Map + RECEIPT, Kept + RECEIPT);
  end;
  WriteLn('SafeSEH verified');
end;

procedure CheckThreadVarRelocations(const AObjectDirectory: string);
var
  Search: TSearchRec;
  Arguments: array of string;
  Output: string;
begin
  SetLength(Arguments, 1);
  Arguments[0] := 'scripts/engine/tlsscan.py';
  if FindFirst(AObjectDirectory + '/*.o', faAnyFile and not faDirectory, Search) = 0 then
    try
      repeat
        SetLength(Arguments, Length(Arguments) + 1);
        Arguments[High(Arguments)] := AObjectDirectory + '/' + Search.Name;
      until FindNext(Search) <> 0;
    finally
      FindClose(Search);
    end;
  if Length(Arguments) = 1 then
    Fail('No object files in ' + AObjectDirectory);
  if not RunCommand('python3', Arguments, Output) then
    WriteLn('Skipping the threadvar relocation check: python3 or binutils is missing')
  else if Pos('total 0' + LineEnding, Output) = 0 then
    Fail('Broken threadvar relocations:' + LineEnding + Output);
end;

{ --one-caller-inline-max-function-size=100 is required: Binaryen's default inlines the interpreter's FastLoop, which
  has one caller, into Execute, a function of about 179 KB that V8 runs 1.83 times slower on Are We Fast Yet.
  --strip-target-features removes the section the linker kept so that wasm-opt knows the features in use. }
procedure OptimizeModule(const AModule: string);
var
  Setting, Tool, Optimized, Output: string;
begin
  Setting := Trim(GetEnvironmentVariable('GOCCIA_WASM_OPT'));
  if Setting = '0' then
    Exit;
  if (Setting <> '') and (Setting <> '1') and (ExtractFilePath(Setting) <> '') then
    Tool := Setting
  else
  begin
    Tool := WASM_OPT_NAME;
    if (Setting <> '') and (Setting <> '1') then
      Tool := Setting;
    Tool := ExeSearch(Tool, GetEnvironmentVariable('PATH'));
  end;
  if (Tool = '') or not FileExists(Tool) then
  begin
    if Setting <> '' then
      Fail('GOCCIA_WASM_OPT requires wasm-opt, but it was not found');
    WriteLn('wasm-opt is not on PATH: the module is published without Binaryen''s optimizations');
    Exit;
  end;
  Optimized := AModule + '.wasm-opt';
  if not RunCommand(Tool, ['-O3', '--one-caller-inline-max-function-size=100', '--strip-target-features', AModule,
    '-o', Optimized], Output, [poStderrToOutPut]) then
    Fail('wasm-opt failed:' + LineEnding + Output);
  if not DeleteFile(AModule) or not RenameFile(Optimized, AModule) then
    Fail('Cannot replace the module with wasm-opt''s output');
end;

{ The size is in the LC_MAIN load command, which the program's signature covers: it is signed again, as the linker does
  (linker-signed: strip then renews the signature too). }
procedure SetMainStack(const AProgram: string);
const
  MAIN_STACK = 64 * 1024 * 1024;
  MACHO_64_MAGIC = $FEEDFACF;
  LOAD_COMMAND_MAIN = $80000028;
type
  TMachHeader64 = packed record
    Magic, CPUType, CPUSubtype, FileType, CommandCount, CommandsSize, Flags, Reserved: LongWord;
  end;
  TLoadCommand = packed record
    Command, Size: LongWord;
  end;
  TMainCommand = packed record
    EntryOffset, StackSize: QWord;
  end;
var
  Image: TFileStream;
  Header: TMachHeader64;
  LoadCommand: TLoadCommand;
  Main: TMainCommand;
  Next: Int64;
  I: LongWord;
  Found: Boolean;
  Output: string;
begin
  Found := False;
  Image := TFileStream.Create(AProgram, fmOpenReadWrite);
  try
    Image.ReadBuffer(Header, SizeOf(Header));
    if Header.Magic <> MACHO_64_MAGIC then
      Fail('Not a 64-bit Mach-O program: ' + AProgram);
    I := 0;
    while (I < Header.CommandCount) and not Found do
    begin
      Next := Image.Position;
      Image.ReadBuffer(LoadCommand, SizeOf(LoadCommand));
      Next := Next + LoadCommand.Size;
      if LoadCommand.Command = LOAD_COMMAND_MAIN then
      begin
        Image.ReadBuffer(Main, SizeOf(Main));
        Main.StackSize := MAIN_STACK;
        Image.Seek(-SizeOf(Main), soCurrent);
        Image.WriteBuffer(Main, SizeOf(Main));
        Found := True;
      end;
      Image.Position := Next;
      Inc(I);
    end;
  finally
    Image.Free;
  end;
  if not Found then
    Fail('No LC_MAIN load command in ' + AProgram);
  if not RunCommand('codesign', ['--force', '--sign', '-', '--options', 'linker-signed', AProgram], Output,
    [poStderrToOutPut]) then
    Fail('codesign failed:' + LineEnding + Output);
end;

var
  Target, Linked: string;
begin
  Linked := GetEnvironmentVariable('LWPT_BUILD_OUTPUT');
  Target := GetEnvironmentVariable('LWPT_BUILD_TARGET_ARCHITECTURE') + '-' +
    GetEnvironmentVariable('LWPT_BUILD_TARGET_OS');
  try
    if Target = 'i386-win32' then
    begin
      if ParamStr(1) <> '--library' then
        WriteSafeSEH(Linked);
    end
    else if Target = 'wasm32-wasip1' then
    begin
      if GetEnvironmentVariable('LWPT_BUILD_MODE') = 'release' then
        OptimizeModule(Linked);
    end
    else if (Pos('-darwin', Target) > 0) and (ParamStr(2) = '--main-stack') then
      SetMainStack(Linked)
    {$IF DEFINED(LINUX) AND DEFINED(CPUX86_64)}
    else if (Target = 'x86_64-linux') and ((ParamStr(1) = '--engine') or (ParamStr(1) = '--library')) then
      CheckThreadVarRelocations(GetEnvironmentVariable('LWPT_BUILD_OBJECT_DIR'))
    {$ENDIF};
  except
    on E: Exception do
      Fail(ExtractFileName(Linked) + ': ' + E.Message);
  end;
end.
