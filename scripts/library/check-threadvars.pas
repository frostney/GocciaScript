{ lwpt's step after it has compiled the shared library (lwpt.toml): on Linux x64
  scripts/engine/tlsscan.py reads the library's object files, as build.pas has it
  read the engine programs', and an address of a threadvar that the compiler got
  wrong fails the build (docs/engine/README.md, Build). }

{$mode delphi}
{$H+}

uses
  Classes,
  Process,
  SysUtils,

  Goccia.ChildProcess; { RunCommand's child gets none of this process's files }

var
  Arguments: array of string;
  Directory, Output: string;
  Entry: TSearchRec;
  Count: Integer;
begin
  {$IF defined(LINUX) and defined(CPUX86_64)}
  if (GetEnvironmentVariable('LWPT_BUILD_TARGET_OS') <> 'linux') or
     (GetEnvironmentVariable('LWPT_BUILD_TARGET_ARCHITECTURE') <> 'x86_64') then
    Exit;
  Directory := IncludeTrailingPathDelimiter(GetEnvironmentVariable('LWPT_BUILD_OBJECT_DIR'));
  SetLength(Arguments, 1);
  Arguments[0] := 'scripts/engine/tlsscan.py';
  Count := 0;
  if FindFirst(Directory + '*.o', faAnyFile, Entry) = 0 then
  begin
    repeat
      Inc(Count);
      SetLength(Arguments, Count + 1);
      Arguments[Count] := Directory + Entry.Name;
    until FindNext(Entry) <> 0;
    FindClose(Entry);
  end;
  if Count = 0 then
  begin
    WriteLn('check-threadvars: no object files in ', Directory);
    Halt(1);
  end;
  if not RunCommand('python3', Arguments, Output) then
  begin
    WriteLn('Skipping the threadvar relocation check: python3 or binutils is missing');
    Exit;
  end;
  if Pos('total 0' + LineEnding, Output) = 0 then
  begin
    WriteLn('Broken threadvar relocations:');
    WriteLn(Output);
    Halt(1);
  end;
  WriteLn('Threadvar relocations: none broken in ', Count, ' object files');
  {$ENDIF}
end.
