{ Writes a program's prelude snapshot: runs a build of the program for this machine once with GOCCIA_SNAPSHOT_OUT, which
  records the JS preludes the engine compiled (Goccia.Snapshot), and puts them into <directory>/Goccia.PreludeSnapshot.inc
  as a byte array. A program compiled with that directory on its include path starts without compiling the preludes. The
  snapshot does not depend on the platform, so a cross build uses one this machine made.

    instantfpc scripts/hooks/prelude-snapshot.pas <recorder> <directory> [option...]

  <recorder> is the program without the snapshot, and each option goes to its run. --require=<prelude> is not passed on:
  the run fails when the snapshot has no entry for that prelude, which would otherwise show only as a slower start.
  --benchmark runs a file with one benchmark, since the benchmark runner fails a file without any.

  Every file in <directory> is an input of each program that has it on its include path: lwpt refuses the result of a
  build whose inputs change meanwhile. The programs that share a snapshot build at once, so the hook leaves nothing but
  the include there, not even for a moment, and its other files go beside <directory>. It renames the include into place
  from there, so <directory> and its parent have to be on one file system. }

{$mode delphi}
{$H+}

uses
  {$IFDEF MSWINDOWS}
  Windows,
  {$ENDIF}
  Classes,
  Process,
  SysUtils;

const
  INCLUDE_NAME = 'Goccia.PreludeSnapshot.inc';
  REQUIRE_OPTION = '--require=';
  BENCHMARK_OPTION = '--benchmark';
  BYTES_PER_LINE = 32;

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

{ Puts AFrom in the place of ATo in one step: a build beside this one reads the old include or the new one. Windows' own
  rename refuses a name that is taken. }
function ReplaceFile(const AFrom, ATo: string): Boolean;
begin
  {$IFDEF MSWINDOWS}
  Result := MoveFileExA(PAnsiChar(AFrom), PAnsiChar(ATo), MOVEFILE_REPLACE_EXISTING);
  {$ELSE}
  Result := RenameFile(AFrom, ATo);
  {$ENDIF}
end;

var
  { <directory>-<process id>, which begins the names of the hook's own files: two hooks for one <directory> can run at
    once }
  Beside: string;

{ The recording's script, what the engine recorded, and the result the bundler writes beside its script. }
procedure RemoveOwnFiles;
begin
  if Beside = '' then
    Exit;
  DeleteFile(Beside + '.js');
  DeleteFile(Beside + '.bin');
  DeleteFile(Beside + '.gbc');
end;

procedure Fail(const AMessage: string);
begin
  RemoveOwnFiles;
  WriteLn(StdErr, 'prelude-snapshot: ', AMessage);
  Halt(1);
end;

function LittleEndianInt32(const ABytes: TBytes; const AAt: Int64): Int64;
begin
  Result := Int32(LongWord(ABytes[AAt]) or (LongWord(ABytes[AAt + 1]) shl 8) or (LongWord(ABytes[AAt + 2]) shl 16)
    or (LongWord(ABytes[AAt + 3]) shl 24));
end;

{ Goccia.Snapshot writes a 32-bit magic number, then for each entry its name (a 32-bit count of UTF-16 code units and
  those units), a 64-bit source hash, a 32-bit length and that many bytes of compiled prelude. AName is ASCII. }
function SnapshotHasEntry(const ABytes: TBytes; const AName: string): Boolean;
var
  Position, NameLength, BodyLength, Index: Int64;
  Matches: Boolean;
begin
  Result := False;
  Position := 4;
  while Position + 4 <= Length(ABytes) do
  begin
    NameLength := LittleEndianInt32(ABytes, Position);
    Inc(Position, 4);
    if (NameLength < 0) or (Position + 2 * NameLength + 12 > Length(ABytes)) then
      Exit;
    Matches := NameLength = Length(AName);
    Index := 0;
    while Matches and (Index < NameLength) do
    begin
      Matches := (ABytes[Position + 2 * Index] = Ord(AName[Index + 1])) and (ABytes[Position + 2 * Index + 1] = 0);
      Inc(Index);
    end;
    if Matches then
      Exit(True);
    Inc(Position, 2 * NameLength + 8);
    BodyLength := LittleEndianInt32(ABytes, Position);
    Inc(Position, 4);
    if BodyLength < 0 then
      Exit;
    Inc(Position, BodyLength);
  end;
end;

function ReadBytes(const APath: string): TBytes;
var
  Stream: TFileStream;
begin
  Stream := TFileStream.Create(APath, fmOpenRead or fmShareDenyNone);
  try
    SetLength(Result, Stream.Size);
    if Length(Result) > 0 then
      Stream.ReadBuffer(Result[0], Length(Result));
  finally
    Stream.Free;
  end;
end;

function FileHolds(const APath, AText: string): Boolean;
var
  Bytes: TBytes;
begin
  if not FileExists(APath) then
    Exit(False);
  Bytes := ReadBytes(APath);
  Result := (Length(Bytes) = Length(AText)) and CompareMem(@Bytes[0], @AText[1], Length(AText));
end;

function TextOf(const ABytes: TBytes): string;
var
  Builder: TStringBuilder;
  Index: Integer;
begin
  Builder := TStringBuilder.Create;
  try
    Builder.Append('{ Written by scripts/hooks/prelude-snapshot.pas: compiled JS preludes (Goccia.Snapshot) }'#10);
    Builder.Append('const'#10);
    Builder.Append('  GocciaPreludeSnapshotSize = ' + IntToStr(Length(ABytes)) + ';'#10);
    Builder.Append('  GocciaPreludeSnapshot: array[0..' + IntToStr(Length(ABytes) - 1) + '] of Byte = ('#10'    ');
    for Index := 0 to High(ABytes) do
    begin
      if Index > 0 then
      begin
        Builder.Append(',');
        if Index mod BYTES_PER_LINE = 0 then
          Builder.Append(#10'    ');
      end;
      Builder.Append(IntToStr(ABytes[Index]));
    end;
    Builder.Append(');'#10);
    Result := Builder.ToString;
  finally
    Builder.Free;
  end;
end;

procedure WriteText(const APath, AText: string);
var
  Stream: TFileStream;
begin
  Stream := TFileStream.Create(APath, fmCreate);
  try
    if AText <> '' then
      Stream.WriteBuffer(AText[1], Length(AText));
  finally
    Stream.Free;
  end;
end;

var
  Recorder, Directory, SnapshotPath, ScriptPath, IncludePath, Option, Text: string;
  Required: TStringList;
  Bytes: TBytes;
  Child: TProcess;
  Index: Integer;
  Benchmark: Boolean;
begin
  if ParamCount < 2 then
    Fail('usage: prelude-snapshot.pas <recorder> <directory> [option...]');
  Recorder := ExpandFileName(ParamStr(1));
  {$IFDEF MSWINDOWS}
  if ExtractFileExt(Recorder) = '' then
    Recorder := Recorder + '.exe';
  {$ENDIF}
  Directory := ParamStr(2);
  if not MakeDirectories(Directory) then
    Fail('cannot create ' + Directory);
  Beside := ExcludeTrailingPathDelimiter(ExpandFileName(Directory)) + '-' + IntToStr(GetProcessID);
  SnapshotPath := Beside + '.bin';
  ScriptPath := Beside + '.js';
  IncludePath := Directory + '/' + INCLUDE_NAME;
  RemoveOwnFiles;
  Benchmark := False;
  Required := TStringList.Create;
  Child := TProcess.Create(nil);
  try
    Child.Executable := Recorder;
    for Index := 3 to ParamCount do
    begin
      Option := ParamStr(Index);
      if Copy(Option, 1, Length(REQUIRE_OPTION)) = REQUIRE_OPTION then
        Required.Add(Copy(Option, Length(REQUIRE_OPTION) + 1, MaxInt))
      else if Option = BENCHMARK_OPTION then
        Benchmark := True
      else
        Child.Parameters.Add(Option);
    end;
    Child.Parameters.Add(ScriptPath);
    for Index := 1 to GetEnvironmentVariableCount do
      Child.Environment.Add(GetEnvironmentString(Index));
    Child.Environment.Add('GOCCIA_SNAPSHOT_OUT=' + SnapshotPath);
    Child.Environment.Add('GOCCIA_NO_SNAPSHOT=1');
    if Benchmark then
    begin
      WriteText(ScriptPath, 'import { bench } from "goccia:microbench";'#10'bench("snapshot", () => 0);'#10);
      Child.Parameters.Add('--no-progress');
      { one benchmark, measured as briefly as the settings allow }
      Child.Environment.Add('GOCCIA_BENCH_WARMUP=1');
      Child.Environment.Add('GOCCIA_BENCH_CALIBRATION_MS=1');
      Child.Environment.Add('GOCCIA_BENCH_ROUNDS=1');
    end
    else
      WriteText(ScriptPath, 'const x = 0;'#10);
    Child.Options := [poWaitOnExit];
    Child.Execute;
    if Child.ExitStatus <> 0 then
      Fail(Recorder + ' failed (exit ' + IntToStr(Child.ExitStatus) + ')');
    if not FileExists(SnapshotPath) then
      Fail(Recorder + ' wrote no snapshot');
    Bytes := ReadBytes(SnapshotPath);
    if Length(Bytes) = 0 then
      Fail(Recorder + ' wrote an empty snapshot');
    for Index := 0 to Required.Count - 1 do
      if not SnapshotHasEntry(Bytes, Required[Index]) then
        Fail('the snapshot of ' + Recorder + ' has no ' + Required[Index] + ' entry');
  finally
    Child.Free;
    Required.Free;
    RemoveOwnFiles;
  end;
  Text := TextOf(Bytes);
  { an unchanged include keeps its time, so Goccia.Snapshot does not compile again for it }
  if FileHolds(IncludePath, Text) then
    Exit;
  WriteText(SnapshotPath, Text);
  { Windows replaces no file that is open: a build beside this one that shares the snapshot may have put its own there }
  if not ReplaceFile(SnapshotPath, IncludePath) then
  begin
    DeleteFile(SnapshotPath);
    if not FileHolds(IncludePath, Text) then
      Fail('cannot write ' + IncludePath);
  end;
  WriteLn('Prelude snapshot: ', Length(Bytes), ' bytes in ', IncludePath);
end.
