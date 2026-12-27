program Goccia.ChildProcess.Test;

{$I Goccia.inc}

uses
  {$IFDEF UNIX}
  cthreads,
  BaseUnix,
  {$ENDIF}
  Classes,
  Process,
  SysUtils,

  Goccia.ChildProcess,
  Goccia.ProcessEncoding,
  TestingPascalLibrary,
  TestingPascalLibrary.FileSystem,
  Goccia.TimingUtils;

type
  TChildProcessTests = class(TTestSuite)
  private
    FPath: string;
    procedure TestRunCommandStartsAChildProcess;
    {$IFDEF UNIX}
    procedure TestAChildDoesNotHoldTheParentsLock;
    procedure TestAChildDoesNotHoldAnotherChildsInput;
    procedure TestARunCommandChildDoesNotSeeAParentDescriptor;
    procedure TestOneByOneCloseReachesAboveALoweredLimit;
    procedure TestAChildGetsTheLocalesBytes;
    procedure TestAChildGetsAPathEntryAsUTF8;
    procedure TestAChildGetsTheInheritedBytes;
    procedure TestAChildInheritsTheProcesssEnvironment;
    procedure TestAChildStartsInADirectoryTheLocaleNames;
    procedure TestAProgramTheLocaleNamesStarts;
    procedure TestAChildStartsByNameOrEndsWith127;
    {$ENDIF}
    {$IFDEF DARWIN}
    procedure TestAMacOSChildClosesWhatItListsWithoutTheSweep;
    {$ENDIF}
  protected
    procedure BeforeEach; override;
    procedure AfterEach; override;
  public
    procedure SetupTests; override;
  end;

{$IFDEF UNIX}
const
  // How long a reader may take to see end of file, or the parent to reopen
  // a file, once nothing else holds it.
  DEADLINE_MS = 2500;
  // Run as `Goccia.ChildProcess.Test DESCRIPTOR_STATE_SWITCH n...`, the program
  // prints "n open" or "n closed" for each n instead of running the tests.
  DESCRIPTOR_STATE_SWITCH = '--descriptor-state';

type
  TChildProcessClass = class of TChildProcess;

  { Closes descriptors one by one, as on macOS and the BSDs, where there is no
    close_range. }
  TOneByOneChildProcess = class(TChildProcess)
  protected
    function CloseDescriptorsFrom(const AFirst: LongInt): Boolean; override;
  end;

function TOneByOneChildProcess.CloseDescriptorsFrom(
  const AFirst: LongInt): Boolean;
begin
  Result := False;
end;

{$IFDEF DARWIN}
const
  // The status a TListingOnlyChildProcess child exits with, instead of
  // starting its program, when it would fall back to the one-by-one close.
  SWEEP_EXIT_STATUS = 97;

type
  { Ends the child before exec when CloseDescriptorsFrom cannot close its
    descriptors from the child's own list, so the parent sees which way they
    were closed. }
  TListingOnlyChildProcess = class(TChildProcess)
  protected
    function CloseDescriptorsFrom(const AFirst: LongInt): Boolean; override;
  end;

function TListingOnlyChildProcess.CloseDescriptorsFrom(
  const AFirst: LongInt): Boolean;
begin
  Result := inherited CloseDescriptorsFrom(AFirst);
  if not Result then
    FpExit(SWEEP_EXIT_STATUS);
end;
{$ENDIF}

function StartChild(const AExecutable: string;
  const AArguments: array of string; const AOptions: TProcessOptions;
  const AClass: TChildProcessClass = nil): TChildProcess;
var
  Argument: string;
begin
  if Assigned(AClass) then
    Result := AClass.Create(nil)
  else
    Result := TChildProcess.Create(nil);
  Result.Executable := AExecutable;
  for Argument in AArguments do
    Result.Parameters.Add(Argument);
  Result.Options := AOptions;
  Result.Execute;
end;

{ A cat reading a pipe the parent writes: it stays alive until the parent
  closes its input, so a test controls exactly how long it runs. }
function StartHolder(const AClass: TChildProcessClass = nil): TChildProcess;
begin
  Result := StartChild('/bin/cat', [], [poUsePipes], AClass);
end;

procedure StopHolder(var AHolder: TChildProcess);
begin
  if not Assigned(AHolder) then
    Exit;
  AHolder.CloseInput;
  AHolder.WaitOnExit;
  FreeAndNil(AHolder);
end;

{ Waits until AProcess exits or the deadline passes, and whether it exited. }
function ExitsWithin(const AProcess: TProcess;
  const AMilliseconds: Int64): Boolean;
var
  Started: Int64;
begin
  Started := GetMilliseconds;
  while AProcess.Running and (GetMilliseconds - Started < AMilliseconds) do
    Sleep(5);
  Result := not AProcess.Running;
end;

{ Whether a read of ADescriptor reaches end of file within the deadline. }
function ReachesEndOfFile(const ADescriptor: cint;
  const AMilliseconds: clong): Boolean;
var
  Poll: TPollFd;
  ReadByte: Byte;
begin
  Poll.fd := ADescriptor;
  Poll.events := POLLIN;
  Poll.revents := 0;
  Result := (FpPoll(@Poll, 1, AMilliseconds) = 1) and
    (FpRead(ADescriptor, ReadByte, 1) = 0);
end;

procedure ReportDescriptorStates;
var
  I, Descriptor: Integer;
begin
  for I := 2 to ParamCount do
  begin
    Descriptor := StrToInt(ParamStr(I));
    if FpFcntl(Descriptor, F_GETFD) = -1 then
      WriteLn(Descriptor, ' closed')
    else
      WriteLn(Descriptor, ' open');
  end;
end;
{$ENDIF}

procedure TChildProcessTests.SetupTests;
begin
  Test('RunCommand starts its process as a TChildProcess',
    TestRunCommandStartsAChildProcess);
  {$IFDEF UNIX}
  Test('A child does not hold the flock of a file the parent had open',
    TestAChildDoesNotHoldTheParentsLock);
  Test('A child does not hold the write end of another child''s input',
    TestAChildDoesNotHoldAnotherChildsInput);
  Test('A RunCommand child does not see a descriptor the parent has open',
    TestARunCommandChildDoesNotSeeAParentDescriptor);
  Test('Without close_range, a child closes a descriptor above a lowered limit',
    TestOneByOneCloseReachesAboveALoweredLimit);
  Test('A child gets its parameters as UTF-8 and its environment in the locale''s code page',
    TestAChildGetsTheLocalesBytes);
  Test('A child gets a path entry as UTF-8 and a text entry in the locale''s code page under a Latin-1 locale',
    TestAChildGetsAPathEntryAsUTF8);
  Test('A child gets an inherited entry''s bytes under the C locale, without the left-out ones and with the ' +
    'replaced one''s new value', TestAChildGetsTheInheritedBytes);
  Test('A child inherits the process''s environment', TestAChildInheritsTheProcesssEnvironment);
  Test('A child starts in a directory whose name is not ASCII under a Latin-1 locale, and the process keeps its text',
    TestAChildStartsInADirectoryTheLocaleNames);
  Test('A program whose path is not ASCII starts under a Latin-1 locale, with and without an environment',
    TestAProgramTheLocaleNamesStarts);
  Test('A child finds its program on PATH, ends with 127 without its directory, and a missing program raises',
    TestAChildStartsByNameOrEndsWith127);
  {$ENDIF}
  {$IFDEF DARWIN}
  Test('On macOS, a child closes the descriptors it lists, a high one included, without the one-by-one close',
    TestAMacOSChildClosesWhatItListsWithoutTheSweep);
  {$ENDIF}
end;

procedure TChildProcessTests.BeforeEach;
begin
  FPath := UniqueTempFileName('goccia-child-process-lock-');
end;

procedure TChildProcessTests.AfterEach;
begin
  DeleteFile(FPath);
end;

{ Goccia.FPCSafeSEH starts the compiler through RunCommand, which
  creates DefaultTProcess; this is also the check that runs on Windows. }
procedure TChildProcessTests.TestRunCommandStartsAChildProcess;
begin
  Expect<Boolean>(DefaultTProcess = TChildProcess).ToBe(True);
end;

{$IFDEF UNIX}
{ A TFileStream created with fmCreate holds an exclusive flock. A child that
  inherited its descriptor would keep the lock for as long as it runs after
  the parent closes the file, and the parent's exclusive opens would fail
  with EFCreateError. The forked child does hold it from the fork until it
  closes its descriptors just before exec, so the parent retries until the
  deadline, while the holder is still running. }
procedure TChildProcessTests.TestAChildDoesNotHoldTheParentsLock;
const
  RETRY_INTERVAL_MS = 10;
var
  Held: TFileStream;
  Holder: TChildProcess;
  Started: Int64;
  Reopened: Boolean;
begin
  Holder := nil;
  try
    Held := TFileStream.Create(FPath, fmCreate);
    try
      Holder := StartHolder;
    finally
      Held.Free;
    end;
    Started := GetMilliseconds;
    repeat
      try
        TFileStream.Create(FPath, fmCreate).Free;
        Reopened := True;
      except
        on EFCreateError do
        begin
          Reopened := False;
          Sleep(RETRY_INTERVAL_MS);
        end;
      end;
    until Reopened or (GetMilliseconds - Started > DEADLINE_MS);
    Expect<Boolean>(Reopened).ToBe(True);
    Expect<Boolean>(Holder.Running).ToBe(True);
  finally
    StopHolder(Holder);
  end;
end;

{ cat copies its input until end of file. A child started after it, while the
  parent still holds the write end of cat's input pipe, would hold that end
  too, and cat would see end of file only when that child exits. }
procedure TChildProcessTests.TestAChildDoesNotHoldAnotherChildsInput;
var
  Cat, Holder: TChildProcess;
begin
  Holder := nil;
  Cat := StartChild('/bin/cat', [], [poUsePipes]);
  try
    Holder := StartHolder;
    Cat.CloseInput;
    Expect<Boolean>(ExitsWithin(Cat, DEADLINE_MS)).ToBe(True);
    Expect<Integer>(Cat.ExitStatus).ToBe(0);
    Expect<Boolean>(Holder.Running).ToBe(True);
  finally
    StopHolder(Holder);
    if Cat.Running then
    begin
      Cat.Terminate(1);
      Cat.WaitOnExit;
    end;
    Cat.Free;
  end;
end;

{ The child is this program again, run as DESCRIPTOR_STATE_SWITCH: it
  reports each descriptor it is given as open or closed by fcntl(F_GETFD),
  which no shell's redirection syntax limits. }
procedure TChildProcessTests.TestARunCommandChildDoesNotSeeAParentDescriptor;
var
  Held: TFileStream;
  Descriptor: THandle;
  Output: AnsiString;
begin
  Held := TFileStream.Create(FPath, fmCreate);
  try
    Descriptor := Held.Handle;
    Expect<Boolean>(Descriptor > 2).ToBe(True);
    Expect<Boolean>(RunCommand(ParamStr(0), [DESCRIPTOR_STATE_SWITCH, '1',
      IntToStr(Descriptor)], Output)).ToBe(True);
  finally
    Held.Free;
  end;
  Expect<string>(Trim(string(Output))).ToBe(Format('1 open' + LineEnding + '%d closed',
    [Descriptor]));
end;

{ Lowering the soft descriptor limit leaves a descriptor opened above it open.
  Without close_range, as on macOS and the BSDs, the child must still close
  it: here the write end of a pipe at descriptor 200, under a limit of 64. }
procedure TChildProcessTests.TestOneByOneCloseReachesAboveALoweredLimit;
const
  HIGH_DESCRIPTOR = 200;
  LOWERED_LIMIT = 64;
var
  Ends: TFilDes;
  Saved, Lowered: TRLimit;
  Holder: TChildProcess;
begin
  Holder := nil;
  Expect<Integer>(FpPipe(Ends)).ToBe(0);
  Expect<Integer>(FpDup2(Ends[1], HIGH_DESCRIPTOR)).ToBe(HIGH_DESCRIPTOR);
  FpClose(Ends[1]);
  Expect<Integer>(FpGetRLimit(RLIMIT_NOFILE, @Saved)).ToBe(0);
  try
    Lowered := Saved;
    Lowered.rlim_cur := LOWERED_LIMIT;
    Expect<Integer>(FpSetRLimit(RLIMIT_NOFILE, @Lowered)).ToBe(0);
    try
      Holder := StartHolder(TOneByOneChildProcess);
    finally
      FpSetRLimit(RLIMIT_NOFILE, @Saved);
    end;
    FpClose(HIGH_DESCRIPTOR);
    Expect<Boolean>(ReachesEndOfFile(Ends[0], DEADLINE_MS)).ToBe(True);
    Expect<Boolean>(Holder.Running).ToBe(True);
  finally
    StopHolder(Holder);
    FpClose(HIGH_DESCRIPTOR);
    FpClose(Ends[0]);
  end;
end;

{ The bytes of a parameter and of an environment variable a child gets, in hex
  as od writes them: the child prints "$1" and $GOCCIA_PROBE. }
{ Starts AChild with its output piped and gives back that output, trimmed }
function RunForOutput(const AChild: TChildProcess): string;
var
  Buffer: array[0..255] of Byte;
  Count: LongInt;
  Bytes: RawByteString;
begin
  Bytes := '';
  AChild.Options := [poUsePipes];
  AChild.Execute;
  AChild.CloseInput;
  repeat
    Count := AChild.Output.Read(Buffer, SizeOf(Buffer));
    if Count > 0 then
    begin
      SetLength(Bytes, Length(Bytes) + Count);
      Move(Buffer[0], Bytes[Length(Bytes) - Count + 1], Count);
    end;
  until Count <= 0;
  AChild.WaitOnExit;
  Result := Trim(string(Bytes));
end;

function ChildBytes(const AText: string): string;
var
  Child: TChildProcess;
begin
  Child := TChildProcess.Create(nil);
  try
    Child.Executable := '/bin/sh';
    Child.Parameters.Add('-c');
    Child.Parameters.Add('printf "%s %s" "$1" "$GOCCIA_PROBE" | od -An -tx1 | tr -s '' \n'' ''  ''');
    Child.Parameters.Add('sh');
    Child.Parameters.Add(AText);
    Child.Environment.Add('PATH=/usr/bin:/bin');
    Child.Environment.Add('GOCCIA_PROBE=' + AText);
    Result := RunForOutput(Child);
  finally
    Child.Free;
  end;
end;

{ The strings hold UTF-8 whatever the locale (ADR 0280). The child gets its
  parameters as UTF-8, since a parameter may name a file and a file name is
  UTF-8 in every locale (ADR 0340), and its environment in the locale's bytes,
  as it gets them from a shell in that locale, a character the locale lacks
  as '?'. }
procedure TChildProcessTests.TestAChildGetsTheLocalesBytes;
const
  CP_LATIN1 = 28591;
var
  Saved: TSystemCodePage;
begin
  Saved := LocaleCodePage;
  SetLocaleCodePage(CP_UTF8);
  try
    Expect<string>(ChildBytes('d' + Char($00E9) + Char($20AC))).ToBe(
      '64 c3 a9 e2 82 ac 20 64 c3 a9 e2 82 ac');
  finally
    SetLocaleCodePage(Saved);
  end;
  Saved := LocaleCodePage;
  SetLocaleCodePage(CP_LATIN1);
  try
    Expect<string>(ChildBytes('d' + Char($00E9) + Char($20AC))).ToBe(
      '64 c3 a9 e2 82 ac 20 64 e9 3f');
  finally
    SetLocaleCodePage(Saved);
  end;
  Saved := LocaleCodePage;
  SetLocaleCodePage(CP_ASCII);
  try
    Expect<string>(ChildBytes('d' + Char($00E9))).ToBe('64 c3 a9 20 64 3f');
  finally
    SetLocaleCodePage(Saved);
  end;
end;

{ A path is UTF-8 in every locale (ADR 0340), and a program reads a variable
  that holds one so (EnvironmentHostPath): under a Latin-1 locale the child
  gets the path's UTF-8, and text beside it the locale's bytes. }
procedure TChildProcessTests.TestAChildGetsAPathEntryAsUTF8;
const
  CP_LATIN1 = 28591;
var
  Saved: TSystemCodePage;
  Child: TChildProcess;
  Name: string;
begin
  Name := 'd' + Char($00E9);
  Saved := LocaleCodePage;
  SetLocaleCodePage(CP_LATIN1);
  try
    Child := TChildProcess.Create(nil);
    try
      Child.Executable := '/bin/sh';
      Child.Parameters.Add('-c');
      Child.Parameters.Add('printf "%s %s" "$GOCCIA_PATH" "$GOCCIA_TEXT" | od -An -tx1 | tr -s '' \n'' ''  ''');
      Child.Environment.Add('PATH=/usr/bin:/bin');
      Child.AddEnvironmentPath('GOCCIA_PATH', Name);
      Child.Environment.Add('GOCCIA_TEXT=' + Name);
      Expect<string>(RunForOutput(Child)).ToBe('64 c3 a9 20 64 e9');
      Expect<string>(Child.Environment[1]).ToBe('GOCCIA_PATH=' + Name);
    finally
      Child.Free;
    end;
  finally
    SetLocaleCodePage(Saved);
  end;
end;

type
  { Inherits an environment the test makes, as if the process had been
    started with it }
  TGivenEnvironmentChildProcess = class(TChildProcess)
  public
    procedure Inherit(const AEntries: PPAnsiChar;
      const ALeaveOut: array of string);
  end;

procedure TGivenEnvironmentChildProcess.Inherit(const AEntries: PPAnsiChar;
  const ALeaveOut: array of string);
begin
  InheritEnvironmentFrom(AEntries, ALeaveOut);
end;

{ Under the C locale no character outside ASCII is text, so an inherited
  entry read as text would lose a path's UTF-8 and a Latin-1 byte alike; the
  child gets them as the process was given them. A left-out variable is not
  there, and an entry Environment holds replaces the inherited one. }
procedure TChildProcessTests.TestAChildGetsTheInheritedBytes;
var
  Saved: TSystemCodePage;
  Child: TGivenEnvironmentChildProcess;
  Entries: array[0..4] of RawByteString;
  Pointers: array[0..5] of PAnsiChar;
  I: Integer;
begin
  Entries[0] := 'PATH=/usr/bin:/bin';
  Entries[1] := 'GOCCIA_PROBE=d'#$C3#$A9#$E9;
  Entries[2] := 'GOCCIA_GONE=x';
  Entries[3] := 'GOCCIA_SET=old';
  Entries[4] := 'GOCCIA_KEPT=y';
  for I := 0 to High(Entries) do
    Pointers[I] := PAnsiChar(Entries[I]);
  Pointers[High(Pointers)] := nil;
  Saved := LocaleCodePage;
  SetLocaleCodePage(CP_ASCII);
  try
    Child := TGivenEnvironmentChildProcess.Create(nil);
    try
      Child.Executable := '/bin/sh';
      Child.Parameters.Add('-c');
      Child.Parameters.Add('printf "%s|%s|%s|%s" "$GOCCIA_PROBE" "${GOCCIA_GONE-unset}" "$GOCCIA_SET" ' +
        '"$GOCCIA_KEPT" | od -An -tx1 | tr -s '' \n'' ''  ''');
      Child.Inherit(@Pointers[0], ['GOCCIA_GONE']);
      Child.Environment.Add('GOCCIA_SET=new');
      Expect<string>(RunForOutput(Child)).ToBe(
        '64 c3 a9 e9 7c 75 6e 73 65 74 7c 6e 65 77 7c 79');
    finally
      Child.Free;
    end;
  finally
    SetLocaleCodePage(Saved);
  end;
end;

{ InheritEnvironment takes the entries the process was started with }
procedure TChildProcessTests.TestAChildInheritsTheProcesssEnvironment;
var
  Child: TChildProcess;
begin
  Child := TChildProcess.Create(nil);
  try
    Child.Executable := '/bin/sh';
    Child.Parameters.Add('-c');
    Child.Parameters.Add('printf "%s|%s" "$PATH" "${GOCCIA_ADDED-unset}"');
    Child.InheritEnvironment(['GOCCIA_ADDED']);
    Child.Environment.Add('GOCCIA_ADDED=z');
    Expect<string>(RunForOutput(Child)).ToBe(
      string(EnvironmentVariableBytes('PATH')) + '|z');
  finally
    Child.Free;
  end;
end;

{ Under a Latin-1 locale the directory is still made under the UTF-8 of its
  name (ADR 0340), so the child starts there only when its working directory
  is sent as UTF-8 too; and the conversion is for the child alone, so the
  process still has its text. Sent as Latin-1, the name's last byte would be
  E9, a directory that is not there. }
procedure TChildProcessTests.TestAChildStartsInADirectoryTheLocaleNames;
const
  CP_LATIN1 = 28591;
var
  Saved: TSystemCodePage;
  Parent, Directory, Name: string;
  Child: TChildProcess;
begin
  Name := 'd' + Char($00E9);
  Parent := FPath + '-dir';
  Directory := IncludeTrailingPathDelimiter(Parent) + Name;
  Saved := LocaleCodePage;
  SetLocaleCodePage(CP_LATIN1);
  try
    Expect<Boolean>(ForceDirectories(Directory)).ToBe(True);
    Child := TChildProcess.Create(nil);
    try
      Child.Executable := '/bin/sh';
      Child.CurrentDirectory := Directory;
      Child.Parameters.Add('-c');
      { macOS's od pads its columns with more spaces than GNU's }
      Child.Parameters.Add('basename "$(pwd -P)" | tr -d ''\n'' | od -An -tx1 | tr -s '' \n'' ''  ''');
      Child.Parameters.Add('sh');
      Child.Parameters.Add(Name);
      Child.Environment.Add('PATH=/usr/bin:/bin');
      Child.Environment.Add('GOCCIA_PROBE=' + Name);
      Expect<string>(RunForOutput(Child)).ToBe('64 c3 a9');
      Expect<string>(Child.Executable).ToBe('/bin/sh');
      Expect<string>(Child.CurrentDirectory).ToBe(Directory);
      Expect<string>(Child.Parameters[3]).ToBe(Name);
      Expect<string>(Child.Environment[1]).ToBe('GOCCIA_PROBE=' + Name);
    finally
      Child.Free;
    end;
  finally
    RemoveTempTree(Parent);
    SetLocaleCodePage(Saved);
  end;
end;

{ The program's own path is found as text and exec'd as its UTF-8, through
  execve with an environment and without one alike, under a Latin-1 locale
  as under any other. }
procedure TChildProcessTests.TestAProgramTheLocaleNamesStarts;
const
  CP_LATIN1 = 28591;
var
  Saved: TSystemCodePage;
  Parent, Program_: string;
  Script: TStringList;
  Child: TChildProcess;
  WithEnvironment: Boolean;
begin
  Parent := FPath + '-dir';
  Program_ := IncludeTrailingPathDelimiter(Parent) + 'run-' + Char($00E9);
  Saved := LocaleCodePage;
  SetLocaleCodePage(CP_LATIN1);
  try
    Expect<Boolean>(ForceDirectories(Parent)).ToBe(True);
    Script := TStringList.Create;
    try
      Script.Add('#!/bin/sh');
      Script.Add('printf ran');
      Script.SaveToFile(Program_);
    finally
      Script.Free;
    end;
    Expect<Integer>(FpChmod(Program_, &755)).ToBe(0);
    for WithEnvironment := False to True do
    begin
      Child := TChildProcess.Create(nil);
      try
        Child.Executable := Program_;
        if WithEnvironment then
          Child.Environment.Add('PATH=/usr/bin:/bin');
        Expect<string>(RunForOutput(Child)).ToBe('ran');
        Expect<string>(Child.Executable).ToBe(Program_);
      finally
        Child.Free;
      end;
    end;
  finally
    RemoveTempTree(Parent);
    SetLocaleCodePage(Saved);
  end;
end;

{ TChildProcess starts the program itself in the child: a bare name is found
  on PATH as TProcess finds it, a directory it cannot change to ends the child
  with 127 as TProcess's would, and a program that is nowhere raises before
  the fork }
procedure TChildProcessTests.TestAChildStartsByNameOrEndsWith127;
var
  Child: TChildProcess;
  Raised: Boolean;
begin
  Child := TChildProcess.Create(nil);
  try
    Child.Executable := 'sh';
    Child.Parameters.Add('-c');
    Child.Parameters.Add('printf found');
    Expect<string>(RunForOutput(Child)).ToBe('found');
    Expect<Integer>(Child.ExitStatus).ToBe(0);
  finally
    Child.Free;
  end;
  Child := TChildProcess.Create(nil);
  try
    Child.Executable := '/bin/sh';
    Child.CurrentDirectory := FPath + '-missing';
    Child.Parameters.Add('-c');
    Child.Parameters.Add('printf started');
    Expect<string>(RunForOutput(Child)).ToBe('');
    Expect<Integer>(Child.ExitStatus).ToBe(127);
  finally
    Child.Free;
  end;
  Child := TChildProcess.Create(nil);
  try
    Child.Executable := FPath + '-no-such-program';
    Raised := False;
    try
      Child.Execute;
    except
      on EProcess do
        Raised := True;
    end;
    Expect<Boolean>(Raised).ToBe(True);
  finally
    Child.Free;
  end;
end;
{$ENDIF}

{$IFDEF DARWIN}
{ The one-by-one close tries every number below the descriptor limit, which
  took seconds per child under the limit of 1,048,576 that Bun gives the
  processes it starts. On macOS the child closes the descriptors it lists
  itself as holding instead: here the write end of a pipe at a descriptor far
  above the others, which the child must close for the reader to see end of
  file while the child still runs. TListingOnlyChildProcess ends the child
  with SWEEP_EXIT_STATUS if the list cannot be used. }
procedure TChildProcessTests.TestAMacOSChildClosesWhatItListsWithoutTheSweep;
const
  HIGH_DESCRIPTOR = 5000;
var
  Ends: TFilDes;
  Saved, Raised: TRLimit;
  Holder: TChildProcess;
begin
  Holder := nil;
  Expect<Integer>(FpGetRLimit(RLIMIT_NOFILE, @Saved)).ToBe(0);
  Raised := Saved;
  if QWord(Raised.rlim_cur) <= HIGH_DESCRIPTOR then
    Raised.rlim_cur := HIGH_DESCRIPTOR + 1;
  Expect<Integer>(FpSetRLimit(RLIMIT_NOFILE, @Raised)).ToBe(0);
  try
    Expect<Integer>(FpPipe(Ends)).ToBe(0);
    Expect<Integer>(FpDup2(Ends[1], HIGH_DESCRIPTOR)).ToBe(HIGH_DESCRIPTOR);
    FpClose(Ends[1]);
    try
      Holder := StartHolder(TListingOnlyChildProcess);
      FpClose(HIGH_DESCRIPTOR);
      Expect<Boolean>(ReachesEndOfFile(Ends[0], DEADLINE_MS)).ToBe(True);
      Expect<Boolean>(Holder.Running).ToBe(True);
      Holder.CloseInput;
      Expect<Boolean>(ExitsWithin(Holder, DEADLINE_MS)).ToBe(True);
      Expect<Integer>(Holder.ExitStatus).ToBe(0);
    finally
      StopHolder(Holder);
      FpClose(HIGH_DESCRIPTOR);
      FpClose(Ends[0]);
    end;
  finally
    FpSetRLimit(RLIMIT_NOFILE, @Saved);
  end;
end;
{$ENDIF}

begin
  {$IFDEF UNIX}
  if (ParamCount >= 1) and (ParamStr(1) = DESCRIPTOR_STATE_SWITCH) then
  begin
    ReportDescriptorStates;
    Exit;
  end;
  {$ENDIF}
  TestRunnerProgram.AddSuite(TChildProcessTests.Create('ChildProcess'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
