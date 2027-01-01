unit Goccia.Sandbox;
{ GocciaRunner's sandbox mode (ADR 0122): the host side of prelude/sandbox.js, whose fs, goccia and
  goccia:search modules work on this thread's sandbox context (Goccia.Sandbox.Context). The natives here do the
  file system, glob, search, shell and nested-run work; the prelude validates the arguments, defers the callback
  and promise forms, and shapes the results as GocciaRunner's sandbox extension
  (Goccia.RuntimeExtensions.Sandbox) does.

  While a sandbox is set, the thread's engine reads its modules and data files from the virtual file system
  (Goccia.Modules SetFileReadHook). A nested run's completion value crosses to the calling engine, whose values are
  its own, as text (EncodeSandboxValue, DecodeSandboxValue, whose forms are Goccia.ValueCopy's): what cannot be copied, a
  function or a cycle say, is undefined there. }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$MINFPCONSTPREC 64}
{$POINTERMATH ON}

interface

uses
  Goccia.Sandbox.Context, Goccia.Core;

{ this thread's sandbox (nil: host mode); set before the thread's engine prepares its host }
{ (TGocciaEngine.Sandbox uses InstallSandbox: the thread's engine is the one that gets the context. SetSandbox is for
  the engine that the thread makes next, and refuses while the thread has an engine, which would be the one changed) }
procedure InstallSandbox(Ctx: TGocciaSandboxContext);
procedure SetSandbox(Ctx: TGocciaSandboxContext);
function CurrentSandbox: TGocciaSandboxContext;
function SandboxActive: Boolean;
{ the sandbox host's run (Goccia.Sandbox.Host) whose engine is the current one, nil when it has none; InstallSandbox
  forgets it }
procedure SetSandboxRun(Run: TObject);
function CurrentSandboxRun: TObject;
{ while OnHost, the thread reads the host's files instead of the sandbox's (the command line's own --modules
  manifests, which the host reads before the run) }
procedure SandboxHostReads(OnHost: Boolean);
{ the sb* natives on the host's natives object N }
procedure DefineSandboxNatives(N: TValue);
{ a run's completion value as text another engine decodes, at most Most characters; False with an exception pending
  when it is longer or reading it threw (a getter) }
function EncodeSandboxValue(V: TValue; Most: Int64; var Text: UnicodeString): Boolean;
{ the value Text encodes, made in this thread's engine; False with an exception pending when a limit refused it }
function DecodeSandboxValue(const Text: UnicodeString; out V: TValue): Boolean;
{ whether the run ended at a ceiling the sandbox host set (runScript nesting depth, the child's inherited quota):
  the natives end the run with HostAbort; taken }
function TakeSandboxCeiling: Boolean;
{ An embedder's native ends the run at a ceiling of the host's own (its native memory budget, say), past every handler,
  as the sandbox's own natives do: False with the abort pending, which the native returns; TGocciaSandboxHost reports
  the run as sfkResourceLimit with Msg. }
function SandboxCeiling(const Msg: UnicodeString): Boolean;
{ whether the run ended because a nested run's capability audit could not be delivered (the child raised
  EGocciaCapabilityAuditDeliveryError into this run's runScript or shell call, which ended it with HostAbort): the
  host raises the audit failure for this run too; taken }
function TakeSandboxAuditFailure: Boolean;

implementation

uses
  SysUtils, Math, Goccia.SandboxVirtualFileSystem, Goccia.SandboxGlob, Goccia.SandboxFuzzy, Goccia.SandboxShell, Goccia.Base64,
  Goccia.NativeLimits, Goccia.RegExp.VM, Goccia.Sandbox.FileSystemErrors, Goccia.Sandbox.Search, Goccia.VM, Goccia.Typed,
  Goccia.ObjModel, Goccia.TypedArrays,
  Goccia.Modules, Goccia.EngineFault, Goccia.EngineSwitch, Goccia.CapabilityAudit, Goccia.TextEncoding,
  Goccia.Error.Messages, {$IFDEF GOCCIA_FAULT_INJECTION}Goccia.FaultInjection,{$ENDIF}
  Goccia.ThreadState, Goccia.ValueCopy;

const
  { the largest integer a Number holds exactly }
  MAX_SAFE_INTEGER = 9007199254740991;

threadvar
  { pre-engine: SetSandbox may install the run's context before its engine exists }
  Box: TGocciaSandboxContext;
  { pre-engine: reset by SetSandbox with the context }
  BoxRun: TObject;
  { pre-engine: reset by SetSandbox with the context }
  CeilingHit: Boolean;
  { a nested run's audit delivery failure ended this run (NestedFailure) }
  { pre-engine: reset by SetSandbox with the context }
  AuditFailureHit: Boolean;

{ ---- the virtual file system as the thread's files ---- }

function ReadVirtualFile(const Path: UnicodeString; var B: RawByteString): Boolean;
var Bytes: TBytes;
begin
  B := '';
  Result := False;
  if Box = nil then Exit;
  try
    if not Box.Fs.IsFile(Path) then Exit;
    Bytes := Box.Fs.SnapshotReadAllBytes(Path);
  except
    on E: ESandboxFsError do Exit;
  end;
  SetLength(B, Length(Bytes));
  if Length(Bytes) > 0 then Move(Bytes[0], B[1], Length(Bytes));
  Result := True;
end;

{ when a virtual file was last modified (a module reload's clock: under --deterministic every time is the epoch, so
  nothing reloads) }
function VirtualFileTime(const Path: UnicodeString; out Modified: TDateTime): Boolean;
begin
  Modified := 0;
  Result := False;
  if Box = nil then Exit;
  try
    if not Box.Fs.IsFile(Path) then Exit;
    Modified := Box.Fs.Stat(Path).ModifiedAt;
    Result := True;
  except
    on E: ESandboxFsError do Exit;
  end;
end;

{ the search's native working memory, charged to the heap's ceiling as a SharedArrayBuffer's block is }
function ChargeNativeBytes(const ABytes: Int64; const AReserve: Boolean): Boolean;
begin
  Result := True;
  if not AReserve then
  begin
    HeapExternalAdd(-ABytes);
    Exit;
  end;
  if not HeapReserve(ABytes) then Exit(False);
  HeapExternalAdd(ABytes);
end;

procedure SetSandbox(Ctx: TGocciaSandboxContext);
begin
  if ThreadHasEngine or (EnginesOnThread > 0) then
    raise Exception.Create('This thread has an engine: give an engine its sandbox with TGocciaEngine.Sandbox');
  InstallSandbox(Ctx);
end;

procedure InstallSandbox(Ctx: TGocciaSandboxContext);
begin
  Box := Ctx;
  BoxRun := nil;
  CeilingHit := False;
  AuditFailureHit := False;
  if Ctx <> nil then
  begin
    SetFileReadHook(ReadVirtualFile);
    SetFileTimeHook(VirtualFileTime);
    NativeBytesHook := ChargeNativeBytes;
  end
  else
  begin
    SetFileReadHook(nil);
    SetFileTimeHook(nil);
    NativeBytesHook := nil;
  end;
end;

procedure SandboxHostReads(OnHost: Boolean);
begin
  if Box = nil then Exit;
  if OnHost then
  begin
    SetFileReadHook(nil);
    SetFileTimeHook(nil);
  end
  else
  begin
    SetFileReadHook(ReadVirtualFile);
    SetFileTimeHook(VirtualFileTime);
  end;
end;

function CurrentSandbox: TGocciaSandboxContext;
begin
  Result := Box;
end;

procedure SetSandboxRun(Run: TObject);
begin
  BoxRun := Run;
end;

function CurrentSandboxRun: TObject;
begin
  Result := BoxRun;
end;

function SandboxActive: Boolean;
begin
  Result := Box <> nil;
end;

function TakeSandboxCeiling: Boolean;
begin
  Result := CeilingHit;
  CeilingHit := False;
end;

function TakeSandboxAuditFailure: Boolean;
begin
  Result := AuditFailureHit;
  AuditFailureHit := False;
end;

{ ---- arguments and results ---- }

function ValArg(Args: PValue; Argc, I: Integer): TValue;
begin
  if I <= Argc then Result := Args[I] else Result := VUndefined;
end;

function StrArg(Args: PValue; Argc, I: Integer): UnicodeString;
begin
  if (I <= Argc) and IsString(Args[I]) then Result := StrToUnicode(StrOf(Args[I])) else Result := '';
end;

function BoolArg(Args: PValue; Argc, I: Integer): Boolean;
begin
  Result := (I <= Argc) and (Args[I] = VTrue);
end;

function NumArg(Args: PValue; Argc, I: Integer): Double;
begin
  if (I <= Argc) and IsNumber(Args[I]) then Result := NumOf(Args[I]) else Result := 0;
end;

{ the strings of an array the prelude made (dense, strings only) }
function StrsArg(Args: PValue; Argc, I: Integer): TStringArray;
var A: TValue; E: PValueArray; K, N: Integer;
begin
  Result := nil;
  A := ValArg(Args, Argc, I);
  if not IsObject(A) or (ObjOf(A)^.OKind <> okArray) then Exit;
  E := ObjOf(A)^.Elements;
  if E = nil then Exit;
  N := E^.Len;
  {$IFDEF GOCCIA_FAULT_INJECTION}
  InjectFaultAt('sandbox-strings');
  {$ENDIF}
  SetLength(Result, N);
  for K := 0 to N - 1 do
    if IsString(E^.Data[K]) then Result[K] := StrToUnicode(StrOf(E^.Data[K])) else Result[K] := '';
end;

function NoSandbox: Boolean;
begin
  Result := ThrowTypeError('the sandbox file system is not available');
end;

{ a new array at the top of the root stack }
procedure PushArray(Cap: Integer);
begin
  PushRoot(MkPtr(NewArray(0, Cap)));
end;

{ V appended to the array at root Base }
procedure Append(Base: Integer; V: TValue);
var L: Int64;
begin
  PushRoot(V);
  L := 0;
  LengthOfArrayLike(RootAt(Base), L);
  DefineElemRaw(RootAt(Base), L, RootAt(TempTop - 1));
  PopRoots(1);
end;

{ Append of a heap string of S, which a script's files, paths or output can make as long as it likes: reserved first
  (StrFromUnicodeChecked). Once one is refused Ok is False, its RangeError pending, and the later ones append nothing }
procedure AppendStr(Base: Integer; const S: UnicodeString; var Ok: Boolean);
var V: TValue;
begin
  if not Ok then Exit;
  Ok := StrFromUnicodeChecked(S, V);
  if Ok then Append(Base, V);
end;

{ Name = V on the object at root Base }
procedure SetProp(Base: Integer; const Name: UnicodeString; V: TValue);
var K: PStr;
begin
  PushRoot(V);
  K := AtomOf(Name);
  DefineOwn(RootAt(Base), K, RootAt(TempTop - 1), pfDefault);
  PopRoots(1);
end;

{ Node's error for a failed operation (Goccia.Sandbox.FileSystemErrors): code, errno, path, syscall and dest }
function ThrowFsError(E: ESandboxFsError; const Syscall, Path, Dest: UnicodeString; HasDest: Boolean): Boolean;
var D: TSandboxFileSystemErrorDefinition; Base: Integer; Msg: UnicodeString;
begin
  D := SandboxFileSystemErrorDefinition(E);
  Msg := SandboxFileSystemErrorMessage(D, Syscall, Path, Dest, HasDest);
  { the message quotes the script's paths, which the path and dest properties repeat: reserved first }
  if not ReserveErrorText(Length(Msg), StringBytes(Length(Path)) + Ord(HasDest) * StringBytes(Length(Dest))) then
    Exit(False);
  Base := TempTop;
  PushRoot(MakeError(ErrorProto, Msg));
  SetProp(Base, 'code', StrFromUnicode(D.Code));
  SetProp(Base, 'errno', MkNumber(D.Errno));
  SetProp(Base, 'path', StrFromUnicode(Path));
  SetProp(Base, 'syscall', StrFromUnicode(Syscall));
  if HasDest then SetProp(Base, 'dest', StrFromUnicode(Dest));
  Pending := RootAt(Base);
  PopRoots(1);
  Result := False;
end;

{ an exception a native met that no case above names: its message as an Error }
function ThrowOther(E: Exception): Boolean;
begin
  { a search's work was refused by the run's poll: its error is pending (an abort that ends the run, or a catchable
    memory RangeError), and nothing else is thrown }
  if E is ENativeWorkStopped then Exit(False);
  Result := ThrowError('Error', E.Message);
end;

{ the run ends at a host-set ceiling, past every handler }
function SandboxCeiling(const Msg: UnicodeString): Boolean;
begin
  { the first cause that ended the run stays its cause: an abort already recorded (an audit that could not be
    delivered, a stop) keeps its own classification and message }
  if LimitAbortKind = 0 then CeilingHit := True;
  Result := HostAbort(Msg, True);
end;


{ an ArrayBuffer holding Bytes (the memory limit refuses one too large, with a RangeError), with the realm's own
  ArrayBuffer.prototype: nothing a script did to the global ArrayBuffer is read }
function BufferOf(const Bytes: TBytes; var Res: TValue): Boolean;
var B: PObj; Proto: TValue;
begin
  PushRoot(RealmArrayBufferProto);
  RootShapeFor(RootAt(TempTop - 1));
  if not HeapReserve(BufferBytes(Length(Bytes)), Length(Bytes)) then
  begin
    PopRoots(1);
    Exit(ThrowMemoryLimit);
  end;
  Proto := RootAt(TempTop - 1);
  PopRoots(1);
  B := NewArrayBuffer(Length(Bytes), Proto);
  if Length(Bytes) > 0 then Move(Bytes[0], BufferData(B)^, Length(Bytes));
  Res := MkPtr(B);
  Result := True;
end;

{ data as the bytes a write stores: a string as UTF-8 (an unpaired surrogate as U+FFFD, as the Encoding Standard's
  encoder and TextEncoder write it; the RTL's UTF8Encode drops it), a TypedArray's or DataView's viewed bytes (an out-of-bounds or
  detached TypedArray none; such a DataView throws), and with AllowBuffer an ArrayBuffer whole (sbBytes's copy; a
  script's ArrayBuffer is refused, as Node refuses it) }
function DataBytes(V: TValue; const Method: UnicodeString; AllowBuffer: Boolean; var Bytes: TBytes): Boolean;
var Len: Int64; P: PByte;
begin
  Bytes := nil;
  Result := True;
  if IsString(V) then
  begin
    Bytes := EncodeUTF8WithReplacement(StrToUnicode(StrOf(V)));
    Exit;
  end;
  if AllowBuffer or not IsObject(V) or (ObjOf(V)^.OKind <> okArrayBuffer) then
    case ReadBytesOf(V, P, Len) of
      brRead:
        begin
          SetLength(Bytes, Len);
          if Len > 0 then Move(P^, Bytes[0], Len);
          Exit;
        end;
      brOutOfBounds:
        begin
          if ObjOf(V)^.OKind = okTypedArray then Exit;
          Exit(ThrowTypeError('DataView cannot be used with a detached or out-of-bounds ArrayBuffer'));
        end;
      brNoBytes: ;
    end;
  Result := ThrowTypeError(Method + ' requires string, TypedArray or DataView data');
end;

{ ---- the file system ---- }

{ Path resolved as Node resolves it on Linux and macOS (ADR 0443); a relative one starts at the sandbox's working
  directory, as the shell's and a glob's do }
function AtCwd(const Path: UnicodeString; const Use: TSandboxFsPathUse = puFind): UnicodeString;
begin
  Result := Box.Fs.ResolvePath(Path, Box.Shell.WorkingDirectory, Use);
end;

{ sbRead(path, text): the file's text, or its bytes as an ArrayBuffer }
function SB_Read(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Path: UnicodeString; Bytes: TBytes; Text: UnicodeString;
begin
  if Box = nil then Exit(NoSandbox);
  Path := StrArg(Args, Argc, 1);
  try
    if BoolArg(Args, Argc, 2) then
    begin
      Text := Box.Fs.ReadAllText(AtCwd(Path));
      if not HeapReserve(StringBytes(Length(Text))) then
        Exit(ThrowMemoryLimit);
      Res := StrFromUnicode(Text);
      Exit(True);
    end;
    Bytes := Box.Fs.ReadAllBytes(AtCwd(Path));
  except
    on E: ESandboxFsError do Exit(ThrowFsError(E, 'readFile', Path, '', False));
    on E: Exception do
    begin
      if IsEngineFault(E) or (E is EOutOfMemory) then raise;
      Exit(ThrowOther(E));
    end;
  end;
  Result := BufferOf(Bytes, Res);
end;

{ sbBytes(method, data): a copy of the bytes data holds, as a string or an ArrayBuffer, made when the call is }
function SB_Bytes(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Bytes: TBytes;
begin
  if IsString(ValArg(Args, Argc, 2)) then
  begin
    Res := ValArg(Args, Argc, 2);
    Exit(True);
  end;
  if not DataBytes(ValArg(Args, Argc, 2), StrArg(Args, Argc, 1), False, Bytes) then Exit(False);
  Result := BufferOf(Bytes, Res);
end;

{ sbWrite(path, data, append): data a string or an ArrayBuffer (sbBytes) }
function SB_Write(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Path, Op: UnicodeString; Data: TBytes; Append_: Boolean;
begin
  if Box = nil then Exit(NoSandbox);
  Path := StrArg(Args, Argc, 1);
  Append_ := BoolArg(Args, Argc, 3);
  if Append_ then Op := 'appendFile' else Op := 'writeFile';
  if not DataBytes(ValArg(Args, Argc, 2), 'fs.' + Op, True, Data) then Exit(False);
  Res := VUndefined;
  try
    if Append_ then
      Box.Fs.AppendAllBytes(AtCwd(Path, puWriteFile), Data)
    else
      Box.Fs.WriteAllBytes(AtCwd(Path, puWriteFile), Data);
  except
    on E: ESandboxFsError do Exit(ThrowFsError(E, Op, Path, '', False));
    on E: Exception do
    begin
      if IsEngineFault(E) or (E is EOutOfMemory) then raise;
      Exit(ThrowOther(E));
    end;
  end;
  Result := True;
end;

{ sbMkdir(path, recursive): the first directory a recursive call made, else undefined }
function SB_Mkdir(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Path, First: UnicodeString; Recursive: Boolean;
begin
  if Box = nil then Exit(NoSandbox);
  Path := StrArg(Args, Argc, 1);
  Recursive := BoolArg(Args, Argc, 2);
  try
    First := '';
    if Recursive then First := Box.Fs.MakeDirectoryTree(Path, Box.Shell.WorkingDirectory)
    else Box.Fs.MakeDirectory(AtCwd(Path, puMakeDirectory));
  except
    on E: ESandboxFsError do Exit(ThrowFsError(E, 'mkdir', Path, '', False));
    on E: Exception do
    begin
      if IsEngineFault(E) or (E is EOutOfMemory) then raise;
      Exit(ThrowOther(E));
    end;
  end;
  if First <> '' then Exit(StrFromUnicodeChecked(First, Res));
  Res := VUndefined;
  Result := True;
end;

{ sbReaddir(path): the entries' names }
function SB_Readdir(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Path: UnicodeString; Entries: TSandboxFsStatArray; I, Base: Integer;
  Ok: Boolean;
begin
  if Box = nil then Exit(NoSandbox);
  Path := StrArg(Args, Argc, 1);
  try
    Entries := Box.Fs.List(AtCwd(Path));
  except
    on E: ESandboxFsError do Exit(ThrowFsError(E, 'readdir', Path, '', False));
    on E: Exception do
    begin
      if IsEngineFault(E) or (E is EOutOfMemory) then raise;
      Exit(ThrowOther(E));
    end;
  end;
  Base := TempTop;
  Ok := True;
  PushArray(Length(Entries));
  for I := 0 to High(Entries) do
  begin
    AppendStr(Base, Entries[I].Name, Ok);
    if not Ok then Break;
  end;
  if not Ok then begin PopRoots(TempTop - Base); Exit(False); end;
  Res := RootAt(Base);
  PopRoots(1);
  Result := True;
end;

{ sbStat(path): [path, name, type, size, atimeMs, mtimeMs, ctimeMs, birthtimeMs, isFile, isDirectory] }
function SB_Stat(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Path: UnicodeString; S: TSandboxFsStat; Base: Integer;
  Ok: Boolean;
begin
  if Box = nil then Exit(NoSandbox);
  Path := StrArg(Args, Argc, 1);
  try
    S := Box.Fs.Stat(AtCwd(Path));
  except
    on E: ESandboxFsError do Exit(ThrowFsError(E, 'stat', Path, '', False));
    on E: Exception do
    begin
      if IsEngineFault(E) or (E is EOutOfMemory) then raise;
      Exit(ThrowOther(E));
    end;
  end;
  Base := TempTop;
  Ok := True;
  PushArray(10);
  AppendStr(Base, S.Path, Ok);
  AppendStr(Base, S.Name, Ok);
  AppendStr(Base, SandboxFsKindName(S.Kind), Ok);
  Append(Base, MkNumber(S.Size));
  Append(Base, MkNumber(SandboxDateTimeToUnixMilliseconds(S.AccessedAt)));
  Append(Base, MkNumber(SandboxDateTimeToUnixMilliseconds(S.ModifiedAt)));
  Append(Base, MkNumber(SandboxDateTimeToUnixMilliseconds(S.ChangedAt)));
  Append(Base, MkNumber(SandboxDateTimeToUnixMilliseconds(S.BirthTime)));
  Append(Base, MkBool(S.Kind = nkFile));
  Append(Base, MkBool(S.Kind = nkDirectory));
  if not Ok then begin PopRoots(TempTop - Base); Exit(False); end;
  Res := RootAt(Base);
  PopRoots(1);
  Result := True;
end;

function SB_Exists(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Path: UnicodeString; B: Boolean;
begin
  if Box = nil then Exit(NoSandbox);
  Path := StrArg(Args, Argc, 1);
  try
    B := Box.Fs.Exists(AtCwd(Path));
  except
    { nothing is at a path that does not resolve }
    on E: ESandboxFsNotFound do B := False;
    on E: ESandboxFsNotADirectory do B := False;
    on E: ESandboxFsError do Exit(ThrowFsError(E, 'exists', Path, '', False));
    on E: Exception do
    begin
      if IsEngineFault(E) or (E is EOutOfMemory) then raise;
      Exit(ThrowOther(E));
    end;
  end;
  Res := MkBool(B);
  Result := True;
end;

{ sbRm(path, recursive) }
function SB_Rm(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Path, Target: UnicodeString;
begin
  if Box = nil then Exit(NoSandbox);
  Path := StrArg(Args, Argc, 1);
  try
    if BoolArg(Args, Argc, 2) then
    begin
      Target := AtCwd(Path, puDeleteTree);
      { Node empties a directory that is named by a last '..', and keeps it }
      if SandboxPathLastName(Path) = '..' then Box.Fs.EmptyDirectory(Target)
      else Box.Fs.DeletePath(Target, True);
    end
    else
    begin
      Target := AtCwd(Path);
      if Box.Fs.IsDirectory(Target) then
        raise ESandboxFsNotRecursive.CreateFmt('%s: is a directory', [Target]);
      Box.Fs.DeletePath(Target);
    end;
  except
    on E: ESandboxFsError do Exit(ThrowFsError(E, 'rm', Path, '', False));
    on E: Exception do
    begin
      if IsEngineFault(E) or (E is EOutOfMemory) then raise;
      Exit(ThrowOther(E));
    end;
  end;
  Res := VUndefined;
  Result := True;
end;

{ Linux renames nothing to or from the root or a path that ends in '.' or '..' }
procedure EnsureNamesEntry(const Path: UnicodeString);
var Name: UnicodeString;
begin
  Name := SandboxPathLastName(Path);
  if (Name = '') or (Name = '.') or (Name = '..') then
    raise ESandboxFsBusy.CreateFmt('%s: resource busy', [Path]);
end;

{ sbMove(source, destination, copy): a rename, or a file's copy }
function SB_Move(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Path, Dest, Source, Target: UnicodeString; Copy_: Boolean;
begin
  if Box = nil then Exit(NoSandbox);
  Path := StrArg(Args, Argc, 1);
  Dest := StrArg(Args, Argc, 2);
  Copy_ := BoolArg(Args, Argc, 3);
  try
    Source := AtCwd(Path);
    if Copy_ then
    begin
      { a missing source is refused before the destination is looked at }
      Box.Fs.Stat(Source);
      Box.Fs.CopyPath(Source, AtCwd(Dest, puWriteFile), False);
    end
    else
    begin
      Target := AtCwd(Dest, puMakeDirectory);
      EnsureNamesEntry(Path);
      EnsureNamesEntry(Dest);
      { RenamePath refuses a read-only one as that }
      if SandboxPathHasTrailingSeparator(Dest) and Box.Fs.IsFile(Source) and not Box.Fs.IsReadOnly(Target) then
        raise ESandboxFsNotADirectory.CreateFmt('%s: not a directory', [Target]);
      Box.Fs.RenamePath(Source, Target);
    end;
  except
    on E: ESandboxFsError do
      if Copy_ then Exit(ThrowFsError(E, 'copyFile', Path, Dest, True))
      else Exit(ThrowFsError(E, 'rename', Path, Dest, True));
    on E: Exception do
    begin
      if IsEngineFault(E) or (E is EOutOfMemory) then raise;
      Exit(ThrowOther(E));
    end;
  end;
  Res := VUndefined;
  Result := True;
end;

function SB_Cwd(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  if Box = nil then Exit(NoSandbox);
  Result := StrFromUnicodeChecked(Box.Shell.WorkingDirectory, Res);
end;

{ ---- glob and search ---- }

type
  TProgress = class
    procedure Step;
  end;

{ a step of a glob's or a search's walk: a file or a pattern, charged and polled as native work }
procedure TProgress.Step;
begin
  CheckNativeWork;
end;

var
  Progress: TProgress;

{ the patterns compiled; a refused one is the script's TypeError "<method>: <reason>" }
function CompileGlobs(const Patterns: TStringArray; const Method: UnicodeString;
  var Compiled: TSandboxGlobPatternArray): Boolean;
begin
  Result := True;
  try
    Compiled := CompileSandboxGlobs(Patterns, Progress.Step);
  except
    on E: ESandboxGlobError do Result := ThrowTypeError(Method + ': ' + E.Message);
    on E: Exception do
    begin
      if IsEngineFault(E) or (E is EOutOfMemory) then raise;
      Result := ThrowOther(E);
    end;
  end;
end;

{ sbGlob(method, patterns, excludes, cwd, run): the patterns checked; with run, the matching paths }
function SB_Glob(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Method, Cwd: UnicodeString; Patterns, Excludes: TSandboxGlobPatternArray; Paths: TStringArray;
  I, Base: Integer;
  Ok: Boolean;
begin
  if Box = nil then Exit(NoSandbox);
  Method := StrArg(Args, Argc, 1);
  Cwd := StrArg(Args, Argc, 4);
  if not CompileGlobs(StrsArg(Args, Argc, 2), Method, Patterns) or
     not CompileGlobs(StrsArg(Args, Argc, 3), Method, Excludes) then Exit(False);
  Res := VUndefined;
  if not BoolArg(Args, Argc, 5) then Exit(True);
  try
    Paths := GlobSandbox(Box.Fs, Patterns, Excludes, Box.Fs.Normalize(Cwd, Box.Shell.WorkingDirectory),
      Progress.Step);
  except
    on E: ESandboxFsError do Exit(ThrowFsError(E, 'glob', Cwd, '', False));
    on E: Exception do
    begin
      if IsEngineFault(E) or (E is EOutOfMemory) then raise;
      Exit(ThrowOther(E));
    end;
  end;
  Base := TempTop;
  Ok := True;
  PushArray(Length(Paths));
  for I := 0 to High(Paths) do AppendStr(Base, Paths[I], Ok);
  if not Ok then begin PopRoots(TempTop - Base); Exit(False); end;
  Res := RootAt(Base);
  PopRoots(1);
  Result := True;
end;

{ the files a search looks at (cwd, hasGlob, globs, excludes from argument First on) }
function SearchFiles(Args: PValue; Argc, First: Integer; const Method: UnicodeString;
  var Files: TSandboxSearchFileArray): Boolean;
var Cwd: UnicodeString; Globs, Excludes: TSandboxGlobPatternArray;
begin
  Cwd := StrArg(Args, Argc, First);
  if not CompileGlobs(StrsArg(Args, Argc, First + 2), Method, Globs) or
     not CompileGlobs(StrsArg(Args, Argc, First + 3), Method, Excludes) then Exit(False);
  Result := True;
  try
    Files := SandboxSearchFiles(Box.Fs, Box.Fs.Normalize(Cwd, Box.Shell.WorkingDirectory),
      BoolArg(Args, Argc, First + 1), Globs, Excludes, Progress.Step);
  except
    on E: ESandboxFsError do Result := ThrowFsError(E, 'search', Cwd, '', False);
    on E: Exception do
    begin
      if IsEngineFault(E) or (E is EOutOfMemory) then raise;
      Result := ThrowOther(E);
    end;
  end;
end;

{ sbGrep(pattern, regex, ignoreCase, maxResults, maxBytes, context, cwd, hasGlob, globs, excludes):
  [truncated, [path, line, column, text, before, after]...] }
function SB_Grep(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Opt: TGocciaSandboxGrepOptions; Files: TSandboxSearchFileArray; Found: TGocciaSandboxGrepResult;
  I, J, K, Base, M, L: Integer;
  Ok: Boolean;
begin
  if Box = nil then Exit(NoSandbox);
  Opt := Default(TGocciaSandboxGrepOptions);
  Opt.Pattern := StrArg(Args, Argc, 1);
  Opt.Regex := BoolArg(Args, Argc, 2);
  Opt.IgnoreCase := BoolArg(Args, Argc, 3);
  Opt.MaxResults := Integer(Trunc(NumArg(Args, Argc, 4)));
  Opt.MaxBytes := Trunc(NumArg(Args, Argc, 5));
  Opt.Context := Integer(Trunc(NumArg(Args, Argc, 6)));
  if not SearchFiles(Args, Argc, 7, 'grep', Files) then Exit(False);
  try
    Found := SandboxGrep(Box.Fs, Files, Opt);
  except
    on E: ENativeMemoryLimit do Exit(ThrowMemoryLimit(E.Message));
    on E: ESandboxGrepPatternError do Exit(ThrowError('SyntaxError', E.Message));
    on E: ERegExpStackExhausted do Exit(ThrowError('RangeError', E.Message));
    on E: ERegExpRuntimeError do Exit(ThrowError('Error', E.Message));
    on E: Exception do
    begin
      if IsEngineFault(E) or (E is EOutOfMemory) then raise;
      Exit(ThrowOther(E));
    end;
  end;
  Base := TempTop;
  Ok := True;
  PushArray(Length(Found.Matches) + 1);
  Append(Base, MkBool(Found.Truncated));
  for I := 0 to High(Found.Matches) do
  begin
    M := TempTop;
    PushArray(6);
    AppendStr(M, Found.Matches[I].Path, Ok);
    Append(M, MkNumber(Found.Matches[I].Line));
    Append(M, MkNumber(Found.Matches[I].Column));
    AppendStr(M, Found.Matches[I].Text, Ok);
    for K := 0 to 1 do
    begin
      L := TempTop;
      PushArray(0);
      if K = 0 then
        for J := 0 to High(Found.Matches[I].Before) do AppendStr(L, Found.Matches[I].Before[J], Ok)
      else
        for J := 0 to High(Found.Matches[I].After) do AppendStr(L, Found.Matches[I].After[J], Ok);
      Append(M, RootAt(L));
      PopRoots(1);
    end;
    Append(Base, RootAt(M));
    PopRoots(1);
    { once a string is refused, its RangeError pending, the rest are not made }
    if not Ok then Break;
  end;
  if not Ok then
  begin
    PopRoots(TempTop - Base);
    ReleaseNativeBytes(Found.ReservedBytes);
    Exit(False);
  end;
  Res := RootAt(Base);
  PopRoots(1);
  { the matches' text is script values now }
  ReleaseNativeBytes(Found.ReservedBytes);
  Result := True;
end;

{ sbFuzzy(query, limit, cwd, hasGlob, globs, excludes): [truncated, [path, score, positions]...] }
function SB_Fuzzy(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Query: UnicodeString; Limit: Int64; Files: TSandboxSearchFileArray; Found: TSandboxFuzzyMatchArray;
  Match: TSandboxFuzzyMatch; Count, I, K, Base, M, P: Integer;
  Ok: Boolean;
begin
  if Box = nil then Exit(NoSandbox);
  Query := FoldSandboxFuzzyQuery(StrArg(Args, Argc, 1));
  Limit := Trunc(NumArg(Args, Argc, 2));
  if not SearchFiles(Args, Argc, 3, 'fuzzyFind', Files) then Exit(False);
  SetLength(Found, Length(Files));
  Count := 0;
  for I := 0 to High(Files) do
    if TrySandboxFuzzyMatch(Files[I].Path, Query, Match) then
    begin
      Found[Count] := Match;
      Inc(Count);
    end;
  SetLength(Found, Count);
  SortSandboxFuzzyMatches(Found);
  if Count > Limit then Count := Integer(Limit);
  Base := TempTop;
  Ok := True;
  PushArray(Count + 1);
  Append(Base, MkBool(Length(Found) > Limit));
  for I := 0 to Count - 1 do
  begin
    M := TempTop;
    PushArray(3);
    AppendStr(M, Found[I].Path, Ok);
    Append(M, MkNumber(Found[I].Score));
    P := TempTop;
    PushArray(Length(Found[I].Positions));
    for K := 0 to High(Found[I].Positions) do Append(P, MkNumber(Found[I].Positions[K]));
    Append(M, RootAt(P));
    PopRoots(1);
    Append(Base, RootAt(M));
    PopRoots(1);
    { once a string is refused, its RangeError pending, the rest are not made }
    if not Ok then Break;
  end;
  if not Ok then begin PopRoots(TempTop - Base); Exit(False); end;
  Res := RootAt(Base);
  PopRoots(1);
  Result := True;
end;

{ ---- the shell and nested runs ---- }

{ a nested run the sandbox host refused before it began: a ceiling ends the calling run }
function NestedFailure(E: Exception): Boolean;
begin
  { an exception of the host's own, which the sandbox host gave this engine to carry: its abort is pending }
  if E is EGocciaSandboxHostException then Exit(False);
  { as recursion in one engine: nothing of the nested run was made }
  if E is EGocciaSandboxStackLow then Exit(ThrowError('RangeError', E.Message));
  if (E is EGocciaSandboxNestingLimitExceeded) or (E is ESandboxFsQuotaExceeded) then Exit(SandboxCeiling(E.Message));
  { a guest reaches it with what it hands to the shell and to runScript. A run that there is no memory for has a result
    (TGocciaSandboxHost.ExecuteNested) }
  if E is EOutOfMemory then Exit(SandboxCeiling(SErrorNoMemoryForNestedWork));
  if E is ESandboxFsError then Exit(ThrowError('Error', E.Message));
  { the host's own failure (a capability audit it could not deliver) ends the run too, and stays an audit failure for
    the host that runs this one }
  if (E is EGocciaCapabilityAuditDeliveryError) and (LimitAbortKind = 0) then AuditFailureHit := True;
  Result := HostAbort(E.Message);
end;

{ sbShell(commandLine, hasCwd, cwd, hasEnv, envPairs): [exitCode, stdout, stderr] }
function SB_Shell(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var R: TExecResult; Opt: TSandboxShellExecOptions; Base, Rested: Integer; OutBytes: Int64;
  Ok, Started: Boolean; Command: UnicodeString;
begin
  if Box = nil then Exit(NoSandbox);
  Opt := DefaultSandboxShellExecOptions;
  Started := False;
  try
    if Argc >= 2 then
    begin
      Opt.HasCwd := BoolArg(Args, Argc, 2);
      if Opt.HasCwd then Opt.Cwd := StrArg(Args, Argc, 3);
    end;
    if Argc >= 4 then
    begin
      Opt.HasEnv := BoolArg(Args, Argc, 4);
      if Opt.HasEnv and (Argc >= 5) then Opt.Environment := StrsArg(Args, Argc, 5);
    end;
    Command := StrArg(Args, Argc, 1);
    Started := True;
    { as in SB_RunScript }
    Rested := HeapRestsAt;
    HeapRestsAt := TempTop + 1;
    try
      {$IFDEF GOCCIA_FAULT_INJECTION}
      InjectFaultAt('shell');
      {$ENDIF}
      if Opt.HasCwd or Opt.HasEnv then
        R := Box.Shell.Exec(Command, Opt)
      else
        R := Box.Shell.Exec(Command);
    finally
      HeapRestsAt := Rested;
    end;
  except
    on E: ENativeWorkStopped do Exit(False);
    on E: ENativeMemoryLimit do Exit(ThrowMemoryLimit(E.Message));
    on E: ESandboxShellLimitError do Exit(SandboxCeiling(E.Message));
    on E: Exception do
    begin
      { refused memory before the nested work began is this run's }
      if IsEngineFault(E) or (not Started and (E is EOutOfMemory)) then raise;
      Exit(NestedFailure(E));
    end;
  end;
  if LimitAbortKind <> 0 then Exit(AbortInterrupted);
  OutBytes := (Int64(Length(R.Output)) + Int64(Length(R.ErrorOutput))) * SizeOf(WideChar);
  if (OutBytes > 0) and not HeapReserve(StringBytes(Length(R.Output)) + StringBytes(Length(R.ErrorOutput)) +
     ValueArrayBytes(3) + ObjectCellBytes, OutBytes) then Exit(ThrowMemoryLimit);
  Base := TempTop;
  Ok := True;
  PushArray(3);
  Append(Base, MkNumber(R.ExitCode));
  AppendStr(Base, R.Output, Ok);
  AppendStr(Base, R.ErrorOutput, Ok);
  if not Ok then begin PopRoots(TempTop - Base); Exit(False); end;
  Res := RootAt(Base);
  PopRoots(1);
  Result := True;
end;

function IsDirectoryTargetPath(const Path: UnicodeString): Boolean;
var P: UnicodeString;
begin
  P := NormalizeSandboxPathSeparators(Path);
  Result := (P = '/') or ((P <> '') and (P[Length(P)] = '/'));
end;

{ sbRunScript(path, isolated, includeDiff, diffFormat, copies): copies [kind, a, b]... (0: a parent path a to b,
  '' for the same path; 1: a file b's text at a; 2: base64 b's bytes at a). [ok, exitCode, stdout, stderr,
  result, error, diff, failureKind] }
function SB_RunScript(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Opt: TGocciaSandboxRunOptions; R: TGocciaSandboxRunResult; Copies: TStringArray; C: TGocciaSandboxCopySpec;
  I, Base, Rested: Integer; Kind, A, B: UnicodeString; Bytes: TBytes;
  Ok, Started: Boolean; Value: TValue; Path: UnicodeString;
begin
  if Box = nil then Exit(NoSandbox);
  Started := False;
  if not Assigned(Box.RunScriptCallback) then Exit(ThrowTypeError('runScript is not configured'));
  Opt := DefaultSandboxRunOptions;
  Opt.Isolated := BoolArg(Args, Argc, 2);
  try
    if BoolArg(Args, Argc, 3) then
    begin
      Opt.IncludeDiff := True;
      Opt.Isolated := True;
      if StrArg(Args, Argc, 4) <> '' then Opt.DiffFormat := StrArg(Args, Argc, 4);
    end;
    Copies := StrsArg(Args, Argc, 5);
    I := 0;
    while I + 2 <= High(Copies) do
    begin
      Kind := Copies[I];
      A := Copies[I + 1];
      B := Copies[I + 2];
      Inc(I, 3);
      C := Default(TGocciaSandboxCopySpec);
      if Kind = '0' then
      begin
        C.Kind := sckParentPath;
        C.FromPath := Box.Fs.Normalize(A, Box.Shell.WorkingDirectory);
        C.ToDirectory := IsDirectoryTargetPath(B);
        if B = '' then C.ToPath := C.FromPath else C.ToPath := Box.Fs.Normalize(B, '/');
      end
      else
      begin
        C.Path := Box.Fs.Normalize(A, '/');
        if Kind = '2' then
        begin
          C.Kind := sckBytes;
          if not TryDecodeBase64Standard(B, Bytes) then Exit(ThrowError('Error', 'Invalid base64 data'));
          C.Bytes := Bytes;
        end
        else
        begin
          C.Kind := sckText;
          C.Text := B;
        end;
      end;
      SetLength(Opt.Copies, Length(Opt.Copies) + 1);
      Opt.Copies[High(Opt.Copies)] := C;
      Opt.Isolated := True;
    end;
    Path := Box.Fs.Normalize(StrArg(Args, Argc, 1), Box.Shell.WorkingDirectory);
    Started := True;
    { a built-in that a script called holds no value but its arguments, which are rooted. A host that starts a nested
      run itself, from a callback that another built-in made, gets none of this }
    Rested := HeapRestsAt;
    HeapRestsAt := TempTop + 1;
    try
      R := Box.RunScriptCallback(Box, Path, Opt);
    finally
      HeapRestsAt := Rested;
    end;
  except
    on E: Exception do
    begin
      { refused memory before the nested work began is this run's }
      if IsEngineFault(E) or (not Started and (E is EOutOfMemory)) then raise;
      Exit(NestedFailure(E));
    end;
  end;
  { a callback of the host's in the nested run had this engine reach a limit, so its script ends here }
  if LimitAbortKind <> 0 then Exit(AbortInterrupted);
  Base := TempTop;
  Ok := True;
  PushArray(8);
  Append(Base, MkBool(R.Ok));
  Append(Base, MkNumber(R.ExitCode));
  AppendStr(Base, R.Output, Ok);
  AppendStr(Base, R.ErrorOutput, Ok);
  { the strings the result decodes to are no longer than its text, so room for the text is reserved first }
  if R.HasResultEncoded and Ok then Ok := ReserveStringHeap(Length(R.ResultEncoded));
  Value := VNull;
  if R.HasResultEncoded and Ok then Ok := DecodeSandboxValue(R.ResultEncoded, Value);
  Append(Base, Value);
  if R.ErrorMessage <> '' then AppendStr(Base, R.ErrorMessage, Ok) else Append(Base, VNull);
  if R.DiffRequested then AppendStr(Base, R.Diff, Ok) else Append(Base, VNull);
  AppendStr(Base, SandboxFailureKindName(R.FailureKind), Ok);
  if not Ok then begin PopRoots(TempTop - Base); Exit(False); end;
  Res := RootAt(Base);
  PopRoots(1);
  Result := True;
end;

procedure DefineSandboxNatives(N: TValue);
begin
  PushRoot(N);
  DefineNative(RootAt(TempTop - 1), 'sbRead', SB_Read, 2);
  DefineNative(RootAt(TempTop - 1), 'sbBytes', SB_Bytes, 2);
  DefineNative(RootAt(TempTop - 1), 'sbWrite', SB_Write, 3);
  DefineNative(RootAt(TempTop - 1), 'sbMkdir', SB_Mkdir, 2);
  DefineNative(RootAt(TempTop - 1), 'sbReaddir', SB_Readdir, 1);
  DefineNative(RootAt(TempTop - 1), 'sbStat', SB_Stat, 1);
  DefineNative(RootAt(TempTop - 1), 'sbExists', SB_Exists, 1);
  DefineNative(RootAt(TempTop - 1), 'sbRm', SB_Rm, 2);
  DefineNative(RootAt(TempTop - 1), 'sbMove', SB_Move, 3);
  DefineNative(RootAt(TempTop - 1), 'sbCwd', SB_Cwd, 0);
  DefineNative(RootAt(TempTop - 1), 'sbGlob', SB_Glob, 5);
  DefineNative(RootAt(TempTop - 1), 'sbGrep', SB_Grep, 10);
  DefineNative(RootAt(TempTop - 1), 'sbFuzzy', SB_Fuzzy, 6);
  DefineNative(RootAt(TempTop - 1), 'sbShell', SB_Shell, 5);
  DefineNative(RootAt(TempTop - 1), 'sbRunScript', SB_RunScript, 5);
  PopRoots(1);
end;

{ ---- a run's value across engines (Goccia.ValueCopy) ---- }

function EncodeSandboxValue(V: TValue; Most: Int64; var Text: UnicodeString): Boolean;
var Writer: TValueWriter;
begin
  Writer.Start(Most);
  Result := Writer.Put(V);
  if Result then Text := Writer.Text else Text := '';
end;

function DecodeSandboxValue(const Text: UnicodeString; out V: TValue): Boolean;
var Reader: TValueReader;
begin
  Reader.Start(Text);
  Result := Reader.Get(V);
end;

initialization
  {$I Goccia.Sandbox.ThreadState.inc}
  Progress := TProgress.Create;

finalization
  Progress.Free;

end.
