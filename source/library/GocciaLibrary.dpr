library goccia_1;

{ Free Pascal writes the name above into a Windows library as its file name, and GNU's linker gives it to a program that
  is linked with the library itself. It is the output's name in lwpt.toml, with an underscore for the hyphen that a name
  cannot have: scripts/hooks/finish-library.pas puts the hyphen there. }

{ libgoccia: the engine as a shared library for a program written in any language (docs/build-system.md, Shared
  Library). goccia.interface defines what it exports, and Goccia.LibraryExports.inc, generated from it, has the exported
  functions: each checks and converts its parameters and calls the Do routine below that does its work.

  What holds for every function, here in one place (Guarded):

  - It runs under the engine's floating-point settings and gives the host its own back, whichever way it returns
    (Goccia.FloatingPoint), and a host's callback runs under the host's.
  - No exception leaves the library: each becomes a status and an error. An engine fault, after which the engine's
    memory cannot be trusted, ends the process with its diagnostic as in every application (ADR 0201). What the
    processor refuses, such as a bad memory access, is the program's to handle (LeaveToProgram).
  - A thread without an engine keeps nothing of the library's: neither what the engine's units hold for a thread nor
    what Free Pascal's runtime does. A host's thread can live on without calling the library again, and the library can
    only give its memory back when it is unloaded if no thread holds any.

  goccia_unref, goccia_wake and goccia_stop come from any thread, often and from a language's collector, so they do not
  go through Guarded: they raise nothing, take no memory and use no thread variable. }

{$I Goccia.inc}
{$modeswitch nestedprocvars}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,

  Goccia.Capabilities,
  Goccia.CapabilityAudit,
  Goccia.ConsoleStreams,
  Goccia.Core,
  Goccia.Embed,
  Goccia.EngineFault,
  Goccia.EngineSwitch,
  {$IFDEF GOCCIA_FAULT_INJECTION}Goccia.FaultInjection,{$ENDIF}
  Goccia.Fetch,
  Goccia.FetchTransport,
  Goccia.FloatingPoint,
  Goccia.Handles,
  Goccia.HostEnvironment,
  Goccia.Sandbox,
  Goccia.Sandbox.Context,
  Goccia.Sandbox.Host,
  Goccia.SandboxVirtualFileSystem,
  Goccia.SourcePipeline,
  Goccia.TextEncoding,
  Goccia.ThreadCleanupRegistry,
  Goccia.Version,
  Goccia.VM;

type
  PPWord = ^PWord;
  PPByte = ^PByte;

{$I Goccia.LibraryInterface.inc}

const
  { where an engine fault's diagnostic says that it surfaced }
  FAULT_SITE = '<libgoccia>';
  { engines are found by number, each group of them under a lock of its own (a power of two) }
  ENGINE_GROUPS = 256;

type
  TGocciaConfigObject = class
  public
    Profile: TLangProfile;
    TimeLimitMs, InstructionLimit, MemoryLimit: Int64;
    Capabilities: TGocciaCapabilities;
    { the console writes to the standard streams }
    Console: Boolean;
    Deterministic: Boolean;
    DeterministicSeed: Int64;
    { the script has files in memory, at most so many bytes and files and directories (0: no limit) }
    MemoryFiles: Boolean;
    MaxFileBytes: Int64;
    MaxFileEntries: Int32;
    constructor Create;
  end;

  { a callback that a host sets for an engine, with its data. A call of it holds it too, so one that replaces itself
    is cleaned up once it has returned }
  THostCallback = class
  public
    Code: CodePointer;
    Data: Pointer;
    CleanUp: TGocciaLibraryCleanUp;
    Holds: Integer;
  end;
  THostCallbackKind = (hcConsole, hcAudit, hcRejection, hcFault);

  { an engine as the host has it: its number is its values' (Goccia.Handles), which every goccia_value holds too }
  TGocciaEngineObject = class
  public
    Number: Int64;
    Thread: TThreadID;
    Engine: TGocciaEngine;
    { the same object: Values holds it, also after the engine has ended }
    Values: IGocciaValues;
    Table: TGocciaValues;
    Wake: IGocciaWakeHandle;
    { the call goccia_stop can end, under the group's lock }
    Stop: IGocciaAbortHandle;
    Ticket: UInt64;
    ConsoleOn: Boolean;
    { the files in memory, or nil, and the clock that stamps them when the engine is deterministic }
    Files: TGocciaSandboxHost;
    FilesClock: TSandboxFsClock;
    { a function of the host's answers fetch }
    AnswersFetch: Boolean;
    { hcFault under the group's lock }
    Callbacks: array[THostCallbackKind] of THostCallback;
    { the group's next engine }
    Next: TGocciaEngineObject;
    destructor Destroy; override;
    procedure WriteLine(const AMethod, ALine: UnicodeString);
    procedure Audit(const AEvent: TGocciaCapabilityAuditEvent);
    procedure Rejected(const AReason: TGocciaHandle);
    { the engine of what a script started with runScript }
    procedure ConfigureNestedRun(const ARun: TGocciaSandboxRun);
  end;

  { fetch in a nested run of an engine whose requests the host answers. Its function belongs to that engine, which waits
    for the nested run, and a request that went over the network instead would pass the host by }
  TRefusedFetch = class(TInterfacedObject, IGocciaFetchTransport)
  public
    procedure Fetch(const ARequest: TGocciaFetchTransportRequest; const AResponder: IGocciaFetchResponder);
  end;

  { what NewFunction's data is }
  THostFunction = record
    Engine: TGocciaEngineObject;
    Callback: TGocciaLibraryFunction;
    Data: Pointer;
    CleanUp: TGocciaLibraryCleanUp;
  end;
  PHostFunction = ^THostFunction;

  { goccia_error: one block of the system's memory, the texts behind it }
  TErrorText = record
    Text: PAnsiChar;
    Length: PtrUInt;
  end;
  TGocciaErrorTexts = (etName, etMessage, etStack, etFile, etFeature);
  TGocciaErrorTextValues = array[TGocciaErrorTexts] of UnicodeString;
  TErrorRecord = record
    Status: TGocciaLibraryStatus;
    Line, Column: Int32;
    { of a refusal by goccia_charge_host_memory that counts once a script gets it (TGocciaValues.ChargeHostMemory) }
    Refusal: THeapRefusal;
    { held by the error }
    Value: TGocciaHandle;
    Texts: array[TGocciaErrorTexts] of TErrorText;
  end;
  PErrorRecord = ^TErrorRecord;
  PPErrorRecord = ^PErrorRecord;

  { a call that fails with a status of the library's own }
  ELibraryFailure = class(Exception)
  public
    Status: TGocciaLibraryStatus;
    Texts: TGocciaErrorTextValues;
    Line, Column: Integer;
    { held by the exception }
    Thrown: TGocciaHandle;
    constructor Create(const AStatus: TGocciaLibraryStatus; const AMessage: UnicodeString);
    destructor Destroy; override;
  end;

  { a status with an error that is made already: what a host's callback returned, which ends the script and is returned
    from the call that ran it, or a refused charge }
  ECallbackFailure = class(EGocciaHostStop)
  public
    Status: TGocciaLibraryStatus;
    { the callback's error, the exception's until TakeError }
    Error: PErrorRecord;
    constructor Create(const AStatus: TGocciaLibraryStatus; const AError: PErrorRecord);
    destructor Destroy; override;
  end;

  TGuardedCall = procedure is nested;

var
  Engines: array[0..ENGINE_GROUPS - 1] of TGocciaEngineObject;
  EngineLocks: array[0..ENGINE_GROUPS - 1] of TRTLCriticalSection;
  VersionText: RawByteString;
  { the library's own reference to itself, from the first engine to goccia_shutdown, under HoldLock }
  HoldLock: TRTLCriticalSection;
  OwnHandle: Pointer = nil;

threadvar
  { the engine this thread used last, or nil }
  ThreadEngine: TGocciaEngineObject;
  { the host's settings around the innermost call into the library, CallDepth of them: 0 on the library's own threads }
  HostSettings: TGocciaFloatingPointState;
  CallDepth: Integer;

{ ---- the system's memory, which a host's thread can free without the runtime keeping anything for it ---- }

{$IFDEF MSWINDOWS}
function GetProcessHeap: THandle; stdcall; external 'kernel32';
function HeapAlloc(AHeap: THandle; AFlags: UInt32; ASize: PtrUInt): Pointer; stdcall; external 'kernel32';
function HeapFree(AHeap: THandle; AFlags: UInt32; AMemory: Pointer): LongBool; stdcall; external 'kernel32';

function SystemAllocate(const ASize: PtrUInt): Pointer;
begin
  Result := HeapAlloc(GetProcessHeap, 0, ASize);
end;

procedure SystemFree(const AMemory: Pointer);
begin
  if AMemory <> nil then
    HeapFree(GetProcessHeap, 0, AMemory);
end;
{$ELSE}
function SystemAllocate(ASize: PtrUInt): Pointer; cdecl; external 'c' name 'malloc';
procedure SystemFree(AMemory: Pointer); cdecl; external 'c' name 'free';
{$ENDIF}

{ ---- the library's hold on itself ----

  An engine can leave threads behind that wait for the next one or for the network, and goccia_shutdown ends them. A
  host that unloads the library without it would take their code away under them, so the library holds itself in memory
  until then: the host's unloading only gives up its own hold. }

{$IFDEF MSWINDOWS}
const
  GET_MODULE_HANDLE_EX_FLAG_FROM_ADDRESS = 4;

function GetModuleHandleExW(AFlags: UInt32; AAddress: Pointer; out AModule: Pointer): LongBool; stdcall;
  external 'kernel32';
function FreeLibrary(AModule: Pointer): LongBool; stdcall; external 'kernel32';

{ nil when the system does not give it }
function OpenOwnLibrary: Pointer;
begin
  if not GetModuleHandleExW(GET_MODULE_HANDLE_EX_FLAG_FROM_ADDRESS, @EngineLocks, Result) then
    Result := nil;
end;

procedure CloseOwnLibrary(const AHandle: Pointer);
begin
  FreeLibrary(AHandle);
end;
{$ELSE}
type
  { Dl_info }
  TAddressInfo = record
    FileName: PAnsiChar;
    FileBase: Pointer;
    SymbolName: PAnsiChar;
    SymbolAddress: Pointer;
  end;

const
  SYSTEM_LOADER = {$IFDEF DARWIN}'c'{$ELSE}'dl'{$ENDIF};
  RTLD_LAZY = 1;
  { only a library that is loaded already }
  RTLD_NOLOAD = {$IFDEF DARWIN}$10{$ELSE}4{$ENDIF};

function dladdr(AAddress: Pointer; out AInfo: TAddressInfo): Int32; cdecl; external SYSTEM_LOADER;
function dlopen(AFileName: PAnsiChar; AMode: Int32): Pointer; cdecl; external SYSTEM_LOADER;
function dlclose(AHandle: Pointer): Int32; cdecl; external SYSTEM_LOADER;

{ nil when the system does not give it }
function OpenOwnLibrary: Pointer;
var
  Info: TAddressInfo;
begin
  Result := nil;
  if dladdr(@EngineLocks, Info) <> 0 then
    Result := dlopen(Info.FileName, RTLD_LAZY or RTLD_NOLOAD);
end;

procedure CloseOwnLibrary(const AHandle: Pointer);
begin
  dlclose(AHandle);
end;
{$ENDIF}

{ ---- faults of the processor's ---- }

{$IFDEF MSWINDOWS}
{ On Unix such a fault is a signal, and the library handles none. On Windows it is an exception that passes every frame of
  the thread's, and Free Pascal's runtime asks ExceptObjProc for an object of it wherever Pascal code has a handler. With
  this function there is none, so the runtime passes the fault on to the frames of the program's. }

type
  TFaultPointers = record
    { the EXCEPTION_RECORD, which begins with the exception's code, and the CONTEXT }
    ExceptionRecord: PUInt32;
    Context: Pointer;
  end;

function UnhandledExceptionFilter(var APointers: TFaultPointers): Int32; stdcall; external 'kernel32';
procedure RtlCaptureContext(AContext: Pointer); stdcall; external 'kernel32';
function GetCurrentProcess: THandle; stdcall; external 'kernel32';
function TerminateProcess(AProcess: THandle; AExitCode: UInt32): LongBool; stdcall; external 'kernel32';

const
  CONTEXT_ALIGNMENT = 16;
  { of a CONTEXT, 1232 bytes on x64 }
  CONTEXT_ROOM = 4096;

var
  FaultContext: array[0..CONTEXT_ROOM - 1] of Byte;

{ On a thread of the library's own no frame is the program's, and the runtime's outermost handler would print an error of
  its own and run the program's exit code. So this does what the system does with an exception that nobody handles: the
  program's unhandled exception filter gets it, and the process ends with its code. }
function LeaveToProgram(ACode: Int32; ARecord: Pointer): TObject;
var
  Pointers: TFaultPointers;
begin
  Result := nil;
  if CallDepth > 0 then
    Exit;
  Pointers.ExceptionRecord := ARecord;
  Pointers.Context := Align(@FaultContext[0], CONTEXT_ALIGNMENT);
  RtlCaptureContext(Pointers.Context);
  UnhandledExceptionFilter(Pointers);
  TerminateProcess(GetCurrentProcess, Pointers.ExceptionRecord^);
end;
{$ENDIF}

{ ---- the engines by number ---- }

function GroupOf(const ANumber: UInt64): Integer; inline;
begin
  Result := ANumber and (ENGINE_GROUPS - 1);
end;

{ under the group's lock }
function FindEngine(const ANumber: UInt64): TGocciaEngineObject;
begin
  Result := Engines[GroupOf(ANumber)];
  while (Result <> nil) and (UInt64(Result.Number) <> ANumber) do
    Result := Result.Next;
end;

{ lets go of a value from any thread: False when it was let go of before }
function ReleaseValue(const AValue: TGocciaHandle): Boolean;
var
  Group: Integer;
  Engine: TGocciaEngineObject;
begin
  Result := True;
  if not AValue.IsSet then
    Exit;
  Group := GroupOf(AValue.EngineNumber);
  EnterCriticalSection(EngineLocks[Group]);
  Engine := FindEngine(AValue.EngineNumber);
  if Engine <> nil then
    Result := Engine.Table.TryRelease(AValue, Engine.Thread = GetCurrentThreadId);
  LeaveCriticalSection(EngineLocks[Group]);
end;

procedure AddEngine(const AEngine: TGocciaEngineObject);
var
  Group: Integer;
begin
  Group := GroupOf(AEngine.Number);
  { a shutdown at the same time finds the engine, or comes before it }
  EnterCriticalSection(HoldLock);
  if OwnHandle = nil then
    OwnHandle := OpenOwnLibrary;
  EnterCriticalSection(EngineLocks[Group]);
  AEngine.Next := Engines[Group];
  Engines[Group] := AEngine;
  LeaveCriticalSection(EngineLocks[Group]);
  LeaveCriticalSection(HoldLock);
end;

procedure RemoveEngine(const AEngine: TGocciaEngineObject);
var
  Group: Integer;
  Link: ^TGocciaEngineObject;
begin
  Group := GroupOf(AEngine.Number);
  EnterCriticalSection(EngineLocks[Group]);
  Link := @Engines[Group];
  while Link^ <> AEngine do
    Link := @Link^.Next;
  Link^ := AEngine.Next;
  LeaveCriticalSection(EngineLocks[Group]);
end;

destructor TGocciaEngineObject.Destroy;
begin
  { in this order: the clean-ups that the engine's end runs can still let go of values and use the files }
  Engine.Free;
  Files.Free;
  FilesClock.Free;
  inherited Destroy;
end;

constructor TGocciaConfigObject.Create;
begin
  inherited Create;
  Profile := RecommendedProfile;
end;

{ ---- failures ---- }

constructor ELibraryFailure.Create(const AStatus: TGocciaLibraryStatus; const AMessage: UnicodeString);
begin
  inherited Create(string(AMessage));
  Status := AStatus;
  Texts[etMessage] := AMessage;
end;

destructor ELibraryFailure.Destroy;
begin
  ReleaseValue(Thrown);
  inherited Destroy;
end;

procedure FreeError(const AError: PErrorRecord);
begin
  if AError = nil then
    Exit;
  ReleaseValue(AError^.Value);
  SystemFree(AError);
end;

constructor ECallbackFailure.Create(const AStatus: TGocciaLibraryStatus; const AError: PErrorRecord);
begin
  inherited Create('A callback of the host''s returned status ' + IntToStr(AStatus));
  Status := AStatus;
  Error := AError;
end;

destructor ECallbackFailure.Destroy;
begin
  FreeError(Error);
  inherited Destroy;
end;

{ takes AValue's hold; nil when there is no memory }
function NewError(const AStatus: TGocciaLibraryStatus; const ATexts: TGocciaErrorTextValues;
  const ALine, AColumn: Integer; const AValue: TGocciaHandle): PErrorRecord;
var
  Size: PtrUInt;
  Text: PAnsiChar;
  Texts: TGocciaErrorTextValues;
  I: TGocciaErrorTexts;
begin
  Texts := ATexts;
  { no error object: the engine says "Error" }
  if ((AStatus >= GOCCIA_TIMEOUT) and (AStatus <= GOCCIA_STOPPED)) or (AStatus = GOCCIA_SANDBOX_LIMIT) then
    Texts[etName] := '';
  Size := SizeOf(TErrorRecord);
  for I := Low(TGocciaErrorTexts) to High(TGocciaErrorTexts) do
    Inc(Size, UTF8CharsLength(PWideChar(Texts[I]), Length(Texts[I])) + 1);
  Result := SystemAllocate(Size);
  if Result = nil then
  begin
    ReleaseValue(AValue);
    Exit;
  end;
  Result^.Status := AStatus;
  Result^.Line := ALine;
  Result^.Column := AColumn;
  Result^.Refusal := Default(THeapRefusal);
  Result^.Value := AValue;
  Text := PAnsiChar(Result) + SizeOf(TErrorRecord);
  for I := Low(TGocciaErrorTexts) to High(TGocciaErrorTexts) do
  begin
    Result^.Texts[I].Text := Text;
    Result^.Texts[I].Length := WriteUTF8Chars(PWideChar(Texts[I]), Length(Texts[I]), PByte(Text));
    Inc(Text, Result^.Texts[I].Length);
    Text^ := #0;
    Inc(Text);
  end;
end;

{ the error of an exception that is not the script's }
function NewExceptionError(const AStatus: TGocciaLibraryStatus; const AException: Exception): PErrorRecord;
var
  Texts: TGocciaErrorTextValues;
begin
  Texts := Default(TGocciaErrorTextValues);
  if AException is EStackWithoutEnd then
    Texts[etMessage] := StackWithoutEndText
  else
    Texts[etMessage] := UnicodeString(AException.ClassName + ': ' + AException.Message);
  Result := NewError(AStatus, Texts, 0, 0, Default(TGocciaHandle));
end;

{ the engine makes a stop of whatever else ends a script past its handlers: a limit of the sandbox's, or an error of its
  own that it met beside the script. For the program a stop is its goccia_stop only }
function StatusOfAbort(const AStatus: TGocciaLibraryStatus; const ASandboxLimit: Boolean;
  const AMessage: UnicodeString): TGocciaLibraryStatus;
begin
  if AStatus <> GOCCIA_STOPPED then
    Result := AStatus
  else if ASandboxLimit then
    Result := GOCCIA_SANDBOX_LIMIT
  else if AMessage = SHostRunCancelled then
    Result := GOCCIA_STOPPED
  else
    Result := GOCCIA_REFUSED;
end;

{ the status of an exception, set before anything can fail for want of memory, and its error when the caller wants one }
procedure Failed(const AException: Exception; const AError: PGocciaLibraryError; var AStatus: TGocciaLibraryStatus);
var
  Failure: ELibraryFailure;
  Script: EGocciaValueError;
  Texts: TGocciaErrorTextValues;
begin
  if AException is ECallbackFailure then
  begin
    AStatus := ECallbackFailure(AException).Status;
    if AError <> nil then
    begin
      { the callback can return another status than its error has }
      if ECallbackFailure(AException).Error <> nil then
        ECallbackFailure(AException).Error^.Status := AStatus;
      AError^ := ECallbackFailure(AException).Error;
      ECallbackFailure(AException).Error := nil;
    end;
    Exit;
  end;
  if AException is EGocciaValueError then
  begin
    Script := EGocciaValueError(AException);
    AStatus := StatusOfAbort(Ord(Script.Status), Script.SandboxLimit, Script.ErrorText);
    if AError <> nil then
    begin
      Texts[etName] := Script.ErrorName;
      Texts[etMessage] := Script.ErrorText;
      Texts[etStack] := Script.Stack;
      Texts[etFile] := Script.FileName;
      Texts[etFeature] := Script.ErrorFeature;
      AError^ := NewError(AStatus, Texts, Script.Line, Script.Column, Script.TakeThrown);
    end;
    Exit;
  end;
  if AException is ELibraryFailure then
  begin
    Failure := ELibraryFailure(AException);
    AStatus := Failure.Status;
    if AError <> nil then
    begin
      AError^ := NewError(AStatus, Failure.Texts, Failure.Line, Failure.Column, Failure.Thrown);
      Failure.Thrown := Default(TGocciaHandle);
    end;
    Exit;
  end;
  if AException is EOutOfMemory then
    AStatus := GOCCIA_OUT_OF_MEMORY
  else
    AStatus := GOCCIA_REFUSED;
  if AError <> nil then
    AError^ := NewExceptionError(AStatus, AException);
end;

{ Gives back all that the engine's units and Free Pascal's runtime keep for the calling thread, which has no engine.
  Detaching does not finalize thread variables, so the units let go of theirs first. The variables' own place, 84 KiB on
  Linux x64, is the run-time library's and stays until the thread ends. It is the end of the thread's outermost call. }
procedure ReleaseThread;
var
  Cleaned: Boolean;
begin
  Cleaned := False;
  try
    {$IFDEF GOCCIA_FAULT_INJECTION}
    InjectFaultAt('thread-cleanup');
    {$ENDIF}
    RunThreadvarCleanups;
    Cleaned := True;
  except
    on E: Exception do
    begin
      if IsEngineFault(E) then
        AbortOnEngineFault(FAULT_SITE, E);
      { what the thread still holds stays until it ends }
    end;
  end;
  Dec(CallDepth);
  if Cleaned then
    DetachThread;
end;

{ every exported function that returns a status, but the three for any thread }
function Guarded(const ACall: TGuardedCall; const AError: PGocciaLibraryError): TGocciaLibraryStatus;
var
  Host, Outer: TGocciaFloatingPointState;
begin
  EnterGocciaFloatingPointScope(Host);
  Outer := HostSettings;
  HostSettings := Host;
  Inc(CallDepth);
  if AError <> nil then
    AError^ := nil;
  Result := GOCCIA_OK;
  try
    ACall;
  except
    on E: Exception do
    begin
      if IsEngineFault(E) then
        AbortOnEngineFault(FAULT_SITE, E);
      try
        Failed(E, AError, Result);
      except
        { no memory to say more: the status is there, and *error stays NULL }
        on Another: Exception do
          if IsEngineFault(Another) then
            AbortOnEngineFault(FAULT_SITE, Another);
      end;
    end;
  end;
  { a clean-up of the thread's can still meet a fault, whose callbacks run under the host's settings }
  if (CallDepth = 1) and (EnginesOnThread = 0) then
    ReleaseThread
  else
  begin
    HostSettings := Outer;
    Dec(CallDepth);
  end;
  LeaveGocciaFloatingPointScope(Host);
end;

{ ---- parameters and results ---- }

procedure Invalid(const AName, AProblem: UnicodeString);
begin
  raise ELibraryFailure.Create(GOCCIA_INVALID_ARGUMENT, '`' + AName + '` ' + AProblem);
end;

procedure NeedPointer(const APointer: Pointer; const AName: UnicodeString);
begin
  if APointer = nil then
    Invalid(AName, 'is NULL');
end;

procedure ClearResult(const AResult: Pointer; const ASize: PtrUInt);
begin
  if AResult <> nil then
    FillChar(AResult^, ASize, 0);
end;

function TakeBoolean(const AValue: Int32): Boolean;
begin
  Result := AValue <> 0;
end;

function TakeNumber(const AValue, ALowest, AHighest: Int32; const AName: UnicodeString): Int32;
begin
  if (AValue < ALowest) or (AValue > AHighest) then
    Invalid(AName, 'has no meaning for ' + IntToStr(AValue));
  Result := AValue;
end;

function TakeText(const AText: PAnsiChar; ALength: PtrUInt; const AName: UnicodeString): UnicodeString;
var
  Bytes: TBytes;
  I, Problem: Integer;
begin
  if (AText = nil) and (ALength > 0) then
    Invalid(AName, 'is NULL');
  if ALength = High(PtrUInt) then
    ALength := StrLen(AText);
  if ALength > PtrUInt(MAX_TEXT_LENGTH) * UTF8_BYTES_PER_CODE_UNIT then
    Invalid(AName, 'is longer than a string can be');
  { most of it is ASCII }
  I := 0;
  if ALength <= MAX_TEXT_LENGTH then
  begin
    SetLength(Result, ALength);
    while (I < Integer(ALength)) and (AText[I] < #$80) do
    begin
      PWideChar(Pointer(Result))[I] := WideChar(AText[I]);
      Inc(I);
    end;
  end;
  if PtrUInt(I) = ALength then
    Exit;
  SetLength(Bytes, ALength);
  Move(AText^, Bytes[0], ALength);
  if not TryDecodeUTF8(Bytes, Result, Problem) then
    Invalid(AName, 'is not valid UTF-8 from byte ' + IntToStr(Problem));
  if Length(Result) > MAX_TEXT_LENGTH then
    Invalid(AName, 'is longer than a string can be');
end;

function TakeCodeUnits(const AText: PWord; const ALength: PtrUInt; const AName: UnicodeString): UnicodeString;
begin
  if (AText = nil) and (ALength > 0) then
    Invalid(AName, 'is NULL');
  if ALength > MAX_TEXT_LENGTH then
    Invalid(AName, 'is longer than a string can be');
  SetString(Result, PWideChar(AText), ALength);
end;

function TakeBytes(const ABytes: PByte; const ALength: PtrUInt; const AName: UnicodeString): TBytes;
begin
  if (ABytes = nil) and (ALength > 0) then
    Invalid(AName, 'is NULL');
  if ALength > High(Integer) then
    Invalid(AName, 'has more bytes than the engine can take');
  SetLength(Result, ALength);
  if ALength > 0 then
    Move(ABytes^, Result[0], ALength);
end;

type
  TValueList = array[0..MaxInt div SizeOf(TGocciaLibraryValue) - 1] of TGocciaLibraryValue;
  PValueList = ^TValueList;

function TakeValues(const AValues: PGocciaLibraryValue; const ACount: PtrUInt; const AName: UnicodeString): PValueList;
begin
  if (AValues = nil) and (ACount > 0) then
    Invalid(AName, 'is NULL');
  if ACount > High(TValueList) then
    Invalid(AName, 'has too many values');
  Result := PValueList(AValues);
end;

{ a value nobody asked for is let go of }
procedure GiveWanted(const AResult: PGocciaLibraryValue; const AValue: TGocciaLibraryValue);
begin
  if AResult <> nil then
    AResult^ := AValue
  else
    ReleaseValue(AValue);
end;

function NewText(const ASize: PtrUInt): Pointer;
begin
  Result := SystemAllocate(ASize);
  if Result = nil then
    raise ELibraryFailure.Create(GOCCIA_OUT_OF_MEMORY, 'No memory for a result of ' + IntToStr(Int64(ASize)) + ' bytes');
end;

{ a program can do without the length }
procedure GiveText(const AResult: PPAnsiChar; const ALength: PPtrUInt; const AText: UnicodeString);
var
  Size: PtrUInt;
begin
  Size := UTF8CharsLength(PWideChar(AText), Length(AText));
  AResult^ := NewText(Size + 1);
  WriteUTF8Chars(PWideChar(AText), Length(AText), PByte(AResult^));
  AResult^[Size] := #0;
  if ALength <> nil then
    ALength^ := Size;
end;

{ no text is NULL, not "" }
procedure GiveTextOrNull(const AResult: PPAnsiChar; const ALength: PPtrUInt; const AText: UnicodeString);
begin
  if AText <> '' then
    GiveText(AResult, ALength, AText)
  else
  begin
    AResult^ := nil;
    if ALength <> nil then
      ALength^ := 0;
  end;
end;

procedure GiveBytes(const AResult: PPByte; const ALength: PPtrUInt; const ABytes: TBytes);
begin
  { no bytes are a pointer to free too }
  AResult^ := NewText(Length(ABytes) + 1);
  if Length(ABytes) > 0 then
    Move(ABytes[0], AResult^^, Length(ABytes));
  ALength^ := Length(ABytes);
end;

procedure GiveCodeUnits(const AResult: PPWord; const ALength: PPtrUInt; const AText: UnicodeString);
begin
  { the string's own NUL goes along }
  AResult^ := NewText((PtrUInt(Length(AText)) + 1) * SizeOf(WideChar));
  Move(PWideChar(AText)^, AResult^^, (PtrUInt(Length(AText)) + 1) * SizeOf(WideChar));
  ALength^ := Length(AText);
end;

{ the calling thread's engine of that number }
function EngineOf(const ANumber: UInt64): TGocciaEngineObject;
var
  Group: Integer;
  Here: Boolean;
begin
  Result := ThreadEngine;
  if (Result <> nil) and (UInt64(Result.Number) = ANumber) then
    Exit;
  Group := GroupOf(ANumber);
  EnterCriticalSection(EngineLocks[Group]);
  Result := FindEngine(ANumber);
  { another thread's can be freed as soon as the lock is let go of }
  Here := (Result <> nil) and (Result.Thread = GetCurrentThreadId);
  LeaveCriticalSection(EngineLocks[Group]);
  if Result = nil then
    raise ELibraryFailure.Create(GOCCIA_ENGINE_ENDED, 'The engine was freed, or never made');
  if not Here then
    raise ELibraryFailure.Create(GOCCIA_WRONG_THREAD, 'The engine belongs to another thread, which alone may use it');
  ThreadEngine := Result;
end;

{ a call that goccia_make_stoppable is for is over, also one that was refused before it ran anything: from outside a
  callback, AStop, the engine's as the call began, was for this one }
procedure EndStoppable(const AEngine: TGocciaEngineObject; const AStop: IGocciaAbortHandle);
begin
  if AStop <> nil then
    AEngine.Engine.DropAbortHandle(AStop);
end;

{$I Goccia.LibraryExports.inc}

{ ---- version ---- }

function GocciaInterfaceVersion: UInt32; cdecl;
begin
  Result := GOCCIA_INTERFACE_VERSION;
end;

function GocciaInterfaceLevel: UInt32; cdecl;
begin
  Result := GOCCIA_INTERFACE_LEVEL;
end;

function GocciaVersion: PAnsiChar; cdecl;
begin
  Result := PAnsiChar(VersionText);
end;

function GocciaStatusText(AStatus: TGocciaLibraryStatus): PAnsiChar; cdecl;
var
  I: Integer;
begin
  for I := 0 to High(STATUS_TEXTS) do
    if STATUS_TEXTS[I].Status = AStatus then
      Exit(STATUS_TEXTS[I].Text);
  Result := 'a status that this version of the library does not have';
end;

procedure GocciaFree(AMemory: Pointer); cdecl;
begin
  SystemFree(AMemory);
end;

{ ---- errors ---- }

procedure GocciaErrorFree(AError: TGocciaLibraryError); cdecl;
begin
  FreeError(AError);
end;

function GocciaErrorStatus(AError: TGocciaLibraryError): TGocciaLibraryStatus; cdecl;
begin
  if AError = nil then
    Exit(GOCCIA_OK);
  Result := PErrorRecord(AError)^.Status;
end;

procedure GocciaErrorValue(AError: TGocciaLibraryError; AValue: PGocciaLibraryValue); cdecl;
begin
  if AValue = nil then
    Exit;
  if AError = nil then
    AValue^ := Default(TGocciaLibraryValue)
  else
    AValue^ := PErrorRecord(AError)^.Value;
end;

function ErrorText(const AError: TGocciaLibraryError; const AText: TGocciaErrorTexts;
  const ALength: PPtrUInt): PAnsiChar;
begin
  Result := '';
  if ALength <> nil then
    ALength^ := 0;
  if AError = nil then
    Exit;
  Result := PErrorRecord(AError)^.Texts[AText].Text;
  if ALength <> nil then
    ALength^ := PErrorRecord(AError)^.Texts[AText].Length;
end;

function GocciaErrorName(AError: TGocciaLibraryError; ALength: PPtrUInt): PAnsiChar; cdecl;
begin
  Result := ErrorText(AError, etName, ALength);
end;

function GocciaErrorMessage(AError: TGocciaLibraryError; ALength: PPtrUInt): PAnsiChar; cdecl;
begin
  Result := ErrorText(AError, etMessage, ALength);
end;

function GocciaErrorStack(AError: TGocciaLibraryError; ALength: PPtrUInt): PAnsiChar; cdecl;
begin
  Result := ErrorText(AError, etStack, ALength);
end;

function GocciaErrorFile(AError: TGocciaLibraryError; ALength: PPtrUInt): PAnsiChar; cdecl;
begin
  Result := ErrorText(AError, etFile, ALength);
end;

function GocciaErrorFeature(AError: TGocciaLibraryError; ALength: PPtrUInt): PAnsiChar; cdecl;
begin
  Result := ErrorText(AError, etFeature, ALength);
end;

function GocciaErrorLine(AError: TGocciaLibraryError): Int32; cdecl;
begin
  if AError = nil then
    Exit(0);
  Result := PErrorRecord(AError)^.Line;
end;

function GocciaErrorColumn(AError: TGocciaLibraryError): Int32; cdecl;
begin
  if AError = nil then
    Exit(0);
  Result := PErrorRecord(AError)^.Column;
end;

{ ---- settings ---- }

procedure DoConfigNew(out AConfig: TGocciaLibraryConfig);
begin
  AConfig := TGocciaConfigObject.Create;
end;

procedure GocciaConfigFree(AConfig: TGocciaLibraryConfig); cdecl;

  procedure Run;
  begin
    TGocciaConfigObject(AConfig).Free;
  end;

begin
  Guarded(Run, nil);
end;

{ the profile's part of a language switch, by its name in goccia.json; nil for no switch }
function LanguageSwitch(var AProfile: TLangProfile; const AName: UnicodeString): PBoolean;
begin
  Result := nil;
  if AName = COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_ASI then
    Result := @AProfile.Asi
  else if AName = COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_VAR then
    Result := @AProfile.VarDecl
  else if AName = COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_FUNCTION then
    Result := @AProfile.FuncDecl
  else if AName = COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_TRADITIONAL_FOR_LOOP then
    Result := @AProfile.ForLoop
  else if AName = COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_WHILE_LOOPS then
    Result := @AProfile.WhileLoop
  else if AName = COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_LOOSE_EQUALITY then
    Result := @AProfile.LooseEq
  else if AName = COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_NON_STRICT_MODE then
    Result := @AProfile.NonStrict
  else if AName = COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_ARGUMENTS_OBJECT then
    Result := @AProfile.ArgumentsObject
  else if AName = COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_LABEL then
    Result := @AProfile.Labels
  else if AName = COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_FOR_IN_LOOP then
    Result := @AProfile.ForIn
  else if AName = COMPATIBILITY_MODE_PREFIX + COMPATIBILITY_MODE_ANNEX_B then
    Result := @AProfile.AnnexB
  else if AName = 'strict-types' then
    Result := @AProfile.StrictTypes
  else if AName = 'unsafe-function-constructor' then
    Result := @AProfile.FunctionCtor
  else if AName = 'unsafe-shadowrealm' then
    Result := @AProfile.ShadowRealm;
end;

procedure DoConfigSetLanguage(const AConfig: TGocciaLibraryConfig; const AName: UnicodeString;
  const AEnabled: Boolean);
var
  Switch: PBoolean;
begin
  Switch := LanguageSwitch(TGocciaConfigObject(AConfig).Profile, AName);
  if Switch = nil then
    Invalid('name', 'is no language switch: ' + AName);
  Switch^ := AEnabled;
end;

procedure DoConfigSetTimeLimit(const AConfig: TGocciaLibraryConfig; const AMilliseconds: Int64);
begin
  if AMilliseconds < 0 then
    Invalid('milliseconds', 'is negative');
  TGocciaConfigObject(AConfig).TimeLimitMs := AMilliseconds;
end;

procedure DoConfigSetInstructionLimit(const AConfig: TGocciaLibraryConfig; const AInstructions: Int64);
begin
  if AInstructions < 0 then
    Invalid('instructions', 'is negative');
  TGocciaConfigObject(AConfig).InstructionLimit := AInstructions;
end;

procedure DoConfigSetMemoryLimit(const AConfig: TGocciaLibraryConfig; const ABytes: Int64);
begin
  if ABytes < 0 then
    Invalid('bytes', 'is negative');
  TGocciaConfigObject(AConfig).MemoryLimit := ABytes;
end;

function EngineCapability(const ACapability: TGocciaLibraryCapability): TGocciaCapability;
begin
  case ACapability of
    GOCCIA_CAPABILITY_READ: Result := gcRead;
    GOCCIA_CAPABILITY_NET: Result := gcNet;
  else
    Result := gcFFI;
  end;
end;

{ a blank scope would mean every scope there is (Goccia.Capabilities) }
procedure SetScope(const AConfig: TGocciaConfigObject; const ACapability: TGocciaLibraryCapability;
  const AScope: UnicodeString; const AAllow: Boolean);
begin
  if Trim(AScope) = '' then
    Invalid('scope', 'names nothing');
  try
    if AAllow then
      AConfig.Capabilities := AConfig.Capabilities.Allow(EngineCapability(ACapability), string(AScope))
    else
      AConfig.Capabilities := AConfig.Capabilities.Deny(EngineCapability(ACapability), string(AScope));
  except
    on E: EGocciaCapabilityScopeError do
      Invalid('scope', 'is refused: ' + UnicodeString(E.Message));
  end;
end;

procedure DoConfigAllow(const AConfig: TGocciaLibraryConfig; const ACapability: TGocciaLibraryCapability;
  const AScope: UnicodeString);
begin
  SetScope(TGocciaConfigObject(AConfig), ACapability, AScope, True);
end;

procedure DoConfigAllowAll(const AConfig: TGocciaLibraryConfig; const ACapability: TGocciaLibraryCapability);
var
  Config: TGocciaConfigObject;
begin
  Config := TGocciaConfigObject(AConfig);
  Config.Capabilities := Config.Capabilities.Allow(EngineCapability(ACapability));
end;

procedure DoConfigDeny(const AConfig: TGocciaLibraryConfig; const ACapability: TGocciaLibraryCapability;
  const AScope: UnicodeString);
begin
  SetScope(TGocciaConfigObject(AConfig), ACapability, AScope, False);
end;

procedure DoConfigSetConsole(const AConfig: TGocciaLibraryConfig; const AEnabled: Boolean);
begin
  TGocciaConfigObject(AConfig).Console := AEnabled;
end;

procedure DoConfigSetDeterministic(const AConfig: TGocciaLibraryConfig; const AEnabled: Boolean);
begin
  TGocciaConfigObject(AConfig).Deterministic := AEnabled;
end;

procedure DoConfigSetDeterministicSeed(const AConfig: TGocciaLibraryConfig; const ASeed: Int64);
begin
  if (ASeed < 0) or (ASeed > TGocciaHostEnvironment.MaximumDeterministicSeed) then
    Invalid('seed', 'is not from 0 to ' + UnicodeString(IntToStr(TGocciaHostEnvironment.MaximumDeterministicSeed)));
  TGocciaConfigObject(AConfig).DeterministicSeed := ASeed;
end;

procedure DoConfigSetMemoryFiles(const AConfig: TGocciaLibraryConfig; const AMaxBytes: Int64;
  const AMaxEntries: Int32);
var
  Config: TGocciaConfigObject;
begin
  if AMaxBytes < 0 then
    Invalid('max_bytes', 'is negative');
  if AMaxEntries < 0 then
    Invalid('max_entries', 'is negative');
  Config := TGocciaConfigObject(AConfig);
  Config.MemoryFiles := True;
  Config.MaxFileBytes := AMaxBytes;
  Config.MaxFileEntries := AMaxEntries;
end;

{ ---- the host's code ---- }

type
  ECallOrder = class(Exception);

{ Around every callback of the host's. The host can suspend a callback and use the library on another stack meanwhile.
  What the engine has for its calls is a stack too, so when the callback goes on before those calls have ended, their
  part of it is on top, and nothing can put that right. }
function LeaveToHost: Integer;
begin
  Result := CallDepth;
  LeaveGocciaFloatingPointScope(HostSettings);
end;

procedure ReturnFromHost(const ACallDepth: Integer);
var
  Own: TGocciaFloatingPointState;
begin
  EnterGocciaFloatingPointScope(Own);
  if CallDepth <> ACallDepth then
    AbortOnEngineFault(FAULT_SITE, ECallOrder.Create(
      'a callback returned before a later call of its thread, on another stack, had ended'));
end;

{ ---- the callbacks of an engine ---- }

procedure CleanUpHostCallback(AData: Pointer);
var
  Callback: THostCallback;
  CleanUp: TGocciaLibraryCleanUp;
  Data: Pointer;
  Depth: Integer;
begin
  Callback := THostCallback(AData);
  CleanUp := Callback.CleanUp;
  Data := Callback.Data;
  Callback.Free;
  if not Assigned(CleanUp) then
    Exit;
  Depth := LeaveToHost;
  CleanUp(Data);
  ReturnFromHost(Depth);
end;

procedure DropHold(const AEngine: TGocciaEngineObject; const ACallback: THostCallback);
begin
  Dec(ACallback.Holds);
  if ACallback.Holds = 0 then
    AEngine.Table.CleanUpNow(ACallback, CleanUpHostCallback);
end;

{ nil for ACode nil, which takes a callback away: its data stays the host's }
function NewCallback(const ACode: CodePointer; const AData: Pointer; const ACleanUp: TGocciaLibraryCleanUp): THostCallback;
begin
  Result := nil;
  if ACode = nil then
    Exit;
  {$IFDEF GOCCIA_FAULT_INJECTION}
  InjectFaultAt('new-callback');
  {$ENDIF}
  Result := THostCallback.Create;
  Result.Code := ACode;
  Result.Data := AData;
  Result.CleanUp := ACleanUp;
  Result.Holds := 1;
end;

{ needs no memory: a caller that changes the engine too has made AFresh before that }
procedure SetCallback(const AEngine: TGocciaEngineObject; const AKind: THostCallbackKind; const AFresh: THostCallback);
var
  Group: Integer;
  Old: THostCallback;
begin
  Group := GroupOf(AEngine.Number);
  EnterCriticalSection(EngineLocks[Group]);
  Old := AEngine.Callbacks[AKind];
  AEngine.Callbacks[AKind] := AFresh;
  LeaveCriticalSection(EngineLocks[Group]);
  if Old <> nil then
    DropHold(AEngine, Old);
end;

type
  TCallbackCall = function(const ACallback: THostCallback; const AError: PPErrorRecord): TGocciaLibraryStatus
    is nested;

{ GOCCIA_THROWN from a callback: raises the error of the script's that it stands for }
procedure ThrowForCallback(const AEngine: TGocciaEngineObject; const AError: PErrorRecord);
var
  Scope: TGocciaHandleScope;
begin
  Scope := AEngine.Values.OpenScope;
  try
    if AError = nil then
      AEngine.Values.ThrowError('Error', 'A function of the host''s failed without saying why');
    if not AError^.Value.IsSet or (AError^.Value.EngineNumber <> AEngine.Number) then
      { another engine's value means nothing here }
      AEngine.Values.ThrowError('Error', TakeText(AError^.Texts[etMessage].Text, AError^.Texts[etMessage].Length,
        'error'));
    { the script gets the refusal of a charge, so now it counts, and the last of a row ends the run }
    if (AError^.Refusal.Bytes > 0) and CountHostRefusal(AError^.Refusal) then
      raise AEngine.Table.ScriptError;
    AEngine.Values.Throw(AError^.Value);
  finally
    AEngine.Values.CloseScope(Scope);
  end;
end;

{ Runs ACall, which calls the engine's callback of that kind, as the host's code. Its failure ends the script, but
  GOCCIA_THROWN from the console's, which has a call of the script's to throw from. ACall raises nothing: its texts are
  made before. }
procedure CallCallback(const AEngine: TGocciaEngineObject; const AKind: THostCallbackKind; const ACall: TCallbackCall);
var
  Callback: THostCallback;
  Code: THostCode;
  Depth: Integer;
  Error: PErrorRecord;
  Status: TGocciaLibraryStatus;
begin
  Callback := AEngine.Callbacks[AKind];
  Inc(Callback.Holds);
  Error := nil;
  AEngine.Table.BeginHostCode(Code);
  Depth := LeaveToHost;
  Status := ACall(Callback, @Error);
  ReturnFromHost(Depth);
  AEngine.Table.EndHostCode(Code);
  DropHold(AEngine, Callback);
  if (Status <> GOCCIA_OK) and ((Status <> GOCCIA_THROWN) or (AKind <> hcConsole)) then
    raise ECallbackFailure.Create(Status, Error);
  try
    if Status <> GOCCIA_OK then
      ThrowForCallback(AEngine, Error);
  finally
    FreeError(Error);
  end;
end;

{ as every text that the library gives: an unpaired surrogate becomes U+FFFD }
function HostText(const AText: UnicodeString): RawByteString;
begin
  SetLength(Result, UTF8CharsLength(PWideChar(AText), Length(AText)));
  WriteUTF8Chars(PWideChar(AText), Length(AText), PByte(PAnsiChar(Result)));
end;

procedure TGocciaEngineObject.WriteLine(const AMethod, ALine: UnicodeString);
var
  Method, Line: RawByteString;

  function Call(const ACallback: THostCallback; const AError: PPErrorRecord): TGocciaLibraryStatus;
  begin
    Result := TGocciaLibraryConsole(ACallback.Code)(Number, ACallback.Data, PAnsiChar(Method), Length(Method),
      PAnsiChar(Line), Length(Line), PGocciaLibraryError(AError));
  end;

begin
  if Callbacks[hcConsole] <> nil then
  begin
    {$IFDEF GOCCIA_FAULT_INJECTION}
    InjectFaultAt('console-text');
    {$ENDIF}
    Method := HostText(AMethod);
    Line := HostText(ALine);
    CallCallback(Self, hcConsole, Call);
  end
  else if ConsoleOn then
    WriteConsoleLine(ConsoleMethodWritesToStderr(string(AMethod)), ALine);
end;

procedure TGocciaEngineObject.Audit(const AEvent: TGocciaCapabilityAuditEvent);
var
  Event: RawByteString;

  function Call(const ACallback: THostCallback; const AError: PPErrorRecord): TGocciaLibraryStatus;
  begin
    Result := TGocciaLibraryAudit(ACallback.Code)(Number, ACallback.Data, PAnsiChar(Event), Length(Event),
      PGocciaLibraryError(AError));
  end;

begin
  { a nested run that began before the callback was taken away goes on telling the engine }
  if Callbacks[hcAudit] = nil then
    Exit;
  try
    {$IFDEF GOCCIA_FAULT_INJECTION}
    InjectFaultAt('audit-text');
    {$ENDIF}
    Event := HostText(UnicodeString(AEvent.ToJSON));
  except
    { the engine makes a stop of any other exception of a sink's }
    on E: EOutOfMemory do
      raise ECallbackFailure.Create(GOCCIA_OUT_OF_MEMORY, NewExceptionError(GOCCIA_OUT_OF_MEMORY, E));
  end;
  CallCallback(Self, hcAudit, Call);
end;

procedure TGocciaEngineObject.Rejected(const AReason: TGocciaHandle);

  function Call(const ACallback: THostCallback; const AError: PPErrorRecord): TGocciaLibraryStatus;
  begin
    Result := TGocciaLibraryRejection(ACallback.Code)(Number, ACallback.Data, @AReason, PGocciaLibraryError(AError));
  end;

begin
  CallCallback(Self, hcRejection, Call);
end;

procedure DoOnConsole(const AEngine: TGocciaEngineObject; const ACallback: TGocciaLibraryConsole; const AData: Pointer;
  const ACleanUp: TGocciaLibraryCleanUp);
begin
  SetCallback(AEngine, hcConsole, NewCallback(@ACallback, AData, ACleanUp));
end;

procedure DoOnAudit(const AEngine: TGocciaEngineObject; const ACallback: TGocciaLibraryAudit; const AData: Pointer;
  const ACleanUp: TGocciaLibraryCleanUp);
var
  Fresh: THostCallback;
begin
  Fresh := NewCallback(@ACallback, AData, ACleanUp);
  { an engine without a sink does not collect what it would say }
  if @ACallback <> nil then
    AEngine.Engine.AuditSink := AEngine.Audit
  else
    AEngine.Engine.AuditSink := nil;
  SetCallback(AEngine, hcAudit, Fresh);
end;

procedure DoOnUnhandledRejection(const AEngine: TGocciaEngineObject; const ACallback: TGocciaLibraryRejection;
  const AData: Pointer; const ACleanUp: TGocciaLibraryCleanUp);
var
  Fresh: THostCallback;
begin
  Fresh := NewCallback(@ACallback, AData, ACleanUp);
  try
    if @ACallback <> nil then
      AEngine.Engine.OnUnhandledRejection := AEngine.Rejected
    else
      AEngine.Engine.OnUnhandledRejection := nil;
  except
    Fresh.Free;
    raise;
  end;
  SetCallback(AEngine, hcRejection, Fresh);
end;

procedure DoOnFault(const AEngine: TGocciaEngineObject; const ACallback: TGocciaLibraryFault; const AData: Pointer;
  const ACleanUp: TGocciaLibraryCleanUp);
begin
  SetCallback(AEngine, hcFault, NewCallback(@ACallback, AData, ACleanUp));
end;

{ The engine's memory is damaged and the process ends (Goccia.EngineFault), on whichever thread found it: every engine's
  callback hears of it, since the engines share the process's memory. No thread that waits for this one holds a lock. }
procedure TellFault(const AMessage: string);
var
  Group: Integer;
  Engine: TGocciaEngineObject;
  Callback: THostCallback;
  Text: RawByteString;
begin
  Text := HostText(UnicodeString(AMessage));
  if CallDepth > 0 then
    LeaveGocciaFloatingPointScope(HostSettings);
  for Group := 0 to High(Engines) do
  begin
    EnterCriticalSection(EngineLocks[Group]);
    Engine := Engines[Group];
    while Engine <> nil do
    begin
      Callback := Engine.Callbacks[hcFault];
      if Callback <> nil then
        TGocciaLibraryFault(Callback.Code)(Callback.Data, PAnsiChar(Text), Length(Text));
      Engine := Engine.Next;
    end;
    LeaveCriticalSection(EngineLocks[Group]);
  end;
end;

procedure DoSetFetch(const AEngine: TGocciaEngineObject; const AHandler: TGocciaLibraryValue);
begin
  AEngine.Engine.SetFetchFunction(AHandler);
  AEngine.AnswersFetch := AHandler.IsSet and (AEngine.Values.TypeOf(AHandler) = gvtFunction);
end;

procedure TRefusedFetch.Fetch(const ARequest: TGocciaFetchTransportRequest; const AResponder: IGocciaFetchResponder);
begin
  AResponder.Fail('the program answers fetch for the script that runs this one only');
end;

procedure TGocciaEngineObject.ConfigureNestedRun(const ARun: TGocciaSandboxRun);
begin
  if AnswersFetch then
    ARun.Engine.FetchTransport := TRefusedFetch.Create;
end;

procedure DoNetAllows(const AEngine: TGocciaEngineObject; const AUrl, AMethod, AAddress: UnicodeString;
  out AAllowed: Boolean);
begin
  if not IsFetchMethod(string(AMethod)) then
    Invalid('method', 'is none that fetch has');
  AAllowed := AEngine.Engine.NetAllows(string(AUrl), string(AMethod), string(AAddress));
end;

{ ---- modules ---- }

procedure DoDefineModule(const AEngine: TGocciaEngineObject; const AName: UnicodeString;
  const AExports: TGocciaLibraryValue);
begin
  AEngine.Engine.DefineModule(AName, AExports);
end;

procedure DoSetModuleLoader(const AEngine: TGocciaEngineObject; const ALoader: TGocciaLibraryValue);
begin
  AEngine.Engine.SetModuleLoader(ALoader);
end;

{ ---- files in memory ---- }

{ before the engine's host is prepared }
procedure GiveFiles(const AEngine: TGocciaEngineObject; const AConfig: TGocciaConfigObject);
begin
  if AConfig.Deterministic then
    AEngine.FilesClock := TGocciaSandboxFsHostClock.Create(TGocciaHostEnvironment.DeterministicClock);
  AEngine.Files := TGocciaSandboxHost.Create(AConfig.MaxFileBytes, AConfig.MaxFileEntries, AEngine.FilesClock);
  AEngine.Files.OnConfigureEngine := AEngine.ConfigureNestedRun;
  AEngine.Files.Attach(AEngine.Engine);
end;

type
  TFilesCall = procedure(const AFiles: TGocciaSandboxContext) is nested;

{ ACall is the host's use of the files: a path of its own that leaves the root is no decision about a script, so it is
  not audited }
procedure UseFiles(const AEngine: TGocciaEngineObject; const ACall: TFilesCall);
var
  Files: TGocciaSandboxContext;
  Clamp: TSandboxRootClampCallback;
begin
  if AEngine.Files = nil then
    raise ELibraryFailure.Create(GOCCIA_REFUSED,
      'the engine has no files in memory (goccia_config_set_memory_files)');
  Files := AEngine.Files.Context;
  Clamp := Files.Fs.RootClampCallback;
  Files.Fs.RootClampCallback := nil;
  try
    try
      ACall(Files);
    except
      on E: ESandboxFsError do
        raise ELibraryFailure.Create(GOCCIA_REFUSED, UnicodeString(E.Message));
    end;
  finally
    Files.Fs.RootClampCallback := Clamp;
  end;
end;

procedure DoFileWrite(const AEngine: TGocciaEngineObject; const APath: UnicodeString; const AContent: TBytes);

  procedure Write(const AFiles: TGocciaSandboxContext);
  begin
    AFiles.StoreFile(APath, AContent);
  end;

begin
  UseFiles(AEngine, Write);
end;

procedure DoFileRead(const AEngine: TGocciaEngineObject; const APath: UnicodeString; out AContent: TBytes);
var
  Content: TBytes;

  procedure Read(const AFiles: TGocciaSandboxContext);
  begin
    Content := AFiles.Fs.ReadAllBytes(APath);
  end;

begin
  UseFiles(AEngine, Read);
  AContent := Content;
end;

procedure DoFileRemove(const AEngine: TGocciaEngineObject; const APath: UnicodeString);

  procedure Remove(const AFiles: TGocciaSandboxContext);
  begin
    AFiles.Fs.DeletePath(APath, True);
  end;

begin
  UseFiles(AEngine, Remove);
end;

procedure DoFileList(const AEngine: TGocciaEngineObject; out AResult: TGocciaLibraryValue);
var
  Paths: TStringArray;
  Items: array of TGocciaHandle;
  Scope: TGocciaHandleScope;
  List: TGocciaHandle;
  I: Integer;

  procedure Take(const AFiles: TGocciaSandboxContext);
  begin
    Paths := AFiles.Files;
  end;

begin
  UseFiles(AEngine, Take);
  Scope := AEngine.Values.OpenScope;
  List := Default(TGocciaHandle);
  try
    SetLength(Items, Length(Paths));
    for I := 0 to High(Paths) do
      Items[I] := AEngine.Values.NewString(Paths[I]);
    List := AEngine.Values.NewArray(Items);
  finally
    if List.IsSet then
      AEngine.Values.CloseScope(Scope, List)
    else
      AEngine.Values.CloseScope(Scope);
  end;
  AResult := List;
end;

{ ---- engines ---- }

procedure DoEngineNew(const AConfig: TGocciaLibraryConfig; out AEngine: TGocciaLibraryEngine);
var
  Engine: TGocciaEngineObject;
begin
  Engine := TGocciaEngineObject.Create;
  try
    Engine.Thread := GetCurrentThreadId;
    Engine.Engine := TGocciaEngine.Create;
    if AConfig <> nil then
    begin
      Engine.Engine.Profile := TGocciaConfigObject(AConfig).Profile;
      Engine.Engine.TimeoutMs := TGocciaConfigObject(AConfig).TimeLimitMs;
      Engine.Engine.MaxInstructions := TGocciaConfigObject(AConfig).InstructionLimit;
      Engine.Engine.MaxMemory := TGocciaConfigObject(AConfig).MemoryLimit;
      Engine.Engine.Capabilities := TGocciaConfigObject(AConfig).Capabilities;
      Engine.Engine.Deterministic := TGocciaConfigObject(AConfig).Deterministic;
      Engine.Engine.DeterministicSeed := TGocciaConfigObject(AConfig).DeterministicSeed;
      Engine.ConsoleOn := TGocciaConfigObject(AConfig).Console;
      if TGocciaConfigObject(AConfig).MemoryFiles then
        GiveFiles(Engine, TGocciaConfigObject(AConfig));
    end;
    Engine.Engine.ResultForm := grfValue;
    Engine.Engine.OnConsole := Engine.WriteLine;
    Engine.Values := Engine.Engine.Values;
    Engine.Table := Engine.Values as TGocciaValues;
    Engine.Number := Engine.Table.Number;
    Engine.Wake := Engine.Engine.WakeHandle;
  except
    Engine.Free;
    raise;
  end;
  AddEngine(Engine);
  AEngine := Engine.Number;
end;

procedure DoEngineFree(const AEngine: TGocciaEngineObject);
var
  Ended: TGocciaEngine;
  Kind: THostCallbackKind;
begin
  { it refuses inside a call of the engine's, and is whole then }
  Ended := AEngine.Engine;
  Ended.Free;
  AEngine.Engine := nil;
  ThreadEngine := nil;
  RemoveEngine(AEngine);
  for Kind := Low(THostCallbackKind) to High(THostCallbackKind) do
    if AEngine.Callbacks[Kind] <> nil then
      CleanUpHostCallback(AEngine.Callbacks[Kind]);
  AEngine.Free;
end;

procedure DoUsesJit(const AEngine: TGocciaEngineObject; out AResult: Boolean);
begin
  AResult := AEngine.Engine.UsesJit;
end;

{ the threads that outlive an engine are its kept timers (Goccia.VM) and the requests it left (Goccia.Fetch) }
function GocciaShutdown: TGocciaLibraryStatus; cdecl;

  { under HoldLock }
  procedure EndThreads;
  var
    Group: Integer;
    Used: Boolean;
  begin
    for Group := 0 to High(Engines) do
    begin
      EnterCriticalSection(EngineLocks[Group]);
      Used := Engines[Group] <> nil;
      LeaveCriticalSection(EngineLocks[Group]);
      if Used then
        raise ELibraryFailure.Create(GOCCIA_REFUSED, 'An engine is left');
    end;
    EndIdleLimitTimers;
    JoinLeftFetches;
  end;

  procedure Run;
  var
    Own: Pointer;
  begin
    Own := nil;
    EnterCriticalSection(HoldLock);
    try
      EndThreads;
      Own := OwnHandle;
      OwnHandle := nil;
    finally
      LeaveCriticalSection(HoldLock);
    end;
    { the host, which called this, holds the library too }
    if Own <> nil then
      CloseOwnLibrary(Own);
  end;

begin
  Result := Guarded(Run, nil);
end;

{ ---- running ---- }

procedure RaiseFailure(const AResult: TGocciaRunResult);
const
  ABORT_STATUS: array[gaTimeout..gaHostAbort] of TGocciaLibraryStatus = (GOCCIA_TIMEOUT, GOCCIA_INSTRUCTION_LIMIT,
    GOCCIA_MEMORY_LIMIT, GOCCIA_STOPPED);
var
  Failure: ELibraryFailure;
begin
  Failure := ELibraryFailure.Create(GOCCIA_REFUSED, AResult.ErrorMessage);
  Failure.Thrown := AResult.Thrown;
  if AResult.Aborted <> gaNone then
    Failure.Status := StatusOfAbort(ABORT_STATUS[AResult.Aborted], AResult.SandboxLimit, AResult.ErrorText)
  else if AResult.Thrown.IsSet then
    Failure.Status := GOCCIA_THROWN
  else if AResult.ErrorName <> '' then
    Failure.Status := GOCCIA_NOT_COMPILED;
  Failure.Texts[etName] := AResult.ErrorName;
  if AResult.ErrorIsError or (AResult.ErrorName <> '') then
    Failure.Texts[etMessage] := AResult.ErrorText;
  Failure.Texts[etStack] := AResult.ErrorStack;
  Failure.Texts[etFile] := AResult.ErrorFile;
  Failure.Texts[etFeature] := AResult.ErrorFeature;
  Failure.Line := AResult.ErrorLine;
  Failure.Column := AResult.ErrorColumn;
  raise Failure;
end;

{ the scope around an entry of the engine's gives its result's hold to the caller's scope or to the caller, and an
  error's to the error }
procedure FinishEntry(const AEngine: TGocciaEngineObject; const AScope: TGocciaHandleScope;
  const AResult: TGocciaRunResult);
begin
  if AResult.Thrown.IsSet then
    AEngine.Values.Retain(AResult.Thrown);
  if AResult.Value.IsSet then
    AEngine.Values.CloseScope(AScope, AResult.Value)
  else
    AEngine.Values.CloseScope(AScope);
  if not AResult.Ok then
    RaiseFailure(AResult);
end;

procedure DoRun(const AEngine: TGocciaEngineObject; const AName: UnicodeString; const ASource: UnicodeString;
  const AKind: TGocciaLibrarySource; const AResultWanted: Boolean; out AResult: TGocciaLibraryValue);
var
  Scope: TGocciaHandleScope;
  Outcome: TGocciaRunResult;
begin
  AEngine.Engine.ResultIgnored := not AResultWanted;
  AEngine.Engine.SourceKind := TGocciaSourceKind(AKind);
  Scope := AEngine.Values.OpenScope;
  try
    Outcome := AEngine.Engine.Start(string(AName), ASource);
  except
    AEngine.Values.CloseScope(Scope);
    raise;
  end;
  FinishEntry(AEngine, Scope, Outcome);
  AResult := Outcome.Value;
end;

procedure DoRunBytecode(const AEngine: TGocciaEngineObject; const AName: UnicodeString; const ABytecode: TBytes;
  const AResultWanted: Boolean; out AResult: TGocciaLibraryValue);
var
  Scope: TGocciaHandleScope;
  Outcome: TGocciaRunResult;
  Bytes: RawByteString;
begin
  AEngine.Engine.ResultIgnored := not AResultWanted;
  SetLength(Bytes, Length(ABytecode));
  if Length(ABytecode) > 0 then
    Move(ABytecode[0], PAnsiChar(Bytes)^, Length(ABytecode));
  Scope := AEngine.Values.OpenScope;
  try
    Outcome := AEngine.Engine.StartArtifact(string(AName), Bytes);
  except
    AEngine.Values.CloseScope(Scope);
    raise;
  end;
  FinishEntry(AEngine, Scope, Outcome);
  AResult := Outcome.Value;
end;

procedure DoPendingState(const AEngine: TGocciaEngineObject; out AState: TGocciaLibraryPending; out ADueMs: Int64);
var
  Left, Waiting: Boolean;
begin
  AEngine.Engine.ReadPending(Left, ADueMs, Waiting);
  if Left then
    AState := GOCCIA_PENDING_WORK
  else if Waiting then
    AState := GOCCIA_PENDING_WAITING
  else
    AState := GOCCIA_PENDING_NONE;
end;

procedure DoRunPending(const AEngine: TGocciaEngineObject; const ATimeoutMs: Int64);
var
  Scope: TGocciaHandleScope;
  Outcome: TGocciaRunResult;
begin
  Scope := AEngine.Values.OpenScope;
  try
    Outcome := AEngine.Engine.RunPending(ATimeoutMs);
  except
    AEngine.Values.CloseScope(Scope);
    raise;
  end;
  AEngine.Values.Release(Outcome.Value);
  Outcome.Value := Default(TGocciaHandle);
  FinishEntry(AEngine, Scope, Outcome);
end;

function GocciaWake(AEngine: TGocciaLibraryEngine): TGocciaLibraryStatus; cdecl;
var
  Group: Integer;
  Engine: TGocciaEngineObject;
begin
  Result := GOCCIA_ENGINE_ENDED;
  Group := GroupOf(AEngine);
  EnterCriticalSection(EngineLocks[Group]);
  Engine := FindEngine(AEngine);
  if Engine <> nil then
  begin
    Engine.Wake.Wake;
    Result := GOCCIA_OK;
  end;
  LeaveCriticalSection(EngineLocks[Group]);
end;

procedure DoMakeStoppable(const AEngine: TGocciaEngineObject; out ATicket: UInt64);
var
  Group: Integer;
  Stop: IGocciaAbortHandle;
begin
  Stop := AEngine.Engine.CaptureAbortHandle;
  Group := GroupOf(AEngine.Number);
  EnterCriticalSection(EngineLocks[Group]);
  AEngine.Stop := Stop;
  Inc(AEngine.Ticket);
  ATicket := AEngine.Ticket;
  LeaveCriticalSection(EngineLocks[Group]);
end;

function GocciaStop(AEngine: TGocciaLibraryEngine; ATicket: UInt64): TGocciaLibraryStatus; cdecl;
var
  Group: Integer;
  Engine: TGocciaEngineObject;
begin
  Result := GOCCIA_ENGINE_ENDED;
  Group := GroupOf(AEngine);
  EnterCriticalSection(EngineLocks[Group]);
  Engine := FindEngine(AEngine);
  if Engine <> nil then
  begin
    { an earlier call's ticket: that call has ended }
    if (Engine.Stop <> nil) and (Engine.Ticket = ATicket) then
      Engine.Stop.Request;
    Result := GOCCIA_OK;
  end;
  LeaveCriticalSection(EngineLocks[Group]);
end;

{ ---- holding values ---- }

procedure DoRef(const AValue: TGocciaLibraryValue);
begin
  if not AValue.IsSet then
    raise ELibraryFailure.Create(GOCCIA_NO_VALUE, 'No value: it was never given one');
  EngineOf(AValue.EngineNumber).Values.Retain(AValue);
end;

function GocciaUnref(AValue: TGocciaLibraryValue): TGocciaLibraryStatus; cdecl;
begin
  if ReleaseValue(AValue) then
    Result := GOCCIA_OK
  else
    Result := GOCCIA_RELEASED;
end;

procedure DoScopeOpen(const AEngine: TGocciaEngineObject; out AScope: TGocciaLibraryScope);
begin
  AScope := AEngine.Table.ScopeNumber(AEngine.Values.OpenScope);
end;

procedure DoScopeClose(const AEngine: TGocciaEngineObject; const AScope: TGocciaLibraryScope;
  const AKeep: TGocciaLibraryValue);
begin
  if AKeep.IsSet then
    AEngine.Values.CloseScope(AEngine.Table.ScopeOf(AScope), AKeep)
  else
    AEngine.Values.CloseScope(AEngine.Table.ScopeOf(AScope));
end;

procedure DoHeldCount(const AEngine: TGocciaEngineObject; out ACount: Int64);
begin
  ACount := AEngine.Values.HeldCount;
end;

{ ---- making values ---- }

procedure DoNewUndefined(const AEngine: TGocciaEngineObject; out AResult: TGocciaLibraryValue);
begin
  AResult := AEngine.Values.Undefined;
end;

procedure DoNewNull(const AEngine: TGocciaEngineObject; out AResult: TGocciaLibraryValue);
begin
  AResult := AEngine.Values.Null;
end;

procedure DoNewBoolean(const AEngine: TGocciaEngineObject; const ABoolean: Boolean; out AResult: TGocciaLibraryValue);
begin
  AResult := AEngine.Values.NewBoolean(ABoolean);
end;

procedure DoNewBigint(const AEngine: TGocciaEngineObject; const ANumber: Int64; out AResult: TGocciaLibraryValue);
begin
  AResult := AEngine.Values.NewBigInt(ANumber);
end;

procedure DoNewBigintText(const AEngine: TGocciaEngineObject; const ADigits: UnicodeString;
  out AResult: TGocciaLibraryValue);
begin
  AResult := AEngine.Values.NewBigInt(ADigits);
end;

procedure DoNewObject(const AEngine: TGocciaEngineObject; out AResult: TGocciaLibraryValue);
begin
  AResult := AEngine.Values.NewObject;
end;

procedure DoNewArray(const AEngine: TGocciaEngineObject; const AItems: array of TGocciaLibraryValue;
  out AResult: TGocciaLibraryValue);
begin
  AResult := AEngine.Values.NewArray(AItems);
end;

procedure DoNewBytes(const AEngine: TGocciaEngineObject; const ABytes: TBytes; out AResult: TGocciaLibraryValue);
begin
  AResult := AEngine.Values.NewBytes(ABytes);
end;

procedure DoNewError(const AEngine: TGocciaEngineObject; const AName: UnicodeString; const AMessage: UnicodeString;
  out AResult: TGocciaLibraryValue);
begin
  AResult := AEngine.Values.NewError(AName, AMessage);
end;

procedure DoParseJson(const AEngine: TGocciaEngineObject; const AJson: UnicodeString; out AResult: TGocciaLibraryValue);
begin
  AResult := AEngine.Values.ParseJSON(AJson);
end;

procedure DoNewNumber(const AEngine: TGocciaEngineObject; const ANumber: Double; out AResult: TGocciaLibraryValue);
begin
  AResult := AEngine.Values.NewNumber(ANumber);
end;

procedure DoNewString(const AEngine: TGocciaEngineObject; const AText: UnicodeString; out AResult: TGocciaLibraryValue);
begin
  AResult := AEngine.Values.NewString(AText);
end;

procedure DoNewStringUtf16(const AEngine: TGocciaEngineObject; const AText: UnicodeString;
  out AResult: TGocciaLibraryValue);
begin
  AResult := AEngine.Values.NewString(AText);
end;

{ ---- reading values ---- }

procedure DoTypeOf(const AEngine: TGocciaEngineObject; const AValue: TGocciaLibraryValue;
  out AType: TGocciaLibraryType);
begin
  AType := Ord(AEngine.Values.TypeOf(AValue));
end;

procedure DoIs(const AEngine: TGocciaEngineObject; const AValue: TGocciaLibraryValue;
  const AKind: TGocciaLibraryObjectKind; out AResult: Boolean);
begin
  case AKind of
    GOCCIA_KIND_ARRAY: AResult := AEngine.Values.IsArray(AValue);
    GOCCIA_KIND_ERROR: AResult := AEngine.Values.IsError(AValue);
    GOCCIA_KIND_BYTES: AResult := AEngine.Values.IsBytes(AValue);
  else
    AResult := AEngine.Values.IsPromise(AValue);
  end;
end;

procedure DoIsInstance(const AEngine: TGocciaEngineObject; const AValue: TGocciaLibraryValue;
  const AConstructor: TGocciaLibraryValue; out AResult: Boolean);
begin
  AResult := AEngine.Values.IsInstanceOf(AValue, AConstructor);
end;

procedure DoEquals(const AEngine: TGocciaEngineObject; const ALeft: TGocciaLibraryValue;
  const ARight: TGocciaLibraryValue; out AResult: Boolean);
begin
  AResult := AEngine.Values.StrictEquals(ALeft, ARight);
end;

procedure DoToBoolean(const AEngine: TGocciaEngineObject; const AValue: TGocciaLibraryValue; out AResult: Boolean);
begin
  AResult := AEngine.Values.ToBoolean(AValue);
end;

procedure DoToNumber(const AEngine: TGocciaEngineObject; const AValue: TGocciaLibraryValue; out AResult: Double);
begin
  AResult := AEngine.Values.ToNumber(AValue);
end;

procedure DoToText(const AEngine: TGocciaEngineObject; const AValue: TGocciaLibraryValue; out AText: UnicodeString);
begin
  AText := AEngine.Values.ToText(AValue);
end;

procedure DoToUtf16(const AEngine: TGocciaEngineObject; const AValue: TGocciaLibraryValue; out AText: UnicodeString);
begin
  AText := AEngine.Values.ToText(AValue);
end;

procedure DoToInt64(const AEngine: TGocciaEngineObject; const AValue: TGocciaLibraryValue; out AResult: Int64);
begin
  AResult := AEngine.Values.ToBigInt64(AValue);
end;

procedure DoToBigintText(const AEngine: TGocciaEngineObject; const AValue: TGocciaLibraryValue;
  out ADigits: UnicodeString);
begin
  ADigits := AEngine.Values.ToBigIntText(AValue);
end;

procedure DoToBytes(const AEngine: TGocciaEngineObject; const AValue: TGocciaLibraryValue; out ABytes: TBytes);
begin
  ABytes := AEngine.Values.ToBytes(AValue);
end;

procedure DoToJson(const AEngine: TGocciaEngineObject; const AValue: TGocciaLibraryValue; out AJson: UnicodeString);
begin
  AJson := AEngine.Values.ToJSON(AValue);
end;

{ ---- properties ---- }

procedure DoGlobal(const AEngine: TGocciaEngineObject; out AResult: TGocciaLibraryValue);
begin
  AResult := AEngine.Values.GlobalObject;
end;

procedure DoGet(const AEngine: TGocciaEngineObject; const AObject: TGocciaLibraryValue; const AName: UnicodeString;
  out AResult: TGocciaLibraryValue);
begin
  AResult := AEngine.Values.GetProperty(AObject, AName);
end;

procedure DoGetKey(const AEngine: TGocciaEngineObject; const AObject: TGocciaLibraryValue;
  const AKey: TGocciaLibraryValue; out AResult: TGocciaLibraryValue);
begin
  AResult := AEngine.Values.GetProperty(AObject, AKey);
end;

procedure DoGetIndex(const AEngine: TGocciaEngineObject; const AObject: TGocciaLibraryValue; const AIndex: UInt32;
  out AResult: TGocciaLibraryValue);
begin
  AResult := AEngine.Values.GetElement(AObject, AIndex);
end;

procedure DoSet(const AEngine: TGocciaEngineObject; const AObject: TGocciaLibraryValue; const AName: UnicodeString;
  const AValue: TGocciaLibraryValue);
begin
  AEngine.Values.SetProperty(AObject, AName, AValue);
end;

procedure DoSetKey(const AEngine: TGocciaEngineObject; const AObject: TGocciaLibraryValue;
  const AKey: TGocciaLibraryValue; const AValue: TGocciaLibraryValue);
begin
  AEngine.Values.SetProperty(AObject, AKey, AValue);
end;

procedure DoSetIndex(const AEngine: TGocciaEngineObject; const AObject: TGocciaLibraryValue; const AIndex: UInt32;
  const AValue: TGocciaLibraryValue);
begin
  AEngine.Values.SetElement(AObject, AIndex, AValue);
end;

procedure DoHas(const AEngine: TGocciaEngineObject; const AObject: TGocciaLibraryValue; const AName: UnicodeString;
  out AResult: Boolean);
begin
  AResult := AEngine.Values.HasProperty(AObject, AName);
end;

procedure DoHasKey(const AEngine: TGocciaEngineObject; const AObject: TGocciaLibraryValue;
  const AKey: TGocciaLibraryValue; out AResult: Boolean);
begin
  AResult := AEngine.Values.HasProperty(AObject, AKey);
end;

procedure DoDelete(const AEngine: TGocciaEngineObject; const AObject: TGocciaLibraryValue; const AName: UnicodeString;
  out ADeleted: Boolean);
begin
  ADeleted := AEngine.Values.DeleteProperty(AObject, AName);
end;

procedure DoDeleteKey(const AEngine: TGocciaEngineObject; const AObject: TGocciaLibraryValue;
  const AKey: TGocciaLibraryValue; out ADeleted: Boolean);
begin
  ADeleted := AEngine.Values.DeleteProperty(AObject, AKey);
end;

procedure DoKeys(const AEngine: TGocciaEngineObject; const AObject: TGocciaLibraryValue;
  out AResult: TGocciaLibraryValue);
begin
  AResult := AEngine.Values.Keys(AObject);
end;

procedure DoLength(const AEngine: TGocciaEngineObject; const AObject: TGocciaLibraryValue; out ALength: Int64);
begin
  ALength := AEngine.Values.LengthOf(AObject);
end;

procedure DoDefineGlobal(const AEngine: TGocciaEngineObject; const AName: UnicodeString;
  const AValue: TGocciaLibraryValue);
begin
  AEngine.Values.DefineGlobal(AName, AValue);
end;

{ ---- functions ---- }

procedure DoCall(const AEngine: TGocciaEngineObject; const AFunction: TGocciaLibraryValue;
  const ASelf: TGocciaLibraryValue; const AArguments: array of TGocciaLibraryValue; const AResultWanted: Boolean;
  out AResult: TGocciaLibraryValue);
var
  None: TGocciaHandle;
begin
  None := Default(TGocciaHandle);
  try
    if ASelf.IsSet then
      AResult := AEngine.Table.CallFor(AResultWanted, AFunction, ASelf, AArguments)
    else
    begin
      None := AEngine.Values.Undefined;
      AResult := AEngine.Table.CallFor(AResultWanted, AFunction, None, AArguments);
    end;
  finally
    if None.IsSet then
      AEngine.Values.Release(None);
  end;
end;

procedure DoConstruct(const AEngine: TGocciaEngineObject; const AConstructor: TGocciaLibraryValue;
  const AArguments: array of TGocciaLibraryValue; out AResult: TGocciaLibraryValue);
begin
  AResult := AEngine.Values.Construct(AConstructor, AArguments);
end;

{ a script calls a host's function }
procedure CallHost(const AValues: IGocciaValues; AData: Pointer; const AThis: TGocciaHandle;
  const AArgs: array of TGocciaHandle; var ARes: TGocciaHandle);
var
  Target: THostFunction;
  Depth: Integer;
  Arguments: PGocciaLibraryValue;
  Error: PErrorRecord;
  Status: TGocciaLibraryStatus;
begin
  Target := PHostFunction(AData)^;
  Arguments := nil;
  if Length(AArgs) > 0 then
    Arguments := @AArgs[0];
  Error := nil;
  Depth := LeaveToHost;
  Status := Target.Callback(Target.Engine.Number, Target.Data, @AThis, Arguments, Length(AArgs), @ARes, @Error);
  ReturnFromHost(Depth);
  if Status = GOCCIA_OK then
  begin
    FreeError(Error);
    Exit;
  end;
  if Status <> GOCCIA_THROWN then
    raise ECallbackFailure.Create(Status, Error);
  try
    ThrowForCallback(Target.Engine, Error);
  finally
    FreeError(Error);
  end;
end;

procedure CleanUpHost(AData: Pointer);
var
  Target: THostFunction;
  Depth: Integer;
begin
  Target := PHostFunction(AData)^;
  Dispose(PHostFunction(AData));
  if not Assigned(Target.CleanUp) then
    Exit;
  Depth := LeaveToHost;
  Target.CleanUp(Target.Data);
  ReturnFromHost(Depth);
end;

procedure DoNewFunction(const AEngine: TGocciaEngineObject; const AName: UnicodeString; const ALength: Int32;
  const ACallback: TGocciaLibraryFunction; const AData: Pointer; const ACleanUp: TGocciaLibraryCleanUp;
  out AResult: TGocciaLibraryValue);
var
  Target: PHostFunction;
begin
  if ALength < 0 then
    Invalid('length', 'is negative');
  New(Target);
  Target^.Engine := AEngine;
  Target^.Callback := ACallback;
  Target^.Data := AData;
  Target^.CleanUp := ACleanUp;
  try
    AResult := AEngine.Values.NewFunction(AName, ALength, CallHost, Target, CleanUpHost);
  except
    Dispose(Target);
    raise;
  end;
end;

procedure DoThrow(const AEngine: TGocciaEngineObject; const AValue: TGocciaLibraryValue);
begin
  AEngine.Values.Throw(AValue);
end;

procedure DoThrowError(const AEngine: TGocciaEngineObject; const AName: UnicodeString; const AMessage: UnicodeString);
begin
  AEngine.Values.ThrowError(AName, AMessage);
end;

procedure DoFail(const AMessage: UnicodeString);
begin
  raise ELibraryFailure.Create(GOCCIA_CALLBACK_FAILED, AMessage);
end;

procedure DoChargeHostMemory(const AEngine: TGocciaEngineObject; const ABytes: Int64);
var
  Refusal: THeapRefusal;
  Error: PErrorRecord;
  Status: TGocciaLibraryStatus;
begin
  if ABytes < 0 then
    Invalid('bytes', 'is negative');
  try
    AEngine.Table.ChargeHostMemory(ABytes, Refusal);
  except
    on E: EGocciaValueError do
    begin
      { for a callback that passes the error on (ThrowForCallback) }
      Error := nil;
      Failed(E, @Error, Status);
      if Error <> nil then
        Error^.Refusal := Refusal;
      raise ECallbackFailure.Create(Status, Error);
    end;
  end;
end;

{ ---- pointers of the host's ---- }

type
  { what Attach's pointer is: the host's own, and who frees it }
  TTiedPointer = record
    Data: Pointer;
    CleanUp: TGocciaLibraryCleanUp;
  end;
  PTiedPointer = ^TTiedPointer;

procedure CleanUpTied(AData: Pointer);
var
  Tied: TTiedPointer;
  Depth: Integer;
begin
  Tied := PTiedPointer(AData)^;
  Dispose(PTiedPointer(AData));
  if not Assigned(Tied.CleanUp) then
    Exit;
  Depth := LeaveToHost;
  Tied.CleanUp(Tied.Data);
  ReturnFromHost(Depth);
end;

procedure DoAttach(const AEngine: TGocciaEngineObject; const AObject: TGocciaLibraryValue; const ATag: Pointer;
  const APointer: Pointer; const ACleanUp: TGocciaLibraryCleanUp);
var
  Tied: PTiedPointer;
begin
  if APointer = nil then
  begin
    AEngine.Values.Attach(AObject, ATag, nil);
    Exit;
  end;
  New(Tied);
  Tied^.Data := APointer;
  Tied^.CleanUp := ACleanUp;
  try
    AEngine.Values.Attach(AObject, ATag, Tied, CleanUpTied);
  except
    Dispose(Tied);
    raise;
  end;
end;

procedure DoAttached(const AEngine: TGocciaEngineObject; const AObject: TGocciaLibraryValue; const ATag: Pointer;
  out APointer: Pointer);
var
  Tied: PTiedPointer;
begin
  APointer := nil;
  Tied := AEngine.Values.Attached(AObject, ATag);
  if Tied <> nil then
    APointer := Tied^.Data;
end;

{ ---- promises ---- }

procedure DoPromiseNew(const AEngine: TGocciaEngineObject; out APromise: TGocciaLibraryValue;
  out ASettler: TGocciaLibraryValue);
begin
  APromise := AEngine.Values.NewPromise(ASettler);
end;

procedure DoPromiseResolve(const AEngine: TGocciaEngineObject; const ASettler: TGocciaLibraryValue;
  const AValue: TGocciaLibraryValue);
begin
  AEngine.Values.SettlePromise(ASettler, AValue, False);
end;

procedure DoPromiseReject(const AEngine: TGocciaEngineObject; const ASettler: TGocciaLibraryValue;
  const AReason: TGocciaLibraryValue);
begin
  AEngine.Values.SettlePromise(ASettler, AReason, True);
end;

procedure DoPromiseResult(const AEngine: TGocciaEngineObject; const APromise: TGocciaLibraryValue;
  out AState: TGocciaLibraryPromiseState; out AResult: TGocciaLibraryValue);
var
  State: TGocciaPromiseState;
begin
  AResult := AEngine.Values.PromiseResult(APromise, State);
  AState := Ord(State);
end;

{ ---- loading and unloading ---- }

{ The library is unloaded or the process ends. A thread of the host's can still let go of a value then, or wake or stop an
  engine, because exit() on Unix ends no thread before it runs this. So it finds no engine, and on Unix its lock, which
  holds no resource of the system's, stays. Windows has ended the other threads by then. }
procedure ForgetEngines;
var
  Group: Integer;
begin
  for Group := 0 to High(EngineLocks) do
  begin
    {$IFDEF UNIX}
    EnterCriticalSection(EngineLocks[Group]);
    Engines[Group] := nil;
    LeaveCriticalSection(EngineLocks[Group]);
    {$ELSE}
    DoneCriticalSection(EngineLocks[Group]);
    {$ENDIF}
  end;
  {$IFNDEF UNIX}
  DoneCriticalSection(HoldLock);
  {$ENDIF}
end;

procedure MakeLocks;
var
  I: Integer;
begin
  for I := 0 to High(EngineLocks) do
    InitCriticalSection(EngineLocks[I]);
  InitCriticalSection(HoldLock);
  AddExitProc(ForgetEngines);
  SetEngineFaultHook(TellFault);
  {$IFDEF MSWINDOWS}
  ExceptObjProc := @LeaveToProgram;
  {$ENDIF}
end;

begin
  { as Goccia.EngineSwitch does, but for every call: one without an engine can raise on a coroutine's stack too }
  RaiseMaxFrameCount := 0;
  MakeLocks;
  VersionText := UTF8Encode(GetVersion);
end.
