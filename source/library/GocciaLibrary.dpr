library goccia;

{ Free Pascal writes the name above into a Windows library as its file name, and a program linked with the library asks
  for that file: it has to be the output's name in lwpt.toml. }

{ libgoccia: the engine as a shared library for a program written in any language (docs/build-system.md, Shared
  Library). goccia.interface defines what it exports, and Goccia.LibraryExports.inc, generated from it, has the exported
  functions: each checks and converts its parameters and calls the Do routine below that does its work.

  What holds for every function, here in one place (Guarded):

  - It runs under the engine's floating-point settings and gives the host its own back, whichever way it returns
    (Goccia.FloatingPoint), and a host's callback runs under the host's.
  - No exception leaves the library: each becomes a status and an error. An engine fault, after which the engine's
    memory cannot be trusted, ends the process with its diagnostic as in every application (ADR 0201).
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

  Goccia.Core,
  Goccia.Embed,
  Goccia.EngineFault,
  Goccia.EngineSwitch,
  Goccia.FloatingPoint,
  Goccia.Handles,
  Goccia.SourcePipeline,
  Goccia.TextEncoding,
  Goccia.ThreadCleanupRegistry,
  Goccia.Version,
  Goccia.VM;

type
  PPWord = ^PWord;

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
    TimeLimitMs: Int64;
    constructor Create;
  end;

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
    { the group's next engine }
    Next: TGocciaEngineObject;
    destructor Destroy; override;
    procedure DropLine(const AMethod, ALine: UnicodeString);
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
  TGocciaErrorTexts = (etName, etMessage, etStack, etFile);
  TErrorRecord = record
    Status: TGocciaLibraryStatus;
    Line, Column: Int32;
    { held by the error }
    Value: TGocciaHandle;
    Texts: array[TGocciaErrorTexts] of TErrorText;
  end;
  PErrorRecord = ^TErrorRecord;

  { a call that fails with a status of the library's own }
  ELibraryFailure = class(Exception)
  public
    Status: TGocciaLibraryStatus;
    Texts: array[TGocciaErrorTexts] of UnicodeString;
    Line, Column: Integer;
    { held by the exception }
    Thrown: TGocciaHandle;
    constructor Create(const AStatus: TGocciaLibraryStatus; const AMessage: UnicodeString);
    destructor Destroy; override;
  end;

  { a host's callback returned AStatus, which ends the script and is returned from the call that ran it }
  ECallbackFailure = class(Exception)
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

threadvar
  { the engine this thread used last, or nil }
  ThreadEngine: TGocciaEngineObject;
  { the host's settings around the innermost call into the library }
  HostSettings: TGocciaFloatingPointState;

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
  EnterCriticalSection(EngineLocks[Group]);
  AEngine.Next := Engines[Group];
  Engines[Group] := AEngine;
  LeaveCriticalSection(EngineLocks[Group]);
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
  { in this order: the clean-ups that the engine's end runs can still let go of values }
  Engine.Free;
  inherited Destroy;
end;

procedure TGocciaEngineObject.DropLine(const AMethod, ALine: UnicodeString);
begin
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
function NewError(const AStatus: TGocciaLibraryStatus; const ATexts: array of UnicodeString;
  const ALine, AColumn: Integer; const AValue: TGocciaHandle): PErrorRecord;
var
  Size: PtrUInt;
  Text: PAnsiChar;
  Texts: array[TGocciaErrorTexts] of UnicodeString;
  I: TGocciaErrorTexts;
begin
  for I := Low(TGocciaErrorTexts) to High(TGocciaErrorTexts) do
    Texts[I] := ATexts[Ord(I)];
  { no error object: the engine says "Error" }
  if (AStatus >= GOCCIA_TIMEOUT) and (AStatus <= GOCCIA_STOPPED) then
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

{ the status of an exception, set before anything can fail for want of memory, and its error when the caller wants one }
procedure Failed(const AException: Exception; const AError: PGocciaLibraryError; var AStatus: TGocciaLibraryStatus);
var
  Failure: ELibraryFailure;
  Script: EGocciaValueError;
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
    AStatus := Ord(Script.Status);
    if AError <> nil then
      AError^ := NewError(AStatus, [Script.ErrorName, Script.ErrorText, Script.Stack, Script.FileName], Script.Line,
        Script.Column, Script.TakeThrown);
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
    AError^ := NewError(AStatus, ['', UnicodeString(AException.ClassName + ': ' + AException.Message), '', ''], 0, 0,
      Default(TGocciaHandle));
end;

{ Gives back all that the engine's units and Free Pascal's runtime keep for the calling thread, which has no engine.
  Detaching does not finalize thread variables, so the units let go of theirs first. The variables' own place, 84 KiB on
  Linux x64, is the run-time library's and stays until the thread ends. }
procedure ReleaseThread;
begin
  try
    RunThreadvarCleanups;
  except
    on E: Exception do
    begin
      if IsEngineFault(E) then
        AbortOnEngineFault(FAULT_SITE, E);
      { what the thread still holds stays until it ends }
      Exit;
    end;
  end;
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
  HostSettings := Outer;
  if EnginesOnThread = 0 then
    ReleaseThread;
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

procedure GiveText(const AResult: PPAnsiChar; const ALength: PPtrUInt; const AText: UnicodeString);
var
  Size: PtrUInt;
begin
  Size := UTF8CharsLength(PWideChar(AText), Length(AText));
  AResult^ := NewText(Size + 1);
  WriteUTF8Chars(PWideChar(AText), Length(AText), PByte(AResult^));
  AResult^[Size] := #0;
  ALength^ := Size;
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
    end;
    Engine.Engine.ResultForm := grfValue;
    Engine.Engine.OnConsole := Engine.DropLine;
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
begin
  { it refuses inside a call of the engine's, and is whole then }
  Ended := AEngine.Engine;
  Ended.Free;
  AEngine.Engine := nil;
  ThreadEngine := nil;
  RemoveEngine(AEngine);
  AEngine.Free;
end;

procedure DoUsesJit(const AEngine: TGocciaEngineObject; out AResult: Boolean);
begin
  AResult := AEngine.Engine.UsesJit;
end;

{ the engine's kept timers (Goccia.VM) are the only threads that outlive an engine }
function GocciaShutdown: TGocciaLibraryStatus; cdecl;

  procedure Run;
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
    Failure.Status := ABORT_STATUS[AResult.Aborted]
  else if AResult.Thrown.IsSet then
    Failure.Status := GOCCIA_THROWN
  else if AResult.ErrorName <> '' then
    Failure.Status := GOCCIA_NOT_COMPILED;
  Failure.Texts[etName] := AResult.ErrorName;
  if AResult.ErrorIsError or (AResult.ErrorName <> '') then
    Failure.Texts[etMessage] := AResult.ErrorText;
  Failure.Texts[etStack] := AResult.ErrorStack;
  Failure.Texts[etFile] := AResult.ErrorFile;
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
  const AKind: TGocciaLibrarySource; out AResult: TGocciaLibraryValue);
var
  Scope: TGocciaHandleScope;
  Outcome: TGocciaRunResult;
begin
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

{ ---- values ---- }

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

procedure DoTypeOf(const AEngine: TGocciaEngineObject; const AValue: TGocciaLibraryValue;
  out AType: TGocciaLibraryType);
begin
  AType := Ord(AEngine.Values.TypeOf(AValue));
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

procedure DoGlobal(const AEngine: TGocciaEngineObject; out AResult: TGocciaLibraryValue);
begin
  AResult := AEngine.Values.GlobalObject;
end;

procedure DoGet(const AEngine: TGocciaEngineObject; const AObject: TGocciaLibraryValue; const AName: UnicodeString;
  out AResult: TGocciaLibraryValue);
begin
  AResult := AEngine.Values.GetProperty(AObject, AName);
end;

{ ---- functions ---- }

procedure DoCall(const AEngine: TGocciaEngineObject; const AFunction: TGocciaLibraryValue;
  const ASelf: TGocciaLibraryValue; const AArguments: array of TGocciaLibraryValue; out AResult: TGocciaLibraryValue);
var
  None: TGocciaHandle;
begin
  None := Default(TGocciaHandle);
  try
    if ASelf.IsSet then
      AResult := AEngine.Values.Call(AFunction, ASelf, AArguments)
    else
    begin
      None := AEngine.Values.Undefined;
      AResult := AEngine.Values.Call(AFunction, None, AArguments);
    end;
  finally
    if None.IsSet then
      AEngine.Values.Release(None);
  end;
end;

{ a script calls a host's function }
procedure CallHost(const AValues: IGocciaValues; AData: Pointer; const AThis: TGocciaHandle;
  const AArgs: array of TGocciaHandle; var ARes: TGocciaHandle);
var
  Target: THostFunction;
  Own: TGocciaFloatingPointState;
  Arguments: PGocciaLibraryValue;
  Error: PErrorRecord;
  Status: TGocciaLibraryStatus;
  Value: TGocciaHandle;
begin
  Target := PHostFunction(AData)^;
  Arguments := nil;
  if Length(AArgs) > 0 then
    Arguments := @AArgs[0];
  Error := nil;
  LeaveGocciaFloatingPointScope(HostSettings);
  Status := Target.Callback(Target.Engine.Number, Target.Data, @AThis, Arguments, Length(AArgs), @ARes, @Error);
  EnterGocciaFloatingPointScope(Own);
  if Status = GOCCIA_OK then
  begin
    FreeError(Error);
    Exit;
  end;
  if Status <> GOCCIA_THROWN then
    raise ECallbackFailure.Create(Status, Error);
  try
    { the call's own scope holds it from here on }
    if (Error <> nil) and Error^.Value.IsSet and (Error^.Value.EngineNumber = Target.Engine.Number) then
      Value := Error^.Value
    else if Error <> nil then
      { another engine's value means nothing here }
      Value := AValues.NewError('Error', TakeText(Error^.Texts[etMessage].Text, Error^.Texts[etMessage].Length,
        'error'))
    else
      Value := AValues.NewError('Error', 'A function of the host''s failed without saying why');
    AValues.Throw(Value);
  finally
    FreeError(Error);
  end;
end;

procedure CleanUpHost(AData: Pointer);
var
  Target: THostFunction;
  Own: TGocciaFloatingPointState;
begin
  Target := PHostFunction(AData)^;
  Dispose(PHostFunction(AData));
  if not Assigned(Target.CleanUp) then
    Exit;
  LeaveGocciaFloatingPointScope(HostSettings);
  Target.CleanUp(Target.Data);
  EnterGocciaFloatingPointScope(Own);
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
end;

procedure MakeLocks;
var
  I: Integer;
begin
  for I := 0 to High(EngineLocks) do
    InitCriticalSection(EngineLocks[I]);
  AddExitProc(ForgetEngines);
end;

begin
  MakeLocks;
  VersionText := UTF8Encode(GetVersion);
end.
