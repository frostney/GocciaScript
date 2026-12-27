library goccia;

{ Free Pascal writes the name above into a Windows library as its file name, and a program linked with the library asks
  for that file: it has to be the output's name in lwpt.toml. }

{ The engine as a shared library for a program written in any language, built by `lwpt build goccia --mode release`
  (lwpt.toml, docs/build-system.md).

  These exports are temporary. They are what the C test program needs (scripts/library/library-test.c), no release
  contains them, and #865 replaces them with the interface #864 designs. Do not add to them for a user, and do not
  build on them.

  What the interface that follows has to keep from here:

  - Each function runs under the engine's floating-point settings and gives the host its own back, whichever way it
    returns (Goccia.FloatingPoint). The scope opens before anything else and closes after everything else, so nothing
    of the runtime runs under the host's settings and nothing the runtime sets stays.
  - No exception leaves the library: each comes back as a status or a nil and a message. An engine fault, after which
    the engine's memory cannot be trusted, ends the process with its diagnostic as in every application (ADR 0201).
  - An engine belongs to the thread that created it, which can have several (ADR 0387). Freeing its last one gives back
    all that the engines and Free Pascal's runtime keep for that thread, because a host's thread can live on without
    calling the library again, and the library can only give its memory back when it is unloaded if no thread holds
    any. }

{$I Goccia.inc}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,

  Goccia.Core,
  Goccia.Embed,
  Goccia.EngineFault,
  Goccia.EngineSwitch,
  Goccia.FloatingPoint,
  Goccia.TextEncoding,
  Goccia.ThreadCleanupRegistry,
  Goccia.VM;

const
  { what goccia_engine_run returns }
  RUN_COMPLETED = 0;
  RUN_THREW = 1;
  RUN_REFUSED = 2;

  SOURCE_NAME = 'library-test.js';
  { where an engine fault's diagnostic says that it surfaced }
  FAULT_SITE = '<shared library>';

type
  { what a host holds as its engine }
  TGocciaLibraryEngine = class
  private
    FEngine: TGocciaEngine;
    FThread: TThreadID;
    { the last run's result or error, UTF-8 }
    FText: UTF8String;
  public
    constructor Create;
    destructor Destroy; override;
    function Run(const ASource: PAnsiChar; const ALength: SizeUInt): LongInt;
  end;

constructor TGocciaLibraryEngine.Create;
var
  Profile: TLangProfile;
begin
  inherited Create;
  FThread := GetCurrentThreadId;
  FEngine := TGocciaEngine.Create;
  { the whole language }
  Profile := FEngine.Profile;
  Profile.Restricted := False;
  FEngine.Profile := Profile;
  FEngine.ResultForm := grfString;
end;

destructor TGocciaLibraryEngine.Destroy;
begin
  FEngine.Free;
  inherited Destroy;
end;

function TGocciaLibraryEngine.Run(const ASource: PAnsiChar;
  const ALength: SizeUInt): LongInt;
var
  Bytes: UTF8String;
  Outcome: TGocciaRunResult;
begin
  { FText is the owner's, who may be reading it }
  if GetCurrentThreadId <> FThread then
    Exit(RUN_REFUSED);
  try
    { the engine has no text longer than a string can be }
    if ALength > MAX_STRING_LENGTH then
      raise Exception.Create('the source is too long');
    SetString(Bytes, ASource, ALength);
    Outcome := FEngine.Run(SOURCE_NAME, UTF8DecodeKeepingNoncharacters(Bytes));
    if Outcome.Ok then
    begin
      FText := UTF8Encode(Outcome.ResultText);
      Result := RUN_COMPLETED;
    end
    else
    begin
      FText := UTF8Encode(Outcome.ErrorMessage);
      Result := RUN_THREW;
    end;
  except
    on E: Exception do
    begin
      if IsEngineFault(E) then
        AbortOnEngineFault(FAULT_SITE, E);
      FText := UTF8Encode(E.ClassName + ': ' + E.Message);
      Result := RUN_REFUSED;
    end;
  end;
end;

function CreateEngine(const AMessage: PAnsiChar;
  const ASize: SizeUInt): Pointer;
begin
  Result := nil;
  try
    Result := TGocciaLibraryEngine.Create;
  except
    on E: Exception do
    begin
      if IsEngineFault(E) then
        AbortOnEngineFault(FAULT_SITE, E);
      if ASize > 0 then
        StrPLCopy(AMessage, UTF8Encode(E.ClassName + ': ' + E.Message),
          ASize - 1);
    end;
  end;
end;

function FreeEngine(const AEngine: Pointer): LongInt;
var
  Engine: TGocciaLibraryEngine;
begin
  Result := RUN_REFUSED;
  Engine := TGocciaLibraryEngine(AEngine);
  if Engine.FThread <> GetCurrentThreadId then
    Exit;
  try
    { an engine that cannot be freed now stays usable }
    Engine.FEngine.Free;
    Engine.FEngine := nil;
    Engine.Free;
    Result := RUN_COMPLETED;
  except
    on E: Exception do
      if IsEngineFault(E) then
        AbortOnEngineFault(FAULT_SITE, E);
  end;
end;

{ Gives back all that the engine's units and Free Pascal's runtime keep for the
  calling thread, which has no engine any more. Detaching does not finalize
  thread variables, so the units let go of theirs first. The variables' own
  place, 84 KiB on Linux x64, is the system's and stays until the thread ends. }
function ReleaseThread: Boolean;
begin
  Result := False;
  try
    RunThreadvarCleanups;
    Result := True;
  except
    on E: Exception do
      if IsEngineFault(E) then
        AbortOnEngineFault(FAULT_SITE, E);
  end;
  if Result then
    DetachThread;
end;

{ An engine for the calling thread, or nil with the reason in AMessage, a
  buffer of ASize bytes. }
function EngineCreate(const AMessage: PAnsiChar;
  const ASize: SizeUInt): Pointer; cdecl;
var
  Host: TGocciaFloatingPointState;
begin
  EnterGocciaFloatingPointScope(Host);
  Result := CreateEngine(AMessage, ASize);
  if EnginesOnThread = 0 then
    ReleaseThread;
  LeaveGocciaFloatingPointScope(Host);
end;

{ Runs ALength bytes of UTF-8 source to the end of its jobs and timers: 0 when
  it completed, 1 when it did not compile or threw, 2 when the library could
  not run it. On another thread than the engine's it is 2, and nothing else
  changes. }
function EngineRun(const AEngine: Pointer; const ASource: PAnsiChar;
  const ALength: SizeUInt): LongInt; cdecl;
var
  Host: TGocciaFloatingPointState;
begin
  EnterGocciaFloatingPointScope(Host);
  Result := TGocciaLibraryEngine(AEngine).Run(ASource, ALength);
  LeaveGocciaFloatingPointScope(Host);
end;

{ The last run's result or error as UTF-8 text, with its length in ALength,
  because a JavaScript string can hold U+0000. It stays until the engine's next
  run or its end. }
function EngineText(const AEngine: Pointer; out ALength: SizeUInt): PAnsiChar;
  cdecl;
begin
  ALength := Length(TGocciaLibraryEngine(AEngine).FText);
  Result := PAnsiChar(TGocciaLibraryEngine(AEngine).FText);
end;

{ 1 when the JIT compiles the engine's hot code, 0 when the interpreter runs
  all of it. }
function EngineJit(const AEngine: Pointer): LongInt; cdecl;
begin
  Result := 0;
  try
    TGocciaLibraryEngine(AEngine).FEngine.MakeCurrent;
    Result := Ord(JitRunsHere);
  except
    on E: Exception do
      if IsEngineFault(E) then
        AbortOnEngineFault(FAULT_SITE, E);
  end;
end;

{ Frees the engine on its own thread, and with the thread's last one everything
  the library keeps for that thread: 0, or 2 when another thread asked or freeing it failed. }
function EngineFree(const AEngine: Pointer): LongInt; cdecl;
var
  Host: TGocciaFloatingPointState;
begin
  EnterGocciaFloatingPointScope(Host);
  Result := FreeEngine(AEngine);
  if (Result = RUN_COMPLETED) and (EnginesOnThread = 0) and
    not ReleaseThread then
    Result := RUN_REFUSED;
  LeaveGocciaFloatingPointScope(Host);
end;

{ C puts an underscore before a name on macOS, and the compiler exports a name
  given here as it is }
exports
{$IFDEF DARWIN}
  EngineCreate name '_goccia_engine_create',
  EngineRun name '_goccia_engine_run',
  EngineText name '_goccia_engine_text',
  EngineJit name '_goccia_engine_jit',
  EngineFree name '_goccia_engine_free';
{$ELSE}
  EngineCreate name 'goccia_engine_create',
  EngineRun name 'goccia_engine_run',
  EngineText name 'goccia_engine_text',
  EngineJit name 'goccia_engine_jit',
  EngineFree name 'goccia_engine_free';
{$ENDIF}

end.
