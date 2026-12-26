library GocciaLibrary;

{ The engine as a shared library for a program written in any language, built by `lwpt build goccia --mode release`
  (lwpt.toml, docs/build-system.md).

  These exports are temporary. They are what the C test program needs (scripts/library/library-test.c), no release
  contains them, and #865 replaces them with the interface #864 designs. Do not add to them for a user, and do not
  build on them.

  What the interface that follows has to keep from here:

  - Each function runs under the engine's floating-point settings and gives the host its own back, whichever way it
    returns (Goccia.FloatingPoint). The scope opens before anything else and closes after everything else, so nothing
    of the runtime runs under the host's settings and nothing the runtime sets stays.
  - No exception leaves the library: each comes back as a status or a nil and a message.
  - An engine belongs to the thread that created it, which has one at a time (#3513). Freeing it gives back all that
    the engine and Free Pascal's runtime keep for that thread, because a host's thread can live on without calling
    the library again, and the library can only give its memory back when it is unloaded if no thread holds any. }

{$I Goccia.inc}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,

  Goccia.Core,
  Goccia.Embed,
  Goccia.FloatingPoint,
  Goccia.ThreadCleanupRegistry,
  Goccia.VM;

const
  { what goccia_engine_run returns }
  RUN_COMPLETED = 0;
  RUN_THREW = 1;
  RUN_REFUSED = 2;

  SOURCE_NAME = 'library-test.js';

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

function ThreadHasEngine: Boolean;
begin
  Result := NurseryStart <> nil;
end;

constructor TGocciaLibraryEngine.Create;
var
  Profile: TLangProfile;
begin
  inherited Create;
  if ThreadHasEngine then
    raise Exception.Create('this thread already has an engine');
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
  try
    if GetCurrentThreadId <> FThread then
      raise Exception.Create('the engine belongs to another thread');
    SetString(Bytes, ASource, ALength);
    Outcome := FEngine.Run(SOURCE_NAME, UTF8Decode(Bytes));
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
      if ASize > 0 then
        StrPLCopy(AMessage, UTF8Encode(E.ClassName + ': ' + E.Message),
          ASize - 1);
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
    Engine.Free;
    RunThreadvarCleanups;
    Result := RUN_COMPLETED;
  except
  end;
end;

{ An engine for the calling thread, or nil with the reason in AMessage, a
  buffer of ASize bytes. }
function EngineCreate(AMessage: PAnsiChar; ASize: SizeUInt): Pointer; cdecl;
var
  Host: TGocciaFloatingPointState;
begin
  EnterGocciaFloatingPointScope(Host);
  Result := CreateEngine(AMessage, ASize);
  if not ThreadHasEngine then
    DetachThread;
  LeaveGocciaFloatingPointScope(Host);
end;

{ Runs ALength bytes of UTF-8 source to the end of its jobs and timers: 0 when
  it completed, 1 when it did not compile or threw, 2 when the library could
  not run it. }
function EngineRun(AEngine: Pointer; ASource: PAnsiChar;
  ALength: SizeUInt): LongInt; cdecl;
var
  Host: TGocciaFloatingPointState;
begin
  EnterGocciaFloatingPointScope(Host);
  Result := TGocciaLibraryEngine(AEngine).Run(ASource, ALength);
  LeaveGocciaFloatingPointScope(Host);
end;

{ The last run's result or error as UTF-8 text. It stays until the engine's
  next run or its end. }
function EngineText(AEngine: Pointer): PAnsiChar; cdecl;
begin
  Result := PAnsiChar(TGocciaLibraryEngine(AEngine).FText);
end;

{ 1 when the JIT compiles the engine's hot code, 0 when the interpreter runs
  all of it. }
function EngineJit(AEngine: Pointer): LongInt; cdecl;
begin
  Result := Ord(JitRunsHere);
end;

{ Frees the engine on its own thread, with everything the library keeps for
  that thread: 0, or 2 when another thread asked. }
function EngineFree(AEngine: Pointer): LongInt; cdecl;
var
  Host: TGocciaFloatingPointState;
begin
  EnterGocciaFloatingPointScope(Host);
  Result := FreeEngine(AEngine);
  if Result = RUN_COMPLETED then
    DetachThread;
  LeaveGocciaFloatingPointScope(Host);
end;

exports
  EngineCreate name 'goccia_engine_create',
  EngineRun name 'goccia_engine_run',
  EngineText name 'goccia_engine_text',
  EngineJit name 'goccia_engine_jit',
  EngineFree name 'goccia_engine_free';

end.
