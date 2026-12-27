program ValueHandlesTest;

{ A host's counted handles on an engine's values (#2053, docs/embedding.md): what is held stays right over collections, in
  scopes and past them; a stale, foreign or late handle is refused by name on every thread; a host's function gets its
  data and gives it back once; a use runs under the engine's limits; and holding costs the same however much is held.
  Prints "Value handles: passed", and with "cost" as its argument the times of taking and releasing. "held"
  leaves out what measures time and memory, for a small nursery (GOCCIA_NURSERY_KB) or a verified heap. }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.Handles,
  Goccia.HostAPI,
  Goccia.TimingUtils,
  Goccia.VM;

const
  { a constant cost differs by the caches between few and many held; one that grew with them would by a factor of
    100,000 }
  SAME_COST = 25;

type
  { what another thread does with an engine's values }
  TOtherThread = class(TThread)
  private
    FValues: IGocciaValues;
    FHandles: array of TGocciaHandle;
    FTwice: Boolean;
    FEngine: Boolean;
    FReleased: Integer;
    FAgain: Integer;
    { waits before it lets go of this one (0: of none) until FGo }
    FWaitAt: Integer;
    FWaits, FGo: LongInt;
    FStatus: TGocciaValueStatus;
    FFailure: string;
    procedure Refused(const AHandle: TGocciaHandle);
    procedure OwnEngine(const AHandle: TGocciaHandle);
  protected
    procedure Execute; override;
  end;

  TNote = class
    Calls, CleanUps, Refused: Integer;
    Engine: TGocciaEngine;
    Kept: TGocciaHandle;
    Scope: TGocciaHandleScope;
    Stop: IGocciaAbortHandle;
    procedure WriteLine(const AMethod, ALine: UnicodeString);
    function Provide(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
  end;

  { modules of the host's by their names, 'host:a' for A }
  TModules = class
    function Provide(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
  end;

  { the host's own work, which fails to say whether there is any }
  TBrokenWork = class(TGocciaEmbedderWork)
  public
    Broken: Boolean;
    { what HasPending reads through, and how often that was refused }
    Values: IGocciaValues;
    Reads: TGocciaHandle;
    Refused: Integer;
    { what Discard lets go of, through the engine's Values, whose interface it keeps }
    Engine: TGocciaEngine;
    Drops: TGocciaHandle;
    Kept: IGocciaValues;
    Entered: string;
    function HasPending: Boolean; override;
    function Pump(TimeoutMs: Cardinal): Boolean; override;
    procedure Discard; override;
    function Mark: QWord; override;
    procedure DiscardFrom(AMark: QWord); override;
  end;

procedure Check(ACondition: Boolean; const AMessage: string);
begin
  if not ACondition then raise Exception.Create(AMessage);
end;

procedure TNote.WriteLine(const AMethod, ALine: UnicodeString);
begin
  raise EAbort.Create('the console''s');
end;

{ a module that asks for the keys of its own namespace before its exports have their values }
function TNote.Provide(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
begin
  AAnswer.Source := 'import * as self from "host:self"; let name = "none"; try { keysOf(self); } catch (e) { name = e.name; }' +
    ' export const late = 1; export const seen = name;';
  Result := True;
end;

function TModules.Provide(const ASpecifier: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
begin
  { each counts its evaluations }
  AAnswer.Source := 'globalThis.' + Copy(ASpecifier, 6, MaxInt) + ' = (globalThis.' + Copy(ASpecifier, 6, MaxInt) + ' ?? 0) + 1;';
  if ASpecifier = 'host:first' then AAnswer.Source := AAnswer.Source + ' once(); export const x = 7;'
  else if ASpecifier = 'host:over' then AAnswer.Source := 'import { x } from "host:first"; ' + AAnswer.Source + ' export { x };'
  else if ASpecifier = 'host:waits' then AAnswer.Source := AAnswer.Source + ' await 0; await 0; once(); export const x = 7;'
  else if ASpecifier = 'host:after' then AAnswer.Source := 'import { x } from "host:waits"; ' + AAnswer.Source + ' export { x };'
  else AAnswer.Source := AAnswer.Source + ' await 0; await 0; await 0; await 0; export const x = 7;';
  Result := True;
end;

function TBrokenWork.HasPending: Boolean;
begin
  if Broken then raise EAbort.Create('HasPending');
  if Values <> nil then
    try
      Values.GetProperty(Reads, 'spin');
    except on E: EGocciaValueError do if E.Status = gvsRefused then Inc(Refused) end;
  Result := Engine <> nil;
end;

function TBrokenWork.Pump(TimeoutMs: Cardinal): Boolean;
begin
  Result := False;
end;

procedure TBrokenWork.Discard;
var
  R: TGocciaRunResult;
begin
  if Engine = nil then Exit;
  Kept := Engine.Values;
  Kept.Release(Drops);
  Drops := Default(TGocciaHandle);
  R := Engine.Run('/discard.js', '1;');
  if R.Ok then Entered := 'Run' else Inc(Refused);
  try
    Engine.Free;
    Entered := 'Free';
  except on E: EGocciaValueError do if E.Status = gvsRefused then Inc(Refused) end;
  Engine := nil;
end;

function TBrokenWork.Mark: QWord;
begin
  Result := 0;
end;

procedure TBrokenWork.DiscardFrom(AMark: QWord);
begin
end;

procedure Missing(AStatus: TGocciaValueStatus; const AWhat: string);
begin
  raise Exception.Create(AWhat + ' worked instead of failing with status ' + IntToStr(Ord(AStatus)));
end;

procedure Want(AError: EGocciaValueError; AStatus: TGocciaValueStatus; const AWhat: string);
begin
  Check(AError.Status = AStatus, AWhat + ': status ' + IntToStr(Ord(AError.Status)) + ' (' + AError.Message +
    '), not ' + IntToStr(Ord(AStatus)));
end;

{ the loops a test needs are off in the default language }
function NewEngine: TGocciaEngine;
var
  Profile: TLangProfile;
begin
  Result := TGocciaEngine.Create;
  Profile := Result.Profile;
  Profile.ForLoop := True;
  Profile.WhileLoop := True;
  Result.Profile := Profile;
end;

function Eval(AEngine: TGocciaEngine; const ASource: UnicodeString): TGocciaHandle;
var
  R: TGocciaRunResult;
begin
  AEngine.ResultForm := grfValue;
  R := AEngine.Run('/value.js', ASource);
  Check(R.Ok, 'eval: ' + string(R.ErrorMessage));
  Check(R.HasResult and R.Value.IsSet and not R.Thrown.IsSet, 'a run''s value');
  Result := R.Value;
end;

{ ---- other threads ---- }

procedure TOtherThread.Refused(const AHandle: TGocciaHandle);
begin
  try
    FValues.TypeOf(AHandle);
    Missing(FStatus, 'TypeOf on another thread');
  except on E: EGocciaValueError do Want(E, FStatus, 'TypeOf on another thread') end;
  try
    FValues.Retain(AHandle);
    Missing(FStatus, 'Retain on another thread');
  except on E: EGocciaValueError do Want(E, FStatus, 'Retain on another thread') end;
  try
    FValues.NewString('x');
    Missing(FStatus, 'NewString on another thread');
  except on E: EGocciaValueError do Want(E, FStatus, 'NewString on another thread') end;
  try
    FValues.OpenScope;
    Missing(FStatus, 'OpenScope on another thread');
  except on E: EGocciaValueError do Want(E, FStatus, 'OpenScope on another thread') end;
end;

{ an engine of this thread's own refuses the other's handle }
procedure TOtherThread.OwnEngine(const AHandle: TGocciaHandle);
var
  Engine: TGocciaEngine;
  Mine: TGocciaHandle;
begin
  Engine := NewEngine;
  try
    Mine := Engine.Values.NewString('mine');
    try
      Engine.Values.ToText(AHandle);
      Missing(gvsOtherEngine, 'another engine''s handle');
    except on E: EGocciaValueError do Want(E, gvsOtherEngine, 'another engine''s handle') end;
    try
      Engine.Values.Release(AHandle);
      Missing(gvsOtherEngine, 'releasing another engine''s handle');
    except on E: EGocciaValueError do Want(E, gvsOtherEngine, 'releasing another engine''s handle') end;
    try
      Engine.Values.SetProperty(Engine.Values.NewObject, 'x', AHandle);
      Missing(gvsOtherEngine, 'storing another engine''s handle');
    except on E: EGocciaValueError do Want(E, gvsOtherEngine, 'storing another engine''s handle') end;
    { an engine on this thread does not make the other thread's one usable here }
    try
      FValues.TypeOf(AHandle);
      Missing(gvsWrongThread, 'a use beside an engine of its own');
    except on E: EGocciaValueError do Want(E, gvsWrongThread, 'a use beside an engine of its own') end;
    Check(Engine.Values.ToText(Mine) = 'mine', 'its own handle');
  finally
    Engine.Free;
  end;
end;

procedure TOtherThread.Execute;
var
  I: Integer;
begin
  try
    if Length(FHandles) > 0 then Refused(FHandles[0]);
    if FEngine then OwnEngine(FHandles[0]);
    for I := 0 to High(FHandles) do
    begin
      if (I > 0) and (I = FWaitAt) then
      begin
        InterlockedExchange(FWaits, 1);
        while InterlockedCompareExchange(FGo, 0, 0) = 0 do ThreadSwitch;
      end;
      try
        FValues.Release(FHandles[I]);
        Inc(FReleased);
      except on E: EGocciaValueError do begin Want(E, gvsReleased, 'a release'); Inc(FAgain); end; end;
      if FTwice then
        try
          FValues.Release(FHandles[I]);
          Missing(gvsReleased, 'a second release');
        except on E: EGocciaValueError do Want(E, gvsReleased, 'a second release') end;
    end;
  except
    on E: Exception do FFailure := E.Message;
  end;
  InterlockedExchange(FWaits, 1);
end;

function StartOther(const AValues: IGocciaValues; const AHandles: array of TGocciaHandle; ATwice: Boolean;
  AEngine: Boolean = False; AStatus: TGocciaValueStatus = gvsWrongThread; AWaitAt: Integer = 0): TOtherThread;
var
  I: Integer;
begin
  Result := TOtherThread.Create(True);
  Result.FValues := AValues;
  SetLength(Result.FHandles, Length(AHandles));
  for I := 0 to High(AHandles) do Result.FHandles[I] := AHandles[I];
  Result.FTwice := ATwice;
  Result.FStatus := AStatus;
  Result.FEngine := AEngine;
  Result.FWaitAt := AWaitAt;
  Result.Start;
end;

procedure Finish(AThread: TOtherThread; AReleased: Integer; const AWhat: string);
begin
  AThread.WaitFor;
  try
    Check(AThread.FFailure = '', AWhat + ': ' + AThread.FFailure);
    Check(AThread.FReleased = AReleased, AWhat + ': ' + IntToStr(AThread.FReleased) + ' released, not ' +
      IntToStr(AReleased));
  finally
    AThread.Free;
  end;
end;

{ another thread lets half of the handles go while the engine makes, moves and collects values }
procedure CheckReleaseWhileRunning;
const
  COUNT = 20000;
var
  Engine: TGocciaEngine;
  V: IGocciaValues;
  Held, Theirs: array of TGocciaHandle;
  Other: TOtherThread;
  Before: Int64;
  I: Integer;
begin
  Engine := NewEngine;
  try
    V := Engine.Values;
    Before := V.HeldCount;
    SetLength(Held, COUNT);
    SetLength(Theirs, COUNT div 2);
    for I := 0 to COUNT - 1 do Held[I] := V.NewString(UnicodeString('value ' + IntToStr(I)));
    for I := 0 to High(Theirs) do Theirs[I] := Held[I * 2];
    Other := StartOther(V, Theirs, True, True);
    { the engine runs, takes and releases meanwhile }
    for I := 1 to 20 do
      V.Release(Eval(Engine, '(() => { let s = 0; for (let i = 0; i < 20000; i++) s += ({ a: "x" + i }).a.length; return s; })();'));
    Finish(Other, Length(Theirs), 'releases while the engine runs');
    Check(V.HeldCount = Before + COUNT div 2, 'held after the other thread''s releases: ' + IntToStr(V.HeldCount));
    for I := 0 to COUNT div 2 - 1 do
    begin
      Check(V.ToText(Held[I * 2 + 1]) = UnicodeString('value ' + IntToStr(I * 2 + 1)), 'a value that stayed held');
      V.Release(Held[I * 2 + 1]);
    end;
    { every slot is there again }
    for I := 0 to COUNT - 1 do Held[I] := V.NewNumber(I);
    for I := 0 to COUNT - 1 do Check(V.ToNumber(Held[I]) = I, 'a value in a slot used again');
    { both threads let the same holds go: each goes once }
    Other := StartOther(V, Held, False);
    Before := 0;
    for I := COUNT - 1 downto 0 do
      try
        V.Release(Held[I]);
        Inc(Before);
      except on E: EGocciaValueError do Want(E, gvsReleased, 'a release from both threads') end;
    Other.WaitFor;
    Check(Other.FFailure = '', 'releases from both threads: ' + Other.FFailure);
    Check(Other.FReleased + Before = COUNT, 'releases from both threads: ' + IntToStr(Other.FReleased + Before));
    Other.Free;
    Check(V.HeldCount = 0, 'held after both threads'' releases: ' + IntToStr(V.HeldCount));
  finally
    Engine.Free;
  end;
end;

type
  { lets go of what the engine's thread hands over, at once }
  TReleaser = class(TThread)
  private
    FValues: IGocciaValues;
    FRing: array of TGocciaHandle;
    FReady: LongInt;
    FFailure: string;
  protected
    procedure Execute; override;
  end;

procedure TReleaser.Execute;
var
  I: Integer;
begin
  try
    for I := 0 to High(FRing) do
    begin
      while FReady <= I do ThreadSwitch;
      ReadBarrier;
      FValues.Release(FRing[I]);
    end;
  except
    on E: Exception do FFailure := E.Message;
  end;
end;

{ slots come back from the other thread while this one takes, frees and takes them again: no slot is ever two handles' }
procedure CheckSlotsUsedAgain;
const
  COUNT = 300000;
  WINDOW = 64;
var
  Engine: TGocciaEngine;
  V: IGocciaValues;
  Other: TReleaser;
  Mine: array[0..WINDOW - 1] of TGocciaHandle;
  I, J: Integer;
begin
  Engine := NewEngine;
  try
    V := Engine.Values;
    Other := TReleaser.Create(True);
    try
      Other.FValues := V;
      SetLength(Other.FRing, COUNT);
      for J := 0 to WINDOW - 1 do Mine[J] := V.NewNumber(-J);
      Other.Start;
      for I := 0 to COUNT - 1 do
      begin
        Other.FRing[I] := V.NewNumber(I);
        System.WriteBarrier;
        Other.FReady := I + 1;
        J := I mod WINDOW;
        if V.ToNumber(Mine[J]) <> -J then raise Exception.Create('a slot was given twice, at ' + IntToStr(I));
        { this thread's own free slots, beside those that come back }
        V.Release(Mine[J]);
        Mine[J] := V.NewNumber(-J);
      end;
      Other.WaitFor;
      Check(Other.FFailure = '', 'releases of a ring: ' + Other.FFailure);
      Check(V.HeldCount = WINDOW, 'held after a ring of releases: ' + IntToStr(V.HeldCount));
      for J := 0 to WINDOW - 1 do Check(V.ToNumber(Mine[J]) = -J, 'a value held throughout');
    finally
      { it waits for no more when this thread failed }
      Other.FReady := COUNT;
      Other.WaitFor;
      Other.Free;
    end;
  finally
    Engine.Free;
  end;
end;

{ the engine ends while another thread lets go of its handles: that thread has let some go, holds the rest, and goes on as
  this one begins to free the engine }
procedure CheckReleaseAcrossTheEnd;
const
  COUNT = 50000;
var
  Engine: TGocciaEngine;
  V: IGocciaValues;
  Handles: array of TGocciaHandle;
  Other: TOtherThread;
  I, Round: Integer;
begin
  for Round := 1 to 5 do
  begin
    Engine := NewEngine;
    try
      V := Engine.Values;
      Handles := nil;
      SetLength(Handles, COUNT);
      for I := 0 to COUNT - 1 do Handles[I] := V.NewNumber(I);
      Other := StartOther(V, Handles, False, False, gvsWrongThread, COUNT div 10 * Round);
      while InterlockedCompareExchange(Other.FWaits, 0, 0) = 0 do ThreadSwitch;
      InterlockedExchange(Other.FGo, 1);
    finally
      Engine.Free;
    end;
    Finish(Other, COUNT, 'releases across the engine''s end');
    V := nil;
  end;
end;

type
  TEngineUse = procedure(AEngine: TGocciaEngine);

  { the first use of an engine made on another thread }
  TWrongThread = class(TThread)
  private
    FEngine: TGocciaEngine;
    FHandle: TGocciaHandle;
    FFailure: string;
    procedure Refused(const AWhat: string; AUse: TEngineUse);
    procedure UseEngine;
  protected
    procedure Execute; override;
  end;

procedure TWrongThread.Refused(const AWhat: string; AUse: TEngineUse);
begin
  try
    AUse(FEngine);
    Missing(gvsWrongThread, AWhat + ' on another thread');
  except on E: EGocciaValueError do Want(E, gvsWrongThread, AWhat + ' on another thread') end;
end;

procedure RunsArtifact(AEngine: TGocciaEngine);
begin
  AEngine.RunArtifact('/other.gbc', 'x');
end;

procedure Compiles(AEngine: TGocciaEngine);
var
  Bytes: TBytes;
  R: TGocciaRunResult;
begin
  AEngine.CompileArtifact('/other.js', '1;', Bytes, R);
end;

procedure Captures(AEngine: TGocciaEngine);
begin
  AEngine.CaptureAbortHandle;
end;

procedure Wakes(AEngine: TGocciaEngine);
begin
  AEngine.WakeHandle;
end;

procedure ReadsMemory(AEngine: TGocciaEngine);
begin
  AEngine.Memory;
end;

procedure SetsRoot(AEngine: TGocciaEngine);
begin
  AEngine.ProjectRoot := '/';
end;

procedure SetsWork(AEngine: TGocciaEngine);
begin
  AEngine.SetHostWork(nil);
end;

procedure DefinesModule(AEngine: TGocciaEngine);
var
  Err: UnicodeString;
begin
  AEngine.DefineInlineVirtualModule('host:a=1', '/', Err);
end;

procedure EndsTests(AEngine: TGocciaEngine);
begin
  AEngine.EndTests;
end;

procedure Frees(AEngine: TGocciaEngine);
begin
  AEngine.Free;
end;

procedure DescribesError(AEngine: TGocciaEngine);
var
  R: TGocciaRunResult;
begin
  AEngine.DescribeHostError(R);
end;

procedure ReadsLateError(AEngine: TGocciaEngine);
begin
  AEngine.LateError;
end;

{ beside an engine of its own, whose state the other one's would be taken for }
procedure TWrongThread.Execute;
var
  Mine: TGocciaEngine;
  Err: UnicodeString;
  R: TGocciaRunResult;
begin
  Mine := NewEngine;
  try
    Err := '';
    Mine.InjectDataGlobals('{', '.json', '/broken.json', Err);
    UseEngine;
    if FFailure = '' then
      try
        Check(Mine.DescribeHostError(R) and (R.ErrorMessage <> ''), 'this thread''s own host error');
        Check(Mine.Values.ToNumber(Eval(Mine, '3;')) = 3, 'this thread''s own engine');
      except on E: Exception do FFailure := E.Message end;
  finally
    Mine.Free;
  end;
end;

procedure TWrongThread.UseEngine;
begin
  try
    try
      FEngine.Values.NewNumber(1);
      Missing(gvsWrongThread, 'Values on another thread');
    except on E: EGocciaValueError do Want(E, gvsWrongThread, 'Values on another thread') end;
    try
      FEngine.Run('/other.js', '1;');
      Missing(gvsWrongThread, 'Run on another thread');
    except on E: EGocciaValueError do Want(E, gvsWrongThread, 'Run on another thread') end;
    try
      FEngine.Call(FHandle, FHandle, []);
      Missing(gvsWrongThread, 'Call on another thread');
    except on E: EGocciaValueError do Want(E, gvsWrongThread, 'Call on another thread') end;
    Refused('RunArtifact', @RunsArtifact);
    Refused('CompileArtifact', @Compiles);
    Refused('CaptureAbortHandle', @Captures);
    Refused('WakeHandle', @Wakes);
    Refused('Memory', @ReadsMemory);
    Refused('ProjectRoot', @SetsRoot);
    Refused('SetHostWork', @SetsWork);
    Refused('DefineInlineVirtualModule', @DefinesModule);
    Refused('EndTests', @EndsTests);
    Refused('DescribeHostError', @DescribesError);
    Refused('LateError', @ReadsLateError);
    Refused('Free', @Frees);
  except
    on E: Exception do FFailure := E.Message;
  end;
end;

procedure CheckOwner;
var
  Engine: TGocciaEngine;
  Other: TWrongThread;
  Err: UnicodeString;
begin
  Engine := NewEngine;
  try
    Err := '';
    Check(Engine.PrepareHost(Err), 'PrepareHost');
    Other := TWrongThread.Create(True);
    Other.FEngine := Engine;
    Other.Start;
    Other.WaitFor;
    Check(Other.FFailure = '', 'the first use on another thread: ' + Other.FFailure);
    Other.Free;
    Check(Engine.Values.ToNumber(Engine.Values.NewNumber(2)) = 2, 'the owner''s first use');
  finally
    Engine.Free;
  end;
end;

procedure CheckRefusals;
var
  Engine: TGocciaEngine;
  V: IGocciaValues;
  H, Again, None, Late: TGocciaHandle;
  S, Inner, Never: TGocciaHandleScope;
begin
  Engine := NewEngine;
  try
    V := Engine.Values;
    H := V.NewString('once');
    V.Retain(H);
    V.Release(H);
    Check(V.ToText(H) = 'once', 'a handle with one hold left');
    V.Release(H);
    try
      V.Release(H);
      Missing(gvsReleased, 'a double release');
    except on E: EGocciaValueError do Want(E, gvsReleased, 'a double release') end;
    { the slot has another value now, which the stale handle does not reach }
    Again := V.NewString('twice');
    try
      V.ToText(H);
      Missing(gvsReleased, 'a stale handle');
    except on E: EGocciaValueError do Want(E, gvsReleased, 'a stale handle') end;
    try
      V.Release(H);
      Missing(gvsReleased, 'releasing a stale handle');
    except on E: EGocciaValueError do Want(E, gvsReleased, 'releasing a stale handle') end;
    Check(V.ToText(Again) = 'twice', 'the slot''s new value');
    None := Default(TGocciaHandle);
    Check(not None.IsSet, 'no handle');
    V.Release(None);
    try
      V.TypeOf(None);
      Missing(gvsUnset, 'no handle');
    except on E: EGocciaValueError do Want(E, gvsUnset, 'no handle') end;
    { scopes }
    S := V.OpenScope;
    H := V.NewObject;
    Inner := V.OpenScope;
    V.CloseScope(S);
    try
      V.TypeOf(H);
      Missing(gvsReleased, 'a closed scope''s handle');
    except on E: EGocciaValueError do Want(E, gvsReleased, 'a closed scope''s handle') end;
    try
      V.CloseScope(Inner);
      Missing(gvsReleased, 'closing a scope that went with the one around it');
    except on E: EGocciaValueError do Want(E, gvsReleased, 'closing a scope that went with the one around it') end;
    try
      V.CloseScope(S);
      Missing(gvsReleased, 'closing a scope twice');
    except on E: EGocciaValueError do Want(E, gvsReleased, 'closing a scope twice') end;
    Never := Default(TGocciaHandleScope);
    try
      V.CloseScope(Never);
      Missing(gvsUnset, 'no scope');
    except on E: EGocciaValueError do Want(E, gvsUnset, 'no scope') end;
    try
      V.NewError('CustomError', 'x');
      Missing(gvsRefused, 'an unknown error');
    except on E: EGocciaValueError do Want(E, gvsRefused, 'an unknown error') end;
    try
      V.NewFunction('none', 0, nil);
      Missing(gvsRefused, 'no function');
    except on E: EGocciaValueError do Want(E, gvsRefused, 'no function') end;
    Late := V.NewString('late');
  finally
    Engine.Free;
  end;
  { after the engine }
  try
    V.ToText(Late);
    Missing(gvsEngineEnded, 'a use after the engine ended');
  except on E: EGocciaValueError do Want(E, gvsEngineEnded, 'a use after the engine ended') end;
  try
    V.NewObject;
    Missing(gvsEngineEnded, 'making after the engine ended');
  except on E: EGocciaValueError do Want(E, gvsEngineEnded, 'making after the engine ended') end;
  try
    V.HeldCount;
    Missing(gvsEngineEnded, 'counting after the engine ended');
  except on E: EGocciaValueError do Want(E, gvsEngineEnded, 'counting after the engine ended') end;
  V.Release(Late);
  V.Release(Late);
  Finish(StartOther(V, [Late], False, False, gvsEngineEnded), 1, 'a thread after the engine ended');
  { the thread's next engine does not make them usable }
  Engine := NewEngine;
  try
    Engine.Values.NewString('next');
    try
      V.ToText(Late);
      Missing(gvsEngineEnded, 'a use beside the next engine');
    except on E: EGocciaValueError do Want(E, gvsEngineEnded, 'a use beside the next engine') end;
    try
      Engine.Values.ToText(Late);
      Missing(gvsOtherEngine, 'the last engine''s handle');
    except on E: EGocciaValueError do Want(E, gvsOtherEngine, 'the last engine''s handle') end;
  finally
    Engine.Free;
  end;
end;

{ ---- collections ---- }

procedure Collect;
begin
  CollectMinor;
  CollectMajor;
end;

{ held values under a collection at every allocation, with the heap verified }
procedure CheckHeldUnderStress;
const
  ROUNDS = 40;
var
  Engine: TGocciaEngine;
  V: IGocciaValues;
  Kept: array of TGocciaHandle;
  Outer, Middle, Inner: TGocciaHandleScope;
  O, A, S, T: TGocciaHandle;
  I, J: Integer;
  Text: UnicodeString;
  Minors: Integer;
  Verified, Stressed: Boolean;
begin
  Engine := NewEngine;
  try
    V := Engine.Values;
    SetLength(Kept, ROUNDS);
    Minors := GCMinorCount;
    Verified := GCVerify;
    Stressed := GCStress;
    GCVerify := True;
    GCStress := True;
    try
      for I := 0 to ROUNDS - 1 do
      begin
        Outer := V.OpenScope;
        O := V.NewObject;
        V.SetProperty(O, 'index', V.NewNumber(I));
        Middle := V.OpenScope;
        A := V.NewArray([V.NewString(UnicodeString('first ' + IntToStr(I))), O, V.NewBytes(TBytes.Create(1, 2, Byte(I)))]);
        for J := 0 to 3 do
        begin
          Inner := V.OpenScope;
          S := V.NewString(UnicodeString('inner ' + IntToStr(J)));
          V.SetElement(A, 3 + J, S);
          T := V.GetProperty(V.GetElement(A, 1), 'index');
          Check(V.ToNumber(T) = I, 'a nested value');
          V.CloseScope(Inner);
        end;
        { A stays past the scope it was made in, then past the outer one }
        V.CloseScope(Middle, A);
        Check(V.LengthOf(A) = 7, 'an array kept from a scope');
        Check(V.ToNumber(V.GetProperty(O, 'index')) = I, 'an outer scope''s object');
        V.CloseScope(Outer, A);
        Kept[I] := A;
      end;
      for I := 0 to ROUNDS - 1 do
      begin
        Outer := V.OpenScope;
        Text := UnicodeString('["first ' + IntToStr(I) + '",{"index":' + IntToStr(I) + '},{"0":1,"1":2,"2":' + IntToStr(I) +
          '},"inner 0","inner 1","inner 2","inner 3"]');
        Check(V.ToJSON(Kept[I]) = Text, 'a kept value over the collections: ' + string(V.ToJSON(Kept[I])));
        V.CloseScope(Outer);
      end;
    finally
      GCStress := Stressed;
      GCVerify := Verified;
    end;
    Check(GCMinorCount - Minors > ROUNDS * 10, 'the stress collected ' + IntToStr(GCMinorCount - Minors) + ' times');
    Check(V.HeldCount = ROUNDS, 'what the scopes left: ' + IntToStr(V.HeldCount));
    for I := 0 to ROUNDS - 1 do V.Release(Kept[I]);
    Check(V.HeldCount = 0, 'nothing held');
  finally
    Engine.Free;
  end;
end;

{ a value lives as long as it is held, and no longer }
procedure CheckLifetime;
const
  SIZE = 1000000;
var
  Engine: TGocciaEngine;
  V: IGocciaValues;
  H: TGocciaHandle;
  Before: Int64;
  Bytes: TBytes;
  I: Integer;
begin
  Engine := NewEngine;
  try
    V := Engine.Values;
    Bytes := nil;
    SetLength(Bytes, SIZE);
    Collect;
    Before := HeapUsedBytes;
    H := V.NewBytes(Bytes);
    for I := 1 to 5 do Collect;
    Check(HeapUsedBytes - Before >= SIZE, 'a held value was collected');
    Check(Length(V.ToBytes(H)) = SIZE, 'its bytes');
    V.Release(H);
    Collect;
    Check(HeapUsedBytes - Before < SIZE div 10, 'a released value stayed');
  finally
    Engine.Free;
  end;
end;

{ ---- values ---- }

procedure CheckValues;
var
  Engine: TGocciaEngine;
  V: IGocciaValues;
  S: TGocciaHandleScope;
  O, A, F, K, B: TGocciaHandle;
  Bytes: TBytes;
begin
  Engine := NewEngine;
  try
    V := Engine.Values;
    S := V.OpenScope;
    Check(V.TypeOf(V.Undefined) = gvtUndefined, 'undefined');
    Check(V.TypeOf(V.Null) = gvtNull, 'null');
    Check((V.TypeOf(V.NewBoolean(True)) = gvtBoolean) and V.ToBoolean(V.NewBoolean(True)), 'true');
    Check((V.TypeOf(V.NewNumber(1.5)) = gvtNumber) and (V.ToNumber(V.NewNumber(1.5)) = 1.5), 'a number');
    Check((V.TypeOf(V.NewString('a'#0#$D800)) = gvtString) and (V.ToText(V.NewString('a'#0#$D800)) = 'a'#0#$D800),
      'a string with a null and a lone surrogate');
    Check(V.TypeOf(V.NewBigInt(5)) = gvtBigInt, 'a BigInt');
    Check(V.ToBigIntText(V.NewBigInt('-123456789012345678901234567890')) = '-123456789012345678901234567890', 'a large BigInt');
    Check(V.ToBigInt64(V.NewBigInt(Low(Int64))) = Low(Int64), 'the lowest Int64');
    Check(V.ToBigInt64(V.NewBigInt('18446744073709551617')) = 1, 'the low 64 bits');
    Check(V.TypeOf(Eval(Engine, 'Symbol("s")')) = gvtSymbol, 'a Symbol');
    Check(V.TypeOf(V.GetProperty(V.GlobalObject, 'Math')) = gvtObject, 'the global object');
    Check(V.StrictEquals(V.NewString('ab'), V.NewString('ab')) and not V.StrictEquals(V.NewNumber(1), V.NewString('1')) and
      not V.StrictEquals(V.NewObject, V.NewObject), '===');
    { conversions }
    Check(V.ToNumber(V.NewString(' 12 ')) = 12, 'a string to a number');
    Check(V.ToText(V.NewNumber(0.1)) = '0.1', 'a number to a string');
    Check(V.ToText(V.Null) = 'null', 'null to a string');
    Check(not V.ToBoolean(V.NewString('')) and V.ToBoolean(V.NewObject), 'truth');
    Check(V.ToBigInt64(V.NewBoolean(True)) = 1, 'true to a BigInt');
    Check(V.ToNumber(Eval(Engine, '({ valueOf() { return 7; } });')) = 7, 'valueOf');
    Check(V.ToText(Eval(Engine, '({ toString() { return "me"; } });')) = 'me', 'toString');
    Check(V.ToText(Eval(Engine, '({ [Symbol.toPrimitive](hint) { return hint; } });')) = 'string', 'Symbol.toPrimitive');
    { objects }
    O := V.NewObject;
    V.SetProperty(O, 'name', V.NewString('goccia'));
    Check(V.HasProperty(O, 'name') and V.HasProperty(O, 'toString') and not V.HasProperty(O, 'other'), 'HasProperty');
    Check(V.ToJSON(V.Keys(O)) = '["name"]', 'Keys');
    Check(V.DeleteProperty(O, 'name') and not V.HasProperty(O, 'name'), 'DeleteProperty');
    K := Eval(Engine, 'Symbol.for("key")');
    V.SetProperty(O, K, V.NewNumber(3));
    Check((V.ToNumber(V.GetProperty(O, K)) = 3) and V.HasProperty(O, K) and V.DeleteProperty(O, K), 'a Symbol key');
    Check(V.TypeOf(V.GetProperty(V.NewString('text'), 'length')) = gvtNumber, 'a string''s property');
    { DeleteProperty of a frozen object's property says no; SetProperty throws }
    O := Eval(Engine, 'Object.freeze({ a: 1 });');
    Check(not V.DeleteProperty(O, 'a'), 'a frozen property');
    try
      V.SetProperty(O, 'a', V.Null);
      Missing(gvsThrown, 'a frozen object''s property set');
    except on E: EGocciaValueError do begin Want(E, gvsThrown, 'a frozen object'); Check(E.ErrorName = 'TypeError', 'its name'); end; end;
    { arrays }
    A := V.NewArray([V.NewNumber(1), V.Null]);
    V.SetElement(A, 2, V.NewString('x'));
    Check(V.IsArray(A) and not V.IsArray(O) and (V.LengthOf(A) = 3), 'an array');
    Check(V.ToJSON(A) = '[1,null,"x"]', 'its elements');
    Check(V.IsArray(Eval(Engine, 'new Proxy([], {});')), 'a proxy of an array');
    try
      V.IsArray(Eval(Engine, 'const r = Proxy.revocable([], {}); r.revoke(); r.proxy;'));
      Missing(gvsThrown, 'a revoked proxy');
    except on E: EGocciaValueError do Want(E, gvsThrown, 'a revoked proxy') end;
    { bytes }
    Bytes := TBytes.Create(1, 2, 255);
    B := V.NewBytes(Bytes);
    Bytes[0] := 9;
    Check(V.IsBytes(B) and (V.ToJSON(Eval(Engine, '[...new Uint8Array(2)]')) = '[0,0]'), 'bytes');
    Check(V.IsInstanceOf(B, V.GetProperty(V.GlobalObject, 'Uint8Array')), 'a Uint8Array');
    Check((Length(V.ToBytes(B)) = 3) and (V.ToBytes(B)[0] = 1) and (V.ToBytes(B)[2] = 255), 'a copy of the bytes');
    Check(V.ToBytes(Eval(Engine, 'new DataView(new Uint8Array([4, 5, 6]).buffer, 1);'))[1] = 6, 'a DataView''s bytes');
    Check(V.ToBytes(Eval(Engine, 'new Uint8Array([4, 5]).buffer;'))[1] = 5, 'an ArrayBuffer''s bytes');
    Check(V.ToBytes(Eval(Engine, 'new Uint16Array([1, 2]);'))[2] = 2, 'a wider array''s bytes');
    try
      V.ToBytes(A);
      Missing(gvsThrown, 'an array''s bytes');
    except on E: EGocciaValueError do Want(E, gvsThrown, 'an array''s bytes') end;
    Check(Length(V.ToBytes(Eval(Engine, 'new Uint8Array(0);'))) = 0, 'no bytes');
    try
      V.ToBytes(Eval(Engine, 'const gone = new Uint8Array(4); gone.buffer.transfer(); gone;'));
      Missing(gvsThrown, 'a detached view''s bytes');
    except on E: EGocciaValueError do Check(E.ErrorName = 'TypeError', 'a detached view''s bytes') end;
    try
      V.ToBytes(Eval(Engine, 'const small = new ArrayBuffer(8, { maxByteLength: 8 }); const view = new Uint8Array(small, 4, 4); small.resize(2); view;'));
      Missing(gvsThrown, 'the bytes of a view past its buffer');
    except on E: EGocciaValueError do Check(E.ErrorName = 'TypeError', 'the bytes of a view past its buffer') end;
    { errors, JSON }
    O := V.NewError('RangeError', 'too far');
    Check(V.IsError(O) and not V.IsError(A) and (V.ToText(O) = 'RangeError: too far'), 'an error');
    Check(V.ToJSON(V.ParseJSON('{"a":[1,2,{"b":null}]}')) = '{"a":[1,2,{"b":null}]}', 'JSON');
    Check(V.ToJSON(V.Undefined) = '', 'what JSON leaves out');
    try
      V.ParseJSON('{');
      Missing(gvsThrown, 'wrong JSON');
    except on E: EGocciaValueError do Check((E.Status = gvsThrown) and (E.ErrorName = 'SyntaxError'), 'wrong JSON') end;
    try
      V.NewBigInt('five');
      Missing(gvsThrown, 'a BigInt of a word');
    except on E: EGocciaValueError do Check(E.ErrorName = 'SyntaxError', 'a BigInt of a word') end;
    { calls }
    F := Eval(Engine, '({ f(a, b) { return this.base + a * b; } }).f;');
    O := Eval(Engine, '({ base: 100 });');
    Check(V.TypeOf(F) = gvtFunction, 'a function');
    Check(V.ToNumber(V.Call(F, O, [V.NewNumber(6), V.NewNumber(7)])) = 142, 'a call');
    A := V.Construct(V.GetProperty(V.GlobalObject, 'Array'), [V.NewNumber(3)]);
    Check(V.LengthOf(A) = 3, 'new Array(3)');
    try
      V.Construct(Eval(Engine, '(() => 1);'), []);
      Missing(gvsThrown, 'a constructed arrow function');
    except on E: EGocciaValueError do Check(E.ErrorName = 'TypeError', 'a constructed arrow function') end;
    try
      V.Call(O, V.Undefined, []);
      Missing(gvsThrown, 'a called object');
    except on E: EGocciaValueError do Check(E.ErrorName = 'TypeError', 'a called object') end;
    { globals }
    V.DefineGlobal('answer', V.NewNumber(42));
    Check(V.ToNumber(Eval(Engine, 'answer;')) = 42, 'a defined global');
    try
      V.DefineGlobal('Math', V.Null);
      Missing(gvsThrown, 'a built-in''s name');
    except on E: EGocciaValueError do Check(E.ErrorName = 'TypeError', 'a built-in''s name') end;
    { raw values }
    Check(V.ToNumber(V.FromRaw(V.ToRaw(V.NewNumber(2)))) = 2, 'a raw value');
    V.CloseScope(S);
    Check(V.HeldCount = 0, 'nothing held after the scope: ' + IntToStr(V.HeldCount));
  finally
    Engine.Free;
  end;
end;

{ ---- what a script does to a use ---- }

procedure Nothing(const AValues: IGocciaValues; AData: Pointer; const AThis: TGocciaHandle;
  const AArgs: array of TGocciaHandle; var ARes: TGocciaHandle);
begin
  Inc(TNote(AData).Calls);
end;

{ answers whatever its argument did }
procedure Swallows(const AValues: IGocciaValues; AData: Pointer; const AThis: TGocciaHandle;
  const AArgs: array of TGocciaHandle; var ARes: TGocciaHandle);
begin
  try
    AValues.Call(AArgs[0], AValues.Undefined, []);
  except
    on EGocciaValueError do ;
    on EAbort do ;
  end;
  ARes := AValues.NewNumber(1);
end;

procedure CheckScriptErrors;
var
  Engine: TGocciaEngine;
  V: IGocciaValues;
  S: TGocciaHandleScope;
  O, A, Kept: TGocciaHandle;
  R: TGocciaRunResult;
  Held: Int64;
  Note: TNote;
begin
  Engine := NewEngine;
  try
    V := Engine.Values;
    S := V.OpenScope;
    O := Eval(Engine, 'const boom = { valueOf() { throw new RangeError("not a number"); }, toString() { throw 7; } }; boom;');
    try
      V.ToNumber(O);
      Missing(gvsThrown, 'a valueOf that throws');
    except
      on E: EGocciaValueError do
      begin
        Want(E, gvsThrown, 'a valueOf that throws');
        Check((E.ErrorName = 'RangeError') and (E.ErrorText = 'not a number'), 'its error');
        Check((E.Message = 'RangeError: not a number') and (Pos('valueOf', string(E.Stack)) > 0), 'its text and stack: ' + string(E.Stack));
        Check((E.Line = 1) and (Pos('value.js', string(E.FileName)) > 0), 'its place');
        Check(V.IsError(E.Thrown) and (V.ToText(V.GetProperty(E.Thrown, 'message')) = 'not a number'), 'the thrown value');
        Kept := E.Thrown;
        V.Retain(Kept);
      end;
    end;
    Check(V.IsError(Kept), 'a thrown value kept past its exception');
    V.Release(Kept);
    try
      V.TypeOf(Kept);
      Missing(gvsReleased, 'a thrown value after its exception');
    except on E: EGocciaValueError do Want(E, gvsReleased, 'a thrown value after its exception') end;
    try
      V.ToText(O);
      Missing(gvsThrown, 'a toString that throws');
    except on E: EGocciaValueError do Check((V.ToNumber(E.Thrown) = 7) and (E.ErrorName = '') and (E.ErrorText = '7'), 'a thrown number') end;
    { a Symbol has no string }
    try
      V.ToText(Eval(Engine, 'Symbol();'));
      Missing(gvsThrown, 'a Symbol''s text');
    except on E: EGocciaValueError do Check(E.ErrorName = 'TypeError', 'a Symbol''s text') end;
    { a getter, a proxy's trap }
    try
      V.GetProperty(Eval(Engine, '({ get a() { throw new Error("getter"); } });'), 'a');
      Missing(gvsThrown, 'a getter that throws');
    except on E: EGocciaValueError do Check(E.ErrorText = 'getter', 'a getter that throws') end;
    try
      V.HasProperty(Eval(Engine, 'new Proxy({}, { has() { throw new Error("trap"); } });'), 'a');
      Missing(gvsThrown, 'a trap that throws');
    except on E: EGocciaValueError do Check(E.ErrorText = 'trap', 'a trap that throws') end;
    { limits }
    O := Eval(Engine, '({ valueOf() { for (;;) {} } });');
    Engine.TimeoutMs := 50;
    try
      V.ToNumber(O);
      Missing(gvsTimeout, 'a valueOf that never ends');
    except on E: EGocciaValueError do begin Want(E, gvsTimeout, 'a valueOf that never ends'); Check(not E.Thrown.IsSet, 'a limit''s value'); end; end;
    Engine.TimeoutMs := 0;
    Engine.MaxInstructions := 10000;
    try
      V.ToNumber(O);
      Missing(gvsInstructionLimit, 'a valueOf past its instructions');
    except on E: EGocciaValueError do Want(E, gvsInstructionLimit, 'a valueOf past its instructions') end;
    Engine.MaxInstructions := 0;
    { a job that the use left spends the limit after the use threw: the limit is what the host gets, and the thrown value
      is let go }
    O := Eval(Engine, '({ get a() { Promise.resolve().then(() => { for (;;) {} }); throw { some: "object" }; } });');
    Held := V.HeldCount;
    Engine.MaxInstructions := 10000;
    try
      V.GetProperty(O, 'a');
      Missing(gvsInstructionLimit, 'a job past its instructions');
    except on E: EGocciaValueError do begin Want(E, gvsInstructionLimit, 'a job past its instructions'); Check(not E.Thrown.IsSet, 'its value'); end; end;
    Engine.MaxInstructions := 0;
    Check(V.HeldCount = Held, 'held after a limit took an exception''s place: ' + IntToStr(V.HeldCount - Held));
    { a call that answers, though a limit ended what it ran: an async function's promise, a host's function that caught
      the limit }
    V.DefineGlobal('swallow', V.NewFunction('swallow', 1, Swallows));
    for A in [Eval(Engine, '(async () => { for (;;) {} });'), Eval(Engine, '(() => swallow(() => { for (;;) {} }));'),
      Eval(Engine, '(() => { try { return swallow(async () => { for (;;) {} }); } catch { return 1; } });')] do
    begin
      Held := V.HeldCount;
      Engine.MaxInstructions := 10000;
      try
        V.Call(A, V.Undefined, []);
        Missing(gvsInstructionLimit, 'a limit behind an answer');
      except on E: EGocciaValueError do Want(E, gvsInstructionLimit, 'a limit behind an answer') end;
      Engine.MaxInstructions := 0;
      Check(V.HeldCount = Held + 1, 'held after a limit behind an answer: ' + IntToStr(V.HeldCount - Held));
    end;
    { the engine is as good as before }
    Check(V.ToNumber(Eval(Engine, '({ valueOf() { return 1; } });')) = 1, 'a use after a limit');
    { a stop request ends a use and stays for the entry it was captured for }
    O := Eval(Engine, '({ valueOf() { for (;;) {} } });');
    A := Eval(Engine, '[1];');
    Engine.CaptureAbortHandle.Request;
    try
      V.ToNumber(O);
      Missing(gvsStopped, 'a stopped use');
    except on E: EGocciaValueError do Want(E, gvsStopped, 'a stopped use') end;
    { nothing runs once it is asked for }
    try
      V.SetElement(A, 0, O);
      Missing(gvsStopped, 'a change after a stop request');
    except on E: EGocciaValueError do begin Want(E, gvsStopped, 'a change after a stop request'); Check(E.ErrorText <> '', 'its text'); end; end;
    R := Engine.Run('/stopped.js', '1;');
    Check(R.Aborted = gaHostAbort, 'the entry the stop was for');
    Check(V.ToNumber(V.NewString('3')) = 3, 'a use after a stop');
    Check(V.ToJSON(A) = '[1]', 'what a stopped use left alone');
    { a promise callback a call leaves ready runs before the call returns }
    Note := TNote.Create;
    try
      V.DefineGlobal('count', V.NewFunction('count', 0, Nothing, Note));
      A := Eval(Engine, '(() => { Promise.resolve().then(count); });');
      V.Call(A, V.Undefined, []);
      { counted by the host: another use would run the callback itself }
      Check(Note.Calls = 1, 'a call''s promise callbacks: ' + IntToStr(Note.Calls));
    finally
      Note.Free;
    end;
    V.CloseScope(S);
    Check(V.HeldCount = 0, 'nothing held: ' + IntToStr(V.HeldCount));
  finally
    Engine.Free;
  end;
end;

procedure CheckMemoryLimit;
var
  Engine: TGocciaEngine;
  V: IGocciaValues;
  S: TGocciaHandleScope;
  I: Integer;
  Refused: Boolean;
begin
  Engine := NewEngine;
  try
    Engine.MaxMemory := 32 * 1024 * 1024;
    V := Engine.Values;
    S := V.OpenScope;
    try
      V.NewString(StringOfChar(WideChar($4E00), 40 * 1024 * 1024));
      Missing(gvsThrown, 'a string over the limit');
    except on E: EGocciaValueError do Check((E.Status = gvsThrown) and (E.ErrorName = 'RangeError'), 'a string over the limit: ' + E.Message) end;
    try
      V.ParseJSON('"' + StringOfChar(WideChar($4E00), 40 * 1024 * 1024) + '"');
      Missing(gvsThrown, 'JSON over the limit');
    except on E: EGocciaValueError do Check((E.Status = gvsThrown) and (E.ErrorName = 'RangeError'), 'JSON over the limit: ' + E.Message) end;
    for I := 0 to 4 do
      try
        case I of
          0: V.NewError('TypeError', StringOfChar(WideChar($4E00), 40 * 1024 * 1024));
          1: V.ThrowError('Error', StringOfChar(WideChar($4E00), 40 * 1024 * 1024));
          2: V.DefineGlobal(StringOfChar(WideChar($4E00), 40 * 1024 * 1024), V.Undefined);
          3: V.NewFunction(StringOfChar(WideChar($4E00), 40 * 1024 * 1024), 0, Nothing);
        else
          V.GetProperty(V.GlobalObject, StringOfChar(WideChar($4E00), 40 * 1024 * 1024));
        end;
        Missing(gvsThrown, 'a text over the limit, ' + IntToStr(I));
      except
        on E: EGocciaValueError do
          Check((E.Status in [gvsThrown, gvsMemoryLimit]) and (E.ErrorName = 'RangeError'), 'a text over the limit, ' +
            IntToStr(I) + ': ' + E.Message);
      end;
    { refused before it is made }
    Check(Engine.Memory.PeakLiveBytes < Engine.MaxMemory, 'the heap''s peak: ' + IntToStr(Engine.Memory.PeakLiveBytes));
    Check(V.ToNumber(V.ParseJSON('[4]')) = 4, 'JSON after the limit');
    { many small ones }
    Refused := False;
    for I := 1 to 2000000 do
      try
        V.NewString(UnicodeString('a string of some length, number ' + IntToStr(I)));
      except
        on E: EGocciaValueError do
        begin
          Check((E.ErrorName = 'RangeError') or (E.Status = gvsMemoryLimit), 'small strings over the limit: ' + E.Message);
          Refused := True;
          Break;
        end;
      end;
    Check(Refused, 'small strings passed the limit');
    V.CloseScope(S);
    Check(V.ToText(V.NewString('fits')) = 'fits', 'a string after the limit');
    Check(V.ToText(V.GetProperty(V.NewError('TypeError', 'fits'), 'message')) = 'fits', 'an error after the limit');
  finally
    Engine.Free;
  end;
end;

{ ---- the host's functions ---- }

procedure Describe(const AValues: IGocciaValues; AData: Pointer; const AThis: TGocciaHandle;
  const AArgs: array of TGocciaHandle; var ARes: TGocciaHandle);
var
  I: Integer;
  Text: UnicodeString;
begin
  Inc(TNote(AData).Calls);
  Text := '';
  for I := 0 to High(AArgs) do Text := Text + AValues.ToText(AArgs[I]) + ';';
  if AValues.TypeOf(AThis) = gvtObject then Text := AValues.ToText(AValues.GetProperty(AThis, 'tag')) + ':' + Text;
  ARes := AValues.NewString(Text);
end;

procedure Fails(const AValues: IGocciaValues; AData: Pointer; const AThis: TGocciaHandle;
  const AArgs: array of TGocciaHandle; var ARes: TGocciaHandle);
begin
  if Length(AArgs) = 0 then AValues.ThrowError('TypeError', 'no argument');
  if AValues.IsError(AArgs[0]) then AValues.Throw(AArgs[0]);
  { what the script throws passes through }
  ARes := AValues.Call(AArgs[0], AValues.Undefined, []);
end;

procedure Breaks(const AValues: IGocciaValues; AData: Pointer; const AThis: TGocciaHandle;
  const AArgs: array of TGocciaHandle; var ARes: TGocciaHandle);
begin
  AValues.NewObject;
  raise EAbort.Create('the host''s own');
end;

{ keeps its argument, opens a scope it leaves open, and reads through an engine that is running }
procedure Keeps(const AValues: IGocciaValues; AData: Pointer; const AThis: TGocciaHandle;
  const AArgs: array of TGocciaHandle; var ARes: TGocciaHandle);
var
  Note: TNote;
begin
  Note := TNote(AData);
  AValues.Retain(AArgs[0]);
  Note.Kept := AArgs[0];
  AValues.OpenScope;
  AValues.NewString('left in an open scope');
  Collect;
  ARes := AValues.GetProperty(AArgs[0], 'x');
end;

{ asks for a stop, and raises }
procedure Stops(const AValues: IGocciaValues; AData: Pointer; const AThis: TGocciaHandle;
  const AArgs: array of TGocciaHandle; var ARes: TGocciaHandle);
begin
  TNote(AData).Stop.Request;
  raise EAbort.Create('after a stop request');
end;

{ goes on after the host's own exception, which left through script that it called }
procedure Recovers(const AValues: IGocciaValues; AData: Pointer; const AThis: TGocciaHandle;
  const AArgs: array of TGocciaHandle; var ARes: TGocciaHandle);
var
  Before, After: TActivation;
  Raised: Boolean;
begin
  Before := ActivationNow;
  Raised := False;
  try
    AValues.Call(AArgs[0], AValues.Undefined, []);
  except on EAbort do Raised := True end;
  Check(Raised, 'the nested exception');
  After := ActivationNow;
  Check((After.Frames = Before.Frames) and (After.Handlers = Before.Handlers) and (After.Stack = Before.Stack) and
    (After.Roots = Before.Roots), 'the calls that the exception left');
  ARes := AValues.Call(AArgs[1], AValues.Undefined, [AValues.NewNumber(20)]);
end;

{ asks to close the scope of its caller, and takes an abort handle for the next entry }
procedure Meddles(const AValues: IGocciaValues; AData: Pointer; const AThis: TGocciaHandle;
  const AArgs: array of TGocciaHandle; var ARes: TGocciaHandle);
var
  Mine: TGocciaHandleScope;
begin
  Mine := AValues.OpenScope;
  ARes := AValues.NewObject;
  AValues.CloseScope(Mine, ARes);
  try
    AValues.CloseScope(TNote(AData).Scope);
    Missing(gvsRefused, 'closing the caller''s scope');
  except on E: EGocciaValueError do Want(E, gvsRefused, 'closing the caller''s scope') end;
  try
    AValues.CloseScope(TNote(AData).Scope, ARes);
    Missing(gvsRefused, 'closing the caller''s scope but for one');
  except on E: EGocciaValueError do Want(E, gvsRefused, 'closing the caller''s scope but for one') end;
  TNote(AData).Engine.CaptureAbortHandle;
end;

procedure KeysOf(const AValues: IGocciaValues; AData: Pointer; const AThis: TGocciaHandle;
  const AArgs: array of TGocciaHandle; var ARes: TGocciaHandle);
begin
  ARes := AValues.Keys(AArgs[0]);
end;

procedure InjectsGlobal(AEngine: TGocciaEngine);
var
  Err: UnicodeString;
begin
  AEngine.InjectInlineGlobal('cleaned', '1', Err);
end;

procedure LoadsManifest(AEngine: TGocciaEngine);
var
  Err: UnicodeString;
begin
  AEngine.DefineModuleManifestVirtualModules('/none.js', Err);
end;

procedure RefusedInCleanUp(ANote: TNote; AUse: TEngineUse);
begin
  try
    AUse(ANote.Engine);
  except on E: EGocciaValueError do if E.Status in [gvsRefused, gvsEngineEnded] then Inc(ANote.Refused) end;
end;

{ frees the engine that runs it }
procedure FreesEngine(const AValues: IGocciaValues; AData: Pointer; const AThis: TGocciaHandle;
  const AArgs: array of TGocciaHandle; var ARes: TGocciaHandle);
begin
  TNote(AData).Engine.Free;
end;

procedure CleanUp(AData: Pointer);
var
  Note: TNote;
  V: IGocciaValues;
  R: TGocciaRunResult;
begin
  Note := TNote(AData);
  Inc(Note.CleanUps);
  if Note.Engine = nil then Exit;
  { it may let handles go, and nothing else }
  V := Note.Engine.Values;
  V.Release(Note.Kept);
  Note.Kept := Default(TGocciaHandle);
  try
    V.NewString('cleaning');
  except on E: EGocciaValueError do if E.Status in [gvsRefused, gvsEngineEnded] then Inc(Note.Refused) end;
  R := Note.Engine.Run('/cleaning.js', 'globalThis.cleaned = 1;');
  if not R.Ok and (R.ErrorMessage <> '') then Inc(Note.Refused);
  RefusedInCleanUp(Note, @Frees);
  RefusedInCleanUp(Note, @InjectsGlobal);
  RefusedInCleanUp(Note, @LoadsManifest);
  RefusedInCleanUp(Note, @EndsTests);
  RefusedInCleanUp(Note, @SetsRoot);
end;

procedure CheckFunctions;
var
  Engine: TGocciaEngine;
  V: IGocciaValues;
  S: TGocciaHandleScope;
  Note, Dropped, Late, Held, Last: TNote;
  F: TGocciaHandle;
  Before: Int64;
  R: TGocciaRunResult;
  I: Integer;
  Raised: Boolean;
begin
  Note := TNote.Create;
  Dropped := TNote.Create;
  Late := TNote.Create;
  Held := TNote.Create;
  Last := TNote.Create;
  try
    Engine := NewEngine;
    try
      V := Engine.Values;
      Engine.ResultForm := grfString;
      S := V.OpenScope;
      V.DefineGlobal('describe', V.NewFunction('describe', 2, Describe, Note, CleanUp));
      V.DefineGlobal('nothing', V.NewFunction('nothing', 0, Nothing, Note));
      V.DefineGlobal('fails', V.NewFunction('fails', 1, Fails, Note));
      V.DefineGlobal('breaks', V.NewFunction('breaks', 0, Breaks, Note));
      V.DefineGlobal('keeps', V.NewFunction('keeps', 1, Keeps, Note));
      V.CloseScope(S);
      R := Engine.Run('/f.js', '[describe.name, describe.length, describe(1, "b", null), describe.call({ tag: "t" }, 1),' +
        ' describe(...Array.from({ length: 20 }, (_, i) => i)), String(nothing())].join("|");');
      Check(R.Ok, 'functions: ' + string(R.ErrorMessage));
      Check(R.ResultText = 'describe|2|1;b;null;|t:1;|0;1;2;3;4;5;6;7;8;9;10;11;12;13;14;15;16;17;18;19;|undefined',
        'functions: ' + string(R.ResultText));
      Check(Note.Calls = 4, 'calls with the data: ' + IntToStr(Note.Calls));
      R := Engine.Run('/f.js', 'const e = new Error("mine"); const out = [];' +
        'for (const a of [[], [e], [() => { throw 5; }], [() => 6]]) { try { out.push(fails(...a)); } catch (x) { out.push(x === e ? "same" : String(x)); } }' +
        'out.join("|");');
      Check(R.Ok and (R.ResultText = 'TypeError: no argument|same|5|6'), 'throws: ' + string(R.ErrorMessage + R.ResultText));
      { a limit met inside passes the function too }
      Engine.TimeoutMs := 50;
      R := Engine.Run('/f.js', 'try { fails(() => { for (;;) {} }); } catch {} "caught";');
      Check(R.Aborted = gaTimeout, 'a limit in a function''s call');
      Engine.TimeoutMs := 0;
      Raised := False;
      try
        Engine.Run('/f.js', 'try { breaks(); } catch {}');
      except on EAbort do Raised := True end;
      Check(Raised, 'an exception of the host''s own');
      R := Engine.Run('/f.js', 'keeps({ x: "found" });');
      Check(R.Ok and (R.ResultText = 'found'), 'a function that keeps its argument: ' + string(R.ErrorMessage));
      Check(V.ToText(V.GetProperty(Note.Kept, 'x')) = 'found', 'the kept argument');
      V.Release(Note.Kept);
      S := V.OpenScope;
      { one that nothing holds is cleaned up once, and its clean-up lets go of what the data held }
      Dropped.Engine := Engine;
      Before := V.HeldCount;
      V.NewFunction('dropped', 0, Nothing, Dropped, CleanUp);
      Dropped.Kept := V.NewString('the data''s');
      V.Retain(Dropped.Kept);
      V.CloseScope(S);
      Collect;
      Check(Dropped.CleanUps = 0, 'a clean-up inside a collection');
      V.Release(V.NewObject);
      Check(Dropped.CleanUps = 1, 'a dropped function''s clean-ups: ' + IntToStr(Dropped.CleanUps));
      Check(Dropped.Refused = 7, 'a clean-up that uses the engine: ' + IntToStr(Dropped.Refused));
      Check(V.HeldCount = Before, 'held after a clean-up: ' + IntToStr(V.HeldCount - Before));
      { through a minor collection alone }
      S := V.OpenScope;
      V.NewFunction('dropped', 0, Nothing, Dropped, CleanUp);
      V.CloseScope(S);
      CollectMinor;
      Engine.Run('/f.js', '1;');
      Check(Dropped.CleanUps = 2, 'clean-ups after a minor collection and a run: ' + IntToStr(Dropped.CleanUps));
      { many, some of them held }
      F := V.NewFunction('held', 0, Nothing, Held, CleanUp);
      S := V.OpenScope;
      for I := 1 to 5000 do V.NewFunction('late', 0, Nothing, Late, CleanUp);
      V.CloseScope(S);
      Collect;
      Check(V.TypeOf(V.Call(F, V.Undefined, [])) = gvtUndefined, 'a held function');
      Check((Late.CleanUps = 5000) and (Held.CleanUps = 0) and (Note.CleanUps = 0), 'many clean-ups: ' + IntToStr(Late.CleanUps));
      for I := 1 to 100 do V.NewFunction('late', 0, Nothing, Late, CleanUp);
      Dropped.Engine := nil;
      { an engine that runs is not freed }
      Last.Engine := Engine;
      F := V.NewFunction('frees', 0, FreesEngine, Last, CleanUp);
      try
        V.Call(F, V.Undefined, []);
        Missing(gvsRefused, 'freeing an engine that runs');
      except on E: EGocciaValueError do Want(E, gvsRefused, 'freeing an engine that runs') end;
      Check(V.ToNumber(V.NewNumber(4)) = 4, 'the engine after it');
      { the clean-up at the engine's end is held to the same }
      Last.Kept := V.NewString('the last data''s');
      Last.Refused := 0;
    finally
      Engine.Free;
    end;
    Check((Note.CleanUps = 1) and (Held.CleanUps = 1) and (Late.CleanUps = 5100) and (Dropped.CleanUps = 2),
      'clean-ups with the engine: ' + IntToStr(Note.CleanUps) + ', ' + IntToStr(Held.CleanUps) + ', ' +
      IntToStr(Late.CleanUps) + ', ' + IntToStr(Dropped.CleanUps));
    Check((Last.CleanUps = 1) and (Last.Refused = 7), 'a clean-up at the end that uses the engine: ' +
      IntToStr(Last.CleanUps) + ', ' + IntToStr(Last.Refused));
  finally
    Last.Free;
    Note.Free;
    Dropped.Free;
    Late.Free;
    Held.Free;
  end;
end;

{ raises, though it must not: an engine fault from the note's Refused-th clean-up on, an error of the host's before }
procedure RaisingCleanUp(AData: Pointer);
var
  Note: TNote;
begin
  Note := TNote(AData);
  Inc(Note.CleanUps);
  if Note.CleanUps >= Note.Refused then raise EAccessViolation.Create('a fault');
  raise EConvertError.Create('clean-up ' + IntToStr(Note.CleanUps));
end;

{ at an engine's end, a clean-up that raises keeps no other from running, and a fault stops them all }
procedure CheckCleanUpsThatRaise;

  procedure Ends(AFaultAt, ACleanUps: Integer; AClass: ExceptClass; const AText: string);
  var
    Engine: TGocciaEngine;
    Note: TNote;
    I: Integer;
    Got: string;
  begin
    Got := 'nothing';
    Note := TNote.Create;
    try
      Note.Refused := AFaultAt;
      Engine := TGocciaEngine.Create;
      try
        for I := 1 to 4 do Engine.Values.NewFunction('raises', 0, Nothing, Note, RaisingCleanUp);
      finally
        try
          Engine.Free;
        except on E: Exception do Got := E.ClassName + ' ' + E.Message end;
      end;
      Check((Got = AClass.ClassName + ' ' + AText) and (Note.CleanUps = ACleanUps), 'clean-ups that raise, a fault from ' +
        IntToStr(AFaultAt) + ': ' + Got + ' after ' + IntToStr(Note.CleanUps));
    finally
      Note.Free;
    end;
  end;

begin
  Ends(5, 4, EConvertError, 'clean-up 1');
  Ends(1, 1, EAccessViolation, 'a fault');
  Ends(3, 3, EAccessViolation, 'a fault');
end;

{ an exception of the host's own, wherever it leaves, takes the calls it cut short with it and nothing else }
procedure CheckHostExceptions;
var
  Engine: TGocciaEngine;
  V: IGocciaValues;
  S: TGocciaHandleScope;
  Note: TNote;
  F: TGocciaHandle;
  Work: TBrokenWork;
  R: TGocciaRunResult;
  Before, After: TActivation;
  Err: UnicodeString;
  Charged, Held: Int64;
  I: Integer;
  Raised: Boolean;
begin
  Note := TNote.Create;
  Work := TBrokenWork.Create;
  try
    Engine := NewEngine;
    try
      V := Engine.Values;
      Note.Engine := Engine;
      S := V.OpenScope;
      V.DefineGlobal('breaks', V.NewFunction('breaks', 0, Breaks, Note));
      V.DefineGlobal('recovers', V.NewFunction('recovers', 2, Recovers, Note));
      V.DefineGlobal('swallow', V.NewFunction('swallow', 1, Swallows));
      V.DefineGlobal('meddles', V.NewFunction('meddles', 0, Meddles, Note));
      V.DefineGlobal('keysOf', V.NewFunction('keysOf', 1, KeysOf, Note));
      { caught by a function further out, which goes on }
      Check(V.ToText(Eval(Engine, 'const inner = (n) => [n].map(() => { try { return breaks(); } finally { n = 0; } });' +
        ' const outer = () => { try { return inner(1); } catch { return "caught"; } };' +
        ' [recovers(outer, (n) => n + 1), recovers(outer, (n) => { try { throw n; } catch (e) { return e * 2; } })].join();')) = '21,40',
        'a function that went on after the host''s exception');
      { the built-ins it passes undo what they had begun: join's list of the arrays under way, a sort's comparator, a
        proxy's depth }
      Charged := HeapChargedExternalBytes;
      Check(V.ToText(Eval(Engine, 'const list = ["x".repeat(100000), { toString() { breaks(); } }]; swallow(() => list.join());' +
        ' swallow(() => String([list])); list[0] = "a"; list[1] = "b"; list.join() + String([list]);')) = 'a,ba,b', 'join after it');
      Check(HeapChargedExternalBytes - Charged < 100000, 'charged after join: ' + IntToStr(HeapChargedExternalBytes - Charged));
      Check(V.ToText(Eval(Engine, 'const fails = () => breaks(); const by = (make, sort) => sort(make([3, 1, 2]), (x, y) => {' +
        ' swallow(() => sort(make([2, 1]), fails)); return x - y; }).join("");' +
        ' [by((a) => a, (a, c) => a.sort(c)), by((a) => a, (a, c) => a.toSorted(c)),' +
        ' by((a) => new Uint8Array(a), (a, c) => a.sort(c))].join();')) = '123,123,123', 'sorts around it');
      Check(V.ToNumber(Eval(Engine, 'const through = new Proxy(breaks, {}); for (let i = 0; i < 5000; i++) swallow(through);' +
        ' new Proxy(() => 9, {})();')) = 9, 'a proxy after many');
      for I := 1 to 3000 do
        try
          V.Call(V.GetProperty(V.GlobalObject, 'breaks'), V.Undefined, []);
          Missing(gvsRefused, 'the host''s exception');
        except on EAbort do ; end;
      { a promise it passes stays pending: script sees nothing of it }
      Check(V.ToText(Eval(Engine, 'globalThis.seen = []; const go = async () => { await 0; seen.push("went on"); };' +
        ' const lost = async () => { try { breaks(); } catch { seen.push("caught"); } finally { seen.push("finally"); } };' +
        ' let promise; swallow(() => { promise = lost(); }); if (promise) promise.catch(() => seen.push("rejected")); go(); "";')) = '', 'an async function');
      Check(V.ToJSON(V.GetProperty(V.GlobalObject, 'seen')) = '["went on"]', 'what script saw of it: ' +
        string(V.ToJSON(V.GetProperty(V.GlobalObject, 'seen'))));
      { the console's }
      Engine.OnConsole := Note.WriteLine;
      Check(V.ToText(Eval(Engine, 'const loud = [{ toString() { console.log("stop"); return "no"; } }];' +
        ' const quiet = swallow(() => loud.join()); loud[0] = "yes"; quiet + loud.join();')) = '1yes', 'join after the console''s');
      Engine.OnConsole := nil;
      { a limit and a stop request outlast it }
      Engine.TimeoutMs := 50;
      R := Engine.Run('/on.js', 'for (;;) swallow(breaks);');
      Check(R.Aborted = gaTimeout, 'a timeout among the host''s exceptions: ' + string(R.ErrorMessage));
      Engine.TimeoutMs := 0;
      Engine.MaxInstructions := 100000;
      R := Engine.Run('/on.js', 'for (;;) swallow(breaks);');
      Check(R.Aborted = gaInstructionLimit, 'an instruction limit among them: ' + string(R.ErrorMessage));
      Engine.MaxInstructions := 0;
      Note.Stop := Engine.CaptureAbortHandle;
      V.DefineGlobal('stops', V.NewFunction('stops', 0, Stops, Note));
      R := Engine.Run('/on.js', 'swallow(stops); for (let i = 0; ; i++) { if (i > 1e7) throw 1; }');
      Check(R.Aborted = gaHostAbort, 'a stop request among them: ' + string(R.ErrorMessage));
      { in a promise callback that a use leaves }
      F := Eval(Engine, '(() => { Promise.resolve().then(() => { breaks(); }); return 1; });');
      Before := ActivationNow;
      Raised := False;
      try
        V.Call(F, V.Undefined, []);
      except on EAbort do Raised := True end;
      After := ActivationNow;
      Check(Raised and (After.Roots = Before.Roots) and (After.Frames = Before.Frames), 'an exception from a use''s callback');
      Check(V.ToNumber(V.Call(Eval(Engine, '(() => 5);'), V.Undefined, [])) = 5, 'a use after it');
      { the text that JSON.stringify had so far }
      F := Eval(Engine, '({ big: "x".repeat(100000), get next() { return breaks(); } });');
      Charged := HeapChargedExternalBytes;
      for I := 1 to 5 do
        try
          V.ToJSON(F);
          Missing(gvsRefused, 'ToJSON of what raises');
        except on EAbort do ; end;
      Check(HeapChargedExternalBytes - Charged < 100000, 'charged after ToJSON failed: ' + IntToStr(HeapChargedExternalBytes - Charged));
      { a result that the host never gets }
      F := Eval(Engine, '(() => ({}));');
      Engine.SetHostWork(Work);
      V.CloseScope(S, F);
      Held := V.HeldCount;
      Work.Broken := True;
      Raised := False;
      try
        Engine.Call(F, F, []);
      except on EAbort do Raised := True end;
      Work.Broken := False;
      Check(Raised and (V.HeldCount = Held), 'held after a result was lost: ' + IntToStr(V.HeldCount - Held));
      { what is asked for its work, with no limits in force, can run no script }
      Work.Reads := Eval(Engine, 'globalThis.spun = 0; ({ get spin() { spun++; for (let i = 0; i < 1e9; i++) {} } });');
      Work.Values := V;
      Engine.MaxInstructions := 1000000;
      R := Engine.Call(F, F, []);
      Check(R.Ok and (Work.Refused > 0), 'script in HasPending after a call');
      Work.Refused := 0;
      V.Release(R.Value);
      V.Release(V.Call(F, F, []));
      Check(Work.Refused > 0, 'script in HasPending after a use');
      Engine.MaxInstructions := 0;
      Work.Refused := 0;
      Engine.SetHostWork(nil);
      Check(Work.Refused > 0, 'script in HasPending as the handler goes');
      Engine.SetHostWork(Work);
      Work.Values := nil;
      V.Release(Work.Reads);
      Check(V.ToNumber(V.GetProperty(V.GlobalObject, 'spun')) = 0, 'a getter that HasPending ran');
      Held := V.HeldCount;
      { a function cannot close its caller's scope, and its abort handle is the next entry's }
      Note.Scope := V.OpenScope;
      Check(V.TypeOf(V.Call(V.GetProperty(V.GlobalObject, 'meddles'), V.Undefined, [])) = gvtObject, 'a function that meddles');
      V.CloseScope(Note.Scope);
      Check(V.HeldCount = Held, 'held after a function that meddles: ' + IntToStr(V.HeldCount - Held));
      R := Engine.Run('/next.js', '1;');
      Check(R.Ok, 'the entry after it');
      V.Release(R.Value);
      { the keys of a module's own namespace, before its exports have their values }
      Err := '';
      Check(Engine.DefineModuleProvider('host:self', Note.Provide, Err), string(Err));
      R := Engine.Run('/keys.mjs', 'import * as self from "host:self"; self.seen + keysOf(self).length;');
      Check(R.Ok, 'a namespace''s keys: ' + string(R.ErrorMessage));
      Check(V.ToText(R.Value) = 'ReferenceError2', 'a namespace''s keys: ' + string(V.ToText(R.Value)));
      V.Release(R.Value);
      V.Release(F);
      Engine.SetHostWork(nil);
    finally
      Engine.Free;
    end;
  finally
    Note.Free;
    Work.Free;
  end;
end;

{ what the host's work source does while it is told to drop its work, on the way out too }
procedure CheckWorkSource;
var
  Engine: TGocciaEngine;
  V: IGocciaValues;
  Work: TBrokenWork;
  I: Integer;
begin
  Work := TBrokenWork.Create;
  try
    for I := 0 to 1 do
    begin
      Engine := NewEngine;
      try
        V := Engine.Values;
        Engine.SetHostWork(Work);
        Work.Drops := V.NewObject;
        Work.Refused := 0;
        Work.Engine := Engine;
        if I = 0 then Engine.SetHostWork(nil);
      finally
        Engine.Free;
      end;
      Check((Work.Entered = '') and (Work.Refused = 2) and (Work.Engine = nil), 'a Discard that uses the engine: ' +
        Work.Entered + IntToStr(Work.Refused));
      try
        Work.Kept.NewNumber(1);
        Missing(gvsEngineEnded, 'what Discard kept');
      except on E: EGocciaValueError do Want(E, gvsEngineEnded, 'what Discard kept') end;
      Work.Kept := nil;
    end;
  finally
    Work.Free;
  end;
end;

{ raises at its first call }
procedure Once(const AValues: IGocciaValues; AData: Pointer; const AThis: TGocciaHandle;
  const AArgs: array of TGocciaHandle; var ARes: TGocciaHandle);
begin
  Inc(TNote(AData).Calls);
  if TNote(AData).Calls = 1 then raise EAbort.Create('the first time');
end;

{ a module whose evaluation the host's exception ended evaluates again, and no other does }
procedure CheckModulesCutShort;
const
  { a module and one that imports it }
  NAMES: array[0..3] of UnicodeString = ('first', 'over', 'waits', 'after');
var
  Engine: TGocciaEngine;
  V: IGocciaValues;
  Modules: TModules;
  Note: TNote;
  F: TGocciaHandle;
  R: TGocciaRunResult;
  Err: UnicodeString;
  Name, Setup: string;
  Text: TStringList;
  I, Way, Turns: Integer;
  Raised, Loaded: Boolean;

  function Import(const AName: UnicodeString): UnicodeString;
  begin
    Result := 'import { x } from "host:' + AName + '"; globalThis.got = x; export {};';
  end;

begin
  Modules := TModules.Create;
  Note := TNote.Create;
  Text := TStringList.Create;
  Setup := GetTempDir + 'goccia-handles-' + IntToStr(GetProcessID) + '.mjs';
  try
    for I := 0 to High(NAMES) do
      for Way := 0 to 5 do
      begin
        { a deferred namespace evaluates in the read of a property, which no module that awaits can }
        if (Way = 4) and (I >= 2) then Continue;
        Name := string(NAMES[I]) + ', way ' + IntToStr(Way);
        Note.Calls := 0;
        Engine := NewEngine;
        try
          V := Engine.Values;
          V.DefineGlobal('once', V.NewFunction('once', 0, Once, Note));
          V.DefineGlobal('swallow', V.NewFunction('swallow', 1, Swallows));
          Err := '';
          Check(Engine.DefineModuleProvider('host:first', Modules.Provide, Err) and
            Engine.DefineModuleProvider('host:over', Modules.Provide, Err) and
            Engine.DefineModuleProvider('host:waits', Modules.Provide, Err) and
            Engine.DefineModuleProvider('host:after', Modules.Provide, Err) and
            Engine.DefineModuleProvider('host:slow', Modules.Provide, Err), string(Err));
          Text.Text := string(Import(NAMES[I])) + ' export default {};';
          Text.SaveToFile(Setup);
          Raised := False;
          try
            case Way of
              0: Engine.Run('/a.mjs', Import(NAMES[I]));
              1:
                begin
                  R := Engine.Start('/a.mjs', Import(NAMES[I]));
                  while R.HasPending do R := Engine.RunPending(-1);
                end;
              2:
                begin
                  Engine.ResultForm := grfValue;
                  F := Engine.Run('/a.js', '(() => { import("host:' + NAMES[I] + '"); });').Value;
                  V.Call(F, V.Undefined, []);
                end;
              3: Engine.DefineModuleManifestVirtualModules(UnicodeString(Setup), Err);
              4:
                begin
                  { caught by a function around it: the entry goes on }
                  R := Engine.Run('/a.mjs', 'import defer * as lazy from "host:' + NAMES[I] + '"; globalThis.caught = swallow(() => lazy.x);');
                  Check(R.Ok, Name + ', caught: ' + string(R.ErrorMessage));
                  Raised := True;
                end;
              5: Engine.InjectModuleGlobals(UnicodeString(Setup), Err);
            end;
          except on E: EAbort do Raised := E.Message = 'the first time' end;
          Check(Raised and (Note.Calls = 1), Name + ': the exception, ' + IntToStr(Note.Calls));
          { nothing of it is left to meet a later entry }
          Check(V.ToNumber(Eval(Engine, 'Promise.reject(1).catch((e) => { globalThis.rejected = e; }); 5;')) = 5, Name + ', the next entry');
          Check(V.ToNumber(V.GetProperty(V.GlobalObject, 'rejected')) = 1, Name + ', an ordinary rejection after it');
          Engine.ResultForm := grfNone;
          R := Engine.Run('/b.mjs', Import(NAMES[I]));
          Check(R.Ok, Name + ', again: ' + string(R.ErrorMessage));
          Check(V.ToNumber(V.GetProperty(V.GlobalObject, 'got')) = 7, Name + ', what it exports');
          Check(Note.Calls = 2, Name + ', evaluations: ' + IntToStr(Note.Calls));
          if Way = 3 then
          begin
            Loaded := Engine.DefineModuleManifestVirtualModules(UnicodeString(Setup), Err);
            Check(Loaded, Name + ', the manifest again: ' + string(Err));
          end;
        finally
          Engine.Free;
        end;
      end;
    { a step's exception leaves a module that waits for something else as it was }
    Note.Calls := 0;
    Engine := NewEngine;
    try
      V := Engine.Values;
      V.DefineGlobal('once', V.NewFunction('once', 0, Once, Note));
      Err := '';
      Check(Engine.DefineModuleProvider('host:slow', Modules.Provide, Err), string(Err));
      R := Engine.Start('/slow.mjs', 'import { x } from "host:slow"; await new Promise((go) => setTimeout(go, 20)); globalThis.got = x; export {};');
      Check(R.Ok and R.Waiting, 'a module that waits: ' + string(R.ErrorMessage));
      Raised := False;
      try
        Engine.Start('/cut.mjs', 'await 0; once(); export {};');
      except on EAbort do Raised := True end;
      Check(Raised, 'an exception beside it');
      Raised := False;
      Note.Calls := 0;
      R := Engine.Start('/later.mjs', 'await new Promise((go) => setTimeout(go, 1)); once(); export {};');
      Check(R.Ok and R.Waiting, 'another that waits');
      Turns := 0;
      while R.HasPending and (Turns < 1000) do
      begin
        Inc(Turns);
        try
          R := Engine.RunPending(-1);
        except on EAbort do Raised := True end;
      end;
      Check(Raised and not R.Waiting and not R.HasPending, 'nothing waits for what was cut short');
      Check(V.ToNumber(V.GetProperty(V.GlobalObject, 'got')) = 7, 'the module that waited');
      Check(V.ToNumber(V.GetProperty(V.GlobalObject, 'slow')) = 1, 'its evaluations');
    finally
      Engine.Free;
    end;
  finally
    DeleteFile(Setup);
    Text.Free;
    Note.Free;
    Modules.Free;
  end;
end;

{ raises what it is given to keep, an error of an engine that ended }
procedure RaisesKept(const AValues: IGocciaValues; AData: Pointer; const AThis: TGocciaHandle;
  const AArgs: array of TGocciaHandle; var ARes: TGocciaHandle);
begin
  raise TObject(AData);
end;

{ an error kept from another engine reaches the script as an error of its own, through a built-in that has begun something }
procedure CheckForeignError;
var
  Engine: TGocciaEngine;
  V: IGocciaValues;
  Kept: TObject;
  Text: string;
begin
  Kept := nil;
  Engine := NewEngine;
  try
    try
      Engine.Values.ThrowError('TypeError', 'from before');
    except on E: EGocciaValueError do Kept := TObject(AcquireExceptionObject) end;
  finally
    Engine.Free;
  end;
  Engine := NewEngine;
  try
    V := Engine.Values;
    V.DefineGlobal('kept', V.NewFunction('kept', 0, RaisesKept, Kept));
    Text := string(V.ToText(Eval(Engine, 'const list = ["a", { toString() { return kept(); } }]; let seen; try { list.join(); } catch (e) {' +
      ' seen = [e instanceof Error, e.message].join(); } list[1] = "b"; seen + "|" + list.join();')));
    Check(Text = 'true,TypeError: from before|a,b', 'an error of another engine: ' + Text);
  finally
    Engine.Free;
  end;
end;

{ a stop request that comes between a file and its suites or benchmarks stops what is used there, and them }
procedure Stopped(ATest: Boolean);
var
  Engine: TGocciaEngine;
  V: IGocciaValues;
  A, F: TGocciaHandle;
  Json, Err: UnicodeString;
  Aborted: TGocciaAbort;
  Entries: TGocciaBenchEntries;
  Total: Integer;
  Duration: Int64;
begin
  Engine := NewEngine;
  try
    Engine.TestMode := ATest;
    Engine.BenchMode := not ATest;
    Err := '';
    Check(Engine.PrepareHost(Err) and InstallTestingAPI(Err), 'the testing API');
    V := Engine.Values;
    A := Eval(Engine, 'globalThis.list = [1]; list;');
    { one that nobody requested changes nothing }
    Engine.CaptureAbortHandle;
    V.SetElement(A, 0, V.NewNumber(2));
    F := V.NewNumber(3);
    Engine.CaptureAbortHandle.Request;
    try
      V.SetElement(A, 0, F);
      Missing(gvsStopped, 'a change after a stop request');
    except on E: EGocciaValueError do Want(E, gvsStopped, 'a change after a stop request') end;
    if ATest then Check(not Engine.RunTests(Json, Err, Aborted), 'suites after a stop request')
    else Check(not Engine.RunBenchmarks(True, Entries, Total, Duration, Err, Aborted), 'benchmarks after a stop request');
    Check(Aborted = gaHostAbort, 'what stopped them: ' + string(Err));
    Check(Engine.Run('/stopped.js', '1;').Aborted = gaHostAbort, 'the entry the stop was for');
    Check(V.ToJSON(A) = '[2]', 'what a stopped use left alone: ' + string(V.ToJSON(A)));
  finally
    Engine.Free;
  end;
end;

{ a test engine's uses run under the engine's limits before, during and after its suites }
procedure CheckTestEngine;
var
  Engine: TGocciaEngine;
  V: IGocciaValues;
  F: TGocciaHandle;
  R: TGocciaRunResult;
  Json, Err: UnicodeString;
  Aborted: TGocciaAbort;
  Finished: Boolean;
  I: Integer;

  procedure Bounded(const AWhen: string);
  begin
    try
      V.Call(F, V.Undefined, []);
      Missing(gvsInstructionLimit, 'a use ' + AWhen);
    except on E: EGocciaValueError do Want(E, gvsInstructionLimit, 'a use ' + AWhen) end;
  end;

begin
  Engine := NewEngine;
  try
    Engine.TestMode := True;
    Err := '';
    Check(Engine.PrepareHost(Err) and InstallTestingAPI(Err), 'the testing API');
    Engine.MaxInstructions := 200000;
    V := Engine.Values;
    R := Engine.Run('/first.js', 'globalThis.spin = () => { for (;;) {} };');
    Check(R.Ok, 'a file: ' + string(R.ErrorMessage));
    Finished := Engine.RunTests(Json, Err, Aborted);
    Check(Finished, 'its suites: ' + string(Err));
    F := V.GetProperty(V.GlobalObject, 'spin');
    Bounded('after the suites');
    Bounded('after another');
    R := Engine.Run('/test.js', 'test("adds", () => { expect(1 + 1).toBe(2); });');
    Check(R.Ok, 'a test file');
    Check(V.ToNumber(V.NewString('4')) = 4, 'a use before the suites');
    Finished := Engine.RunTests(Json, Err, Aborted);
    Check(Finished and (Pos('"passed":1', string(Json)) > 0), 'its test: ' + string(Json + Err));
    Bounded('after a test');
    { the file and what is used before its suites spend one budget }
    F := Eval(Engine, '(() => { for (let i = 0; i < 20000; i++) {} });');
    I := 0;
    try
      while I < 1000 do
      begin
        V.Release(V.Call(F, V.Undefined, []));
        Inc(I);
      end;
    except on E: EGocciaValueError do Want(E, gvsInstructionLimit, 'uses that spend the suites'' budget') end;
    Check((I > 0) and (I < 1000), 'uses before the budget was spent: ' + IntToStr(I));
    Check(not Engine.RunTests(Json, Err, Aborted) and (Aborted = gaInstructionLimit), 'suites with nothing left to spend');
  finally
    Engine.Free;
  end;
  Stopped(True);
  Stopped(False);
end;

{ ---- entries ---- }

procedure CheckEntries;
var
  Engine: TGocciaEngine;
  V: IGocciaValues;
  R: TGocciaRunResult;
  S: TGocciaHandleScope;
  F: TGocciaHandle;
begin
  Engine := NewEngine;
  try
    Engine.ResultForm := grfValue;
    V := Engine.Values;
    R := Engine.Run('/r.js', '({ a: [1, 2] });');
    Check(R.Ok and R.HasResult, 'a run''s value');
    Collect;
    Check(V.ToJSON(R.Value) = '{"a":[1,2]}', 'a run''s value over collections');
    V.Release(R.Value);
    R := Engine.Run('/r.mjs', 'export const x = 1; x + 1;');
    Check(R.Ok and (V.ToNumber(R.Value) = 2), 'a module''s value');
    V.Release(R.Value);
    R := Engine.Run('/r.js', 'const f = () => { throw new TypeError("bad"); };'#10'f();');
    Check(not R.Ok and not R.Value.IsSet and R.Thrown.IsSet and V.IsError(R.Thrown), 'a run''s thrown value');
    Check((R.ErrorName = 'TypeError') and (Pos('at f', string(R.ErrorStack)) > 0), 'its stack: ' + string(R.ErrorStack));
    V.Release(R.Thrown);
    R := Engine.Run('/r.js', 'throw 3;');
    Check((V.ToNumber(R.Thrown) = 3) and (R.ErrorStack = ''), 'a thrown number');
    V.Release(R.Thrown);
    R := Engine.Run('/r.js', 'const = ;');
    Check(not R.Ok and not R.Thrown.IsSet and not R.Value.IsSet, 'a syntax error');
    Engine.TimeoutMs := 30;
    R := Engine.Run('/r.js', 'for (;;) {}');
    Check((R.Aborted = gaTimeout) and not R.Thrown.IsSet, 'a limit');
    Engine.TimeoutMs := 0;
    { in a scope they are the scope's }
    S := V.OpenScope;
    R := Engine.Run('/r.js', '({});');
    V.CloseScope(S);
    Check(V.HeldCount = 0, 'a run''s value in a scope');
    { calls }
    Engine.ResultForm := grfNone;
    S := V.OpenScope;
    Engine.ResultForm := grfValue;
    F := Engine.Run('/r.js', '((a) => { setTimeout(() => {}, 0); if (a < 0) throw a; return a * 2; });').Value;
    Engine.ResultForm := grfNone;
    R := Engine.Call(F, V.Undefined, [V.NewNumber(4)]);
    Check(R.Ok and (V.ToNumber(R.Value) = 8) and R.HasPending, 'a call with handles');
    R := Engine.Call(F, V.Undefined, [V.NewNumber(-1)]);
    Check(not R.Ok and (V.ToNumber(R.Thrown) = -1), 'what a call with handles threw');
    while R.HasPending do R := Engine.RunPending(-1);
    Check(R.Ok, 'the work the calls left');
    V.CloseScope(S);
    Check(V.HeldCount = 0, 'nothing held: ' + IntToStr(V.HeldCount));
  finally
    Engine.Free;
  end;
end;

procedure CheckTemplate;
var
  Template: TGocciaEngineTemplate;
  First, Second: TGocciaEngine;
  H: TGocciaHandle;
begin
  Template := TGocciaEngineTemplate.Create(DefaultHostSettings);
  try
    First := Template.NewEngine;
    try
      H := First.Values.NewString('first');
      Collect;
      Check(First.Values.ToText(H) = 'first', 'a clone''s handle');
    finally
      First.Free;
    end;
    Second := Template.NewEngine;
    try
      Check(Second.Values.HeldCount = 0, 'a new clone''s handles');
      try
        Second.Values.ToText(H);
        Missing(gvsOtherEngine, 'another clone''s handle');
      except on E: EGocciaValueError do Want(E, gvsOtherEngine, 'another clone''s handle') end;
    finally
      Second.Free;
    end;
  finally
    Template.Free;
  end;
end;

{ ---- cost ---- }

procedure CheckCost(APrint: Boolean);
const
  HELD: array[0..2] of Integer = (10, 10000, 1000000);
  PAIRS = 200000;
  MINORS = 2000;
var
  Engine: TGocciaEngine;
  V: IGocciaValues;
  Handles: array of TGocciaHandle;
  H: TGocciaHandle;
  Took, Best, First, Minor, FirstMinor: Double;
  Start: Int64;
  I, Level, Round: Integer;
begin
  Engine := NewEngine;
  try
    V := Engine.Values;
    Handles := nil;
    First := 0;
    FirstMinor := 0;
    for Level := 0 to High(HELD) do
    begin
      I := Length(Handles);
      SetLength(Handles, HELD[Level]);
      for I := I to High(Handles) do Handles[I] := V.NewNumber(I);
      Collect;
      Best := 1E30;
      Minor := 1E30;
      for Round := 1 to 7 do
      begin
        Start := GetNanoseconds;
        for I := 1 to PAIRS do
        begin
          H := V.NewNumber(I);
          V.Release(H);
        end;
        Took := (GetNanoseconds - Start) / PAIRS;
        if Took < Best then Best := Took;
        Start := GetNanoseconds;
        for I := 1 to MINORS do CollectMinor;
        Took := (GetNanoseconds - Start) / MINORS;
        if Took < Minor then Minor := Took;
      end;
      if APrint then
        WriteLn(HELD[Level]:8, ' held: ', Best:0:1, ' ns to take and release one; ', Minor:0:0, ' ns for a minor collection');
      if Level = 0 then
      begin
        First := Best;
        FirstMinor := Minor;
      end;
      Check(Best < First * SAME_COST, 'taking and releasing costs more with ' + IntToStr(HELD[Level]) + ' held');
      Check(Minor < FirstMinor * SAME_COST, 'a minor collection costs more with ' + IntToStr(HELD[Level]) + ' held');
    end;
  finally
    Engine.Free;
  end;
end;

{ the first handle taken after another thread let many go }
procedure CheckBurst(APrint: Boolean);
const
  BURST: array[0..1] of Integer = (10, 300000);
var
  Engine: TGocciaEngine;
  V: IGocciaValues;
  Handles: array of TGocciaHandle;
  Took, Best: array[0..1] of Int64;
  Start: Int64;
  I, Level, Round: Integer;
begin
  Engine := NewEngine;
  try
    V := Engine.Values;
    for Level := 0 to 1 do
    begin
      Best[Level] := High(Int64);
      for Round := 1 to 5 do
      begin
        Handles := nil;
        SetLength(Handles, BURST[Level]);
        for I := 0 to High(Handles) do Handles[I] := V.NewNumber(I);
        Finish(StartOther(V, Handles, False), BURST[Level], 'a burst');
        Start := GetNanoseconds;
        V.NewNumber(1);
        Took[Level] := GetNanoseconds - Start;
        if Took[Level] < Best[Level] then Best[Level] := Took[Level];
        V.HeldCount;
      end;
      if APrint then WriteLn(BURST[Level]:8, ' released elsewhere: ', Best[Level], ' ns for the next one taken');
    end;
    Check(Best[1] < Best[0] * SAME_COST + 20000, 'taking one after a burst of releases: ' + IntToStr(Best[1]) + ' ns');
  finally
    Engine.Free;
  end;
end;

procedure MeasureUses;
const
  COUNT = 200000;
var
  Engine: TGocciaEngine;
  V: IGocciaValues;
  O, F: TGocciaHandle;
  Start: Int64;
  I, J: Integer;
begin
  Engine := NewEngine;
  try
    V := Engine.Values;
    O := Eval(Engine, '({ x: 1 });');
    F := Eval(Engine, '((a) => a);');
    for I := 0 to 1 do
    begin
      if I = 1 then Engine.TimeoutMs := 10000;
      Start := GetNanoseconds;
      for J := 1 to COUNT do V.Release(V.NewString('text'));
      WriteLn('NewString ', (GetNanoseconds - Start) / COUNT:0:1, ' ns');
      Start := GetNanoseconds;
      for J := 1 to COUNT do V.Release(V.GetProperty(O, 'x'));
      WriteLn('GetProperty ', (GetNanoseconds - Start) / COUNT:0:1, ' ns');
      Start := GetNanoseconds;
      for J := 1 to COUNT do V.Release(V.Call(F, O, [O]));
      WriteLn('Call ', (GetNanoseconds - Start) / COUNT:0:1, ' ns');
    end;
  finally
    Engine.Free;
  end;
end;

begin
  try
    if ParamStr(1) = 'cost' then
    begin
      CheckCost(True);
      CheckBurst(True);
      MeasureUses;
      Exit;
    end;
    CheckValues;
    CheckRefusals;
    CheckScriptErrors;
    CheckOwner;
    CheckFunctions;
    CheckCleanUpsThatRaise;
    CheckHostExceptions;
    CheckWorkSource;
    CheckModulesCutShort;
    CheckForeignError;
    CheckTestEngine;
    CheckEntries;
    CheckLifetime;
    CheckHeldUnderStress;
    CheckReleaseWhileRunning;
    CheckSlotsUsedAgain;
    CheckReleaseAcrossTheEnd;
    CheckTemplate;
    if ParamStr(1) <> 'held' then
    begin
      CheckMemoryLimit;
      CheckCost(False);
      CheckBurst(False);
    end;
    WriteLn('Value handles: passed');
  except
    on E: Exception do
    begin
      WriteLn(StdErr, 'Value handles: FAILED: ', E.ClassName, ': ', E.Message);
      Halt(1);
    end;
  end;
end.
