unit RefusedMemory;

{ What the tests of refused memory share: a memory manager that refuses the allocation a test names, an engine whose
  scripts can call arm(), and how a test chooses its cases and ends. }

{$mode delphiunicode}{$H+}

interface

uses
  Goccia.Embed,
  Goccia.FetchTransport;

var
  { the allocation to refuse, counted from Arm on }
  RefuseAt: Integer = 1;
  { one was refused; the test clears it }
  Refused: Boolean = False;
  Failures: Integer = 0;
  { the case and the allocation, as a failure names them. An engine fault, which ends the program, prints it too }
  Turn: UnicodeString = '';
  { runs before the exception is raised, with nothing refused. It may arm again }
  OnRefused: procedure = nil;
  { the other threads' allocations count instead of this one's }
  Elsewhere: Boolean = False;
  { only what makes a block a half of its size or less counts, which a list does as it lets go of its entries }
  OnlyShrinks: Boolean = False;

{ Installs the memory manager. Only this thread's allocations count unless Elsewhere: an engine's timer thread allocates
  too }
procedure RefuseMemory;
{ The ACount-th allocation from here on is refused, and until then no collection checks the heap: the check needs memory
  itself }
procedure Arm(ACount: Integer);
procedure Disarm;
{ Counts RefuseAt up: by one at first, then ever faster, so that a test with many allocations ends }
procedure NextRefusal(AEachOfTheFirst, AStepDivisor: Integer);

{ An engine for scripts in the whole language, with arm(), which arms for RefuseAt. ATransport answers its requests }
function NewTestEngine(const ATransport: IGocciaFetchTransport = nil): TGocciaEngine;
{ What the script gives, '<out of memory>' when the run ended so, or '<…>' with its error. Disarms }
function RunOf(const AEngine: TGocciaEngine; const ASource: UnicodeString): UnicodeString;

procedure Fail(const AMessage: UnicodeString);
{ Whether the test's first argument asks for the case: it is the case's name, or left out for all. With 'cases' the
  names are printed and no case runs }
function Wanted(const ACase: UnicodeString): Boolean;
{ True once Wanted has asked for a case }
function AnyWanted: Boolean;
{ Prints ALastLine and the case the argument asked for, or ends the program with status 1 when a check failed or no case
  was wanted }
procedure Finish(const ALastLine: UnicodeString);

implementation

uses
  SysUtils,

  Goccia.Capabilities,
  Goccia.Core,
  Goccia.EngineFault,
  Goccia.HostAPI,
  Goccia.VM;

const
  MESSAGE_MAX = 300;

var
  Armed: Boolean = False;
  { from Arm to Disarm, also after the refusal }
  VerifyKept: Boolean = False;
  Remaining: Integer;
  { GCVerify while nothing is refused }
  Verify: Boolean;
  TestThread: TThreadID;
  OldManager: TMemoryManager;
  Found: Boolean = False;

procedure Arm(ACount: Integer);
begin
  if not VerifyKept then Verify := GCVerify;
  VerifyKept := True;
  GCVerify := False;
  Remaining := ACount;
  Armed := True;
end;

procedure Disarm;
begin
  Armed := False;
  if VerifyKept then GCVerify := Verify;
  VerifyKept := False;
end;

{ an allocation of any kind }
procedure MeetAllocation;
begin
  if not Armed or ((GetCurrentThreadId = TestThread) = Elsewhere) then Exit;
  if InterlockedDecrement(Remaining) <> 0 then Exit;
  { GCVerify is the test thread's }
  if Elsewhere then Armed := False else Disarm;
  Refused := True;
  if Assigned(OnRefused) then OnRefused();
  raise EOutOfMemory.Create('refused by the test');
end;

{ the record that each raise makes, with GetMem on 64-bit Windows and with AllocMem elsewhere: a raise that is refused it
  ends the program (#4103). Another thread meets that, whose requests fail with an exception of their own. A test that
  sets Elsewhere sets RaiseMaxFrameCount to 0, because a raise takes memory for the stack's addresses too }
function OfARaise(ASize: PtrUInt): Boolean;
begin
  Result := Elsewhere and (ASize = SizeOf(TExceptObject));
end;

function RefusingGetMem(ASize: PtrUInt): Pointer;
begin
  if not OnlyShrinks {$IFDEF MSWINDOWS}and not OfARaise(ASize){$ENDIF} then MeetAllocation;
  Result := OldManager.GetMem(ASize);
end;

function RefusingAllocMem(ASize: PtrUInt): Pointer;
begin
  if not OnlyShrinks and not OfARaise(ASize) then MeetAllocation;
  Result := OldManager.AllocMem(ASize);
end;

function RefusingReallocMem(var AMemory: Pointer; ASize: PtrUInt): Pointer;
begin
  if (ASize > 0) and (not OnlyShrinks or (Assigned(AMemory) and (2 * ASize <= OldManager.MemSize(AMemory)))) then
    MeetAllocation;
  Result := OldManager.ReallocMem(AMemory, ASize);
end;

{ such as the check of the heap }
procedure TellTurn(const AMessage: string);
begin
  WriteLn(ErrOutput, Turn, 'the engine stopped');
  Flush(ErrOutput);
end;

procedure RefuseMemory;
var
  Manager: TMemoryManager;
begin
  TestThread := GetCurrentThreadId;
  GetMemoryManager(OldManager);
  Manager := OldManager;
  Manager.GetMem := @RefusingGetMem;
  Manager.AllocMem := @RefusingAllocMem;
  Manager.ReallocMem := @RefusingReallocMem;
  SetMemoryManager(Manager);
  SetEngineFaultHook(TellTurn);
end;

procedure NextRefusal(AEachOfTheFirst, AStepDivisor: Integer);
begin
  if RefuseAt < AEachOfTheFirst then Inc(RefuseAt) else Inc(RefuseAt, RefuseAt div AStepDivisor);
end;

function ArmNative(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Arm(RefuseAt);
  Res := VUndefined;
  Result := True;
end;

function NewTestEngine(const ATransport: IGocciaFetchTransport): TGocciaEngine;
var
  Error: UnicodeString;
begin
  Result := TGocciaEngine.Create;
  Result.ResultForm := grfString;
  Result.SourceKind := gskScript;
  Result.Profile := Default(TLangProfile);
  Result.Capabilities := TGocciaCapabilities.Unrestricted;
  Result.FetchTransport := ATransport;
  if not Result.PrepareHost(Error) then raise Exception.Create('prepare: ' + string(Error));
  DefineNative(GlobalObj, 'arm', @ArmNative, 0);
end;

function RunOf(const AEngine: TGocciaEngine; const ASource: UnicodeString): UnicodeString;
var
  R: TGocciaRunResult;
begin
  try
    R := AEngine.Run('/case.js', ASource);
    if R.Ok then Result := R.ResultText
    else Result := '<' + R.ErrorMessage + '>';
  except
    on E: EOutOfMemory do Result := '<out of memory>';
    on E: Exception do Result := '<' + UnicodeString(E.ClassName) + ' ' + UnicodeString(E.Message) + '>';
  end;
  Disarm;
end;

procedure Fail(const AMessage: UnicodeString);
begin
  Inc(Failures);
  WriteLn(ErrOutput, 'FAIL ', Copy(AMessage, 1, MESSAGE_MAX));
  Flush(ErrOutput);
end;

function Wanted(const ACase: UnicodeString): Boolean;
begin
  if ParamStr(1) = 'cases' then
  begin
    WriteLn(ACase);
    Exit(False);
  end;
  Result := (ParamStr(1) = '') or (ACase = UnicodeString(ParamStr(1)));
  Found := Found or Result;
end;

function AnyWanted: Boolean;
begin
  Result := Found;
end;

procedure Finish(const ALastLine: UnicodeString);
begin
  if ParamStr(1) = 'cases' then Exit;
  if not Found then Fail('there is no case ' + UnicodeString(ParamStr(1)));
  if Failures > 0 then
  begin
    WriteLn(Failures, ' checks failed');
    Halt(1);
  end;
  Write(ALastLine);
  { which case is missing in a log is the one that hung }
  if ParamStr(1) <> '' then Write(' (case ', ParamStr(1), ')');
  WriteLn;
end;

end.
