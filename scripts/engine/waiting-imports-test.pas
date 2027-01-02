program WaitingImportsTest;

{ The list of imports that wait for modules a host brings later (HOST_MODULE_LATER) holds thousands of them in order,
  over many segments (Goccia.ValueChain), and what is done with the whole list looks at each import once: trying them
  all again, dropping those made since a mark, and ending an entry that nothing can supply. An import found from the
  list's start for each one took time that grew with the square of their number. }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Math,
  SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.HostAPI,
  Goccia.Modules,
  Goccia.Promise,
  Goccia.TimingUtils,
  Goccia.VM;

type
  THost = class
  public
    Engine: TGocciaEngine;
    Asked: UnicodeString;
    Counts: Boolean;   { Asked is kept }
    constructor Create;
    destructor Destroy; override;
    function Later(const ASpecifier, AImporter: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
    { an entry whose static import comes later, evaluating as a run's does }
    procedure WaitAsEntry(ANumber: Integer);
    { imports of <Name>From to <Name>To, or To of one module when From is 0 }
    procedure Wait(const AName: UnicodeString; AFrom, ATo: Integer);
    { the modules asked for as every waiting import tries again }
    function AskedAgain: UnicodeString;
  end;

var
  Failures: Integer;

procedure Check(ACondition: Boolean; const AMessage: string);
begin
  if ACondition then Exit;
  Inc(Failures);
  WriteLn(ErrOutput, 'FAIL ', AMessage);
end;

function Names(const AName: UnicodeString; AFrom, ATo: Integer): UnicodeString;
var I: Integer;
begin
  Result := '';
  for I := AFrom to ATo do Result := Result + AName + IntToStr(I) + ' ';
end;

procedure Expect(const AActual, AExpected: UnicodeString; const AWhat: string);
var I: Integer;
begin
  if AActual = AExpected then Exit;
  I := 1;
  while (I <= Min(Length(AActual), Length(AExpected))) and (AActual[I] = AExpected[I]) do Inc(I);
  Check(False, Format('%s: at %d of %d expected "%s", got "%s"', [AWhat, I, Length(AExpected),
    string(Copy(AExpected, Max(1, I - 10), 40)), string(Copy(AActual, Max(1, I - 10), 40))]));
end;

constructor THost.Create;
var Err: UnicodeString;
begin
  inherited Create;
  Engine := TGocciaEngine.Create;
  Engine.SourceKind := gskModule;
  Engine.ModuleFallback := Later;
  if not Engine.PrepareHost(Err) then raise Exception.Create('host set-up: ' + string(Err));
end;

destructor THost.Destroy;
begin
  Engine.Free;
  inherited Destroy;
end;

function THost.Later(const ASpecifier, AImporter: UnicodeString; var AAnswer: TGocciaModuleProviderAnswer): Boolean;
begin
  if Copy(ASpecifier, 1, 8) = 'app:main' then
  begin
    AAnswer.Kind := mpaSource;
    AAnswer.Source := 'import "app:entry";';
    Exit(True);
  end;
  AAnswer.Kind := mpaLater;
  if Counts then Asked := Asked + ASpecifier + ' ';
  Result := True;
end;

procedure THost.Wait(const AName: UnicodeString; AFrom, ATo: Integer);
var I: Integer;
begin
  for I := Max(AFrom, 1) to ATo do
    if AFrom = 0 then PreloadModule(AName) else PreloadModule(AName + IntToStr(I));
  Check(RunMicrotasks, 'the imports did not begin');
end;

procedure THost.WaitAsEntry(ANumber: Integer);
var Phase: Integer;
begin
  Check(RunModuleFile('app:main' + IntToStr(ANumber), Phase) and EntryEvaluationPending, 'the entry should wait');
end;

function THost.AskedAgain: UnicodeString;
var R: TGocciaRunResult;
begin
  Asked := '';
  Counts := True;
  { every job this makes collects, and each collection checks the heap: a segment the walk left behind would show }
  GCStress := True;
  GCVerify := True;
  try
    Engine.ResumeImports;
  finally
    GCStress := False;
    GCVerify := False;
  end;
  R := Engine.RunPending(0);
  Check(R.Ok, 'a step: ' + string(R.ErrorMessage));
  Counts := False;
  Result := Asked;
end;

{ more imports than two segments hold, tried again in the order they began to wait, those made since a mark dropped,
  and an entry's wait ended among them }
procedure CheckOrder;
var Host: THost; Mark: Int64; Again: Integer;
begin
  Host := THost.Create;
  try
    Host.Wait('app:a', 1, 700);
    for Again := 1 to 2 do Expect(Host.AskedAgain, Names('app:a', 1, 700), 'every import tried again');
    Mark := ImportMark;
    Host.Wait('app:b', 1, 700);
    DiscardWaitingImportsFrom(Mark);
    Expect(Host.AskedAgain, Names('app:a', 1, 700), 'the imports before the mark');
    DiscardWaitingImportsFrom(ImportMark);
    Expect(Host.AskedAgain, Names('app:a', 1, 700), 'no import after the mark');

    { an entry in the middle, whose wait ends: the others stay in their order }
    Host.WaitAsEntry(1);
    Host.Wait('app:d', 1, 700);
    Check(EndEntryWait, 'the entry waited for nothing');
    Pending := VUndefined;
    Check(not EndEntryWait, 'the entry waited twice');
    Expect(Host.AskedAgain, Names('app:a', 1, 700) + Names('app:d', 1, 700), 'the imports around the entry');

    { all of them dropped }
    DiscardWaitingImportsFrom(0);
    Check(not ImportsWaiting, 'imports wait after all were dropped');
    Expect(Host.AskedAgain, '', 'none left');
  finally
    Host.Free;
  end;
end;

type
  { nanoseconds, the least of some tries }
  TTimes = record
    Resume, Discard, EndWait: Int64;
  end;

function TimesOf(ACount: Integer): TTimes;
const
  TRIES = 5;
var Host: THost; Try_, Queued: Integer; T: Int64; List: TValue;
begin
  Result.Resume := High(Int64);
  Result.Discard := High(Int64);
  Result.EndWait := High(Int64);
  for Try_ := 1 to TRIES do
  begin
    Host := THost.Create;
    try
      Host.Wait('app:late', 0, ACount);
      { a collection of this heap is not what is measured }
      CollectMinor;
      CollectMajor;
      T := GetNanoseconds;
      DiscardWaitingImportsFrom(ImportMark);
      Result.Discard := Min(Result.Discard, GetNanoseconds - T);

      Queued := PendingJobCount;
      List := WaitingImportList;
      PushRoot(List);
      T := GetNanoseconds;
      ResumeWaitingImports;
      Result.Resume := Min(Result.Resume, GetNanoseconds - T);
      Check(PendingJobCount = Queued + ACount, 'an import was not tried again');
      DiscardJobsAfter(Queued);
      PutBackWaitingImports(RootAt(TempTop - 1));
      PopRoots(1);

      Host.WaitAsEntry(1);
      T := GetNanoseconds;
      Check(EndEntryWait, 'the entry waited for nothing');
      Result.EndWait := Min(Result.EndWait, GetNanoseconds - T);
      Pending := VUndefined;
    finally
      Host.Free;
    end;
  end;
end;

procedure CheckGrowth;
const
  FEW = 10000;
  TIMES_MORE = 16;
  { linear work takes TIMES_MORE times as long, a little more for memory out of the caches; a walk from the start for
    each import, about the square of it }
  AT_MOST = 4 * TIMES_MORE;
var A, B: TTimes;

  procedure Compare(const AWhat: string; ALittle, AMuch: Int64);
  begin
    WriteLn(Format('     %s: %.3f ms for %d imports, %.3f ms for %d', [AWhat, ALittle / 1e6, FEW, AMuch / 1e6,
      FEW * TIMES_MORE]));
    Check(AMuch <= Max(ALittle, 1) * AT_MOST, Format('%s took %.0f times as long for %d times as many imports',
      [AWhat, AMuch / Max(ALittle, 1), TIMES_MORE]));
  end;

begin
  A := TimesOf(FEW);
  B := TimesOf(FEW * TIMES_MORE);
  Compare('all tried again', A.Resume, B.Resume);
  Compare('those since a mark dropped', A.Discard, B.Discard);
  Compare('an entry''s wait ended', A.EndWait, B.EndWait);
end;

begin
  CheckOrder;
  CheckGrowth;
  if Failures > 0 then Halt(1);
  WriteLn('Waiting imports: passed');
end.
