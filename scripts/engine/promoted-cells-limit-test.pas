program PromotedCellsLimitTest;

{ The collection that tests the memory limit runs before the heap passes it, for cells of any size (#3812).

  A cell in the nursery takes its own size; one that survives takes its size class in old space, up to nearly twice as
  much (1,032 bytes take 2,048). The nursery's bound was the room left under the limit, so a nursery whose cells
  survived took the heap past it by megabytes: a list of arrays of 130 elements ended 5.6 MB past 24 MiB.

  Each program keeps what it makes until the limit refuses a step, and stops there. GCLimitHook runs when a full
  collection has left the cells and the charged bytes over the limit, so what they are over it by there is what the
  bound let through: at most what a nursery of NURSERY_MIN_ROOM bytes takes in old space. How full the nursery is when
  the limit comes near depends on the limit, so the programs run under many.

  Each catch block makes an object with a new shape: a refused reservation can leave the heap a few bytes within the
  limit, and the shape's charge then had the next allocation refused too, in the catch block.

  What a step asks for fits unless the limit is near: a refused step whose bytes would have fitted beside what the
  program keeps is a failure as well. A size chosen by a test that counts the nursery's cells otherwise than the
  reservation after it was refused, or made past the limit, with half the heap free.

  One cell more waits while the nursery's collection runs, and the test of the limit after it leaves that cell out: up to
  a sixteenth of the nursery's bound. WaitingCellPast fills the nursery with strings that take nearly twice their size
  in old space, all of them rooted, and has such a cell find it full.

  The last program recovers from each refusal: it drops a cache before the next one, so a full collection in between
  finds less than the last refusal left, and the row that ends a run at the eighth refusal (ADR 0185) never forms. The
  reservation that would not fit beside the nursery's garbage has to run that full collection, not the minor one
  alone. }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Math,
  SysUtils,
  Goccia.Core,
  Goccia.Embed;

type
  TProgram = record
    Name, Setup, Step: UnicodeString;
    { the bytes of the largest cell or block a step cannot do without, beside what the program keeps }
    Needs: Integer;
  end;

const
  FIRST_LIMIT = 6 * 1024 * 1024;
  { no multiple of a page or of the nursery }
  LIMIT_STEP = 1013 * 1024;
  LIMITS = 24;
  { a cell takes less than twice its size in old space }
  MOST_PAST = 2 * NURSERY_MIN_ROOM;
  PROGRAMS: array[0..11] of TProgram = (
    (Name: 'objects of two slots'; Setup: ''; Step: 'kept = { kept, n };'; Needs: 0),
    (Name: 'objects of nine slots'; Setup: '';
     Step: 'kept = { kept, a: n, b: n, c: n, d: n, e: n, f: n, g: n, h: n };'; Needs: 0),
    (Name: 'arrays of 62 elements'; Setup: ''; Step: 'kept = { kept, values: new Array(62).fill(0) };'; Needs: 0),
    (Name: 'arrays of 130 elements'; Setup: ''; Step: 'kept = { kept, values: new Array(130).fill(0) };'; Needs: 0),
    (Name: 'arrays of 260 elements'; Setup: ''; Step: 'kept = { kept, values: new Array(260).fill(0) };'; Needs: 0),
    (Name: 'strings of 1,000 code units'; Setup: ''; Step: 'kept = { kept, text: "abcdefghij".repeat(100) + n };';
     Needs: 0),
    { cells born in old space beside a filling nursery, with a reservation each }
    (Name: 'arrays of 130 elements and every tenth of 9,000'; Setup: '';
     Step: 'kept = { kept, values: new Array(n % 10 === 9 ? 9000 : 130).fill(0) };'; Needs: 72040),
    (Name: 'array buffers beside arrays of 130 elements'; Setup: '';
     Step: 'kept = { kept, values: new Array(130).fill(0), bytes: n % 50 === 49 ? new ArrayBuffer(100000) : null };';
     Needs: 100000),
    { one growth to twice the size, or to less when twice does not fit, once arrays beside it (about 2,200 bytes each
      with the object that holds them) have left room for about that, more of it under a small limit than under a
      large one: an array's elements, and a string's buffer }
    (Name: 'an array that grows beside arrays of 130 elements';
     Setup: 'const list = new Array(100000).fill(0), last = Math.floor((limit - 4100000) / 2112);';
     Step: 'if (n === last) list.push(n); kept = { kept, values: new Array(130).fill(0) };'; Needs: 850100),
    (Name: 'a string that grows beside arrays of 130 elements';
     Setup: 'const text = "0123456789".repeat(50000), last = Math.floor((limit - 4700000) / 2112);';
     Step: 'if (n === last) text + "2".repeat(600); kept = { kept, values: new Array(130).fill(0) };'; Needs: 1001300),
    (Name: 'then on one pending promise'; Setup: 'const p = new Promise(() => {}); const f = () => {};';
     Step: 'p.then(f);'; Needs: 0),
    { a refusal inside f rejects its promise, and the loop would go on to the next one }
    (Name: 'an await of one pending promise in each call';
     Setup: 'let started = 0; const p = new Promise(() => {}); const f = async () => { started++; await p; };';
     Step: 'f(); if (started !== n + 1) throw new RangeError("refused in the call");'; Needs: 0)
  );

  RECOVER_LIMIT = 16 * 1024 * 1024;
  { a cache of 2 MB, 4 MB of nursery garbage and an array of 10.5 MB: more than the limit, less without the garbage }
  RECOVER = 'let cache = new Array(250000).fill(1), junk, refused = 0; for (let round = 0; round < 12; round++) { ' +
    'cache = null; for (let i = 0; i < 3700; i++) junk = new Array(130).fill(0); junk = new Array(1312500).fill(0); ' +
    'junk = null; cache = new Array(250000).fill(1); try { new Array(2000000).fill(0); } catch (e) { refused++; } } ' +
    'refused;';

var
  VMLimitHook: procedure = nil;
  { the most bytes a collection left over the limit in this run }
  Past: Int64;

procedure NoteLimit;
begin
  Past := Max(Past, HeapUsedBytes + HeapChargedExternalBytes - HeapCeiling);
  VMLimitHook;
end;

function NewEngineUnder(Limit: Int64): TGocciaEngine;
var Prof: TLangProfile;
begin
  Result := TGocciaEngine.Create;
  Prof := Default(TLangProfile);
  Prof.ForLoop := True;
  Result.Profile := Prof;
  Result.SourceKind := gskScript;
  Result.ResultForm := grfString;
  Result.MaxMemory := Limit;
end;

function Recovers: Boolean;
var Engine: TGocciaEngine; R: TGocciaRunResult;
begin
  Engine := NewEngineUnder(RECOVER_LIMIT);
  try
    R := Engine.Run('/recovers.js', RECOVER);
    Result := R.Ok and (R.ResultText = '12');
    if not Result then
      WriteLn(ErrOutput, 'FAIL twelve refusals with a cache dropped between them: ended with ', R.ResultText,
        R.ErrorMessage);
  finally
    Engine.Free;
  end;
end;

{ how far the cell that finds a full nursery takes the heap past Limit }
function WaitingCellPast(Limit: Int64): Int64;
const
  { 8,200 bytes, which take 16,384 }
  UNITS = 4088;
var Small, Made: Integer;

  { roots Most strings, or as many as the nursery takes when Most is 0, then makes one of a sixteenth of their bytes }
  procedure Fill(Most: Integer);
  var Engine: TGocciaEngine; S: PStr; ErrorText: UnicodeString; Before: Int64;
  begin
    Engine := NewEngineUnder(Limit);
    try
      if not Engine.PrepareHost(ErrorText) then raise Exception.Create('no host');
      VMLimitHook := GCLimitHook;
      GCLimitHook := nil;
      { (a run sets the limit from MaxMemory; the collection fits the nursery to it) }
      HeapCeiling := Limit;
      CollectMinor;
      CollectMajor;
      Before := GCMinorCount;
      Made := 0;
      while (Most = 0) or (Made < Most) do
      begin
        if not NewStringReserved(UNITS, S) then Break;
        PushRoot(MkPtr(S));
        Inc(Made);
        if GCMinorCount <> Before then Break;
      end;
      if Most > 0 then
      begin
        if GCMinorCount <> Before then raise Exception.Create('the nursery was full too early');
        if NewStringReserved(Made * (UNITS div 16), S) and (GCMinorCount = Before) then
          raise Exception.Create('the nursery was not full');
        Result := HeapUsedBytes + HeapChargedExternalBytes - Limit;
      end;
      PopRoots(Made);
      GCLimitHook := VMLimitHook;
    finally
      Engine.Free;
    end;
  end;

begin
  Fill(0);
  { the last one found the nursery full; one less again, as two engines' charged bytes can differ by a few }
  Small := Made - 2;
  Fill(Small);
end;

function RunUnder(const P: TProgram; Limit: Int64; out Failure: UnicodeString): Boolean;
var Engine: TGocciaEngine; R: TGocciaRunResult; Left: Int64; ErrorText: UnicodeString;
begin
  Past := 0;
  Failure := '';
  Engine := NewEngineUnder(Limit);
  try
    if not Engine.PrepareHost(ErrorText) then
    begin
      Failure := 'no host: ' + ErrorText;
      Exit(False);
    end;
    VMLimitHook := GCLimitHook;
    GCLimitHook := NoteLimit;
    try
      R := Engine.Run('/promoted-cells.js',
        'const limit = ' + IntToStr(Limit) + '; let kept = null, n = 0, ended = ""; ' + P.Setup +
        ' try { for (;;) { ' + P.Step +
        ' n++; } } catch (e) { const told = { refusedWith: e.name }; ended = told.refusedWith; } ended;');
    finally
      GCLimitHook := nil;
    end;
    { what the limit leaves beside what the program keeps }
    CollectMinor;
    CollectMajor;
    GCLimitHook := VMLimitHook;
    Left := Limit - HeapUsedBytes - HeapChargedExternalBytes;
    if not R.Ok or (R.ResultText <> 'RangeError') then Failure := 'ended with ' + R.ResultText + R.ErrorMessage
    else if Past > MOST_PAST then Failure := 'a collection left the heap ' + IntToStr(Past) + ' bytes past the limit'
    else if Left > P.Needs + MOST_PAST then
      Failure := 'refused a step with ' + IntToStr(Left) + ' bytes free that needs ' + IntToStr(P.Needs);
  finally
    Engine.Free;
  end;
  Result := Failure = '';
end;

var
  I, J, Failed: Integer;
  Most, Limit: Int64;
  Failure, First: UnicodeString;
begin
  Failed := 0;
  for I := 0 to High(PROGRAMS) do
  begin
    J := 0;
    Most := 0;
    First := '';
    while J < LIMITS do
    begin
      Limit := FIRST_LIMIT + Int64(J) * LIMIT_STEP;
      if not RunUnder(PROGRAMS[I], Limit, Failure) then
      begin
        Inc(Failed);
        if First = '' then First := ', the first at ' + IntToStr(Limit) + ': ' + Failure;
      end;
      Most := Max(Most, Past);
      Inc(J);
    end;
    if First <> '' then WriteLn(ErrOutput, 'FAIL ', PROGRAMS[I].Name, First);
    WriteLn('     ', PROGRAMS[I].Name, ': at most ', Most, ' bytes past the limit');
  end;
  Most := Low(Int64);
  for J := 0 to LIMITS - 1 do
  begin
    Limit := FIRST_LIMIT + Int64(J) * LIMIT_STEP;
    Past := WaitingCellPast(Limit);
    if Past > MOST_PAST then
    begin
      Inc(Failed);
      WriteLn(ErrOutput, 'FAIL a cell that waits for the nursery''s collection takes the heap ', Past,
        ' bytes past ', Limit);
    end;
    Most := Max(Most, Past);
  end;
  WriteLn('     a cell that waits for the nursery''s collection: at most ', Most, ' bytes past the limit');
  if not Recovers then Inc(Failed);
  if Failed > 0 then
  begin
    WriteLn(ErrOutput, Failed, ' runs failed');
    Halt(1);
  end;
  WriteLn('ok   ', Length(PROGRAMS), ' programs under ', LIMITS, ' memory limits, none past one by more than ',
    MOST_PAST, ' bytes');
end.
