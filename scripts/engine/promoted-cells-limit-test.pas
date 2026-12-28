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
  limit, and the shape's charge then had the next allocation refused too, in the catch block. }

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
  end;

const
  FIRST_LIMIT = 6 * 1024 * 1024;
  { no multiple of a page, a size class or the nursery }
  LIMIT_STEP = 1013 * 1024;
  LIMITS = 24;
  { a cell takes less than twice its size in old space }
  MOST_PAST = 2 * NURSERY_MIN_ROOM;
  PROGRAMS: array[0..9] of TProgram = (
    (Name: 'objects of two slots'; Setup: ''; Step: 'kept = { kept, n };'),
    (Name: 'objects of nine slots'; Setup: '';
     Step: 'kept = { kept, a: n, b: n, c: n, d: n, e: n, f: n, g: n, h: n };'),
    (Name: 'arrays of 62 elements'; Setup: ''; Step: 'kept = { kept, values: new Array(62).fill(0) };'),
    (Name: 'arrays of 130 elements'; Setup: ''; Step: 'kept = { kept, values: new Array(130).fill(0) };'),
    (Name: 'arrays of 260 elements'; Setup: ''; Step: 'kept = { kept, values: new Array(260).fill(0) };'),
    (Name: 'strings of 1,000 code units'; Setup: ''; Step: 'kept = { kept, text: "abcdefghij".repeat(100) + n };'),
    { cells born in old space beside a filling nursery, with a reservation each }
    (Name: 'arrays of 130 elements and every tenth of 9,000'; Setup: '';
     Step: 'kept = { kept, values: new Array(n % 10 === 9 ? 9000 : 130).fill(0) };'),
    (Name: 'array buffers beside arrays of 130 elements'; Setup: '';
     Step: 'kept = { kept, values: new Array(130).fill(0), bytes: n % 50 === 49 ? new ArrayBuffer(100000) : null };'),
    (Name: 'then on one pending promise'; Setup: 'const p = new Promise(() => {}); const f = () => {};';
     Step: 'p.then(f);'),
    { a refusal inside f rejects its promise, and the loop would go on to the next one }
    (Name: 'an await of one pending promise in each call';
     Setup: 'let started = 0; const p = new Promise(() => {}); const f = async () => { started++; await p; };';
     Step: 'f(); if (started !== n + 1) throw new RangeError("refused in the call");')
  );

var
  VMLimitHook: procedure = nil;
  { the most bytes a collection left over the limit in this run, and how many did }
  Past: Int64;
  Refusals: Integer;

procedure NoteLimit;
begin
  Past := Max(Past, HeapUsedBytes + HeapChargedExternalBytes - HeapCeiling);
  Inc(Refusals);
  VMLimitHook;
end;

function RunUnder(const P: TProgram; Limit: Int64; out Failure: UnicodeString): Boolean;
var Engine: TGocciaEngine; R: TGocciaRunResult; Prof: TLangProfile; Peak: Int64; ErrorText: UnicodeString;
begin
  Past := 0;
  Refusals := 0;
  Failure := '';
  Engine := TGocciaEngine.Create;
  try
    Prof := Default(TLangProfile);
    Prof.ForLoop := True;
    Engine.Profile := Prof;
    Engine.SourceKind := gskScript;
    Engine.ResultForm := grfString;
    Engine.MaxMemory := Limit;
    if not Engine.PrepareHost(ErrorText) then
    begin
      Failure := 'no host: ' + ErrorText;
      Exit(False);
    end;
    VMLimitHook := GCLimitHook;
    GCLimitHook := NoteLimit;
    try
      R := Engine.Run('/promoted-cells.js', 'let kept = null, n = 0, ended = ""; ' + P.Setup +
        ' try { for (;;) { ' + P.Step + ' n++; } } catch (e) { const told = { refusedWith: e.name }; ended = told.refusedWith; } ended;');
    finally
      GCLimitHook := VMLimitHook;
    end;
    Peak := HeapPeakBytes;
    if not R.Ok or (R.ResultText <> 'RangeError') then Failure := 'ended with ' + R.ResultText + R.ErrorMessage
    else if Past > MOST_PAST then Failure := 'a collection left the heap ' + IntToStr(Past) + ' bytes past the limit'
    { a rule that refused early would pass the check above }
    else if (Refusals = 0) and (Peak < Limit div 2) then
      Failure := 'refused with a heap of ' + IntToStr(Peak) + ' bytes at the most';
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
  if Failed > 0 then
  begin
    WriteLn(ErrOutput, Failed, ' runs failed');
    Halt(1);
  end;
  WriteLn('ok   ', Length(PROGRAMS), ' programs under ', LIMITS, ' memory limits, none past one by more than ', MOST_PAST,
    ' bytes');
end.
