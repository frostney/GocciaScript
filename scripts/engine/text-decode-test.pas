program TextDecodeTest;

{ TextDecoder.prototype.decode and String.fromCharCode make no RTL allocation for each byte or call (#2351): the same
  script over 100,000 bytes or calls asks the RTL heap for no more blocks than over 1,000, give or take the engine's
  own heap pages. A loop that allocated once per byte or call cost about 8 million allocations for an 8 MB Response
  body, which heaptrc, taking one lock for each, made time out with the memory-safety job's four workers.
  The host's decoder charges each byte it reads to an instruction limit, as the prelude's loop was charged for its
  steps: 100,000 bytes cost at least 99,000 more than 1,000, exactly a chunk and calls shorter than one are charged
  too, a limit below the charge ends the run, and a fatal decoder stops at the first ill-formed byte.
  Prints "Text decode: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,
  Goccia.Embed;

const
  SMALL_N = 1000;
  LARGE_N = 100000;
  { the engine's heap pages for 100,000 more one-character strings and the array holding them, with room to spare:
    one allocation per byte or call would be 99,000 more }
  ALLOWED_GROWTH = 2000;
  { the bytes the host's decoder reads between two charges of an instruction limit (Goccia.HostAPI) }
  UTF8_CHUNK = 4096;

var
  PreviousManager: TMemoryManager;
  Allocations: Int64;
  Counting: Boolean;

function CountingGetMem(Size: PtrUInt): Pointer;
begin
  if Counting then Inc(Allocations);
  Result := PreviousManager.GetMem(Size);
end;

function CountingAllocMem(Size: PtrUInt): Pointer;
begin
  if Counting then Inc(Allocations);
  Result := PreviousManager.AllocMem(Size);
end;

function CountingReAllocMem(var P: Pointer; Size: PtrUInt): Pointer;
begin
  if Counting then Inc(Allocations);
  Result := PreviousManager.ReAllocMem(P, Size);
end;

procedure Check(ACondition: Boolean; const AMessage: UnicodeString);
begin
  if not ACondition then raise Exception.Create(AMessage);
end;

function Run(AEngine: TGocciaEngine; const ASource: UnicodeString): UnicodeString;
var
  R: TGocciaRunResult;
begin
  R := AEngine.Run('/probe.js', ASource);
  Check(R.Ok, 'the script failed: ' + R.ErrorMessage);
  Result := R.ResultText;
end;

// the RTL allocations of one run of Source with N in place of each {N}, its result checked against Expected
function CountRun(AEngine: TGocciaEngine; const ASource: UnicodeString; N: Integer;
  const AExpected: UnicodeString): Int64;
var
  Text: UnicodeString;
begin
  Allocations := 0;
  Counting := True;
  Text := Run(AEngine, UnicodeString(StringReplace(string(ASource), '{N}', IntToStr(N), [rfReplaceAll])));
  Counting := False;
  Result := Allocations;
  Check(Text = UnicodeString(StringReplace(string(AExpected), '{N}', IntToStr(N), [])),
    'the script gave ' + Text);
end;

// the instructions one run of Source takes, measured on an engine of its own
function MeasureRun(const ASource: UnicodeString; ACap: Int64; out AResult: TGocciaRunResult): Int64;
var
  Engine: TGocciaEngine;
begin
  Engine := TGocciaEngine.Create;
  try
    Engine.ResultForm := grfString;
    Engine.MaxInstructions := ACap;
    Engine.MeasureInstructions := True;
    AResult := Engine.Run('/measure.js', ASource);
    Check(AResult.HasInstructionCount, 'the run was not measured');
    Result := AResult.InstructionCount;
  finally
    Engine.Free;
  end;
end;

// the instructions decoding N bytes of Fill (a fatal decoder when Fatal) takes beyond making the bytes, and the result
function DecodeCharge(N, Fill: Integer; Fatal: Boolean; ACap: Int64; out AResult: TGocciaRunResult): Int64;
const
  BYTES_SOURCE = 'new Uint8Array(%d).fill(%d)';
var
  Bytes, Source: UnicodeString;
  Baseline: TGocciaRunResult;
begin
  Bytes := UnicodeString(Format(BYTES_SOURCE, [N, Fill]));
  if Fatal then
    Source := '(() => { try { return new TextDecoder("utf-8", { fatal: true }).decode(' + Bytes + ').length; } ' +
      'catch (e) { return e.name; } })()'
  else Source := 'new TextDecoder().decode(' + Bytes + ').length';
  Result := MeasureRun(Source, ACap, AResult) - MeasureRun('new TextDecoder(); ' + Bytes + '.length', 0, Baseline);
  Check(Baseline.Ok, 'the baseline failed: ' + Baseline.ErrorMessage);
end;

procedure CheckDecodeCharges;
const
  REPEATS = 100;
  { decodes of 0 or of 100 bytes, REPEATS times: each shorter than a chunk }
  REPEATED = 'Array.from({ length: %d }, () => new TextDecoder().decode(new Uint8Array(%d).fill(97)).length).length';
var
  R: TGocciaRunResult;
  AtNone, AtChunk, AtSmall, AtLarge, FatalSmall, FatalLarge, ShortNone, ShortSome: Int64;
begin
  AtNone := DecodeCharge(0, 97, False, 0, R);
  Check(R.Ok and (R.ResultText = '0'), 'the empty decode gave ' + R.ResultText + R.ErrorMessage);
  AtChunk := DecodeCharge(UTF8_CHUNK, 97, False, 0, R);
  Check(R.Ok and (R.ResultText = IntToStr(UTF8_CHUNK)), 'the chunk decode gave ' + R.ResultText + R.ErrorMessage);
  AtSmall := DecodeCharge(SMALL_N, 97, False, 0, R);
  Check(R.Ok and (R.ResultText = IntToStr(SMALL_N)), 'the small decode gave ' + R.ResultText + R.ErrorMessage);
  AtLarge := DecodeCharge(LARGE_N, 97, False, 0, R);
  Check(R.Ok and (R.ResultText = IntToStr(LARGE_N)), 'the large decode gave ' + R.ResultText + R.ErrorMessage);
  WriteLn('TextDecoder.prototype.decode: ', AtNone, ' instructions for 0 bytes, ', AtChunk, ' for ', UTF8_CHUNK, ', ',
    AtSmall, ' for ', SMALL_N, ', ', AtLarge, ' for ', LARGE_N);
  { one unit for each byte read, a chunk exactly and the bytes after the last chunk included }
  Check(AtChunk - AtNone >= UTF8_CHUNK, 'decoding exactly a chunk charged only ' + IntToStr(AtChunk - AtNone));
  Check(AtLarge - AtSmall >= LARGE_N - SMALL_N, 'decoding ' + IntToStr(LARGE_N - SMALL_N) +
    ' more bytes charged only ' + IntToStr(AtLarge - AtSmall) + ' more instructions');
  ShortNone := MeasureRun(UnicodeString(Format(REPEATED, [REPEATS, 0])), 0, R);
  Check(R.Ok, 'the repeated empty decodes failed: ' + R.ErrorMessage);
  ShortSome := MeasureRun(UnicodeString(Format(REPEATED, [REPEATS, 100])), 0, R);
  Check(R.Ok, 'the repeated short decodes failed: ' + R.ErrorMessage);
  WriteLn('TextDecoder.prototype.decode, ', REPEATS, ' calls: ', ShortNone, ' instructions for 0 bytes each, ',
    ShortSome, ' for 100');
  { the fills charge one unit a byte too: the decodes at least as much again }
  Check(ShortSome - ShortNone >= 2 * REPEATS * 100, IntToStr(REPEATS) + ' decodes of 100 bytes charged only ' +
    IntToStr(ShortSome - ShortNone) + ' more instructions than of none, their fills included');
  { a limit the bytes fit under but the decode does not }
  MeasureRun('new TextDecoder().decode(new Uint8Array(' + IntToStr(LARGE_N) + ').fill(97)).length',
    LARGE_N + AtSmall + 2 * UTF8_CHUNK, R);
  Check(R.Aborted = gaInstructionLimit, 'a limit below the large decode''s charge did not end the run');
  FatalSmall := DecodeCharge(1, $FF, True, 0, R);
  Check(R.Ok and (R.ResultText = 'TypeError'), 'the small fatal decode gave ' + R.ResultText + R.ErrorMessage);
  FatalLarge := DecodeCharge(LARGE_N, $FF, True, 0, R);
  Check(R.Ok and (R.ResultText = 'TypeError'), 'the large fatal decode gave ' + R.ResultText + R.ErrorMessage);
  WriteLn('fatal TextDecoder.prototype.decode: ', FatalSmall, ' instructions for 1 ill-formed byte, ', FatalLarge,
    ' for ', LARGE_N);
  Check(FatalLarge = FatalSmall, 'a fatal decode charged ' + IntToStr(FatalLarge - FatalSmall) +
    ' more instructions for bytes after its first error');
end;

procedure CheckGrowth(AEngine: TGocciaEngine; const AName, ASource, AExpected: UnicodeString);
var
  AtSmall, AtLarge: Int64;
begin
  { a first run compiles what the script calls lazily, so the counted runs differ only in N }
  CountRun(AEngine, ASource, SMALL_N, AExpected);
  AtSmall := CountRun(AEngine, ASource, SMALL_N, AExpected);
  AtLarge := CountRun(AEngine, ASource, LARGE_N, AExpected);
  WriteLn(AName, ': ', AtSmall, ' RTL allocations for ', SMALL_N, ', ', AtLarge, ' for ', LARGE_N);
  Check(AtLarge - AtSmall <= ALLOWED_GROWTH, AName + ' made ' + IntToStr(AtLarge - AtSmall) +
    ' more RTL allocations for ' + IntToStr(LARGE_N - SMALL_N) + ' more bytes or calls');
end;

var
  Manager: TMemoryManager;
  Engine: TGocciaEngine;
begin
  GetMemoryManager(PreviousManager);
  Manager := PreviousManager;
  Manager.GetMem := @CountingGetMem;
  Manager.AllocMem := @CountingAllocMem;
  Manager.ReAllocMem := @CountingReAllocMem;
  SetMemoryManager(Manager);
  try
    Engine := TGocciaEngine.Create;
    try
      Engine.ResultForm := grfString;
      CheckGrowth(Engine, 'TextDecoder.prototype.decode',
        // one U+FFFD, one two-byte character, then ASCII: {N} - 1 code units
        '((s) => (s.length === {N} - 1) + ":" + s.charCodeAt(0).toString(16) + ":" + ' +
        's.charCodeAt(1).toString(16) + ":" + s.charCodeAt(2))' +
        '(new TextDecoder().decode(new Uint8Array({N}).fill(0xFF).fill(0xC3, 1).fill(0xA9, 2).fill(97, 3)))',
        'true:fffd:e9:97');
      CheckGrowth(Engine, 'String.fromCharCode',
        'Array.from({ length: {N} }, (_, i) => String.fromCharCode(97 + (i & 15), 98)).length', '{N}');
    finally
      Engine.Free;
    end;
  finally
    SetMemoryManager(PreviousManager);
  end;
  CheckDecodeCharges;
  WriteLn('Text decode: passed');
end.
