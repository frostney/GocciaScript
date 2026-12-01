program TextDecodeTest;

{ TextDecoder.prototype.decode and String.fromCharCode make no RTL allocation for each byte or call (#2351): the same
  script over 100,000 bytes or calls asks the RTL heap for no more blocks than over 1,000, give or take the engine's
  own heap pages. A loop that allocated once per byte or call cost about 8 million allocations for an 8 MB Response
  body, which heaptrc, taking one lock for each, made time out with the memory-safety job's four workers.
  The host's decoder charges each byte it reads to an instruction limit, as the prelude's loop was charged for its
  steps: 100,000 bytes cost at least 99,000 more than 1,000, exactly a chunk and calls shorter than one are charged
  too, a limit below the charge ends the run, and a fatal decoder stops at the first ill-formed byte, charged for the
  bytes it read. A SharedArrayBuffer's bytes are copied first, and the copy is charged as it is made.
  A single-byte decoder (latin1) is held to the same: no RTL allocation per byte, one unit a byte, a limit below the
  charge ends the run, and a fatal decoder (iso-8859-3, whose index has no code point for A5) stops at the chunk
  holding the first such byte, allocating nothing.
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

function CountingGetMem(ASize: PtrUInt): Pointer;
begin
  if Counting then Inc(Allocations);
  Result := PreviousManager.GetMem(ASize);
end;

function CountingAllocMem(ASize: PtrUInt): Pointer;
begin
  if Counting then Inc(Allocations);
  Result := PreviousManager.AllocMem(ASize);
end;

function CountingReAllocMem(var P: Pointer; ASize: PtrUInt): Pointer;
begin
  if Counting then Inc(Allocations);
  Result := PreviousManager.ReAllocMem(P, ASize);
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

// the instructions decoding the bytes Bytes makes (a fatal decoder when Fatal) takes beyond making them, and the result
function DecodeChargeOf(const ABytes: UnicodeString; AFatal: Boolean; ACap: Int64; out AResult: TGocciaRunResult): Int64;
var
  Source: UnicodeString;
  Baseline: TGocciaRunResult;
begin
  if AFatal then
    Source := '(() => { try { return new TextDecoder("utf-8", { fatal: true }).decode(' + ABytes + ').length; } ' +
      'catch (e) { return e.name; } })()'
  else Source := 'new TextDecoder().decode(' + ABytes + ').length';
  Result := MeasureRun(Source, ACap, AResult) - MeasureRun('new TextDecoder(); ' + ABytes + '.length', 0, Baseline);
  Check(Baseline.Ok, 'the baseline failed: ' + Baseline.ErrorMessage);
end;

// DecodeChargeOf for N bytes of Fill
function DecodeCharge(N, AFill: Integer; AFatal: Boolean; ACap: Int64; out AResult: TGocciaRunResult): Int64;
begin
  Result := DecodeChargeOf(UnicodeString(Format('new Uint8Array(%d).fill(%d)', [N, AFill])), AFatal, ACap, AResult);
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
  { the byte that ends an ill-formed sequence is read, so charged: E2 41 reads two bytes, FF 41 one }
  FatalSmall := DecodeChargeOf('new Uint8Array([0xFF, 0x41])', True, 0, R);
  Check(R.Ok and (R.ResultText = 'TypeError'), 'the fatal decode of FF 41 gave ' + R.ResultText + R.ErrorMessage);
  FatalLarge := DecodeChargeOf('new Uint8Array([0xE2, 0x41])', True, 0, R);
  Check(R.Ok and (R.ResultText = 'TypeError'), 'the fatal decode of E2 41 gave ' + R.ResultText + R.ErrorMessage);
  Check(FatalLarge - FatalSmall = 1, 'the fatal decode of E2 41 charged ' + IntToStr(FatalLarge - FatalSmall) +
    ' more than FF 41, not the one byte more it read');
  { a SharedArrayBuffer's bytes are copied before they are decoded, and the copy is charged as it is made: a fatal
    decoder that stops at the first byte still pays for the copy, and a limit below it ends the run }
  FatalLarge := DecodeChargeOf(UnicodeString(Format('new Uint8Array(new SharedArrayBuffer(%d)).fill(0xFF)', [LARGE_N])),
    True, 0, R);
  Check(R.Ok and (R.ResultText = 'TypeError'), 'the shared fatal decode gave ' + R.ResultText + R.ErrorMessage);
  WriteLn('fatal TextDecoder.prototype.decode of shared bytes: ', FatalLarge, ' instructions for ', LARGE_N);
  Check(FatalLarge - FatalSmall >= LARGE_N, 'copying ' + IntToStr(LARGE_N) + ' shared bytes charged only ' +
    IntToStr(FatalLarge - FatalSmall));
  MeasureRun(UnicodeString(Format('(() => { try { return new TextDecoder("utf-8", { fatal: true }).decode(' +
    'new Uint8Array(new SharedArrayBuffer(%d)).fill(0xFF)); } catch (e) { return e.name; } })()', [LARGE_N])),
    LARGE_N + LARGE_N div 2, R);
  Check(R.Aborted = gaInstructionLimit, 'a limit below the shared copy''s charge did not end the run');
end;

// the instructions decoding the bytes Bytes makes with Label (a fatal decoder when Fatal) takes beyond making them
function SingleByteChargeOf(const ALabel, ABytes: UnicodeString; AFatal: Boolean; ACap: Int64;
  out AResult: TGocciaRunResult): Int64;
var
  Source: UnicodeString;
  Baseline: TGocciaRunResult;
begin
  if AFatal then
    Source := '(() => { try { return new TextDecoder("' + ALabel + '", { fatal: true }).decode(' + ABytes +
      ').length; } catch (e) { return e.name; } })()'
  else Source := 'new TextDecoder("' + ALabel + '").decode(' + ABytes + ').length';
  Result := MeasureRun(Source, ACap, AResult) -
    MeasureRun('new TextDecoder("' + ALabel + '"); ' + ABytes + '.length', 0, Baseline);
  Check(Baseline.Ok, 'the baseline failed: ' + Baseline.ErrorMessage);
end;

procedure CheckSingleByteCharges;
var
  R: TGocciaRunResult;
  AtNone, AtSmall, AtLarge, FatalFirst, FatalAtStart, FatalAtEnd, SharedLarge, SharedFatal: Int64;
begin
  AtNone := SingleByteChargeOf('latin1', 'new Uint8Array(0)', False, 0, R);
  Check(R.Ok and (R.ResultText = '0'), 'the empty latin1 decode gave ' + R.ResultText + R.ErrorMessage);
  AtSmall := SingleByteChargeOf('latin1', UnicodeString(Format('new Uint8Array(%d).fill(0xE9)', [SMALL_N])), False,
    0, R);
  Check(R.Ok and (R.ResultText = IntToStr(SMALL_N)), 'the small latin1 decode gave ' + R.ResultText + R.ErrorMessage);
  AtLarge := SingleByteChargeOf('latin1', UnicodeString(Format('new Uint8Array(%d).fill(0xE9)', [LARGE_N])), False,
    0, R);
  Check(R.Ok and (R.ResultText = IntToStr(LARGE_N)), 'the large latin1 decode gave ' + R.ResultText + R.ErrorMessage);
  WriteLn('latin1 TextDecoder.prototype.decode: ', AtNone, ' instructions for 0 bytes, ', AtSmall, ' for ', SMALL_N,
    ', ', AtLarge, ' for ', LARGE_N);
  Check(AtLarge - AtSmall >= LARGE_N - SMALL_N, 'decoding ' + IntToStr(LARGE_N - SMALL_N) +
    ' more latin1 bytes charged only ' + IntToStr(AtLarge - AtSmall) + ' more instructions');
  Check(AtSmall - AtNone >= SMALL_N, 'decoding ' + IntToStr(SMALL_N) + ' latin1 bytes charged only ' +
    IntToStr(AtSmall - AtNone));
  MeasureRun('new TextDecoder("latin1").decode(new Uint8Array(' + IntToStr(LARGE_N) + ').fill(0xE9)).length',
    LARGE_N + AtSmall + 2 * UTF8_CHUNK, R);
  Check(R.Aborted = gaInstructionLimit, 'a limit below the large latin1 decode''s charge did not end the run');
  { a fatal decoder charges the chunks it scanned for a byte with no code point, through the one holding it }
  FatalFirst := SingleByteChargeOf('iso-8859-3', 'new Uint8Array([0xA5])', True, 0, R);
  Check(R.Ok and (R.ResultText = 'TypeError'), 'the fatal decode of A5 gave ' + R.ResultText + R.ErrorMessage);
  FatalAtStart := SingleByteChargeOf('iso-8859-3',
    UnicodeString(Format('new Uint8Array(%d).fill(0x41).fill(0xA5, 0, 1)', [LARGE_N])), True, 0, R);
  Check(R.Ok and (R.ResultText = 'TypeError'), 'the fatal decode starting with A5 gave ' + R.ResultText +
    R.ErrorMessage);
  FatalAtEnd := SingleByteChargeOf('iso-8859-3',
    UnicodeString(Format('new Uint8Array(%d).fill(0x41).fill(0xA5, %d)', [LARGE_N, LARGE_N - 1])), True, 0, R);
  Check(R.Ok and (R.ResultText = 'TypeError'), 'the fatal decode ending with A5 gave ' + R.ResultText + R.ErrorMessage);
  WriteLn('fatal iso-8859-3 TextDecoder.prototype.decode: ', FatalFirst, ' instructions for A5, ', FatalAtStart,
    ' for ', LARGE_N, ' bytes starting with it, ', FatalAtEnd, ' for ', LARGE_N, ' ending with it');
  Check(FatalAtStart - FatalFirst <= UTF8_CHUNK, 'a fatal decode charged ' + IntToStr(FatalAtStart - FatalFirst) +
    ' more instructions for the bytes after the chunk holding its first error');
  Check(FatalAtEnd - FatalAtStart >= LARGE_N - UTF8_CHUNK, 'a fatal decode that scanned ' + IntToStr(LARGE_N) +
    ' bytes charged only ' + IntToStr(FatalAtEnd - FatalAtStart) + ' more than one that stopped in the first chunk');
  { a SharedArrayBuffer's bytes are charged once, as they are copied: the decode costs what a plain buffer's does,
    a fatal decoder that stops in the first chunk still pays for the whole copy, and a limit below the copy ends the
    run }
  SharedLarge := SingleByteChargeOf('latin1',
    UnicodeString(Format('new Uint8Array(new SharedArrayBuffer(%d)).fill(0xE9)', [LARGE_N])), False, 0, R);
  Check(R.Ok and (R.ResultText = IntToStr(LARGE_N)), 'the shared latin1 decode gave ' + R.ResultText + R.ErrorMessage);
  SharedFatal := SingleByteChargeOf('iso-8859-3',
    UnicodeString(Format('new Uint8Array(new SharedArrayBuffer(%d)).fill(0x41).fill(0xA5, 0, 1)', [LARGE_N])), True,
    0, R);
  Check(R.Ok and (R.ResultText = 'TypeError'), 'the shared fatal decode gave ' + R.ResultText + R.ErrorMessage);
  WriteLn('latin1 TextDecoder.prototype.decode of shared bytes: ', SharedLarge, ' instructions for ', LARGE_N,
    '; fatal iso-8859-3 of shared bytes starting with A5: ', SharedFatal);
  Check(Abs(SharedLarge - AtLarge) <= UTF8_CHUNK, 'decoding ' + IntToStr(LARGE_N) + ' shared bytes charged ' +
    IntToStr(SharedLarge) + ', not about the ' + IntToStr(AtLarge) + ' a plain buffer''s cost');
  Check(SharedFatal - FatalFirst >= LARGE_N - UTF8_CHUNK, 'copying ' + IntToStr(LARGE_N) +
    ' shared bytes for a fatal decode charged only ' + IntToStr(SharedFatal - FatalFirst));
  MeasureRun(UnicodeString(Format('new TextDecoder("latin1").decode(' +
    'new Uint8Array(new SharedArrayBuffer(%d)).fill(0xE9)).length', [LARGE_N])), LARGE_N + LARGE_N div 2, R);
  Check(R.Aborted = gaInstructionLimit, 'a limit below the shared latin1 copy''s charge did not end the run');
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
      CheckGrowth(Engine, 'latin1 TextDecoder.prototype.decode',
        // A5, E9 and 80 as windows-1252 decodes them, then ASCII: {N} code units
        '((s) => (s.length === {N}) + ":" + s.charCodeAt(0).toString(16) + ":" + s.charCodeAt(1).toString(16) + ":" + ' +
        's.charCodeAt(2).toString(16) + ":" + s.charCodeAt(3))' +
        '(new TextDecoder("latin1").decode(new Uint8Array({N}).fill(0xA5).fill(0xE9, 1).fill(0x80, 2).fill(97, 3)))',
        'true:a5:e9:20ac:97');
      CheckGrowth(Engine, 'String.fromCharCode',
        'Array.from({ length: {N} }, (_, i) => String.fromCharCode(97 + (i & 15), 98)).length', '{N}');
    finally
      Engine.Free;
    end;
  finally
    SetMemoryManager(PreviousManager);
  end;
  CheckDecodeCharges;
  CheckSingleByteCharges;
  WriteLn('Text decode: passed');
end.
