program TextDecodeAllocationsTest;

{ TextDecoder.prototype.decode and String.fromCharCode make no RTL allocation for each byte or call (#2351): the same
  script over 100,000 bytes or calls asks the RTL heap for no more blocks than over 1,000, give or take the engine's
  own heap pages. A loop that allocated once per byte or call cost about 8 million allocations for an 8 MB Response
  body, which heaptrc, taking one lock for each, made time out with the memory-safety job's four workers. Prints
  "Text decode allocations: passed". }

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
  WriteLn('Text decode allocations: passed');
end.
