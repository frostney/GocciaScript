unit Goccia.Regex;
{ The engine's regex matcher. It runs the bytecode of Goccia's regex compiler (Goccia.RegExp.Compiler, unchanged)
  with the semantics of Goccia's VM (Goccia.RegExp.VM), restructured for the engine:

  - it reads the engine's UTF-16 string characters in place: no copy of the subject, no UTF-8 round trip;
  - a match attempt allocates nothing: each lookaround depth has a context whose backtrack stack is one
    flat Integer array (frames hold the capture slots and repeat stack inline) and whose memo is reset in
    O(1) by a generation number, so trying the next start position costs a few stores;
  - patterns whose every path starts with ^ are tried only where ^ can hold, and an unanchored search
    skips to positions whose code unit can start a match (a first-character set computed from the bytecode);
  - the matching loop has no nested procedures (FPC keeps a nested procedure's outer locals in memory), so
    the program counter, input position and stack top stay in registers; a failed attempt moves to the next
    start position inside the loop;
  - character classes test Latin-1 code points with a bitmap.

  The subject pointer is only used while Exec runs, which allocates nothing on the engine's heap, so a moving
  collection cannot invalidate it. For the same reason a match never collects: when its storage cannot grow without a
  collection, Exec stops with GrowthRefused, and the caller collects for GrowthWanted bytes and matches again. }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$MINFPCONSTPREC 64}
{$POINTERMATH ON}
{$Q-}{$R-}
{$goto on}

interface

uses
  Math, SysUtils, Goccia.RegExp.&Program, Goccia.RegExp.Compiler, Goccia.Core;

procedure CheckRegExpWorkspace(const Bytes: Int64);

type
  ERegexRuntime = class(Exception);

  PDepthCtx = ^TDepthCtx;
  TMemoCell = record
    Gen: UInt32;
    PC, Pos: Integer;
  end;
  TDepthCtx = record
    Charge: PHeapExternalCharge;
    Stack: array of Integer;     { frames: slots, repeat stack, then RepeatDepth, RunStart, Pos, PC }
    Memo: array of TMemoCell;
    MemoCount: Integer;
    MemoGen: UInt32;
    { the bit-set memo, used when program length x (subject length + 1) is small: bit PC * Stride + Pos;
      Dirty lists the words set since the last reset, which clears only those }
    Bits: array of UInt64;
    Dirty: array of Integer;
    DirtyCount: Integer;
    Slots: array of Integer;     { a lookaround's copy of the capture slots }
    Rep: array of Integer;       { the repeat stack }
  end;

  TClassBits = record
    Bits: array[0..7] of UInt32;   { Latin-1 members }
    HasHigh: Boolean;              { members above U+00FF: test the ranges }
  end;

  { which code units above U+00FF a scan stops at }
  TScanHigh = (shNone, shLineSeparators, shAll);
  { the code units a scan stops at. Up to three of them are compared four units at a time }
  TScanSet = record
    Has: array[0..$FF] of Boolean;
    High: TScanHigh;
    ValueCount: Integer;           { 1 to 3: Values holds every unit of the set, each repeated in four lanes; else 0 }
    Values: array[0..2] of UInt64;
  end;
  { a loop over one character instruction, such as [^;]*? or .*, whose exit has to consume a character first }
  TLoopExit = record
    Stop: TScanSet;                { where a scan over the loop's characters has to look closer: in a lazy loop also
                                     where the loop ends }
    Exits: TClassBits;             { the code units the exit can start with }
    ExitText: UnicodeString;       { what every way through the exit starts with, '' when that is not known }
  end;

  TRegexMatcher = class
  private
    FCharge: THeapExternalCharge;
    FProg: TRegExpProgram;
    FCodeArr: array of UInt32;       { the program after the peephole passes }
    FCode: PUInt32;
    FCodeLen: Integer;
    FUnicode: Boolean;
    FSlotCount: Integer;
    FSlots: array of Integer;
    FCtx: array of PDepthCtx;
    FAnchor: Integer;                { 0: none; 1: every path starts with ^; 2: with ^ under the m flag }
    FClassBits: array of TClassBits; { per character class }
    FSimpleLoop: array of Boolean;   { per PC: a RX_SPLIT whose body is one character instruction and a jump back }
    FSimpleTail: array of Boolean;   { per PC: what follows can only accept }
    FSimpleLook: array of Boolean;   { per PC: a lookaround whose body is one character instruction, then MATCH }
    FPossBody: array of Integer;     { per loop split: its body's one character instruction when the loop never
                                       needs to give a character back (auto-possessive), else -1, or
                                       GIVES_BACK - its entry in FLoopExits when FSimpleLoop;
                                       per lazy split: its entry in FLoopExits, else -1 }
    FLoopExits: array of TLoopExit;
    FFirstOn, FFirstHigh: Boolean;   { a match must start with a code unit from FFirst (or above U+00FF if FFirstHigh) }
    FFirst: array[0..7] of UInt32;
    FFirstScan: TScanSet;            { FFirst, as a scan reads it }
    FPrefix: UnicodeString;          { what every match starts with, '' when that is not known }
    { the first four code units of FPrefix as they stand in the subject, or the two or three it has, and the bits that
      hold them; the mask is 0 when it has fewer than two }
    FPrefixHead, FPrefixMask: UInt64;
    FUseBits: Boolean;               { the current subject uses the bit-set memo }
    FStride: Integer;
    FEmpty: Boolean;
    FIn: PWideChar;
    FLen: Integer;
    FLastStart: Integer;             { a search tries no start after this: FLen, or FLen - 1 (BeforeEnd) }
    FStepLimit: Int64;
    FMatchIndex, FMatchEnd: Integer;
    { the steps left before the next look at the thread's Interrupt when a run of the matcher ended: the next run goes
      on from it, so the lookarounds of a search, and the matches of a loop such as split's, share one countdown
      however short each is }
    FPollLeft: Int64;
    FBackSteps: Int64;               { the steps that the last LastExit counts }
    FErr: Integer;                   { 0, or why the last Exec stopped (step limit, backtrack cap, stack, bytecode) }
    FGrowthWanted: Int64;            { the bytes a growth the last Exec was refused asked for (FErr 6) }
    { ^(?:lit|lit|...)$ (no capture, no m flag, literal code units only): a match is the whole subject equal to
      one of FLits, which are sorted by length (FLitFrom[L] .. FLitFrom[L + 1] - 1 those of length L) }
    FLitOn: Boolean;
    FLits: array of UnicodeString;
    FLitFrom: array of Integer;
    procedure AnalyzeLiterals;
    function Ctx(Depth: Integer): PDepthCtx;
    function Run(Depth: Integer; Slots: PInteger; StartPos, StartPC: Integer; EndPos: PInteger;
      Backward, Scan: Boolean): Boolean;
    function TextFrom(PC: Integer): UnicodeString;
    function StartsWith(const Text: UnicodeString; P: Integer): Boolean;
    function Candidate(P: Integer): Integer;
    function ScanToCandidate(P: Integer): Integer;
    function LastExit(const ALoop: TLoopExit; P, Low: Integer): Integer;
    function AnalyzeAnchor: Integer;
    procedure AnalyzeFirst(TableBytes: Int64);
    procedure AnalyzeLoops(var TableBytes: Int64);
    procedure Peephole(WorkspaceBytes: Int64; var SynthesizedRangeBytes: Int64);
    function Execute(Chars: PWideChar; Len, Start: Integer; RequireStart, BeforeEnd: Boolean): Boolean;
  public
    constructor Create(const AProg: TRegExpProgram; const APattern: UnicodeString);
    destructor Destroy; override;
    { the first match at Start or later (only at Start when RequireStart); Chars/Len: the subject. With BeforeEnd the
      search makes no attempt at Len, where a pattern such as $ can start }
    function Exec(Chars: PWideChar; Len, Start: Integer; RequireStart: Boolean; BeforeEnd: Boolean = False): Boolean;
    function TryGetGroup(G: Integer; out St, En: Integer): Boolean;
    function CaptureCount: Integer; inline;
    function HasNamedGroups: Boolean; inline;
    function NamedGroups: TGocciaRegExpNamedGroups; inline;
    property MatchIndex: Integer read FMatchIndex;
    property MatchEnd: Integer read FMatchEnd;
    property Anchor: Integer read FAnchor;
    { the last Exec ran into a limit instead of finishing: it returned False and ErrorMessage says why }
    function Failed: Boolean; inline;
    { the match stopped because the thread's engine was interrupted (Goccia.Core Interrupt: a spent deadline) }
    function Interrupted: Boolean;
    { the match ran out of native stack (nested groups or lookarounds on a nearly exhausted stack) }
    function StackExhausted: Boolean;
    function MemoryExhausted: Boolean;
    { the last Exec stopped because its storage could not grow without a collection, which a match cannot run: a
      collection that leaves GrowthWanted bytes free lets the same match go further }
    function GrowthRefused: Boolean; inline;
    property GrowthWanted: Int64 read FGrowthWanted;
    function ErrorMessage: UnicodeString;
  end;

implementation

uses
  Goccia.NestingLimit, Goccia.RegExp.UnicodeData, Goccia.Error.Messages,
  Goccia.ThreadState;

const
  { the steps a match takes between polls of the thread's Interrupt }
  REGEX_POLL_STEPS = 65536;
  { the code units a skip to the next start position reads between two polls, and how many of them bring the next
    poll of the matching loop a step closer, as a power of two }
  SCAN_POLL_UNITS = 1 shl 20;
  SCAN_STEP_SHIFT = 4;
  { the code units looked at one by one before a skip to the next start position scans }
  NEAR_UNITS = 8;
  { the longest text every match has to start with that is compared before an attempt }
  MAX_PREFIX = 32;
  { the code units of it that one comparison reads }
  HEAD_UNITS = 4;

const
  MIN_STEP_LIMIT = 10000000;
  STEPS_PER_INPUT_UNIT = 100;
  BACKTRACK_CAP = 10000000;
  MEMO_INITIAL_CAPACITY = 64;
  MEMO_MAX_CAPACITY = 65536;
  MEMO_MAX_PROBES = 16;
  GIVES_BACK = -2;   { FPossBody: GIVES_BACK - K }
  SIMPLE_GREEDY_LOOP_MIN_REMAINING = 2;   { Goccia: 32; the run path gives the same result at any length }
  SStepLimitExceeded = 'Maximum regular expression step count exceeded';
  SBacktrackExceeded = 'Maximum regular expression backtrack stack size exceeded';
  EMPTY_REGEX = '(?:)';

procedure RaiseRegExpMemoryLimit;
begin
  raise EHeapExternalMemoryLimit.Create(SErrorMemoryLimitExceeded);
end;

threadvar
  { what the last growth refused without a collection asked for (ChargeMatchGrowth): Exec hands it to its caller }
  GrowthRefusedBytes: Int64;

procedure RefuseMatchGrowth(const Bytes: Int64);
begin
  GrowthRefusedBytes := Bytes;
  RaiseRegExpMemoryLimit;
end;

procedure CheckRegExpWorkspace(const Bytes: Int64);
begin
  if not HeapReserve(Bytes) then RaiseRegExpMemoryLimit;
end;

{ The old block may remain live while the RTL copies it. Matching reads the subject directly, so no GC can run here:
  a refusal stops the match (GrowthRefused), and its caller collects and matches again. }
procedure ChargeMatchGrowth(var Charge: THeapExternalCharge; OldCount, NewCount, ItemSize: SizeInt);
begin
  if not Charge.TryGrow(Int64(NewCount) * ItemSize, False) then RefuseMatchGrowth(Int64(NewCount) * ItemSize);
  Charge.Release(Int64(OldCount) * ItemSize);
end;

{ ---------------- characters ---------------- }

function IsHigh(U: Cardinal): Boolean; inline; begin Result := (U >= $D800) and (U <= $DBFF); end;
function IsLow(U: Cardinal): Boolean; inline; begin Result := (U >= $DC00) and (U <= $DFFF); end;
function PairCP(H, L: Cardinal): Cardinal; inline; begin Result := $10000 + ((H - $D800) shl 10) + (L - $DC00); end;

function IsLineTerminator(C: Cardinal): Boolean; inline;
begin
  Result := (C = $0A) or (C = $0D) or (C = $2028) or (C = $2029);
end;

function IsBasicWordChar(C: Cardinal): Boolean; inline;
begin
  Result := ((C >= Ord('a')) and (C <= Ord('z'))) or ((C >= Ord('A')) and (C <= Ord('Z'))) or
    ((C >= Ord('0')) and (C <= Ord('9'))) or (C = Ord('_'));
end;

function IsWordChar(C: Cardinal; UnicodeAware, IgnoreCase: Boolean): Boolean; inline;
begin
  if IsBasicWordChar(C) then Exit(True);
  if not UnicodeAware or not IgnoreCase then Exit(False);
  Result := IsBasicWordChar(RegExpCanonicalizeCodePoint(C, UnicodeAware, IgnoreCase));
end;

{ the code point at Pos and its width in code units (a surrogate pair is one code point in Unicode mode) }
function ReadCP(P: PWideChar; Len, Pos: Integer; Uni: Boolean; out CP: Cardinal; out W: Integer): Boolean; inline;
var U: Cardinal;
begin
  if (Pos < 0) or (Pos >= Len) then begin CP := 0; W := 0; Exit(False); end;
  U := Ord(P[Pos]);
  if Uni and IsHigh(U) and (Pos + 1 < Len) and IsLow(Ord(P[Pos + 1])) then
  begin
    CP := PairCP(U, Ord(P[Pos + 1]));
    W := 2;
  end
  else
  begin
    CP := U;
    W := 1;
  end;
  Result := True;
end;

{ the code point that ends at Pos }
function ReadCPBefore(P: PWideChar; Pos: Integer; Uni: Boolean; out CP: Cardinal; out W: Integer): Boolean; inline;
var U: Cardinal;
begin
  if Pos <= 0 then begin CP := 0; W := 0; Exit(False); end;
  U := Ord(P[Pos - 1]);
  if Uni and IsLow(U) and (Pos >= 2) and IsHigh(Ord(P[Pos - 2])) then
  begin
    CP := PairCP(Ord(P[Pos - 2]), U);
    W := 2;
  end
  else
  begin
    CP := U;
    W := 1;
  end;
  Result := True;
end;

function ClassContains(const C: TRegExpCharClass; CP: Cardinal): Boolean; inline;
var Hi, I, N, Lo, Mid: Integer;
begin
  N := Length(C.Ranges);
  if N <= 8 then
  begin
    for I := 0 to N - 1 do
      if (CP >= C.Ranges[I].Lo) and (CP <= C.Ranges[I].Hi) then Exit(True);
    Exit(False);
  end;
  if Length(C.PageFirstRange) = REGEXP_CHAR_CLASS_PAGE_COUNT then
  begin
    I := C.PageFirstRange[CP shr REGEXP_CHAR_CLASS_PAGE_BITS];
    while (I <= High(C.Ranges)) and (C.Ranges[I].Lo <= CP) do
    begin
      if CP <= C.Ranges[I].Hi then Exit(True);
      Inc(I);
    end;
    Exit(False);
  end;
  Lo := 0;
  Hi := High(C.Ranges);
  while Lo <= Hi do
  begin
    Mid := Lo + (Hi - Lo) div 2;
    if CP < C.Ranges[Mid].Lo then Hi := Mid - 1
    else if CP > C.Ranges[Mid].Hi then Lo := Mid + 1
    else Exit(True);
  end;
  Result := False;
end;


{ ---------------- scans: four UTF-16 code units at a time ---------------- }

const
  LANE_ONE = UInt64($0001000100010001);
  LANE_LOW = UInt64($7FFF7FFF7FFF7FFF);
  LANE_TOP = UInt64($8000800080008000);
  LANE_NOT_ASCII = UInt64($FF80FF80FF80FF80);

{ In X - LANE_ONE and not X and LANE_TOP, the lowest bit set is the top bit of the first lane of X that is zero: the
  subtraction borrows from a lane only above a zero one, so a lane that is not zero can only be marked after it. }

{ which of the four units the lowest bit of Lanes belongs to }
function FirstLane(Lanes: UInt64): Integer; inline;
begin
  Result := Integer(BsfQWord(Lanes)) shr 4;
end;

function UnitsAt(C: PWideChar): UInt64; inline;
begin
  Result := Unaligned(PUInt64(C)^);
end;

{ ASet.Values from ASet.Has, when the set has at most three code units }
procedure ListScanValues(var ASet: TScanSet);
var U, N: Integer;
begin
  ASet.ValueCount := 0;
  if ASet.High <> shNone then Exit;
  N := 0;
  for U := 0 to $FF do
    if ASet.Has[U] then
    begin
      if N > High(ASet.Values) then Exit;
      ASet.Values[N] := UInt64(U) * LANE_ONE;
      Inc(N);
    end;
  ASet.ValueCount := N;
end;

{ the first position from P below Limit whose code unit is in ASet, else Limit }
function ScanFor(Chars: PWideChar; P, Limit: Integer; const ASet: TScanSet): Integer;
var At, Last: PWideChar; U: Cardinal; X, Y, Z, A, B, C, One, Top: UInt64;
begin
  if P >= Limit then Exit(Limit);
  At := Chars + P;
  One := LANE_ONE;
  Top := LANE_TOP;
  A := ASet.Values[0];
  if ASet.ValueCount = 1 then
  begin
    Last := Chars + Limit - 8;
    while At <= Last do
    begin
      X := UnitsAt(At) xor A;
      Y := UnitsAt(At + 4) xor A;
      X := (X - One) and not X;
      Y := (Y - One) and not Y;
      if (X or Y) and Top <> 0 then
      begin
        if X and Top <> 0 then Exit(At - Chars + FirstLane(X and Top));
        Exit(At - Chars + 4 + FirstLane(Y and Top));
      end;
      Inc(At, 8);
    end;
    Last := Chars + Limit;
    while (At < Last) and (Ord(At^) <> Word(A)) do Inc(At);
    Exit(At - Chars);
  end;
  if ASet.ValueCount > 1 then
  begin
    B := ASet.Values[1];
    C := ASet.Values[ASet.ValueCount - 1];
    Last := Chars + Limit - 4;
    while At <= Last do
    begin
      X := UnitsAt(At);
      Y := X xor B;
      Z := X xor C;
      X := X xor A;
      X := ((X - One) and not X or (Y - One) and not Y or (Z - One) and not Z) and Top;
      if X <> 0 then Exit(At - Chars + FirstLane(X));
      Inc(At, 4);
    end;
  end;
  Last := Chars + Limit;
  while At < Last do
  begin
    U := Ord(At^);
    if U <= $FF then
    begin
      if ASet.Has[U] then Exit(At - Chars);
    end
    else if ASet.High <> shNone then
      if (ASet.High = shAll) or ((U and $FFFE) = $2028) then Exit(At - Chars);
    Inc(At);
  end;
  Result := Limit;
end;

{ the last position from P down to Low whose code unit is in ASet, else Low - 1 }
function ScanBackFor(Chars: PWideChar; P, Low: Integer; const ASet: TScanSet): Integer;
var At, First: PWideChar; U: Cardinal; X, Y, Z: UInt64;
begin
  At := Chars + P;
  First := Chars + Low;
  if ASet.ValueCount > 0 then
    while At - 3 >= First do
    begin
      { which lane it is does not matter here: the units are read one by one below }
      X := UnitsAt(At - 3);
      Y := X xor ASet.Values[ASet.ValueCount shr 1];
      Z := X xor ASet.Values[ASet.ValueCount - 1];
      X := X xor ASet.Values[0];
      if ((X - LANE_ONE) and not X or (Y - LANE_ONE) and not Y or (Z - LANE_ONE) and not Z) and LANE_TOP <> 0 then Break;
      Dec(At, 4);
    end;
  while At >= First do
  begin
    U := Ord(At^);
    if U <= $FF then
    begin
      if ASet.Has[U] then Break;
    end
    else if ASet.High = shAll then Break;
    Dec(At);
  end;
  Result := At - Chars;
end;

{ the first position from P below Limit, and with both units below Len, where Text's first two units stand, else Limit }
function ScanForPair(Chars: PWideChar; P, Limit, Len: Integer; const Text: UnicodeString): Integer;
var At, Last: PWideChar; X, Y, A, B, One, Top: UInt64;
begin
  At := Chars + P;
  Last := Chars + Min(Limit, Len - 1) - 8;
  A := UInt64(Ord(Text[1])) * LANE_ONE;
  B := UInt64(Ord(Text[2])) * LANE_ONE;
  One := LANE_ONE;
  Top := LANE_TOP;
  while At <= Last do
  begin
    X := (UnitsAt(At) xor A) or (UnitsAt(At + 1) xor B);
    Y := (UnitsAt(At + 4) xor A) or (UnitsAt(At + 5) xor B);
    X := (X - One) and not X;
    Y := (Y - One) and not Y;
    if (X or Y) and Top <> 0 then
    begin
      if X and Top <> 0 then Exit(At - Chars + FirstLane(X and Top));
      Exit(At - Chars + 4 + FirstLane(Y and Top));
    end;
    Inc(At, 8);
  end;
  Last := Chars + Min(Limit, Len - 1);
  while At < Last do
  begin
    if (At^ = Text[1]) and (At[1] = Text[2]) then Exit(At - Chars);
    Inc(At);
  end;
  Result := Limit;
end;

{ the first line terminator from P below Limit, else Limit }
function ScanForLineEnd(Chars: PWideChar; P, Limit: Integer): Integer;
var At, Last: PWideChar; X, Y, Z, FromLineFeed, AfterReturn, One, Top, NotAscii: UInt64;
begin
  if P >= Limit then Exit(Limit);
  At := Chars + P;
  Last := Chars + Limit - 4;
  One := LANE_ONE;
  Top := LANE_TOP;
  NotAscii := LANE_NOT_ASCII;
  FromLineFeed := ($8000 - $0A) * LANE_ONE;
  AfterReturn := ($8000 - $0E) * LANE_ONE;
  while At <= Last do
  begin
    X := UnitsAt(At);
    { U+000A to U+000D: their sum with FromLineFeed has the top bit set, and that with AfterReturn does not }
    if X and NotAscii = 0 then X := (X + FromLineFeed) and not (X + AfterReturn) and Top
    else
    begin
      Y := (X and not One) xor ($2028 * LANE_ONE);
      Z := X and LANE_LOW;
      X := ((Z + FromLineFeed) and not (Z + AfterReturn) and not X or (Y - One) and not Y) and Top;
    end;
    if X = 0 then
    begin
      Inc(At, 4);
      Continue;
    end;
    Inc(At, FirstLane(X));
    if IsLineTerminator(Ord(At^)) then Exit(At - Chars);
    Inc(At);   { U+000B or U+000C }
  end;
  Last := Chars + Limit;
  while (At < Last) and not IsLineTerminator(Ord(At^)) do Inc(At);
  Result := At - Chars;
end;

{ ---------------- memo: (PC, position) pairs where a path has failed ---------------- }

function MemoHash(PC, Pos, Cap: Integer): Integer; inline;
var H: Cardinal;
begin
  H := Cardinal(PC);
  H := (H shl 5) xor (H shr 3) xor Cardinal(Pos);
  H := H xor (H shr 7) xor (H shr 15);
  Result := Integer(H and Cardinal(Cap - 1));
end;

function MemoContains(C: PDepthCtx; PC, Pos: Integer): Boolean; inline;
var Cap, Idx, I: Integer;
begin
  Cap := Length(C^.Memo);
  if (Cap = 0) or (C^.MemoCount = 0) then Exit(False);
  Idx := MemoHash(PC, Pos, Cap);
  for I := 0 to MEMO_MAX_PROBES - 1 do
  begin
    if C^.Memo[Idx].Gen <> C^.MemoGen then Exit(False);
    if (C^.Memo[Idx].PC = PC) and (C^.Memo[Idx].Pos = Pos) then Exit(True);
    Idx := (Idx + 1) and (Cap - 1);
  end;
  Result := False;
end;

function MemoTryAdd(C: PDepthCtx; PC, Pos: Integer): Boolean;
var Cap, Idx, I: Integer;
begin
  Cap := Length(C^.Memo);
  Idx := MemoHash(PC, Pos, Cap);
  for I := 0 to MEMO_MAX_PROBES - 1 do
  begin
    if C^.Memo[Idx].Gen <> C^.MemoGen then
    begin
      C^.Memo[Idx].Gen := C^.MemoGen;
      C^.Memo[Idx].PC := PC;
      C^.Memo[Idx].Pos := Pos;
      Inc(C^.MemoCount);
      Exit(True);
    end;
    if (C^.Memo[Idx].PC = PC) and (C^.Memo[Idx].Pos = Pos) then Exit(True);
    Idx := (Idx + 1) and (Cap - 1);
  end;
  Result := False;
end;

procedure MemoGrow(C: PDepthCtx);
var Old: array of TMemoCell; I, Cap, NewCap: Integer; Gen: UInt32;
begin
  Cap := Length(C^.Memo);
  if Cap >= MEMO_MAX_CAPACITY then Exit;
  NewCap := Cap * 2;
  if NewCap > MEMO_MAX_CAPACITY then NewCap := MEMO_MAX_CAPACITY;
  ChargeMatchGrowth(C^.Charge^, Cap, NewCap, SizeOf(TMemoCell));
  Old := C^.Memo;
  Gen := C^.MemoGen;
  C^.Memo := nil;
  SetLength(C^.Memo, NewCap);
  FillChar(C^.Memo[0], NewCap * SizeOf(TMemoCell), 0);
  C^.MemoCount := 0;
  for I := 0 to High(Old) do
    if Old[I].Gen = Gen then MemoTryAdd(C, Old[I].PC, Old[I].Pos);
end;

procedure MemoAdd(C: PDepthCtx; PC, Pos: Integer);
var Cap: Integer;
begin
  if Length(C^.Memo) = 0 then
  begin
    ChargeMatchGrowth(C^.Charge^, 0, MEMO_INITIAL_CAPACITY, SizeOf(TMemoCell));
    SetLength(C^.Memo, MEMO_INITIAL_CAPACITY);
    FillChar(C^.Memo[0], MEMO_INITIAL_CAPACITY * SizeOf(TMemoCell), 0);
  end;
  while True do
  begin
    Cap := Length(C^.Memo);
    if (Cap = MEMO_MAX_CAPACITY) and (C^.MemoCount * 4 >= Cap * 3) then Exit;
    if (C^.MemoCount * 4 >= Cap * 3) and (Cap < MEMO_MAX_CAPACITY) then MemoGrow(C);
    if MemoTryAdd(C, PC, Pos) then Exit;
    if Cap >= MEMO_MAX_CAPACITY then Exit;
    MemoGrow(C);
  end;
end;

{ the bit-set memo }
function BitsContains(C: PDepthCtx; Bit: Integer): Boolean; inline;
begin
  Result := (C^.DirtyCount > 0) and (((C^.Bits[Bit shr 6] shr (Bit and 63)) and 1) <> 0);
end;

procedure BitsAdd(C: PDepthCtx; Bit: Integer); inline;
var W: Integer;
begin
  W := Bit shr 6;
  if C^.Bits[W] = 0 then
  begin
    if C^.DirtyCount >= Length(C^.Dirty) then
    begin
      ChargeMatchGrowth(C^.Charge^, Length(C^.Dirty), C^.DirtyCount * 2 + 64, SizeOf(Integer));
      SetLength(C^.Dirty, C^.DirtyCount * 2 + 64);
    end;
    C^.Dirty[C^.DirtyCount] := W;
    Inc(C^.DirtyCount);
  end;
  C^.Bits[W] := C^.Bits[W] or (UInt64(1) shl (Bit and 63));
end;

procedure BitsReset(C: PDepthCtx); inline;
var I: Integer;
begin
  for I := 0 to C^.DirtyCount - 1 do C^.Bits[C^.Dirty[I]] := 0;
  C^.DirtyCount := 0;
end;

{ a new attempt: all earlier entries become stale at once }
procedure MemoReset(C: PDepthCtx); inline;
begin
  Inc(C^.MemoGen);
  if C^.MemoGen = 0 then
  begin
    if Length(C^.Memo) > 0 then FillChar(C^.Memo[0], Length(C^.Memo) * SizeOf(TMemoCell), 0);
    C^.MemoGen := 1;
  end;
  C^.MemoCount := 0;
end;

{ ---------------- matcher ---------------- }

function InClass(const CB: TClassBits; const C: TRegExpCharClass; CP: Cardinal): Boolean; inline;
begin
  if CP <= $FF then Result := (CB.Bits[CP shr 5] and (UInt32(1) shl (CP and 31))) <> 0
  else if not CB.HasHigh then Result := False
  else Result := ClassContains(C, CP);
end;

{ ICase: the sequence is stored simple-case-folded (a v-flag class under i), so each input code point is folded
  before the comparison, as 22.2.2.7.3 Canonicalize does. }
function MatchSeq(P: PWideChar; Len, Pos: Integer; Uni, ICase: Boolean; const ASeq: TRegExpStringSequence;
  out AEnd: Integer): Boolean;
var I, W: Integer; CP: Cardinal;
begin
  for I := 0 to High(ASeq.CodePoints) do
  begin
    if not ReadCP(P, Len, Pos, Uni, CP, W) then Exit(False);
    if ICase then CP := RegExpCanonicalizeCodePoint(CP, True, True);
    if CP <> ASeq.CodePoints[I] then Exit(False);
    Inc(Pos, W);
  end;
  AEnd := Pos;
  Result := True;
end;

function WidthBefore(P: PWideChar; APos, ALow: Integer; Uni: Boolean): Integer; inline;
begin
  if Uni and (APos - 2 >= ALow) and IsLow(Ord(P[APos - 1])) and IsHigh(Ord(P[APos - 2])) then Result := 2
  else Result := 1;
end;

function SeenAt(C: PDepthCtx; UseBits: Boolean; Stride, PC, Pos: Integer): Boolean; inline;
begin
  if UseBits then Result := BitsContains(C, PC * Stride + Pos)
  else Result := MemoContains(C, PC, Pos);
end;

procedure GrowStack(C: PDepthCtx; Need: Integer);
begin
  ChargeMatchGrowth(C^.Charge^, Length(C^.Stack), Need * 2 + 256, SizeOf(Integer));
  SetLength(C^.Stack, Need * 2 + 256);
end;

procedure GrowRep(C: PDepthCtx; Need: Integer);
begin
  ChargeMatchGrowth(C^.Charge^, Length(C^.Rep), Need * 2 + 8, SizeOf(Integer));
  SetLength(C^.Rep, Need * 2 + 8);
end;

constructor TRegexMatcher.Create(const AProg: TRegExpProgram; const APattern: UnicodeString);
var I, J: Integer; Lo, Hi: Cardinal; Op: TRegExpOpCode; Bytes, WorkspaceBytes, SynthesizedRangeBytes: Int64;
  SavesThenMatch: Boolean;
begin
  inherited Create;
  { Peephole's code copy, replacement code, dead bitmap, targets, distances and PC map can coexist. }
  FSlotCount := (AProg.CaptureCount + 1) * 2;
  WorkspaceBytes := InstanceSize + Int64(FSlotCount) * SizeOf(Integer) +
    Int64(Length(AProg.Code) + 1) * (2 * SizeOf(UInt32) + SizeOf(Boolean) + 3 * SizeOf(Integer));
  CheckRegExpWorkspace(WorkspaceBytes + Int64(Length(AProg.CharClasses)) * SizeOf(TRegExpCharClass));
  FProg := AProg;
  FCodeArr := Copy(AProg.Code);   { a copy: the peephole passes rewrite it }
  FProg.Code := nil;
  FProg.CharClasses := Copy(AProg.CharClasses);
  FUnicode := FProg.FullUnicode;
  SetLength(FSlots, FSlotCount);
  FEmpty := APattern = EMPTY_REGEX;
  SynthesizedRangeBytes := 0;
  Peephole(WorkspaceBytes, SynthesizedRangeBytes);
  CheckRegExpWorkspace(WorkspaceBytes + SynthesizedRangeBytes +
    Int64(Length(FProg.CharClasses)) * (SizeOf(TRegExpCharClass) + SizeOf(TClassBits)));
  FCodeLen := Length(FCodeArr);
  if FCodeLen > 0 then FCode := @FCodeArr[0] else FCode := nil;
  SetLength(FClassBits, Length(FProg.CharClasses));
  for I := 0 to High(FProg.CharClasses) do
  begin
    FillChar(FClassBits[I], SizeOf(TClassBits), 0);
    for J := 0 to High(FProg.CharClasses[I].Ranges) do
    begin
      Lo := FProg.CharClasses[I].Ranges[J].Lo;
      Hi := FProg.CharClasses[I].Ranges[J].Hi;
      if Hi > $FF then FClassBits[I].HasHigh := True;
      while (Lo <= Hi) and (Lo <= $FF) do
      begin
        FClassBits[I].Bits[Lo shr 5] := FClassBits[I].Bits[Lo shr 5] or (UInt32(1) shl (Lo and 31));
        Inc(Lo);
      end;
    end;
  end;
  FAnchor := AnalyzeAnchor;
  AnalyzeLiterals;
  SetLength(FSimpleLoop, FCodeLen + 1);
  SetLength(FSimpleTail, FCodeLen + 1);
  for I := 0 to FCodeLen - 3 do
    FSimpleLoop[I] := (TRegExpOpCode(FCode[I] and $FF) = RX_SPLIT) and
      (TRegExpOpCode(FCode[I + 1] and $FF) in [RX_CHAR, RX_CHAR_CLASS, RX_CHAR_CLASS_NEG, RX_ANY]) and
      (TRegExpOpCode(FCode[I + 2] and $FF) = RX_JUMP) and (Integer(FCode[I + 2] shr 8) = I);
  { per PC: does the rest of the program only save and accept (optionally after an unconditional $); from the
    end, SavesThenMatch says whether the SAVEs from I + 1 on run into a MATCH }
  SavesThenMatch := False;
  for I := FCodeLen - 1 downto 0 do
  begin
    Op := TRegExpOpCode(FCode[I] and $FF);
    if Op = RX_ASSERT_END then
      FSimpleTail[I] := (Integer(FCode[I] shr 8) = 0) and SavesThenMatch
    else
      FSimpleTail[I] := (Op = RX_MATCH) or ((Op = RX_SAVE) and SavesThenMatch);
    SavesThenMatch := (Op = RX_MATCH) or ((Op = RX_SAVE) and SavesThenMatch);
  end;
  SetLength(FSimpleLook, FCodeLen + 1);
  for I := 0 to FCodeLen - 3 do
    FSimpleLook[I] := (TRegExpOpCode(FCode[I] and $FF) in [RX_LOOKAHEAD, RX_LOOKBEHIND]) and
      (TRegExpOpCode(FCode[I + 1] and $FF) in [RX_CHAR, RX_CHAR_CLASS, RX_CHAR_CLASS_NEG, RX_ANY]) and
      (TRegExpOpCode(FCode[I + 2] and $FF) = RX_MATCH) and
      ((Integer(FCode[I] shr 8) and LOOK_TARGET_MASK) = I + 3);
  { Program tables share storage with AProg, except for the outer class table and classes made by Peephole. }
  Bytes := InstanceSize + Int64(FCodeLen) * SizeOf(UInt32) + Int64(FSlotCount) * SizeOf(Integer) +
    Int64(Length(FProg.CharClasses)) * SizeOf(TRegExpCharClass) + Int64(Length(FClassBits)) * SizeOf(TClassBits) +
    Int64(FCodeLen + 1) * (3 * SizeOf(Boolean) + SizeOf(Integer)) +
    Int64(Length(FLits)) * SizeOf(UnicodeString) + Int64(Length(FLitFrom)) * SizeOf(Integer);
  Inc(Bytes, SynthesizedRangeBytes + MAX_PREFIX * SizeOf(WideChar));
  for I := 0 to High(FLits) do Inc(Bytes, Int64(Length(FLits[I])) * SizeOf(WideChar));
  AnalyzeFirst(Bytes);
  AnalyzeLoops(Bytes);   { its search's tables beside the matcher's, and what it keeps added to them }
  if not FCharge.TryGrow(Bytes) then RaiseRegExpMemoryLimit;
  if GetEnvironmentVariable('GOCCIA_REDBG') <> '' then
  begin
    { the program after the peephole passes, and what the analyses found }
    J := 0;
    for I := 0 to FCodeLen - 1 do if FPossBody[I] >= 0 then Inc(J);
    Write(ErrOutput, 'regex /', UTF8Encode(APattern), '/ code ', Length(AProg.Code), '->', FCodeLen, ' anchor ', FAnchor,
      ' first ', FFirstOn, ' poss ', J, ' slots ', FSlotCount, ':');
    for I := 0 to FCodeLen - 1 do Write(ErrOutput, ' ', Ord(TRegExpOpCode(FCode[I] and $FF)), '/', Integer(FCode[I] shr 8));
    WriteLn(ErrOutput);
  end;
  FMatchIndex := -1;
  FMatchEnd := -1;
end;

destructor TRegexMatcher.Destroy;
var I: Integer;
begin
  for I := 0 to High(FCtx) do
    if FCtx[I] <> nil then Dispose(FCtx[I]);
  FCharge.Clear;
  inherited;
end;

function TRegexMatcher.Ctx(Depth: Integer): PDepthCtx;
var I, Old: Integer;
begin
  if Depth >= Length(FCtx) then
  begin
    Old := Length(FCtx);
    ChargeMatchGrowth(FCharge, Old, Depth + 4, SizeOf(PDepthCtx));
    SetLength(FCtx, Depth + 4);
    for I := Old to High(FCtx) do FCtx[I] := nil;
  end;
  Result := FCtx[Depth];
  if Result = nil then
  begin
    if not FCharge.TryGrow(SizeOf(TDepthCtx) + (256 + 8) * SizeOf(Integer), False) then
      RefuseMatchGrowth(SizeOf(TDepthCtx) + (256 + 8) * SizeOf(Integer));
    New(Result);
    FCtx[Depth] := Result;
    Result^.Charge := @FCharge;
    Result^.MemoCount := 0;
    Result^.MemoGen := 1;
    Result^.DirtyCount := 0;
    SetLength(Result^.Stack, 256);
    SetLength(Result^.Rep, 8);
  end;
end;

{ The peephole passes over the compiled program. They keep its results and change how many steps they take:
  R1 folds an alternation of single-character instructions ((a|b), (?:x|[0-9]|y)) into one class: one
     instruction and no backtrack frame instead of a split per alternative. Two alternatives that both match
     a character continue from the same state, so trying the second after the first cannot change a result.
  R2 removes a loop's empty-iteration guard (REPEAT_ENTER ... REPEAT_CHECK) when every path through the body
     consumes a character, so the check can never fail.
  R3 removes the per-iteration reset of a quantified group's capture, (x)* -> CLEAR g; SAVE 2g; ...; SAVE 2g+1,
     when the program never reads a capture while matching (no backreference, no capture guard): the start is
     set by the next instruction and every way out of the body that does not fail passes the end's SAVE, so
     at MATCH the slots are the same.
  R2 and R3 each decide all their candidates in one pass over the program as the pass found it. Taken one at a
  time in program order, as before, each decision would read the instructions of its own body and the program's
  jumps; what an earlier decision removes is zero-width, has no jump operand and lies outside every later
  candidate's body (an outer loop is decided before the loops inside it), so the one pass decides the same. A
  small program takes its candidates one at a time (SCAN_WORK).
  Then the dead instructions are removed and every target is renumbered; a jump to the next live
  instruction goes too, unless it lands on a split (the VM's empty-loop exit looks at jumps to splits). }
procedure TRegexMatcher.Peephole(WorkspaceBytes: Int64; var SynthesizedRangeBytes: Int64);
const
  { R2 and R3 take their candidates one at a time, each with a pass over the program, while that is at most this
    many instructions in all: below it the passes' tables cost more than they save }
  SCAN_WORK = 4096;
var
  N, P, X, E, I, K, Head, Tail, S, DestPos, Merged, NewLen, T, Changes, Count, Sp, MaxGroup, MaxDepth, Cost: Integer;
  TotalRanges, Remaining: Int64;
  Dead: array of Boolean;
  Targets: array of Integer;
  Map: array of Integer;
  Dist: array of Integer;
  NewCode: array of UInt32;
  { per target: the least and the greatest live instruction that continues at it (MaxInt and -1 when none);
    they take the room the workspace keeps for Map and NewCode, which the compaction allocates after them }
  SrcLo, SrcHi: array of Integer;
  { R2 and R3: the candidates, the open bodies of the pass's stack, and per group its last two end SAVEs }
  CandAt, CandEnd, CandGroup, CandCost: array of Integer;
  SumAt: array of Integer;   { R2: per instruction, the measured candidate whose REPEAT_ENTER it is, or -1 }
  OpenCand, OpenSrcLo, OpenSrcHi, OpenTgtLo, OpenTgtHi: array of Integer;
  OpenMatch: array of Boolean;
  GroupLast, GroupPrev: array of Integer;
  Ranges: TRegExpCharRangeArray;
  Cls: TRegExpCharClass;
  Changed, Escapes, HasTailJump, Crossed, Counted: Boolean;

  function OpAt(I: Integer): TRegExpOpCode; inline; begin Result := TRegExpOpCode(FCodeArr[I] and $FF); end;
  function BxAt(I: Integer): Integer; inline; begin Result := Integer(FCodeArr[I] shr 8); end;
  function IsGuardWord(I: Integer): Boolean; inline;
  begin
    Result := (I > 0) and (OpAt(I - 1) = RX_CAPTURE_UNDEFINED_JUMP);
  end;
  { the PCs an instruction can continue at besides falling through }
  function TargetOf(I: Integer): Integer;
  begin
    case OpAt(I) of
      RX_JUMP, RX_SPLIT, RX_SPLIT_LAZY: Result := BxAt(I);
      RX_LOOKAHEAD, RX_LOOKBEHIND: Result := BxAt(I) and LOOK_TARGET_MASK;
    else Result := -1;
    end;
  end;
  procedure CountTargets;
  var J, T: Integer;
  begin
    for J := 0 to N do Targets[J] := 0;
    for J := 0 to N - 1 do
      if not Dead[J] then
      begin
        T := TargetOf(J);
        if (T >= 0) and (T <= N) then Inc(Targets[T]);
      end;
  end;
  function IsSingle(I: Integer): Boolean; inline;
  begin
    Result := (I < N) and not Dead[I] and (OpAt(I) in [RX_CHAR, RX_CHAR_CLASS]);
  end;
  function RangeCountAt(I: Integer): Integer; inline;
  begin
    if OpAt(I) = RX_CHAR then Exit(1);
    Result := Length(FProg.CharClasses[BxAt(I)].Ranges);
  end;
  procedure AppendRangesOf(I: Integer; var Pos: Integer);
  var Len: Integer;
  begin
    if OpAt(I) = RX_CHAR then
    begin
      Ranges[Pos].Lo := Cardinal(BxAt(I));
      Ranges[Pos].Hi := Cardinal(BxAt(I));
      Inc(Pos);
    end
    else
    begin
      Len := Length(FProg.CharClasses[BxAt(I)].Ranges);
      if Len > 0 then
      begin
        Move(FProg.CharClasses[BxAt(I)].Ranges[0], Ranges[Pos], Len * SizeOf(TRegExpCharRange));
        Inc(Pos, Len);
      end;
    end;
  end;
  { append one alternative's ranges into Ranges, normalizing in bounded chunks whenever a run would
    otherwise overflow CurCap; after normalizing, grow when less than half the buffer is free so
    every sort of C ranges is amortized over at least C/2 appended ranges (or the rest of the run) }
  procedure CollectAlt(AltPC, ClassCount: Integer; var Pos, MergedCount: Integer; var Rem: Int64);
  var Add: Integer; CurCap, Want: Int64;
  begin
    Add := RangeCountAt(AltPC);
    Dec(Rem, Add);
    if Add = 0 then Exit;
    CurCap := Length(Ranges);
    if (Pos > MergedCount) and (Int64(Pos) + Add > CurCap) then
    begin
      NormalizeCharRanges(Ranges, Pos);
      MergedCount := Pos;
    end;
    if (Int64(Pos) + Add > CurCap) or
       ((Int64(MergedCount) * 2 > CurCap) and (Int64(Pos) + Add + Rem > CurCap)) then
    begin
      Want := Int64(MergedCount) * 2;
      if Want < 1024 then Want := 1024;
      if Want < Int64(Pos) + Add then Want := Int64(Pos) + Add;
      if Want > Int64(Pos) + Add + Rem then Want := Int64(Pos) + Add + Rem;
      if Want > CurCap then
      begin
        if Want > High(Integer) div SizeOf(TRegExpCharRange) then RaiseRegExpMemoryLimit;
        CheckRegExpWorkspace(WorkspaceBytes + SynthesizedRangeBytes +
          Int64(ClassCount) * SizeOf(TRegExpCharClass) +
          (CurCap + Want) * SizeOf(TRegExpCharRange));
        SetLength(Ranges, Integer(Want));
      end;
    end;
    AppendRangesOf(AltPC, Pos);
  end;
  { the least number of characters any path from From to To consumes; -1 when a path leaves [From, To]. A body R2
    has already measured inside [From, To] is one step from its REPEAT_ENTER to the instruction after its
    REPEAT_CHECK that consumes what it measured. That is the walk's own answer: nothing outside the body jumps
    into it, no path leaves it, and the measure starts at the body's first live instruction, as the walk from the
    REPEAT_ENTER does. So each instruction is walked for its innermost measured body only }
  function MinConsumed(From, To_: Integer): Integer;
  var J, Pass, D, C: Integer; Moved, Leaves, Nested: Boolean;
    { Moved and Leaves are var parameters: FPC 3.3.1 at -O3 and above does not see a nested routine change a
      variable of the routine around it inside a loop, and kept the value set before it
      (frostney/fpc-toolchain#84) }
    procedure Relax(Target, Value: Integer; var Moved, Leaves: Boolean);
    begin
      while (Target >= From) and (Target < To_) and Dead[Target] do Inc(Target);   { dead code falls through }
      if (Target < From) or (Target > To_) then begin Leaves := True; Exit; end;
      if Value < Dist[Target] then begin Dist[Target] := Value; Moved := True; end;
    end;
  begin
    Nested := Length(SumAt) > 0;   { without nested loops no body is measured inside another }
    J := From;
    while J <= To_ do
    begin
      Dist[J] := MaxInt;
      if Nested and (SumAt[J] >= 0) then J := CandEnd[SumAt[J]] + 1 else Inc(J);
    end;
    Dist[From] := 0;
    Leaves := False;
    for Pass := 0 to (To_ - From + 2) * 2 do
    begin
      Moved := False;
      J := From;
      while J < To_ do
      begin
        if Nested then C := SumAt[J] else C := -1;
        if Dead[J] or (Dist[J] = MaxInt) then
        begin
          if C >= 0 then J := CandEnd[C] + 1 else Inc(J);
          Continue;
        end;
        D := Dist[J];
        if C >= 0 then
        begin
          if CandCost[C] <> MaxInt then Relax(CandEnd[C] + 1, D + CandCost[C], Moved, Leaves);
          J := CandEnd[C] + 1;
          Continue;
        end;
        case OpAt(J) of
          RX_CHAR, RX_CHAR_CLASS, RX_CHAR_CLASS_NEG, RX_ANY: Relax(J + 1, D + 1, Moved, Leaves);
          RX_JUMP: Relax(BxAt(J), D, Moved, Leaves);
          RX_SPLIT, RX_SPLIT_LAZY: begin Relax(J + 1, D, Moved, Leaves); Relax(BxAt(J), D, Moved, Leaves); end;
          RX_LOOKAHEAD, RX_LOOKBEHIND: Relax(BxAt(J) and LOOK_TARGET_MASK, D, Moved, Leaves);
          RX_CAPTURE_UNDEFINED_JUMP:
            begin
              Relax(J + 2, D, Moved, Leaves);
              if J + 1 < N then Relax(BxAt(J + 1), D, Moved, Leaves);
            end;
          RX_FAIL: ;
          RX_MATCH: Leaves := True;
        else Relax(J + 1, D, Moved, Leaves);   { zero-width, or may consume nothing (backreference, string set) }
        end;
        if Leaves then Exit(-1);
        Inc(J);
      end;
      if not Moved then Break;
    end;
    if Dist[To_] = MaxInt then Result := MaxInt else Result := Dist[To_];
  end;
  { the room for a pass's tables, checked as the passes' other tables are; the previous contents are not kept.
    Cands candidates (with CandCost for R2 or CandGroup for R3), a stack of Depth open bodies, the last two end
    SAVEs of Groups groups (R3) and, for R2 when loops nest, a measured body per instruction. }
  procedure Release;
  begin
    OpenCand := nil; OpenSrcLo := nil; OpenSrcHi := nil; OpenTgtLo := nil; OpenTgtHi := nil; OpenMatch := nil;
    CandAt := nil; CandEnd := nil; CandGroup := nil; CandCost := nil; GroupLast := nil; GroupPrev := nil;
    SumAt := nil;
  end;
  procedure Reserve(Cands, Depth, Groups: Integer; ForR2: Boolean);
  var Spans: Integer;
  begin
    Release;
    if ForR2 and (Depth > 1) then Spans := N + 1 else Spans := 0;
    CheckRegExpWorkspace(WorkspaceBytes + SynthesizedRangeBytes +
      Int64(Length(FProg.CharClasses)) * SizeOf(TRegExpCharClass) +
      Int64(Cands) * 3 * SizeOf(Integer) + Int64(Depth) * (5 * SizeOf(Integer) + SizeOf(Boolean)) +
      Int64(Groups) * 2 * SizeOf(Integer) + Int64(Spans) * SizeOf(Integer));
    SetLength(OpenCand, Depth); SetLength(OpenSrcLo, Depth); SetLength(OpenSrcHi, Depth);
    SetLength(OpenTgtLo, Depth); SetLength(OpenTgtHi, Depth); SetLength(OpenMatch, Depth);
    SetLength(CandAt, Cands); SetLength(CandEnd, Cands);
    if ForR2 then SetLength(CandCost, Cands) else SetLength(CandGroup, Cands);
    SetLength(SumAt, Spans);
    SetLength(GroupLast, Groups); SetLength(GroupPrev, Groups);
  end;
  procedure CountSources;
  var J, T: Integer;
  begin
    if Length(SrcLo) = 0 then
    begin
      SetLength(SrcLo, N + 1);
      SetLength(SrcHi, N + 1);
    end;
    for J := 0 to N do
    begin
      SrcLo[J] := MaxInt;
      SrcHi[J] := -1;
    end;
    for J := 0 to N - 1 do
      if not Dead[J] then
      begin
        T := TargetOf(J);
        if (T >= 0) and (T <= N) then
        begin
          if SrcLo[T] = MaxInt then SrcLo[T] := J;
          SrcHi[T] := J;
        end;
      end;
  end;
  { the stack routines take its height as a var parameter, as Relax takes its flags (frostney/fpc-toolchain#84:
    the R2 and R3 sweeps kept the height's starting 0 and never took an instruction in) }
  { a new open body at the stack's top, for candidate C }
  procedure Open(var Sp: Integer; C: Integer);
  begin
    OpenCand[Sp] := C;
    OpenSrcLo[Sp] := MaxInt;
    OpenSrcHi[Sp] := -1;
    OpenTgtLo[Sp] := MaxInt;
    OpenTgtHi[Sp] := -1;
    OpenMatch[Sp] := False;
    Inc(Sp);
  end;
  { the open body at the stack's top takes in the instruction at J: the jumps into J, and where J continues
    and whether it is a MATCH }
  procedure TakeIn(Sp, J: Integer);
  var T, Top: Integer;
  begin
    Top := Sp - 1;
    if SrcLo[J] < OpenSrcLo[Top] then OpenSrcLo[Top] := SrcLo[J];
    if SrcHi[J] > OpenSrcHi[Top] then OpenSrcHi[Top] := SrcHi[J];
    if Dead[J] then Exit;
    T := TargetOf(J);
    if T >= 0 then
    begin
      if T < OpenTgtLo[Top] then OpenTgtLo[Top] := T;
      if T > OpenTgtHi[Top] then OpenTgtHi[Top] := T;
    end;
    if OpAt(J) = RX_MATCH then OpenMatch[Top] := True;
  end;
  { closes the body at the stack's top; the body around it takes in what it held }
  procedure Close(var Sp: Integer);
  begin
    Dec(Sp);
    if Sp = 0 then Exit;
    if OpenSrcLo[Sp] < OpenSrcLo[Sp - 1] then OpenSrcLo[Sp - 1] := OpenSrcLo[Sp];
    if OpenSrcHi[Sp] > OpenSrcHi[Sp - 1] then OpenSrcHi[Sp - 1] := OpenSrcHi[Sp];
    if OpenTgtLo[Sp] < OpenTgtLo[Sp - 1] then OpenTgtLo[Sp - 1] := OpenTgtLo[Sp];
    if OpenTgtHi[Sp] > OpenTgtHi[Sp - 1] then OpenTgtHi[Sp - 1] := OpenTgtHi[Sp];
    if OpenMatch[Sp] then OpenMatch[Sp - 1] := True;
  end;
  { R3's start: the SAVE 2g that follows a live CLEAR of the one group g at P, or -1 }
  function ClearStart(P: Integer): Integer;
  var X: Integer;
  begin
    Result := -1;
    if Dead[P] or (OpAt(P) <> RX_CLEAR_CAPTURES) or ((BxAt(P) and CLEAR_CAPTURE_COUNT_MASK) <> 1) then Exit;
    X := P + 1;
    while (X < N) and Dead[X] do Inc(X);
    if (X < N) and (OpAt(X) = RX_SAVE) and (BxAt(X) = 2 * (BxAt(P) shr CLEAR_CAPTURE_COUNT_BITS)) then Result := X;
  end;
  { R2 one REPEAT_ENTER at a time, as a search forward that counts the depth; the pairs it removes }
  function ScanRepeats: Integer;
  var P, K, I, T, Depth: Integer; Escapes: Boolean;
  begin
    Result := 0;
    for P := 0 to N - 1 do
    begin
      if Dead[P] or (OpAt(P) <> RX_REPEAT_ENTER) then Continue;
      Depth := 0;
      K := -1;
      for I := P + 1 to N - 1 do
      begin
        if Dead[I] then Continue;
        if OpAt(I) = RX_REPEAT_ENTER then Inc(Depth)
        else if OpAt(I) = RX_REPEAT_CHECK then
        begin
          if Depth = 0 then begin K := I; Break; end;
          Dec(Depth);
        end;
      end;
      if K < 0 then Continue;
      { nothing outside may jump into the body }
      Escapes := False;
      for I := 0 to N - 1 do
        if not Dead[I] and ((I < P) or (I > K)) then
        begin
          T := TargetOf(I);
          if (T > P) and (T <= K) then Escapes := True;
        end;
      if Escapes then Continue;
      T := MinConsumed(P + 1, K);
      if (T >= 1) and (T <> MaxInt) then
      begin
        Dead[P] := True;
        Dead[K] := True;
        Inc(Result);
      end;
    end;
  end;
  { R3 one CLEAR at a time, for a small program or one where a candidate's body crosses the body around it; the
    CLEARs it removes }
  function ScanClears: Integer;
  var P, X, E, I, K, T: Integer; Escapes: Boolean;
  begin
    Result := 0;
    for P := 0 to N - 2 do
    begin
      X := ClearStart(P);
      if X < 0 then Continue;
      K := BxAt(X) shr 1;
      E := -1;
      for I := X + 1 to N - 1 do
        if not Dead[I] and (OpAt(I) = RX_SAVE) and (BxAt(I) = 2 * K + 1) then
        begin
          if E >= 0 then begin E := -2; Break; end;
          E := I;
        end;
      if E < 0 then Continue;
      Escapes := False;
      for I := 0 to N - 1 do
      begin
        if Dead[I] then Continue;
        T := TargetOf(I);
        if T < 0 then Continue;
        if (I > X) and (I < E) and ((T <= X) or (T > E)) then Escapes := True;
        if ((I <= X) or (I > E)) and (T > X) and (T <= E) then Escapes := True;
      end;
      for I := X + 1 to E - 1 do
        if not Dead[I] and (OpAt(I) = RX_MATCH) then Escapes := True;
      if Escapes then Continue;
      Dead[P] := True;
      Inc(Result);
    end;
  end;

begin
  if FEmpty then Exit;
  N := Length(FCodeArr);
  if N = 0 then Exit;
  SetLength(Dead, N + 1);
  SetLength(Targets, N + 1);
  SetLength(Dist, N + 1);
  Changes := 0;
  { Targets is counted once and updated incrementally by R1; R2 and R3 only kill instructions
    with no jump operand, so the counts stay exact. }
  CountTargets;
  repeat
    Changed := False;
    Counted := False;   { R1 changes jumps: R2 and R3 count the sources again }
    { R1, innermost runs of single-character alternatives folded at once }
    P := N - 4;
    while P >= 0 do
    begin
      if Dead[P] or (OpAt(P) <> RX_SPLIT) then begin Dec(P); Continue; end;
      X := BxAt(P);
      if (X <> P + 3) or not IsSingle(P + 1) or Dead[P + 2] or (OpAt(P + 2) <> RX_JUMP) or not IsSingle(X) then
      begin
        Dec(P);
        Continue;
      end;
      if IsGuardWord(P + 2) or (X + 1 > N) then begin Dec(P); Continue; end;
      E := BxAt(P + 2);
      HasTailJump := E <> X + 1;
      if HasTailJump and not ((X + 1 < N) and not Dead[X + 1] and (OpAt(X + 1) = RX_JUMP) and (BxAt(X + 1) = E) and
         not IsGuardWord(X + 1)) then
      begin
        Dec(P);
        Continue;
      end;
      if (Targets[P + 1] <> 0) or (Targets[P + 2] <> 0) or (Targets[X] <> 1) then begin Dec(P); Continue; end;
      if HasTailJump and (Targets[X + 1] <> 0) then begin Dec(P); Continue; end;
      Tail := X;
      Head := P;
      while (Head >= 3) and
            not Dead[Head - 3] and (OpAt(Head - 3) = RX_SPLIT) and (BxAt(Head - 3) = Head) and
            IsSingle(Head - 2) and
            not Dead[Head - 1] and (OpAt(Head - 1) = RX_JUMP) and (BxAt(Head - 1) = E) and
            not IsGuardWord(Head - 1) and
            (Targets[Head - 2] = 0) and (Targets[Head - 1] = 0) and (Targets[Head] = 1) do
        Dec(Head, 3);
      K := Length(FProg.CharClasses);
      if K > REGEXP_MAX_OPERAND then Break;
      TotalRanges := RangeCountAt(Tail);
      S := Head;
      while S < Tail do
      begin
        Inc(TotalRanges, RangeCountAt(S + 1));
        Inc(S, 3);
      end;
      { CollectAlt checks workspace before each Ranges growth, the shrink below checks before trimming
        Ranges to DestPos, and the class-table check runs before growing FProg.CharClasses. }
      Ranges := nil;
      DestPos := 0;
      Merged := 0;
      Remaining := TotalRanges;
      S := Head;
      while S < Tail do
      begin
        CollectAlt(S + 1, K, DestPos, Merged, Remaining);
        Inc(S, 3);
      end;
      CollectAlt(Tail, K, DestPos, Merged, Remaining);
      NormalizeCharRanges(Ranges, DestPos);
      if DestPos < Length(Ranges) then
      begin
        CheckRegExpWorkspace(WorkspaceBytes + SynthesizedRangeBytes +
          Int64(K) * SizeOf(TRegExpCharClass) +
          (Int64(Length(Ranges)) + DestPos) * SizeOf(TRegExpCharRange));
        SetLength(Ranges, DestPos);
      end;
      Cls.Ranges := Ranges;
      Cls.PageFirstRange := nil;
      Ranges := nil;
      CheckRegExpWorkspace(WorkspaceBytes + SynthesizedRangeBytes +
        Int64(Length(Cls.Ranges)) * SizeOf(TRegExpCharRange) +
        Int64(2 * K + 1) * SizeOf(TRegExpCharClass));
      SetLength(FProg.CharClasses, K + 1);
      FProg.CharClasses[K] := Cls;
      Inc(SynthesizedRangeBytes, Int64(Length(Cls.Ranges)) * SizeOf(TRegExpCharRange));
      FCodeArr[Head] := UInt32(Ord(RX_CHAR_CLASS)) or (UInt32(K) shl 8);
      FCodeArr[Head + 1] := UInt32(Ord(RX_JUMP)) or (UInt32(E) shl 8);
      S := Head;
      while S < Tail do
      begin
        Dec(Targets[S + 3]);
        if (E >= 0) and (E <= N) then Dec(Targets[E]);
        Dead[S + 2] := True;
        if S > Head then
        begin
          Dead[S] := True;
          Dead[S + 1] := True;
        end;
        Inc(S, 3);
      end;
      Dead[Tail] := True;
      if HasTailJump then
      begin
        Dead[Tail + 1] := True;
        if (E >= 0) and (E <= N) then Dec(Targets[E]);
      end;
      if (E >= 0) and (E <= N) then Inc(Targets[E]);
      Changed := True;
      Inc(Changes);
      P := Head - 1;
    end;
    { R2: a stack pairs each REPEAT_CHECK with the latest open REPEAT_ENTER, as a search forward that counts
      the depth would (ScanRepeats), and carries the least and greatest instruction that jumps into the open
      body }
    Count := 0;
    Sp := 0;
    MaxDepth := 0;
    if Int64(N) * N <= SCAN_WORK then
      Count := -1   { no count of candidates can pass SCAN_WORK: the scan, without counting them }
    else
      for I := 0 to N - 1 do
        if not Dead[I] then
          if OpAt(I) = RX_REPEAT_ENTER then
          begin
            Inc(Count);
            Inc(Sp);
            if Sp > MaxDepth then MaxDepth := Sp;
          end
          else if (OpAt(I) = RX_REPEAT_CHECK) and (Sp > 0) then
            Dec(Sp);
    if (Count < 0) or ((Count > 0) and (Int64(Count) * N <= SCAN_WORK)) then
    begin
      K := ScanRepeats;
      if K > 0 then
      begin
        Changed := True;
        Inc(Changes, K);
      end;
    end
    else if Count > 0 then
    begin
      CountSources;
      Counted := True;
      Reserve(Count, MaxDepth, 0, True);
      Sp := 0;
      K := 0;
      for I := 0 to N - 1 do
      begin
        if Sp > 0 then TakeIn(Sp, I);
        if Dead[I] then Continue;
        if (OpAt(I) = RX_REPEAT_CHECK) and (Sp > 0) then
        begin
          P := OpenCand[Sp - 1];
          { nothing outside [P, I] may jump into the body (P, I] }
          if (OpenSrcLo[Sp - 1] >= P) and (OpenSrcHi[Sp - 1] <= I) then
          begin
            CandAt[K] := P;
            CandEnd[K] := I;
            Inc(K);
          end;
          Close(Sp);
        end
        else if OpAt(I) = RX_REPEAT_ENTER then
          Open(Sp, I);
      end;
      { every body is measured on the program as the pass found it, inner bodies first (a pair is listed when
        its REPEAT_CHECK closes it), then the guards go }
      for I := 0 to Length(SumAt) - 1 do SumAt[I] := -1;
      for X := 0 to K - 1 do
      begin
        T := MinConsumed(CandAt[X] + 1, CandEnd[X]);
        { the measure an enclosing walk takes: it enters the body at its first live instruction, where a
          measure that starts on a dead one (an earlier round's R3) reaches nothing }
        Cost := T;
        if Dead[CandAt[X] + 1] then
        begin
          I := CandAt[X] + 1;
          while Dead[I] do Inc(I);   { the REPEAT_CHECK at CandEnd[X] is live }
          Cost := MinConsumed(I, CandEnd[X]);
        end;
        CandCost[X] := Cost;
        if (Cost >= 0) and (Length(SumAt) > 0) then SumAt[CandAt[X]] := X;
        if (T < 1) or (T = MaxInt) then CandAt[X] := -1;
      end;
      for X := 0 to K - 1 do
        if CandAt[X] >= 0 then
        begin
          Dead[CandAt[X]] := True;
          Dead[CandEnd[X]] := True;
          Changed := True;
          Inc(Changes);
        end;
      Release;
    end;
    { R3 }
    if not FProg.HasBackreferences then
    begin
      Escapes := False;
      for I := 0 to N - 1 do
        if not Dead[I] and (OpAt(I) in [RX_BACKREF, RX_CAPTURE_UNDEFINED_JUMP]) then Escapes := True;
      Count := 0;
      MaxGroup := -1;
      if not Escapes and (Int64(N) * N <= SCAN_WORK) then
        Count := -1   { as in R2: the scan, without counting }
      else if not Escapes then
        for P := 0 to N - 2 do
        begin
          X := ClearStart(P);
          if X < 0 then Continue;
          Inc(Count);
          if BxAt(X) shr 1 > MaxGroup then MaxGroup := BxAt(X) shr 1;
        end;
      if (Count < 0) or ((Count > 0) and (Int64(Count) * N <= SCAN_WORK)) then
      begin
        K := ScanClears;
        if K > 0 then
        begin
          Changed := True;
          Inc(Changes, K);
        end;
      end
      else if Count > 0 then
      begin
        if not Counted then CountSources;
        Counted := True;
        Reserve(Count, Count, MaxGroup + 1, False);
        { per group, its last two live end SAVEs }
        for I := 0 to MaxGroup do
        begin
          GroupLast[I] := -1;
          GroupPrev[I] := -1;
        end;
        for I := 0 to N - 1 do
          if not Dead[I] and (OpAt(I) = RX_SAVE) and Odd(BxAt(I)) and (BxAt(I) shr 1 <= MaxGroup) then
          begin
            GroupPrev[BxAt(I) shr 1] := GroupLast[BxAt(I) shr 1];
            GroupLast[BxAt(I) shr 1] := I;
          end;
        { the candidates whose group has exactly one end SAVE E after the start X: the body is (X, E] }
        Count := 0;
        for P := 0 to N - 2 do
        begin
          X := ClearStart(P);
          if X < 0 then Continue;
          E := GroupLast[BxAt(X) shr 1];
          if (E <= X) or (GroupPrev[BxAt(X) shr 1] > X) then Continue;
          CandGroup[Count] := P;
          CandAt[Count] := X;
          CandEnd[Count] := E;
          Inc(Count);
        end;
        { the body (X, E] is entered only at X, and leaves only through E (or by failing): nothing outside it
          jumps into it, nothing in it jumps out, and it holds no MATCH. Bodies are taken in as the stack meets
          them; one that crosses the body around it sends R3 back to one CLEAR at a time (the compiler emits no
          such bodies, so that only keeps the pass exact if it ever does). }
        Sp := 0;
        S := 0;
        Crossed := False;
        for I := 0 to N - 1 do
        begin
          if Sp > 0 then
          begin
            TakeIn(Sp, I);
            { every open body that ends here, innermost first }
            while (Sp > 0) and (CandEnd[OpenCand[Sp - 1]] = I) do
            begin
              X := CandAt[OpenCand[Sp - 1]];
              if (OpenSrcLo[Sp - 1] > X) and (OpenSrcHi[Sp - 1] <= I) and (OpenTgtLo[Sp - 1] > X) and
                 (OpenTgtHi[Sp - 1] <= I) and not OpenMatch[Sp - 1] then
              begin
                Dead[CandGroup[OpenCand[Sp - 1]]] := True;
                Changed := True;
                Inc(Changes);
              end;
              Close(Sp);
            end;
          end;
          if (S < Count) and (CandAt[S] = I) then
          begin
            if (Sp > 0) and (CandEnd[S] > CandEnd[OpenCand[Sp - 1]]) then
            begin
              Crossed := True;
              Break;
            end;
            Open(Sp, S);
            Inc(S);
          end;
        end;
        Release;
        if Crossed then
        begin
          K := ScanClears;
          if K > 0 then
          begin
            Changed := True;
            Inc(Changes, K);
          end;
        end;
      end;
    end;
  until not Changed;
  SrcLo := nil;
  SrcHi := nil;
  if Changes = 0 then Exit;

  { compaction: dead instructions go, targets are renumbered (a dead target means the next live one); a jump
    whose target is the next live instruction goes too, unless that instruction is a split }
  SetLength(Map, N + 1);
  for I := 0 to N - 1 do
    if not Dead[I] and (OpAt(I) = RX_JUMP) and not IsGuardWord(I) then
    begin
      X := BxAt(I);
      while (X < N) and Dead[X] do Inc(X);
      T := I + 1;
      while (T < N) and Dead[T] do Inc(T);
      if (X = T) and ((X >= N) or (OpAt(X) <> RX_SPLIT)) then Dead[I] := True;
    end;
  K := 0;
  for I := 0 to N - 1 do
  begin
    Map[I] := K;
    if not Dead[I] then Inc(K);
  end;
  Map[N] := K;
  NewLen := Map[N];
  SetLength(NewCode, NewLen);
  for I := 0 to N - 1 do
  begin
    if Dead[I] then Continue;
    case OpAt(I) of
      RX_JUMP, RX_SPLIT, RX_SPLIT_LAZY:
        NewCode[Map[I]] := UInt32(Ord(OpAt(I))) or (UInt32(Map[BxAt(I)]) shl 8);
      RX_LOOKAHEAD, RX_LOOKBEHIND:
        NewCode[Map[I]] := UInt32(Ord(OpAt(I))) or
          (UInt32((BxAt(I) and not LOOK_TARGET_MASK) or Map[BxAt(I) and LOOK_TARGET_MASK]) shl 8);
    else NewCode[Map[I]] := FCodeArr[I];
    end;
  end;
  FCodeArr := NewCode;
end;

{ 1 when every path from the start asserts ^ (input start) before anything else, 2 when every path asserts
  ^ and some of them under the m flag (a line start), else 0 }
procedure TRegexMatcher.AnalyzeLiterals;
var PC, E, I, J, MaxL: Integer; Ok: Boolean; Ls: array of UnicodeString; N: Integer;
  function Op(At: Integer): TRegExpOpCode; begin Result := TRegExpOpCode(FCode[At] and $FF); end;
  function Bx(At: Integer): Integer; begin Result := Integer(FCode[At] shr 8); end;
  { the literal from PC: its characters, ending in a jump to (or a fall into) the common end E }
  function Lit(PC: Integer): Boolean;
  var S: UnicodeString;
  begin
    Result := False;
    S := '';
    while (PC < FCodeLen) and (Op(PC) = RX_CHAR) do
    begin
      if (Bx(PC) > $FFFF) or ((Bx(PC) >= $D800) and (Bx(PC) <= $DFFF)) then Exit;
      S := S + WideChar(Bx(PC));
      Inc(PC);
    end;
    if PC >= FCodeLen then Exit;
    if Op(PC) = RX_JUMP then PC := Bx(PC);
    if E < 0 then E := PC else if PC <> E then Exit;
    if N >= Length(Ls) then SetLength(Ls, N * 2 + 8);
    Ls[N] := S;
    Inc(N);
    Result := True;
  end;
begin
  FLitOn := False;
  if FEmpty or (FCodeLen < 4) or (FProg.CaptureCount <> 0) then Exit;
  PC := 0;
  if (Op(PC) <> RX_SAVE) or (Bx(PC) <> 0) then Exit;
  Inc(PC);
  if (Op(PC) <> RX_ASSERT_START) or (Bx(PC) <> 0) then Exit;
  Inc(PC);
  E := -1; N := 0;
  { the alternatives: a chain of splits, each one's first branch a literal, the last one a literal }
  while (PC < FCodeLen) and (Op(PC) = RX_SPLIT) do
  begin
    if not Lit(PC + 1) then Exit;
    PC := Bx(PC);
  end;
  if not Lit(PC) then Exit;
  { the end: $ (without m), the match's end saved, the match }
  if (E < 0) or (E + 2 >= FCodeLen) then Exit;
  Ok := (Op(E) = RX_ASSERT_END) and (Bx(E) = 0) and (Op(E + 1) = RX_SAVE) and (Bx(E + 1) = 1) and
    (Op(E + 2) = RX_MATCH);
  if not Ok then Exit;
  { sorted by length, in a counting sort that keeps the order of equal lengths: FLitFrom[L + 1] first counts the
    literals of length L; summed, FLitFrom[L] is where length L starts; while the literals are placed it is the
    next free place for length L, which leaves it at the start of length L + 1, and a shift by one restores it }
  MaxL := 0;
  for I := 0 to N - 1 do
    if Length(Ls[I]) > MaxL then MaxL := Length(Ls[I]);
  SetLength(FLitFrom, MaxL + 2);
  for I := 0 to N - 1 do Inc(FLitFrom[Length(Ls[I]) + 1]);
  for I := 1 to MaxL + 1 do Inc(FLitFrom[I], FLitFrom[I - 1]);
  SetLength(FLits, N);
  for I := 0 to N - 1 do
  begin
    J := Length(Ls[I]);
    FLits[FLitFrom[J]] := Ls[I];
    Inc(FLitFrom[J]);
  end;
  for I := MaxL + 1 downto 1 do FLitFrom[I] := FLitFrom[I - 1];
  FLitFrom[0] := 0;
  FLitOn := True;
end;

type
  { the instructions a walk over a program's paths has still to follow: one is added for each split or jump over an
    undefined capture it passes, so a walk by recursion would need native stack for every item of a pattern such as
    a?a?a? }
  TPathsToFollow = record
    Items: array of Integer;
    Count: Integer;
    TableBytes: Int64;   { what is held beside the list, for the memory limit }
    procedure Add(PC: Integer);
    function Take(out PC: Integer): Boolean;
  end;

procedure TPathsToFollow.Add(PC: Integer);
begin
  if Count = Length(Items) then
  begin
    { the old block may stay while the RTL copies it into the new one }
    CheckRegExpWorkspace(TableBytes + (Int64(Count) * 3 + 16) * SizeOf(Integer));
    SetLength(Items, Count * 2 + 16);
  end;
  Items[Count] := PC;
  Inc(Count);
end;

function TPathsToFollow.Take(out PC: Integer): Boolean;
begin
  if Count = 0 then Exit(False);
  Dec(Count);
  PC := Items[Count];
  Result := True;
end;

function TRegexMatcher.AnalyzeAnchor: Integer;
var Seen: array of Boolean; Paths: TPathsToFollow; PC, Bx: Integer;
begin
  if FEmpty or (FCodeLen = 0) then Exit(0);
  SetLength(Seen, FCodeLen);
  Paths := Default(TPathsToFollow);
  Paths.TableBytes := Int64(FCodeLen) * (SizeOf(UInt32) + SizeOf(Boolean));
  Paths.Add(0);
  Result := 1;
  while Paths.Take(PC) do
    while True do
    begin
      if (PC < 0) or (PC >= FCodeLen) then Exit(0);
      if Seen[PC] then Break;   { already explored: its result is part of the answer }
      Seen[PC] := True;
      Bx := Integer(FCode[PC] shr 8);
      case TRegExpOpCode(FCode[PC] and $FF) of
        RX_SAVE, RX_CLEAR_CAPTURES, RX_REPEAT_ENTER, RX_REPEAT_CHECK: Inc(PC);
        RX_JUMP: PC := Bx;
        RX_SPLIT, RX_SPLIT_LAZY: begin Paths.Add(Bx); Inc(PC); end;
        RX_ASSERT_START: begin if Bx <> 0 then Result := 2; Break; end;
      else Exit(0);
      end;
    end;
end;

{ the set of code units a match can start with, from every path's first consuming instruction; off when a
  path can match without consuming (or starts with something this does not follow) }
procedure TRegexMatcher.AnalyzeFirst(TableBytes: Int64);
var Seen: array of Boolean; Paths: TPathsToFollow; I: Integer;
  { the path from PC to its first consuming instruction, whose code units join the set; False when it can match
    without consuming, or meets something this does not follow }
  function Follow(PC: Integer): Boolean;
  var Bx, K: Integer;
  begin
    while True do
    begin
      if (PC < 0) or (PC >= FCodeLen) then Exit(False);
      if Seen[PC] then Exit(True);
      Seen[PC] := True;
      Bx := Integer(FCode[PC] shr 8);
      case TRegExpOpCode(FCode[PC] and $FF) of
        { zero-width: the first consumed code unit comes later }
        RX_SAVE, RX_CLEAR_CAPTURES, RX_REPEAT_ENTER, RX_REPEAT_CHECK, RX_ASSERT_START, RX_ASSERT_END, RX_ASSERT_WORD:
          Inc(PC);
        RX_LOOKAHEAD, RX_LOOKBEHIND: PC := Bx and LOOK_TARGET_MASK;
        RX_JUMP: PC := Bx;
        RX_SPLIT, RX_SPLIT_LAZY: begin Paths.Add(Bx); Inc(PC); end;
        RX_CAPTURE_UNDEFINED_JUMP:
          begin
            if PC + 1 >= FCodeLen then Exit(False);
            Paths.Add(Integer(FCode[PC + 1] shr 8));
            Inc(PC, 2);
          end;
        RX_CHAR:
          begin
            if Cardinal(Bx) <= $FF then FFirst[Bx shr 5] := FFirst[Bx shr 5] or (UInt32(1) shl (Bx and 31))
            else FFirstHigh := True;
            Exit(True);
          end;
        RX_CHAR_CLASS:
          begin
            for K := 0 to 7 do FFirst[K] := FFirst[K] or FClassBits[Bx].Bits[K];
            if FClassBits[Bx].HasHigh then FFirstHigh := True;
            Exit(True);
          end;
        RX_CHAR_CLASS_NEG:
          begin
            for K := 0 to 7 do FFirst[K] := FFirst[K] or not FClassBits[Bx].Bits[K];
            FFirstHigh := True;
            Exit(True);
          end;
        RX_FAIL: Exit(True);   { contributes no start }
      else Exit(False);        { MATCH (empty match), ANY, BACKREF, STRING_SET }
      end;
    end;
  end;
begin
  FPrefixHead := 0;
  FPrefixMask := 0;
  FFirstOn := False;
  FFirstHigh := False;
  FillChar(FFirst, SizeOf(FFirst), 0);
  if FEmpty or (FCodeLen = 0) then Exit;
  SetLength(Seen, FCodeLen);
  Paths := Default(TPathsToFollow);
  Paths.TableBytes := TableBytes + FCodeLen;
  Paths.Add(0);
  FFirstOn := True;
  while FFirstOn and Paths.Take(I) do FFirstOn := Follow(I);
  if not FFirstOn and FProg.StartCheck.Enabled then
  begin
    { Goccia's compiler found a first-character set where this walk did not }
    FFirstOn := True;
    FFirstHigh := FProg.StartCheck.HasNonLatin1;
    for I := 0 to 7 do FFirst[I] := FProg.StartCheck.Latin1Bits[I];
  end
  else if FFirstOn and FFirstHigh then
  begin
    { a filter that passes every Latin-1 unit and everything above is no filter }
    FFirstOn := False;
    for I := 0 to 7 do
      if FFirst[I] <> $FFFFFFFF then FFirstOn := True;
  end;
  if not FFirstOn then
  begin
    FFirstHigh := False;
    FillChar(FFirst, SizeOf(FFirst), 0);
    Exit;
  end;
  FPrefix := TextFrom(0);
  if Length(FPrefix) >= 2 then
  begin
    I := Min(Length(FPrefix), HEAD_UNITS) * SizeOf(WideChar);
    Move(PWideChar(FPrefix)^, FPrefixHead, I);
    FillChar(FPrefixMask, I, $FF);
  end;
  for I := 0 to $FF do FFirstScan.Has[I] := ((FFirst[I shr 5] shr (I and 31)) and 1) <> 0;
  if FFirstHigh then FFirstScan.High := shAll else FFirstScan.High := shNone;
  ListScanValues(FFirstScan);
  if Length(FPrefix) = 1 then
  begin
    FFirstScan.ValueCount := 1;
    FFirstScan.Values[0] := UInt64(Ord(FPrefix[1])) * LANE_ONE;
  end;
end;

{ The text that every path from PC has to consume first, through instructions that consume nothing and leave one way
  on: '' when the first consuming instruction is not one character. It holds no surrogate, so its code units are its
  code points. }
function TRegexMatcher.TextFrom(PC: Integer): UnicodeString;
var Bx, Left, Count: Integer; Text: array[0..MAX_PREFIX - 1] of WideChar;
begin
  Count := 0;
  for Left := 2 * MAX_PREFIX downto 1 do
  begin
    if (PC < 0) or (PC >= FCodeLen) then Break;
    Bx := Integer(FCode[PC] shr 8);
    case TRegExpOpCode(FCode[PC] and $FF) of
      RX_SAVE, RX_CLEAR_CAPTURES, RX_REPEAT_ENTER, RX_REPEAT_CHECK, RX_ASSERT_START, RX_ASSERT_END, RX_ASSERT_WORD:
        Inc(PC);
      RX_LOOKAHEAD, RX_LOOKBEHIND: PC := Bx and LOOK_TARGET_MASK;
      RX_JUMP: PC := Bx;
      RX_CHAR:
        begin
          if (Bx > $FFFF) or IsHigh(Bx) or IsLow(Bx) or (Count = MAX_PREFIX) then Break;
          Text[Count] := WideChar(Bx);
          Inc(Count);
          Inc(PC);
        end;
    else Break;
    end;
  end;
  SetString(Result, PWideChar(@Text[0]), Count);
end;

function TRegexMatcher.StartsWith(const Text: UnicodeString; P: Integer): Boolean;
var I: Integer;
begin
  if Length(Text) > FLen - P then Exit(False);
  for I := 1 to Length(Text) do
    if FIn[P + I - 1] <> Text[I] then Exit(False);
  Result := True;
end;

{ Auto-possessive loops (PCRE's term). A greedy loop L: SPLIT exit; body; JUMP L whose body consumes exactly one
  character (one character instruction among saves and resets) never needs to give one back when no
  character its body accepts can start what follows the loop: after k < n iterations, the rest of the pattern
  would have to begin with a character the body consumed, and its first consuming instruction rejects it.
  So the split pushes no frame: it looks at the next character and enters the body or leaves.
  What can follow a loop is what the paths from its exit consume first, through the instructions that consume
  nothing: the code units of every consuming instruction they reach, unless one of them matches, or reaches an
  instruction this does not follow, before consuming. One pass works it out for every instruction those paths
  meet, so loops whose paths join share the work: Tarjan's strongly connected components over the instructions
  that consume nothing, where the instructions of a cycle share one answer and each component's answer joins
  those of the components and instructions it continues at.
  Lazy loops ask the same question of their exit. L: SPLIT_LAZY exit; character; JUMP L tries its exit before each
  character, and where the next code unit is none the exit can start with, that fails: FLoopExits has what Run needs to go
  past those characters in one scan. }
procedure TRegexMatcher.AnalyzeLoops(var TableBytes: Int64);
const
  { an answer: an index into Answers, or one of these }
  FOLLOW_UNKNOWN = -1;    { some path matches, or meets what this does not follow, before consuming }
  FOLLOW_NOTHING = -2;    { every path fails before consuming }
  FOLLOW_CONSUMER = -3;   { FOLLOW_CONSUMER - PC: the consuming instruction at PC }
var
  PC, X, I, Body, K, Ref, Counter, Top, FrameTop, AnswerCount: Integer;
  Op: TRegExpOpCode;
  BodyBits, Follow: TClassBits;
  Ok, Passes: Boolean;
  { per instruction: 0 not reached, its visit number while its component is open, -1 once answered (Low then
    holds the answer) and -2 while its component is being answered }
  Order, Low: array of Integer;
  Pending: array of Integer;              { Tarjan's stack }
  FrameAt: array of Integer;              { the path the search is on, and the next successor of each }
  FrameNext: array of Byte;
  Answers: array of TClassBits;
  ExitCount, LookCount: Integer;
  Looks: array of Integer;                { the lookarounds around PC: twice where each ends, plus one for a lookbehind }
  RunsBackward: Boolean;
  { Enter, Answer and Search change Counter, Top, FrameTop and AnswerCount; no routine here sets one of them to a
    constant and then reads it in a loop around a call that changes it, the shape frostney/fpc-toolchain#84
    miscompiles at -O3 }

  { the instructions that consume nothing and continue: the search walks them }
  function Walked(At: Integer): Boolean;
  begin
    if (At < 0) or (At >= FCodeLen) then Exit(False);
    case TRegExpOpCode(FCode[At] and $FF) of
      RX_SAVE, RX_CLEAR_CAPTURES, RX_REPEAT_ENTER, RX_REPEAT_CHECK, RX_ASSERT_START, RX_ASSERT_END, RX_ASSERT_WORD,
      RX_LOOKAHEAD, RX_LOOKBEHIND, RX_JUMP, RX_SPLIT, RX_SPLIT_LAZY: Result := True;
      RX_CAPTURE_UNDEFINED_JUMP: Result := At + 1 < FCodeLen;
    else Result := False;
    end;
  end;
  function Successors(At: Integer): Integer;
  begin
    case TRegExpOpCode(FCode[At] and $FF) of
      RX_SPLIT, RX_SPLIT_LAZY, RX_CAPTURE_UNDEFINED_JUMP: Result := 2;
    else Result := 1;
    end;
  end;
  function Successor(At, Which: Integer): Integer;
  var Bx: Integer;
  begin
    Bx := Integer(FCode[At] shr 8);
    case TRegExpOpCode(FCode[At] and $FF) of
      RX_LOOKAHEAD, RX_LOOKBEHIND: Result := Bx and LOOK_TARGET_MASK;
      RX_JUMP: Result := Bx;
      RX_SPLIT, RX_SPLIT_LAZY: if Which = 0 then Result := At + 1 else Result := Bx;
      RX_CAPTURE_UNDEFINED_JUMP: if Which = 0 then Result := At + 2 else Result := Integer(FCode[At + 1] shr 8);
    else Result := At + 1;
    end;
  end;
  { the answer for an instruction the search does not walk, or that it has answered }
  function AnswerAt(At: Integer): Integer;
  begin
    if Walked(At) then Exit(Low[At]);
    if (At < 0) or (At >= FCodeLen) then Exit(FOLLOW_UNKNOWN);
    case TRegExpOpCode(FCode[At] and $FF) of
      RX_CHAR, RX_CHAR_CLASS, RX_CHAR_CLASS_NEG, RX_ANY: Result := FOLLOW_CONSUMER - At;
      RX_FAIL: Result := FOLLOW_NOTHING;
    else Result := FOLLOW_UNKNOWN;   { MATCH, BACKREF, STRING_SET }
    end;
  end;
  { adds the code units of an answer that is a consumer or an index into Answers }
  procedure AddBits(Answer: Integer; var Bits: TClassBits);
  var J, Bx: Integer;
  begin
    if Answer >= 0 then
    begin
      for J := 0 to 7 do Bits.Bits[J] := Bits.Bits[J] or Answers[Answer].Bits[J];
      if Answers[Answer].HasHigh then Bits.HasHigh := True;
      Exit;
    end;
    J := FOLLOW_CONSUMER - Answer;
    Bx := Integer(FCode[J] shr 8);
    case TRegExpOpCode(FCode[J] and $FF) of
      RX_CHAR:
        if Cardinal(Bx) <= $FF then Bits.Bits[Bx shr 5] := Bits.Bits[Bx shr 5] or (UInt32(1) shl (Bx and 31))
        else Bits.HasHigh := True;
      RX_CHAR_CLASS:
        begin
          for J := 0 to 7 do Bits.Bits[J] := Bits.Bits[J] or FClassBits[Bx].Bits[J];
          if FClassBits[Bx].HasHigh then Bits.HasHigh := True;
        end;
      RX_CHAR_CLASS_NEG:
        begin
          for J := 0 to 7 do Bits.Bits[J] := Bits.Bits[J] or not FClassBits[Bx].Bits[J];
          Bits.HasHigh := True;
        end;
      RX_ANY:
        begin
          for J := 0 to 7 do Bits.Bits[J] := $FFFFFFFF;
          Bits.HasHigh := True;
        end;
    end;
  end;
  { answers the component whose first instruction is Pending[From] and closes it }
  function SameBits(const A, B: TClassBits): Boolean;
  var J: Integer;
  begin
    if A.HasHigh <> B.HasHigh then Exit(False);
    for J := 0 to 7 do
      if A.Bits[J] <> B.Bits[J] then Exit(False);
    Result := True;
  end;
  procedure Answer(From: Integer);
  var J, W, Member, Single, Each: Integer; Many, Unknown, Found: Boolean; Joined, Other: TClassBits;
  begin
    for J := From to Top - 1 do Order[Pending[J]] := -2;
    Single := FOLLOW_NOTHING;
    Many := False;
    Unknown := False;
    FillChar(Joined, SizeOf(Joined), 0);
    for J := From to Top - 1 do
    begin
      Member := Pending[J];
      for W := 0 to Successors(Member) - 1 do
      begin
        Each := Successor(Member, W);
        if Walked(Each) and (Order[Each] = -2) then Continue;   { inside the component }
        Each := AnswerAt(Each);
        if Each = FOLLOW_UNKNOWN then Unknown := True
        else if (Each <> FOLLOW_NOTHING) and (Each <> Single) then
        begin
          if Single = FOLLOW_NOTHING then Single := Each
          else
          begin
            if not Many then AddBits(Single, Joined);
            Many := True;
            AddBits(Each, Joined);
          end;
        end;
      end;
    end;
    { a join equal to one of its parts is that part: a run of optional items after a loop, each joining its
      character with the same set after it, keeps one answer instead of one per item }
    Found := False;
    if Many and not Unknown then
      for J := From to Top - 1 do
      begin
        Member := Pending[J];
        for W := 0 to Successors(Member) - 1 do
        begin
          Each := Successor(Member, W);
          if Walked(Each) and (Order[Each] = -2) then Continue;
          Each := AnswerAt(Each);
          if Each = FOLLOW_NOTHING then Continue;
          FillChar(Other, SizeOf(Other), 0);
          AddBits(Each, Other);
          if SameBits(Other, Joined) then
          begin
            Single := Each;
            Found := True;
            Break;
          end;
        end;
        if Found then Break;
      end;
    if Unknown then Single := FOLLOW_UNKNOWN
    else if Many and not Found then
    begin
      if AnswerCount >= Length(Answers) then
      begin
        CheckRegExpWorkspace(TableBytes + Int64(FCodeLen) * (4 * SizeOf(Integer) + SizeOf(Byte)) +
          (Int64(Length(Answers)) * 3 + 16) * SizeOf(TClassBits));
        SetLength(Answers, Length(Answers) * 2 + 16);
      end;
      Answers[AnswerCount] := Joined;
      Single := AnswerCount;
      Inc(AnswerCount);
    end;
    for J := From to Top - 1 do
    begin
      Order[Pending[J]] := -1;
      Low[Pending[J]] := Single;
    end;
    Top := From;
  end;
  procedure Enter(At: Integer);
  begin
    Inc(Counter);
    Order[At] := Counter;
    Low[At] := Counter;
    Pending[Top] := At;
    Inc(Top);
    FrameAt[FrameTop] := At;
    FrameNext[FrameTop] := 0;
    Inc(FrameTop);
  end;
  { the answers for every instruction the search walks from Root, which it has not reached yet }
  procedure Search(Root: Integer);
  var At, Next, J: Integer;
  begin
    Enter(Root);
    while FrameTop > 0 do
    begin
      At := FrameAt[FrameTop - 1];
      if FrameNext[FrameTop - 1] < Successors(At) then
      begin
        Next := Successor(At, FrameNext[FrameTop - 1]);
        Inc(FrameNext[FrameTop - 1]);
        if not Walked(Next) then Continue;
        if Order[Next] = 0 then Enter(Next)
        else if (Order[Next] > 0) and (Order[Next] < Low[At]) then Low[At] := Order[Next];
        Continue;
      end;
      Dec(FrameTop);
      if Low[At] = Order[At] then
      begin
        J := Top - 1;
        while Pending[J] <> At do Dec(J);
        Answer(J);
      end
      else if Low[At] < Low[FrameAt[FrameTop - 1]] then
        Low[FrameAt[FrameTop - 1]] := Low[At];
    end;
  end;
  function AcceptsLatin1(Op: TRegExpOpCode; Operand, U: Integer): Boolean;
  begin
    case Op of
      RX_CHAR: Result := U = Operand;
      RX_ANY: Result := (Operand <> 0) or not IsLineTerminator(U);
    else Result := (((FClassBits[Operand].Bits[U shr 5] shr (U and 31)) and 1) <> 0) = (Op = RX_CHAR_CLASS);
    end;
  end;
  { what the paths from X consume first: an answer }
  function AnswerFrom(X: Integer): Integer;
  begin
    if Walked(X) and (Length(Order) = 0) then
    begin
      CheckRegExpWorkspace(TableBytes + Int64(FCodeLen) * (4 * SizeOf(Integer) + SizeOf(Byte)));
      SetLength(Order, FCodeLen);
      SetLength(Low, FCodeLen);
      SetLength(Pending, FCodeLen);
      SetLength(FrameAt, FCodeLen);
      SetLength(FrameNext, FCodeLen);
    end;
    if Walked(X) and (Order[X] = 0) then Search(X);
    Result := AnswerAt(X);
  end;
  { the entry of FLoopExits that Loop takes }
  function KeepExit(const Loop: TLoopExit): Integer;
  begin
    { TableBytes has FLoopExits and its texts from here on, so that every later check of the analysis counts them }
    if ExitCount >= Length(FLoopExits) then
    begin
      CheckRegExpWorkspace(TableBytes + Int64(Length(Order)) * (4 * SizeOf(Integer) + SizeOf(Byte)) +
        Int64(Length(Answers)) * SizeOf(TClassBits) + (Int64(ExitCount) * 2 + 1) * SizeOf(TLoopExit));
      SetLength(FLoopExits, ExitCount * 2 + 1);
      Inc(TableBytes, Int64(ExitCount + 1) * SizeOf(TLoopExit));
    end;
    Inc(TableBytes, Int64(Length(Loop.ExitText)) * SizeOf(WideChar));
    FLoopExits[ExitCount] := Loop;
    Result := ExitCount;
    Inc(ExitCount);
  end;
  { ASet stops at each code unit that the character instruction does not take, and where only the instruction can tell }
  procedure StopAtRejected(var ASet: TScanSet; BodyOp: TRegExpOpCode; BodyOperand: Integer);
  var J: Integer;
  begin
    for J := 0 to $FF do ASet.Has[J] := not AcceptsLatin1(BodyOp, BodyOperand, J);
    ASet.High := shAll;
    if BodyOp = RX_ANY then
    begin
      if BodyOperand <> 0 then ASet.High := shNone else ASet.High := shLineSeparators;
    end
    else if (BodyOp = RX_CHAR_CLASS_NEG) and not FClassBits[BodyOperand].HasHigh then ASet.High := shNone;
  end;
  { the lazy loop whose split is at At, when its body is one character instruction and what its exit starts with is
    known }
  procedure AddLazy(At: Integer);
  var J, ExitPC, ExitAnswer, BodyOperand: Integer; BodyOp: TRegExpOpCode; Loop: TLoopExit;
  begin
    if (At + 2 >= FCodeLen) or (TRegExpOpCode(FCode[At + 2] and $FF) <> RX_JUMP) or
       (Integer(FCode[At + 2] shr 8) <> At) then Exit;
    BodyOp := TRegExpOpCode(FCode[At + 1] and $FF);
    BodyOperand := Integer(FCode[At + 1] shr 8);
    if not (BodyOp in [RX_CHAR, RX_CHAR_CLASS, RX_CHAR_CLASS_NEG, RX_ANY]) then Exit;
    ExitPC := Integer(FCode[At] shr 8);
    ExitAnswer := AnswerFrom(ExitPC);
    if ExitAnswer = FOLLOW_UNKNOWN then Exit;
    Loop := Default(TLoopExit);
    if ExitAnswer <> FOLLOW_NOTHING then AddBits(ExitAnswer, Loop.Exits);
    { the scan stops at a code unit the exit can start with or the loop's own character rejects }
    StopAtRejected(Loop.Stop, BodyOp, BodyOperand);
    for J := 0 to $FF do
      if ((Loop.Exits.Bits[J shr 5] shr (J and 31)) and 1) <> 0 then Loop.Stop.Has[J] := True;
    if Loop.Exits.HasHigh then Loop.Stop.High := shAll;
    ListScanValues(Loop.Stop);
    Loop.ExitText := TextFrom(ExitPC);
    FPossBody[At] := KeepExit(Loop);
  end;
  { the greedy loop whose split is at At, over one character instruction that can take a character of Follow, which is
    what its exit starts with: where a run gives characters back, it goes to the next one of those. The entry after the
    loop's own has the scan over the run }
  procedure AddGivingBack(At: Integer; const Follow: TClassBits);
  var J: Integer; Loop: TLoopExit;
  begin
    Loop := Default(TLoopExit);
    Loop.Exits := Follow;
    for J := 0 to $FF do Loop.Stop.Has[J] := ((Follow.Bits[J shr 5] shr (J and 31)) and 1) <> 0;
    if Follow.HasHigh then Loop.Stop.High := shAll else Loop.Stop.High := shNone;
    ListScanValues(Loop.Stop);
    Loop.ExitText := TextFrom(Integer(FCode[At] shr 8));
    FPossBody[At] := GIVES_BACK - KeepExit(Loop);
    Loop := Default(TLoopExit);
    StopAtRejected(Loop.Stop, TRegExpOpCode(FCode[At + 1] and $FF), Integer(FCode[At + 1] shr 8));
    ListScanValues(Loop.Stop);
    KeepExit(Loop);
  end;
begin
  SetLength(FPossBody, FCodeLen + 1);
  for PC := 0 to FCodeLen do FPossBody[PC] := -1;
  ExitCount := 0;
  LookCount := 0;
  Counter := 0;
  Top := 0;
  FrameTop := 0;
  AnswerCount := 0;
  for PC := 0 to FCodeLen - 1 do
  begin
    { a loop right inside a lookbehind runs backward, where nothing scans }
    while (LookCount > 0) and (PC >= Looks[LookCount - 1] shr 1) do Dec(LookCount);
    Op := TRegExpOpCode(FCode[PC] and $FF);
    if Op in [RX_LOOKAHEAD, RX_LOOKBEHIND] then
    begin
      if LookCount >= Length(Looks) then SetLength(Looks, LookCount * 2 + 4);
      Looks[LookCount] := (Integer(FCode[PC] shr 8) and LOOK_TARGET_MASK) * 2 + Ord(Op = RX_LOOKBEHIND);
      Inc(LookCount);
      Continue;
    end;
    RunsBackward := (LookCount > 0) and Odd(Looks[LookCount - 1]);
    if (Op = RX_SPLIT_LAZY) and not RunsBackward then AddLazy(PC);
    if TRegExpOpCode(FCode[PC] and $FF) <> RX_SPLIT then Continue;
    X := Integer(FCode[PC] shr 8);
    if (X <= PC + 2) or (X > FCodeLen) then Continue;
    if (TRegExpOpCode(FCode[X - 1] and $FF) <> RX_JUMP) or (Integer(FCode[X - 1] shr 8) <> PC) then Continue;
    Body := -1;
    Ok := True;
    for I := PC + 1 to X - 2 do
    begin
      Op := TRegExpOpCode(FCode[I] and $FF);
      if Op in [RX_SAVE, RX_CLEAR_CAPTURES, RX_REPEAT_ENTER, RX_REPEAT_CHECK] then Continue;
      if (Op in [RX_CHAR, RX_CHAR_CLASS, RX_CHAR_CLASS_NEG, RX_ANY]) and (Body < 0) then begin Body := I; Continue; end;
      Ok := False;
      Break;
    end;
    if not Ok or (Body < 0) then Continue;
    FillChar(BodyBits, SizeOf(BodyBits), 0);
    AddBits(FOLLOW_CONSUMER - Body, BodyBits);
    Ref := AnswerFrom(X);
    if Ref = FOLLOW_UNKNOWN then Continue;
    FillChar(Follow, SizeOf(Follow), 0);
    if Ref <> FOLLOW_NOTHING then AddBits(Ref, Follow);
    Ok := not (BodyBits.HasHigh and Follow.HasHigh);
    Passes := False;
    for K := 0 to 7 do
    begin
      if (BodyBits.Bits[K] and Follow.Bits[K]) <> 0 then Ok := False;
      if (BodyBits.Bits[K] and not Follow.Bits[K]) <> 0 then Passes := True;
    end;
    if Ok then FPossBody[PC] := Body
    else if Passes and FSimpleLoop[PC] and not RunsBackward then AddGivingBack(PC, Follow);
  end;
  Dec(TableBytes, Int64(Length(FLoopExits) - ExitCount) * SizeOf(TLoopExit));
  SetLength(FLoopExits, ExitCount);
end;

{ the first position at or after P where an attempt can succeed; FLen + 1 when there is none, or when the thread's
  Interrupt stopped the search on the way there (FErr) }
function TRegexMatcher.Candidate(P: Integer): Integer;
var Near, Last: Integer; U: Cardinal; Head, Mask: UInt64; Possible: Boolean;
begin
  if FAnchor = 2 then Exit(ScanToCandidate(P));
  if not FFirstOn then Exit(P);
  { often one of the next positions can start a match, sooner than a scan pays off }
  Near := P + NEAR_UNITS;
  if FPrefixMask <> 0 then
  begin
    { an attempt costs much more than to compare the prefix }
    Head := FPrefixHead;
    Mask := FPrefixMask;
    Last := FLen - HEAD_UNITS;
    while P <= Last do
    begin
      if (UnitsAt(FIn + P) and Mask = Head) and
         ((Length(FPrefix) <= HEAD_UNITS) or StartsWith(FPrefix, P)) then Exit(P);
      Inc(P);
      if P = Near then Exit(ScanToCandidate(P));
    end;
    { the last positions, where fewer than four code units are left }
    while P + Length(FPrefix) <= FLen do
    begin
      if StartsWith(FPrefix, P) then Exit(P);
      Inc(P);
    end;
    Exit(FLen + 1);
  end;
  while P < FLen do
  begin
    U := Ord(FIn[P]);
    if U > $FF then Possible := FFirstHigh else Possible := FFirstScan.Has[U];
    if Possible and ((FPrefix = '') or (FIn[P] = FPrefix[1])) then Exit(P);
    Inc(P);
    if P = Near then Exit(ScanToCandidate(P));
  end;
  Result := FLen + 1;
end;

{ the last position from P down to Low where ALoop's exit can begin; Low - 1 when there is none, or when the thread's
  Interrupt stopped the scan (FErr). It looks at that every SCAN_POLL_UNITS code units. FBackSteps: the steps it counts,
  one where the exit's text is compared and does not stand, and one per 16 of the other code units that it goes back. So
  no character counts more than the one step that going back to it counts }
function TRegexMatcher.LastExit(const ALoop: TLoopExit; P, Low: Integer): Integer;
var From, Limit, Same, Count, Compared, Inside: Integer;
begin
  From := P;
  Compared := 0;
  Inside := 0;
  Count := Length(ALoop.ExitText);
  Limit := Max(Low, P - SCAN_POLL_UNITS);
  while True do
  begin
    P := ScanBackFor(FIn, P, Limit, ALoop.Stop);
    if P >= Limit then
    begin
      { no character begins inside a surrogate pair }
      if FUnicode and (P > Low) and IsLow(Ord(FIn[P])) and IsHigh(Ord(FIn[P - 1])) then Inc(Inside)
      else
      begin
        Same := 0;
        while (Same < Count) and (P + Same < FLen) and (FIn[P + Same] = ALoop.ExitText[Same + 1]) do Inc(Same);
        if Same = Count then Break;
        Inc(Compared);
      end;
      Dec(P);
      if P >= Limit then Continue;
    end;
    { P is Limit - 1 }
    if Limit <= Low then Break;
    if InterruptPending then
    begin
      FErr := 5;
      P := Low - 1;
      Break;
    end;
    Limit := Max(Low, Limit - SCAN_POLL_UNITS);
  end;
  FBackSteps := Compared + (From - P - Compared - Inside) shr SCAN_STEP_SHIFT;
  Result := P;
end;

{ Candidate's scan. It looks at the thread's Interrupt every SCAN_POLL_UNITS code units }
function TRegexMatcher.ScanToCandidate(P: Integer): Integer;
var Limit: Integer; U: Cardinal; Possible: Boolean;
begin
  Limit := Min(FLen, P + SCAN_POLL_UNITS);
  while True do
  begin
    if FAnchor = 2 then
    begin
      { a line starts at 0 and after each line terminator }
      if P > 0 then P := ScanForLineEnd(FIn, P - 1, Limit) + 1;
      if P <= Limit then
      begin
        if not FFirstOn then Exit(P);
        if P < FLen then
        begin
          U := Ord(FIn[P]);
          if U > $FF then Possible := FFirstHigh else Possible := FFirstScan.Has[U];
          if Possible and ((FPrefix = '') or StartsWith(FPrefix, P)) then Exit(P);
        end;
        Inc(P);
        Continue;
      end;
    end
    else
    begin
      if Length(FPrefix) >= 2 then P := ScanForPair(FIn, P, Limit, FLen, FPrefix)
      else P := ScanFor(FIn, P, Limit, FFirstScan);
      if P < Limit then
      begin
        if (Length(FPrefix) <= 2) or StartsWith(FPrefix, P) then Exit(P);
        Inc(P);
        Continue;
      end;
    end;
    if Limit >= FLen then Exit(FLen + 1);
    if InterruptPending then
    begin
      FErr := 5;
      Exit(FLen + 1);
    end;
    Limit := Min(FLen, Limit + SCAN_POLL_UNITS);
  end;
end;

function TRegexMatcher.CaptureCount: Integer; begin Result := FProg.CaptureCount; end;
function TRegexMatcher.HasNamedGroups: Boolean; begin Result := Length(FProg.NamedGroups) > 0; end;
function TRegexMatcher.NamedGroups: TGocciaRegExpNamedGroups; begin Result := FProg.NamedGroups; end;

function TRegexMatcher.TryGetGroup(G: Integer; out St, En: Integer): Boolean;
begin
  if G = 0 then
  begin
    St := FMatchIndex;
    En := FMatchEnd;
  end
  else if FEmpty or (G * 2 + 1 >= FSlotCount) then
  begin
    St := -1;
    En := -1;
  end
  else
  begin
    St := FSlots[G * 2];
    En := FSlots[G * 2 + 1];
  end;
  Result := (St >= 0) and (En >= St) and (En <= FLen);
end;

{ Match attempts from StartPos at StartPC with Goccia's RunVM semantics. Scan: after a failed attempt, try
  the next candidate start position (top level only). Slots: SlotCount capture slots.
  One loop, no nested procedures: a failed instruction jumps to LFail, which records the failure in the memo
  and pops the next backtrack frame (LPop). The push sequence is written out at each site. }
function TRegexMatcher.Run(Depth: Integer; Slots: PInteger; StartPos, StartPC: Integer; EndPos: PInteger;
  Backward, Scan: Boolean): Boolean;
label LAttempt, LFail, LPop;
var
  C, NC: PDepthCtx;
  Code: PUInt32;
  CodeLen, Len, SlotCount, PC, InputPos, Bx, W, Top, Entries, RepeatDepth, Cap, RepCap, H, RD, J, K, Stride,
    ScanPos, RunStart, Iterations, BodyBx, RefStart, RefEnd, RefPos, ComparePos, RefW, InW, FirstIndex,
    FirstEnd, RangeEnd, SeqEnd, LookEnd, GiveBack: Integer;
  Inp: PWideChar;
  Uni, UseBits, NoMemo, Matched, Negated, BrICase, BrUni, RangeMatches, BeforeIsWord, AfterIsWord: Boolean;
  Instr: UInt32;
  Op, BodyOp: TRegExpOpCode;
  CP, RefCP, InputCP: Cardinal;
  StepCount, StepLimit, NextPoll: Int64;
  Stk, Rep: PInteger;
begin
  Result := False;
  C := Ctx(Depth);
  UseBits := FUseBits;
  Stride := FStride;
  NoMemo := FProg.HasBackreferences;
  Code := FCode;
  CodeLen := FCodeLen;
  Inp := FIn;
  Len := FLen;
  Uni := FUnicode;
  SlotCount := FSlotCount;
  StepLimit := FStepLimit;
  Stk := @C^.Stack[0];
  Cap := Length(C^.Stack);
  Rep := @C^.Rep[0];
  RepCap := Length(C^.Rep);
  if UseBits and (Length(C^.Bits) < ((CodeLen + 1) * Stride + 63) shr 6) then
  begin
    ChargeMatchGrowth(C^.Charge^, Length(C^.Bits), ((CodeLen + 1) * Stride + 63) shr 6 + 64, SizeOf(UInt64));
    BitsReset(C);
    C^.Bits := nil;
    SetLength(C^.Bits, ((CodeLen + 1) * Stride + 63) shr 6 + 64);
    FillChar(C^.Bits[0], Length(C^.Bits) * SizeOf(UInt64), 0);
  end;
  ScanPos := StartPos;
  StepCount := 0;
  NextPoll := FPollLeft;

LAttempt:
  if Scan then
  begin
    FillChar(Slots^, SlotCount * SizeOf(Integer), $FF);
    Dec(NextPoll, SlotCount shr 2);
  end;
  PC := StartPC;
  InputPos := ScanPos;
  Top := 0;
  Entries := 0;
  RepeatDepth := 0;
  { the step limit counts per attempt; the countdown to the next look goes on from the attempt before. Each write of
    all the capture slots (an attempt's clearing above, a choice point's save and restore, a lookaround's copy in and
    out) brings the look closer by a step per four slots, so that a pattern of thousands of groups looks as often as
    one of a few }
  Dec(NextPoll, StepCount);
  StepCount := 0;
  if UseBits then BitsReset(C) else MemoReset(C);

  while True do
  begin
    if PC >= CodeLen then begin FPollLeft := NextPoll - StepCount; Exit(False); end;
    Inc(StepCount);
    if StepCount > StepLimit then begin FErr := 1; Exit(False); end;
    { the run's deadline (or a host abort) interrupts a long match: Interrupted }
    if StepCount >= NextPoll then
    begin
      NextPoll := StepCount + REGEX_POLL_STEPS;
      if InterruptPending then begin FErr := 5; Exit(False); end;
    end;
    Instr := Code[PC];
    Op := TRegExpOpCode(Instr and $FF);
    Bx := Integer(Instr shr 8);
    case Op of
      RX_CHAR, RX_CHAR_CLASS, RX_CHAR_CLASS_NEG, RX_ANY:
        begin
          if Backward then
          begin
            if not ReadCPBefore(Inp, InputPos, Uni, CP, W) then goto LFail;
          end
          else if not ReadCP(Inp, Len, InputPos, Uni, CP, W) then goto LFail;
          case Op of
            RX_CHAR: Matched := CP = Cardinal(Bx);
            RX_CHAR_CLASS: Matched := InClass(FClassBits[Bx], FProg.CharClasses[Bx], CP);
            RX_CHAR_CLASS_NEG: Matched := not InClass(FClassBits[Bx], FProg.CharClasses[Bx], CP);
          else Matched := (Bx <> 0) or not IsLineTerminator(CP);
          end;
          if not Matched then goto LFail;
          if Backward then Dec(InputPos, W) else Inc(InputPos, W);
          Inc(PC);
        end;

      RX_SPLIT:
        begin
          GiveBack := FPossBody[PC];
          if (GiveBack >= 0) and not Backward then
          begin
            { possessive: no frame; the next character decides between the body and the exit }
            K := GiveBack;
            BodyOp := TRegExpOpCode(Code[K] and $FF);
            BodyBx := Integer(Code[K] shr 8);
            if FSimpleLoop[PC] then
            begin
              { the whole run at once }
              Iterations := 0;
              while ReadCP(Inp, Len, InputPos, Uni, CP, W) do
              begin
                case BodyOp of
                  RX_CHAR: Matched := CP = Cardinal(BodyBx);
                  RX_CHAR_CLASS: Matched := InClass(FClassBits[BodyBx], FProg.CharClasses[BodyBx], CP);
                  RX_CHAR_CLASS_NEG: Matched := not InClass(FClassBits[BodyBx], FProg.CharClasses[BodyBx], CP);
                else Matched := (BodyBx <> 0) or not IsLineTerminator(CP);
                end;
                if not Matched then Break;
                Inc(InputPos, W);
                Inc(Iterations);
              end;
              Inc(StepCount, 3 * Int64(Iterations));
              if StepCount > StepLimit then begin FErr := 1; Exit(False); end;
              PC := Bx;
              Continue;
            end;
            Matched := ReadCP(Inp, Len, InputPos, Uni, CP, W);
            if Matched then
              case BodyOp of
                RX_CHAR: Matched := CP = Cardinal(BodyBx);
                RX_CHAR_CLASS: Matched := InClass(FClassBits[BodyBx], FProg.CharClasses[BodyBx], CP);
                RX_CHAR_CLASS_NEG: Matched := not InClass(FClassBits[BodyBx], FProg.CharClasses[BodyBx], CP);
              else Matched := (BodyBx <> 0) or not IsLineTerminator(CP);
              end;
            if Matched then Inc(PC) else PC := Bx;
            Continue;
          end;
          if FSimpleLoop[PC] and not Backward and ((Len - InputPos) >= SIMPLE_GREEDY_LOOP_MIN_REMAINING) then
          begin
            { a loop whose body is one character instruction consumes its whole run in one step; one frame
              stands for every shorter count }
            BodyOp := TRegExpOpCode(Code[PC + 1] and $FF);
            BodyBx := Integer(Code[PC + 1] shr 8);
            RunStart := InputPos;
            Iterations := 0;
            if GiveBack <= GIVES_BACK then
            begin
              InputPos := ScanFor(Inp, InputPos, Len, FLoopExits[GIVES_BACK - GiveBack + 1].Stop);
              Inc(StepCount, (InputPos - RunStart) shr SCAN_STEP_SHIFT);
            end;
            while ReadCP(Inp, Len, InputPos, Uni, CP, W) do
            begin
              case BodyOp of
                RX_CHAR: Matched := CP = Cardinal(BodyBx);
                RX_CHAR_CLASS: Matched := InClass(FClassBits[BodyBx], FProg.CharClasses[BodyBx], CP);
                RX_CHAR_CLASS_NEG: Matched := not InClass(FClassBits[BodyBx], FProg.CharClasses[BodyBx], CP);
              else Matched := (BodyBx <> 0) or not IsLineTerminator(CP);
              end;
              if not Matched then Break;
              Inc(InputPos, W);
              Inc(Iterations);
            end;
            if not FSimpleTail[Bx] then
            begin
              { going back to a character counts at most a step where the run knows where to, so taking it counts one
                less }
              Inc(StepCount, (3 - Ord(GiveBack <= GIVES_BACK)) * Int64(Iterations));
              if StepCount > StepLimit then begin FErr := 1; Exit(False); end;
              if GiveBack <= GIVES_BACK then
              begin
                { the exit begins at the last character of the run, or right after it, that it can start with }
                K := GIVES_BACK - GiveBack;
                if InputPos < Len then J := LastExit(FLoopExits[K], InputPos, RunStart)
                else J := LastExit(FLoopExits[K], InputPos - 1, RunStart);
                if FErr <> 0 then Exit(False);
                { the split's own step stands for the first place }
                Inc(StepCount, Max(FBackSteps - 1, 0));
                if StepCount > StepLimit then begin FErr := 1; Exit(False); end;
                InputPos := J;
                if J < RunStart then
                begin
                  InputPos := RunStart;
                  goto LFail;
                end;
              end;
              if InputPos > RunStart then
              begin
                if Entries >= BACKTRACK_CAP then begin FErr := 2; Exit(False); end;
                K := Top + SlotCount + RepeatDepth + 4;
                if K > Cap then begin GrowStack(C, K); Stk := @C^.Stack[0]; Cap := Length(C^.Stack); end;
                for J := 0 to SlotCount - 1 do Stk[Top + J] := Slots[J];
                Inc(Top, SlotCount);
                Dec(NextPoll, SlotCount shr 2);
                for J := 0 to RepeatDepth - 1 do Stk[Top + J] := Rep[J];
                Inc(Top, RepeatDepth);
                Stk[Top] := RepeatDepth;
                Stk[Top + 1] := RunStart;
                Stk[Top + 2] := InputPos - WidthBefore(Inp, InputPos, RunStart, Uni);
                { below zero is a run, which goes on at Bx, or at the split itself when it knows where to give back }
                if GiveBack <= GIVES_BACK then Stk[Top + 3] := -(CodeLen + PC) - 1 else Stk[Top + 3] := -Bx - 1;
                Inc(Top, 4);
                Inc(Entries);
              end;
            end;
            PC := Bx;
            if SeenAt(C, UseBits, Stride, PC, InputPos) then goto LPop;
            Continue;
          end;
          if not SeenAt(C, UseBits, Stride, Bx, InputPos) then
          begin
            if Entries >= BACKTRACK_CAP then begin FErr := 2; Exit(False); end;
            K := Top + SlotCount + RepeatDepth + 4;
            if K > Cap then begin GrowStack(C, K); Stk := @C^.Stack[0]; Cap := Length(C^.Stack); end;
            for J := 0 to SlotCount - 1 do Stk[Top + J] := Slots[J];
            Inc(Top, SlotCount);
            Dec(NextPoll, SlotCount shr 2);
            for J := 0 to RepeatDepth - 1 do Stk[Top + J] := Rep[J];
            Inc(Top, RepeatDepth);
            Stk[Top] := RepeatDepth;
            Stk[Top + 1] := 0;
            Stk[Top + 2] := InputPos;
            Stk[Top + 3] := Bx;
            Inc(Top, 4);
            Inc(Entries);
          end;
          Inc(PC);
        end;

      RX_SPLIT_LAZY:
        begin
          K := FPossBody[PC];
          if (K >= 0) and not Backward then
          begin
            { the characters that the loop takes and its exit cannot start with, at once and without a frame. A long run
              stops at the next look at the Interrupt and comes back here }
            RunStart := InputPos;
            RangeEnd := Len;
            Iterations := Integer(Max(NextPoll - StepCount, 0)) shl SCAN_STEP_SHIFT;
            if Iterations < Len - InputPos then RangeEnd := InputPos + Iterations + 1;
            InputPos := ScanFor(Inp, InputPos, RangeEnd, FLoopExits[K].Stop);
            Inc(StepCount, (InputPos - RunStart) shr SCAN_STEP_SHIFT);
            if StepCount > StepLimit then begin FErr := 1; Exit(False); end;
            if InputPos >= RangeEnd then
            begin
              if InputPos < Len then Continue;
              { nothing is left for the loop or its exit }
              Inc(PC);
              goto LFail;
            end;
            CP := Ord(Inp[InputPos]);
            if CP <= $FF then Matched := ((FLoopExits[K].Exits.Bits[CP shr 5] shr (CP and 31)) and 1) <> 0
            else Matched := FLoopExits[K].Exits.HasHigh;
            if not Matched or ((FLoopExits[K].ExitText <> '') and not StartsWith(FLoopExits[K].ExitText, InputPos)) then
            begin
              { the exit fails here: the loop's own character decides }
              Inc(PC);
              Continue;
            end;
          end;
          if not SeenAt(C, UseBits, Stride, PC + 1, InputPos) then
          begin
            if Entries >= BACKTRACK_CAP then begin FErr := 2; Exit(False); end;
            K := Top + SlotCount + RepeatDepth + 4;
            if K > Cap then begin GrowStack(C, K); Stk := @C^.Stack[0]; Cap := Length(C^.Stack); end;
            for J := 0 to SlotCount - 1 do Stk[Top + J] := Slots[J];
            Inc(Top, SlotCount);
            Dec(NextPoll, SlotCount shr 2);
            for J := 0 to RepeatDepth - 1 do Stk[Top + J] := Rep[J];
            Inc(Top, RepeatDepth);
            Stk[Top] := RepeatDepth;
            Stk[Top + 1] := 0;
            Stk[Top + 2] := InputPos;
            Stk[Top + 3] := PC + 1;
            Inc(Top, 4);
            Inc(Entries);
          end;
          PC := Bx;
        end;

      RX_JUMP:
        begin
          if (Bx >= 0) and (Bx < CodeLen) and (TRegExpOpCode(Code[Bx] and $FF) = RX_SPLIT) and (FPossBody[Bx] < 0) and (Top > 0) and
             (Stk[Top - 1] = Integer(Code[Bx] shr 8)) and (Stk[Top - 2] = InputPos) then
          begin
            { back at a loop's split with no progress: take its exit with the state the entry saved }
            PC := Integer(Code[Bx] shr 8);
            RD := Stk[Top - 4];
            for J := 0 to SlotCount - 1 do Slots[J] := Stk[Top - 4 - RD - SlotCount + J];
            Dec(NextPoll, SlotCount shr 2);
            RepeatDepth := RD;
            Top := Top - 4 - RD - SlotCount;
            Dec(Entries);
            Continue;
          end;
          PC := Bx;
        end;

      RX_SAVE:
        begin
          if Bx < SlotCount then Slots[Bx] := InputPos;
          Inc(PC);
        end;

      RX_CLEAR_CAPTURES:
        begin
          RefStart := Bx shr CLEAR_CAPTURE_COUNT_BITS;
          RefEnd := RefStart + (Bx and CLEAR_CAPTURE_COUNT_MASK) - 1;
          for RefPos := RefStart to RefEnd do
          begin
            if RefPos * 2 < SlotCount then Slots[RefPos * 2] := -1;
            if RefPos * 2 + 1 < SlotCount then Slots[RefPos * 2 + 1] := -1;
          end;
          Inc(PC);
        end;

      RX_REPEAT_ENTER:
        begin
          if RepeatDepth >= RepCap then begin GrowRep(C, RepeatDepth + 1); Rep := @C^.Rep[0]; RepCap := Length(C^.Rep); end;
          Rep[RepeatDepth] := InputPos;
          Inc(RepeatDepth);
          Inc(PC);
        end;

      RX_REPEAT_CHECK:
        begin
          if RepeatDepth <= 0 then begin FErr := 4; Exit(False); end;
          Dec(RepeatDepth);
          if Rep[RepeatDepth] = InputPos then goto LFail;
          Inc(PC);
        end;

      RX_CAPTURE_UNDEFINED_JUMP:
        begin
          if PC + 1 >= CodeLen then begin FErr := 4; Exit(False); end;
          RefStart := -1;
          RefEnd := -1;
          if Bx * 2 < SlotCount then RefStart := Slots[Bx * 2];
          if Bx * 2 + 1 < SlotCount then RefEnd := Slots[Bx * 2 + 1];
          if (RefStart < 0) or (RefEnd < 0) or (RefStart > RefEnd) then PC := Integer(Code[PC + 1] shr 8)
          else Inc(PC, 2);
        end;

      RX_STRING_SET:
        begin
          if Backward or (Bx < 0) or (Bx > High(FProg.StringSets)) then goto LFail;
          FirstIndex := -1;
          FirstEnd := -1;
          for K := 0 to High(FProg.StringSets[Bx].Strings) do
            if MatchSeq(Inp, Len, InputPos, Uni, FProg.StringSets[Bx].IgnoreCase, FProg.StringSets[Bx].Strings[K], SeqEnd) then
            begin
              FirstIndex := K;
              FirstEnd := SeqEnd;
              Break;
            end;
          RangeMatches := False;
          RangeEnd := -1;
          K := FProg.StringSets[Bx].CharClassIndex;
          if ReadCP(Inp, Len, InputPos, Uni, CP, W) and (K >= 0) and (K <= High(FProg.CharClasses)) and
             InClass(FClassBits[K], FProg.CharClasses[K], CP) then
          begin
            RangeMatches := True;
            RangeEnd := InputPos + W;
          end;
          if FirstIndex < 0 then
          begin
            if not RangeMatches then goto LFail;
            InputPos := RangeEnd;
            Inc(PC);
            Continue;
          end;
          { the other ways to match, as frames, longest-preference order as Goccia's VM }
          for K := High(FProg.StringSets[Bx].Strings) + 1 downto FirstIndex + 1 do
          begin
            if K = High(FProg.StringSets[Bx].Strings) + 1 then
            begin
              if not RangeMatches then Continue;
              SeqEnd := RangeEnd;
            end
            else if not MatchSeq(Inp, Len, InputPos, Uni, FProg.StringSets[Bx].IgnoreCase, FProg.StringSets[Bx].Strings[K], SeqEnd) then Continue;
            if SeenAt(C, UseBits, Stride, PC + 1, SeqEnd) then Continue;
            if Entries >= BACKTRACK_CAP then begin FErr := 2; Exit(False); end;
            H := Top + SlotCount + RepeatDepth + 4;
            if H > Cap then begin GrowStack(C, H); Stk := @C^.Stack[0]; Cap := Length(C^.Stack); end;
            for J := 0 to SlotCount - 1 do Stk[Top + J] := Slots[J];
            Inc(Top, SlotCount);
            Dec(NextPoll, SlotCount shr 2);
            for J := 0 to RepeatDepth - 1 do Stk[Top + J] := Rep[J];
            Inc(Top, RepeatDepth);
            Stk[Top] := RepeatDepth;
            Stk[Top + 1] := 0;
            Stk[Top + 2] := SeqEnd;
            Stk[Top + 3] := PC + 1;
            Inc(Top, 4);
            Inc(Entries);
          end;
          InputPos := FirstEnd;
          Inc(PC);
        end;

      RX_BACKREF:
        begin
          Negated := (Bx and BACKREF_STRICT_FLAG) <> 0;
          BrICase := (Bx and BACKREF_ICASE_FLAG) <> 0;
          BrUni := (Bx and BACKREF_UNICODE_FLAG) <> 0;
          K := Bx and BACKREF_INDEX_MASK;
          RefStart := -1;
          RefEnd := -1;
          if K * 2 < SlotCount then RefStart := Slots[K * 2];
          if K * 2 + 1 < SlotCount then RefEnd := Slots[K * 2 + 1];
          if (RefStart < 0) or (RefEnd < 0) or (RefStart > RefEnd) then
          begin
            if Negated then goto LFail;
            Inc(PC);
            Continue;
          end;
          ComparePos := InputPos;
          if Backward then
          begin
            ComparePos := InputPos - (RefEnd - RefStart);
            { with u or v the input is a list of code points (ES2026 §22.2.7.2 RegExpBuiltinExec), and a back
              reference matched backwards starts len characters before the current one (ES2026 §22.2.2.7.2
              BackreferenceMatcher): it never starts inside a surrogate pair, so an unpaired surrogate the group
              took is never compared with the half of a pair }
            if (ComparePos < 0) or (Uni and (ComparePos > 0) and (ComparePos < Len) and
               IsLow(Ord(Inp[ComparePos])) and IsHigh(Ord(Inp[ComparePos - 1]))) then goto LFail;
          end;
          RefPos := RefStart;
          Matched := True;
          while RefPos < RefEnd do
          begin
            if not ReadCP(Inp, Len, RefPos, BrUni, RefCP, RefW) or not ReadCP(Inp, Len, ComparePos, BrUni, InputCP, InW) then
            begin
              Matched := False;
              Break;
            end;
            if RefCP <> InputCP then
            begin
              if BrICase then
              begin
                RefCP := RegExpCanonicalizeCodePoint(RefCP, BrUni, True);
                InputCP := RegExpCanonicalizeCodePoint(InputCP, BrUni, True);
              end;
              if RefCP <> InputCP then
              begin
                Matched := False;
                Break;
              end;
            end;
            Inc(RefPos, RefW);
            Inc(ComparePos, InW);
          end;
          { one step compares the whole group, which can be the whole input: the next look at the Interrupt comes
            sooner by 3 steps a code unit, as a simple loop's run counts them, and the step limit stays as it was }
          Dec(NextPoll, 3 * Int64(RefPos - RefStart));
          if not Matched then goto LFail;
          if Backward then InputPos := InputPos - (RefEnd - RefStart) else InputPos := ComparePos;
          Inc(PC);
        end;

      RX_ASSERT_START:
        begin
          if InputPos > 0 then
            if (Bx = 0) or not ReadCPBefore(Inp, InputPos, Uni, CP, W) or not IsLineTerminator(CP) then goto LFail;
          Inc(PC);
        end;

      RX_ASSERT_END:
        begin
          if Bx <> 0 then
          begin
            if ReadCP(Inp, Len, InputPos, Uni, CP, W) and not IsLineTerminator(CP) then goto LFail;
          end
          else if InputPos < Len then goto LFail;
          Inc(PC);
        end;

      RX_ASSERT_WORD:
        begin
          Negated := (Bx and WORD_ASSERT_NEGATED_FLAG) <> 0;
          BrICase := (Bx and WORD_ASSERT_ICASE_FLAG) <> 0;
          BeforeIsWord := ReadCPBefore(Inp, InputPos, Uni, CP, W) and IsWordChar(CP, Uni, BrICase);
          AfterIsWord := ReadCP(Inp, Len, InputPos, Uni, CP, W) and IsWordChar(CP, Uni, BrICase);
          if (Negated and (BeforeIsWord <> AfterIsWord)) or (not Negated and (BeforeIsWord = AfterIsWord)) then goto LFail;
          Inc(PC);
        end;

      RX_LOOKAHEAD, RX_LOOKBEHIND:
        begin
          Negated := (Bx and LOOK_NEGATED_FLAG) <> 0;
          LookEnd := Bx and LOOK_TARGET_MASK;
          if FSimpleLook[PC] then
          begin
            { (?=x), (?!\d), (?<=[a-z]): one character test, no captures, no recursion }
            BodyOp := TRegExpOpCode(Code[PC + 1] and $FF);
            BodyBx := Integer(Code[PC + 1] shr 8);
            if Op = RX_LOOKAHEAD then Matched := ReadCP(Inp, Len, InputPos, Uni, CP, W)
            else Matched := ReadCPBefore(Inp, InputPos, Uni, CP, W);
            if Matched then
              case BodyOp of
                RX_CHAR: Matched := CP = Cardinal(BodyBx);
                RX_CHAR_CLASS: Matched := InClass(FClassBits[BodyBx], FProg.CharClasses[BodyBx], CP);
                RX_CHAR_CLASS_NEG: Matched := not InClass(FClassBits[BodyBx], FProg.CharClasses[BodyBx], CP);
              else Matched := (BodyBx <> 0) or not IsLineTerminator(CP);
              end;
            if Negated = Matched then goto LFail;
            PC := LookEnd;
            Continue;
          end;
          NC := Ctx(Depth + 1);
          if Length(NC^.Slots) < SlotCount then
          begin
            ChargeMatchGrowth(NC^.Charge^, Length(NC^.Slots), SlotCount, SizeOf(Integer));
            SetLength(NC^.Slots, SlotCount);
          end;
          for J := 0 to SlotCount - 1 do NC^.Slots[J] := Slots[J];
          Dec(NextPoll, SlotCount shr 2);
          if (Depth >= NESTING_UNCHECKED_DEPTH) and NativeStackNearlyExhausted(Depth + 1) then begin FErr := 3; Exit(False); end;
          { the lookaround goes on with this run's countdown, and this run with what the lookaround left of it, so a
            lookaround inside a lookaround counts its steps too }
          FPollLeft := NextPoll - StepCount;
          Matched := Run(Depth + 1, @NC^.Slots[0], InputPos, PC + 1, nil, Op = RX_LOOKBEHIND, False);
          if FErr <> 0 then Exit(False);
          NextPoll := StepCount + FPollLeft;
          if Negated = Matched then goto LFail;
          if not Negated then
          begin
            for J := 0 to SlotCount - 1 do Slots[J] := NC^.Slots[J];
            Dec(NextPoll, SlotCount shr 2);
          end;
          PC := LookEnd;
        end;

      RX_MATCH:
        begin
          if EndPos <> nil then EndPos^ := InputPos;
          FPollLeft := NextPoll - StepCount;
          Exit(True);
        end;

      RX_FAIL:
        goto LFail;
    else
      begin FErr := 4; Exit(False); end;
    end;
    Continue;

  LFail:
    if (Top > 0) and not NoMemo then
      if UseBits then BitsAdd(C, PC * Stride + InputPos) else MemoAdd(C, PC, InputPos);
  LPop:
    if Top = 0 then
    begin
      if not Scan then begin FPollLeft := NextPoll - StepCount; Exit(False); end;
      { the next start position }
      if ScanPos >= FLastStart then begin FPollLeft := NextPoll - StepCount; Exit(False); end;
      if Uni and IsHigh(Ord(Inp[ScanPos])) and (ScanPos + 1 < Len) and IsLow(Ord(Inp[ScanPos + 1])) then Inc(ScanPos, 2)
      else Inc(ScanPos);
      J := ScanPos;
      ScanPos := Candidate(J);
      Dec(NextPoll, (ScanPos - J) shr SCAN_STEP_SHIFT);
      if ScanPos > FLastStart then begin FPollLeft := NextPoll - StepCount; Exit(False); end;
      goto LAttempt;
    end;
    H := Top - 4;
    PC := Stk[H + 3];
    InputPos := Stk[H + 2];
    RD := Stk[H];
    if PC >= 0 then
    begin
      Top := H - RD - SlotCount;
      Dec(Entries);
    end
    else
    begin
      { a greedy run: the frame stays for the next shorter count, one code point back, or back to the next character that
        the exit can start with }
      PC := -PC - 1;
      if PC >= CodeLen then
      begin
        Dec(PC, CodeLen);
        J := InputPos;
        InputPos := LastExit(FLoopExits[GIVES_BACK - FPossBody[PC]], J, Stk[H + 1]);
        if FErr <> 0 then Exit(False);
        { a place to go on at counts a step. This can go from frame to frame without an instruction between, so each
          frame counts at least one, and it looks at the limits itself }
        Inc(StepCount, Max(FBackSteps + Ord(InputPos >= Stk[H + 1]), 1));
        if StepCount > StepLimit then begin FErr := 1; Exit(False); end;
        if StepCount >= NextPoll then
        begin
          NextPoll := StepCount + REGEX_POLL_STEPS;
          if InterruptPending then begin FErr := 5; Exit(False); end;
        end;
        if InputPos < Stk[H + 1] then
        begin
          Top := H - RD - SlotCount;
          Dec(Entries);
          goto LPop;
        end;
        PC := Integer(Code[PC] shr 8);
      end;
      if InputPos > Stk[H + 1] then Stk[H + 2] := InputPos - WidthBefore(Inp, InputPos, Stk[H + 1], Uni)
      else
      begin
        Top := H - RD - SlotCount;
        Dec(Entries);
      end;
    end;
    RepeatDepth := RD;
    if RD > 0 then
    begin
      if RD > RepCap then begin GrowRep(C, RD); Rep := @C^.Rep[0]; RepCap := Length(C^.Rep); end;
      for J := 0 to RD - 1 do Rep[J] := Stk[H - RD + J];
    end;
    for J := 0 to SlotCount - 1 do Slots[J] := Stk[H - RD - SlotCount + J];
    Dec(NextPoll, SlotCount shr 2);
    if SeenAt(C, UseBits, Stride, PC, InputPos) then goto LPop;
  end;
end;

function TRegexMatcher.Failed: Boolean;
begin
  Result := FErr <> 0;
end;

function TRegexMatcher.Interrupted: Boolean;
begin
  Result := FErr = 5;
end;

function TRegexMatcher.StackExhausted: Boolean;
begin
  Result := FErr = 3;
end;

function TRegexMatcher.MemoryExhausted: Boolean;
begin
  Result := FErr = 6;
end;

function TRegexMatcher.GrowthRefused: Boolean;
begin
  Result := (FErr = 6) and (FGrowthWanted > 0);
end;

function TRegexMatcher.ErrorMessage: UnicodeString;
begin
  case FErr of
    1: Result := SStepLimitExceeded;
    2: Result := SBacktrackExceeded;
    3: Result := 'Maximum call stack size exceeded';
    4: Result := 'Invalid regular expression bytecode';
  else Result := '';
  end;
end;

function TRegexMatcher.Exec(Chars: PWideChar; Len, Start: Integer; RequireStart: Boolean; BeforeEnd: Boolean): Boolean;
begin
  FGrowthWanted := 0;
  try
    Result := Execute(Chars, Len, Start, RequireStart, BeforeEnd);
  except
    on EHeapExternalMemoryLimit do
    begin
      { only RefuseMatchGrowth raises it while a match runs; it is read and cleared here, off the matching path }
      FErr := 6;
      FGrowthWanted := GrowthRefusedBytes;
      GrowthRefusedBytes := 0;
      Result := False;
    end;
  end;
end;

function TRegexMatcher.Execute(Chars: PWideChar; Len, Start: Integer; RequireStart, BeforeEnd: Boolean): Boolean;
var P, I: Integer;
begin
  FErr := 0;
  FMatchIndex := -1;
  FMatchEnd := -1;
  FIn := Chars;
  FLen := Len;
  FLastStart := Len - Ord(BeforeEnd);
  if Start > Len then Exit(False);
  P := Start;
  { ES2026 §22.2.7.2 RegExpBuiltinExec step 13.b: with u or v, matching starts at the character that lastIndex is
    inside of, so a start inside a surrogate pair moves back to the pair, on every path below, the empty pattern's
    included. The match then reports the pair's index, as V8 and JavaScriptCore do (step 22 reads the unmoved
    lastIndex) }
  if FUnicode and (P > 0) and (P < Len) and IsLow(Ord(Chars[P])) and IsHigh(Ord(Chars[P - 1])) then Dec(P);
  if FEmpty then
  begin
    for I := 0 to FSlotCount - 1 do FSlots[I] := -1;
    FMatchIndex := P;
    FMatchEnd := P;
    Exit(True);
  end;
  if FLitOn then
  begin
    { ^(?:lit|...)$: the whole subject one of the literals (^ holds only at the start) }
    Result := False;
    if (P <> 0) or (Len >= High(FLitFrom)) then Exit;
    for I := FLitFrom[Len] to FLitFrom[Len + 1] - 1 do
      if (Len = 0) or CompareMem(Chars, PWideChar(FLits[I]), Len * SizeOf(WideChar)) then
      begin
        FSlots[0] := 0;
        FSlots[1] := Len;
        FMatchIndex := 0;
        FMatchEnd := Len;
        Exit(True);
      end;
    Exit;
  end;
  FStride := Len + 1;
  FUseBits := Int64(FCodeLen + 1) * FStride <= 1 shl 24;   { at most 2 MB of bits per depth }
  FStepLimit := Int64(Len) * STEPS_PER_INPUT_UNIT;
  if FStepLimit < MIN_STEP_LIMIT then FStepLimit := MIN_STEP_LIMIT;
  Result := False;
  if RequireStart or (FAnchor = 1) then
  begin
    { ^ (without m) holds only at the input start }
    if RequireStart or (P = 0) then
    begin
      FillChar(FSlots[0], FSlotCount * SizeOf(Integer), $FF);
      Dec(FPollLeft, FSlotCount shr 2);
      Result := Run(0, @FSlots[0], P, 0, nil, False, False);
    end;
  end
  else
  begin
    if FFirstOn or (FAnchor = 2) then
    begin
      I := P;
      P := Candidate(I);
      Dec(FPollLeft, (P - I) shr SCAN_STEP_SHIFT);
    end;
    if P <= FLastStart then Result := Run(0, @FSlots[0], P, 0, nil, False, True);
  end;
  if FErr <> 0 then Result := False;
  if Result then
  begin
    FMatchIndex := FSlots[0];
    FMatchEnd := FSlots[1];
  end;
end;

initialization
  {$I Goccia.Regex.ThreadState.inc}

end.
