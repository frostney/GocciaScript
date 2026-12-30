program Goccia.OrderedStringMap.Test;

{$I Goccia.inc}

uses
  SysUtils,

  TestingPascalLibrary,

  Goccia.OrderedStringMap,
  Goccia.TestSetup,
  Goccia.TextSemantics;

type
  { Refusal raised by the instrumented gate below. A distinct class so a test
    cannot mistake an unrelated failure inside Add for a budget refusal. }
  EStorageRefused = class(Exception);

  { Instrumented stand-in for the real gated subclass (TGocciaShapedPropertyMap,
    which forwards to the memory budget). Records every call so a test can pin
    *when* the gate is consulted, and refuses on demand so a test can pin what
    a refusal mid-Add leaves behind. }
  TGatedStringMap = class(TOrderedStringMap<Integer>)
  private
    FArmed: Boolean;
    FCalls: Integer;
    FLastBytes: Int64;
    FLastNewBytes: Int64;
    FCountAtFirstCall: Integer;
    FValueAtFirstCall: Integer;
  protected
    procedure RequireStorageBytes(const ABytes, ANewBytes: Int64;
      const APendingValue: Integer); override;
  public
    constructor Create(AInitialCapacity: Integer);
    property Armed: Boolean read FArmed write FArmed;
    property Calls: Integer read FCalls;
    property LastBytes: Int64 read FLastBytes;
    property LastNewBytes: Int64 read FLastNewBytes;
    property CountAtFirstCall: Integer read FCountAtFirstCall;
    { The value the Add that tripped the gate had not stored yet. The gated
      subclass roots this, so a growth path that dropped it on the floor would
      silently unroot the value being stored. }
    property ValueAtFirstCall: Integer read FValueAtFirstCall;
  end;

  TTestOrderedStringMap = class(TTestSuite)
  private
    { Adds key0.. until the armed gate refuses one, and returns the number of
      keys that were accepted. Fails the test if nothing was refused within
      ALimit, so a gate that stopped firing shows up as a failure rather than
      as a test that silently asserts nothing. }
    function AddUntilRefused(const AMap: TGatedStringMap;
      const ALimit: Integer): Integer;
  public
    procedure SetupTests; override;

    procedure TestReuseDeletedBucketClearsDeletedCount;
    procedure TestCountedLookupsIncludeCollisionsAndTombstones;
    procedure TestDeleteHeavyInsertCompactsTombstones;
    procedure TestEntryIndexSurvivesAddsAndSeesUpdates;
    procedure TestEntryWalkVisitsEachLiveValueOnce;
    procedure TestEntryVersionInvalidatesOnRemoveCompactClear;
    procedure TestEntryVersionsDifferAcrossInstances;
    procedure TestValueAddressAtEntryTracksTheLiveEntry;
    procedure TestInvalidateEntryIndexCachesRestampsOnly;
    procedure TestSmallMapNeverConsultsTheGate;
    procedure TestGrowingMapConsultsTheGateWithTheTransientSize;
    procedure TestRefusedGrowthLeavesTheMapUnchanged;
    procedure TestMapStaysUsableAfterARefusal;
    procedure TestRefusedCompactionLeavesTheMapUnchanged;
    procedure TestKeysBuiltToCollideUnderDJB2StayLinear;
  end;

{ ACount keys, AFirst first, whose hashes share AFirst's home bucket in a map
  of ABucketCount buckets. The hash is seeded for the process (#3661), so the
  keys are searched for under the seed of this run. }
function KeysSharingBucket(const AFirst: string; ABucketCount,
  ACount: Integer): TArray<string>;
var
  Home: Cardinal;
  N, I: Integer;
  Key: string;
begin
  SetLength(Result, ACount);
  Result[0] := AFirst;
  Home := UTF16StringHash(AFirst) and Cardinal(ABucketCount - 1);
  N := 1;
  I := 0;
  while N < ACount do
  begin
    Key := 'k' + IntToStr(I);
    if (Key <> AFirst) and
       ((UTF16StringHash(Key) and Cardinal(ABucketCount - 1)) = Home) then
    begin
      Result[N] := Key;
      Inc(N);
    end;
    Inc(I);
  end;
end;

{ 2^ABlocks keys made of the blocks 'Aa' and 'B@', which have the same DJB2
  hash, so every key has the same DJB2 hash as every other }
function DJB2CollidingKeys(ABlocks: Integer): TArray<string>;
var
  I, B: Integer;
  Key: string;
begin
  SetLength(Result, 1 shl ABlocks);
  for I := 0 to High(Result) do
  begin
    Key := 'x';
    for B := 0 to ABlocks - 1 do
      if (I shr B) and 1 = 0 then
        Key := Key + 'Aa'
      else
        Key := Key + 'B@';
    Result[I] := Key;
  end;
end;

{ the buckets that looking up every key of AKeys in a map of them visits }
function TotalProbes(const AKeys: TArray<string>): Int64;
var
  Map: TOrderedStringMap<Integer>;
  I, Value, Probes: Integer;
begin
  Result := 0;
  Map := TOrderedStringMap<Integer>.Create;
  try
    for I := 0 to High(AKeys) do
      Map.Add(AKeys[I], I);
    for I := 0 to High(AKeys) do
    begin
      if not Map.TryGetValueWithProbes(AKeys[I], Value, Probes) or
         (Value <> I) then
        Exit(-1);
      Inc(Result, Probes);
    end;
  finally
    Map.Free;
  end;
end;

constructor TGatedStringMap.Create(AInitialCapacity: Integer);
begin
  inherited Create(AInitialCapacity);
  FArmed := False;
  FCalls := 0;
  FLastBytes := 0;
  FLastNewBytes := 0;
  FCountAtFirstCall := -1;
  FValueAtFirstCall := -1;
end;

procedure TGatedStringMap.RequireStorageBytes(const ABytes,
  ANewBytes: Int64; const APendingValue: Integer);
begin
  if FCalls = 0 then
  begin
    FCountAtFirstCall := Count;
    FValueAtFirstCall := APendingValue;
  end;
  Inc(FCalls);
  FLastBytes := ABytes;
  FLastNewBytes := ANewBytes;
  if FArmed then
    raise EStorageRefused.CreateFmt('refused %d bytes', [ABytes]);
end;

function TTestOrderedStringMap.AddUntilRefused(const AMap: TGatedStringMap;
  const ALimit: Integer): Integer;
var
  I: Integer;
begin
  AMap.Armed := True;
  for I := 0 to ALimit - 1 do
  begin
    try
      AMap.Add('key' + IntToStr(I), I);
    except
      on EStorageRefused do
        Exit(I);
    end;
  end;
  Fail(Format('The gate refused nothing within %d adds', [ALimit]));
  Result := ALimit;
end;

procedure TTestOrderedStringMap.SetupTests;
begin
  Test('Counted lookups include collisions, misses and tombstones',
    TestCountedLookupsIncludeCollisionsAndTombstones);
  Test('Reuse deleted bucket clears deleted count',
    TestReuseDeletedBucketClearsDeletedCount);
  Test('Delete-heavy insert compacts tombstones',
    TestDeleteHeavyInsertCompactsTombstones);
  Test('Entry index survives adds and sees value updates',
    TestEntryIndexSurvivesAddsAndSeesUpdates);
  Test('Walking entries to EntryCount visits each live value once',
    TestEntryWalkVisitsEachLiveValueOnce);
  Test('Entry version invalidates on remove, compact, and clear',
    TestEntryVersionInvalidatesOnRemoveCompactClear);
  Test('Entry versions differ across instances',
    TestEntryVersionsDifferAcrossInstances);
  Test('Value address at an entry tracks the live entry',
    TestValueAddressAtEntryTracksTheLiveEntry);
  Test('Invalidating entry index caches re-stamps without moving entries',
    TestInvalidateEntryIndexCachesRestampsOnly);
  Test('Small map never consults the storage gate',
    TestSmallMapNeverConsultsTheGate);
  Test('Growing map consults the storage gate with the transient size',
    TestGrowingMapConsultsTheGateWithTheTransientSize);
  Test('Refused growth leaves the map unchanged',
    TestRefusedGrowthLeavesTheMapUnchanged);
  Test('Map stays usable after a refusal',
    TestMapStaysUsableAfterARefusal);
  Test('Refused compaction leaves the map unchanged',
    TestRefusedCompactionLeavesTheMapUnchanged);
  Test('Keys built to collide under DJB2 stay linear',
    TestKeysBuiltToCollideUnderDJB2StayLinear);
end;

procedure TTestOrderedStringMap.TestReuseDeletedBucketClearsDeletedCount;
var
  Map: TOrderedStringMap<Integer>;
  Keys: TArray<string>;
begin
  Map := TOrderedStringMap<Integer>.Create(16);
  try
    // Keys[1] has Keys[0]'s home bucket, which Keys[0]'s removal leaves a
    // tombstone in.
    Keys := KeysSharingBucket('Aa', Map.Capacity, 2);
    Map.Add(Keys[0], 1);
    Map.Add('b', 2);

    Expect<Boolean>(Map.Remove(Keys[0])).ToBe(True);
    Expect<Integer>(Map.DeletedCount).ToBe(1);

    Map.Add(Keys[1], 3);

    Expect<Integer>(Map.DeletedCount).ToBe(0);
    Expect<Integer>(Map.Count).ToBe(2);
    Expect<Boolean>(Map.ContainsKey('b')).ToBe(True);
    Expect<Boolean>(Map.ContainsKey(Keys[1])).ToBe(True);
  finally
    Map.Free;
  end;
end;

procedure TTestOrderedStringMap.TestCountedLookupsIncludeCollisionsAndTombstones;
var
  Map: TOrderedStringMap<Integer>;
  Keys: TArray<string>;
  Value, Probes: Integer;
begin
  Map := TOrderedStringMap<Integer>.Create(16);
  try
    // Four distinct keys with one home bucket. This checks real bucket visits.
    Keys := KeysSharingBucket('AaAa', Map.Capacity, 4);
    Map.Add(Keys[0], 1);
    Map.Add(Keys[1], 2);
    Map.Add(Keys[2], 3);
    Expect<Boolean>(Map.TryGetValueWithProbes(Keys[0], Value, Probes)).ToBe(True);
    Expect<Integer>(Probes).ToBe(1);
    Expect<Integer>(Value).ToBe(1);
    Expect<Boolean>(Map.TryGetValueWithProbes(Keys[2], Value, Probes)).ToBe(True);
    Expect<Integer>(Probes).ToBe(3);
    Expect<Integer>(Value).ToBe(3);
    Expect<Boolean>(Map.TryGetValueWithProbes(Keys[3], Value, Probes)).ToBe(False);
    Expect<Integer>(Probes).ToBe(4);
    Expect<Integer>(Value).ToBe(0);
    Map.Remove(Keys[0]);
    Expect<Boolean>(Map.TryGetValueWithProbes(Keys[2], Value, Probes)).ToBe(True);
    Expect<Integer>(Probes).ToBe(3);
    Expect<Boolean>(Map.TryGetValueWithProbes(Keys[0], Value, Probes)).ToBe(False);
    Expect<Integer>(Probes).ToBe(4);
    Map.Add(Keys[3], 4);
    Expect<Integer>(Map.DeletedCount).ToBe(0);
    Expect<Boolean>(Map.TryGetValueWithProbes(Keys[3], Value, Probes)).ToBe(True);
    Expect<Integer>(Probes).ToBe(1);
    Expect<Integer>(Value).ToBe(4);
  finally
    Map.Free;
  end;
end;

procedure TTestOrderedStringMap.TestDeleteHeavyInsertCompactsTombstones;
var
  Map: TOrderedStringMap<Integer>;
  I: Integer;
begin
  Map := TOrderedStringMap<Integer>.Create(16);
  try
    for I := 0 to 9 do
      Map.Add('key' + IntToStr(I), I);

    for I := 0 to 8 do
      Expect<Boolean>(Map.Remove('key' + IntToStr(I))).ToBe(True);

    Expect<Integer>(Map.Count).ToBe(1);
    Expect<Integer>(Map.DeletedCount).ToBe(9);

    Map.Add('new-key', 99);

    Expect<Integer>(Map.Capacity).ToBe(16);
    Expect<Integer>(Map.Count).ToBe(2);
    Expect<Integer>(Map.DeletedCount).ToBe(0);
    Expect<string>(Map.EntryAt(0).Key).ToBe('key9');
    Expect<string>(Map.EntryAt(1).Key).ToBe('new-key');
  finally
    Map.Free;
  end;
end;

procedure TTestOrderedStringMap.TestEntryIndexSurvivesAddsAndSeesUpdates;
var
  Map: TOrderedStringMap<Integer>;
  Index: Integer;
  Version: Cardinal;
  Value, I: Integer;
begin
  Map := TOrderedStringMap<Integer>.Create(16);
  try
    Map.Add('cached', 1);
    Expect<Boolean>(Map.TryGetEntryIndex('cached', Index)).ToBe(True);
    Version := Map.EntryVersion;
    Expect<string>(Map.KeyAtEntry(Index)).ToBe('cached');

    // Adds (including bucket growth) never invalidate an entry index.
    for I := 0 to 99 do
      Map.Add('filler' + IntToStr(I), I);
    Expect<Boolean>(Map.EntryVersion = Version).ToBe(True);
    Expect<Boolean>(Map.TryGetValueAtEntry(Index, Value)).ToBe(True);
    Expect<Integer>(Value).ToBe(1);

    // Value updates through the same key are visible at the cached index.
    Map.Add('cached', 2);
    Expect<Boolean>(Map.TryGetValueAtEntry(Index, Value)).ToBe(True);
    Expect<Integer>(Value).ToBe(2);
  finally
    Map.Free;
  end;
end;

procedure TTestOrderedStringMap.TestEntryWalkVisitsEachLiveValueOnce;
var
  Map: TOrderedStringMap<Integer>;
  Seen: array[0..9] of Integer;
  I, Value, Visited: Integer;
begin
  Map := TOrderedStringMap<Integer>.Create(4);
  try
    for I := 0 to 9 do
      Map.Add('key' + IntToStr(I), I);
    Map.Remove('key3');
    Map.Remove('key7');
    Map.Add('key3', 3);
    // The removed entries stay in place as inactive slots for the walk to skip.
    Expect<Boolean>(Map.EntryCount > Map.Count).ToBe(True);

    FillChar(Seen, SizeOf(Seen), 0);
    Visited := 0;
    for I := 0 to Map.EntryCount - 1 do
      if Map.TryGetValueAtEntry(I, Value) then
      begin
        Inc(Seen[Value]);
        Inc(Visited);
      end;

    Expect<Integer>(Visited).ToBe(Map.Count);
    for I := 0 to 9 do
      if I = 7 then
        Expect<Integer>(Seen[I]).ToBe(0)
      else
        Expect<Integer>(Seen[I]).ToBe(1);
  finally
    Map.Free;
  end;
end;

procedure TTestOrderedStringMap.TestEntryVersionInvalidatesOnRemoveCompactClear;
var
  Map: TOrderedStringMap<Integer>;
  Version: Cardinal;
  I: Integer;
begin
  Map := TOrderedStringMap<Integer>.Create(16);
  try
    Map.Add('a', 1);
    Map.Add('b', 2);

    Version := Map.EntryVersion;
    Expect<Boolean>(Map.Remove('a')).ToBe(True);
    Expect<Boolean>(Map.EntryVersion <> Version).ToBe(True);

    // Delete-heavy insert triggers Compact, which shifts entry indices.
    for I := 0 to 9 do
      Map.Add('key' + IntToStr(I), I);
    for I := 0 to 8 do
      Map.Remove('key' + IntToStr(I));
    Version := Map.EntryVersion;
    Map.Add('compact-trigger', 99);
    Expect<Boolean>(Map.EntryVersion <> Version).ToBe(True);

    Version := Map.EntryVersion;
    Map.Clear;
    Expect<Boolean>(Map.EntryVersion <> Version).ToBe(True);
  finally
    Map.Free;
  end;
end;

procedure TTestOrderedStringMap.TestEntryVersionsDifferAcrossInstances;
var
  First, Second: TOrderedStringMap<Integer>;
begin
  // A version stamp recorded against one instance must never validate
  // against another instance (e.g. after free + reallocation at the same
  // address), so every instance starts from a fresh stamp.
  First := TOrderedStringMap<Integer>.Create(16);
  try
    Second := TOrderedStringMap<Integer>.Create(16);
    try
      Expect<Boolean>(First.EntryVersion <> Second.EntryVersion).ToBe(True);
    finally
      Second.Free;
    end;
  finally
    First.Free;
  end;
end;

procedure TTestOrderedStringMap.TestValueAddressAtEntryTracksTheLiveEntry;
var
  Map: TOrderedStringMap<Integer>;
  Index, OutsideIndex: Integer;
begin
  Map := TOrderedStringMap<Integer>.Create(16);
  try
    Map.Add('cached', 1);
    Map.Add('other', 5);
    Expect<Boolean>(Map.TryGetEntryIndex('cached', Index)).ToBe(True);
    Expect<Integer>(PInteger(Map.ValueAddressAtEntry(Index))^).ToBe(1);

    // The address is the entry's own storage, so an update is visible there.
    Map.Add('cached', 2);
    Expect<Integer>(PInteger(Map.ValueAddressAtEntry(Index))^).ToBe(2);

    OutsideIndex := -1;
    Expect<Boolean>(Map.ValueAddressAtEntry(OutsideIndex) = nil).ToBe(True);
    OutsideIndex := 2;
    Expect<Boolean>(Map.ValueAddressAtEntry(OutsideIndex) = nil).ToBe(True);
    Expect<Boolean>(Map.Remove('cached')).ToBe(True);
    Expect<Boolean>(Map.ValueAddressAtEntry(Index) = nil).ToBe(True);
  finally
    Map.Free;
  end;
end;

procedure TTestOrderedStringMap.TestInvalidateEntryIndexCachesRestampsOnly;
var
  Map: TOrderedStringMap<Integer>;
  Index, SameIndex, Value: Integer;
  Version: Cardinal;
begin
  Map := TOrderedStringMap<Integer>.Create(16);
  try
    Map.Add('cached', 1);
    Expect<Boolean>(Map.TryGetEntryIndex('cached', Index)).ToBe(True);
    Version := Map.EntryVersion;

    Map.InvalidateEntryIndexCaches;
    Expect<Boolean>(Map.EntryVersion <> Version).ToBe(True);
    Expect<Boolean>(Map.TryGetEntryIndex('cached', SameIndex)).ToBe(True);
    Expect<Integer>(SameIndex).ToBe(Index);
    Expect<Boolean>(Map.TryGetValueAtEntry(Index, Value)).ToBe(True);
    Expect<Integer>(Value).ToBe(1);
  finally
    Map.Free;
  end;
end;

procedure TTestOrderedStringMap.TestSmallMapNeverConsultsTheGate;
var
  Map: TGatedStringMap;
  I: Integer;
begin
  Map := TGatedStringMap.Create(16);
  try
    // 32 entries outgrows the initial bucket array twice over, so this covers
    // bucket rehashes as well as several entry-array growths.
    for I := 0 to 31 do
      Map.Add('key' + IntToStr(I), I);
    Expect<Integer>(Map.Count).ToBe(32);

    // The gate's documented blind spot: a map this small is never checked at
    // all. ADR 0106 records what that costs. Pinning it here means a change to
    // GATED_GROWTH_MIN_BYTES or to SizeOf(TEntry) cannot move the boundary out
    // from under the documentation without a test going red.
    Expect<Integer>(Map.Calls).ToBe(0);
  finally
    Map.Free;
  end;
end;

procedure TTestOrderedStringMap.TestGrowingMapConsultsTheGateWithTheTransientSize;
var
  Map: TGatedStringMap;
  I, CallsBefore, CapacityBefore, Steps: Integer;
begin
  // A bucket array large enough that no rehash happens over this range, so
  // every gate call below is an entry-array growth and its size is derivable
  // from the entry count alone.
  Map := TGatedStringMap.Create(4096);
  try
    Steps := 0;
    for I := 0 to 599 do
    begin
      CallsBefore := Map.Calls;
      // Nothing is ever removed here, so the live count equals the entry
      // array's capacity exactly when the next Add has to grow it.
      CapacityBefore := Map.Count;
      Map.Add('key' + IntToStr(I), I);
      if Map.Calls > CallsBefore then
      begin
        // Old block plus new block. An implementation that reported only the
        // new block would understate the peak by a third, and that is the
        // whole difference this pins.
        Expect<Int64>(Map.LastBytes).ToBe(
          (Int64(CapacityBefore) + (Int64(CapacityBefore) + 1) * 2) *
          SizeOf(TGatedStringMap.TEntry));
        // The new block alone, which is what the heap trigger is told of: the
        // old block is already in use (ADR 0145).
        Expect<Int64>(Map.LastNewBytes).ToBe(
          (Int64(CapacityBefore) + 1) * 2 * SizeOf(TGatedStringMap.TEntry));
        Inc(Steps);
      end;
    end;

    Expect<Boolean>(Steps > 0).ToBe(True);
    // ...and it is only consulted once the map has left the small-map band.
    Expect<Boolean>(Map.CountAtFirstCall > 32).ToBe(True);
    // The value the in-flight Add has not stored yet reaches the gate. The
    // gated subclass roots it there — it is reachable from nowhere else at that
    // moment — so a growth path that stopped threading it through would unroot
    // the value being stored without changing anything else observable.
    Expect<Integer>(Map.ValueAtFirstCall).ToBe(Map.CountAtFirstCall);
  finally
    Map.Free;
  end;
end;

procedure TTestOrderedStringMap.TestRefusedGrowthLeavesTheMapUnchanged;
var
  Map: TGatedStringMap;
  Accepted, I, Value: Integer;
begin
  Map := TGatedStringMap.Create(16);
  try
    Accepted := AddUntilRefused(Map, 5000);
    Expect<Boolean>(Accepted > 0).ToBe(True);

    // The refusal aborted an Add part-way through. None of it may have landed:
    // no slot claimed, no count moved, no half-written entry.
    Expect<Integer>(Map.Count).ToBe(Accepted);
    Expect<Boolean>(Map.ContainsKey('key' + IntToStr(Accepted))).ToBe(False);

    // Every earlier key still reads back its own value, through the hash
    // lookup and through the insertion-ordered entry list alike.
    for I := 0 to Accepted - 1 do
    begin
      Expect<Boolean>(Map.TryGetValue('key' + IntToStr(I), Value)).ToBe(True);
      Expect<Integer>(Value).ToBe(I);
    end;
    Expect<string>(Map.EntryAt(0).Key).ToBe('key0');
    Expect<string>(Map.EntryAt(Accepted - 1).Key).ToBe(
      'key' + IntToStr(Accepted - 1));
  finally
    Map.Free;
  end;
end;

procedure TTestOrderedStringMap.TestMapStaysUsableAfterARefusal;
var
  Map: TGatedStringMap;
  Accepted, Value: Integer;
  Refused: string;
begin
  Map := TGatedStringMap.Create(16);
  try
    Accepted := AddUntilRefused(Map, 5000);
    Refused := 'key' + IntToStr(Accepted);

    // Budget back: the refused Add goes through and lands exactly where it
    // would have landed had it never been refused.
    Map.Armed := False;
    Map.Add(Refused, Accepted);
    Expect<Integer>(Map.Count).ToBe(Accepted + 1);
    Expect<Boolean>(Map.TryGetValue(Refused, Value)).ToBe(True);
    Expect<Integer>(Value).ToBe(Accepted);
    Expect<string>(Map.EntryAt(Accepted).Key).ToBe(Refused);

    // Delete and re-add still behave: the key disappears, then reappears at
    // the end of the insertion order rather than at its old position.
    Expect<Boolean>(Map.Remove('key0')).ToBe(True);
    Expect<Integer>(Map.Count).ToBe(Accepted);
    Expect<Boolean>(Map.ContainsKey('key0')).ToBe(False);

    Map.Add('key0', 1000);
    Expect<Boolean>(Map.TryGetValue('key0', Value)).ToBe(True);
    Expect<Integer>(Value).ToBe(1000);
    Expect<string>(Map.EntryAt(Map.Count - 1).Key).ToBe('key0');
  finally
    Map.Free;
  end;
end;

procedure TTestOrderedStringMap.TestRefusedCompactionLeavesTheMapUnchanged;
var
  Map: TGatedStringMap;
  I, Value, Survivors: Integer;
  Raised: Boolean;
begin
  // Bucket array large enough that the triggering Add below cannot reach the
  // load-factor branch, so tombstone compaction is the only allocation left
  // for it to reach.
  Map := TGatedStringMap.Create(2048);
  try
    for I := 0 to 999 do
      Map.Add('key' + IntToStr(I), I);
    for I := 0 to 899 do
      Expect<Boolean>(Map.Remove('key' + IntToStr(I))).ToBe(True);

    Survivors := Map.Count;
    Expect<Integer>(Survivors).ToBe(100);
    Expect<Boolean>(Map.DeletedCount > Survivors).ToBe(True);

    Map.Armed := True;
    Raised := False;
    try
      Map.Add('compaction-trigger', -1);
    except
      on EStorageRefused do
        Raised := True;
    end;
    Expect<Boolean>(Raised).ToBe(True);

    // Compaction builds a second entry array while the first is still live.
    // That sum is the transient the gate has to see; the surviving entries
    // alone would understate it more than tenfold here.
    Expect<Int64>(Map.LastBytes).ToBe(
      (Int64(1000) + Survivors) * SizeOf(TGatedStringMap.TEntry));

    Expect<Integer>(Map.Count).ToBe(Survivors);
    Expect<Boolean>(Map.ContainsKey('compaction-trigger')).ToBe(False);
    for I := 900 to 999 do
    begin
      Expect<Boolean>(Map.TryGetValue('key' + IntToStr(I), Value)).ToBe(True);
      Expect<Integer>(Value).ToBe(I);
    end;
    Expect<string>(Map.EntryAt(0).Key).ToBe('key900');

    // Refused, not broken: with the budget back the same Add compacts and
    // lands as it always would have.
    Map.Armed := False;
    Map.Add('compaction-trigger', -1);
    Expect<Integer>(Map.Count).ToBe(Survivors + 1);
    Expect<Integer>(Map.DeletedCount).ToBe(0);
    Expect<Boolean>(Map.TryGetValue('compaction-trigger', Value)).ToBe(True);
    Expect<Integer>(Value).ToBe(-1);
  finally
    Map.Free;
  end;
end;

procedure TTestOrderedStringMap.TestKeysBuiltToCollideUnderDJB2StayLinear;
var
  Small, Large: Int64;
begin
  // A fixed hash lets a file choose names that all share one probe run, so
  // that looking up n of them visits n * n / 2 buckets: twice the names, four
  // times the visits. The seeded hash spreads them, and twice the names visit
  // about twice the buckets. The two sizes are compared in one process.
  Small := TotalProbes(DJB2CollidingKeys(10));
  Large := TotalProbes(DJB2CollidingKeys(11));
  Expect<Boolean>(Small > 0).ToBe(True);
  Expect<Boolean>(Large > 0).ToBe(True);
  Expect<Boolean>(Large < 3 * Small).ToBe(True);
  // and each name is found in a few visits on average, not hundreds
  Expect<Boolean>(Large < 4 * 2048).ToBe(True);
end;

begin
  TestRunnerProgram.AddSuite(TTestOrderedStringMap.Create('OrderedStringMap'));
  RunGocciaTests;

  ExitCode := TestResultToExitCode;
end.
