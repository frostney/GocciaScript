program Goccia.DataTree.Test;

{$I Goccia.inc}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes,
  Math,
  SysUtils,

  Goccia.NativeStackBounds,
  TestingPascalLibrary,

  Goccia.DataTree,
  Goccia.TestSetup,
  Goccia.TOML,
  Goccia.YAML;

type
  TDataTreeTests = class(TTestSuite)
  private
    procedure TestJSONKeepsSharedNodesOneEntry;
    procedure TestJSONMarksNumbersJSONCannotHold;
    procedure TestJSONEscapesStrings;
    procedure TestOwnKeysListIndicesFirst;
    procedure TestYAMLAliasIsTheAnchoredNode;
    procedure TestYAMLSelfAliasIsACycle;
    procedure TestYAMLTaggedNodeKeepsItsTag;
    procedure TestTOMLParsesIntoATree;
    procedure TestDepthLimitWithoutEngineGuards;
    procedure TestLittleStackLeftStopsTheParsersBeforeTheirDepthLimit;
    procedure TestObjectHasNoText;
    procedure TestDataTreeToJSONPollsLongStringsWithoutACharge;
    procedure TestDataTreeToJSONPollsLargeContainersWithoutACharge;
    procedure TestYAMLMergeOfManyKeysPollsWithoutACharge;
    procedure TestOwnKeysPollsWithoutACharge;
    procedure TestYAMLKeyWalksPollWithoutACharge;
    procedure TestYAMLTokensWithoutEventsLookAtTheLimits;
    procedure TestYAMLMergeOfASequenceSharesOneCountdown;
    procedure TestYAMLLongNumberIsChargedForItsDigits;
    procedure TestYAMLNumberPast64BitsIsChargedForItsConversion;
  public
    procedure SetupTests; override;
  end;

type
  EPollStop = class(Exception);

var
  GChargedPolls, GFreePolls, GStopAtFree: Integer;
  GSavedGuards: TGocciaDataTreeGuards;

procedure CountChargedPoll;
begin
  Inc(GChargedPolls);
end;

procedure CountFreePoll;
begin
  Inc(GFreePolls);
  if GFreePolls = GStopAtFree then
    raise EPollStop.Create('stopped at a poll without a charge');
end;

{ counts the charged polls (CheckDataWork) and those without a charge
  (CheckDataLimits) from here; the one numbered AStopAtFree (0: none) raises,
  as a spent limit does. EndCountingPolls puts the guards back }
procedure BeginCountingPolls(const AStopAtFree: Integer);
begin
  GSavedGuards := DataTreeGuards;
  DataTreeGuards.CheckWork := @CountChargedPoll;
  DataTreeGuards.CheckLimits := @CountFreePoll;
  GChargedPolls := 0;
  GFreePolls := 0;
  GStopAtFree := AStopAtFree;
end;

procedure EndCountingPolls;
begin
  DataTreeGuards := GSavedGuards;
end;

procedure TDataTreeTests.SetupTests;
begin
  Test('DataTreeToJSON keeps a shared node one entry',
    TestJSONKeepsSharedNodesOneEntry);
  Test('DataTreeToJSON marks numbers JSON cannot hold',
    TestJSONMarksNumbersJSONCannotHold);
  Test('DataTreeToJSON escapes strings', TestJSONEscapesStrings);
  Test('OwnKeys lists array indices first', TestOwnKeysListIndicesFirst);
  Test('a YAML alias is the anchored node', TestYAMLAliasIsTheAnchoredNode);
  Test('a YAML self-alias is a cycle', TestYAMLSelfAliasIsACycle);
  Test('a YAML tagged node keeps its tag', TestYAMLTaggedNodeKeepsItsTag);
  Test('TOML parses into a tree', TestTOMLParsesIntoATree);
  Test('nesting past the depth limit raises without engine guards',
    TestDepthLimitWithoutEngineGuards);
  Test('where little native stack is left the parsers raise before their depth limit',
    TestLittleStackLeftStopsTheParsersBeforeTheirDepthLimit);
  Test('an object node has no string form', TestObjectHasNoText);
  Test('DataTreeToJSON looks at the limits inside a long string, without a charge',
    TestDataTreeToJSONPollsLongStringsWithoutACharge);
  Test('DataTreeToJSON looks at the limits across large containers, without a charge',
    TestDataTreeToJSONPollsLargeContainersWithoutACharge);
  Test('a YAML merge of many keys looks at the limits as it copies them, without a charge',
    TestYAMLMergeOfManyKeysPollsWithoutACharge);
  Test('OwnKeys looks at the limits across many keys, without a charge',
    TestOwnKeysPollsWithoutACharge);
  Test('the walks over a large mapping''s keys charge nothing',
    TestYAMLKeyWalksPollWithoutACharge);
  Test('YAML tokens that make no event look at the limits',
    TestYAMLTokensWithoutEventsLookAtTheLimits);
  Test('a merge of a sequence of small mappings looks at the limits across them',
    TestYAMLMergeOfASequenceSharesOneCountdown);
  Test('a long YAML number is charged for each pass over its digits',
    TestYAMLLongNumberIsChargedForItsDigits);
  Test('a YAML number past 64 bits is charged for its conversion',
    TestYAMLNumberPast64BitsIsChargedForItsConversion);
end;

procedure TDataTreeTests.TestJSONKeepsSharedNodesOneEntry;
var
  Root, Shared: TGocciaDataNode;
  Tree: TGocciaDataTree;
begin
  Tree := TGocciaDataTree.Create;
  try
    Root := Tree.NewObject;
    Shared := Tree.NewArray;
    Shared.Add(Tree.NewString('x'));
    Root.SetProperty('a', Shared);
    Root.SetProperty('b', Shared);
    Expect<string>(DataTreeToJSON(Root)).ToBe('[[2,"a",1,"b",1],[1,2],"x"]');
  finally
    Tree.Free;
  end;
end;

procedure TDataTreeTests.TestJSONMarksNumbersJSONCannotHold;
var
  Root: TGocciaDataNode;
  Tree: TGocciaDataTree;
begin
  Tree := TGocciaDataTree.Create;
  try
    Root := Tree.NewArray;
    Root.Add(Tree.NewNumber(NaN));
    Root.Add(Tree.NewNumber(Infinity));
    Root.Add(Tree.NewNumber(NegInfinity));
    Root.Add(Tree.NewNumber(-0.0));
    Root.Add(Tree.NewNumber(0.1));
    Root.Add(Tree.NewNumber(1e21));
    Expect<string>(DataTreeToJSON(Root)).ToBe(
      '[[1,1,2,3,4,5,6],[0,"NaN"],[0,"Infinity"],[0,"-Infinity"],[0,"-0"],0.1,1e+21]');
  finally
    Tree.Free;
  end;
end;

procedure TDataTreeTests.TestJSONEscapesStrings;
var
  Tree: TGocciaDataTree;
begin
  Tree := TGocciaDataTree.Create;
  try
    Expect<string>(DataTreeToJSON(Tree.NewString('q"\'#10#1#$D800#$00E9)))
      .ToBe('["q\"\\\n\u0001\ud800' + #$00E9 + '"]');
  finally
    Tree.Free;
  end;
end;

procedure TDataTreeTests.TestOwnKeysListIndicesFirst;
var
  Keys: TArray<string>;
  Root: TGocciaDataNode;
  Tree: TGocciaDataTree;
begin
  Tree := TGocciaDataTree.Create;
  try
    Root := Tree.NewObject;
    Root.SetProperty('b', Tree.NewNull);
    Root.SetProperty('10', Tree.NewNull);
    Root.SetProperty('01', Tree.NewNull);
    Root.SetProperty('2', Tree.NewNull);
    Root.SetProperty('4294967295', Tree.NewNull);
    Keys := Root.OwnKeys;
    Expect<Integer>(Length(Keys)).ToBe(5);
    Expect<string>(Keys[0]).ToBe('2');
    Expect<string>(Keys[1]).ToBe('10');
    Expect<string>(Keys[2]).ToBe('b');
    Expect<string>(Keys[3]).ToBe('01');
    Expect<string>(Keys[4]).ToBe('4294967295');
  finally
    Tree.Free;
  end;
end;

procedure TDataTreeTests.TestYAMLAliasIsTheAnchoredNode;
var
  Parser: TGocciaYAMLParser;
  Root: TGocciaDataNode;
  Tree: TGocciaDataTree;
begin
  Parser := TGocciaYAMLParser.Create;
  try
    Tree := Parser.Parse('base: &b {x: 1}' + #10 + 'copy: *b' + #10 +
      'merged:' + #10 + '  <<: *b' + #10 + '  y: 2' + #10);
    try
      Root := Tree.Root;
      Expect<Boolean>(Root.GetProperty('copy') = Root.GetProperty('base'))
        .ToBe(True);
      Expect<Boolean>(Root.GetProperty('merged').GetProperty('x') =
        Root.GetProperty('base').GetProperty('x')).ToBe(True);
      Expect<Integer>(Length(Root.GetProperty('merged').OwnKeys)).ToBe(2);
    finally
      Tree.Free;
    end;
  finally
    Parser.Free;
  end;
end;

procedure TDataTreeTests.TestYAMLSelfAliasIsACycle;
var
  Node: TGocciaDataNode;
  Parser: TGocciaYAMLParser;
  Tree: TGocciaDataTree;
begin
  Parser := TGocciaYAMLParser.Create;
  try
    Tree := Parser.Parse('a: &a' + #10 + '  self: *a' + #10);
    try
      Node := Tree.Root.GetProperty('a');
      Expect<Boolean>(Node.GetProperty('self') = Node).ToBe(True);
      Expect<string>(DataTreeToJSON(Tree.Root)).ToBe('[[2,"a",1],[2,"self",1]]');
    finally
      Tree.Free;
    end;
  finally
    Parser.Free;
  end;
end;

procedure TDataTreeTests.TestYAMLTaggedNodeKeepsItsTag;
var
  Node: TGocciaDataNode;
  Parser: TGocciaYAMLParser;
  Tree: TGocciaDataTree;
begin
  Parser := TGocciaYAMLParser.Create;
  try
    Tree := Parser.Parse('%TAG !e! tag:example.com,2026:' + #10 + '---' + #10 +
      'a: !e!widget 1' + #10 + 'b: !!binary SGk=' + #10);
    try
      // one document is the value itself, "---" or not
      Expect<Integer>(Ord(Tree.Root.Kind)).ToBe(Ord(dnkObject));
      Node := Tree.Root.GetProperty('a');
      Expect<Integer>(Ord(Node.Kind)).ToBe(Ord(dnkTagged));
      Expect<string>(Node.TagName).ToBe('tag:example.com,2026:widget');
      Expect<Double>(Node.TaggedValue.NumberValue).ToBe(1);
      Node := Tree.Root.GetProperty('b');
      // !!binary keeps its base64 text
      Expect<string>(Node.TaggedValue.StringValue).ToBe('SGk=');
    finally
      Tree.Free;
    end;
  finally
    Parser.Free;
  end;
end;

procedure TDataTreeTests.TestTOMLParsesIntoATree;
var
  Parser: TGocciaTOMLParser;
  Tree: TGocciaDataTree;
begin
  Parser := TGocciaTOMLParser.Create;
  try
    Tree := Parser.Parse('x = -0.0' + #10 + '[[t]]' + #10 + 'n = nan' + #10);
    try
      Expect<string>(DataTreeToJSON(Tree.Root))
        .ToBe('[[2,"x",1,"t",2],[0,"-0"],[1,3],[2,"n",4],[0,"NaN"]]');
    finally
      Tree.Free;
    end;
  finally
    Parser.Free;
  end;
end;

procedure TDataTreeTests.TestDepthLimitWithoutEngineGuards;
var
  Parser: TGocciaYAMLParser;
  Raised: Boolean;
  Tree: TGocciaDataTree;
begin
  Parser := TGocciaYAMLParser.Create;
  try
    Tree := Parser.Parse(StringOfChar('[', DATA_TREE_MAX_DEPTH - 1) +
      StringOfChar(']', DATA_TREE_MAX_DEPTH - 1));
    Tree.Free;
    Raised := False;
    try
      Parser.Parse(StringOfChar('[', DATA_TREE_MAX_DEPTH + 1) +
        StringOfChar(']', DATA_TREE_MAX_DEPTH + 1)).Free;
    except
      on EGocciaDataDepthError do
        Raised := True;
    end;
    Expect<Boolean>(Raised).ToBe(True);
    // the failed parse left the depth count where it was
    Parser.Parse('[[1]]').Free;
  finally
    Parser.Free;
  end;
end;

const
  THREAD_STACK = 512 * 1024;
  // Fewer than DATA_TREE_MAX_DEPTH levels fit in what is left of it, however
  // little stack a level takes on the target.
  STACK_LEFT = 24 * 1024;
  SHALLOW_LEVELS = 8;

type
  TLittleStackParses = class(TThread)
  private
    procedure ParseWithLittleStackLeft;
  protected
    procedure Execute; override;
  public
    DeepYAMLRaised, DeepTOMLRaised, ShallowParsed: Boolean;
  end;

procedure TLittleStackParses.ParseWithLittleStackLeft;
var
  Used: array[0..4095] of Byte;

  function RaisesDepthError(const ALevels: Integer; const ATOML: Boolean): Boolean;
  var
    Text: string;
    TOML: TGocciaTOMLParser;
    YAML: TGocciaYAMLParser;
  begin
    Result := False;
    Text := StringOfChar('[', ALevels) + StringOfChar(']', ALevels);
    TOML := TGocciaTOMLParser.Create;
    YAML := TGocciaYAMLParser.Create;
    try
      try
        if ATOML then
          TOML.Parse('a = ' + Text).Free
        else
          YAML.Parse(Text).Free;
      except
        on EGocciaDataDepthError do
          Result := True;
      end;
    finally
      YAML.Free;
      TOML.Free;
    end;
  end;

begin
  if (NativeStackWalkLimit <> 0) and
    (NativeStackPosition - NativeStackWalkLimit > STACK_LEFT) then
  begin
    Used[0] := 1;
    ParseWithLittleStackLeft;
    Exit;
  end;
  DeepYAMLRaised := RaisesDepthError(DATA_TREE_MAX_DEPTH - 1, False);
  DeepTOMLRaised := RaisesDepthError(DATA_TREE_MAX_DEPTH - 1, True);
  ShallowParsed := not RaisesDepthError(SHALLOW_LEVELS, False) and
    not RaisesDepthError(SHALLOW_LEVELS, True);
end;

procedure TLittleStackParses.Execute;
begin
  ParseWithLittleStackLeft;
end;

procedure TDataTreeTests.TestLittleStackLeftStopsTheParsersBeforeTheirDepthLimit;
var
  Parses: TLittleStackParses;
begin
  Parses := TLittleStackParses.Create(False, THREAD_STACK);
  try
    Parses.WaitFor;
    Expect<Boolean>(Parses.FatalException = nil).ToBe(True);
    Expect<Boolean>(Parses.DeepYAMLRaised).ToBe(True);
    Expect<Boolean>(Parses.DeepTOMLRaised).ToBe(True);
    Expect<Boolean>(Parses.ShallowParsed).ToBe(True);
  finally
    Parses.Free;
  end;
end;

procedure TDataTreeTests.TestObjectHasNoText;
var
  Raised: Boolean;
  Tree: TGocciaDataTree;
begin
  Tree := TGocciaDataTree.Create;
  try
    Raised := False;
    try
      Tree.NewObject.ToText;
    except
      on EGocciaDataTypeError do
        Raised := True;
    end;
    Expect<Boolean>(Raised).ToBe(True);
  finally
    Tree.Free;
  end;
end;

procedure TDataTreeTests.TestDataTreeToJSONPollsLongStringsWithoutACharge;
var
  Stopped: Boolean;
  Tree: TGocciaDataTree;
begin
  Tree := TGocciaDataTree.Create;
  try
    BeginCountingPolls(0);
    try
      DataTreeToJSON(Tree.NewString(StringOfChar('a', DATA_WORK_POLL_CHARS * 3 + 5)));
    finally
      EndCountingPolls;
    end;
    Expect<Integer>(GFreePolls).ToBe(3);
    Expect<Integer>(GChargedPolls).ToBe(0);

    BeginCountingPolls(1);
    Stopped := False;
    try
      try
        DataTreeToJSON(Tree.NewString(StringOfChar('a', DATA_WORK_POLL_CHARS * 3 + 5)));
      except
        on EPollStop do
          Stopped := True;
      end;
    finally
      EndCountingPolls;
    end;
    Expect<Boolean>(Stopped).ToBe(True);
  finally
    Tree.Free;
  end;
end;

procedure TDataTreeTests.TestDataTreeToJSONPollsLargeContainersWithoutACharge;
var
  I: Integer;
  Obj, Root, Shared: TGocciaDataNode;
  Stopped: Boolean;
  Tree: TGocciaDataTree;
begin
  Tree := TGocciaDataTree.Create;
  try
    Root := Tree.NewArray;
    Shared := Tree.NewNumber(1);
    for I := 0 to DATA_WORK_POLL_NODES * 3 - 1 do
      Root.Add(Shared);
    // two entries and 3,072 elements: one look per 1,024
    BeginCountingPolls(0);
    try
      DataTreeToJSON(Root);
    finally
      EndCountingPolls;
    end;
    Expect<Integer>(GFreePolls).ToBe(3);
    Expect<Integer>(GChargedPolls).ToBe(0);

    Obj := Tree.NewObject;
    for I := 0 to DATA_WORK_POLL_NODES * 3 - 1 do
      Obj.SetProperty('k' + IntToStr(I), Shared);
    BeginCountingPolls(1);
    Stopped := False;
    try
      try
        DataTreeToJSON(Obj);
      except
        on EPollStop do
          Stopped := True;
      end;
    finally
      EndCountingPolls;
    end;
    Expect<Boolean>(Stopped).ToBe(True);
    Expect<Integer>(GChargedPolls).ToBe(0);
  finally
    Tree.Free;
  end;
end;

procedure TDataTreeTests.TestYAMLMergeOfManyKeysPollsWithoutACharge;
var
  Aliased, Base, Merged: string;
  I, Plain, PlainFree: Integer;
  Parser: TGocciaYAMLParser;
begin
  Base := 'base: &b' + #10;
  for I := 0 to DATA_WORK_POLL_NODES * 2 do
    Base := Base + '  k' + IntToStr(I) + ': 1' + #10;
  // the same events, so the same charges, but for the merge
  Aliased := Base + 'copy:' + #10 + '  z: *b' + #10;
  Merged := Base + 'copy:' + #10 + '  <<: *b' + #10;
  Parser := TGocciaYAMLParser.Create;
  try
    BeginCountingPolls(0);
    try
      Parser.Parse(Aliased).Free;
      Plain := GChargedPolls;
      PlainFree := GFreePolls;
      GChargedPolls := 0;
      GFreePolls := 0;
      Parser.Parse(Merged).Free;
    finally
      EndCountingPolls;
    end;
    // 2,049 keys listed and 2,049 copied: a look at the limits per 1,024 of
    // each, and the count the events make
    Expect<Integer>(GChargedPolls).ToBe(Plain);
    Expect<Integer>(GFreePolls - PlainFree).ToBe(4);
  finally
    Parser.Free;
  end;
end;

procedure TDataTreeTests.TestOwnKeysPollsWithoutACharge;
var
  I: Integer;
  Keys: TArray<string>;
  Root: TGocciaDataNode;
  Tree: TGocciaDataTree;
begin
  Tree := TGocciaDataTree.Create;
  try
    Root := Tree.NewObject;
    for I := DATA_WORK_POLL_NODES * 2 downto 0 do
      Root.SetProperty(IntToStr(I), Tree.NewNull);
    BeginCountingPolls(0);
    try
      Keys := Root.OwnKeys;
    finally
      EndCountingPolls;
    end;
    Expect<Integer>(Length(Keys)).ToBe(DATA_WORK_POLL_NODES * 2 + 1);
    Expect<string>(Keys[0]).ToBe('0');
    // 2,049 keys listed, and the index keys' text written: a look at the
    // limits per 1,024 of each, and no charge
    Expect<Integer>(GChargedPolls).ToBe(0);
    Expect<Integer>(GFreePolls).ToBe(4);
  finally
    Tree.Free;
  end;
end;

{ a mapping of 3,000 keys, then a null key, a one-key merge or a key that is a
  sequence of 2,200 items: each walks keys or items many times 1,024, and the
  document charges what the same events charge with a plain key }
procedure TDataTreeTests.TestYAMLKeyWalksPollWithoutACharge;
const
  Lasts: array[0..3] of string = ('~: 2', '<<: {m: 1}', '? [SEQ]' + #10 + ': 2', '? [LONG]' + #10 + ': 2');
  WalkLooks: array[0..3] of Integer = (2, 2, 8, 6);
var
  Base, Items, Last, Long, Plain: string;
  Expected, I, PlainFree: Integer;
  Parser: TGocciaYAMLParser;
begin
  Base := '';
  for I := 0 to 2999 do
    Base := Base + 'k' + IntToStr(I) + ': 1' + #10;
  Items := '';
  for I := 0 to 2199 do
  begin
    if I > 0 then
      Items := Items + ', ';
    Items := Items + IntToStr(I);
  end;
  // a key that holds a string longer than DATA_WORK_POLL_CHARS: the scan of
  // its token is charged, building the key's canonical text is not
  Long := '"' + StringOfChar('x', 5000) + '"';
  Parser := TGocciaYAMLParser.Create;
  try
    for I := 0 to High(Lasts) do
    begin
      Last := StringReplace(StringReplace(Lasts[I], 'SEQ', Items, []), 'LONG', Long, []);
      // the same events with a plain key and value of the same kind
      if I = 3 then
        Plain := 'z: [' + Long + ']'
      else if I = 2 then
        Plain := 'z: [' + Items + ']'
      else if I = 1 then
        Plain := 'z: {m: 1}'
      else
        Plain := 'z: 2';
      BeginCountingPolls(0);
      try
        Parser.Parse(Base + Plain + #10).Free;
        Expected := GChargedPolls;
        PlainFree := GFreePolls;
        GChargedPolls := 0;
        GFreePolls := 0;
        Parser.Parse(Base + Last + #10).Free;
      finally
        EndCountingPolls;
      end;
      Expect<Integer>(GChargedPolls).ToBe(Expected);
      // the walks over the key look at the limits all the same: OwnKeys over
      // the 3,001 keys twice; and for a sequence key, its canonical string
      // and its identity, each once per container and once per 1,024 items
      // or 4,096 code units of a string
      Expect<Integer>(GFreePolls - PlainFree).ToBe(WalkLooks[I]);
    end;
  finally
    Parser.Free;
  end;
end;

{ a run of document end markers makes no event, and the event parser skips
  its tokens: the scanner looks at the limits every DATA_WORK_POLL_NODES
  tokens, uncharged, where comment lines of the same length make no token }
procedure TDataTreeTests.TestYAMLTokensWithoutEventsLookAtTheLimits;
var
  Comments, Markers: string;
  CommentFree, I: Integer;
  Parser: TGocciaYAMLParser;
begin
  Markers := '';
  Comments := '';
  for I := 1 to 3000 do
  begin
    Markers := Markers + '...' + #10;
    Comments := Comments + '# c' + #10;
  end;
  Parser := TGocciaYAMLParser.Create;
  try
    BeginCountingPolls(0);
    try
      Parser.Parse(Comments + 'a: 1' + #10).Free;
      CommentFree := GFreePolls;
      GFreePolls := 0;
      Parser.Parse(Markers + 'a: 1' + #10).Free;
    finally
      EndCountingPolls;
    end;
    // 3,000 markers and the document's few tokens
    Expect<Integer>(GFreePolls - CommentFree).ToBe(3000 div DATA_WORK_POLL_NODES);
  finally
    Parser.Free;
  end;
end;

{ each mapping a merge copies from a sequence goes on with the merge's one
  countdown: 700 small mappings make 2,800 steps, two looks at the limits,
  where a countdown restarted for each mapping would make none }
procedure TDataTreeTests.TestYAMLMergeOfASequenceSharesOneCountdown;
var
  Aliases: string;
  AliasedFree, I, Plain: Integer;
  Parser: TGocciaYAMLParser;
begin
  Aliases := '';
  for I := 1 to 700 do
  begin
    if I > 1 then
      Aliases := Aliases + ', ';
    Aliases := Aliases + '*m';
  end;
  Parser := TGocciaYAMLParser.Create;
  try
    BeginCountingPolls(0);
    try
      Parser.Parse('m: &m {a: 1, b: 2, c: 3}' + #10 + 'copy:' + #10 + '  z: [' + Aliases + ']' + #10).Free;
      Plain := GChargedPolls;
      AliasedFree := GFreePolls;
      GChargedPolls := 0;
      GFreePolls := 0;
      Parser.Parse('m: &m {a: 1, b: 2, c: 3}' + #10 + 'copy:' + #10 + '  <<: [' + Aliases + ']' + #10).Free;
    finally
      EndCountingPolls;
    end;
    Expect<Integer>(GChargedPolls).ToBe(Plain);
    Expect<Integer>(GFreePolls - AliasedFree).ToBe(2);
  finally
    Parser.Free;
  end;
end;

procedure TDataTreeTests.TestYAMLLongNumberIsChargedForItsDigits;
const
  Forms: array[0..4] of string = ('0o', '0x', '0b', '', '1.');
var
  Digits: string;
  I, Letters: Integer;
  Parser: TGocciaYAMLParser;
begin
  Digits := StringOfChar('0', DATA_WORK_POLL_CHARS * 3);
  Parser := TGocciaYAMLParser.Create;
  try
    BeginCountingPolls(0);
    try
      // a plain scalar of the same length that is no number: the scan alone
      Parser.Parse('a: ' + StringOfChar('x', Length(Digits) + 3) + #10).Free;
      Letters := GChargedPolls;
      for I := 0 to High(Forms) do
      begin
        GChargedPolls := 0;
        Parser.Parse('a: ' + Forms[I] + Digits + '1' + #10).Free;
        // three passes over the 12,289 digits check, strip and convert
        // them, each charged once per 4,096 code units
        Expect<Integer>(GChargedPolls - Letters).ToBe(9);
      end;
    finally
      EndCountingPolls;
    end;
  finally
    Parser.Free;
  end;
end;

{ past a signed 64-bit integer the three passes over the digits are charged as
  within one, and the conversion of the text looks at the limits as well, every
  2^20 digits }
procedure TDataTreeTests.TestYAMLNumberPast64BitsIsChargedForItsConversion;
const
  Forms: array[0..3] of string = ('0o', '0x', '0b', '');
  DIGIT_COUNT = 1 shl 21;
var
  Digits: string;
  I, Letters: Integer;
  Parser: TGocciaYAMLParser;
begin
  Digits := StringOfChar('1', DIGIT_COUNT);
  Parser := TGocciaYAMLParser.Create;
  try
    BeginCountingPolls(0);
    try
      for I := 0 to High(Forms) do
      begin
        // a plain scalar of the same length that is no number: the scan alone
        GChargedPolls := 0;
        Parser.Parse('a: ' + StringOfChar('x', Length(Forms[I]) + DIGIT_COUNT) +
          #10).Free;
        Letters := GChargedPolls;
        GChargedPolls := 0;
        Parser.Parse('a: ' + Forms[I] + Digits + #10).Free;
        Expect<Boolean>(GChargedPolls - Letters >
          3 * (DIGIT_COUNT div DATA_WORK_POLL_CHARS)).ToBe(True);
      end;
    finally
      EndCountingPolls;
    end;
  finally
    Parser.Free;
  end;
end;

begin
  TestRunnerProgram.AddSuite(TDataTreeTests.Create('Data Tree'));
  RunGocciaTests;
  ExitCode := TestResultToExitCode;
end.
