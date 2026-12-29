unit Goccia.RegExp.Compiler;

{$I Goccia.inc}

interface

uses
  SysUtils,

  Goccia.RegExp.&Program;

type
  TRegExpOpCode = (
    RX_CHAR          = 0,
    RX_CHAR_CLASS    = 1,
    RX_CHAR_CLASS_NEG = 2,
    RX_ANY           = 3,
    RX_SPLIT         = 4,
    RX_SPLIT_LAZY    = 5,
    RX_JUMP          = 6,
    RX_SAVE          = 7,
    RX_BACKREF       = 8,
    RX_ASSERT_START  = 9,
    RX_ASSERT_END    = 10,
    RX_ASSERT_WORD   = 11,
    RX_LOOKAHEAD     = 12,
    RX_LOOKBEHIND    = 13,
    RX_MATCH         = 14,
    RX_FAIL          = 15,
    RX_CLEAR_CAPTURES = 16,
    RX_REPEAT_ENTER  = 17,
    RX_REPEAT_CHECK  = 18,
    RX_CAPTURE_UNDEFINED_JUMP = 19,
    RX_STRING_SET    = 20
  );

const
  BACKREF_STRICT_FLAG = $800000;
  BACKREF_ICASE_FLAG = $400000;
  BACKREF_UNICODE_FLAG = $200000;
  BACKREF_INDEX_MASK = $1FFFFF;
  LOOK_NEGATED_FLAG = $800000;
  LOOK_TARGET_MASK = $7FFFFF;
  WORD_ASSERT_NEGATED_FLAG = $1;
  WORD_ASSERT_ICASE_FLAG = $2;
  CLEAR_CAPTURE_COUNT_BITS = 12;
  CLEAR_CAPTURE_COUNT_MASK = (1 shl CLEAR_CAPTURE_COUNT_BITS) - 1;
  // The compiler copies a quantified body once per counted iteration and
  // instructions address each other with 24-bit operands, so a count above
  // 2^24 - 1 cannot be compiled.
  REGEXP_MAX_QUANTIFIER_BOUND = $FFFFFF;
  // An instruction is an 8-bit opcode and a 24-bit operand. Jump and split
  // targets are instruction indices, so a program holds at most this many
  // instructions; a lookaround target has one bit less (LOOK_TARGET_MASK).
  REGEXP_MAX_OPERAND = $FFFFFF;
  REGEXP_MAX_PROGRAM_LENGTH = REGEXP_MAX_OPERAND;
  // The characters read and instructions written between two calls of a
  // compile's step (TRegExpCompileStep).
  REGEXP_STEP_WORK = 4096;
  SErrorRegExpTooLarge = 'Invalid regular expression: regular expression too large';
  // A group, lookaround or nested class past Goccia.NestingLimit's
  // MAX_NESTING_DEPTH.
  SErrorRegExpNestingLimit = 'Invalid regular expression: nesting exceeds the supported limit of %d levels';
  SErrorRegExpNestingStack = 'Invalid regular expression: nesting is too deep for the native stack that is left';

var
  // ES2026 B.1.2 SourceCharacterIdentityEscape: without the u or v flag, a
  // pattern with no group name reads \k as the identity escape k, so
  // /\k<4>/ matches "k<4>". Off by default, where a malformed \k<name> is a
  // SyntaxError; an embedder that follows Annex B turns it on.
  RegExpIdentityK: Boolean = False;

type
  { A limit of the compiler, not a SyntaxError of the pattern: how large its
    program is, how deep it nests, or a repetition count. Its own class, so
    that a caller tells it apart by its kind, never by the message, which
    quotes the pattern. }
  ERegExpLimit = class(EConvertError);
  { A repetition count beyond what the compiler copies. A literal that has one
    is no early error (it throws when it is evaluated). }
  ERegExpQuantifierLimit = class(ERegExpLimit);

  TRegExpWorkspaceCheck = procedure(const ABytes: Int64);
  { A look at the caller's limits, made every REGEXP_STEP_WORK characters the
    compile reads or instructions it writes; it stops the compile by raising. }
  TRegExpCompileStep = procedure;

{ AStep, when given, is called as TRegExpCompileStep says; every caller that
  leaves it out compiles exactly as before.
  AMatchCodePoints, for a pattern compiled without the u or v flag, makes the
  program take a surrogate pair as one character, as the u flag would, while
  the pattern keeps the syntax, the errors and the case folding it has without
  the flag: a pair in the pattern, written as text or as two \uXXXX escapes,
  is one character that a quantifier or a class range takes whole, the
  program steps over a pair of the subject as one, and an unpaired surrogate
  is one character that never matches half of a pair. A pattern and a subject
  without surrogates match exactly as they do without it. The sandbox shell's
  grep and sed compile their patterns this way; scripts never do. }
function CompileRegExp(const APattern, AFlags: string;
  const ACheckWorkspace: TRegExpWorkspaceCheck = nil;
  const AStep: TRegExpCompileStep = nil;
  const AMatchCodePoints: Boolean = False): TRegExpProgram;
{ An instruction word for AOp with operand AOperand. Raises EConvertError
  (a SyntaxError for the pattern) when AOperand does not fit in the 24-bit
  operand, instead of losing its high bits. }
function EncodeRegExpInstruction(const AOp: TRegExpOpCode;
  const AOperand: Integer): UInt32; inline;

implementation

uses
  Math,

  Goccia.Identifier,
  Goccia.NestingLimit,
  Goccia.OrderedStringMap,
  Goccia.RegExp.Engine,
  Goccia.RegExp.UnicodeData,
  Goccia.TextEncoding,
  Goccia.TextSemantics,
  Goccia.UnicodeICU;

type
  TModifierState = record
    IgnoreCase: Boolean;
    Multiline: Boolean;
    DotAll: Boolean;
  end;

  TRegExpTermCode = record
    Code: array of UInt32;
    Length: Integer;
    OriginalStart: Integer;
  end;

  // The named groups that share one name: the first and last positions in
  // FNamedGroups, in source order, and how many there are. The groups between
  // them are chained through FNamedGroupNext.
  TRegExpNameEntry = record
    First: Integer;
    Last: Integer;
    Count: Integer;
  end;

  // The buffers of MAX_CHAR_RANGES ranges that compiling a class works in. No
  // routine that uses one is called again, by whatever path, before it is done.
  TRegExpRangeBuffer = (rbClass, rbProperty, rbComplement);

  TRegExpClassContents = record
    Ranges: array of TRegExpCharRange;
    RangeCount: Integer;
    Strings: array of TRegExpStringSequence;
    StringCount: Integer;
    CodePointBytes: Int64;
  end;

  TRegExpCompiler = class;

  TRegExpNameIndex = class(TOrderedStringMap<Integer>)
  private
    FCompiler: TRegExpCompiler;
  protected
    procedure RequireStorageBytes(const ABytes, ANewBytes: Int64;
      const APendingValue: Integer); override;
  public
    constructor Create(const ACompiler: TRegExpCompiler);
  end;

  TRegExpCompiler = class
  private
    FPattern: string;
    FPos: Integer;
    FCode: TRegExpCodeArray;
    FCodeLen: Integer;
    FCheckWorkspace: TRegExpWorkspaceCheck;
    FStep: TRegExpCompileStep;
    { the characters and instructions left before the next call of FStep }
    FStepCountdown: Integer;
    FTableBytes: Int64;
    FCharClasses: TRegExpCharClassArray;
    FStringSets: TRegExpStringSetArray;
    FCaptureCount: Integer;
    // The named groups the pre-scan found, in source order. The array grows
    // geometrically while FNamedGroupCount counts the used part; the pre-scan
    // trims it to that count.
    FNamedGroups: TGocciaRegExpNamedGroups;
    FNamedGroupCount: Integer;
    // For each position in FNamedGroups, the next position with the same name
    // or -1.
    FNamedGroupNext: array of Integer;
    // For each position in FNamedGroups, the group's node in the tree below.
    FNamedGroupPathNode: array of Integer;
    // The tree of the pattern's groups and alternatives, as far as named
    // groups need it: a group node is a group or lookaround (the pattern
    // itself is the root), and its children are the alternatives of its
    // disjunction; an alternative node's children are the groups directly in
    // it. Two groups can take part in one match unless their paths part below
    // a group node, into different alternatives (ES2026 §22.2.1.1
    // MightBothParticipate). Nodes are added only when a named group needs
    // them, so a group shares the nodes of the groups before it and costs the
    // nodes that changed, never a copy of the whole path.
    FPathParent: array of Integer;
    FPathIsGroup: array of Boolean;
    FPathNodeCount: Integer;
    // Name -> index into FNameEntries, so a name is found, and a duplicate
    // name checked, without scanning every group.
    FNameIndex: TRegExpNameIndex;
    FNameEntries: array of TRegExpNameEntry;
    FNameEntryCount: Integer;
    FAltStack: array of Integer;
    FAltStackDepth: Integer;
    // Allocated on first use and kept until the pattern is compiled. They are
    // on the heap because a thread's stack can be as small as 128 KiB.
    FRangeBuffers: array[TRegExpRangeBuffer] of TRegExpCharRangeArray;
    FModifier: TModifierState;
    FUnicode: Boolean;
    { a repetition count beyond REGEXP_MAX_QUANTIFIER_BOUND was read: Compile
      raises ERegExpQuantifierLimit once the rest of the pattern has compiled,
      so a syntax error anywhere in the pattern is reported as one (#3122) }
    FQuantifierLimitHit: Boolean;
    FUnicodeSets: Boolean;
    // CompileRegExp's AMatchCodePoints: the program reads code points, as
    // FUnicode's does, with FUnicode's syntax and case folding left off.
    FMatchCodePoints: Boolean;
    FPreScanCaptureCount: Integer;
    FPendingCodeUnit: Integer;
    FBackward: Boolean;
    // Groups, lookarounds and nested classes open at the current position.
    // Each is compiled by a recursive call, so the pattern compiles on the
    // native stack as deep as it nests.
    FNestingDepth: Integer;
    procedure EnterNesting; {$IFDEF FPC}inline;{$ENDIF}
    procedure LeaveNesting; {$IFDEF FPC}inline;{$ENDIF}
    function Peek: Char;
    function PeekAt(AOffset: Integer): Char;
    function AtEnd: Boolean;
    function HasBracedQuantifierAtCurrentPosition: Boolean;
    procedure CountStep; {$IFDEF FPC}inline;{$ENDIF}
    function Advance: Char;
    function Match(C: Char): Boolean;
    procedure Emit(AInstr: UInt32);
    procedure CheckWorkspace(const AAdditionalBytes: Int64);
    procedure CheckTableResize(const AOldCapacity, ANewCapacity, AItemSize: Integer);
    procedure GrowCode(const ACapacity: Integer);
    function EmitHole: Integer;
    procedure PatchHole(AIndex: Integer; ATarget: Integer);
    function CurrentPC: Integer;
    function EncodeOp(AOp: TRegExpOpCode): UInt32;
    function EncodeOpBx(AOp: TRegExpOpCode; ABx: Integer): UInt32;
    procedure AddCapture;
    function AddCharClass(const ARanges: array of TRegExpCharRange;
      const ACount: Integer = -1): Integer;
    function AddStringSet(var AContents: TRegExpClassContents): Integer;
    procedure EmitRawCharClassRanges(const ARanges: array of TRegExpCharRange;
      ANegated: Boolean);
    procedure CompilePattern;
    procedure CompileDisjunction;
    procedure CompileAlternative;
    procedure CompileTerm;
    procedure CompileAtom;
    procedure CompileQuantifier(AAtomStart: Integer);
    procedure CompileCharacterClass;
    procedure CompileUnicodeSetsClass;
    procedure ParseClassSetExpression(var AContents: TRegExpClassContents;
      out AMayContainStrings: Boolean);
    function ParseClassSetOperand(var AContents: TRegExpClassContents;
      out AMayContainStrings: Boolean): Boolean;
    function ParseClassSetOperandMembers(var AContents: TRegExpClassContents;
      out AMayContainStrings: Boolean): Boolean;
    function FoldsClassSetOperands: Boolean;
    procedure SimpleCaseFoldClassContents(var AContents: TRegExpClassContents);
    function ParseClassSetCharacter: Cardinal;
    procedure ParseStringDisjunction(var AContents: TRegExpClassContents;
      out AMayContainStrings: Boolean);
    procedure InitClassContents(var AContents: TRegExpClassContents);
    procedure ClearClassContents(var AContents: TRegExpClassContents);
    procedure EnsureClassStringCapacity(var AContents: TRegExpClassContents);
    procedure AddClassString(var AContents: TRegExpClassContents;
      const ACodePoints: array of Cardinal; const ACount: Integer = -1);
    procedure MergeClassContents(var ADest, ASrc: TRegExpClassContents);
    procedure SortClassStringsByLength(var AContents: TRegExpClassContents);
    procedure FilterClassStrings(var ADest: TRegExpClassContents;
      const ARight: TRegExpClassContents; AKeepMatched: Boolean);
    procedure NeedRangeBuffer(const ABuffer: TRegExpRangeBuffer);
    procedure ComplementContents(var AContents: TRegExpClassContents);
    procedure ApplyClassSetOp(var ADest: TRegExpClassContents;
      const ARight: TRegExpClassContents; AIsIntersect: Boolean);
    procedure CompileEscape(var ARanges: array of TRegExpCharRange; var ARangeCount: Integer);
    procedure CompileEscapeAtom;
    procedure CompileGroup;
    procedure CompileModifierGroup;
    function ParseGroupName: string;
    function ParseUnicodeEscape: Cardinal;
    function ParseLegacyOctal: Cardinal;
    function ParseUnicodeEscapeOrU: Cardinal;
    function ParseHexEscape(ADigits: Integer): Cardinal;
    function ParseQuantifierBound(out ADigits: string): Int64;
    procedure EmitCharMatch(ACodePoint: Cardinal);
    procedure EmitCharClassRanges(const ARanges: array of TRegExpCharRange;
      ARangeCount: Integer; ANegated: Boolean);
    procedure EmitClassContents(var AContents: TRegExpClassContents;
      ANegated: Boolean);
    procedure EmitClassMembers(var AContents: TRegExpClassContents;
      const ANegated: Boolean; const AMultiStringCount: Integer);
    procedure AddBuiltinCharClass(AEscapeChar: Char; var ARanges: array of TRegExpCharRange; var ARangeCount: Integer);
    procedure AddWordCharacterRanges(var ARanges: array of TRegExpCharRange; var ARangeCount: Integer);
    procedure AddCaseFoldedWordComplementRanges(var ARanges: array of TRegExpCharRange; var ARangeCount: Integer);
    procedure AddRange(var ARanges: array of TRegExpCharRange; var ARangeCount: Integer; ALo, AHi: Cardinal);
    procedure EmitUnicodePropertyClass(const APropertyName: string; ANegated: Boolean);
    procedure GetUnicodePropertyRanges(const APropertyName: string; var ARanges: array of TRegExpCharRange; var ARangeCount: Integer);
    function IsStringProperty(const APropertyName: string): Boolean;
    procedure GetStringPropertySequences(const APropertyName: string;
      var AContents: TRegExpClassContents);
    function ReadCodePoint: Cardinal;
    function EscapedCodePoint(const AFirst: Char): Cardinal;
    procedure EnsureCodeCapacity(ANeeded: Integer);
    procedure EmitBody(const ABody: array of UInt32; ALen: Integer);
    procedure EmitBodyAt(const ABody: array of UInt32; ALen: Integer;
      AOrigStart: Integer);
    procedure ValidateNamedGroups;
    procedure PreScanNamedGroups;
    procedure AddNamedGroup(const AName: string; AGroupIndex: Integer;
      var AGroupNodes, AAltNodes: array of Integer; ADepth: Integer);
    function NewPathNode(AParent: Integer; AIsGroup: Boolean): Integer;
    function FindNameEntry(const AName: string;
      out AEntry: TRegExpNameEntry): Boolean;
    procedure InsertSplitAt(APos: Integer);
    procedure EmitDuplicateNamedBackref(const AName: string;
      ABackrefFlags: Integer);
  public
    constructor Create(const APattern, AFlags: string;
      const ACheckWorkspace: TRegExpWorkspaceCheck;
      const AStep: TRegExpCompileStep = nil;
      const AMatchCodePoints: Boolean = False);
    destructor Destroy; override;
    function Compile: TRegExpProgram;
  end;

const
  // The ranges a class holds while it is read, before overlapping ones are
  // merged: past them AddRange and AddClassRange drop a range and a property
  // raises. A new Unicode version adds ranges to every property, so keep room:
  // [\p{L}\p{N}\p{Z}\p{RGI_Emoji}] has 2,052 in Unicode 18.0.0. That many ranges
  // take 32 KiB: use a TRegExpRangeBuffer, not an array on the stack.
  MAX_CHAR_RANGES = 4096;
  // More than \d, \w, \s and their complements have, case folding included.
  MAX_BUILTIN_CLASS_RANGES = 32;

procedure NormalizeRanges(var ARanges: array of TRegExpCharRange;
  var ARangeCount: Integer); forward;

function IsRegExpHexString(const AValue: string): Boolean;
var
  I: Integer;
begin
  if AValue = '' then
    Exit(False);
  for I := 1 to Length(AValue) do
    if not CharInSet(AValue[I], ['0'..'9', 'a'..'f', 'A'..'F']) then
      Exit(False);
  Result := True;
end;

function DecodeRegExpGroupNameUnicodeEscape(const AText: string;
  var AIndex: Integer): Cardinal;
var
  CodePoint: Cardinal;
  HexStart: Integer;
  HexStr: string;
  LowSurrogate: Cardinal;
begin
  if (AIndex + 1 > Length(AText)) or (AText[AIndex] <> '\') or
     (AText[AIndex + 1] <> 'u') then
    raise EConvertError.Create('Invalid Unicode escape in group name');

  Inc(AIndex, 2);
  if (AIndex <= Length(AText)) and (AText[AIndex] = '{') then
  begin
    Inc(AIndex);
    HexStart := AIndex;
    while (AIndex <= Length(AText)) and (AText[AIndex] <> '}') do
      Inc(AIndex);
    if AIndex > Length(AText) then
      raise EConvertError.Create('Unterminated Unicode escape in group name');
    HexStr := Copy(AText, HexStart, AIndex - HexStart);
    if not IsRegExpHexString(HexStr) then
      raise EConvertError.Create('Invalid Unicode escape in group name');
    Inc(AIndex);
  end
  else
  begin
    if AIndex + 3 > Length(AText) then
      raise EConvertError.Create('Invalid Unicode escape in group name');
    HexStr := Copy(AText, AIndex, 4);
    if not IsRegExpHexString(HexStr) then
      raise EConvertError.Create('Invalid Unicode escape in group name');
    Inc(AIndex, 4);
  end;

  CodePoint := StrToInt('$' + HexStr);
  if (CodePoint >= $D800) and (CodePoint <= $DBFF) and
     (AIndex + 5 <= Length(AText)) and (AText[AIndex] = '\') and
     (AText[AIndex + 1] = 'u') then
  begin
    HexStr := Copy(AText, AIndex + 2, 4);
    if IsRegExpHexString(HexStr) then
    begin
      LowSurrogate := StrToInt('$' + HexStr);
      if (LowSurrogate >= $DC00) and (LowSurrogate <= $DFFF) then
      begin
        CodePoint := $10000 + ((CodePoint - $D800) shl 10) +
          (LowSurrogate - $DC00);
        Inc(AIndex, 6);
      end;
    end;
  end;
  if CodePoint > $10FFFF then
    raise EConvertError.Create('Unicode escape out of range in group name');

  Result := CodePoint;
end;

function ReadRegExpGroupNameLiteralCodePoint(const AText: string;
  var AIndex: Integer): Cardinal;
var
  ByteLength: Integer;
  CodePoint: Cardinal;
  LowSurrogate: Cardinal;
  LowSurrogateByteLength: Integer;
begin
  if not TryReadCodePointAtAllowSurrogates(AText, AIndex, CodePoint,
     ByteLength) then
  begin
    Result := Ord(AText[AIndex]);
    Inc(AIndex);
    Exit;
  end;

  Inc(AIndex, ByteLength);
  if (CodePoint >= $D800) and (CodePoint <= $DBFF) and
     TryReadCodePointAtAllowSurrogates(AText, AIndex, LowSurrogate,
       LowSurrogateByteLength) and
     (LowSurrogate >= $DC00) and (LowSurrogate <= $DFFF) then
  begin
    Inc(AIndex, LowSurrogateByteLength);
    CodePoint := $10000 + ((CodePoint - $D800) shl 10) +
      (LowSurrogate - $DC00);
  end;

  Result := CodePoint;
end;

procedure ValidateRegExpGroupNameCodePoint(ACodePoint: Cardinal;
  AAtStart: Boolean);
begin
  if AAtStart then
  begin
    if not IsIdentifierStartCodePoint(ACodePoint) then
      raise EConvertError.Create('Invalid group name');
  end
  else if not IsIdentifierPartCodePoint(ACodePoint) then
    raise EConvertError.Create('Invalid group name');
end;

function DecodeRegExpGroupName(const ARawName: string): string;
var
  CodePoint: Cardinal;
  I: Integer;
  AtStart: Boolean;
begin
  if ARawName = '' then
    raise EConvertError.Create('Invalid group name');

  Result := '';
  I := 1;
  AtStart := True;
  while I <= Length(ARawName) do
  begin
    if (ARawName[I] = '\') and (I + 1 <= Length(ARawName)) and
       (ARawName[I + 1] = 'u') then
      CodePoint := DecodeRegExpGroupNameUnicodeEscape(ARawName, I)
    else
      CodePoint := ReadRegExpGroupNameLiteralCodePoint(ARawName, I);

    ValidateRegExpGroupNameCodePoint(CodePoint, AtStart);
    Result := Result + Goccia.TextEncoding.CodePointToUTF16(CodePoint);
    AtStart := False;
  end;
end;

constructor TRegExpNameIndex.Create(const ACompiler: TRegExpCompiler);
begin
  inherited Create;
  FCompiler := ACompiler;
end;

procedure TRegExpNameIndex.RequireStorageBytes(const ABytes, ANewBytes: Int64;
  const APendingValue: Integer);
begin
  // CheckWorkspace also counts both arrays currently held by this map.
  FCompiler.CheckWorkspace(ANewBytes);
end;

constructor TRegExpCompiler.Create(const APattern, AFlags: string;
  const ACheckWorkspace: TRegExpWorkspaceCheck;
  const AStep: TRegExpCompileStep; const AMatchCodePoints: Boolean);
begin
  inherited Create;
  FCheckWorkspace := ACheckWorkspace;
  FStep := AStep;
  FStepCountdown := REGEXP_STEP_WORK;
  FPattern := APattern;
  FPos := 1;
  FCodeLen := 0;
  GrowCode(256);
  SetLength(FCharClasses, 0);
  SetLength(FStringSets, 0);
  FCaptureCount := 0;
  SetLength(FNamedGroups, 0);
  FNamedGroupCount := 0;
  SetLength(FNamedGroupNext, 0);
  SetLength(FNamedGroupPathNode, 0);
  SetLength(FPathParent, 0);
  SetLength(FPathIsGroup, 0);
  FPathNodeCount := 0;
  FNameIndex := TRegExpNameIndex.Create(Self);
  SetLength(FNameEntries, 0);
  FNameEntryCount := 0;
  SetLength(FAltStack, 64);
  FAltStackDepth := 0;
  FAltStack[0] := 0;
  FModifier.IgnoreCase := HasRegExpFlag(AFlags, 'i');
  FModifier.Multiline := HasRegExpFlag(AFlags, 'm');
  FModifier.DotAll := HasRegExpFlag(AFlags, 's');
  FUnicodeSets := HasRegExpFlag(AFlags, 'v');
  FUnicode := HasRegExpFlag(AFlags, 'u') or FUnicodeSets;
  FMatchCodePoints := AMatchCodePoints and not FUnicode;
  FPreScanCaptureCount := 0;
  FPendingCodeUnit := -1;
  FBackward := False;
end;

destructor TRegExpCompiler.Destroy;
begin
  FNameIndex.Free;
  inherited Destroy;
end;

function TRegExpCompiler.Peek: Char;
begin
  if FPendingCodeUnit >= 0 then
    Exit(#1);
  if FPos <= Length(FPattern) then
    Result := FPattern[FPos]
  else
    Result := #0;
end;

function TRegExpCompiler.PeekAt(AOffset: Integer): Char;
var
  Idx: Integer;
begin
  if FPendingCodeUnit >= 0 then
  begin
    if AOffset = 0 then
      Exit(#1);
    Dec(AOffset);
  end;
  Idx := FPos + AOffset;
  if (Idx >= 1) and (Idx <= Length(FPattern)) then
    Result := FPattern[Idx]
  else
    Result := #0;
end;

function TRegExpCompiler.AtEnd: Boolean;
begin
  Result := (FPendingCodeUnit < 0) and (FPos > Length(FPattern));
end;

procedure TRegExpCompiler.CountStep;
begin
  Dec(FStepCountdown);
  if FStepCountdown <= 0 then
  begin
    FStepCountdown := REGEXP_STEP_WORK;
    if Assigned(FStep) then
      FStep();
  end;
end;

function TRegExpCompiler.Advance: Char;
begin
  CountStep;
  Result := Peek;
  Inc(FPos);
end;

function TRegExpCompiler.Match(C: Char): Boolean;
begin
  if Peek = C then
  begin
    Inc(FPos);
    Result := True;
  end
  else
    Result := False;
end;

// The raise lives here so that EncodeRegExpInstruction, which runs once per
// emitted instruction, can be inlined: in FPC 3.2.2 a function that raises
// gets a full frame and is not inlined (docs/core-patterns.md, "Managed
// Locals on Hot Paths").
type
  { the program past the compiler's size: Compile tells it apart from a syntax error, as a program it meets after a
    count past the limit is the limit's (#3122) }
  ERegExpTooLarge = class(ERegExpLimit);

procedure RaiseRegExpTooLarge;
begin
  raise ERegExpTooLarge.Create(SErrorRegExpTooLarge);
end;

procedure RaiseRegExpNestingLimit(const ADepth: Integer);
begin
  if ADepth > MAX_NESTING_DEPTH then
    raise ERegExpLimit.CreateFmt(SErrorRegExpNestingLimit, [MAX_NESTING_DEPTH]);
  raise ERegExpLimit.Create(SErrorRegExpNestingStack);
end;

procedure TRegExpCompiler.EnterNesting;
begin
  Inc(FNestingDepth);
  if NestingDepthExceeded(FNestingDepth) then
    RaiseRegExpNestingLimit(FNestingDepth);
end;

procedure TRegExpCompiler.LeaveNesting;
begin
  Dec(FNestingDepth);
end;

function EncodeRegExpInstruction(const AOp: TRegExpOpCode;
  const AOperand: Integer): UInt32;
begin
  if (AOperand < 0) or (AOperand > REGEXP_MAX_OPERAND) then
    RaiseRegExpTooLarge;
  Result := UInt32(Ord(AOp)) or (UInt32(AOperand) shl 8);
end;

procedure TRegExpCompiler.Emit(AInstr: UInt32);
begin
  CountStep;
  if FCodeLen >= REGEXP_MAX_PROGRAM_LENGTH then
    RaiseRegExpTooLarge;
  if FCodeLen >= Length(FCode) then
    GrowCode(FCodeLen * 2 + 16);
  FCode[FCodeLen] := AInstr;
  Inc(FCodeLen);
end;

procedure TRegExpCompiler.CheckWorkspace(const AAdditionalBytes: Int64);
var
  Bytes: Int64;
begin
  if Assigned(FCheckWorkspace) then
  begin
    Bytes := Int64(Length(FCode)) * SizeOf(UInt32) + FTableBytes + AAdditionalBytes;
    if FNameIndex <> nil then Inc(Bytes, FNameIndex.StorageBytes);
    FCheckWorkspace(Bytes);
  end;
end;

procedure TRegExpCompiler.CheckTableResize(const AOldCapacity, ANewCapacity, AItemSize: Integer);
begin
  CheckWorkspace(Int64(ANewCapacity) * AItemSize);
  Inc(FTableBytes, Int64(ANewCapacity - AOldCapacity) * AItemSize);
end;

procedure TRegExpCompiler.NeedRangeBuffer(const ABuffer: TRegExpRangeBuffer);
begin
  if Length(FRangeBuffers[ABuffer]) > 0 then Exit;
  CheckTableResize(0, MAX_CHAR_RANGES, SizeOf(TRegExpCharRange));
  SetLength(FRangeBuffers[ABuffer], MAX_CHAR_RANGES);
end;

procedure TRegExpCompiler.GrowCode(const ACapacity: Integer);
begin
  CheckWorkspace(Int64(ACapacity) * SizeOf(UInt32));
  SetLength(FCode, ACapacity);
end;

function TRegExpCompiler.EmitHole: Integer;
begin
  Result := FCodeLen;
  Emit(0);
end;

procedure TRegExpCompiler.PatchHole(AIndex: Integer; ATarget: Integer);
var
  Op: TRegExpOpCode;
begin
  Op := TRegExpOpCode(FCode[AIndex] and $FF);
  FCode[AIndex] := EncodeRegExpInstruction(Op, ATarget);
end;

function TRegExpCompiler.CurrentPC: Integer;
begin
  Result := FCodeLen;
end;

function TRegExpCompiler.EncodeOp(AOp: TRegExpOpCode): UInt32;
begin
  Result := UInt32(Ord(AOp));
end;

// A lookaround's operand holds its end target in the low 23 bits and the
// negation flag in the top bit.
function EncodeLookaroundInstruction(const AOp: TRegExpOpCode;
  const ATarget: Integer; const ANegated: Boolean): UInt32;
begin
  if (ATarget < 0) or (ATarget > LOOK_TARGET_MASK) then
    RaiseRegExpTooLarge;
  if ANegated then
    Result := EncodeRegExpInstruction(AOp, ATarget or LOOK_NEGATED_FLAG)
  else
    Result := EncodeRegExpInstruction(AOp, ATarget);
end;

// A back reference's operand holds the group index in BACKREF_INDEX_MASK.
procedure TRegExpCompiler.AddCapture;
begin
  if FCaptureCount >= BACKREF_INDEX_MASK then
    RaiseRegExpTooLarge;
  Inc(FCaptureCount);
end;

function TRegExpCompiler.EncodeOpBx(AOp: TRegExpOpCode; ABx: Integer): UInt32;
begin
  Result := EncodeRegExpInstruction(AOp, ABx);
end;

function TRegExpCompiler.AddCharClass(
  const ARanges: array of TRegExpCharRange; const ACount: Integer): Integer;
var
  I: Integer;
  Page: Integer;
  PageLo: Cardinal;
  RangeCount: Integer;
  RangeIndex: Integer;
  Normalized: TRegExpCharRangeArray;
  ClassBytes: Int64;
begin
  Result := Length(FCharClasses);
  if ACount < 0 then RangeCount := Length(ARanges) else RangeCount := ACount;
  CheckWorkspace(Int64(RangeCount) * SizeOf(TRegExpCharRange));
  SetLength(Normalized, RangeCount);
  for I := 0 to RangeCount - 1 do
    Normalized[I] := ARanges[I];
  NormalizeRanges(Normalized, RangeCount);
  ClassBytes := SizeOf(TRegExpCharClass) + Int64(RangeCount) * SizeOf(TRegExpCharRange);
  if RangeCount > 8 then Inc(ClassBytes, REGEXP_CHAR_CLASS_PAGE_COUNT * SizeOf(Integer));
  CheckWorkspace(ClassBytes + Int64(Result) * SizeOf(TRegExpCharClass) +
    Int64(Length(Normalized)) * SizeOf(TRegExpCharRange));
  Inc(FTableBytes, ClassBytes);
  SetLength(FCharClasses, Result + 1);
  SetLength(FCharClasses[Result].Ranges, RangeCount);
  for I := 0 to RangeCount - 1 do
    FCharClasses[Result].Ranges[I] := Normalized[I];
  if RangeCount > 8 then
  begin
    SetLength(FCharClasses[Result].PageFirstRange,
      REGEXP_CHAR_CLASS_PAGE_COUNT);
    RangeIndex := 0;
    for Page := 0 to REGEXP_CHAR_CLASS_PAGE_COUNT - 1 do
    begin
      PageLo := Cardinal(Page) shl REGEXP_CHAR_CLASS_PAGE_BITS;
      while (RangeIndex < RangeCount) and
            (FCharClasses[Result].Ranges[RangeIndex].Hi < PageLo) do
        Inc(RangeIndex);
      FCharClasses[Result].PageFirstRange[Page] := RangeIndex;
    end;
  end
  else
    SetLength(FCharClasses[Result].PageFirstRange, 0);
end;

function TRegExpCompiler.AddStringSet(
  var AContents: TRegExpClassContents): Integer;
var
  I, StringIndex: Integer;
  SetBytes: Int64;
begin
  Result := Length(FStringSets);
  SetBytes := SizeOf(TRegExpStringSet) + Int64(AContents.StringCount) * SizeOf(TRegExpStringSequence);
  CheckWorkspace(SetBytes + Int64(Result) * SizeOf(TRegExpStringSet));
  Inc(FTableBytes, SetBytes);
  SetLength(FStringSets, Result + 1);

  FStringSets[Result].CharClassIndex := AddCharClass(AContents.Ranges, AContents.RangeCount);
  // String sets exist only under v, where i stores the strings folded
  // (SimpleCaseFoldClassContents) and the ranges closed under folding.
  FStringSets[Result].IgnoreCase := FModifier.IgnoreCase;

  SetLength(FStringSets[Result].Strings, AContents.StringCount);
  StringIndex := 0;
  for I := AContents.StringCount - 1 downto 0 do
    if Length(AContents.Strings[I].CodePoints) > 1 then
    begin
      FStringSets[Result].Strings[StringIndex] := AContents.Strings[I];
      // The program keeps this array when the parser's contents are cleared.
      Dec(AContents.CodePointBytes, Int64(Length(AContents.Strings[I].CodePoints)) * SizeOf(Cardinal));
      Inc(StringIndex);
    end;
  if StringIndex < AContents.StringCount then
    CheckTableResize(AContents.StringCount, StringIndex, SizeOf(TRegExpStringSequence));
  SetLength(FStringSets[Result].Strings, StringIndex);
end;

procedure TRegExpCompiler.EmitCharMatch(ACodePoint: Cardinal);
var
  Ranges: array[0..1] of TRegExpCharRange;
begin
  if FModifier.IgnoreCase then
  begin
    Ranges[0].Lo := ACodePoint;
    Ranges[0].Hi := ACodePoint;
    EmitCharClassRanges(Ranges, 1, False);
    Exit;
  end;
  Emit(EncodeOpBx(RX_CHAR, Integer(ACodePoint)));
end;

procedure TRegExpCompiler.AddRange(var ARanges: array of TRegExpCharRange;
  var ARangeCount: Integer; ALo, AHi: Cardinal);
begin
  if ARangeCount >= Length(ARanges) then
    Exit;
  ARanges[ARangeCount].Lo := ALo;
  ARanges[ARangeCount].Hi := AHi;
  Inc(ARangeCount);
end;

procedure TRegExpCompiler.AddWordCharacterRanges(
  var ARanges: array of TRegExpCharRange; var ARangeCount: Integer);
begin
  AddRange(ARanges, ARangeCount, Ord('0'), Ord('9'));
  AddRange(ARanges, ARangeCount, Ord('A'), Ord('Z'));
  AddRange(ARanges, ARangeCount, Ord('_'), Ord('_'));
  AddRange(ARanges, ARangeCount, Ord('a'), Ord('z'));
end;

procedure TRegExpCompiler.AddBuiltinCharClass(AEscapeChar: Char;
  var ARanges: array of TRegExpCharRange; var ARangeCount: Integer);
begin
  case AEscapeChar of
    'd':
      AddRange(ARanges, ARangeCount, Ord('0'), Ord('9'));
    'D':
      begin
        AddRange(ARanges, ARangeCount, 0, Ord('0') - 1);
        AddRange(ARanges, ARangeCount, Ord('9') + 1, $10FFFF);
      end;
    'w':
      AddWordCharacterRanges(ARanges, ARangeCount);
    'W':
      begin
        if FModifier.IgnoreCase and FUnicode then
          AddCaseFoldedWordComplementRanges(ARanges, ARangeCount)
        else
        begin
          AddRange(ARanges, ARangeCount, 0, Ord('0') - 1);
          AddRange(ARanges, ARangeCount, Ord('9') + 1, Ord('A') - 1);
          AddRange(ARanges, ARangeCount, Ord('Z') + 1, Ord('_') - 1);
          AddRange(ARanges, ARangeCount, Ord('_') + 1, Ord('a') - 1);
          AddRange(ARanges, ARangeCount, Ord('z') + 1, $10FFFF);
        end;
      end;
    's':
      begin
        AddRange(ARanges, ARangeCount, $09, $0D);
        AddRange(ARanges, ARangeCount, $20, $20);
        AddRange(ARanges, ARangeCount, $A0, $A0);
        AddRange(ARanges, ARangeCount, $1680, $1680);
        AddRange(ARanges, ARangeCount, $2000, $200A);
        AddRange(ARanges, ARangeCount, $2028, $2029);
        AddRange(ARanges, ARangeCount, $202F, $202F);
        AddRange(ARanges, ARangeCount, $205F, $205F);
        AddRange(ARanges, ARangeCount, $3000, $3000);
        AddRange(ARanges, ARangeCount, $FEFF, $FEFF);
      end;
    'S':
      begin
        AddRange(ARanges, ARangeCount, 0, $08);
        AddRange(ARanges, ARangeCount, $0E, $1F);
        AddRange(ARanges, ARangeCount, $21, $9F);
        AddRange(ARanges, ARangeCount, $A1, $167F);
        AddRange(ARanges, ARangeCount, $1681, $1FFF);
        AddRange(ARanges, ARangeCount, $200B, $2027);
        AddRange(ARanges, ARangeCount, $202A, $202E);
        AddRange(ARanges, ARangeCount, $2030, $205E);
        AddRange(ARanges, ARangeCount, $2060, $2FFF);
        AddRange(ARanges, ARangeCount, $3001, $FEFE);
        AddRange(ARanges, ARangeCount, $FF00, $10FFFF);
      end;
  end;
end;

const
  // ECMA-262 Table "Binary Unicode property aliases": the only names a lone \p{...} may use, exactly as written
  // (ICU, which the lookup falls back to, matches names loosely: case, spaces and underscores ignored)
  RegExpBinaryProperties: array[0..97] of string = (
    'ASCII', 'ASCII_Hex_Digit', 'AHex', 'Alphabetic', 'Alpha', 'Any', 'Assigned', 'Bidi_Control', 'Bidi_C',
    'Bidi_Mirrored', 'Bidi_M', 'Case_Ignorable', 'CI', 'Cased', 'Changes_When_Casefolded', 'CWCF',
    'Changes_When_Casemapped', 'CWCM', 'Changes_When_Lowercased', 'CWL', 'Changes_When_NFKC_Casefolded', 'CWKCF',
    'Changes_When_Titlecased', 'CWT', 'Changes_When_Uppercased', 'CWU', 'Dash', 'Default_Ignorable_Code_Point', 'DI',
    'Deprecated', 'Dep', 'Diacritic', 'Dia', 'Emoji', 'Emoji_Component', 'EComp', 'Emoji_Modifier', 'EMod',
    'Emoji_Modifier_Base', 'EBase', 'Emoji_Presentation', 'EPres', 'Extended_Pictographic', 'ExtPict', 'Extender',
    'Ext', 'Grapheme_Base', 'Gr_Base', 'Grapheme_Extend', 'Gr_Ext', 'Hex_Digit', 'Hex', 'IDS_Binary_Operator',
    'IDSB', 'IDS_Trinary_Operator', 'IDST', 'ID_Continue', 'IDC', 'ID_Start', 'IDS', 'Ideographic', 'Ideo',
    'Join_Control', 'Join_C', 'Logical_Order_Exception', 'LOE', 'Lowercase', 'Lower', 'Math',
    'Noncharacter_Code_Point', 'NChar', 'Pattern_Syntax', 'Pat_Syn', 'Pattern_White_Space', 'Pat_WS',
    'Quotation_Mark', 'QMark', 'Radical', 'Regional_Indicator', 'RI', 'Sentence_Terminal', 'STerm', 'Soft_Dotted',
    'SD', 'Terminal_Punctuation', 'Term', 'Unified_Ideograph', 'UIdeo', 'Uppercase', 'Upper', 'Variation_Selector',
    'VS', 'White_Space', 'space', 'XID_Continue', 'XIDC', 'XID_Start', 'XIDS');
  // ECMA-262 Table "Value aliases and canonical values for General_Category"
  RegExpGeneralCategoryValues: array[0..79] of string = (
    'Cased_Letter', 'LC', 'Close_Punctuation', 'Pe', 'Connector_Punctuation', 'Pc', 'Control', 'Cc', 'cntrl',
    'Currency_Symbol', 'Sc', 'Dash_Punctuation', 'Pd', 'Decimal_Number', 'Nd', 'digit', 'Enclosing_Mark', 'Me',
    'Final_Punctuation', 'Pf', 'Format', 'Cf', 'Initial_Punctuation', 'Pi', 'Letter', 'L', 'Letter_Number', 'Nl',
    'Line_Separator', 'Zl', 'Lowercase_Letter', 'Ll', 'Mark', 'M', 'Combining_Mark', 'Math_Symbol', 'Sm',
    'Modifier_Letter', 'Lm', 'Modifier_Symbol', 'Sk', 'Nonspacing_Mark', 'Mn', 'Number', 'N', 'Open_Punctuation',
    'Ps', 'Other', 'C', 'Other_Letter', 'Lo', 'Other_Number', 'No', 'Other_Punctuation', 'Po', 'Other_Symbol', 'So',
    'Paragraph_Separator', 'Zp', 'Private_Use', 'Co', 'Punctuation', 'P', 'punct', 'Separator', 'Z',
    'Space_Separator', 'Zs', 'Spacing_Mark', 'Mc', 'Surrogate', 'Cs', 'Symbol', 'S', 'Titlecase_Letter', 'Lt',
    'Unassigned', 'Cn', 'Uppercase_Letter', 'Lu');

function InNameList(const AName: string; const AList: array of string): Boolean;
var
  I: Integer;
begin
  for I := 0 to High(AList) do
    if AList[I] = AName then
      Exit(True);
  Result := False;
end;

// A script value as the Unicode tables spell it: words that start with a capital, joined by underscores
// ("Old_Italic", "SignWriting", "Latn")
function IsScriptValueSpelling(const AValue: string): Boolean;
var
  I: Integer;
  AtWordStart: Boolean;
begin
  if AValue = '' then
    Exit(False);
  AtWordStart := True;
  for I := 1 to Length(AValue) do
  begin
    if AValue[I] = '_' then
    begin
      if AtWordStart then
        Exit(False);
      AtWordStart := True;
    end
    else if AtWordStart then
    begin
      if not CharInSet(AValue[I], ['A'..'Z']) then
        Exit(False);
      AtWordStart := False;
    end
    else if not CharInSet(AValue[I], ['A'..'Z', 'a'..'z', '0'..'9']) then
      Exit(False);
  end;
  Result := not AtWordStart;
end;

// The early error of a \p{...} whose name or value is not one ECMA-262 lists, exactly as written
procedure ValidateUnicodePropertyName(const APropertyName: string);
var
  EqPos: Integer;
  PropPart, ValuePart: string;
begin
  EqPos := Pos('=', APropertyName);
  if EqPos = 0 then
  begin
    if InNameList(APropertyName, RegExpBinaryProperties) or
       InNameList(APropertyName, RegExpGeneralCategoryValues) then
      Exit;
    raise EConvertError.Create('Invalid Unicode property name: ' + APropertyName);
  end;
  PropPart := Copy(APropertyName, 1, EqPos - 1);
  ValuePart := Copy(APropertyName, EqPos + 1, MaxInt);
  if (PropPart = 'General_Category') or (PropPart = 'gc') then
  begin
    if not InNameList(ValuePart, RegExpGeneralCategoryValues) then
      raise EConvertError.Create('Invalid General_Category value: ' + ValuePart);
  end
  else if (PropPart = 'Script') or (PropPart = 'sc') or (PropPart = 'Script_Extensions') or (PropPart = 'scx') then
  begin
    if not IsScriptValueSpelling(ValuePart) then
      raise EConvertError.Create('Invalid script value: ' + ValuePart);
  end
  else
    raise EConvertError.Create('Invalid Unicode property name: ' + PropPart);
end;

procedure TRegExpCompiler.GetUnicodePropertyRanges(const APropertyName: string;
  var ARanges: array of TRegExpCharRange; var ARangeCount: Integer);
var
  EqPos, I: Integer;
  LookupPropPart, LookupValuePart, PropPart, ValuePart: string;
  ICURanges: TUnicodePropertyRangeArray;

  procedure CopyICURanges;
  var
    J: Integer;
  begin
    if ARangeCount + Length(ICURanges) > Length(ARanges) then
      raise EConvertError.Create('Unicode property range count exceeds buffer capacity');
    for J := 0 to High(ICURanges) do
      AddRange(ARanges, ARangeCount, ICURanges[J].Lo, ICURanges[J].Hi);
  end;

  procedure SubtractUnicodeRanges(var ABase: TUnicodePropertyRangeArray;
    const ARemove: TUnicodePropertyRangeArray);
  var
    BaseRange, RemoveRange: TUnicodePropertyRange;
    Cursor: Cardinal;
    OutRanges: TUnicodePropertyRangeArray;
    OutCount, RemoveIndex, ScanIndex: Integer;
  begin
    SetLength(OutRanges, Length(ABase) + Length(ARemove));
    OutCount := 0;
    RemoveIndex := 0;

    for BaseRange in ABase do
    begin
      Cursor := BaseRange.Lo;
      while (RemoveIndex <= High(ARemove)) and
            (ARemove[RemoveIndex].Hi < Cursor) do
        Inc(RemoveIndex);

      ScanIndex := RemoveIndex;
      while (ScanIndex <= High(ARemove)) and
            (ARemove[ScanIndex].Lo <= BaseRange.Hi) do
      begin
        RemoveRange := ARemove[ScanIndex];
        if RemoveRange.Lo > Cursor then
        begin
          OutRanges[OutCount].Lo := Cursor;
          OutRanges[OutCount].Hi := RemoveRange.Lo - 1;
          Inc(OutCount);
        end;
        if RemoveRange.Hi = High(Cardinal) then
        begin
          Cursor := High(Cardinal);
          Break;
        end;
        Cursor := Max(Cursor, RemoveRange.Hi + 1);
        if Cursor > BaseRange.Hi then
          Break;
        Inc(ScanIndex);
      end;

      if Cursor <= BaseRange.Hi then
      begin
        OutRanges[OutCount].Lo := Cursor;
        OutRanges[OutCount].Hi := BaseRange.Hi;
        Inc(OutCount);
      end;
    end;

    SetLength(OutRanges, OutCount);
    ABase := OutRanges;
  end;

  procedure ExcludeUnknownFromCommonScriptExtensions;
  var
    UnknownRanges: TUnicodePropertyRangeArray;
  begin
    if (LookupPropPart = 'scx') and
       ((LookupValuePart = 'Zyyy') or (ValuePart = 'Common')) and
       (TryGetUnicodePropertyRanges('scx/Zzzz', UnknownRanges) or
        TryGetUnicodePropertyRanges('scx/Unknown', UnknownRanges)) then
      SubtractUnicodeRanges(ICURanges, UnknownRanges);
  end;

begin
  ValidateUnicodePropertyName(APropertyName);
  EqPos := Pos('=', APropertyName);
  if EqPos > 0 then
  begin
    PropPart := Copy(APropertyName, 1, EqPos - 1);
    ValuePart := Copy(APropertyName, EqPos + 1, Length(APropertyName) - EqPos);
  end
  else
  begin
    PropPart := APropertyName;
    ValuePart := '';
  end;

  if (PropPart = 'Script_Extensions') or (PropPart = 'scx') then
    LookupPropPart := 'scx'
  else if (PropPart = 'Script') or (PropPart = 'sc') then
    LookupPropPart := 'sc'
  else if (PropPart = 'General_Category') or (PropPart = 'gc') then
    LookupPropPart := 'gc'
  else
    LookupPropPart := PropPart;

  if ((LookupPropPart = 'sc') or (LookupPropPart = 'scx')) and
     (ValuePart = 'Common') then
    LookupValuePart := 'Zyyy'
  else if ((LookupPropPart = 'sc') or (LookupPropPart = 'scx')) and
          (ValuePart = 'Unknown') then
    LookupValuePart := 'Zzzz'
  else
    LookupValuePart := ValuePart;

  if EqPos > 0 then
  begin
    if TryGetUnicodePropertyRanges(LookupPropPart + '/' + LookupValuePart,
       ICURanges) then
    begin
      ExcludeUnknownFromCommonScriptExtensions;
      CopyICURanges;
      Exit;
    end;

    if (LookupValuePart <> ValuePart) and
       TryGetUnicodePropertyRanges(LookupPropPart + '/' + ValuePart,
       ICURanges) then
    begin
      ExcludeUnknownFromCommonScriptExtensions;
      CopyICURanges;
      Exit;
    end;
  end
  else
  begin
    if TryGetUnicodePropertyRanges(APropertyName, ICURanges) then
    begin
      CopyICURanges;
      Exit;
    end;

    if TryGetUnicodePropertyRanges('gc/' + APropertyName, ICURanges) then
    begin
      CopyICURanges;
      Exit;
    end;
  end;

  if TryICUGetUnicodePropertyRanges(PropPart, ValuePart, ICURanges) then
  begin
    ExcludeUnknownFromCommonScriptExtensions;
    CopyICURanges;
    Exit;
  end;

  raise EConvertError.Create('Invalid Unicode property name: ' + APropertyName);
end;

function CharRangesToUnicodeRanges(const ARanges: array of TRegExpCharRange;
  ARangeCount: Integer): TUnicodePropertyRangeArray;
var
  I: Integer;
begin
  SetLength(Result, ARangeCount);
  for I := 0 to ARangeCount - 1 do
  begin
    Result[I].Lo := ARanges[I].Lo;
    Result[I].Hi := ARanges[I].Hi;
  end;
end;

function UnicodeRangesToCharRanges(const ARanges: TUnicodePropertyRangeArray):
  TRegExpCharRangeArray;
var
  I: Integer;
begin
  SetLength(Result, Length(ARanges));
  for I := 0 to High(ARanges) do
  begin
    Result[I].Lo := ARanges[I].Lo;
    Result[I].Hi := ARanges[I].Hi;
  end;
end;

procedure TRegExpCompiler.EmitUnicodePropertyClass(const APropertyName: string;
  ANegated: Boolean);
var
  FoldRanges: TUnicodePropertyRangeArray;
  RangeCount: Integer;
begin
  NeedRangeBuffer(rbProperty);
  RangeCount := 0;
  GetUnicodePropertyRanges(APropertyName, FRangeBuffers[rbProperty],
    RangeCount);
  // With the u flag, \P{} is the complement of the unfolded property, and a
  // code point matches when any member of it shares its canonical form: the
  // complement of the property's largest scf-closed subset. With v,
  // ES2026 §22.2.2.9.6 CharacterComplement(rer, S) takes the folded property
  // within AllCharacters, which EmitCharClassRanges gives by negating the
  // property's scf closure.
  if ANegated and FModifier.IgnoreCase and FUnicode and not FUnicodeSets then
  begin
    FoldRanges := CharRangesToUnicodeRanges(FRangeBuffers[rbProperty],
      RangeCount);
    ReduceUnicodeSimpleCaseFoldClosed(FoldRanges);
    EmitRawCharClassRanges(UnicodeRangesToCharRanges(FoldRanges), True);
    Exit;
  end;
  EmitCharClassRanges(FRangeBuffers[rbProperty], RangeCount, ANegated);
end;

procedure NormalizeRanges(var ARanges: array of TRegExpCharRange;
  var ARangeCount: Integer);
var
  I, J, WriteIdx: Integer;
  Temp: TRegExpCharRange;
begin
  if ARangeCount <= 1 then
    Exit;
  for I := 1 to ARangeCount - 1 do
  begin
    Temp := ARanges[I];
    J := I - 1;
    while (J >= 0) and (ARanges[J].Lo > Temp.Lo) do
    begin
      ARanges[J + 1] := ARanges[J];
      Dec(J);
    end;
    ARanges[J + 1] := Temp;
  end;
  WriteIdx := 0;
  for I := 1 to ARangeCount - 1 do
  begin
    if ARanges[I].Lo <= ARanges[WriteIdx].Hi + 1 then
    begin
      if ARanges[I].Hi > ARanges[WriteIdx].Hi then
        ARanges[WriteIdx].Hi := ARanges[I].Hi;
    end
    else
    begin
      Inc(WriteIdx);
      ARanges[WriteIdx] := ARanges[I];
    end;
  end;
  ARangeCount := WriteIdx + 1;
end;

{ every byte, the padding after the two flags included: a compiled program is kept in engine memory, which an engine
  image (ADR 0274) compares between builds word by word, and padding left as it was on the stack differs between them }
procedure ClearStartCheck(var ACheck: TRegExpStartCheck);
begin
  FillChar(ACheck, SizeOf(ACheck), 0);
end;

procedure IncludeStartCheckLatin1(var ACheck: TRegExpStartCheck;
  ACodePoint: Cardinal); {$IFDEF FPC}inline;{$ENDIF}
begin
  ACheck.Latin1Bits[ACodePoint shr 5] :=
    ACheck.Latin1Bits[ACodePoint shr 5] or (UInt32(1) shl (ACodePoint and 31));
end;

procedure IncludeStartCheckRange(var ACheck: TRegExpStartCheck;
  const ARange: TRegExpCharRange);
var
  CodePoint: Cardinal;
  Hi: Cardinal;
begin
  if ARange.Lo > $FF then
  begin
    ACheck.HasNonLatin1 := True;
    Exit;
  end;

  Hi := ARange.Hi;
  if Hi > $FF then
  begin
    Hi := $FF;
    ACheck.HasNonLatin1 := True;
  end;

  for CodePoint := ARange.Lo to Hi do
    IncludeStartCheckLatin1(ACheck, CodePoint);
end;

function StartCheckIsUseful(const ACheck: TRegExpStartCheck): Boolean;
var
  I: Integer;
begin
  if not ACheck.Enabled then
    Exit(False);
  if not ACheck.HasNonLatin1 then
    Exit(True);
  for I := Low(ACheck.Latin1Bits) to High(ACheck.Latin1Bits) do
    if ACheck.Latin1Bits[I] <> High(UInt32) then
      Exit(True);
  Result := False;
end;

procedure BuildStartCheck(const ACode: array of UInt32; ACodeLen: Integer;
  const ACharClasses: array of TRegExpCharClass; out ACheck: TRegExpStartCheck);
const
  MAX_ZERO_WIDTH_PREFIX = 64;
var
  Bx: Integer;
  I: Integer;
  Instr: UInt32;
  Op: TRegExpOpCode;
  PC: Integer;
  Range: TRegExpCharRange;
  Steps: Integer;
begin
  ClearStartCheck(ACheck);
  PC := 0;
  Steps := 0;
  while (PC >= 0) and (PC < ACodeLen) and (Steps < MAX_ZERO_WIDTH_PREFIX) do
  begin
    Inc(Steps);
    Instr := ACode[PC];
    Op := TRegExpOpCode(Instr and $FF);
    Bx := Integer(Instr shr 8);
    case Op of
      RX_SAVE,
      RX_CLEAR_CAPTURES,
      RX_REPEAT_ENTER,
      RX_REPEAT_CHECK,
      RX_ASSERT_START,
      RX_ASSERT_END,
      RX_ASSERT_WORD:
        Inc(PC);

      RX_CHAR:
        begin
          ACheck.Enabled := True;
          Range.Lo := Cardinal(Bx);
          Range.Hi := Cardinal(Bx);
          IncludeStartCheckRange(ACheck, Range);
          if not StartCheckIsUseful(ACheck) then
            ClearStartCheck(ACheck);
          Exit;
        end;

      RX_CHAR_CLASS:
        begin
          if (Bx < 0) or (Bx > High(ACharClasses)) then
            Exit;
          ACheck.Enabled := True;
          for I := 0 to High(ACharClasses[Bx].Ranges) do
            IncludeStartCheckRange(ACheck, ACharClasses[Bx].Ranges[I]);
          if not StartCheckIsUseful(ACheck) then
            ClearStartCheck(ACheck);
          Exit;
        end;
    else
      Exit;
    end;
  end;
end;

procedure IntersectRanges(
  const ALeft: array of TRegExpCharRange; ALeftCount: Integer;
  const ARight: array of TRegExpCharRange; ARightCount: Integer;
  var AOut: array of TRegExpCharRange; var AOutCount: Integer);
var
  I, J: Integer;
  Lo, Hi: Cardinal;
begin
  AOutCount := 0;
  I := 0;
  J := 0;
  while (I < ALeftCount) and (J < ARightCount) do
  begin
    if ALeft[I].Lo > ARight[J].Lo then
      Lo := ALeft[I].Lo
    else
      Lo := ARight[J].Lo;
    if ALeft[I].Hi < ARight[J].Hi then
      Hi := ALeft[I].Hi
    else
      Hi := ARight[J].Hi;
    if Lo <= Hi then
    begin
      if AOutCount < Length(AOut) then
      begin
        AOut[AOutCount].Lo := Lo;
        AOut[AOutCount].Hi := Hi;
        Inc(AOutCount);
      end;
    end;
    if ALeft[I].Hi < ARight[J].Hi then
      Inc(I)
    else
      Inc(J);
  end;
end;

procedure SubtractRanges(
  const ALeft: array of TRegExpCharRange; ALeftCount: Integer;
  const ARight: array of TRegExpCharRange; ARightCount: Integer;
  var AOut: array of TRegExpCharRange; var AOutCount: Integer);
var
  I, J: Integer;
  CurLo, CurHi: Cardinal;
begin
  AOutCount := 0;
  J := 0;
  for I := 0 to ALeftCount - 1 do
  begin
    CurLo := ALeft[I].Lo;
    CurHi := ALeft[I].Hi;
    while (J < ARightCount) and (ARight[J].Hi < CurLo) do
      Inc(J);
    while (J < ARightCount) and (ARight[J].Lo <= CurHi) do
    begin
      if ARight[J].Lo > CurLo then
      begin
        if AOutCount < Length(AOut) then
        begin
          AOut[AOutCount].Lo := CurLo;
          AOut[AOutCount].Hi := ARight[J].Lo - 1;
          Inc(AOutCount);
        end;
      end;
      if ARight[J].Hi >= CurHi then
      begin
        CurLo := CurHi + 1;
        Break;
      end;
      CurLo := ARight[J].Hi + 1;
      Inc(J);
    end;
    if CurLo <= CurHi then
    begin
      if AOutCount < Length(AOut) then
      begin
        AOut[AOutCount].Lo := CurLo;
        AOut[AOutCount].Hi := CurHi;
        Inc(AOutCount);
      end;
    end;
  end;
end;

procedure TRegExpCompiler.AddCaseFoldedWordComplementRanges(
  var ARanges: array of TRegExpCharRange; var ARangeCount: Integer);
var
  AllRange: array[0..0] of TRegExpCharRange;
  WordRanges, ComplementRanges:
    array[0..MAX_BUILTIN_CLASS_RANGES - 1] of TRegExpCharRange;
  FoldRanges: TUnicodePropertyRangeArray;
  FoldedRanges: TRegExpCharRangeArray;
  ComplementCount, FoldedCount, I, WordCount: Integer;
begin
  WordCount := 0;
  AddWordCharacterRanges(WordRanges, WordCount);
  FoldRanges := CharRangesToUnicodeRanges(WordRanges, WordCount);
  ExpandUnicodeSimpleCaseFolding(FoldRanges);
  FoldedRanges := UnicodeRangesToCharRanges(FoldRanges);
  FoldedCount := Length(FoldedRanges);
  NormalizeRanges(FoldedRanges, FoldedCount);
  if FoldedCount >= Length(ComplementRanges) then
    raise EConvertError.Create('Folded word character range count exceeds buffer capacity');

  AllRange[0].Lo := 0;
  AllRange[0].Hi := $10FFFF;
  SubtractRanges(AllRange, 1, FoldedRanges, FoldedCount,
    ComplementRanges, ComplementCount);
  for I := 0 to ComplementCount - 1 do
    AddRange(ARanges, ARangeCount, ComplementRanges[I].Lo,
      ComplementRanges[I].Hi);
end;

procedure TRegExpCompiler.InitClassContents(var AContents: TRegExpClassContents);
begin
  ClearClassContents(AContents);
  CheckTableResize(0, MAX_CHAR_RANGES, SizeOf(TRegExpCharRange));
  SetLength(AContents.Ranges, MAX_CHAR_RANGES);
  AContents.RangeCount := 0;
  AContents.StringCount := 0;
  AContents.CodePointBytes := 0;
end;

procedure TRegExpCompiler.ClearClassContents(var AContents: TRegExpClassContents);
begin
  if Length(AContents.Ranges) = 0 then Exit;
  Dec(FTableBytes, Int64(Length(AContents.Ranges)) * SizeOf(TRegExpCharRange) +
    Int64(Length(AContents.Strings)) * SizeOf(TRegExpStringSequence) + AContents.CodePointBytes);
  AContents := Default(TRegExpClassContents);
end;

procedure AddClassRange(var AContents: TRegExpClassContents;
  ALo, AHi: Cardinal);
begin
  if AContents.RangeCount < Length(AContents.Ranges) then
  begin
    AContents.Ranges[AContents.RangeCount].Lo := ALo;
    AContents.Ranges[AContents.RangeCount].Hi := AHi;
    Inc(AContents.RangeCount);
  end;
end;

procedure TRegExpCompiler.EnsureClassStringCapacity(var AContents: TRegExpClassContents);
var
  Capacity: Integer;
begin
  if AContents.StringCount < Length(AContents.Strings) then Exit;
  Capacity := AContents.StringCount + 16;
  CheckTableResize(Length(AContents.Strings), Capacity, SizeOf(TRegExpStringSequence));
  SetLength(AContents.Strings, Capacity);
end;

procedure TRegExpCompiler.AddClassString(var AContents: TRegExpClassContents;
  const ACodePoints: array of Cardinal; const ACount: Integer);
var
  Seq: TRegExpStringSequence;
  I, Count: Integer;
  Bytes: Int64;
begin
  if ACount < 0 then Count := Length(ACodePoints) else Count := ACount;
  EnsureClassStringCapacity(AContents);
  Bytes := Int64(Count) * SizeOf(Cardinal);
  CheckWorkspace(Bytes);
  SetLength(Seq.CodePoints, Count);
  for I := 0 to Count - 1 do
    Seq.CodePoints[I] := ACodePoints[I];
  AContents.Strings[AContents.StringCount] := Seq;
  Inc(AContents.StringCount);
  Inc(AContents.CodePointBytes, Bytes);
  Inc(FTableBytes, Bytes);
end;

// The caller discards the source after the merge. Only its sequence records
// are copied. The code-point arrays move to the destination's accounting.
procedure TRegExpCompiler.MergeClassContents(var ADest, ASrc: TRegExpClassContents);
var
  I: Integer;
  Bytes: Int64;
begin
  for I := 0 to ASrc.RangeCount - 1 do
    AddClassRange(ADest, ASrc.Ranges[I].Lo, ASrc.Ranges[I].Hi);
  for I := 0 to ASrc.StringCount - 1 do
  begin
    EnsureClassStringCapacity(ADest);
    ADest.Strings[ADest.StringCount] := ASrc.Strings[I];
    Inc(ADest.StringCount);
    Bytes := Int64(Length(ASrc.Strings[I].CodePoints)) * SizeOf(Cardinal);
    Inc(ADest.CodePointBytes, Bytes);
    Dec(ASrc.CodePointBytes, Bytes);
  end;
end;

procedure TRegExpCompiler.FilterClassStrings(var ADest: TRegExpClassContents;
  const ARight: TRegExpClassContents; AKeepMatched: Boolean);
var
  I, J: Integer;
  Found: Boolean;
  ResultStrings: array of TRegExpStringSequence;
  ResultStringCount: Integer;
  KeptBytes: Int64;
begin
  ResultStringCount := 0;
  KeptBytes := 0;
  CheckWorkspace(Int64(ADest.StringCount) * 2 * SizeOf(TRegExpStringSequence));
  SetLength(ResultStrings, ADest.StringCount);
  for I := 0 to ADest.StringCount - 1 do
  begin
    Found := False;
    for J := 0 to ARight.StringCount - 1 do
    begin
      if Length(ADest.Strings[I].CodePoints) = Length(ARight.Strings[J].CodePoints) then
      begin
        Found := True;
        if Length(ADest.Strings[I].CodePoints) > 0 then
          Found := CompareMem(@ADest.Strings[I].CodePoints[0],
            @ARight.Strings[J].CodePoints[0],
            Length(ADest.Strings[I].CodePoints) * SizeOf(Cardinal));
      end;
      if Found then
        Break;
    end;
    if Found = AKeepMatched then
    begin
      ResultStrings[ResultStringCount] := ADest.Strings[I];
      Inc(ResultStringCount);
      Inc(KeptBytes, Int64(Length(ADest.Strings[I].CodePoints)) * SizeOf(Cardinal));
    end;
  end;
  ADest.StringCount := ResultStringCount;
  Dec(FTableBytes, Int64(Length(ADest.Strings) - ResultStringCount) * SizeOf(TRegExpStringSequence) +
    ADest.CodePointBytes - KeptBytes);
  ADest.CodePointBytes := KeptBytes;
  SetLength(ADest.Strings, ResultStringCount);
  for I := 0 to ResultStringCount - 1 do
    ADest.Strings[I] := ResultStrings[I];
end;

// Orders the strings shortest first, keeping the order of strings of the same
// length, so that reading them backwards tries the longest first.
procedure TRegExpCompiler.SortClassStringsByLength(
  var AContents: TRegExpClassContents);
var
  Source, Target, Swap: array of TRegExpStringSequence;
  Width, Lo, Mid, Hi, L, R, K: Integer;
  Sorted: Boolean;
begin
  Sorted := True;
  for K := 1 to AContents.StringCount - 1 do
    if Length(AContents.Strings[K - 1].CodePoints) >
       Length(AContents.Strings[K].CodePoints) then
    begin
      Sorted := False;
      Break;
    end;
  if Sorted then
    Exit;
  CheckTableResize(0, 2 * AContents.StringCount, SizeOf(TRegExpStringSequence));
  try
    SetLength(Source, AContents.StringCount);
    for K := 0 to AContents.StringCount - 1 do
      Source[K] := AContents.Strings[K];
    SetLength(Target, AContents.StringCount);
    Width := 1;
    while Width < AContents.StringCount do
    begin
      Lo := 0;
      while Lo < AContents.StringCount do
      begin
        Mid := Min(Lo + Width, AContents.StringCount);
        Hi := Min(Lo + 2 * Width, AContents.StringCount);
        L := Lo;
        R := Mid;
        for K := Lo to Hi - 1 do
          if (L < Mid) and ((R >= Hi) or
             (Length(Source[L].CodePoints) <= Length(Source[R].CodePoints))) then
          begin
            Target[K] := Source[L];
            Inc(L);
          end
          else
          begin
            Target[K] := Source[R];
            Inc(R);
          end;
        Lo := Hi;
      end;
      Swap := Source;
      Source := Target;
      Target := Swap;
      Width := Width * 2;
    end;
    for K := 0 to AContents.StringCount - 1 do
      AContents.Strings[K] := Source[K];
  finally
    Dec(FTableBytes, 2 * Int64(AContents.StringCount) * SizeOf(TRegExpStringSequence));
  end;
end;

procedure TRegExpCompiler.ApplyClassSetOp(var ADest: TRegExpClassContents;
  const ARight: TRegExpClassContents; AIsIntersect: Boolean);
var
  ResultCount, LeftCount, RightCount, I: Integer;
begin
  NeedRangeBuffer(rbClass);
  NeedRangeBuffer(rbProperty);
  NeedRangeBuffer(rbComplement);
  LeftCount := ADest.RangeCount;
  for I := 0 to LeftCount - 1 do
    FRangeBuffers[rbClass][I] := ADest.Ranges[I];
  NormalizeRanges(FRangeBuffers[rbClass], LeftCount);
  RightCount := ARight.RangeCount;
  for I := 0 to RightCount - 1 do
    FRangeBuffers[rbProperty][I] := ARight.Ranges[I];
  NormalizeRanges(FRangeBuffers[rbProperty], RightCount);
  if AIsIntersect then
    IntersectRanges(FRangeBuffers[rbClass], LeftCount,
      FRangeBuffers[rbProperty], RightCount,
      FRangeBuffers[rbComplement], ResultCount)
  else
    SubtractRanges(FRangeBuffers[rbClass], LeftCount,
      FRangeBuffers[rbProperty], RightCount,
      FRangeBuffers[rbComplement], ResultCount);
  ADest.RangeCount := ResultCount;
  for I := 0 to ResultCount - 1 do
    ADest.Ranges[I] := FRangeBuffers[rbComplement][I];
  FilterClassStrings(ADest, ARight, AIsIntersect);
end;

procedure TRegExpCompiler.ComplementContents(
  var AContents: TRegExpClassContents);
var
  AllRange: array[0..0] of TRegExpCharRange;
  ResultCount, I: Integer;
begin
  NeedRangeBuffer(rbComplement);
  AllRange[0].Lo := 0;
  AllRange[0].Hi := $10FFFF;
  SubtractRanges(AllRange, 1, AContents.Ranges, AContents.RangeCount,
    FRangeBuffers[rbComplement], ResultCount);
  AContents.RangeCount := ResultCount;
  for I := 0 to ResultCount - 1 do
    AContents.Ranges[I] := FRangeBuffers[rbComplement][I];
end;

function TRegExpCompiler.IsStringProperty(const APropertyName: string): Boolean;
begin
  Result := (APropertyName = 'Basic_Emoji') or
    (APropertyName = 'Emoji_Keycap_Sequence') or
    (APropertyName = 'RGI_Emoji_Flag_Sequence') or
    (APropertyName = 'RGI_Emoji_Modifier_Sequence') or
    (APropertyName = 'RGI_Emoji_Tag_Sequence') or
    (APropertyName = 'RGI_Emoji_ZWJ_Sequence') or
    (APropertyName = 'RGI_Emoji');
end;

procedure TRegExpCompiler.GetStringPropertySequences(
  const APropertyName: string; var AContents: TRegExpClassContents);
var
  I: Integer;
  Sequences: TUnicodeStringSequenceArray;
  Bytes: Int64;
begin
  if TryGetUnicodeStringPropertySequences('strings/' + APropertyName,
     Sequences, CheckWorkspace) then
  begin
    Bytes := Int64(Length(Sequences)) * SizeOf(TUnicodeStringSequence);
    for I := 0 to High(Sequences) do
      Inc(Bytes, Int64(Length(Sequences[I].CodePoints)) * SizeOf(Cardinal));
    Inc(FTableBytes, Bytes);
    try
      for I := 0 to High(Sequences) do
      begin
        if Length(Sequences[I].CodePoints) = 1 then
          AddClassRange(AContents, Sequences[I].CodePoints[0],
            Sequences[I].CodePoints[0])
        else if Length(Sequences[I].CodePoints) > 1 then
          AddClassString(AContents, Sequences[I].CodePoints);
      end;
    finally
      Dec(FTableBytes, Bytes);
    end;
    Exit;
  end;

  if APropertyName = 'RGI_Emoji' then
  begin
    GetStringPropertySequences('Basic_Emoji', AContents);
    GetStringPropertySequences('Emoji_Keycap_Sequence', AContents);
    GetStringPropertySequences('RGI_Emoji_Flag_Sequence', AContents);
    GetStringPropertySequences('RGI_Emoji_Modifier_Sequence', AContents);
    GetStringPropertySequences('RGI_Emoji_Tag_Sequence', AContents);
    GetStringPropertySequences('RGI_Emoji_ZWJ_Sequence', AContents);
    Exit;
  end;

  if APropertyName = 'Basic_Emoji' then
  begin
    AddClassRange(AContents, $231A, $231B);
    AddClassRange(AContents, $23E9, $23F3);
    AddClassRange(AContents, $23F8, $23FA);
    AddClassRange(AContents, $25AA, $25AB);
    AddClassRange(AContents, $25B6, $25B6);
    AddClassRange(AContents, $25C0, $25C0);
    AddClassRange(AContents, $25FB, $25FE);
    AddClassRange(AContents, $2600, $2604);
    AddClassRange(AContents, $260E, $260E);
    AddClassRange(AContents, $2611, $2611);
    AddClassRange(AContents, $2614, $2615);
    AddClassRange(AContents, $2618, $2618);
    AddClassRange(AContents, $261D, $261D);
    AddClassRange(AContents, $2620, $2620);
    AddClassRange(AContents, $2622, $2623);
    AddClassRange(AContents, $2626, $2626);
    AddClassRange(AContents, $262A, $262A);
    AddClassRange(AContents, $262E, $262F);
    AddClassRange(AContents, $2638, $263A);
    AddClassRange(AContents, $2640, $2640);
    AddClassRange(AContents, $2642, $2642);
    AddClassRange(AContents, $2648, $2653);
    AddClassRange(AContents, $265F, $2660);
    AddClassRange(AContents, $2663, $2663);
    AddClassRange(AContents, $2665, $2666);
    AddClassRange(AContents, $2668, $2668);
    AddClassRange(AContents, $267B, $267B);
    AddClassRange(AContents, $267E, $267F);
    AddClassRange(AContents, $2692, $2697);
    AddClassRange(AContents, $2699, $2699);
    AddClassRange(AContents, $269B, $269C);
    AddClassRange(AContents, $26A0, $26A1);
    AddClassRange(AContents, $26A7, $26A7);
    AddClassRange(AContents, $26AA, $26AB);
    AddClassRange(AContents, $26B0, $26B1);
    AddClassRange(AContents, $26BD, $26BE);
    AddClassRange(AContents, $26C4, $26C5);
    AddClassRange(AContents, $26C8, $26C8);
    AddClassRange(AContents, $26CE, $26CF);
    AddClassRange(AContents, $26D1, $26D1);
    AddClassRange(AContents, $26D3, $26D4);
    AddClassRange(AContents, $26E9, $26EA);
    AddClassRange(AContents, $26F0, $26F5);
    AddClassRange(AContents, $26F7, $26FA);
    AddClassRange(AContents, $26FD, $26FD);
    AddClassRange(AContents, $2702, $2702);
    AddClassRange(AContents, $2705, $2705);
    AddClassRange(AContents, $2708, $270D);
    AddClassRange(AContents, $270F, $270F);
    AddClassRange(AContents, $2712, $2712);
    AddClassRange(AContents, $2714, $2714);
    AddClassRange(AContents, $2716, $2716);
    AddClassRange(AContents, $271D, $271D);
    AddClassRange(AContents, $2721, $2721);
    AddClassRange(AContents, $2728, $2728);
    AddClassRange(AContents, $2733, $2734);
    AddClassRange(AContents, $2744, $2744);
    AddClassRange(AContents, $2747, $2747);
    AddClassRange(AContents, $274C, $274C);
    AddClassRange(AContents, $274E, $274E);
    AddClassRange(AContents, $2753, $2755);
    AddClassRange(AContents, $2757, $2757);
    AddClassRange(AContents, $2763, $2764);
    AddClassRange(AContents, $2795, $2797);
    AddClassRange(AContents, $27A1, $27A1);
    AddClassRange(AContents, $27B0, $27B0);
    AddClassRange(AContents, $27BF, $27BF);
    AddClassRange(AContents, $2934, $2935);
    AddClassRange(AContents, $2B05, $2B07);
    AddClassRange(AContents, $2B1B, $2B1C);
    AddClassRange(AContents, $2B50, $2B50);
    AddClassRange(AContents, $2B55, $2B55);
    AddClassRange(AContents, $3030, $3030);
    AddClassRange(AContents, $303D, $303D);
    AddClassRange(AContents, $3297, $3297);
    AddClassRange(AContents, $3299, $3299);
    AddClassRange(AContents, $1F004, $1F004);
    AddClassRange(AContents, $1F0CF, $1F0CF);
    AddClassRange(AContents, $1F170, $1F171);
    AddClassRange(AContents, $1F17E, $1F17F);
    AddClassRange(AContents, $1F18E, $1F18E);
    AddClassRange(AContents, $1F191, $1F19A);
    AddClassRange(AContents, $1F1E6, $1F1FF);
    AddClassRange(AContents, $1F201, $1F202);
    AddClassRange(AContents, $1F21A, $1F21A);
    AddClassRange(AContents, $1F22F, $1F22F);
    AddClassRange(AContents, $1F232, $1F23A);
    AddClassRange(AContents, $1F250, $1F251);
    AddClassRange(AContents, $1F300, $1F321);
    AddClassRange(AContents, $1F324, $1F393);
    AddClassRange(AContents, $1F396, $1F397);
    AddClassRange(AContents, $1F399, $1F39B);
    AddClassRange(AContents, $1F39E, $1F3F0);
    AddClassRange(AContents, $1F3F3, $1F3F5);
    AddClassRange(AContents, $1F3F7, $1F4FD);
    AddClassRange(AContents, $1F4FF, $1F53D);
    AddClassRange(AContents, $1F549, $1F54E);
    AddClassRange(AContents, $1F550, $1F567);
    AddClassRange(AContents, $1F56F, $1F570);
    AddClassRange(AContents, $1F573, $1F57A);
    AddClassRange(AContents, $1F587, $1F587);
    AddClassRange(AContents, $1F58A, $1F58D);
    AddClassRange(AContents, $1F590, $1F590);
    AddClassRange(AContents, $1F595, $1F596);
    AddClassRange(AContents, $1F5A4, $1F5A5);
    AddClassRange(AContents, $1F5A8, $1F5A8);
    AddClassRange(AContents, $1F5B1, $1F5B2);
    AddClassRange(AContents, $1F5BC, $1F5BC);
    AddClassRange(AContents, $1F5C2, $1F5C4);
    AddClassRange(AContents, $1F5D1, $1F5D3);
    AddClassRange(AContents, $1F5DC, $1F5DE);
    AddClassRange(AContents, $1F5E1, $1F5E1);
    AddClassRange(AContents, $1F5E3, $1F5E3);
    AddClassRange(AContents, $1F5E8, $1F5E8);
    AddClassRange(AContents, $1F5EF, $1F5EF);
    AddClassRange(AContents, $1F5F3, $1F5F3);
    AddClassRange(AContents, $1F5FA, $1F64F);
    AddClassRange(AContents, $1F680, $1F6C5);
    AddClassRange(AContents, $1F6CB, $1F6D2);
    AddClassRange(AContents, $1F6D5, $1F6D7);
    AddClassRange(AContents, $1F6DC, $1F6E5);
    AddClassRange(AContents, $1F6E9, $1F6E9);
    AddClassRange(AContents, $1F6EB, $1F6EC);
    AddClassRange(AContents, $1F6F0, $1F6F0);
    AddClassRange(AContents, $1F6F3, $1F6FC);
    AddClassRange(AContents, $1F7E0, $1F7EB);
    AddClassRange(AContents, $1F7F0, $1F7F0);
    AddClassRange(AContents, $1F90C, $1F93A);
    AddClassRange(AContents, $1F93C, $1F945);
    AddClassRange(AContents, $1F947, $1F9FF);
    AddClassRange(AContents, $1FA00, $1FA53);
    AddClassRange(AContents, $1FA60, $1FA6D);
    AddClassRange(AContents, $1FA70, $1FA7C);
    AddClassRange(AContents, $1FA80, $1FA89);
    AddClassRange(AContents, $1FA8F, $1FAC6);
    AddClassRange(AContents, $1FACE, $1FADC);
    AddClassRange(AContents, $1FADF, $1FAE9);
    AddClassRange(AContents, $1FAF0, $1FAF8);
    AddClassRange(AContents, $A9, $A9);
    AddClassRange(AContents, $AE, $AE);
    AddClassRange(AContents, $203C, $203C);
    AddClassRange(AContents, $2049, $2049);
    AddClassRange(AContents, $2122, $2122);
    AddClassRange(AContents, $2139, $2139);
    AddClassRange(AContents, $2194, $2199);
    AddClassRange(AContents, $21A9, $21AA);
    AddClassRange(AContents, $24C2, $24C2);
    AddClassRange(AContents, $FE0F, $FE0F);
    AddClassRange(AContents, $1F202, $1F202);
    AddClassRange(AContents, $1F237, $1F237);
    AddClassString(AContents, [$23, $FE0F, $20E3]);
    AddClassString(AContents, [$2A, $FE0F, $20E3]);
    AddClassString(AContents, [$30, $FE0F, $20E3]);
    AddClassString(AContents, [$31, $FE0F, $20E3]);
    AddClassString(AContents, [$32, $FE0F, $20E3]);
    AddClassString(AContents, [$33, $FE0F, $20E3]);
    AddClassString(AContents, [$34, $FE0F, $20E3]);
    AddClassString(AContents, [$35, $FE0F, $20E3]);
    AddClassString(AContents, [$36, $FE0F, $20E3]);
    AddClassString(AContents, [$37, $FE0F, $20E3]);
    AddClassString(AContents, [$38, $FE0F, $20E3]);
    AddClassString(AContents, [$39, $FE0F, $20E3]);
  end
  else if APropertyName = 'Emoji_Keycap_Sequence' then
  begin
    AddClassString(AContents, [$23, $FE0F, $20E3]);
    AddClassString(AContents, [$2A, $FE0F, $20E3]);
    AddClassString(AContents, [$30, $FE0F, $20E3]);
    AddClassString(AContents, [$31, $FE0F, $20E3]);
    AddClassString(AContents, [$32, $FE0F, $20E3]);
    AddClassString(AContents, [$33, $FE0F, $20E3]);
    AddClassString(AContents, [$34, $FE0F, $20E3]);
    AddClassString(AContents, [$35, $FE0F, $20E3]);
    AddClassString(AContents, [$36, $FE0F, $20E3]);
    AddClassString(AContents, [$37, $FE0F, $20E3]);
    AddClassString(AContents, [$38, $FE0F, $20E3]);
    AddClassString(AContents, [$39, $FE0F, $20E3]);
  end
  else if APropertyName = 'RGI_Emoji_Flag_Sequence' then
  begin
    AddClassString(AContents, [$1F1FA, $1F1F8]);
    AddClassString(AContents, [$1F1EC, $1F1E7]);
    AddClassString(AContents, [$1F1EB, $1F1F7]);
    AddClassString(AContents, [$1F1E9, $1F1EA]);
    AddClassString(AContents, [$1F1EF, $1F1F5]);
    AddClassString(AContents, [$1F1E8, $1F1F3]);
    AddClassString(AContents, [$1F1EE, $1F1F3]);
    AddClassString(AContents, [$1F1E7, $1F1F7]);
    AddClassString(AContents, [$1F1F7, $1F1FA]);
    AddClassString(AContents, [$1F1E8, $1F1E6]);
    AddClassString(AContents, [$1F1E6, $1F1FA]);
    AddClassString(AContents, [$1F1EE, $1F1F9]);
    AddClassString(AContents, [$1F1EA, $1F1F8]);
    AddClassString(AContents, [$1F1F2, $1F1FD]);
    AddClassString(AContents, [$1F1F0, $1F1F7]);
  end
  else if APropertyName = 'RGI_Emoji_Modifier_Sequence' then
  begin
    AddClassString(AContents, [$261D, $1F3FB]);
    AddClassString(AContents, [$261D, $1F3FC]);
    AddClassString(AContents, [$261D, $1F3FD]);
    AddClassString(AContents, [$261D, $1F3FE]);
    AddClassString(AContents, [$261D, $1F3FF]);
    AddClassString(AContents, [$270C, $1F3FB]);
    AddClassString(AContents, [$270C, $1F3FC]);
    AddClassString(AContents, [$270C, $1F3FD]);
    AddClassString(AContents, [$270C, $1F3FE]);
    AddClassString(AContents, [$270C, $1F3FF]);
    AddClassString(AContents, [$1F44D, $1F3FB]);
    AddClassString(AContents, [$1F44D, $1F3FC]);
    AddClassString(AContents, [$1F44D, $1F3FD]);
    AddClassString(AContents, [$1F44D, $1F3FE]);
    AddClassString(AContents, [$1F44D, $1F3FF]);
  end
  else if APropertyName = 'RGI_Emoji_Tag_Sequence' then
  begin
    AddClassString(AContents, [$1F3F4, $E0067, $E0062, $E0065, $E006E, $E0067, $E007F]);
    AddClassString(AContents, [$1F3F4, $E0067, $E0062, $E0073, $E0063, $E0074, $E007F]);
    AddClassString(AContents, [$1F3F4, $E0067, $E0062, $E0077, $E006C, $E0073, $E007F]);
  end
  else if APropertyName = 'RGI_Emoji_ZWJ_Sequence' then
  begin
    AddClassString(AContents, [$1F468, $200D, $1F469, $200D, $1F466]);
    AddClassString(AContents, [$1F468, $200D, $1F469, $200D, $1F467]);
    AddClassString(AContents, [$1F468, $200D, $2764, $FE0F, $200D, $1F468]);
    AddClassString(AContents, [$1F469, $200D, $2764, $FE0F, $200D, $1F469]);
    AddClassString(AContents, [$1F469, $200D, $2764, $FE0F, $200D, $1F48B, $200D, $1F468]);
    AddClassString(AContents, [$1F468, $200D, $1F4BB]);
    AddClassString(AContents, [$1F469, $200D, $1F4BB]);
    AddClassString(AContents, [$1F468, $200D, $2695, $FE0F]);
    AddClassString(AContents, [$1F469, $200D, $2695, $FE0F]);
    AddClassString(AContents, [$1F468, $200D, $1F3EB]);
    AddClassString(AContents, [$1F469, $200D, $1F3EB]);
    AddClassString(AContents, [$1F468, $200D, $1F527]);
    AddClassString(AContents, [$1F469, $200D, $1F527]);
    AddClassString(AContents, [$1F468, $200D, $1F373]);
    AddClassString(AContents, [$1F469, $200D, $1F373]);
  end
  else
    raise EConvertError.Create('Invalid Unicode property of strings: ' + APropertyName);
end;

const
  // ES2026 §22.2.1 ClassSetSyntaxCharacter
  CLASS_SET_SYNTAX_CHARACTERS = ['(', ')', '[', ']', '{', '}', '/', '-',
    '\', '|'];
  // ES2026 §22.2.1 ClassSetReservedDoublePunctuator: each is one of these
  // characters twice.
  CLASS_SET_DOUBLE_PUNCTUATOR_CHARACTERS = ['&', '!', '#', '$', '%', '*',
    '+', ',', '.', ':', ';', '<', '=', '>', '?', '@', '^', '`', '~'];
  // ES2026 §22.2.1 SyntaxCharacter, `/` (IdentityEscape[+UnicodeMode]) and
  // ClassSetReservedPunctuator: the characters a class may escape as
  // themselves.
  CLASS_SET_IDENTITY_ESCAPES = ['^', '$', '\', '.', '*', '+', '?', '(', ')',
    '[', ']', '{', '}', '|', '/', '&', '-', '!', '#', '%', ',', ':', ';',
    '<', '=', '>', '@', '`', '~'];
  SErrorClassSetOperation =
    'Invalid regular expression: invalid set operation in character class';
  SErrorNegatedClassStrings =
    'Invalid regular expression: negated character class may contain strings';

// ES2026 §22.2.1 ClassSetCharacter
function TRegExpCompiler.ParseClassSetCharacter: Cardinal;
var
  C: Char;
begin
  if AtEnd then
    raise EConvertError.Create('Unterminated character class');
  C := Peek;
  if C <> '\' then
  begin
    // [lookahead ∉ ClassSetReservedDoublePunctuator]
    if CharInSet(C, CLASS_SET_DOUBLE_PUNCTUATOR_CHARACTERS) and
       (PeekAt(1) = C) then
      raise EConvertError.Create('Invalid regular expression: unescaped ' +
        C + C + ' in unicode sets mode character class');
    // SourceCharacter but not ClassSetSyntaxCharacter
    if CharInSet(C, CLASS_SET_SYNTAX_CHARACTERS) then
      raise EConvertError.Create('Invalid regular expression: unescaped ' +
        C + ' in unicode sets mode character class');
    Exit(ReadCodePoint);
  end;
  Inc(FPos);
  if AtEnd then
    raise EConvertError.Create('Invalid regular expression: \ at end of pattern');
  C := Advance;
  case C of
    // \ CharacterEscape[+UnicodeMode]
    'n': Result := $0A;
    'r': Result := $0D;
    't': Result := $09;
    'v': Result := $0B;
    'f': Result := $0C;
    '0':
      begin
        // 0 [lookahead ∉ DecimalDigit]
        if (Peek >= '0') and (Peek <= '9') then
          raise EConvertError.Create(
            'Invalid regular expression: invalid decimal escape in unicode mode');
        Result := 0;
      end;
    'x': Result := ParseHexEscape(2);
    'u': Result := ParseUnicodeEscape;
    'c':
      begin
        if ((Peek >= 'a') and (Peek <= 'z')) or
           ((Peek >= 'A') and (Peek <= 'Z')) then
          Result := Ord(Advance) mod 32
        else
          raise EConvertError.Create(
            'Invalid regular expression: invalid control escape in unicode mode');
      end;
    // \b
    'b': Result := $08;
  else
    // IdentityEscape[+UnicodeMode] and \ ClassSetReservedPunctuator
    if not CharInSet(C, CLASS_SET_IDENTITY_ESCAPES) then
      raise EConvertError.Create(
        'Invalid regular expression: invalid escape in unicode mode');
    Result := Ord(C);
  end;
end;

// ES2026 §22.2.1 ClassStringDisjunction :: \q{ ClassStringDisjunctionContents }
// Called after `\q{`. AMayContainStrings is MayContainStrings (§22.2.1.8):
// True when a ClassString is empty or longer than one code point.
procedure TRegExpCompiler.ParseStringDisjunction(
  var AContents: TRegExpClassContents; out AMayContainStrings: Boolean);
var
  CodePoints: array of Cardinal;
  CodePointCount: Integer;
begin
  try
    AMayContainStrings := False;
    CheckTableResize(0, 16, SizeOf(Cardinal));
    SetLength(CodePoints, 16);
    repeat
      // ClassString :: [empty] | NonEmptyClassString
      CodePointCount := 0;
      while not AtEnd and (Peek <> '|') and (Peek <> '}') do
      begin
        if CodePointCount >= Length(CodePoints) then
        begin
          CheckTableResize(Length(CodePoints), CodePointCount * 2, SizeOf(Cardinal));
          SetLength(CodePoints, CodePointCount * 2);
        end;
        CodePoints[CodePointCount] := ParseClassSetCharacter;
        Inc(CodePointCount);
      end;
      if CodePointCount <> 1 then
        AMayContainStrings := True;
      // ES2026 §22.2.2.9 CompileToCharSet(rer),
      // ClassStringDisjunctionContents: every ClassString is a member of the
      // set, the empty one included.
      if CodePointCount = 1 then
        AddClassRange(AContents, CodePoints[0], CodePoints[0])
      else
        AddClassString(AContents, CodePoints, CodePointCount);
    until not Match('|');
    if not Match('}') then
      raise EConvertError.Create('Unterminated string disjunction \\q{}');
  finally
    Dec(FTableBytes, Int64(Length(CodePoints)) * SizeOf(Cardinal));
  end;
end;

// ES2026 §22.2.2.9.5 MaybeSimpleCaseFolding(rer, A) step 1: only with both
// the v and i flags does CompileToCharSet fold a class set operand before it
// takes part in a union, intersection, subtraction or complement, and only
// then does ES2026 §22.2.2.9.4 AllCharacters(rer) hold just the code points
// that scf leaves unchanged.
function TRegExpCompiler.FoldsClassSetOperands: Boolean;
begin
  Result := FUnicodeSets and FModifier.IgnoreCase;
end;

// ES2026 §22.2.2.9.5 MaybeSimpleCaseFolding(rer, A), in the form the matcher
// uses. The character ranges are not replaced by their scf images but closed under scf: they
// hold every code point c whose scf(c) is in the folded set. The closed
// form of a union, intersection or difference is the union, intersection or
// difference of the closed forms, and the closed form of CharacterComplement
// within AllCharacters is the complement within all code points, so the set
// operations need no change. Emitting the ranges closes them again, which
// changes nothing, and the matcher then tests the raw input code point as
// CharacterSetMatcher tests Canonicalize of it. Strings are stored folded,
// code point by code point, so equal folded strings compare equal.
// ecma262 issue #4006: the lone General_Category form (\p{Lu}) is folded
// too, like \p{gc=Lu}.
procedure TRegExpCompiler.SimpleCaseFoldClassContents(
  var AContents: TRegExpClassContents);
var
  FoldRanges: TUnicodePropertyRangeArray;
  Closed: TRegExpCharRangeArray;
  ClosedCount, I, J: Integer;
  Folded: Cardinal;
  Copied: Boolean;
begin
  if not FoldsClassSetOperands then
    Exit;
  if AContents.RangeCount > 0 then
  begin
    FoldRanges := CharRangesToUnicodeRanges(AContents.Ranges,
      AContents.RangeCount);
    ExpandUnicodeSimpleCaseFolding(FoldRanges);
    Closed := UnicodeRangesToCharRanges(FoldRanges);
    ClosedCount := Length(Closed);
    NormalizeRanges(Closed, ClosedCount);
    if ClosedCount > Length(AContents.Ranges) then
      raise EConvertError.Create(
        'Case-folded class range count exceeds buffer capacity');
    for I := 0 to ClosedCount - 1 do
      AContents.Ranges[I] := Closed[I];
    AContents.RangeCount := ClosedCount;
  end;
  for I := 0 to AContents.StringCount - 1 do
  begin
    // Write to a copy of the same length: a merged string's code points can
    // still be referenced by the contents it came from.
    Copied := False;
    for J := 0 to High(AContents.Strings[I].CodePoints) do
      if TryGetUnicodeSimpleCaseFold(AContents.Strings[I].CodePoints[J],
         Folded) and (Folded <> AContents.Strings[I].CodePoints[J]) then
      begin
        if not Copied then
        begin
          AContents.Strings[I].CodePoints :=
            Copy(AContents.Strings[I].CodePoints);
          Copied := True;
        end;
        AContents.Strings[I].CodePoints[J] := Folded;
      end;
  end;
end;

// ES2026 §22.2.2.9 CompileToCharSet(rer): ClassSetOperand and ClassSetRange,
// with ES2026 §22.2.2.9.5 MaybeSimpleCaseFolding(rer, A) applied to what was
// read.
function TRegExpCompiler.ParseClassSetOperand(
  var AContents: TRegExpClassContents; out AMayContainStrings: Boolean): Boolean;
var
  Operand: TRegExpClassContents;
  FoldOperand: Boolean;
begin
  if not FoldsClassSetOperands then
    Exit(ParseClassSetOperandMembers(AContents, AMayContainStrings));
  // A nested class is made of operands folded already, and \P{} folds its
  // property before taking the complement: both are closed under folding.
  // They still take the capacity check below.
  FoldOperand := (Peek <> '[') and not ((Peek = '\') and (PeekAt(1) = 'P'));
  try
    InitClassContents(Operand);
    Result := ParseClassSetOperandMembers(Operand, AMayContainStrings);
    if FoldOperand then
      SimpleCaseFoldClassContents(Operand);
    // MergeClassContents drops ranges past the buffer: merge overlapping
    // ranges first, and raise when the operand still does not fit.
    if AContents.RangeCount + Operand.RangeCount > Length(AContents.Ranges) then
    begin
      NormalizeRanges(AContents.Ranges, AContents.RangeCount);
      if AContents.RangeCount + Operand.RangeCount >
         Length(AContents.Ranges) then
        raise EConvertError.Create(
          'Character class range count exceeds buffer capacity');
    end;
    MergeClassContents(AContents, Operand);
  finally
    ClearClassContents(Operand);
  end;
end;

// ES2026 §22.2.1 ClassSetOperand, or in a ClassUnion a ClassSetRange.
// Returns True when it read a ClassSetRange. AMayContainStrings is
// MayContainStrings (§22.2.1.8) of what it read.
function TRegExpCompiler.ParseClassSetOperandMembers(
  var AContents: TRegExpClassContents; out AMayContainStrings: Boolean): Boolean;
var
  Nested: TRegExpClassContents;
  NestedMayContainStrings: Boolean;
  C: Char;
  PropertyName: string;
  Lo, Hi: Cardinal;
begin
  Result := False;
  AMayContainStrings := False;
  if Peek = '[' then
  begin
    // NestedClass :: [ [lookahead ≠ ^] ClassContents ] | [^ ClassContents ]
    Inc(FPos);
    try
      if Match('^') then
      begin
        ParseClassSetExpression(Nested, NestedMayContainStrings);
        if not Match(']') then
          raise EConvertError.Create('Unterminated character class');
        // ES2026 §22.2.1.1 Early Errors: NestedClass :: [^ ClassContents ]
        if NestedMayContainStrings then
          raise EConvertError.Create(SErrorNegatedClassStrings);
        NormalizeRanges(Nested.Ranges, Nested.RangeCount);
        ComplementContents(Nested);
      end
      else
      begin
        ParseClassSetExpression(Nested, NestedMayContainStrings);
        if not Match(']') then
          raise EConvertError.Create('Unterminated character class');
        AMayContainStrings := NestedMayContainStrings;
      end;
      MergeClassContents(AContents, Nested);
    finally
      ClearClassContents(Nested);
    end;
    Exit;
  end;
  if (Peek = '\') and CharInSet(PeekAt(1),
     ['d', 'D', 's', 'S', 'w', 'W', 'p', 'P', 'q']) then
  begin
    Inc(FPos);
    C := Advance;
    case C of
      'q':
        begin
          // ClassStringDisjunction
          if not Match('{') then
            raise EConvertError.Create(
              'Invalid regular expression: invalid escape in unicode mode');
          ParseStringDisjunction(AContents, AMayContainStrings);
        end;
      'p', 'P':
        begin
          // NestedClass :: \ CharacterClassEscape[+UnicodeMode]
          if not Match('{') then
            raise EConvertError.Create(
              'Invalid regular expression: invalid escape in unicode mode');
          PropertyName := '';
          while not AtEnd and (Peek <> '}') do
            PropertyName := PropertyName + Advance;
          if not Match('}') then
            raise EConvertError.Create('Unterminated Unicode property escape');
          if IsStringProperty(PropertyName) then
          begin
            if C = 'P' then
              raise EConvertError.Create(
                'Negated \\P{} cannot be used with properties of strings');
            GetStringPropertySequences(PropertyName, AContents);
            AMayContainStrings := True;
          end
          else if C = 'P' then
          begin
            try
              InitClassContents(Nested);
              GetUnicodePropertyRanges(PropertyName, Nested.Ranges,
                Nested.RangeCount);
              // ES2026 §22.2.2.9 CompileToCharSet(rer): the property's
              // CharSet is folded before CharacterComplement takes it.
              SimpleCaseFoldClassContents(Nested);
              NormalizeRanges(Nested.Ranges, Nested.RangeCount);
              ComplementContents(Nested);
              MergeClassContents(AContents, Nested);
            finally
              ClearClassContents(Nested);
            end;
          end
          else
            GetUnicodePropertyRanges(PropertyName, AContents.Ranges,
              AContents.RangeCount);
        end;
    else
      AddBuiltinCharClass(C, AContents.Ranges, AContents.RangeCount);
    end;
    Exit;
  end;
  // ClassSetCharacter, or ClassSetRange :: ClassSetCharacter - ClassSetCharacter
  Lo := ParseClassSetCharacter;
  if (Peek = '-') and (PeekAt(1) <> '-') then
  begin
    Inc(FPos);
    Hi := ParseClassSetCharacter;
    // ES2026 §22.2.1.1 Early Errors: ClassSetRange
    if Lo > Hi then
      raise EConvertError.Create(
        'Invalid regular expression: range out of order in character class');
    AddClassRange(AContents, Lo, Hi);
    Exit(True);
  end;
  AddClassRange(AContents, Lo, Lo);
end;

// ES2026 §22.2.1 ClassContents[+UnicodeMode, +UnicodeSetsMode]
//   :: [empty] | ClassSetExpression
// ClassSetExpression :: ClassUnion | ClassIntersection | ClassSubtraction
// Stops before the closing `]`. AMayContainStrings is MayContainStrings
// (§22.2.1.8).
procedure TRegExpCompiler.ParseClassSetExpression(
  var AContents: TRegExpClassContents; out AMayContainStrings: Boolean);
var
  Operand: TRegExpClassContents;
  OperandMayContainStrings, FirstIsRange: Boolean;
  SetOperator: Char;
begin
  // A nested class (`[[a]]`) recurses through here.
  EnterNesting;
  InitClassContents(AContents);
  AMayContainStrings := False;
  if AtEnd or (Peek = ']') then
  begin
    LeaveNesting;
    Exit;
  end;
  FirstIsRange := ParseClassSetOperand(AContents, AMayContainStrings);
  if ((Peek = '&') and (PeekAt(1) = '&')) or
     ((Peek = '-') and (PeekAt(1) = '-')) then
  begin
    // ClassIntersection :: ClassSetOperand && [lookahead ≠ &] ClassSetOperand
    //   | ClassIntersection && [lookahead ≠ &] ClassSetOperand
    // ClassSubtraction :: ClassSetOperand -- ClassSetOperand
    //   | ClassSubtraction -- ClassSetOperand
    // Both join single operands, never a range, with one kind of operator.
    if FirstIsRange then
      raise EConvertError.Create(SErrorClassSetOperation);
    SetOperator := Peek;
    while (Peek = SetOperator) and (PeekAt(1) = SetOperator) do
    begin
      Inc(FPos, 2);
      if (SetOperator = '&') and (Peek = '&') then
        raise EConvertError.Create(SErrorClassSetOperation);
      try
        InitClassContents(Operand);
        if ParseClassSetOperand(Operand, OperandMayContainStrings) then
          raise EConvertError.Create(SErrorClassSetOperation);
        if SetOperator = '&' then
        begin
          ApplyClassSetOp(AContents, Operand, True);
          // §22.2.1.8: an intersection may contain strings only when every
          // operand may.
          AMayContainStrings := AMayContainStrings and OperandMayContainStrings;
        end
        else
          // §22.2.1.8: a subtraction may contain strings when its first
          // operand may.
          ApplyClassSetOp(AContents, Operand, False);
      finally
        ClearClassContents(Operand);
      end;
    end;
    if not AtEnd and (Peek <> ']') then
      raise EConvertError.Create(SErrorClassSetOperation);
    LeaveNesting;
    Exit;
  end;
  // ClassUnion :: ClassSetRange ClassUnion_opt | ClassSetOperand ClassUnion_opt
  while not AtEnd and (Peek <> ']') do
  begin
    if ((Peek = '&') and (PeekAt(1) = '&')) or
       ((Peek = '-') and (PeekAt(1) = '-')) then
      raise EConvertError.Create(SErrorClassSetOperation);
    ParseClassSetOperand(AContents, OperandMayContainStrings);
    AMayContainStrings := AMayContainStrings or OperandMayContainStrings;
  end;
  LeaveNesting;
end;

// ES2026 §22.2.2.7 CompileAtom(rer, direction), Atom :: CharacterClass and
// AtomEscape :: CharacterClassEscape: the strings of two or more characters
// longest first, then the single characters, then, when the set holds the
// empty string, an EmptyMatcher.
procedure TRegExpCompiler.EmitClassContents(
  var AContents: TRegExpClassContents; ANegated: Boolean);
var
  I, EmptyCount, EmptyHole: Integer;
begin
  // ES2026 §22.2.2.7 step 6: the strings in descending order of length.
  // EmitClassMembers and AddStringSet read them from the last one back.
  SortClassStringsByLength(AContents);
  // An empty ClassString is a member of the set (§22.2.2.9). The set's other
  // strings all have two or more code points: single ones are kept as ranges.
  EmptyCount := 0;
  for I := 0 to AContents.StringCount - 1 do
    if Length(AContents.Strings[I].CodePoints) = 0 then
      Inc(EmptyCount);
  if EmptyCount = 0 then
  begin
    EmitClassMembers(AContents, ANegated, AContents.StringCount);
    Exit;
  end;
  // A set whose only members are empty strings matches empty everywhere.
  if (AContents.StringCount = EmptyCount) and (AContents.RangeCount = 0) then
    Exit;
  // ES2026 §22.2.2.7 step 9: the EmptyMatcher is the last alternative. Try
  // the other members first, and on backtracking go on with nothing consumed.
  EmptyHole := CurrentPC;
  Emit(EncodeOpBx(RX_SPLIT, 0));
  EmitClassMembers(AContents, ANegated, AContents.StringCount - EmptyCount);
  PatchHole(EmptyHole, CurrentPC);
end;

// The class's members other than the empty string, which AMultiStringCount
// strings of two or more code points are among.
procedure TRegExpCompiler.EmitClassMembers(
  var AContents: TRegExpClassContents; const ANegated: Boolean;
  const AMultiStringCount: Integer);
var
  I, J: Integer;
  SplitHoles: array of Integer;
  SplitCount: Integer;
  JumpHoles: array of Integer;
  JumpCount: Integer;
begin
  if (AMultiStringCount > 128) and (not ANegated) and
     (not FBackward) then
  begin
    Emit(EncodeOpBx(RX_STRING_SET, AddStringSet(AContents)));
    Exit;
  end;

  if (AMultiStringCount = 0) or ANegated then
  begin
    EmitCharClassRanges(AContents.Ranges, AContents.RangeCount, ANegated);
    Exit;
  end;
  CheckTableResize(0, AContents.StringCount + 1, 2 * SizeOf(Integer));
  try
    SplitCount := 0;
    JumpCount := 0;
    SetLength(SplitHoles, AContents.StringCount + 1);
    SetLength(JumpHoles, AContents.StringCount + 1);
    for I := AContents.StringCount - 1 downto 0 do
    begin
      if Length(AContents.Strings[I].CodePoints) > 1 then
      begin
        SplitHoles[SplitCount] := CurrentPC;
        Inc(SplitCount);
        Emit(EncodeOpBx(RX_SPLIT, 0));
        if FBackward then
        begin
          for J := High(AContents.Strings[I].CodePoints) downto 0 do
            EmitCharMatch(AContents.Strings[I].CodePoints[J]);
        end
        else
        begin
          for J := 0 to High(AContents.Strings[I].CodePoints) do
            EmitCharMatch(AContents.Strings[I].CodePoints[J]);
        end;
        JumpHoles[JumpCount] := CurrentPC;
        Inc(JumpCount);
        Emit(EncodeOpBx(RX_JUMP, 0));
        PatchHole(SplitHoles[SplitCount - 1], CurrentPC);
      end;
    end;
    if AContents.RangeCount > 0 then
      EmitCharClassRanges(AContents.Ranges, AContents.RangeCount, False)
    else
      Emit(EncodeOp(RX_FAIL));
    for I := 0 to JumpCount - 1 do
      FCode[JumpHoles[I]] := EncodeOpBx(RX_JUMP, CurrentPC);
  finally
    Dec(FTableBytes, Int64(Length(SplitHoles) + Length(JumpHoles)) * SizeOf(Integer));
  end;
end;

// ES2026 §22.2.1 CharacterClass[+UnicodeMode, +UnicodeSetsMode], after `[`
procedure TRegExpCompiler.CompileUnicodeSetsClass;
var
  Contents: TRegExpClassContents;
  Negated, MayContainStrings: Boolean;
begin
  try
    Negated := Match('^');
    ParseClassSetExpression(Contents, MayContainStrings);
    if not Match(']') then
      raise EConvertError.Create('Unterminated character class');
    // ES2026 §22.2.1.1 Early Errors: CharacterClass :: [^ ClassContents ]
    if Negated and MayContainStrings then
      raise EConvertError.Create(SErrorNegatedClassStrings);
    EmitClassContents(Contents, Negated);
  finally
    ClearClassContents(Contents);
  end;
end;

procedure TRegExpCompiler.EmitCharClassRanges(
  const ARanges: array of TRegExpCharRange;
  ARangeCount: Integer; ANegated: Boolean);
var
  I: Integer;
  DynRanges: TRegExpCharRangeArray;
  FoldRanges: TUnicodePropertyRangeArray;
begin
  SetLength(DynRanges, ARangeCount);
  for I := 0 to ARangeCount - 1 do
    DynRanges[I] := ARanges[I];
  if FModifier.IgnoreCase then
  begin
    FoldRanges := CharRangesToUnicodeRanges(DynRanges, Length(DynRanges));

    if FUnicode then
      ExpandUnicodeSimpleCaseFolding(FoldRanges)
    else
      ExpandRegExpNonUnicodeCaseFolding(FoldRanges);

    DynRanges := UnicodeRangesToCharRanges(FoldRanges);
  end;
  EmitRawCharClassRanges(DynRanges, ANegated);
end;

procedure TRegExpCompiler.EmitRawCharClassRanges(
  const ARanges: array of TRegExpCharRange; ANegated: Boolean);
var
  ClassIdx: Integer;
  Op: TRegExpOpCode;
begin
  ClassIdx := AddCharClass(ARanges);
  if ANegated then
    Op := RX_CHAR_CLASS_NEG
  else
    Op := RX_CHAR_CLASS;
  Emit(EncodeOpBx(Op, ClassIdx));
end;

{ The character an identity escape names, AFirst being the code unit after
  the backslash. With AMatchCodePoints a high surrogate followed by a low one
  is the code point of the pair, and the low surrogate is read too. }
function TRegExpCompiler.EscapedCodePoint(const AFirst: Char): Cardinal;
begin
  Result := Ord(AFirst);
  if FMatchCodePoints and (Result >= $D800) and (Result <= $DBFF) and
     (Ord(Peek) >= $DC00) and (Ord(Peek) <= $DFFF) then
    Result := $10000 + ((Result - $D800) shl 10) +
      (Cardinal(Ord(Advance)) - $DC00);
end;

function TRegExpCompiler.ReadCodePoint: Cardinal;
var
  ByteLen: Integer;
  CodePoint: Cardinal;
  Supplementary: Cardinal;
begin
  if FPendingCodeUnit >= 0 then
  begin
    Result := Cardinal(FPendingCodeUnit);
    FPendingCodeUnit := -1;
    Exit;
  end;

  if FPos <= Length(FPattern) then
  begin
    if TryReadCodePointAtAllowSurrogates(FPattern, FPos, CodePoint,
       ByteLen) and (ByteLen > 1) then
    begin
      Inc(FPos, ByteLen);
      if (not FUnicode) and (not FMatchCodePoints) and
         (CodePoint > $FFFF) then
      begin
        Supplementary := CodePoint - $10000;
        FPendingCodeUnit := Integer($DC00 + (Supplementary and $3FF));
        Result := $D800 + (Supplementary shr 10);
        Exit;
      end;
      Result := CodePoint;
      Exit;
    end;
  end;
  Result := Ord(Advance);
end;

function TRegExpCompiler.ParseGroupName: string;
var
  C: Char;
  RawName: string;
begin
  RawName := '';
  while not AtEnd do
  begin
    C := Peek;
    if C = '>' then
    begin
      Inc(FPos);
      Result := DecodeRegExpGroupName(RawName);
      Exit;
    end;
    RawName := RawName + Advance;
  end;
  raise EConvertError.Create('Unterminated group name');
end;

function TRegExpCompiler.ParseHexEscape(ADigits: Integer): Cardinal;
var
  I: Integer;
  C: Char;
begin
  Result := 0;
  for I := 1 to ADigits do
  begin
    if AtEnd then
      raise EConvertError.Create('Invalid hex escape');
    C := Advance;
    case C of
      '0'..'9': Result := Result * 16 + Cardinal(Ord(C) - Ord('0'));
      'a'..'f': Result := Result * 16 + Cardinal(Ord(C) - Ord('a') + 10);
      'A'..'F': Result := Result * 16 + Cardinal(Ord(C) - Ord('A') + 10);
    else
      raise EConvertError.Create('Invalid hex escape');
    end;
  end;
end;

function IsHexChar(const C: Char): Boolean;
begin
  Result := ((C >= '0') and (C <= '9')) or ((C >= 'a') and (C <= 'f')) or
    ((C >= 'A') and (C <= 'F'));
end;

function TRegExpCompiler.ParseUnicodeEscape: Cardinal;
var
  Digit: Cardinal;
  HighSurrogate: Cardinal;
  HasDigit: Boolean;
begin
  if Match('{') then
  begin
    Result := 0;
    HasDigit := False;
    while not AtEnd and (Peek <> '}') do
    begin
      case Peek of
        '0'..'9':
          Digit := Cardinal(Ord(Advance) - Ord('0'));
        'a'..'f':
          Digit := Cardinal(Ord(Advance) - Ord('a') + 10);
        'A'..'F':
          Digit := Cardinal(Ord(Advance) - Ord('A') + 10);
      else
        raise EConvertError.Create('Invalid Unicode escape');
      end;
      HasDigit := True;
      if Result > (($10FFFF - Digit) div 16) then
        raise EConvertError.Create('Unicode escape out of range');
      Result := Result * 16 + Digit;
    end;
    if not HasDigit then
      raise EConvertError.Create('Invalid Unicode escape');
    if not Match('}') then
      raise EConvertError.Create('Unterminated Unicode escape');
    if Result > $10FFFF then
      raise EConvertError.Create('Unicode escape out of range');
    Exit;
  end;
  Result := ParseHexEscape(4);
  if (FUnicode or FMatchCodePoints) and (Result >= $D800) and
     (Result <= $DBFF) then
  begin
    HighSurrogate := Result;
    // ES2026 22.2.1 RegExpUnicodeEscapeSequence[+UnicodeMode]: the trail half
    // of a pair is a \uXXXX escape only; \u{...} after a lead surrogate is a
    // code point of its own
    if (Peek = '\') and (PeekAt(1) = 'u') and IsHexChar(PeekAt(2)) and
      IsHexChar(PeekAt(3)) and IsHexChar(PeekAt(4)) and IsHexChar(PeekAt(5)) then
    begin
      Inc(FPos, 2);
      Result := ParseHexEscape(4);
      if (Result >= $DC00) and (Result <= $DFFF) then
      begin
        Result := $10000 + ((HighSurrogate - $D800) shl 10) +
          (Result - $DC00);
        Exit;
      end;
      Dec(FPos, 6);
    end;
    Result := HighSurrogate;
  end;
end;

// ES2026 B.1.2 LegacyOctalEscape (without the u or v flag), FPos at its
// first digit: up to three octal digits when the first is 0-3, two when it
// is 4-7.
function TRegExpCompiler.ParseLegacyOctal: Cardinal;
var
  First: Cardinal;
begin
  First := Ord(Advance) - Ord('0');
  Result := First;
  if not AtEnd and (Peek >= '0') and (Peek <= '7') then
  begin
    Result := Result * 8 + Cardinal(Ord(Advance) - Ord('0'));
    if (First <= 3) and not AtEnd and (Peek >= '0') and (Peek <= '7') then
      Result := Result * 8 + Cardinal(Ord(Advance) - Ord('0'));
  end;
end;

// \u: a RegExpUnicodeEscapeSequence; without the u or v flag an incomplete
// one is the identity escape u (B.1.2 IdentityEscape).
function TRegExpCompiler.ParseUnicodeEscapeOrU: Cardinal;
var
  Start: Integer;
begin
  if FUnicode then
    Exit(ParseUnicodeEscape);
  if Peek = '{' then
    Exit(Ord('u'));
  Start := FPos;
  try
    Result := ParseUnicodeEscape;
  except
    on E: EConvertError do
    begin
      FPos := Start;
      Result := Ord('u');
    end;
  end;
end;

const
  // A string holds at most MaxInt code units.
  QUANTIFIER_UNREACHABLE_MIN = Int64(MaxInt) + 1;
  QUANTIFIER_BOUND_SATURATED = Int64(1) shl 40;

// A quantifier bound's value, saturated at QUANTIFIER_BOUND_SATURATED;
// ADigits receives its digits without leading zeros, for exact comparison.
function TRegExpCompiler.ParseQuantifierBound(out ADigits: string): Int64;
var
  C: Char;
begin
  Result := 0;
  ADigits := '';
  while not AtEnd do
  begin
    C := Peek;
    if (C < '0') or (C > '9') then
      Break;
    Advance;
    if (ADigits <> '') or (C <> '0') then
      ADigits := ADigits + C;
    if Result < QUANTIFIER_BOUND_SATURATED then
    begin
      Result := Result * 10 + (Ord(C) - Ord('0'));
      if Result > QUANTIFIER_BOUND_SATURATED then
        Result := QUANTIFIER_BOUND_SATURATED;
    end;
  end;
end;

// Compares two decimal numbers given as digits without leading zeros.
function CompareDecimalDigits(const A, B: string): Integer;
begin
  if Length(A) <> Length(B) then
    Result := Length(A) - Length(B)
  else
    Result := CompareStr(A, B);
end;

procedure TRegExpCompiler.EmitDuplicateNamedBackref(const AName: string;
  ABackrefFlags: Integer);
var
  Entry: TRegExpNameEntry;
  Indices: array of Integer;
  Count, I, Position: Integer;
  UndefinedJumpHole: Integer;
  JumpHoles: array of Integer;
  JumpCount: Integer;
begin
  Count := 0;
  if FindNameEntry(AName, Entry) then
  begin
    SetLength(Indices, Entry.Count);
    Position := Entry.First;
    while Position >= 0 do
    begin
      Indices[Count] := FNamedGroups[Position].Index;
      Inc(Count);
      Position := FNamedGroupNext[Position];
    end;
  end;
  SetLength(Indices, Count);
  if Count = 1 then
  begin
    Emit(EncodeOpBx(RX_BACKREF, Indices[0] or ABackrefFlags));
    Exit;
  end;
  JumpCount := 0;
  SetLength(JumpHoles, Count + 1);
  for I := 0 to Count - 1 do
  begin
    Emit(EncodeOpBx(RX_CAPTURE_UNDEFINED_JUMP, Indices[I]));
    UndefinedJumpHole := CurrentPC;
    Emit(0);
    Emit(EncodeOpBx(RX_BACKREF, Indices[I] or ABackrefFlags));
    JumpHoles[JumpCount] := CurrentPC;
    Inc(JumpCount);
    Emit(0);
    FCode[UndefinedJumpHole] := EncodeOpBx(RX_JUMP, CurrentPC);
  end;
  for I := 0 to JumpCount - 1 do
    FCode[JumpHoles[I]] := EncodeOpBx(RX_JUMP, CurrentPC);
end;

procedure TRegExpCompiler.CompileEscapeAtom;
var
  C: Char;
  Ranges: array[0..MAX_BUILTIN_CLASS_RANGES - 1] of TRegExpCharRange;
  RangeCount: Integer;
  PropertyName: string;
  Negated: Boolean;
  GroupName: string;
  NameEntry: TRegExpNameEntry;
  Contents: TRegExpClassContents;
  BackrefIdx, I, GroupCount, BackrefFlags, WordAssertFlags: Integer;
  CodePoint: Cardinal;
begin
  BackrefFlags := 0;
  if FModifier.IgnoreCase then
    BackrefFlags := BackrefFlags or BACKREF_ICASE_FLAG;
  if FUnicode then
    BackrefFlags := BackrefFlags or BACKREF_UNICODE_FLAG;
  C := Advance;
  case C of
    'd', 'D', 'w', 'W', 's', 'S':
      begin
        RangeCount := 0;
        AddBuiltinCharClass(C, Ranges, RangeCount);
        EmitCharClassRanges(Ranges, RangeCount, False);
      end;
    'b':
      begin
        WordAssertFlags := 0;
        // The flag makes a program that reads code points fold a character
        // before it tests for a word character (IsWordChar). Without u, a
        // pattern compiled with AMatchCodePoints keeps the folding of a
        // RegExp without the flag and leaves it off.
        if FModifier.IgnoreCase and not FMatchCodePoints then
          WordAssertFlags := WordAssertFlags or WORD_ASSERT_ICASE_FLAG;
        Emit(EncodeOpBx(RX_ASSERT_WORD, WordAssertFlags));
      end;
    'B':
      begin
        WordAssertFlags := WORD_ASSERT_NEGATED_FLAG;
        if FModifier.IgnoreCase and not FMatchCodePoints then
          WordAssertFlags := WordAssertFlags or WORD_ASSERT_ICASE_FLAG;
        Emit(EncodeOpBx(RX_ASSERT_WORD, WordAssertFlags));
      end;
    'p', 'P':
      begin
        if FUnicode and Match('{') then
        begin
          Negated := C = 'P';
          PropertyName := '';
          while not AtEnd and (Peek <> '}') do
            PropertyName := PropertyName + Advance;
          if not Match('}') then
            raise EConvertError.Create('Unterminated Unicode property escape');
          if FUnicodeSets and IsStringProperty(PropertyName) then
          begin
            if Negated then
              raise EConvertError.Create(
                'Negated \\P{} cannot be used with properties of strings');
            try
              InitClassContents(Contents);
              GetStringPropertySequences(PropertyName, Contents);
              // ES2026 §22.2.2.9 CompileToCharSet(rer): a property of strings
              // is folded under v and i, as in a class.
              SimpleCaseFoldClassContents(Contents);
              EmitClassContents(Contents, False);
            finally
              ClearClassContents(Contents);
            end;
          end
          else
            EmitUnicodePropertyClass(PropertyName, Negated);
        end
        else if FUnicode then
          raise EConvertError.Create(
            'Invalid regular expression: invalid escape in unicode mode')
        else
          EmitCharMatch(Ord(C));
      end;
    'k':
      begin
        // B.1.2: without the u or v flag and with no group name in the
        // pattern, \k is the identity escape k
        if RegExpIdentityK and not FUnicode and (Length(FNamedGroups) = 0) then
          EmitCharMatch(Ord('k'))
        else if Match('<') then
        begin
          GroupName := ParseGroupName;
          BackrefIdx := -1;
          GroupCount := 0;
          if FindNameEntry(GroupName, NameEntry) then
          begin
            BackrefIdx := FNamedGroups[NameEntry.First].Index;
            GroupCount := NameEntry.Count;
          end;
          if BackrefIdx < 0 then
          begin
            if FUnicode or (Length(FNamedGroups) > 0) then
              raise EConvertError.Create(
                'Invalid named backreference: ' + GroupName);
            EmitCharMatch(Ord('k'));
            EmitCharMatch(Ord('<'));
            I := 1;
            while I <= Length(GroupName) do
            begin
              CodePoint := ReadRegExpGroupNameLiteralCodePoint(GroupName, I);
              EmitCharMatch(CodePoint);
            end;
            EmitCharMatch(Ord('>'));
            Exit;
          end;
          if GroupCount <= 1 then
            Emit(EncodeOpBx(RX_BACKREF, BackrefIdx or BackrefFlags))
          else
            EmitDuplicateNamedBackref(GroupName, BackrefFlags);
        end
        else if FUnicode then
          raise EConvertError.Create(
            'Invalid regular expression: invalid escape in unicode mode')
        else if Length(FNamedGroups) > 0 then
          // with a group name in the pattern, \k must name a group (B.1.2:
          // k is no identity escape under [+NamedCaptureGroups])
          raise EConvertError.Create(
            'Invalid regular expression: invalid named reference')
        else
          EmitCharMatch(Ord('k'));
      end;
    '1'..'9':
      begin
        I := FPos - 1;
        BackrefIdx := Ord(C) - Ord('0');
        while not AtEnd and (Peek >= '0') and (Peek <= '9') do
        begin
          BackrefIdx := BackrefIdx * 10 + (Ord(Advance) - Ord('0'));
          // Saturate one past the largest index, so many digits neither
          // overflow nor wrap to a small group number.
          if BackrefIdx > BACKREF_INDEX_MASK then
            BackrefIdx := BACKREF_INDEX_MASK + 1;
        end;
        if FUnicode and (BackrefIdx > FPreScanCaptureCount) then
          raise EConvertError.Create(
            'Invalid regular expression: invalid decimal escape in unicode mode');
        // B.1.2: past the group count, without the u or v flag, \8 and \9 are
        // identity escapes and \1-\7 start a legacy octal escape
        if not FUnicode and (BackrefIdx > FPreScanCaptureCount) then
        begin
          FPos := I;
          if (C = '8') or (C = '9') then
          begin
            Inc(FPos);
            EmitCharMatch(Ord(C));
          end
          else
            EmitCharMatch(ParseLegacyOctal);
          Exit;
        end;
        // The index shares its operand with three flag bits. (Without the u
        // flag, Annex B reads a number above the group count as an escape;
        // this engine treats it as a back reference, so a number past the
        // index bits is reported as too large.)
        if BackrefIdx > BACKREF_INDEX_MASK then
          RaiseRegExpTooLarge;
        Emit(EncodeOpBx(RX_BACKREF, BackrefIdx or BackrefFlags));
      end;
    'n': EmitCharMatch($0A);
    'r': EmitCharMatch($0D);
    't': EmitCharMatch($09);
    'v': EmitCharMatch($0B);
    'f': EmitCharMatch($0C);
    '0':
      begin
        if FUnicode and not AtEnd and (Peek >= '0') and (Peek <= '9') then
          raise EConvertError.Create(
            'Invalid regular expression: invalid decimal escape in unicode mode');
        if not AtEnd and (Peek >= '0') and (Peek <= '7') then
        begin
          // B.1.2 LegacyOctalEscape
          Dec(FPos);
          EmitCharMatch(ParseLegacyOctal);
        end
        else
          EmitCharMatch(0);
      end;
    'x':
      begin
        if FUnicode then
          EmitCharMatch(ParseHexEscape(2))
        else
        begin
          I := FPos;
          try
            EmitCharMatch(ParseHexEscape(2));
          except
            on E: EConvertError do
            begin
              FPos := I;
              EmitCharMatch(Ord('x'));
            end;
          end;
        end;
      end;
    'u':
      EmitCharMatch(ParseUnicodeEscapeOrU);
    'c':
      begin
        if not AtEnd and (((Peek >= 'a') and (Peek <= 'z')) or
           ((Peek >= 'A') and (Peek <= 'Z'))) then
          EmitCharMatch(Ord(Advance) mod 32)
        else if FUnicode then
          raise EConvertError.Create(
            'Invalid regular expression: invalid control escape in unicode mode')
        else
        begin
          // B.1.2 ExtendedAtom :: \ [lookahead = c]: the backslash itself,
          // then c as the next atom
          Dec(FPos);
          EmitCharMatch(Ord('\'));
        end;
      end;
  else
    if FUnicode and not CharInSet(C, ['/', '^', '$', '\', '.', '*', '+',
       '?', '(', ')', '[', ']', '{', '}', '|']) then
      raise EConvertError.Create(
        'Invalid regular expression: invalid escape in unicode mode')
    else
      EmitCharMatch(EscapedCodePoint(C));
  end;
end;

procedure TRegExpCompiler.CompileEscape(
  var ARanges: array of TRegExpCharRange; var ARangeCount: Integer);
var
  C: Char;
  PropertyName: string;
  CodePoint: Cardinal;
  AllRange: array[0..0] of TRegExpCharRange;
  PropertyRangeCount, ComplementRangeCount, I: Integer;
begin
  C := Advance;
  case C of
    'd', 'D', 'w', 'W', 's', 'S':
      AddBuiltinCharClass(C, ARanges, ARangeCount);
    'n': AddRange(ARanges, ARangeCount, $0A, $0A);
    'r': AddRange(ARanges, ARangeCount, $0D, $0D);
    't': AddRange(ARanges, ARangeCount, $09, $09);
    'v': AddRange(ARanges, ARangeCount, $0B, $0B);
    'f': AddRange(ARanges, ARangeCount, $0C, $0C);
    '0':
      begin
        if FUnicode and not AtEnd and (Peek >= '0') and (Peek <= '9') then
          raise EConvertError.Create(
            'Invalid regular expression: invalid decimal escape in unicode mode');
        if not AtEnd and (Peek >= '0') and (Peek <= '7') then
        begin
          Dec(FPos);
          CodePoint := ParseLegacyOctal;
          AddRange(ARanges, ARangeCount, CodePoint, CodePoint);
        end
        else
          AddRange(ARanges, ARangeCount, 0, 0);
      end;
    'x':
      begin
        if FUnicode then
          CodePoint := ParseHexEscape(2)
        else
        begin
          I := FPos;
          try
            CodePoint := ParseHexEscape(2);
          except
            on E: EConvertError do
            begin
              FPos := I;
              CodePoint := Ord('x');
            end;
          end;
        end;
        AddRange(ARanges, ARangeCount, CodePoint, CodePoint);
      end;
    'u':
      begin
        CodePoint := ParseUnicodeEscapeOrU;
        AddRange(ARanges, ARangeCount, CodePoint, CodePoint);
      end;
    '1'..'7':
      if FUnicode then
        raise EConvertError.Create(
          'Invalid regular expression: invalid class escape in unicode mode')
      else
      begin
        // B.1.2 ClassEscape: a legacy octal escape
        Dec(FPos);
        CodePoint := ParseLegacyOctal;
        AddRange(ARanges, ARangeCount, CodePoint, CodePoint);
      end;
    'p', 'P':
      begin
        if FUnicode and Match('{') then
        begin
          PropertyName := '';
          while not AtEnd and (Peek <> '}') do
            PropertyName := PropertyName + Advance;
          if not Match('}') then
            raise EConvertError.Create('Unterminated Unicode property escape');
          if C = 'P' then
          begin
            NeedRangeBuffer(rbProperty);
            NeedRangeBuffer(rbComplement);
            PropertyRangeCount := 0;
            GetUnicodePropertyRanges(PropertyName, FRangeBuffers[rbProperty],
              PropertyRangeCount);
            AllRange[0].Lo := 0;
            AllRange[0].Hi := $10FFFF;
            SubtractRanges(AllRange, 1, FRangeBuffers[rbProperty],
              PropertyRangeCount, FRangeBuffers[rbComplement],
              ComplementRangeCount);
            for I := 0 to ComplementRangeCount - 1 do
              AddRange(ARanges, ARangeCount,
                FRangeBuffers[rbComplement][I].Lo,
                FRangeBuffers[rbComplement][I].Hi);
          end
          else
            GetUnicodePropertyRanges(PropertyName, ARanges, ARangeCount);
        end
        else if FUnicode then
          raise EConvertError.Create(
            'Invalid regular expression: invalid escape in unicode mode')
        else
          AddRange(ARanges, ARangeCount, Ord(C), Ord(C));
      end;
    'b':
      AddRange(ARanges, ARangeCount, $08, $08);
    'c':
      begin
        if not AtEnd and (((Peek >= 'a') and (Peek <= 'z')) or
           ((Peek >= 'A') and (Peek <= 'Z'))) then
        begin
          // Read once: Pascal does not fix the order a call's arguments
          // are evaluated.
          CodePoint := Ord(Advance) mod 32;
          AddRange(ARanges, ARangeCount, CodePoint, CodePoint);
        end
        else if FUnicode then
          raise EConvertError.Create(
            'Invalid regular expression: invalid control escape in unicode mode')
        else if not AtEnd and (((Peek >= '0') and (Peek <= '9')) or (Peek = '_')) then
        begin
          // B.1.2 ClassControlLetter: a decimal digit or _
          CodePoint := Ord(Advance) mod 32;
          AddRange(ARanges, ARangeCount, CodePoint, CodePoint);
        end
        else
        begin
          // B.1.2 ClassAtomNoDash :: \ [lookahead = c]: the backslash, then c
          Dec(FPos);
          AddRange(ARanges, ARangeCount, Ord('\'), Ord('\'));
        end;
      end;
  else
    if FUnicode and not CharInSet(C, ['/', '^', '$', '\', '.', '*', '+',
       '?', '(', ')', '[', ']', '{', '}', '|', '-']) then
      raise EConvertError.Create(
        'Invalid regular expression: invalid escape in unicode mode')
    else
    begin
      CodePoint := EscapedCodePoint(C);
      AddRange(ARanges, ARangeCount, CodePoint, CodePoint);
    end;
  end;
end;

procedure TRegExpCompiler.CompileCharacterClass;
var
  RangeCount: Integer;
  Negated: Boolean;
  C: Char;
  Lo, Hi: Cardinal;
  SavePos: Integer;
  IsClassEscape: Boolean;
begin
  Negated := Match('^');
  NeedRangeBuffer(rbClass);
  RangeCount := 0;
  while not AtEnd and (Peek <> ']') do
  begin
    if Peek = '\' then
    begin
      Inc(FPos);
      IsClassEscape := CharInSet(Peek, ['d', 'D', 'w', 'W', 's', 'S']) or
        (FUnicode and CharInSet(Peek, ['p', 'P']));
      SavePos := RangeCount;
      CompileEscape(FRangeBuffers[rbClass], RangeCount);
      if (not AtEnd) and (Peek = '-') and (PeekAt(1) <> ']') then
      begin
        if IsClassEscape and FUnicode then
          raise EConvertError.Create(
            'Invalid regular expression: character class escape in range');
        // B.1.2 NonemptyClassRanges: without the u or v flag, a class escape
        // before - makes no range; the - is the next class atom
        if IsClassEscape then
          Continue;
        if RangeCount > SavePos then
        begin
          Lo := FRangeBuffers[rbClass][RangeCount - 1].Lo;
          Dec(RangeCount);
          Inc(FPos);
          if Peek = '\' then
          begin
            Inc(FPos);
            if FUnicode and CharInSet(Peek,
               ['d', 'D', 'w', 'W', 's', 'S', 'p', 'P']) then
              raise EConvertError.Create(
                'Invalid regular expression: character class escape in range');
            if CharInSet(Peek, ['d', 'D', 'w', 'W', 's', 'S']) then
            begin
              // B.1.2: a class escape after - makes no range either
              AddRange(FRangeBuffers[rbClass], RangeCount, Lo, Lo);
              AddRange(FRangeBuffers[rbClass], RangeCount, Ord('-'), Ord('-'));
              CompileEscape(FRangeBuffers[rbClass], RangeCount);
              Continue;
            end;
            SavePos := RangeCount;
            CompileEscape(FRangeBuffers[rbClass], RangeCount);
            if RangeCount > SavePos then
            begin
              Hi := FRangeBuffers[rbClass][RangeCount - 1].Lo;
              Dec(RangeCount);
              if Lo > Hi then
                raise EConvertError.Create(
                  'Invalid regular expression: range out of order in character class');
              AddRange(FRangeBuffers[rbClass], RangeCount, Lo, Hi);
            end;
          end
          else
          begin
            Hi := ReadCodePoint;
            if Lo > Hi then
              raise EConvertError.Create(
                'Invalid regular expression: range out of order in character class');
            AddRange(FRangeBuffers[rbClass], RangeCount, Lo, Hi);
          end;
        end;
      end;
      Continue;
    end;
    Lo := ReadCodePoint;
    if (not AtEnd) and (Peek = '-') and (PeekAt(1) <> ']') then
    begin
      Inc(FPos);
      if Peek = '\' then
      begin
        SavePos := RangeCount;
        Inc(FPos);
        if FUnicode and CharInSet(Peek,
           ['d', 'D', 'w', 'W', 's', 'S', 'p', 'P']) then
          raise EConvertError.Create(
            'Invalid regular expression: character class escape in range');
        if CharInSet(Peek, ['d', 'D', 'w', 'W', 's', 'S']) then
        begin
          AddRange(FRangeBuffers[rbClass], RangeCount, Lo, Lo);
          AddRange(FRangeBuffers[rbClass], RangeCount, Ord('-'), Ord('-'));
          CompileEscape(FRangeBuffers[rbClass], RangeCount);
          Continue;
        end;
        CompileEscape(FRangeBuffers[rbClass], RangeCount);
        if RangeCount > SavePos then
        begin
          Hi := FRangeBuffers[rbClass][RangeCount - 1].Lo;
          Dec(RangeCount);
          if Lo > Hi then
            raise EConvertError.Create(
              'Invalid regular expression: range out of order in character class');
          AddRange(FRangeBuffers[rbClass], RangeCount, Lo, Hi);
        end;
      end
      else
      begin
        Hi := ReadCodePoint;
        if Lo > Hi then
          raise EConvertError.Create(
            'Invalid regular expression: range out of order in character class');
        AddRange(FRangeBuffers[rbClass], RangeCount, Lo, Hi);
      end;
    end
    else
      AddRange(FRangeBuffers[rbClass], RangeCount, Lo, Lo);
  end;
  if not Match(']') then
    raise EConvertError.Create('Unterminated character class');
  EmitCharClassRanges(FRangeBuffers[rbClass], RangeCount, Negated);
end;

procedure TRegExpCompiler.CompileModifierGroup;
var
  C: Char;
  EnableFlags, DisableFlags: string;
  InDisable: Boolean;
  SavedModifier: TModifierState;
begin
  EnableFlags := '';
  DisableFlags := '';
  InDisable := False;
  while not AtEnd and (Peek <> ':') and (Peek <> ')') do
  begin
    C := Advance;
    if C = '-' then
    begin
      if InDisable then
        raise EConvertError.Create(
          'Invalid regular expression: unexpected - in modifier group');
      InDisable := True;
      Continue;
    end;
    // C is one UTF-16 code unit: name the whole character it starts
    if not CharInSet(C, ['i', 'm', 's']) then
      raise EConvertError.CreateFmt(
        'Invalid regular expression: ''%s'' is not a valid modifier flag',
        [DescribeCharacterAt(FPattern, FPos - 1)]);
    if InDisable then
    begin
      if Pos(C, DisableFlags) > 0 then
        raise EConvertError.CreateFmt(
          'Invalid regular expression: duplicate modifier flag ''%s''', [C]);
      if Pos(C, EnableFlags) > 0 then
        raise EConvertError.CreateFmt(
          'Invalid regular expression: ''%s'' in both enable and disable', [C]);
      DisableFlags := DisableFlags + C;
    end
    else
    begin
      if Pos(C, EnableFlags) > 0 then
        raise EConvertError.CreateFmt(
          'Invalid regular expression: duplicate modifier flag ''%s''', [C]);
      EnableFlags := EnableFlags + C;
    end;
  end;
  if (EnableFlags = '') and (DisableFlags = '') then
    raise EConvertError.Create(
      'Invalid regular expression: modifier group must enable or disable at least one flag');
  if not Match(':') then
    raise EConvertError.Create(
      'Invalid regular expression: modifier group must use (?flags:...) syntax');
  SavedModifier := FModifier;
  if Pos('i', EnableFlags) > 0 then FModifier.IgnoreCase := True;
  if Pos('m', EnableFlags) > 0 then FModifier.Multiline := True;
  if Pos('s', EnableFlags) > 0 then FModifier.DotAll := True;
  if Pos('i', DisableFlags) > 0 then FModifier.IgnoreCase := False;
  if Pos('m', DisableFlags) > 0 then FModifier.Multiline := False;
  if Pos('s', DisableFlags) > 0 then FModifier.DotAll := False;
  CompileDisjunction;
  if not Match(')') then
    raise EConvertError.Create('Unterminated modifier group');
  FModifier := SavedModifier;
end;

procedure TRegExpCompiler.CompileGroup;
var
  SaveAltDepth: Integer;
  SavedBackward: Boolean;
  GroupName: string;
  CaptureIdx, I: Integer;
  SplitHole, JumpHole: Integer;
  LookStart: Integer;
  IsNegative: Boolean;
begin
  Inc(FAltStackDepth);
  if FAltStackDepth >= Length(FAltStack) then
    SetLength(FAltStack, FAltStackDepth * 2 + 4);
  FAltStack[FAltStackDepth] := 0;
  if Match('?') then
  begin
    if Match(':') then
    begin
      CompileDisjunction;
      if not Match(')') then
        raise EConvertError.Create('Unterminated non-capturing group');
    end
    else if Match('=') then
    begin
      SplitHole := EmitHole;
      FCode[SplitHole] := EncodeOpBx(RX_LOOKAHEAD, 0);
      SavedBackward := FBackward;
      FBackward := False;
      LookStart := CurrentPC;
      CompileDisjunction;
      FBackward := SavedBackward;
      if not Match(')') then
        raise EConvertError.Create('Unterminated lookahead');
      Emit(EncodeOp(RX_MATCH));
      PatchHole(SplitHole, CurrentPC);
      FCode[SplitHole] := EncodeLookaroundInstruction(RX_LOOKAHEAD, CurrentPC, False);
    end
    else if Match('!') then
    begin
      SplitHole := EmitHole;
      FCode[SplitHole] := EncodeOpBx(RX_LOOKAHEAD, 0);
      SavedBackward := FBackward;
      FBackward := False;
      CompileDisjunction;
      FBackward := SavedBackward;
      if not Match(')') then
        raise EConvertError.Create('Unterminated negative lookahead');
      Emit(EncodeOp(RX_MATCH));
      PatchHole(SplitHole, CurrentPC);
      FCode[SplitHole] := EncodeLookaroundInstruction(RX_LOOKAHEAD, CurrentPC, True);
    end
    else if Match('<') then
    begin
      if Match('=') then
      begin
        SplitHole := EmitHole;
        FCode[SplitHole] := EncodeOpBx(RX_LOOKBEHIND, 0);
        SavedBackward := FBackward;
        FBackward := True;
        CompileDisjunction;
        FBackward := SavedBackward;
        if not Match(')') then
          raise EConvertError.Create('Unterminated lookbehind');
        Emit(EncodeOp(RX_MATCH));
        PatchHole(SplitHole, CurrentPC);
        FCode[SplitHole] := EncodeLookaroundInstruction(RX_LOOKBEHIND, CurrentPC, False);
      end
      else if Match('!') then
      begin
        SplitHole := EmitHole;
        FCode[SplitHole] := EncodeOpBx(RX_LOOKBEHIND, 0);
        SavedBackward := FBackward;
        FBackward := True;
        CompileDisjunction;
        FBackward := SavedBackward;
        if not Match(')') then
          raise EConvertError.Create('Unterminated negative lookbehind');
        Emit(EncodeOp(RX_MATCH));
        PatchHole(SplitHole, CurrentPC);
        FCode[SplitHole] := EncodeLookaroundInstruction(RX_LOOKBEHIND, CurrentPC, True);
      end
      else
      begin
        GroupName := ParseGroupName;
        AddCapture;
        CaptureIdx := FCaptureCount;
        // Backward capture groups still store source-order [start, end] slots.
        if FBackward then
          Emit(EncodeOpBx(RX_SAVE, CaptureIdx * 2 + 1))
        else
          Emit(EncodeOpBx(RX_SAVE, CaptureIdx * 2));
        CompileDisjunction;
        if not Match(')') then
          raise EConvertError.Create('Unterminated named capture group');
        if FBackward then
          Emit(EncodeOpBx(RX_SAVE, CaptureIdx * 2))
        else
          Emit(EncodeOpBx(RX_SAVE, CaptureIdx * 2 + 1));
      end;
    end
    else if CharInSet(Peek, ['i', 'm', 's', '-']) then
    begin
      CompileModifierGroup;
    end
    else
      raise EConvertError.Create('Invalid group syntax');
  end
  else
  begin
    AddCapture;
    CaptureIdx := FCaptureCount;
    // Backward capture groups still store source-order [start, end] slots.
    if FBackward then
      Emit(EncodeOpBx(RX_SAVE, CaptureIdx * 2 + 1))
    else
      Emit(EncodeOpBx(RX_SAVE, CaptureIdx * 2));
    CompileDisjunction;
    if not Match(')') then
      raise EConvertError.Create('Unterminated capturing group');
    if FBackward then
      Emit(EncodeOpBx(RX_SAVE, CaptureIdx * 2))
    else
      Emit(EncodeOpBx(RX_SAVE, CaptureIdx * 2 + 1));
  end;
  if FAltStackDepth > 0 then
    Dec(FAltStackDepth);
end;

procedure TRegExpCompiler.CompileAtom;
var
  C: Char;
  CodePoint: Cardinal;
begin
  C := Peek;
  case C of
    '(':
      begin
        Inc(FPos);
        CompileGroup;
      end;
    '[':
      begin
        Inc(FPos);
        if FUnicodeSets then
          CompileUnicodeSetsClass
        else
          CompileCharacterClass;
      end;
    '.':
      begin
        Inc(FPos);
        if FModifier.DotAll then
          Emit(EncodeOpBx(RX_ANY, 1))
        else
          Emit(EncodeOpBx(RX_ANY, 0));
      end;
    '^':
      begin
        Inc(FPos);
        if FModifier.Multiline then
          Emit(EncodeOpBx(RX_ASSERT_START, 1))
        else
          Emit(EncodeOpBx(RX_ASSERT_START, 0));
      end;
    '$':
      begin
        Inc(FPos);
        if FModifier.Multiline then
          Emit(EncodeOpBx(RX_ASSERT_END, 1))
        else
          Emit(EncodeOpBx(RX_ASSERT_END, 0));
      end;
    '\':
      begin
        Inc(FPos);
        if AtEnd then
          raise EConvertError.Create(
            'Invalid regular expression: \ at end of pattern');
        CompileEscapeAtom;
      end;
  else
    begin
      if FUnicode and CharInSet(C, ['{', '}', ']']) then
        raise EConvertError.Create('Invalid regular expression: unexpected token');
      CodePoint := ReadCodePoint;
      EmitCharMatch(CodePoint);
    end;
  end;
end;

procedure TRegExpCompiler.EnsureCodeCapacity(ANeeded: Integer);
begin
  if Int64(FCodeLen) + ANeeded > REGEXP_MAX_PROGRAM_LENGTH then
    RaiseRegExpTooLarge;
  if FCodeLen + ANeeded >= Length(FCode) then
    GrowCode((FCodeLen + ANeeded) * 2 + 16);
end;

procedure TRegExpCompiler.EmitBody(const ABody: array of UInt32; ALen: Integer);
begin
  EmitBodyAt(ABody, ALen, 0);
end;

procedure TRegExpCompiler.EmitBodyAt(const ABody: array of UInt32;
  ALen: Integer; AOrigStart: Integer);
var
  DstStart, Delta, J: Integer;
  Op: TRegExpOpCode;
  Bx: Integer;
  NegFlag: Integer;
begin
  if ALen <= 0 then
    Exit;

  EnsureCodeCapacity(ALen);
  DstStart := FCodeLen;
  Move(ABody[0], FCode[DstStart], ALen * SizeOf(UInt32));
  Delta := DstStart - AOrigStart;
  if Delta <> 0 then
  begin
    for J := DstStart to DstStart + ALen - 1 do
    begin
      Op := TRegExpOpCode(FCode[J] and $FF);
      case Op of
        RX_SPLIT, RX_SPLIT_LAZY, RX_JUMP:
          begin
            Bx := Integer(FCode[J] shr 8);
            Inc(Bx, Delta);
            FCode[J] := EncodeOpBx(Op, Bx);
          end;
        RX_LOOKAHEAD, RX_LOOKBEHIND:
          begin
            Bx := Integer(FCode[J] shr 8);
            NegFlag := Bx and LOOK_NEGATED_FLAG;
            Bx := (Bx and LOOK_TARGET_MASK) + Delta;
            FCode[J] := EncodeLookaroundInstruction(Op, Bx, NegFlag <> 0);
          end;
      end;
    end;
  end;
  Inc(FCodeLen, ALen);
end;

procedure TRegExpCompiler.CompileQuantifier(AAtomStart: Integer);
var
  SplitPC: Integer;
  MinCount, MaxCount: Int64;
  I: Integer;
  Lazy: Boolean;
  C: Char;
  BodyLen: Integer;
  BodyCode: array of UInt32;
  MinDigits, MaxDigits: string;
  PrevSplit: Integer;
  SavePos: Integer;
  ClearOperand: Integer;
  HasCaptureClear: Boolean;
  NeedsRepeatGuard: Boolean;

  // Whether every match of the body consumes at least one code unit: no
  // path from the body's start to its end passes only instructions that
  // match empty. Conservative: an instruction it does not model counts as
  // reaching the end. A string set consumes, because AddStringSet keeps
  // only strings of two or more code points beside its single-character
  // class. A class holding the empty string reaches the end through the
  // RX_SPLIT that EmitClassContents puts before its other members.
  function BodyAlwaysConsumes: Boolean;
  var
    Visited: array of Boolean;
    Pending: array of Integer;
    PendingCount: Integer;
    J, Target: Integer;
    Instr: UInt32;
    ReachesEnd: Boolean;

    procedure Visit(APC: Integer);
    begin
      APC := APC - AAtomStart;
      if (APC < 0) or (APC >= BodyLen) then
        ReachesEnd := True
      else if not Visited[APC] then
      begin
        Visited[APC] := True;
        Pending[PendingCount] := APC;
        Inc(PendingCount);
      end;
    end;

  begin
    CheckWorkspace(Int64(BodyLen) * (SizeOf(Boolean) + SizeOf(Integer)));
    SetLength(Visited, BodyLen);
    SetLength(Pending, BodyLen);
    PendingCount := 0;
    ReachesEnd := False;
    Visit(AAtomStart);
    while (PendingCount > 0) and not ReachesEnd do
    begin
      Dec(PendingCount);
      J := AAtomStart + Pending[PendingCount];
      Instr := FCode[J];
      Target := Integer(Instr shr 8);
      case TRegExpOpCode(Instr and $FF) of
        RX_CHAR, RX_CHAR_CLASS, RX_CHAR_CLASS_NEG, RX_ANY, RX_STRING_SET,
        RX_FAIL:
          ;
        RX_SAVE, RX_ASSERT_START, RX_ASSERT_END, RX_ASSERT_WORD,
        RX_CLEAR_CAPTURES, RX_REPEAT_ENTER, RX_REPEAT_CHECK, RX_BACKREF:
          Visit(J + 1);
        RX_SPLIT, RX_SPLIT_LAZY:
          begin
            Visit(J + 1);
            Visit(Target);
          end;
        RX_JUMP:
          Visit(Target);
        RX_LOOKAHEAD, RX_LOOKBEHIND:
          // A lookaround consumes nothing; matching continues at its end.
          Visit(Target and LOOK_TARGET_MASK);
        RX_CAPTURE_UNDEFINED_JUMP:
          begin
            Visit(J + 1);
            Visit(J + 2);
          end;
      else
        ReachesEnd := True;
      end;
    end;
    Result := not ReachesEnd;
  end;

  function BodyRequiresProgress: Boolean;
  var
    Op: TRegExpOpCode;
  begin
    if BodyLen <> 1 then
      Exit(False);
    Op := TRegExpOpCode(BodyCode[0] and $FF);
    Result := Op in [RX_CHAR, RX_CHAR_CLASS, RX_CHAR_CLASS_NEG, RX_ANY];
  end;

  function TryBuildCaptureClearOperand(out AOperand: Integer): Boolean;
  var
    GroupIndex: Integer;
    Instr: UInt32;
    J: Integer;
    MaxGroup: Integer;
    MinGroup: Integer;
    Op: TRegExpOpCode;
    SlotIndex: Integer;
  begin
    MinGroup := High(Integer);
    MaxGroup := -1;
    for J := 0 to BodyLen - 1 do
    begin
      Instr := BodyCode[J];
      Op := TRegExpOpCode(Instr and $FF);
      if Op <> RX_SAVE then
        Continue;
      SlotIndex := Integer(Instr shr 8);
      GroupIndex := SlotIndex div 2;
      if GroupIndex <= 0 then
        Continue;
      if GroupIndex < MinGroup then
        MinGroup := GroupIndex;
      if GroupIndex > MaxGroup then
        MaxGroup := GroupIndex;
    end;

    Result := MaxGroup >= MinGroup;
    if not Result then
      Exit;
    if (MinGroup > CLEAR_CAPTURE_COUNT_MASK) or
       ((MaxGroup - MinGroup + 1) > CLEAR_CAPTURE_COUNT_MASK) then
      raise EConvertError.Create('Too many captures in quantified atom');
    AOperand := (MinGroup shl CLEAR_CAPTURE_COUNT_BITS) or
      (MaxGroup - MinGroup + 1);
  end;

  procedure EmitCaptureClearIfNeeded;
  begin
    if HasCaptureClear then
      Emit(EncodeOpBx(RX_CLEAR_CAPTURES, ClearOperand));
  end;

  procedure EmitOptionalBody;
  begin
    if NeedsRepeatGuard then
      Emit(EncodeOp(RX_REPEAT_ENTER));
    EmitCaptureClearIfNeeded;
    EmitBodyAt(BodyCode, BodyLen, AAtomStart);
    if NeedsRepeatGuard then
      Emit(EncodeOp(RX_REPEAT_CHECK));
  end;
begin
  if AtEnd then
    Exit;
  C := Peek;
  MinCount := -1;
  MaxCount := -1;
  SavePos := FPos;
  case C of
    '*': begin MinCount := 0; MaxCount := -1; Inc(FPos); end;
    '+': begin MinCount := 1; MaxCount := -1; Inc(FPos); end;
    '?': begin MinCount := 0; MaxCount := 1; Inc(FPos); end;
    '{':
      begin
        Inc(FPos);
        if AtEnd or not CharInSet(Peek, ['0'..'9']) then
        begin
          Dec(FPos);
          Exit;
        end;
        MinCount := ParseQuantifierBound(MinDigits);
        if Match(',') then
        begin
          if Peek = '}' then
            MaxCount := -1
          else
            MaxCount := ParseQuantifierBound(MaxDigits);
        end
        else
        begin
          MaxCount := MinCount;
          MaxDigits := MinDigits;
        end;
        if not Match('}') then
        begin
          FPos := SavePos;
          Exit;
        end;
        // ES2026 §22.2.1.1: compare the bounds' mathematical values.
        if (MaxCount >= 0) and
           (CompareDecimalDigits(MinDigits, MaxDigits) > 0) then
          raise EConvertError.Create(
            'Invalid regular expression: numbers out of order in quantifier');
      end;
  else
    Exit;
  end;
  Lazy := Match('?');
  BodyLen := CurrentPC - AAtomStart;
  if BodyLen = 0 then
    Exit;
  // After its minimum, a repetition stops at an iteration that matches
  // empty, so it runs at most MinCount + MaxInt iterations, and at most
  // MaxInt when every iteration consumes: a larger maximum is no maximum.
  if (MaxCount >= MinCount + MaxInt) or
     ((MaxCount >= MaxInt) and BodyAlwaysConsumes) then
    MaxCount := -1;
  if (MinCount >= QUANTIFIER_UNREACHABLE_MIN) and BodyAlwaysConsumes then
  begin
    // Each iteration consumes at least one code unit and no string has
    // MinCount of them: the repetition never matches.
    FCodeLen := AAtomStart;
    Emit(EncodeOp(RX_FAIL));
    Exit;
  end;
  { once a count is past the limit the program is never used, so no later
    repetition is copied either: a copy could meet another size limit and
    make a pattern that only has the limit an early error }
  if FQuantifierLimitHit or (MinCount > REGEXP_MAX_QUANTIFIER_BOUND) or
     (MaxCount > REGEXP_MAX_QUANTIFIER_BOUND) then
  begin
    { the atom stays as one copy }
    FQuantifierLimitHit := True;
    Exit;
  end;
  try
    CheckTableResize(0, BodyLen, SizeOf(UInt32));
    SetLength(BodyCode, BodyLen);
    Move(FCode[AAtomStart], BodyCode[0], BodyLen * SizeOf(UInt32));
    HasCaptureClear := TryBuildCaptureClearOperand(ClearOperand);
    NeedsRepeatGuard := not BodyRequiresProgress;
    FCodeLen := AAtomStart;
    for I := 1 to Integer(MinCount) do
    begin
      EmitCaptureClearIfNeeded;
      EmitBodyAt(BodyCode, BodyLen, AAtomStart);
    end;
    if MaxCount = -1 then
    begin
      SplitPC := CurrentPC;
      if Lazy then
        Emit(EncodeOpBx(RX_SPLIT_LAZY, 0))
      else
        Emit(EncodeOpBx(RX_SPLIT, 0));
      EmitOptionalBody;
      Emit(EncodeOpBx(RX_JUMP, SplitPC));
      PatchHole(SplitPC, CurrentPC);
    end
    else
    begin
      // x{0,3} compiles as (?:x(?:x(?:x)?)?)?: once an optional iteration is
      // skipped, matching continues after the last copy instead of trying
      // each remaining copy in turn. Until the end is known, each split's
      // operand links to the previous split (index + 1, 0 for none).
      PrevSplit := -1;
      for I := Integer(MinCount) + 1 to Integer(MaxCount) do
      begin
        SplitPC := CurrentPC;
        if Lazy then
          Emit(EncodeOpBx(RX_SPLIT_LAZY, PrevSplit + 1))
        else
          Emit(EncodeOpBx(RX_SPLIT, PrevSplit + 1));
        PrevSplit := SplitPC;
        EmitOptionalBody;
      end;
      while PrevSplit >= 0 do
      begin
        SplitPC := PrevSplit;
        PrevSplit := Integer(FCode[SplitPC] shr 8) - 1;
        PatchHole(SplitPC, CurrentPC);
      end;
    end;
  finally
    Dec(FTableBytes, Int64(Length(BodyCode)) * SizeOf(UInt32));
  end;
end;

function IsQuantifierChar(C: Char): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := (C = '*') or (C = '+') or (C = '?') or (C = '{');
end;

function TRegExpCompiler.HasBracedQuantifierAtCurrentPosition: Boolean;
var
  Offset: Integer;
begin
  if Peek <> '{' then
    Exit(False);

  Offset := 1;
  if not CharInSet(PeekAt(Offset), ['0'..'9']) then
    Exit(False);
  while CharInSet(PeekAt(Offset), ['0'..'9']) do
    Inc(Offset);
  if PeekAt(Offset) = '}' then
    Exit(True);
  if PeekAt(Offset) <> ',' then
    Exit(False);

  Inc(Offset);
  while CharInSet(PeekAt(Offset), ['0'..'9']) do
    Inc(Offset);
  Result := PeekAt(Offset) = '}';
end;

procedure TRegExpCompiler.CompileTerm;
var
  AtomStart: Integer;
  C: Char;
  IsAssertion, IsLookahead: Boolean;
begin
  C := Peek;
  IsLookahead := (C = '(') and (PeekAt(1) = '?') and ((PeekAt(2) = '=') or (PeekAt(2) = '!'));
  if CharInSet(C, ['*', '+', '?']) or
     ((C = '{') and HasBracedQuantifierAtCurrentPosition) then
    raise EConvertError.Create('Invalid regular expression: nothing to repeat');
  IsAssertion := (C = '^') or (C = '$') or
    ((C = '\') and ((PeekAt(1) = 'b') or (PeekAt(1) = 'B')));
  if (C = '(') and (PeekAt(1) = '?') and
     ((PeekAt(2) = '=') or (PeekAt(2) = '!') or
      ((PeekAt(2) = '<') and ((PeekAt(3) = '=') or (PeekAt(3) = '!')))) then
    IsAssertion := True;
  AtomStart := CurrentPC;
  CompileAtom;
  // ES2026 B.1.2 QuantifiableAssertion: only a lookahead, and only without
  // the u or v flag; ^, $, \b, \B and lookbehinds are never quantifiable
  if (not AtEnd) and IsAssertion and
     (CharInSet(Peek, ['*', '+', '?']) or ((Peek = '{') and HasBracedQuantifierAtCurrentPosition)) and
     (FUnicode or not IsLookahead) then
    raise EConvertError.Create(
      'Invalid regular expression: nothing to repeat');
  CompileQuantifier(AtomStart);
end;

// ES2026 §22.2.2.3.4 MatchSequence(m1, m2, direction)
procedure TRegExpCompiler.CompileAlternative;
var
  TermStart: Integer;
  TermCount: Integer;
  TermIndex: Integer;
  Terms: array of TRegExpTermCode;
begin
  if not FBackward then
  begin
    while not AtEnd and (Peek <> '|') and (Peek <> ')') do
      CompileTerm;
    Exit;
  end;

  try
    TermCount := 0;
    CheckTableResize(0, 8, SizeOf(TRegExpTermCode));
    SetLength(Terms, 8);
    while not AtEnd and (Peek <> '|') and (Peek <> ')') do
    begin
      TermStart := CurrentPC;
      CompileTerm;
      if TermCount >= Length(Terms) then
      begin
        CheckTableResize(Length(Terms), TermCount * 2 + 8, SizeOf(TRegExpTermCode));
        SetLength(Terms, TermCount * 2 + 8);
      end;
      Terms[TermCount].Length := CurrentPC - TermStart;
      Terms[TermCount].OriginalStart := TermStart;
      CheckTableResize(0, Terms[TermCount].Length, SizeOf(UInt32));
      SetLength(Terms[TermCount].Code, Terms[TermCount].Length);
      if Terms[TermCount].Length > 0 then
        Move(FCode[TermStart], Terms[TermCount].Code[0],
          Terms[TermCount].Length * SizeOf(UInt32));
      FCodeLen := TermStart;
      Inc(TermCount);
    end;

    for TermIndex := TermCount - 1 downto 0 do
      EmitBodyAt(Terms[TermIndex].Code, Terms[TermIndex].Length,
        Terms[TermIndex].OriginalStart);
  finally
    for TermIndex := 0 to High(Terms) do
      Dec(FTableBytes, Int64(Length(Terms[TermIndex].Code)) * SizeOf(UInt32));
    Dec(FTableBytes, Int64(Length(Terms)) * SizeOf(TRegExpTermCode));
  end;
end;

procedure TRegExpCompiler.InsertSplitAt(APos: Integer);
var
  I: Integer;
  Op: TRegExpOpCode;
  Bx: Integer;
  Negated: Boolean;
begin
  EnsureCodeCapacity(1);
  Move(FCode[APos], FCode[APos + 1], (FCodeLen - APos) * SizeOf(UInt32));
  FCode[APos] := EncodeOpBx(RX_SPLIT, 0);
  Inc(FCodeLen);
  for I := APos + 1 to FCodeLen - 1 do
  begin
    Op := TRegExpOpCode(FCode[I] and $FF);
    case Op of
      RX_SPLIT, RX_SPLIT_LAZY, RX_JUMP:
        begin
          Bx := Integer(FCode[I] shr 8);
          if Bx >= APos then
          begin
            Inc(Bx);
            FCode[I] := EncodeOpBx(Op, Bx);
          end;
        end;
      RX_LOOKAHEAD, RX_LOOKBEHIND:
        begin
          Bx := Integer(FCode[I] shr 8);
          Negated := (Bx and LOOK_NEGATED_FLAG) <> 0;
          Bx := Bx and LOOK_TARGET_MASK;
          if Bx >= APos then
            FCode[I] := EncodeLookaroundInstruction(Op, Bx + 1, Negated);
        end;
    end;
  end;
end;

procedure TRegExpCompiler.CompileDisjunction;
var
  StartPC: Integer;
  JumpHoles: array of Integer;
  JumpCount, I: Integer;
begin
  // Every group and lookaround compiles its body from here.
  EnterNesting;
  try
    JumpCount := 0;
    CheckTableResize(0, 8, SizeOf(Integer));
    SetLength(JumpHoles, 8);
    StartPC := CurrentPC;
    CompileAlternative;
    while (not AtEnd) and (Peek = '|') do
    begin
      Inc(FPos);
      if FAltStackDepth < Length(FAltStack) then
        Inc(FAltStack[FAltStackDepth]);
      // The split goes in front of the alternative just compiled, so only that
      // alternative's code moves. The jump holes of earlier alternatives all sit
      // before StartPC and stay where they are; walking them here would cost
      // time quadratic in the number of alternatives.
      InsertSplitAt(StartPC);
      if JumpCount >= Length(JumpHoles) then
      begin
        CheckTableResize(Length(JumpHoles), JumpCount * 2 + 8, SizeOf(Integer));
        SetLength(JumpHoles, JumpCount * 2 + 8);
      end;
      JumpHoles[JumpCount] := CurrentPC;
      Inc(JumpCount);
      Emit(0);
      PatchHole(StartPC, CurrentPC);
      StartPC := CurrentPC;
      CompileAlternative;
    end;
    for I := 0 to JumpCount - 1 do
      FCode[JumpHoles[I]] := EncodeOpBx(RX_JUMP, CurrentPC);
  finally
    Dec(FTableBytes, Int64(Length(JumpHoles)) * SizeOf(Integer));
    LeaveNesting;
  end;
end;

procedure TRegExpCompiler.CompilePattern;
begin
  Emit(EncodeOpBx(RX_SAVE, 0));
  CompileDisjunction;
  if not AtEnd then
    raise EConvertError.Create('Invalid regular expression: unexpected token');
  Emit(EncodeOpBx(RX_SAVE, 1));
  Emit(EncodeOp(RX_MATCH));
end;

procedure TRegExpCompiler.PreScanNamedGroups;
var
  I, GroupIndex, CloseAngle, Capacity: Integer;
  InCharClass: Boolean;
  GroupName: string;
  // The tree node of each open level's group and of the alternative it is in,
  // or -1 until a named group needs it.
  GroupNodes, AltNodes: array of Integer;
  AltStackDepth: Integer;
begin
  CheckTableResize(0, 64, 2 * SizeOf(Integer));
  SetLength(GroupNodes, 64);
  SetLength(AltNodes, 64);
  AltStackDepth := 0;
  GroupNodes[0] := -1;
  AltNodes[0] := -1;
  I := 1;
  GroupIndex := 0;
  InCharClass := False;
  while I <= Length(FPattern) do
  begin
    CountStep;
    if FPattern[I] = '\' then
    begin
      if I + 1 <= Length(FPattern) then
        Inc(I, 2)
      else
        Inc(I);
      Continue;
    end;
    if FPattern[I] = '[' then
    begin
      InCharClass := True;
      Inc(I);
      Continue;
    end;
    if (FPattern[I] = ']') and InCharClass then
    begin
      InCharClass := False;
      Inc(I);
      Continue;
    end;
    if InCharClass then
    begin
      Inc(I);
      Continue;
    end;
    if FPattern[I] = '|' then
    begin
      AltNodes[AltStackDepth] := -1;
      Inc(I);
      Continue;
    end;
    if FPattern[I] = ')' then
    begin
      if AltStackDepth > 0 then
        Dec(AltStackDepth);
      Inc(I);
      Continue;
    end;
    if FPattern[I] = '(' then
    begin
      Inc(AltStackDepth);
      // Each named group copies the path of open groups down to it, so a deep
      // nest of them would cost memory and time quadratic in the depth before
      // the compiler's own nesting check. Every parenthesis counted here opens
      // a group or lookaround the compiler nests into, so the limit is the
      // same one.
      if AltStackDepth > MAX_NESTING_DEPTH then
        RaiseRegExpNestingLimit(AltStackDepth);
      if AltStackDepth >= Length(GroupNodes) then
      begin
        Capacity := AltStackDepth * 2 + 4;
        CheckTableResize(Length(GroupNodes), Capacity, 2 * SizeOf(Integer));
        SetLength(GroupNodes, Capacity);
        SetLength(AltNodes, Length(GroupNodes));
      end;
      GroupNodes[AltStackDepth] := -1;
      AltNodes[AltStackDepth] := -1;
      if (I + 1 <= Length(FPattern)) and (FPattern[I + 1] = '?') then
      begin
        if (I + 2 <= Length(FPattern)) and (FPattern[I + 2] = '<') then
        begin
          if (I + 3 <= Length(FPattern)) and
             ((FPattern[I + 3] = '=') or (FPattern[I + 3] = '!')) then
          begin
            Inc(I, 3);
            Continue;
          end;
          CloseAngle := I + 3;
          while (CloseAngle <= Length(FPattern)) and
                (FPattern[CloseAngle] <> '>') do
            Inc(CloseAngle);
          if CloseAngle <= Length(FPattern) then
          begin
            Inc(GroupIndex);
            // The source slice and the decoded name can coexist during decoding.
            CheckWorkspace(Int64(CloseAngle - I - 3) * 3 * SizeOf(Char));
            GroupName := DecodeRegExpGroupName(
              Copy(FPattern, I + 3, CloseAngle - I - 3));
            AddNamedGroup(GroupName, GroupIndex, GroupNodes, AltNodes,
              AltStackDepth);
            I := CloseAngle + 1;
            Continue;
          end;
        end;
        Inc(I, 2);
        Continue;
      end;
      Inc(GroupIndex);
    end;
    Inc(I);
  end;
  Dec(FTableBytes, Int64(Length(GroupNodes)) * 2 * SizeOf(Integer));
  GroupNodes := nil;
  AltNodes := nil;
  if FNamedGroupCount < Length(FNamedGroups) then
    CheckTableResize(Length(FNamedGroups), FNamedGroupCount,
      SizeOf(TGocciaRegExpNamedGroup) + 2 * SizeOf(Integer));
  SetLength(FNamedGroups, FNamedGroupCount);
  SetLength(FNamedGroupNext, FNamedGroupCount);
  SetLength(FNamedGroupPathNode, FNamedGroupCount);
  FPreScanCaptureCount := GroupIndex;
end;

function TRegExpCompiler.NewPathNode(AParent: Integer;
  AIsGroup: Boolean): Integer;
var
  Capacity: Integer;
begin
  if FPathNodeCount >= Length(FPathParent) then
  begin
    Capacity := FPathNodeCount * 2 + 16;
    CheckTableResize(Length(FPathParent), Capacity, SizeOf(Integer) + SizeOf(Boolean));
    SetLength(FPathParent, Capacity);
    SetLength(FPathIsGroup, Length(FPathParent));
  end;
  FPathParent[FPathNodeCount] := AParent;
  FPathIsGroup[FPathNodeCount] := AIsGroup;
  Result := FPathNodeCount;
  Inc(FPathNodeCount);
end;

// Records a named group found by the pre-scan: its node in the tree of groups
// and alternatives, and its place in the chain of the groups that share its
// name. A level of the pre-scan's stack has its nodes only once a named group
// has needed them, and loses its alternative node when a `|` starts another
// alternative, so the levels walked here are the ones that changed since the
// previous group. ADepth is the group's own level.
procedure TRegExpCompiler.AddNamedGroup(const AName: string;
  AGroupIndex: Integer; var AGroupNodes, AAltNodes: array of Integer;
  ADepth: Integer);
var
  EntryIndex, Position, Level, Node, Capacity: Integer;
begin
  Inc(FTableBytes, Int64(Length(AName)) * SizeOf(Char));
  Level := ADepth - 1;
  while (Level >= 0) and (AAltNodes[Level] < 0) do
    Dec(Level);
  if Level < 0 then
    Node := -1
  else
    Node := AAltNodes[Level];
  for Level := Level + 1 to ADepth do
  begin
    if AGroupNodes[Level] < 0 then
      AGroupNodes[Level] := NewPathNode(Node, True);
    Node := AGroupNodes[Level];
    if Level < ADepth then
    begin
      AAltNodes[Level] := NewPathNode(Node, False);
      Node := AAltNodes[Level];
    end;
  end;

  if FNamedGroupCount >= Length(FNamedGroups) then
  begin
    Capacity := FNamedGroupCount * 2 + 8;
    CheckTableResize(Length(FNamedGroups), Capacity, SizeOf(TGocciaRegExpNamedGroup) + 2 * SizeOf(Integer));
    SetLength(FNamedGroups, Capacity);
    SetLength(FNamedGroupNext, Length(FNamedGroups));
    SetLength(FNamedGroupPathNode, Length(FNamedGroups));
  end;
  Position := FNamedGroupCount;
  Inc(FNamedGroupCount);
  FNamedGroups[Position].Name := AName;
  FNamedGroups[Position].Index := AGroupIndex;
  FNamedGroupPathNode[Position] := Node;
  FNamedGroupNext[Position] := -1;
  if FNameIndex.TryGetValue(AName, EntryIndex) then
  begin
    FNamedGroupNext[FNameEntries[EntryIndex].Last] := Position;
    FNameEntries[EntryIndex].Last := Position;
    Inc(FNameEntries[EntryIndex].Count);
  end
  else
  begin
    if FNameEntryCount >= Length(FNameEntries) then
    begin
      Capacity := FNameEntryCount * 2 + 8;
      CheckTableResize(Length(FNameEntries), Capacity, SizeOf(TRegExpNameEntry));
      SetLength(FNameEntries, Capacity);
    end;
    FNameEntries[FNameEntryCount].First := Position;
    FNameEntries[FNameEntryCount].Last := Position;
    FNameEntries[FNameEntryCount].Count := 1;
    FNameIndex.Add(AName, FNameEntryCount);
    Inc(FNameEntryCount);
  end;
end;

function TRegExpCompiler.FindNameEntry(const AName: string;
  out AEntry: TRegExpNameEntry): Boolean;
var
  EntryIndex: Integer;
begin
  Result := FNameIndex.TryGetValue(AName, EntryIndex);
  if Result then
    AEntry := FNameEntries[EntryIndex];
end;

// A name may repeat only in groups that cannot both take part in one match
// (ES2026 §22.2.1.1 MightBothParticipate): their paths in the tree of groups
// and alternatives must part below a group node, into different alternatives.
// The groups of one name are taken in source order and each marks the nodes
// from its group up to the root, stopping where an earlier group of the name
// marked already; that node is where the two paths meet. Meeting at a group
// node that is not itself a group of the name means different alternatives;
// meeting anywhere else (an alternative node, or a group the new one sits in)
// means they share an alternative. A node is marked once per name, so the work
// is the number of nodes the groups of the name reach, not a comparison of
// every pair.
procedure TRegExpCompiler.ValidateNamedGroups;
var
  EntryIndex, Position, Node, Mark: Integer;
  Reached, IsGroupOfName: array of Integer;
  Conflict: Boolean;
begin
  for EntryIndex := 0 to FNameEntryCount - 1 do
  begin
    if FNameEntries[EntryIndex].Count < 2 then
      Continue;
    if Length(Reached) = 0 then
    begin
      CheckWorkspace(Int64(FPathNodeCount) * 2 * SizeOf(Integer));
      SetLength(Reached, FPathNodeCount);
      SetLength(IsGroupOfName, FPathNodeCount);
      FillChar(Reached[0], FPathNodeCount * SizeOf(Integer), 0);
      FillChar(IsGroupOfName[0], FPathNodeCount * SizeOf(Integer), 0);
    end;
    Mark := EntryIndex + 1;
    Position := FNameEntries[EntryIndex].First;
    while Position >= 0 do
    begin
      Node := FNamedGroupPathNode[Position];
      IsGroupOfName[Node] := Mark;
      Conflict := False;
      while Node >= 0 do
      begin
        if Reached[Node] = Mark then
        begin
          Conflict := (not FPathIsGroup[Node]) or (IsGroupOfName[Node] = Mark);
          Break;
        end;
        Reached[Node] := Mark;
        Node := FPathParent[Node];
      end;
      if Conflict then
        raise EConvertError.CreateFmt(
          'Duplicate named capture group: %s',
          [FNamedGroups[Position].Name]);
      Position := FNamedGroupNext[Position];
    end;
  end;
end;

function TRegExpCompiler.Compile: TRegExpProgram;
var
  I: Integer;
begin
  PreScanNamedGroups;
  ValidateNamedGroups;
  try
    CompilePattern;
  except
    { code written before a count past the limit can still make the program too large: the pattern met the limit
      first, so it is the limit's error, as when nothing after it is copied }
    on ERegExpTooLarge do
      if not FQuantifierLimitHit then
        raise;
  end;
  if FQuantifierLimitHit then
    raise ERegExpQuantifierLimit.Create(
      'Invalid regular expression: quantifier bound too large');
  SetLength(FCode, FCodeLen);
  { from zeroed memory, padding included (see ClearStartCheck) }
  Result := Default(TRegExpProgram);
  Result.Code := FCode;
  Result.CharClasses := FCharClasses;
  Result.CaptureCount := FCaptureCount;
  Result.FullUnicode := FUnicode or FMatchCodePoints;
  BuildStartCheck(FCode, FCodeLen, FCharClasses, Result.StartCheck);
  Result.NamedGroups := FNamedGroups;
  Result.StringSets := FStringSets;
  Result.HasBackreferences := False;
  for I := 0 to FCodeLen - 1 do
    if TRegExpOpCode(FCode[I] and $FF) = RX_BACKREF then
    begin
      Result.HasBackreferences := True;
      Break;
    end;
end;

function CompileRegExp(const APattern, AFlags: string;
  const ACheckWorkspace: TRegExpWorkspaceCheck;
  const AStep: TRegExpCompileStep;
  const AMatchCodePoints: Boolean): TRegExpProgram;
var
  Compiler: TRegExpCompiler;
begin
  Compiler := TRegExpCompiler.Create(APattern, AFlags, ACheckWorkspace, AStep,
    AMatchCodePoints);
  try
    Result := Compiler.Compile;
  finally
    Compiler.Free;
  end;
end;

end.
