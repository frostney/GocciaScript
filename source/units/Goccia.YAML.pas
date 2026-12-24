unit Goccia.YAML;

{ YAML 1.2.2 (yaml.org/spec/1.2.2) into a Goccia.DataTree tree, composed from
  the events of Goccia.YAML.Events. An anchor names the node it is on, and an
  alias is that node again, so the tree shares it wherever an alias stands,
  its own content included.

  Plain scalars resolve by the YAML 1.2 core schema (10.3), with the
  extensions Bun's YAML also reads: digit separators ("1_000"), "0b" binary
  integers and "<<" merge keys. A tag outside the core schema, and the
  !!timestamp and !!binary tags, keep their tag on the node as a tagged node.
  A mapping's keys become strings: a scalar key its ECMAScript string, an
  empty plain key "", and a collection key a canonical JSON-like string. }

{$I Goccia.inc}

interface

uses
  Generics.Collections,
  SysUtils,

  OrderedStringMap,

  Goccia.DataTree,
  Goccia.YAML.Events,
  Goccia.YAML.Scanner;

type
  EGocciaYAMLParseError = Goccia.YAML.Scanner.EGocciaYAMLParseError;
  { well-formed YAML that fails to load: a mapping has the same key twice }
  EGocciaYAMLDuplicateKeyError = class(EGocciaYAMLParseError);

  TGocciaYAMLParser = class
  private
    FAnchors: TGocciaDataNodeMap;
    { for each mapping of the current stream that has a key other than a
      string, those keys' identities (KeyIdentity) by property name: the name
      alone loses what makes such a key equal to another or not }
    FKeyIdentities: TObjectDictionary<TGocciaDataNode, TOrderedStringMap<string>>;
    FEvents: TGocciaYAMLEventParser;
    FTree: TGocciaDataTree;

    procedure RaiseError(const AMark: TGocciaYAMLMarker; const AMessage: string);
    procedure RaiseDuplicateKey(const AMark: TGocciaYAMLMarker; const AName: string);
    function NextEvent: TGocciaYAMLEvent;
    procedure RegisterAnchor(const AEvent: TGocciaYAMLEvent;
      const ANode: TGocciaDataNode);
    function ResolvePlainScalar(const AText: string): TGocciaDataNode;
    function ComposeScalar(const AEvent: TGocciaYAMLEvent): TGocciaDataNode;
    function ApplyCollectionTag(const AEvent: TGocciaYAMLEvent;
      const ANode: TGocciaDataNode): TGocciaDataNode;
    function ComposeSequence(const AEvent: TGocciaYAMLEvent): TGocciaDataNode;
    function ComposeMapping(const AEvent: TGocciaYAMLEvent): TGocciaDataNode;
    function ComposeNode(const AEvent: TGocciaYAMLEvent): TGocciaDataNode;
    procedure MergeMappingValue(const ATarget, AValue: TGocciaDataNode;
      const AMark: TGocciaYAMLMarker);
    function KeyName(const AEvent: TGocciaYAMLEvent;
      const AKey: TGocciaDataNode): string;
    function KeyIdentity(const AKey: TGocciaDataNode): string;
    procedure RecordKeyIdentity(const AMapping: TGocciaDataNode;
      const AName, AIdentity: string);
    procedure ForgetKeyIdentity(const AMapping: TGocciaDataNode; const AName: string);
    function ParseStream(const AText: string): TGocciaDataTree;
  public
    constructor Create;
    destructor Destroy; override;

    { the stream's value, as Bun.YAML.parse gives it: null for no document,
      the document itself for one, and an array of the documents for more }
    function Parse(const AText: string): TGocciaDataTree;
    { an array of the stream's documents }
    function ParseDocuments(const AText: string): TGocciaDataTree;
  end;

implementation

uses
  Math,

  NumericText,

  Goccia.Base64,
  Goccia.Temporal.Utils;

const
  TAG_NON_SPECIFIC = '!';
  TAG_PREFIX_STANDARD = 'tag:yaml.org,2002:';
  TAG_STANDARD_NULL = TAG_PREFIX_STANDARD + 'null';
  TAG_STANDARD_BOOL = TAG_PREFIX_STANDARD + 'bool';
  TAG_STANDARD_INT = TAG_PREFIX_STANDARD + 'int';
  TAG_STANDARD_FLOAT = TAG_PREFIX_STANDARD + 'float';
  TAG_STANDARD_STR = TAG_PREFIX_STANDARD + 'str';
  TAG_STANDARD_SEQ = TAG_PREFIX_STANDARD + 'seq';
  TAG_STANDARD_MAP = TAG_PREFIX_STANDARD + 'map';
  TAG_STANDARD_TIMESTAMP = TAG_PREFIX_STANDARD + 'timestamp';
  TAG_STANDARD_BINARY = TAG_PREFIX_STANDARD + 'binary';
  MERGE_KEY = '<<';
  BASE64_BLOCK_LENGTH = 4;
  DATA_DEPTH_OPERATION = 'YAML parsing';
  { the longest special float, '+.inf' or '-.inf', once its separators are
    removed }
  SPECIAL_FLOAT_MAX_LENGTH = 5;

{ AText is AWord, in any case: a text of another length is not read, so a long
  scalar or tag is compared in no time }
function SameWord(const AText, AWord: string): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := (Length(AText) = Length(AWord)) and SameText(AText, AWord);
end;

function RemoveNumericSeparators(const AText: string): string;
var
  I, OutLength, PollLeft: Integer;
begin
  SetLength(Result, Length(AText));
  OutLength := 0;
  PollLeft := DATA_WORK_POLL_CHARS;
  for I := 1 to Length(AText) do
  begin
    StepDataWork(PollLeft, DATA_WORK_POLL_CHARS);
    if AText[I] <> '_' then
    begin
      Inc(OutLength);
      Result[OutLength] := AText[I];
    end;
  end;
  SetLength(Result, OutLength);
end;

function IsDigitForBase(const AChar: Char; const ABase: Integer): Boolean;
begin
  case AChar of
    '0'..'9':
      Result := (Ord(AChar) - Ord('0')) < ABase;
    'a'..'f':
      Result := (Ord(AChar) - Ord('a') + 10) < ABase;
    'A'..'F':
      Result := (Ord(AChar) - Ord('A') + 10) < ABase;
  else
    Result := False;
  end;
end;

function IsValidDigitRun(const AText: string; const ABase: Integer;
  const AAllowEmpty: Boolean = False): Boolean;
var
  I, PollLeft: Integer;
begin
  if AText = '' then
    Exit(AAllowEmpty);
  if (AText[1] = '_') or (AText[Length(AText)] = '_') then
    Exit(False);

  PollLeft := DATA_WORK_POLL_CHARS;
  for I := 1 to Length(AText) do
  begin
    StepDataWork(PollLeft, DATA_WORK_POLL_CHARS);
    if AText[I] = '_' then
    begin
      if (I = 1) or (I = Length(AText)) then
        Exit(False);
      if (AText[I - 1] = '_') or (AText[I + 1] = '_') then
        Exit(False);
      if not IsDigitForBase(AText[I - 1], ABase) or
         not IsDigitForBase(AText[I + 1], ABase) then
        Exit(False);
      Continue;
    end;

    if not IsDigitForBase(AText[I], ABase) then
      Exit(False);
  end;

  Result := True;
end;

function ParseUnsignedIntegerBase(const ADigits: string; const ABase: Integer;
  out AValue: Int64): Boolean;
var
  DigitValue, I, PollLeft: Integer;
  Value: Int64;
begin
  Value := 0;
  if ADigits = '' then
    Exit(False);

  PollLeft := DATA_WORK_POLL_CHARS;
  for I := 1 to Length(ADigits) do
  begin
    StepDataWork(PollLeft, DATA_WORK_POLL_CHARS);
    case ADigits[I] of
      '0'..'9':
        DigitValue := Ord(ADigits[I]) - Ord('0');
      'a'..'f':
        DigitValue := Ord(ADigits[I]) - Ord('a') + 10;
      'A'..'F':
        DigitValue := Ord(ADigits[I]) - Ord('A') + 10;
    else
      Exit(False);
    end;

    if DigitValue >= ABase then
      Exit(False);
    Value := Value * ABase + DigitValue;
  end;

  AValue := Value;
  Result := True;
end;

function TryParseYAMLInteger(const AText: string; out AValue: Double): Boolean;
var
  Digits, Signless, Sanitized: string;
  Sign: Int64;
  IntegerValue: Int64;
begin
  if AText = '' then
    Exit(False);

  Sign := 1;
  Signless := AText;
  if (Signless[1] = '+') or (Signless[1] = '-') then
  begin
    if Signless[1] = '-' then
      Sign := -1;
    Delete(Signless, 1, 1);
  end;

  if Signless = '' then
    Exit(False);

  if (Length(Signless) > 2) and (LowerCase(Copy(Signless, 1, 2)) = '0x') then
  begin
    Digits := Copy(Signless, 3, MaxInt);
    if not IsValidDigitRun(Digits, 16) then
      Exit(False);
    Digits := RemoveNumericSeparators(Digits);
    if not ParseUnsignedIntegerBase(Digits, 16, IntegerValue) then
      Exit(False);
    AValue := Sign * IntegerValue;
    Exit(True);
  end;

  if (Length(Signless) > 2) and (LowerCase(Copy(Signless, 1, 2)) = '0o') then
  begin
    Digits := Copy(Signless, 3, MaxInt);
    if not IsValidDigitRun(Digits, 8) then
      Exit(False);
    Digits := RemoveNumericSeparators(Digits);
    if not ParseUnsignedIntegerBase(Digits, 8, IntegerValue) then
      Exit(False);
    AValue := Sign * IntegerValue;
    Exit(True);
  end;

  if (Length(Signless) > 2) and (LowerCase(Copy(Signless, 1, 2)) = '0b') then
  begin
    Digits := Copy(Signless, 3, MaxInt);
    if not IsValidDigitRun(Digits, 2) then
      Exit(False);
    Digits := RemoveNumericSeparators(Digits);
    if not ParseUnsignedIntegerBase(Digits, 2, IntegerValue) then
      Exit(False);
    AValue := Sign * IntegerValue;
    Exit(True);
  end;

  if not IsValidDigitRun(Signless, 10) then
    Exit(False);

  Sanitized := RemoveNumericSeparators(AText);
  if TryStrToInt64(Sanitized, IntegerValue) then
  begin
    AValue := IntegerValue;
    Exit(True);
  end;

  Result := False;
end;

function TryParseYAMLFloat(const AText: string; out AValue: Double): Boolean;
var
  ExponentText, FractionalText, IntegerText, Lowered, MantissaText, Sanitized,
    Signless: string;
  DotIndex, ExponentIndex, I, PollLeft: Integer;
begin
  { past its separators a float starts with a digit, a sign or a dot, and the
    special values are spelled with separators too (._inf is .inf): every other
    plain scalar is no float, and is not copied to find out }
  if (AText = '') or
     ((AText[1] <> '_') and not CharInSet(AText[1], ['0'..'9', '+', '-', '.'])) then
    Exit(False);
  Sanitized := RemoveNumericSeparators(AText);
  if (Sanitized = '') or
     not CharInSet(Sanitized[1], ['0'..'9', '+', '-', '.']) then
    Exit(False);

  if Length(Sanitized) <= SPECIAL_FLOAT_MAX_LENGTH then
  begin
    Lowered := LowerCase(Sanitized);
    if (Lowered = '.inf') or (Lowered = '+.inf') then
    begin
      AValue := Infinity;
      Exit(True);
    end;

    if Lowered = '-.inf' then
    begin
      AValue := -Infinity;
      Exit(True);
    end;

    if (Lowered = '.nan') or (Lowered = '+.nan') or (Lowered = '-.nan') then
    begin
      AValue := NaN;
      Exit(True);
    end;
  end;

  Signless := AText;
  if (Signless <> '') and ((Signless[1] = '+') or (Signless[1] = '-')) then
    Delete(Signless, 1, 1);
  if Signless = '' then
    Exit(False);

  ExponentIndex := 0;
  PollLeft := DATA_WORK_POLL_CHARS;
  for I := 1 to Length(Signless) do
  begin
    StepDataWork(PollLeft, DATA_WORK_POLL_CHARS);
    if (Signless[I] = 'e') or (Signless[I] = 'E') then
    begin
      if ExponentIndex <> 0 then
        Exit(False);
      ExponentIndex := I;
    end;
  end;

  if ExponentIndex > 0 then
  begin
    MantissaText := Copy(Signless, 1, ExponentIndex - 1);
    ExponentText := Copy(Signless, ExponentIndex + 1, MaxInt);
    if ExponentText = '' then
      Exit(False);
    if (ExponentText[1] = '+') or (ExponentText[1] = '-') then
      Delete(ExponentText, 1, 1);
    if not IsValidDigitRun(ExponentText, 10) then
      Exit(False);
  end
  else
  begin
    MantissaText := Signless;
    ExponentText := '';
  end;

  DotIndex := Pos('.', MantissaText);
  if DotIndex = 0 then
  begin
    if ExponentIndex = 0 then
      Exit(False);
    if not IsValidDigitRun(MantissaText, 10) then
      Exit(False);
  end
  else
  begin
    if Pos('.', Copy(MantissaText, DotIndex + 1, MaxInt)) > 0 then
      Exit(False);
    IntegerText := Copy(MantissaText, 1, DotIndex - 1);
    FractionalText := Copy(MantissaText, DotIndex + 1, MaxInt);
    if not IsValidDigitRun(IntegerText, 10, True) then
      Exit(False);
    if not IsValidDigitRun(FractionalText, 10, True) then
      Exit(False);
    if (IntegerText = '') and (FractionalText = '') then
      Exit(False);
    if (IntegerText = '') and (FractionalText <> '') then
    begin
      if FractionalText[1] = '_' then
        Exit(False);
    end;
  end;

  AValue := DecimalTextToNumber(Sanitized);
  Result := not IsNan(AValue);
end;

function IsValidYAMLTimestamp(const AText: string): Boolean;
var
  DateRec: TTemporalDateRecord;
  TimeRec: TTemporalTimeRecord;
begin
  Result := TryParseISODate(AText, DateRec) or TryParseISODateTime(AText, DateRec, TimeRec);
end;

function IsValidBase64Text(const AText: string): Boolean;
var
  Bytes: TBytes;
  Compact: string;
  I, OutLength, PollLeft: Integer;
begin
  SetLength(Compact, Length(AText));
  OutLength := 0;
  PollLeft := DATA_WORK_POLL_CHARS;
  for I := 1 to Length(AText) do
  begin
    StepDataWork(PollLeft, DATA_WORK_POLL_CHARS);
    if not CharInSet(AText[I], [' ', #9, #10, #13]) then
    begin
      Inc(OutLength);
      Compact[OutLength] := AText[I];
    end;
  end;
  SetLength(Compact, OutLength);
  Result := (Compact <> '') and ((Length(Compact) mod BASE64_BLOCK_LENGTH) = 0) and
    TryDecodeBase64Standard(Compact, Bytes);
end;

function EscapeCompositeKeyString(const AText: string): string;
var
  I, PollLeft: Integer;
begin
  Result := '"';
  PollLeft := DATA_WORK_POLL_CHARS;
  for I := 1 to Length(AText) do
  begin
    // a key's text, read again to build its canonical string: no charge
    StepDataLimits(PollLeft, DATA_WORK_POLL_CHARS);
    case AText[I] of
      '\':
        Result := Result + '\\';
      '"':
        Result := Result + '\"';
      #10:
        Result := Result + '\n';
      #13:
        Result := Result + '\r';
      #9:
        Result := Result + '\t';
    else
      Result := Result + AText[I];
    end;
  end;
  Result := Result + '"';
end;

{ a key that is a collection as a stable JSON-like string }
function CanonicalizeKeyValue(const AValue: TGocciaDataNode;
  const AInComposite: Boolean = False): string;
var
  I, PollLeft: Integer;
  KeyNames: TArray<string>;
begin
  if AValue.Kind = dnkTagged then
    Exit(CanonicalizeKeyValue(AValue.TaggedValue, AInComposite));

  if AValue.IsContainer then
  begin
    // a key that contains itself has no string: the depth guard stops it
    EnterDataDepth(DATA_DEPTH_OPERATION);
    try
      // each container the walk enters looks at the limits, so a key that
      // aliases repeat many times over stops in time
      CheckDataLimits;
      if AValue.Kind = dnkArray then
      begin
        Result := '[';
        PollLeft := DATA_WORK_POLL_NODES;
        for I := 0 to AValue.Count - 1 do
        begin
          StepDataLimits(PollLeft, DATA_WORK_POLL_NODES);
          if I > 0 then
            Result := Result + ', ';
          Result := Result + CanonicalizeKeyValue(AValue.Items[I], True);
        end;
        Result := Result + ']';
      end
      else
      begin
        Result := '{';
        KeyNames := AValue.OwnKeys;
        PollLeft := DATA_WORK_POLL_NODES;
        for I := 0 to Length(KeyNames) - 1 do
        begin
          StepDataLimits(PollLeft, DATA_WORK_POLL_NODES);
          if I > 0 then
            Result := Result + ', ';
          Result := Result + EscapeCompositeKeyString(KeyNames[I]) + ': ' +
            CanonicalizeKeyValue(AValue.GetProperty(KeyNames[I]), True);
        end;
        Result := Result + '}';
      end;
    finally
      LeaveDataDepth;
    end;
    Exit;
  end;

  Result := AValue.ToText;
  if AInComposite and (AValue.Kind = dnkString) then
    Result := EscapeCompositeKeyString(Result);
end;

function IsCoreScalarTag(const ATag: string): Boolean;
begin
  Result := SameWord(ATag, TAG_STANDARD_STR) or SameWord(ATag, TAG_STANDARD_NULL) or
    SameWord(ATag, TAG_STANDARD_BOOL) or SameWord(ATag, TAG_STANDARD_INT) or
    SameWord(ATag, TAG_STANDARD_FLOAT) or SameWord(ATag, TAG_STANDARD_TIMESTAMP) or
    SameWord(ATag, TAG_STANDARD_BINARY);
end;

{ TGocciaYAMLParser }

constructor TGocciaYAMLParser.Create;
begin
  inherited Create;
  FAnchors := TGocciaDataNodeMap.Create;
  FKeyIdentities := TObjectDictionary<TGocciaDataNode, TOrderedStringMap<string>>.Create(
    [doOwnsValues]);
end;

destructor TGocciaYAMLParser.Destroy;
begin
  FKeyIdentities.Free;
  FAnchors.Free;
  inherited;
end;

procedure TGocciaYAMLParser.RaiseError(const AMark: TGocciaYAMLMarker;
  const AMessage: string);
begin
  raise EGocciaYAMLParseError.CreateFmt('Line %d, column %d: %s',
    [AMark.Line, AMark.Column + 1, AMessage]);
end;

procedure TGocciaYAMLParser.RaiseDuplicateKey(const AMark: TGocciaYAMLMarker;
  const AName: string);
begin
  raise EGocciaYAMLDuplicateKeyError.CreateFmt(
    'Line %d, column %d: duplicate mapping key %s',
    [AMark.Line, AMark.Column + 1, EscapeCompositeKeyString(AName)]);
end;

function TGocciaYAMLParser.NextEvent: TGocciaYAMLEvent;
begin
  CheckDataWork;
  Result := FEvents.NextEvent;
end;

procedure TGocciaYAMLParser.RegisterAnchor(const AEvent: TGocciaYAMLEvent;
  const ANode: TGocciaDataNode);
begin
  if AEvent.Anchor <> '' then
    FAnchors.AddOrSetValue(AEvent.Anchor, ANode);
end;

{ a plain scalar by the core schema and its extensions }
function TGocciaYAMLParser.ResolvePlainScalar(const AText: string): TGocciaDataNode;
var
  NumericValue: Double;
begin
  if (AText = '') or SameWord(AText, 'null') or (AText = '~') then
    Result := FTree.NewNull
  else if SameWord(AText, 'true') then
    Result := FTree.NewBoolean(True)
  else if SameWord(AText, 'false') then
    Result := FTree.NewBoolean(False)
  else if TryParseYAMLInteger(AText, NumericValue) or
          TryParseYAMLFloat(AText, NumericValue) then
    Result := FTree.NewNumber(NumericValue)
  else
    Result := FTree.NewString(AText);
end;

function TGocciaYAMLParser.ComposeScalar(const AEvent: TGocciaYAMLEvent): TGocciaDataNode;
var
  NumericValue: Double;
  Tag, Text: string;
begin
  Text := AEvent.Value;
  if not AEvent.HasTag then
  begin
    if AEvent.Style = yssPlain then
      Exit(ResolvePlainScalar(Text));
    Exit(FTree.NewString(Text));
  end;

  Tag := AEvent.Tag;
  // the non-specific tag "!" makes any scalar a string (6.9.1)
  if (Tag = TAG_NON_SPECIFIC) or SameWord(Tag, TAG_STANDARD_STR) then
    Exit(FTree.NewString(Text));

  if SameWord(Tag, TAG_STANDARD_NULL) then
  begin
    if (Text <> '') and not SameWord(Text, 'null') and (Text <> '~') then
      RaiseError(AEvent.StartMark,
        'The !!null tag requires an empty scalar, "null", or "~".');
    Exit(FTree.NewNull);
  end;

  if SameWord(Tag, TAG_STANDARD_BOOL) then
  begin
    if SameWord(Text, 'true') then
      Exit(FTree.NewBoolean(True));
    if SameWord(Text, 'false') then
      Exit(FTree.NewBoolean(False));
    RaiseError(AEvent.StartMark, 'The !!bool tag requires "true" or "false".');
  end;

  if SameWord(Tag, TAG_STANDARD_INT) then
  begin
    if not TryParseYAMLInteger(Text, NumericValue) then
      RaiseError(AEvent.StartMark, 'The !!int tag requires a valid integer scalar.');
    Exit(FTree.NewNumber(NumericValue));
  end;

  if SameWord(Tag, TAG_STANDARD_FLOAT) then
  begin
    if not (TryParseYAMLInteger(Text, NumericValue) or
            TryParseYAMLFloat(Text, NumericValue)) then
      RaiseError(AEvent.StartMark, 'The !!float tag requires a valid numeric scalar.');
    Exit(FTree.NewNumber(NumericValue));
  end;

  if SameWord(Tag, TAG_STANDARD_TIMESTAMP) then
  begin
    if not IsValidYAMLTimestamp(Text) then
      RaiseError(AEvent.StartMark,
        'The !!timestamp tag requires a valid ISO date or date-time scalar.');
    Exit(FTree.NewTagged(Tag, FTree.NewString(Text)));
  end;

  // the base64 text itself: decoded bytes have no string form
  if SameWord(Tag, TAG_STANDARD_BINARY) then
  begin
    if not IsValidBase64Text(Text) then
      RaiseError(AEvent.StartMark, 'The !!binary tag requires valid base64 content.');
    Exit(FTree.NewTagged(Tag, FTree.NewString(Text)));
  end;

  if SameWord(Tag, TAG_STANDARD_SEQ) then
    RaiseError(AEvent.StartMark, 'The !!seq tag requires a sequence value.');
  if SameWord(Tag, TAG_STANDARD_MAP) then
    RaiseError(AEvent.StartMark, 'The !!map tag requires a mapping value.');

  if AEvent.Style = yssPlain then
    Result := FTree.NewTagged(Tag, ResolvePlainScalar(Text))
  else
    Result := FTree.NewTagged(Tag, FTree.NewString(Text));
end;

function TGocciaYAMLParser.ApplyCollectionTag(const AEvent: TGocciaYAMLEvent;
  const ANode: TGocciaDataNode): TGocciaDataNode;
begin
  if not AEvent.HasTag or (AEvent.Tag = TAG_NON_SPECIFIC) then
    Exit(ANode);
  if SameWord(AEvent.Tag, TAG_STANDARD_SEQ) then
  begin
    if ANode.Kind <> dnkArray then
      RaiseError(AEvent.StartMark, 'The !!seq tag requires a sequence value.');
    Exit(ANode);
  end;
  if SameWord(AEvent.Tag, TAG_STANDARD_MAP) then
  begin
    if ANode.Kind <> dnkObject then
      RaiseError(AEvent.StartMark, 'The !!map tag requires a mapping value.');
    Exit(ANode);
  end;
  if IsCoreScalarTag(AEvent.Tag) then
    RaiseError(AEvent.StartMark,
      'Scalar tags cannot be applied to mappings or sequences.');
  Result := FTree.NewTagged(AEvent.Tag, ANode);
end;

function TGocciaYAMLParser.ComposeSequence(const AEvent: TGocciaYAMLEvent): TGocciaDataNode;
var
  Item: TGocciaYAMLEvent;
begin
  EnterDataDepth(DATA_DEPTH_OPERATION);
  try
    Result := FTree.NewArray;
    // the anchor names the sequence before its entries, which may alias it
    RegisterAnchor(AEvent, Result);
    while True do
    begin
      Item := NextEvent;
      if Item.Kind = yekSequenceEnd then
        Break;
      Result.Add(ComposeNode(Item));
    end;
    Result := ApplyCollectionTag(AEvent, Result);
    RegisterAnchor(AEvent, Result);
  finally
    LeaveDataDepth;
  end;
end;

{ a mapping's keys are unique (3.2.1.3), and a mapping that has the same
  key twice fails to load (3.3). Two keys are the same when they become the
  same property name, which equal scalars always do, or when they are equal
  nulls ("" and "~") or equal collections. Keys the spec counts as different
  but that share a property name, such as 1 and "1", fail too: an object
  cannot hold both, and 3.3 lets loading fail on that. "<<" may repeat, and a
  key of the mapping's own wins over a merged one. }
function TGocciaYAMLParser.ComposeMapping(const AEvent: TGocciaYAMLEvent): TGocciaDataNode;
const
  SEEN_NAME = 'n:';
  SEEN_VALUE = 'v:';
var
  KeyEvent: TGocciaYAMLEvent;
  Key, Mapping, Value: TGocciaDataNode;
  KeyIsValue: Boolean;
  Identity, Name: string;
  // until a merge key, a null key or a collection key needs it, the
  // mapping's own properties are its keys so far
  Seen: TOrderedStringMap<Boolean>;

  procedure StartSeen;
  var
    OwnName: string;
  begin
    if Assigned(Seen) then
      Exit;
    Seen := TOrderedStringMap<Boolean>.Create;
    for OwnName in Mapping.OwnKeys do
      Seen.Add(SEEN_NAME + OwnName, True);
  end;

  procedure See(const AEntry: string);
  begin
    StartSeen;
    if Seen.ContainsKey(AEntry) then
      RaiseDuplicateKey(KeyEvent.StartMark, Name);
    Seen.Add(AEntry, True);
  end;

begin
  EnterDataDepth(DATA_DEPTH_OPERATION);
  Seen := nil;
  try
    Mapping := FTree.NewObject;
    RegisterAnchor(AEvent, Mapping);
    while True do
    begin
      KeyEvent := NextEvent;
      if KeyEvent.Kind = yekMappingEnd then
        Break;
      Key := ComposeNode(KeyEvent);
      if (KeyEvent.Kind = yekScalar) and (KeyEvent.Style = yssPlain) and
         not KeyEvent.HasTag and (KeyEvent.Value = MERGE_KEY) then
      begin
        // a merged key is no key of the mapping's own
        StartSeen;
        MergeMappingValue(Mapping, ComposeNode(NextEvent), KeyEvent.StartMark);
        Continue;
      end;
      Name := KeyName(KeyEvent, Key);
      // a null or collection key can equal a key of another property name
      KeyIsValue := (Key.Kind = dnkNull) or Key.IsContainer or
        ((Key.Kind = dnkTagged) and Key.TaggedValue.IsContainer);
      if KeyIsValue then
        StartSeen;
      if Assigned(Seen) then
        See(SEEN_NAME + Name)
      else if Mapping.HasProperty(Name) then
        RaiseDuplicateKey(KeyEvent.StartMark, Name);
      // a string key is told by its property name, which it also takes over
      // from a merged key of another kind
      if Key.Kind = dnkString then
        ForgetKeyIdentity(Mapping, Name)
      else
      begin
        // a number's or a boolean's identity is its property name, unquoted
        if (Key.Kind = dnkNumber) or (Key.Kind = dnkBoolean) then
          Identity := Name
        else
          Identity := KeyIdentity(Key);
        if KeyIsValue then
          See(SEEN_VALUE + Identity);
        RecordKeyIdentity(Mapping, Name, Identity);
      end;
      Value := ComposeNode(NextEvent);
      Mapping.SetProperty(Name, Value);
    end;
    Result := ApplyCollectionTag(AEvent, Mapping);
    RegisterAnchor(AEvent, Result);
  finally
    Seen.Free;
    LeaveDataDepth;
  end;
end;

function TGocciaYAMLParser.ComposeNode(const AEvent: TGocciaYAMLEvent): TGocciaDataNode;
begin
  case AEvent.Kind of
    yekAlias:
      if not FAnchors.TryGetValue(AEvent.Value, Result) then
        RaiseError(AEvent.StartMark, 'Unknown alias *' + AEvent.Value + '.');
    yekScalar:
      begin
        Result := ComposeScalar(AEvent);
        RegisterAnchor(AEvent, Result);
      end;
    yekSequenceStart:
      Result := ComposeSequence(AEvent);
    yekMappingStart:
      Result := ComposeMapping(AEvent);
  else
    RaiseError(AEvent.StartMark, 'Expected a YAML node.');
  end;
end;

{ "<<": the mapping, or each mapping of a sequence, adds the keys the target
  does not have yet (yaml.org/type/merge.html). A sequence holds mappings
  only, so a sequence that holds itself through an alias is no cycle here. }
procedure TGocciaYAMLParser.MergeMappingValue(const ATarget, AValue: TGocciaDataNode;
  const AMark: TGocciaYAMLMarker);
var
  { one countdown for the whole merge: each mapping of a sequence goes on
    with it }
  PollLeft: Integer;

  procedure MergeMapping(const AMapping: TGocciaDataNode);
  var
    Identity, Key: string;
    Recorded: TOrderedStringMap<string>;
    Source: TGocciaDataNode;
  begin
    Source := AMapping;
    if Source.Kind = dnkTagged then
      Source := Source.TaggedValue;
    if Source.Kind <> dnkObject then
      RaiseError(AMark, 'Merge keys must reference a mapping or a sequence of mappings.');
    if not FKeyIdentities.TryGetValue(Source, Recorded) then
      Recorded := nil;
    for Key in Source.OwnKeys do
    begin
      StepDataLimits(PollLeft, DATA_WORK_POLL_NODES);
      if not ATarget.HasProperty(Key) then
      begin
        ATarget.SetProperty(Key, Source.GetProperty(Key));
        // the key keeps what it is
        if Assigned(Recorded) and Recorded.TryGetValue(Key, Identity) then
          RecordKeyIdentity(ATarget, Key, Identity);
      end;
    end;
  end;

var
  I: Integer;
  Source: TGocciaDataNode;
begin
  PollLeft := DATA_WORK_POLL_NODES;
  Source := AValue;
  if Source.Kind = dnkTagged then
    Source := Source.TaggedValue;
  if Source.Kind = dnkArray then
  begin
    for I := 0 to Source.Count - 1 do
    begin
      StepDataLimits(PollLeft, DATA_WORK_POLL_NODES);
      MergeMapping(Source.Items[I]);
    end;
    Exit;
  end;
  MergeMapping(Source);
end;

function TGocciaYAMLParser.KeyName(const AEvent: TGocciaYAMLEvent;
  const AKey: TGocciaDataNode): string;
begin
  if (AEvent.Kind = yekScalar) and (AEvent.Style = yssPlain) and
     not AEvent.HasTag and (AEvent.Value = '') then
    Exit('');
  Result := CanonicalizeKeyValue(AKey);
end;

{ a key as a string that two keys share only when they are equal (3.2.1.3):
  tags kept, a mapping's entries in sorted order, and each entry's key by
  its own identity, recorded unless it is a string, whose property name
  tells it }
function TGocciaYAMLParser.KeyIdentity(const AKey: TGocciaDataNode): string;
var
  Entries, KeyNames: TArray<string>;
  EntryKey: string;
  I, PollLeft: Integer;
  Recorded: TOrderedStringMap<string>;
begin
  case AKey.Kind of
    dnkTagged:
      Exit('!' + EscapeCompositeKeyString(AKey.TagName) + ' ' +
        KeyIdentity(AKey.TaggedValue));
    dnkArray, dnkObject:
      ;
  else
    Exit(CanonicalizeKeyValue(AKey, True));
  end;

  // a key that contains itself has no identity: the depth guard stops it
  EnterDataDepth(DATA_DEPTH_OPERATION);
  try
    // each container the walk enters looks at the limits, as in
    // CanonicalizeKeyValue
    CheckDataLimits;
    PollLeft := DATA_WORK_POLL_NODES;
    if AKey.Kind = dnkArray then
    begin
      SetLength(Entries, AKey.Count);
      for I := 0 to AKey.Count - 1 do
      begin
        StepDataLimits(PollLeft, DATA_WORK_POLL_NODES);
        Entries[I] := KeyIdentity(AKey.Items[I]);
      end;
      Result := '[' + string.Join(', ', Entries) + ']';
      Exit;
    end;
    if not FKeyIdentities.TryGetValue(AKey, Recorded) then
      Recorded := nil;
    KeyNames := AKey.OwnKeys;
    SetLength(Entries, Length(KeyNames));
    for I := 0 to Length(KeyNames) - 1 do
    begin
      StepDataLimits(PollLeft, DATA_WORK_POLL_NODES);
      if not (Assigned(Recorded) and Recorded.TryGetValue(KeyNames[I], EntryKey)) then
        EntryKey := EscapeCompositeKeyString(KeyNames[I]);
      Entries[I] := EntryKey + ': ' + KeyIdentity(AKey.GetProperty(KeyNames[I]));
    end;
    TArrayHelper<string>.Sort(Entries);
    Result := '{' + string.Join(', ', Entries) + '}';
  finally
    LeaveDataDepth;
  end;
end;

procedure TGocciaYAMLParser.RecordKeyIdentity(const AMapping: TGocciaDataNode;
  const AName, AIdentity: string);
var
  Recorded: TOrderedStringMap<string>;
begin
  if not FKeyIdentities.TryGetValue(AMapping, Recorded) then
  begin
    Recorded := TOrderedStringMap<string>.Create;
    FKeyIdentities.Add(AMapping, Recorded);
  end;
  Recorded.AddOrSetValue(AName, AIdentity);
end;

procedure TGocciaYAMLParser.ForgetKeyIdentity(const AMapping: TGocciaDataNode;
  const AName: string);
var
  Recorded: TOrderedStringMap<string>;
begin
  if FKeyIdentities.TryGetValue(AMapping, Recorded) then
    Recorded.Remove(AName);
end;

function TGocciaYAMLParser.ParseStream(const AText: string): TGocciaDataTree;
var
  Event: TGocciaYAMLEvent;
begin
  Result := TGocciaDataTree.Create;
  try
    Result.Root := Result.NewArray;
    FTree := Result;
    FEvents := TGocciaYAMLEventParser.Create(AText);
    try
      NextEvent;
      while True do
      begin
        Event := NextEvent;
        if Event.Kind = yekStreamEnd then
          Break;
        // anchors name nodes of their own document only
        FAnchors.Clear;
        Result.Root.Add(ComposeNode(NextEvent));
        NextEvent;
      end;
    finally
      FreeAndNil(FEvents);
      FTree := nil;
      // the last document's anchors would otherwise name nodes of a tree the
      // caller may free
      FAnchors.Clear;
      FKeyIdentities.Clear;
    end;
  except
    Result.Free;
    raise;
  end;
end;

function TGocciaYAMLParser.Parse(const AText: string): TGocciaDataTree;
var
  Documents: TGocciaDataNode;
begin
  Result := ParseStream(AText);
  Documents := Result.Root;
  if Documents.Count = 0 then
    Result.Root := Result.NewNull
  else if Documents.Count = 1 then
    Result.Root := Documents.Items[0];
end;

function TGocciaYAMLParser.ParseDocuments(const AText: string): TGocciaDataTree;
begin
  Result := ParseStream(AText);
end;

end.
