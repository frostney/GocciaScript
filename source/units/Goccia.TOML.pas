unit Goccia.TOML;

{ TOML 1.1 (toml.io/en/v1.1.0) into a Goccia.DataTree tree, through the
  TGocciaTOMLNode tree that keeps what the format's rules need (how a table was
  defined, whether an inline table is sealed, each scalar's TOML type and
  canonical text). }

{$I Goccia.inc}

interface

uses
  Generics.Collections,
  SysUtils,

  OrderedStringMap,

  Goccia.DataTree,
  Goccia.Temporal.Utils;

type
  EGocciaTOMLParseError = class(Exception);

  TGocciaTOMLNode = class;
  TGocciaTOMLNodeMap = TOrderedStringMap<TGocciaTOMLNode>;
  TGocciaTOMLNodeList = TList<TGocciaTOMLNode>;
  TGocciaTOMLScalarKind = (tskString, tskInteger, tskFloat, tskBool,
    tskDateTime, tskDateTimeLocal, tskDateLocal, tskTimeLocal);
  TGocciaTOMLNodeKind = (tnkScalar, tnkArray, tnkTable, tnkArrayOfTables);

  TGocciaTOMLNode = class
  private
    FCanonicalValue: string;
    FChildren: TGocciaTOMLNodeMap;
    FData: TGocciaDataNode;
    FDottedDefined: Boolean;
    FHeaderAllowed: Boolean;
    FHeaderDefined: Boolean;
    FItems: TGocciaTOMLNodeList;
    FKind: TGocciaTOMLNodeKind;
    { the next node waiting to be freed, while a tree of nodes is being freed }
    FNextToFree: TGocciaTOMLNode;
    FScalarKind: TGocciaTOMLScalarKind;
    FSealed: Boolean;
    FTree: TGocciaDataTree;
    procedure MoveChildrenTo(var AToFree: TGocciaTOMLNode);
  public
    { AData is the node's value in the parse's data tree, which owns it }
    constructor CreateScalar(const AData: TGocciaDataNode;
      const AScalarKind: TGocciaTOMLScalarKind; const ACanonicalValue: string);
    constructor CreateArray(const AData: TGocciaDataNode);
    constructor CreateTable(const AData: TGocciaDataNode;
      const AHeaderDefined, AHeaderAllowed, ASealed, ADottedDefined: Boolean);
    constructor CreateArrayOfTables(const AData: TGocciaDataNode;
      const ASealed: Boolean);
    destructor Destroy; override;

    function LastItem: TGocciaTOMLNode;
    { the data tree a document's root table owns, handed to the caller }
    function ExtractTree: TGocciaDataTree;

    property CanonicalValue: string read FCanonicalValue;
    property Children: TGocciaTOMLNodeMap read FChildren;
    property DottedDefined: Boolean read FDottedDefined write FDottedDefined;
    property HeaderAllowed: Boolean read FHeaderAllowed write FHeaderAllowed;
    property HeaderDefined: Boolean read FHeaderDefined write FHeaderDefined;
    property Items: TGocciaTOMLNodeList read FItems;
    property Kind: TGocciaTOMLNodeKind read FKind;
    property ScalarKind: TGocciaTOMLScalarKind read FScalarKind;
    property Sealed: Boolean read FSealed write FSealed;
    { the node's value in the data tree }
    property Value: TGocciaDataNode read FData;
  end;

  TGocciaTOMLParser = class
  private
    FCurrentTable: TGocciaTOMLNode;
    FIndex: Integer;
    FRoot: TGocciaTOMLNode;
    FText: string;
    FTree: TGocciaDataTree;
    FWorkPollLeft: Integer;

    procedure Advance(const ACount: Integer = 1); {$IFDEF FPC}inline;{$ENDIF}
    procedure StepWork(const ACount: Integer = 1); {$IFDEF FPC}inline;{$ENDIF}
    procedure RestartSpan; {$IFDEF FPC}inline;{$ENDIF}
    procedure PollWork;
    function TextRunEnd(const AStop: Char): Integer;
    procedure AppendCodePoint(var ATarget: string;
      const ACodePoint: Cardinal);
    procedure AssignValue(const ATargetTable: TGocciaTOMLNode;
      const APath: TArray<string>; const AInlineTableNode: TGocciaTOMLNode;
      const AAllowSealed: Boolean);
    procedure AttachChild(const ATable: TGocciaTOMLNode; const AKey: string;
      const ANode: TGocciaTOMLNode);
    function ConsumeComment: Boolean;
    function ConsumeNewline: Boolean;
    function CurrentChar: Char;
    function EnsureDottedKeyTable(const AContext: TGocciaTOMLNode;
      const AKey: string; const AAllowSealed: Boolean): TGocciaTOMLNode;
    function GetChild(const ATable: TGocciaTOMLNode;
      const AKey: string): TGocciaTOMLNode;
    function HasChars(const ACount: Integer): Boolean;
    function IsAtEnd: Boolean;
    function MatchText(const AText: string): Boolean;
    function ParseArray: TGocciaTOMLNode;
    function ParseBareKey: string;
    function ParseBareValue(const ADelimiters: string): TGocciaTOMLNode;
    function ParseBasicString(const AMultiline, AIsKey: Boolean): string;
    function ParseHexCodePoint(const ADigits: Integer): Cardinal;
    function ParseInlineTable: TGocciaTOMLNode;
    function ParseKeyPath: TArray<string>;
    procedure ParseKeyValuePair;
    function ParseLiteralString(const AMultiline, AIsKey: Boolean): string;
    function ParseQuotedKey: string;
    function ParseRegularTable(const APath: TArray<string>): TGocciaTOMLNode;
    function ParseTableArray(const APath: TArray<string>): TGocciaTOMLNode;
    procedure ParseTableHeader;
    function ParseTokenValue(const AToken: string): TGocciaTOMLNode;
    function ParseValue(const ADelimiters: string): TGocciaTOMLNode;
    function PeekChar(const AOffset: Integer = 0): Char;
    procedure RaiseParseError(const AMessage: string);
    procedure RequireNotSealed(const ANode: TGocciaTOMLNode; const AKey: string);
    procedure Reset(const AText: string);
    procedure SkipBlankLinesAndComments;
    procedure PrepareInput;
    procedure SkipWhitespace(const AAllowNewlines: Boolean);
    function TryParseBinaryInteger(const AToken: string;
      out AValue: Double): Boolean;
    function TryParseBoolean(const AToken: string;
      out ANode: TGocciaTOMLNode): Boolean;
    function TryParseDate(const AText: string;
      out ADate: TTemporalDateRecord): Boolean;
    function TryParseDateTime(const AText: string;
      out AScalarKind: TGocciaTOMLScalarKind;
      out ACanonicalText: string): Boolean;
    function TryParseDecimalInteger(const AToken: string;
      out AValue: Double): Boolean;
    function TryParseFloatValue(const AToken: string;
      out AValue: Double): Boolean;
    function TryParseHexInteger(const AToken: string;
      out AValue: Double): Boolean;
    function TryParseLocalTime(const AText: string;
      out ATime: TTemporalTimeRecord; out AParsedLength: Integer;
      out ACanonicalText: string): Boolean;
    function TryParseNumber(const AToken: string;
      out ANode: TGocciaTOMLNode): Boolean;
    function TryParseOctalInteger(const AToken: string;
      out AValue: Double): Boolean;
    function TryParseOffset(const AText: string;
      const AStartIndex: Integer; out AParsedLength: Integer): Boolean;
    function TryParseTimeOnly(const AText: string;
      out ACanonicalText: string): Boolean;
    function ValidateDigitsWithSeparators(const AText, AAllowedDigits: string;
      const AAllowEmpty: Boolean): Boolean;
  public
    { the document's root table; it owns the data tree its nodes' values are in }
    function ParseDocument(const AText: string): TGocciaTOMLNode;
    { the document as a data tree, its root an object }
    function Parse(const AText: string): TGocciaDataTree;
  end;

implementation

uses
  Math,

  NumericText;

const
  { the most quotes in a row a multi-line string may end with: its closing
    three and two of its own }
  MULTILINE_STRING_MAX_QUOTE_RUN = 5;

function IsSpaceOrTab(const AChar: Char): Boolean;
begin
  Result := (AChar = ' ') or (AChar = #9);
end;

function IsNewlineChar(const AChar: Char): Boolean;
begin
  Result := (AChar = #10) or (AChar = #13);
end;

function IsControlCharacter(const AChar: Char): Boolean;
begin
  Result := (Ord(AChar) < 32) or (Ord(AChar) = 127);
end;

{ a code unit a comment holds as it is: no line break and no control
  character but tab }
function IsCommentText(const AChar: Char): Boolean;
begin
  Result := ((Ord(AChar) >= 32) and (Ord(AChar) <> 127)) or (AChar = #9);
end;

function IsDigit(const AChar: Char): Boolean;
begin
  Result := (AChar >= '0') and (AChar <= '9');
end;

function IsHexDigit(const AChar: Char): Boolean;
begin
  Result := IsDigit(AChar) or ((AChar >= 'a') and (AChar <= 'f')) or
    ((AChar >= 'A') and (AChar <= 'F'));
end;

function IsBareKeyCharacter(const AChar: Char): Boolean;
begin
  Result := IsDigit(AChar) or ((AChar >= 'a') and (AChar <= 'z')) or
    ((AChar >= 'A') and (AChar <= 'Z')) or (AChar = '_') or (AChar = '-');
end;

function NormalizeMultilineNewline(const AText: string; var AIndex: Integer): string;
const
  TOML_MULTILINE_NEWLINE = #10;
begin
  if (AIndex <= Length(AText)) and (AText[AIndex] = #13) then
  begin
    if (AIndex < Length(AText)) and (AText[AIndex + 1] = #10) then
      Inc(AIndex, 2)
    else
      raise EGocciaTOMLParseError.Create(
        'Bare carriage return is not allowed in TOML newlines.');
  end
  else
    Inc(AIndex);
  Result := TOML_MULTILINE_NEWLINE;
end;

function JoinPath(const APath: TArray<string>): string;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to Length(APath) - 1 do
  begin
    if Result <> '' then
      Result := Result + '.';
    Result := Result + APath[I];
  end;
end;

function JoinPathPrefix(const APath: TArray<string>; const ACount: Integer): string;
var
  I, Limit: Integer;
begin
  Result := '';
  Limit := ACount;
  if Limit > Length(APath) then
    Limit := Length(APath);
  for I := 0 to Limit - 1 do
  begin
    if Result <> '' then
      Result := Result + '.';
    Result := Result + APath[I];
  end;
end;

function StripUnderscores(const AText: string): string;
var
  C: Char;
  I, PollLeft: Integer;
begin
  Result := '';
  SetLength(Result, Length(AText));
  I := 0;
  PollLeft := DATA_WORK_POLL_CHARS;
  for C in AText do
  begin
    StepDataWork(PollLeft, DATA_WORK_POLL_CHARS);
    if C <> '_' then
    begin
      Inc(I);
      Result[I] := C;
    end;
  end;
  SetLength(Result, I);
end;

function PadInteger(const AValue, ADigits: Integer): string;
begin
  Result := Format('%.*d', [ADigits, AValue]);
end;

function CanonicalizeFloatToken(const AToken: string): string;
var
  DotIndex, ExponentIndex: Integer;
  ExponentPart, Mantissa, SignPart: string;
begin
  if (AToken = 'inf') or (AToken = '+inf') then
    Exit('inf');
  if AToken = '-inf' then
    Exit('-inf');
  if (AToken = 'nan') or (AToken = '+nan') or (AToken = '-nan') then
    Exit('nan');

  SignPart := '';
  Mantissa := AToken;
  if (Mantissa <> '') and ((Mantissa[1] = '+') or (Mantissa[1] = '-')) then
  begin
    if Mantissa[1] = '-' then
      SignPart := '-';
    Delete(Mantissa, 1, 1);
  end;

  Mantissa := StripUnderscores(Mantissa);
  ExponentIndex := Pos('e', LowerCase(Mantissa));
  if ExponentIndex > 0 then
  begin
    ExponentPart := Copy(Mantissa, ExponentIndex + 1, MaxInt);
    Mantissa := Copy(Mantissa, 1, ExponentIndex - 1);
    if Pos('.', Mantissa) = 0 then
      Mantissa := Mantissa + '.0';
    Result := SignPart + Mantissa + 'e' + ExponentPart;
    Exit;
  end;

  DotIndex := Pos('.', Mantissa);
  if DotIndex = 0 then
    Result := SignPart + Mantissa + '.0'
  else
    Result := SignPart + Mantissa;
end;

function CanonicalizeIntegerToken(const AToken: string): string;
var
  C: Char;
  Digits: string;
  PollLeft: Integer;
  Value64: UInt64;
begin
  if (Copy(AToken, 1, 2) = '0x') or (Copy(AToken, 1, 2) = '0o') or
     (Copy(AToken, 1, 2) = '0b') then
  begin
    Digits := StripUnderscores(Copy(AToken, 3, MaxInt));
    if Copy(AToken, 1, 2) = '0x' then
    begin
      if not TryTextToUInt64('$' + Digits, Value64) then
        raise EConvertError.CreateFmt('Invalid integer value: %s', [AToken]);
    end
    else
    begin
      Value64 := 0;
      PollLeft := DATA_WORK_POLL_CHARS;
      for C in Digits do
      begin
        StepDataWork(PollLeft, DATA_WORK_POLL_CHARS);
        if Copy(AToken, 1, 2) = '0o' then
          Value64 := (Value64 * 8) + Ord(C) - Ord('0')
        else
          Value64 := (Value64 * 2) + Ord(C) - Ord('0');
      end;
    end;
    Exit(UIntToStr(Value64));
  end;

  Result := StripUnderscores(AToken);
  if (Result <> '') and (Result[1] = '+') then
    Delete(Result, 1, 1);
  if Result = '-0' then
    Result := '0';
end;

function IsFloatToken(const AToken: string): Boolean;
var
  LowerToken: string;
begin
  LowerToken := LowerCase(AToken);
  if (LowerToken = 'inf') or (LowerToken = '+inf') or (LowerToken = '-inf') or
     (LowerToken = 'nan') or (LowerToken = '+nan') or (LowerToken = '-nan') then
    Exit(True);
  if Pos('.', AToken) > 0 then
    Exit(True);
  if (Copy(LowerToken, 1, 2) = '0x') or (Copy(LowerToken, 1, 2) = '0o') or
     (Copy(LowerToken, 1, 2) = '0b') then
    Exit(False);
  Result := Pos('e', LowerToken) > 0;
end;

{ TGocciaTOMLNode }

constructor TGocciaTOMLNode.CreateScalar(const AData: TGocciaDataNode;
  const AScalarKind: TGocciaTOMLScalarKind; const ACanonicalValue: string);
begin
  inherited Create;
  FKind := tnkScalar;
  FCanonicalValue := ACanonicalValue;
  FScalarKind := AScalarKind;
  FData := AData;
end;

constructor TGocciaTOMLNode.CreateArray(const AData: TGocciaDataNode);
begin
  inherited Create;
  FKind := tnkArray;
  FData := AData;
  FItems := TGocciaTOMLNodeList.Create;
end;

constructor TGocciaTOMLNode.CreateTable(
  const AData: TGocciaDataNode; const AHeaderDefined, AHeaderAllowed,
  ASealed, ADottedDefined: Boolean);
begin
  inherited Create;
  FKind := tnkTable;
  FData := AData;
  FDottedDefined := ADottedDefined;
  FHeaderDefined := AHeaderDefined;
  FHeaderAllowed := AHeaderAllowed;
  FSealed := ASealed;
  FChildren := TGocciaTOMLNodeMap.Create;
end;

constructor TGocciaTOMLNode.CreateArrayOfTables(
  const AData: TGocciaDataNode; const ASealed: Boolean);
begin
  inherited Create;
  FKind := tnkArrayOfTables;
  FData := AData;
  FSealed := ASealed;
  FItems := TGocciaTOMLNodeList.Create;
end;

destructor TGocciaTOMLNode.Destroy;
var
  Node, ToFree: TGocciaTOMLNode;
begin
  { A dotted key or table header nests a level for every part, with no limit on
    the parts. Freeing a child inside its parent's destructor would use the
    native stack once a level, so a node first gives its children to the list
    that starts at ToFree and has none left when it is freed. }
  ToFree := nil;
  MoveChildrenTo(ToFree);
  while Assigned(ToFree) do
  begin
    Node := ToFree;
    ToFree := Node.FNextToFree;
    Node.MoveChildrenTo(ToFree);
    Node.Free;
  end;
  FTree.Free;
  inherited;
end;

procedure TGocciaTOMLNode.MoveChildrenTo(var AToFree: TGocciaTOMLNode);
var
  I: Integer;
  Pair: TGocciaTOMLNodeMap.TKeyValuePair;
begin
  if Assigned(FChildren) then
  begin
    for Pair in FChildren do
    begin
      Pair.Value.FNextToFree := AToFree;
      AToFree := Pair.Value;
    end;
    FreeAndNil(FChildren);
  end;
  if Assigned(FItems) then
  begin
    for I := 0 to FItems.Count - 1 do
    begin
      FItems[I].FNextToFree := AToFree;
      AToFree := FItems[I];
    end;
    FreeAndNil(FItems);
  end;
end;

function TGocciaTOMLNode.ExtractTree: TGocciaDataTree;
begin
  Result := FTree;
  FTree := nil;
end;

function TGocciaTOMLNode.LastItem: TGocciaTOMLNode;
begin
  if (FKind <> tnkArrayOfTables) or (FItems.Count = 0) then
    Result := nil
  else
    Result := FItems[FItems.Count - 1];
end;

{ TGocciaTOMLParser }

procedure TGocciaTOMLParser.Reset(const AText: string);
begin
  FText := AText;
  FIndex := 1;
  FWorkPollLeft := DATA_WORK_POLL_CHARS;
  FRoot.Free;
  FTree := TGocciaDataTree.Create;
  try
    FRoot := TGocciaTOMLNode.CreateTable(FTree.NewObject, False, False,
      False, False);
  except
    FTree.Free;
    raise;
  end;
  // the root table owns the tree from here, so a failed parse frees both
  FRoot.FTree := FTree;
  FCurrentTable := FRoot;
end;

procedure TGocciaTOMLParser.PrepareInput;
var
  CodeUnit: Word;
  I, Stop, TextLength: Integer;
begin
  TextLength := Length(FText);
  if (TextLength > 0) and (FText[1] = #$FEFF) then
    FIndex := 2;

  I := 1;
  while I <= TextLength do
  begin
    Stop := I + DATA_WORK_POLL_CHARS - 1;
    if Stop > TextLength then
      Stop := TextLength;
    while I <= Stop do
    begin
      CodeUnit := Ord(FText[I]);
      if ((CodeUnit < 32) and (CodeUnit <> 9) and (CodeUnit <> 10) and
         (CodeUnit <> 13)) or (CodeUnit = 127) then
        RaiseParseError('Input contains a forbidden control character (U+' +
          IntToHex(CodeUnit, 4) + ').');
      Inc(I);
    end;
    if I <= TextLength then
      CheckDataLimits;
  end;
end;

function TGocciaTOMLParser.Parse(const AText: string): TGocciaDataTree;
var
  RootNode: TGocciaTOMLNode;
begin
  RootNode := ParseDocument(AText);
  try
    Result := RootNode.ExtractTree;
    Result.Root := RootNode.Value;
  finally
    RootNode.Free;
  end;
end;

function TGocciaTOMLParser.ParseDocument(const AText: string): TGocciaTOMLNode;
begin
  Reset(AText);
  try
    PrepareInput;
    SkipBlankLinesAndComments;
    while not IsAtEnd do
    begin
      CheckDataWork;
      if PeekChar = '[' then
        ParseTableHeader
      else
        ParseKeyValuePair;
      SkipBlankLinesAndComments;
    end;
    Result := FRoot;
    FRoot := nil;
  finally
    FText := '';
    FIndex := 1;
    FCurrentTable := nil;
    FTree := nil;
    FRoot.Free;
    FRoot := nil;
  end;
end;

procedure TGocciaTOMLParser.RaiseParseError(const AMessage: string);
begin
  raise EGocciaTOMLParseError.Create(AMessage);
end;

function TGocciaTOMLParser.IsAtEnd: Boolean;
begin
  Result := FIndex > Length(FText);
end;

function TGocciaTOMLParser.HasChars(const ACount: Integer): Boolean;
begin
  Result := (FIndex + ACount - 1) <= Length(FText);
end;

function TGocciaTOMLParser.CurrentChar: Char;
begin
  if IsAtEnd then
    Result := #0
  else
    Result := FText[FIndex];
end;

function TGocciaTOMLParser.PeekChar(const AOffset: Integer): Char;
var
  Position: Integer;
begin
  Position := FIndex + AOffset;
  if (Position < 1) or (Position > Length(FText)) then
    Result := #0
  else
    Result := FText[Position];
end;

procedure TGocciaTOMLParser.PollWork;
begin
  FWorkPollLeft := DATA_WORK_POLL_CHARS;
  CheckDataWork;
end;

{ where the run of comment text (IsCommentText) that starts at FIndex ends,
  short of AStop and a backslash when AStop is '"' (#0 for a comment), and at
  the next poll at most, so that Advance over it polls when it is due and the
  scan carries no count of its own }
function TGocciaTOMLParser.TextRunEnd(const AStop: Char): Integer;
var
  C: Char;
  Stop: Integer;
begin
  Stop := FIndex + FWorkPollLeft;
  if Stop > Length(FText) + 1 then
    Stop := Length(FText) + 1;
  Result := FIndex;
  while Result < Stop do
  begin
    C := FText[Result];
    if not IsCommentText(C) or (C = AStop) or ((AStop = '"') and (C = '\')) then
      Break;
    Inc(Result);
  end;
end;

procedure TGocciaTOMLParser.StepWork(const ACount: Integer);
begin
  Dec(FWorkPollLeft, ACount);
  if FWorkPollLeft <= 0 then
    PollWork;
end;

{ a span (a string, a bare key or value, a run of white space, blank and
  comment lines) counts its own code units: the count starts again where one
  begins and where it ends, so only a span of DATA_WORK_POLL_CHARS code units
  or more is charged, one unit per DATA_WORK_POLL_CHARS, and the punctuation
  between spans is not }
procedure TGocciaTOMLParser.RestartSpan;
begin
  FWorkPollLeft := DATA_WORK_POLL_CHARS;
end;

procedure TGocciaTOMLParser.Advance(const ACount: Integer);
begin
  Inc(FIndex, ACount);
  StepWork(ACount);
end;

function TGocciaTOMLParser.MatchText(const AText: string): Boolean;
begin
  Result := Copy(FText, FIndex, Length(AText)) = AText;
end;

procedure TGocciaTOMLParser.SkipWhitespace(const AAllowNewlines: Boolean);
begin
  RestartSpan;
  while not IsAtEnd do
  begin
    if IsSpaceOrTab(CurrentChar) then
      Advance
    else if AAllowNewlines and ConsumeNewline then
    begin
    end
    else if AAllowNewlines and ConsumeComment then
    begin
    end
    else
      Break;
  end;
  RestartSpan;
end;

function TGocciaTOMLParser.ConsumeNewline: Boolean;
begin
  Result := False;
  if IsAtEnd then
    Exit;

  if CurrentChar = #13 then
  begin
    if PeekChar(1) <> #10 then
      RaiseParseError('Bare carriage return is not allowed in TOML newlines.');
    Result := True;
    Advance(2);
  end
  else if CurrentChar = #10 then
  begin
    Result := True;
    Advance;
  end;
end;

function TGocciaTOMLParser.ConsumeComment: Boolean;
begin
  Result := CurrentChar = '#';
  if not Result then
    Exit;

  Advance;
  while not IsAtEnd and not IsNewlineChar(CurrentChar) do
  begin
    if not IsCommentText(CurrentChar) then
      RaiseParseError('Comments cannot contain control characters.');
    Advance(TextRunEnd(#0) - FIndex);
  end;
end;

procedure TGocciaTOMLParser.SkipBlankLinesAndComments;
begin
  RestartSpan;
  while not IsAtEnd do
  begin
    while IsSpaceOrTab(CurrentChar) do
      Advance;
    if ConsumeComment then
    begin
      ConsumeNewline;
      Continue;
    end;
    if ConsumeNewline then
      Continue;
    Break;
  end;
  RestartSpan;
end;

function TGocciaTOMLParser.ParseBareKey: string;
begin
  RestartSpan;
  Result := '';
  while IsBareKeyCharacter(CurrentChar) do
  begin
    Result := Result + CurrentChar;
    Advance;
  end;
  RestartSpan;
  if Result = '' then
    RaiseParseError('Expected a TOML key.');
end;

function TGocciaTOMLParser.ParseHexCodePoint(const ADigits: Integer): Cardinal;
var
  C: Char;
  HexText: string;
  Value64: UInt64;
begin
  if not HasChars(ADigits) then
    RaiseParseError('Incomplete Unicode escape sequence.');
  HexText := Copy(FText, FIndex, ADigits);
  for C in HexText do
    if not IsHexDigit(C) then
      RaiseParseError('Invalid Unicode escape sequence.');
  Advance(ADigits);
  if not TryTextToUInt64('$' + HexText, Value64) then
    RaiseParseError('Invalid Unicode escape sequence.');
  if (Value64 > $10FFFF) or ((Value64 >= $D800) and (Value64 <= $DFFF)) then
    RaiseParseError('Unicode escape must be a Unicode scalar value.');
  Result := Cardinal(Value64);
end;

procedure TGocciaTOMLParser.AppendCodePoint(var ATarget: string;
  const ACodePoint: Cardinal);
var
  Supplementary: Cardinal;
begin
  if ACodePoint <= $FFFF then
    ATarget := ATarget + Char(ACodePoint)
  else
  begin
    Supplementary := ACodePoint - $10000;
    ATarget := ATarget + Char($D800 + (Supplementary shr 10)) +
      Char($DC00 + (Supplementary and $3FF));
  end;
end;

function TGocciaTOMLParser.ParseBasicString(const AMultiline,
  AIsKey: Boolean): string;
var
  Buffer: string;
  NewlineStart, QuoteRun, RunEnd, StartIndex: Integer;
begin
  RestartSpan;
  Buffer := '';
  if AMultiline then
    Advance(3)
  else
    Advance;

  if AMultiline and ConsumeNewline then
  begin
  end;

  while not IsAtEnd do
  begin
    if AMultiline then
    begin
      if MatchText('"""') then
      begin
        QuoteRun := 0;
        while (QuoteRun <= MULTILINE_STRING_MAX_QUOTE_RUN) and (PeekChar(QuoteRun) = '"') do
          Inc(QuoteRun);
        if QuoteRun > MULTILINE_STRING_MAX_QUOTE_RUN then
          RaiseParseError('Multiline basic strings cannot contain three consecutive quotes.');
        if QuoteRun > 3 then
          Buffer := Buffer + Copy(FText, FIndex, QuoteRun - 3);
        Advance(QuoteRun);
        RestartSpan;
        Exit(Buffer);
      end;
    end
    else if CurrentChar = '"' then
    begin
      Advance;
      RestartSpan;
      Exit(Buffer);
    end;

    if CurrentChar = '\' then
    begin
      Advance;
      if AMultiline then
      begin
        StartIndex := FIndex;
        while IsSpaceOrTab(PeekChar(StartIndex - FIndex)) do
        begin
          Inc(StartIndex);
          StepWork;
        end;
        if (StartIndex <= Length(FText)) and IsNewlineChar(FText[StartIndex]) then
        begin
          FIndex := StartIndex;
          ConsumeNewline;
          while IsSpaceOrTab(CurrentChar) or ConsumeNewline do
          begin
            while IsSpaceOrTab(CurrentChar) do
              Advance;
          end;
          Continue;
        end;
      end;

      case CurrentChar of
        'b':
          begin
            Buffer := Buffer + #8;
            Advance;
          end;
        't':
          begin
            Buffer := Buffer + #9;
            Advance;
          end;
        'n':
          begin
            Buffer := Buffer + #10;
            Advance;
          end;
        'f':
          begin
            Buffer := Buffer + #12;
            Advance;
          end;
        'r':
          begin
            Buffer := Buffer + #13;
            Advance;
          end;
        'e':
          begin
            Buffer := Buffer + #27;
            Advance;
          end;
        '"', '\':
          begin
            Buffer := Buffer + CurrentChar;
            Advance;
          end;
        'x':
          begin
            Advance;
            AppendCodePoint(Buffer, ParseHexCodePoint(2));
          end;
        'u':
          begin
            Advance;
            AppendCodePoint(Buffer, ParseHexCodePoint(4));
          end;
        'U':
          begin
            Advance;
            AppendCodePoint(Buffer, ParseHexCodePoint(8));
          end;
      else
        RaiseParseError('Invalid escape sequence in TOML basic string.');
      end;
      Continue;
    end;

    if IsNewlineChar(CurrentChar) then
    begin
      if not AMultiline then
        RaiseParseError('Single-line basic strings cannot contain newlines.');
      NewlineStart := FIndex;
      Buffer := Buffer + NormalizeMultilineNewline(FText, FIndex);
      // a CRLF is two code units
      StepWork(FIndex - NewlineStart);
      Continue;
    end;

    if IsControlCharacter(CurrentChar) and (CurrentChar <> #9) then
      RaiseParseError('Basic strings cannot contain control characters.');

    // this code unit and the plain text after it, copied at once
    if CurrentChar = '"' then
      RunEnd := FIndex + 1
    else
      RunEnd := TextRunEnd('"');
    Buffer := Buffer + Copy(FText, FIndex, RunEnd - FIndex);
    Advance(RunEnd - FIndex);
  end;

  if AIsKey then
    RaiseParseError('Unterminated quoted TOML key.')
  else
    RaiseParseError('Unterminated TOML basic string.');
end;

function TGocciaTOMLParser.ParseLiteralString(const AMultiline,
  AIsKey: Boolean): string;
var
  Buffer: string;
  NewlineStart, QuoteRun, RunEnd: Integer;
begin
  RestartSpan;
  Buffer := '';
  if AMultiline then
    Advance(3)
  else
    Advance;

  if AMultiline and ConsumeNewline then
  begin
  end;

  while not IsAtEnd do
  begin
    if AMultiline then
    begin
      if MatchText('''''''') then
      begin
        QuoteRun := 0;
        while (QuoteRun <= MULTILINE_STRING_MAX_QUOTE_RUN) and (PeekChar(QuoteRun) = '''') do
          Inc(QuoteRun);
        if QuoteRun > MULTILINE_STRING_MAX_QUOTE_RUN then
          RaiseParseError('Multiline literal strings cannot contain three consecutive quotes.');
        if QuoteRun > 3 then
          Buffer := Buffer + Copy(FText, FIndex, QuoteRun - 3);
        Advance(QuoteRun);
        RestartSpan;
        Exit(Buffer);
      end;
    end
    else if CurrentChar = '''' then
    begin
      Advance;
      RestartSpan;
      Exit(Buffer);
    end;

    if IsNewlineChar(CurrentChar) then
    begin
      if not AMultiline then
        RaiseParseError('Single-line literal strings cannot contain newlines.');
      NewlineStart := FIndex;
      Buffer := Buffer + NormalizeMultilineNewline(FText, FIndex);
      // a CRLF is two code units
      StepWork(FIndex - NewlineStart);
      Continue;
    end;

    if IsControlCharacter(CurrentChar) and (CurrentChar <> #9) then
      RaiseParseError('Literal strings cannot contain control characters.');

    // this code unit and the plain text after it, copied at once
    if CurrentChar = '''' then
      RunEnd := FIndex + 1
    else
      RunEnd := TextRunEnd('''');
    Buffer := Buffer + Copy(FText, FIndex, RunEnd - FIndex);
    Advance(RunEnd - FIndex);
  end;

  if AIsKey then
    RaiseParseError('Unterminated quoted TOML key.')
  else
    RaiseParseError('Unterminated TOML literal string.');
end;

function TGocciaTOMLParser.ParseQuotedKey: string;
begin
  if MatchText('"""') or MatchText('''''''') then
    RaiseParseError('TOML keys cannot use multiline strings.');

  if CurrentChar = '"' then
    Result := ParseBasicString(False, True)
  else if CurrentChar = '''' then
    Result := ParseLiteralString(False, True)
  else
    RaiseParseError('Expected a quoted TOML key.');
end;

function TGocciaTOMLParser.ParseKeyPath: TArray<string>;
var
  Key: string;
  PartStart, PathChars: Integer;
begin
  SetLength(Result, 0);
  SkipWhitespace(False);
  { each part's span restarts its own count, so the path counts the code
    units its parts read and looks at the limits, uncharged, every
    DATA_WORK_POLL_CHARS of them as well as every DATA_WORK_POLL_NODES parts }
  PathChars := 0;
  while True do
  begin
    PartStart := FIndex;
    if CurrentChar = '"' then
      Key := ParseQuotedKey
    else if CurrentChar = '''' then
      Key := ParseQuotedKey
    else
      Key := ParseBareKey;

    SetLength(Result, Length(Result) + 1);
    Result[Length(Result) - 1] := Key;
    SkipWhitespace(False);
    if CurrentChar <> '.' then
      Break;
    Advance;
    SkipWhitespace(False);
    Inc(PathChars, FIndex - PartStart);
    if (PathChars >= DATA_WORK_POLL_CHARS) or ((Length(Result) mod DATA_WORK_POLL_NODES) = 0) then
    begin
      PathChars := 0;
      CheckDataLimits;
    end;
  end;
end;

function TGocciaTOMLParser.GetChild(const ATable: TGocciaTOMLNode;
  const AKey: string): TGocciaTOMLNode;
begin
  Result := nil;
  if Assigned(ATable) and Assigned(ATable.Children) then
    ATable.Children.TryGetValue(AKey, Result);
end;

procedure TGocciaTOMLParser.AttachChild(const ATable: TGocciaTOMLNode;
  const AKey: string; const ANode: TGocciaTOMLNode);
begin
  { Takes ANode over, freeing it when it cannot be attached. }
  try
    ATable.Value.SetProperty(AKey, ANode.Value);
  except
    ANode.Free;
    raise;
  end;
  ATable.Children.Add(AKey, ANode);
end;

procedure TGocciaTOMLParser.RequireNotSealed(const ANode: TGocciaTOMLNode;
  const AKey: string);
begin
  if Assigned(ANode) and ANode.Sealed then
    RaiseParseError(Format(
      'Inline table "%s" is fully defined and cannot be extended.',
      [AKey]));
end;

function TGocciaTOMLParser.EnsureDottedKeyTable(
  const AContext: TGocciaTOMLNode; const AKey: string;
  const AAllowSealed: Boolean): TGocciaTOMLNode;
var
  Existing: TGocciaTOMLNode;
begin
  if not AAllowSealed then
    RequireNotSealed(AContext, AKey);

  Existing := GetChild(AContext, AKey);
  if not Assigned(Existing) then
  begin
    Result := TGocciaTOMLNode.CreateTable(FTree.NewObject, False, False,
      AAllowSealed or AContext.Sealed, True);
    AttachChild(AContext, AKey, Result);
    Exit;
  end;

  case Existing.Kind of
    tnkScalar,
    tnkArray:
      RaiseParseError(Format(
        'Cannot redefine "%s" as a table after assigning it a value.',
        [AKey]));
    tnkArrayOfTables:
      RaiseParseError(Format(
        'Cannot extend array of tables "%s" with a dotted key.',
        [AKey]));
  else
    begin
      if not Existing.DottedDefined then
        RaiseParseError(Format(
          'Cannot append to table "%s" with a dotted key after it was defined.',
          [AKey]));
      if Existing.Sealed and not AAllowSealed then
        RaiseParseError(Format(
          'Inline table "%s" is fully defined and cannot be extended.',
          [AKey]));
      Result := Existing;
    end;
  end;
end;

procedure TGocciaTOMLParser.AssignValue(const ATargetTable: TGocciaTOMLNode;
  const APath: TArray<string>; const AInlineTableNode: TGocciaTOMLNode;
  const AAllowSealed: Boolean);
var
  Context, Existing, NewNode: TGocciaTOMLNode;
  I: Integer;
  PathLabel: string;
begin
  { Takes AInlineTableNode over: a parse error before it is attached frees
    it. }
  try
    if Length(APath) = 0 then
      RaiseParseError('TOML assignments require at least one key.');

    Context := ATargetTable;
    for I := 0 to Length(APath) - 2 do
    begin
      if ((I + 1) mod DATA_WORK_POLL_NODES) = 0 then
        CheckDataLimits;
      Context := EnsureDottedKeyTable(Context, APath[I], AAllowSealed);
    end;

    if not AAllowSealed then
      RequireNotSealed(Context, APath[Length(APath) - 1]);

    Existing := GetChild(Context, APath[Length(APath) - 1]);
    if Assigned(Existing) then
    begin
      PathLabel := JoinPath(APath);
      RaiseParseError(Format('Cannot define "%s" more than once.', [PathLabel]));
    end;

    if Assigned(AInlineTableNode) then
      NewNode := AInlineTableNode
    else
      RaiseParseError('Internal TOML error: missing parsed value node.');
  except
    AInlineTableNode.Free;
    raise;
  end;
  AttachChild(Context, APath[Length(APath) - 1], NewNode);
end;

function TGocciaTOMLParser.ParseRegularTable(
  const APath: TArray<string>): TGocciaTOMLNode;
var
  Context, Existing: TGocciaTOMLNode;
  I: Integer;
  PathLabel: string;
begin
  if Length(APath) = 0 then
    RaiseParseError('Table headers require at least one key part.');

  Context := FRoot;
  for I := 0 to Length(APath) - 1 do
  begin
    if ((I + 1) mod DATA_WORK_POLL_NODES) = 0 then
      CheckDataLimits;
    if Context.Sealed then
      RaiseParseError(Format(
        'Inline table "%s" is fully defined and cannot be extended.',
        [JoinPathPrefix(APath, I)]));

    Existing := GetChild(Context, APath[I]);
    if not Assigned(Existing) then
    begin
      Existing := TGocciaTOMLNode.CreateTable(FTree.NewObject,
        I = Length(APath) - 1, I <> Length(APath) - 1, False, False);
      AttachChild(Context, APath[I], Existing);
    end
    else if Existing.Kind in [tnkScalar, tnkArray] then
      RaiseParseError(Format(
        'Cannot redefine "%s" as a table after assigning it a value.',
        [JoinPathPrefix(APath, I + 1)]))
    else if Existing.Kind = tnkArrayOfTables then
    begin
      if I = Length(APath) - 1 then
        RaiseParseError(Format(
          'Cannot redefine array of tables "%s" as a regular table.',
          [JoinPath(APath)]));
      Existing := Existing.LastItem;
      if not Assigned(Existing) then
        RaiseParseError(Format('Array of tables "%s" has no current item.',
          [JoinPathPrefix(APath, I + 1)]));
    end
    else if I = Length(APath) - 1 then
    begin
      PathLabel := JoinPath(APath);
      if Existing.Sealed then
        RaiseParseError(Format(
          'Inline table "%s" is fully defined and cannot be extended.',
          [PathLabel]));
      if Existing.HeaderDefined then
        RaiseParseError(Format('Cannot define table "%s" more than once.',
          [PathLabel]));
      if not Existing.HeaderAllowed then
        RaiseParseError(Format(
          'Table "%s" was already created by a dotted key or inline table.',
          [PathLabel]));
      Existing.HeaderDefined := True;
      Existing.HeaderAllowed := False;
      Existing.DottedDefined := False;
    end;

    Context := Existing;
  end;

  Result := Context;
end;

function TGocciaTOMLParser.ParseTableArray(
  const APath: TArray<string>): TGocciaTOMLNode;
var
  ArrayNode, Context, Existing, NewItem: TGocciaTOMLNode;
  I: Integer;
begin
  if Length(APath) = 0 then
    RaiseParseError('Array-of-table headers require at least one key part.');

  Context := FRoot;
  for I := 0 to Length(APath) - 2 do
  begin
    if ((I + 1) mod DATA_WORK_POLL_NODES) = 0 then
      CheckDataLimits;
    Existing := GetChild(Context, APath[I]);
    if not Assigned(Existing) then
    begin
      Existing := TGocciaTOMLNode.CreateTable(FTree.NewObject, False, True,
        False, False);
      AttachChild(Context, APath[I], Existing);
    end
    else if Existing.Kind in [tnkScalar, tnkArray] then
      RaiseParseError(Format(
        'Cannot redefine "%s" as a table after assigning it a value.',
        [JoinPathPrefix(APath, I + 1)]))
    else if Existing.Kind = tnkArrayOfTables then
    begin
      Existing := Existing.LastItem;
      if not Assigned(Existing) then
        RaiseParseError(Format('Array of tables "%s" has no current item.',
          [JoinPathPrefix(APath, I + 1)]));
    end;

    if Existing.Sealed then
      RaiseParseError(Format(
        'Inline table "%s" is fully defined and cannot be extended.',
        [JoinPathPrefix(APath, I + 1)]));

    Context := Existing;
  end;

  Existing := GetChild(Context, APath[Length(APath) - 1]);
  if not Assigned(Existing) then
  begin
    ArrayNode := TGocciaTOMLNode.CreateArrayOfTables(FTree.NewArray, False);
    AttachChild(Context, APath[Length(APath) - 1], ArrayNode);
  end
  else
  begin
    if Existing.Kind <> tnkArrayOfTables then
      RaiseParseError(Format(
        'Cannot redefine "%s" as an array of tables.',
        [JoinPath(APath)]));
    if Existing.Sealed then
      RaiseParseError(Format(
        'Inline table "%s" is fully defined and cannot be extended.',
        [JoinPath(APath)]));
    ArrayNode := Existing;
  end;

  NewItem := TGocciaTOMLNode.CreateTable(FTree.NewObject, True, False,
    False, False);
  ArrayNode.Items.Add(NewItem);
  ArrayNode.Value.Add(NewItem.Value);
  Result := NewItem;
end;

procedure TGocciaTOMLParser.ParseTableHeader;
var
  Path: TArray<string>;
  IsArrayHeader: Boolean;
begin
  IsArrayHeader := MatchText('[[');
  if IsArrayHeader then
    Advance(2)
  else
    Advance;

  Path := ParseKeyPath;
  SkipWhitespace(False);

  if IsArrayHeader then
  begin
    if not MatchText(']]') then
      RaiseParseError('Unterminated array-of-tables header.');
    Advance(2);
    FCurrentTable := ParseTableArray(Path);
  end
  else
  begin
    if CurrentChar <> ']' then
      RaiseParseError('Unterminated table header.');
    Advance;
    FCurrentTable := ParseRegularTable(Path);
  end;

  RestartSpan;
  while IsSpaceOrTab(CurrentChar) do
    Advance;
  if ConsumeComment then
  begin
  end;
  RestartSpan;
  if not IsAtEnd and not ConsumeNewline then
    RaiseParseError('Table headers must be followed by a newline or EOF.');
end;

procedure TGocciaTOMLParser.ParseKeyValuePair;
var
  KeyPath: TArray<string>;
  ValueNode: TGocciaTOMLNode;
begin
  KeyPath := ParseKeyPath;
  SkipWhitespace(False);
  if CurrentChar <> '=' then
    RaiseParseError('Expected "=" after TOML key.');
  Advance;
  SkipWhitespace(False);

  ValueNode := ParseValue('');
  AssignValue(FCurrentTable, KeyPath, ValueNode, False);

  RestartSpan;
  while IsSpaceOrTab(CurrentChar) do
    Advance;
  if ConsumeComment then
  begin
  end;
  RestartSpan;
  if not IsAtEnd and not ConsumeNewline then
    RaiseParseError('Key/value pairs must be followed by a newline or EOF.');
end;

function TGocciaTOMLParser.ParseArray: TGocciaTOMLNode;
var
  ElementNode: TGocciaTOMLNode;
begin
  EnterDataDepth('TOML parsing');
  try
    CheckDataWork;
    Result := TGocciaTOMLNode.CreateArray(FTree.NewArray);
    try
      Advance;
      SkipWhitespace(True);
      if CurrentChar = ']' then
      begin
        Advance;
        Exit;
      end;

      while True do
      begin
        CheckDataWork;
        ElementNode := ParseValue(',]');
        Result.Items.Add(ElementNode);
        Result.Value.Add(ElementNode.Value);
        SkipWhitespace(True);
        if CurrentChar = ',' then
        begin
          Advance;
          SkipWhitespace(True);
          if CurrentChar = ']' then
          begin
            Advance;
            Exit;
          end;
          Continue;
        end;
        if CurrentChar = ']' then
        begin
          Advance;
          Exit;
        end;
        RaiseParseError('Expected "," or "]" after TOML array element.');
      end;
    except
      Result.Free;
      Result := nil;
      raise;
    end;
  finally
    LeaveDataDepth;
  end;
end;

function TGocciaTOMLParser.ParseInlineTable: TGocciaTOMLNode;
var
  InlineNode, ValueNode: TGocciaTOMLNode;
  KeyPath: TArray<string>;
begin
  EnterDataDepth('TOML parsing');
  try
    CheckDataWork;
    InlineNode := TGocciaTOMLNode.CreateTable(FTree.NewObject, False, False,
      True, False);
    try
      Advance;
      SkipWhitespace(True);
      if CurrentChar = '}' then
      begin
        Advance;
        Exit(InlineNode);
      end;

      while True do
      begin
        CheckDataWork;
        KeyPath := ParseKeyPath;
        SkipWhitespace(True);
        if CurrentChar <> '=' then
          RaiseParseError('Expected "=" inside inline table.');
        Advance;
        SkipWhitespace(True);
        ValueNode := ParseValue(',}');
        AssignValue(InlineNode, KeyPath, ValueNode, True);

        SkipWhitespace(True);
        if CurrentChar = ',' then
        begin
          Advance;
          SkipWhitespace(True);
          if CurrentChar = '}' then
          begin
            Advance;
            Exit(InlineNode);
          end;
          Continue;
        end;
        if CurrentChar = '}' then
        begin
          Advance;
          Exit(InlineNode);
        end;
        RaiseParseError('Expected "," or "}" after inline table entry.');
      end;
    except
      InlineNode.Free;
      raise;
    end;
  finally
    LeaveDataDepth;
  end;
end;

function TGocciaTOMLParser.ParseValue(const ADelimiters: string): TGocciaTOMLNode;
var
  StringValue: string;
begin
  if MatchText('"""') then
  begin
    StringValue := ParseBasicString(True, False);
    Exit(TGocciaTOMLNode.CreateScalar(
      FTree.NewString(StringValue), tskString, StringValue));
  end;
  if MatchText('''''''') then
  begin
    StringValue := ParseLiteralString(True, False);
    Exit(TGocciaTOMLNode.CreateScalar(
      FTree.NewString(StringValue), tskString, StringValue));
  end;

  case CurrentChar of
    '"':
      begin
        StringValue := ParseBasicString(False, False);
        Result := TGocciaTOMLNode.CreateScalar(
          FTree.NewString(StringValue), tskString, StringValue);
      end;
    '''':
      begin
        StringValue := ParseLiteralString(False, False);
        Result := TGocciaTOMLNode.CreateScalar(
          FTree.NewString(StringValue), tskString, StringValue);
      end;
    '[':
      Result := ParseArray;
    '{':
      Result := ParseInlineTable;
  else
    Result := ParseBareValue(ADelimiters);
  end;
end;

function TGocciaTOMLParser.ParseBareValue(const ADelimiters: string): TGocciaTOMLNode;
var
  StartIndex: Integer;
  Token: string;
begin
  RestartSpan;
  StartIndex := FIndex;
  while not IsAtEnd do
  begin
    if IsNewlineChar(CurrentChar) or (CurrentChar = '#') then
      Break;
    if (ADelimiters <> '') and (Pos(CurrentChar, ADelimiters) > 0) then
      Break;
    Advance;
  end;
  RestartSpan;

  Token := Trim(Copy(FText, StartIndex, FIndex - StartIndex));
  if Token = '' then
    RaiseParseError('Expected a TOML value.');

  Result := ParseTokenValue(Token);
end;

function TGocciaTOMLParser.TryParseBoolean(const AToken: string;
  out ANode: TGocciaTOMLNode): Boolean;
begin
  if AToken = 'true' then
  begin
    ANode := TGocciaTOMLNode.CreateScalar(FTree.NewBoolean(True),
      tskBool, 'true');
    Exit(True);
  end;
  if AToken = 'false' then
  begin
    ANode := TGocciaTOMLNode.CreateScalar(FTree.NewBoolean(False),
      tskBool, 'false');
    Exit(True);
  end;
  ANode := nil;
  Result := False;
end;

function TGocciaTOMLParser.ValidateDigitsWithSeparators(const AText,
  AAllowedDigits: string; const AAllowEmpty: Boolean): Boolean;
var
  I, PollLeft: Integer;
  C: Char;
begin
  Result := AAllowEmpty and (AText = '');
  if AText = '' then
    Exit;

  if AText[1] = '_' then
    Exit(False);
  if AText[Length(AText)] = '_' then
    Exit(False);

  PollLeft := DATA_WORK_POLL_CHARS;
  for I := 1 to Length(AText) do
  begin
    StepDataWork(PollLeft, DATA_WORK_POLL_CHARS);
    C := AText[I];
    if C = '_' then
    begin
      if (I = 1) or (I = Length(AText)) then
        Exit(False);
      if (Pos(AText[I - 1], AAllowedDigits) = 0) or
         (Pos(AText[I + 1], AAllowedDigits) = 0) then
        Exit(False);
    end
    else if Pos(C, AAllowedDigits) = 0 then
      Exit(False);
  end;

  Result := True;
end;

function TGocciaTOMLParser.TryParseDecimalInteger(const AToken: string;
  out AValue: Double): Boolean;
var
  Digits, SignPart: string;
  IntValue: Int64;
begin
  Result := False;
  SignPart := '';
  Digits := AToken;
  if (Digits <> '') and ((Digits[1] = '+') or (Digits[1] = '-')) then
  begin
    SignPart := Digits[1];
    Delete(Digits, 1, 1);
  end;

  if Digits = '' then
    Exit(False);
  if not ValidateDigitsWithSeparators(Digits, '0123456789', False) then
    Exit(False);
  Digits := StripUnderscores(Digits);

  if (Length(Digits) > 1) and (Digits[1] = '0') then
    Exit(False);

  if not TryStrToInt64(SignPart + Digits, IntValue) then
    Exit(False);
  AValue := IntValue;
  Result := True;
end;

function TGocciaTOMLParser.TryParseHexInteger(const AToken: string;
  out AValue: Double): Boolean;
var
  Digits: string;
  Value64: UInt64;
begin
  Result := False;
  if Copy(AToken, 1, 2) <> '0x' then
    Exit(False);
  Digits := Copy(AToken, 3, MaxInt);
  if not ValidateDigitsWithSeparators(Digits, '0123456789abcdefABCDEF', False) then
    Exit(False);
  Digits := StripUnderscores(Digits);
  if not TryTextToUInt64('$' + Digits, Value64) then
    Exit(False);
  if Value64 > UInt64(High(Int64)) then
    Exit(False);
  AValue := Int64(Value64);
  Result := True;
end;

function TGocciaTOMLParser.TryParseOctalInteger(const AToken: string;
  out AValue: Double): Boolean;
var
  C: Char;
  Digits: string;
  PollLeft: Integer;
  Value64: UInt64;
begin
  Result := False;
  if Copy(AToken, 1, 2) <> '0o' then
    Exit(False);
  if not ValidateDigitsWithSeparators(Copy(AToken, 3, MaxInt), '01234567', False) then
    Exit(False);
  Digits := StripUnderscores(Copy(AToken, 3, MaxInt));
  Value64 := 0;
  PollLeft := DATA_WORK_POLL_CHARS;
  for C in Digits do
  begin
    StepDataWork(PollLeft, DATA_WORK_POLL_CHARS);
    Value64 := (Value64 * 8) + Ord(C) - Ord('0');
  end;
  if Value64 > UInt64(High(Int64)) then
    Exit(False);
  AValue := Int64(Value64);
  Result := True;
end;

function TGocciaTOMLParser.TryParseBinaryInteger(const AToken: string;
  out AValue: Double): Boolean;
var
  C: Char;
  Digits: string;
  PollLeft: Integer;
  Value64: UInt64;
begin
  Result := False;
  if Copy(AToken, 1, 2) <> '0b' then
    Exit(False);
  if not ValidateDigitsWithSeparators(Copy(AToken, 3, MaxInt), '01', False) then
    Exit(False);
  Digits := StripUnderscores(Copy(AToken, 3, MaxInt));
  Value64 := 0;
  PollLeft := DATA_WORK_POLL_CHARS;
  for C in Digits do
  begin
    StepDataWork(PollLeft, DATA_WORK_POLL_CHARS);
    Value64 := (Value64 * 2) + Ord(C) - Ord('0');
  end;
  if Value64 > UInt64(High(Int64)) then
    Exit(False);
  AValue := Int64(Value64);
  Result := True;
end;

function TGocciaTOMLParser.TryParseFloatValue(const AToken: string;
  out AValue: Double): Boolean;
var
  ExponentPart, IntegerPart, LowerMantissa, Mantissa, NumberText, SignPart,
    FractionPart: string;
  ExponentIndex, DotIndex: Integer;
begin
  Result := False;
  if (AToken = 'inf') or (AToken = '+inf') then
  begin
    AValue := Infinity;
    Exit(True);
  end;
  if AToken = '-inf' then
  begin
    AValue := NegInfinity;
    Exit(True);
  end;
  if (AToken = 'nan') or (AToken = '+nan') or (AToken = '-nan') then
  begin
    AValue := NaN;
    Exit(True);
  end;

  SignPart := '';
  Mantissa := AToken;
  if (Mantissa <> '') and ((Mantissa[1] = '+') or (Mantissa[1] = '-')) then
  begin
    SignPart := Mantissa[1];
    Delete(Mantissa, 1, 1);
  end;
  if Mantissa = '' then
    Exit(False);

  LowerMantissa := LowerCase(Mantissa);
  ExponentPart := '';
  ExponentIndex := Pos('e', LowerMantissa);
  if ExponentIndex > 0 then
  begin
    ExponentPart := Copy(Mantissa, ExponentIndex, MaxInt);
    Mantissa := Copy(Mantissa, 1, ExponentIndex - 1);
  end;

  DotIndex := Pos('.', Mantissa);
  if (DotIndex = 0) and (ExponentPart = '') then
    Exit(False);

  if DotIndex > 0 then
  begin
    IntegerPart := Copy(Mantissa, 1, DotIndex - 1);
    FractionPart := Copy(Mantissa, DotIndex + 1, MaxInt);
    if (IntegerPart = '') or (FractionPart = '') then
      Exit(False);
    if not ValidateDigitsWithSeparators(IntegerPart, '0123456789', False) then
      Exit(False);
    if not ValidateDigitsWithSeparators(FractionPart, '0123456789', False) then
      Exit(False);
    IntegerPart := StripUnderscores(IntegerPart);
    FractionPart := StripUnderscores(FractionPart);
    if (Length(IntegerPart) > 1) and (IntegerPart[1] = '0') then
      Exit(False);
    NumberText := IntegerPart + '.' + FractionPart;
  end
  else
  begin
    if not ValidateDigitsWithSeparators(Mantissa, '0123456789', False) then
      Exit(False);
    Mantissa := StripUnderscores(Mantissa);
    if (Length(Mantissa) > 1) and (Mantissa[1] = '0') then
      Exit(False);
    NumberText := Mantissa;
  end;

  if ExponentPart <> '' then
  begin
    Delete(ExponentPart, 1, 1);
    if ExponentPart = '' then
      Exit(False);
    if (ExponentPart[1] = '+') or (ExponentPart[1] = '-') then
    begin
      NumberText := NumberText + 'e' + ExponentPart[1];
      Delete(ExponentPart, 1, 1);
    end
    else
      NumberText := NumberText + 'e';
    if not ValidateDigitsWithSeparators(ExponentPart, '0123456789', False) then
      Exit(False);
    NumberText := SignPart + NumberText + StripUnderscores(ExponentPart);
  end
  else
    NumberText := SignPart + NumberText;

  AValue := DecimalTextToNumber(NumberText);
  Result := not IsNan(AValue);
end;

function TGocciaTOMLParser.TryParseNumber(const AToken: string;
  out ANode: TGocciaTOMLNode): Boolean;
var
  CanonicalText: string;
  Number: Double;
begin
  Result := TryParseFloatValue(AToken, Number) or
    TryParseHexInteger(AToken, Number) or
    TryParseOctalInteger(AToken, Number) or
    TryParseBinaryInteger(AToken, Number) or
    TryParseDecimalInteger(AToken, Number);
  if Result then
  begin
    if IsFloatToken(AToken) then
    begin
      CanonicalText := CanonicalizeFloatToken(AToken);
      ANode := TGocciaTOMLNode.CreateScalar(FTree.NewNumber(Number),
        tskFloat, CanonicalText);
    end
    else
      ANode := TGocciaTOMLNode.CreateScalar(FTree.NewNumber(Number),
        tskInteger, CanonicalizeIntegerToken(AToken));
  end
  else
    ANode := nil;
end;

function TGocciaTOMLParser.TryParseDate(const AText: string;
  out ADate: TTemporalDateRecord): Boolean;
var
  Year, Month, Day: Integer;
begin
  Result := (Length(AText) = 10) and IsDigit(AText[1]) and IsDigit(AText[2]) and
    IsDigit(AText[3]) and IsDigit(AText[4]) and (AText[5] = '-') and
    IsDigit(AText[6]) and IsDigit(AText[7]) and (AText[8] = '-') and
    IsDigit(AText[9]) and IsDigit(AText[10]);
  if not Result then
    Exit;

  Year := StrToInt(Copy(AText, 1, 4));
  Month := StrToInt(Copy(AText, 6, 2));
  Day := StrToInt(Copy(AText, 9, 2));
  Result := IsValidDate(Year, Month, Day);
  if Result then
  begin
    ADate.Year := Year;
    ADate.Month := Month;
    ADate.Day := Day;
  end;
end;

function TGocciaTOMLParser.TryParseLocalTime(const AText: string;
  out ATime: TTemporalTimeRecord; out AParsedLength: Integer;
  out ACanonicalText: string): Boolean;
var
  FractionDigits, FractionValue, Hour, Minute, Second: Integer;
  FractionText: string;
  Position: Integer;
begin
  Result := False;
  ACanonicalText := '';
  FillChar(ATime, SizeOf(ATime), 0);
  AParsedLength := 0;
  if Length(AText) < 5 then
    Exit;
  if not (IsDigit(AText[1]) and IsDigit(AText[2]) and (AText[3] = ':') and
          IsDigit(AText[4]) and IsDigit(AText[5])) then
    Exit;

  Hour := StrToInt(Copy(AText, 1, 2));
  Minute := StrToInt(Copy(AText, 4, 2));
  Position := 6;
  Second := 0;

  if (Position <= Length(AText)) and (AText[Position] = ':') then
  begin
    Inc(Position);
    if (Position + 1 > Length(AText)) or not (IsDigit(AText[Position]) and
       IsDigit(AText[Position + 1])) then
      Exit;
    Second := StrToInt(Copy(AText, Position, 2));
    Inc(Position, 2);

    if (Position <= Length(AText)) and (AText[Position] = '.') then
    begin
      Inc(Position);
      FractionDigits := 0;
      FractionValue := 0;
      while (Position <= Length(AText)) and IsDigit(AText[Position]) do
      begin
        if FractionDigits < 9 then
          FractionValue := FractionValue * 10 + (Ord(AText[Position]) - Ord('0'));
        Inc(FractionDigits);
        if (FractionDigits mod DATA_WORK_POLL_CHARS) = 0 then
          CheckDataWork;
        Inc(Position);
      end;
      if FractionDigits = 0 then
        Exit;
      while FractionDigits < 9 do
      begin
        FractionValue := FractionValue * 10;
        Inc(FractionDigits);
      end;
      ATime.Millisecond := FractionValue div 1000000;
      ATime.Microsecond := (FractionValue div 1000) mod 1000;
      ATime.Nanosecond := FractionValue mod 1000;
    end;
  end;

  if not IsValidTime(Hour, Minute, Second, ATime.Millisecond,
    ATime.Microsecond, ATime.Nanosecond) then
    Exit;

  ATime.Hour := Hour;
  ATime.Minute := Minute;
  ATime.Second := Second;
  AParsedLength := Position - 1;
  ACanonicalText := PadInteger(Hour, 2) + ':' + PadInteger(Minute, 2) + ':' +
    PadInteger(Second, 2);
  if (ATime.Millisecond <> 0) or (ATime.Microsecond <> 0) or
     (ATime.Nanosecond <> 0) then
  begin
    FractionText := PadInteger(ATime.Millisecond, 3) +
      PadInteger(ATime.Microsecond, 3) + PadInteger(ATime.Nanosecond, 3);
    while (Length(FractionText) > 3) and
      (FractionText[Length(FractionText)] = '0') do
      Delete(FractionText, Length(FractionText), 1);
    ACanonicalText := ACanonicalText + '.' + FractionText;
  end;
  Result := True;
end;

function TGocciaTOMLParser.TryParseOffset(const AText: string;
  const AStartIndex: Integer; out AParsedLength: Integer): Boolean;
var
  Hours, Minutes: Integer;
begin
  Result := False;
  AParsedLength := 0;
  if AStartIndex > Length(AText) then
    Exit;

  if (AText[AStartIndex] = 'Z') or (AText[AStartIndex] = 'z') then
  begin
    AParsedLength := 1;
    Exit(True);
  end;

  if not ((AText[AStartIndex] = '+') or (AText[AStartIndex] = '-')) then
    Exit(False);
  if AStartIndex + 5 > Length(AText) then
    Exit(False);
  if not (IsDigit(AText[AStartIndex + 1]) and IsDigit(AText[AStartIndex + 2]) and
          (AText[AStartIndex + 3] = ':') and IsDigit(AText[AStartIndex + 4]) and
          IsDigit(AText[AStartIndex + 5])) then
    Exit(False);

  Hours := StrToInt(Copy(AText, AStartIndex + 1, 2));
  Minutes := StrToInt(Copy(AText, AStartIndex + 4, 2));
  Result := (Hours >= 0) and (Hours <= 23) and (Minutes >= 0) and (Minutes <= 59);
  if Result then
    AParsedLength := 6;
end;

function TGocciaTOMLParser.TryParseDateTime(const AText: string;
  out AScalarKind: TGocciaTOMLScalarKind; out ACanonicalText: string): Boolean;
var
  DateRec: TTemporalDateRecord;
  DelimiterChar: Char;
  DelimiterIndex, OffsetLength, TimeLength: Integer;
  OffsetText, TimeCanonical: string;
  TimeRec: TTemporalTimeRecord;
begin
  Result := False;
  ACanonicalText := '';
  AScalarKind := tskDateTime;
  DelimiterIndex := Pos('T', AText);
  if DelimiterIndex = 0 then
    DelimiterIndex := Pos('t', AText);
  if DelimiterIndex = 0 then
    DelimiterIndex := Pos(' ', AText);
  if DelimiterIndex = 0 then
    Exit(False);

  if not TryParseDate(Copy(AText, 1, DelimiterIndex - 1), DateRec) then
    Exit(False);
  if not TryParseLocalTime(Copy(AText, DelimiterIndex + 1, MaxInt), TimeRec,
    TimeLength, TimeCanonical) then
    Exit(False);

  if DelimiterIndex + TimeLength >= Length(AText) then
  begin
    AScalarKind := tskDateTimeLocal;
    ACanonicalText := Copy(AText, 1, DelimiterIndex - 1) + 'T' + TimeCanonical;
    Exit(True);
  end;

  Result := TryParseOffset(AText, DelimiterIndex + TimeLength + 1, OffsetLength) and
    (DelimiterIndex + TimeLength + OffsetLength = Length(AText));
  if not Result then
    Exit;

  DelimiterChar := AText[DelimiterIndex + TimeLength + 1];
  if (DelimiterChar = 'z') then
    OffsetText := 'Z'
  else
    OffsetText := Copy(AText, DelimiterIndex + TimeLength + 1, OffsetLength);
  AScalarKind := tskDateTime;
  ACanonicalText := Copy(AText, 1, DelimiterIndex - 1) + 'T' + TimeCanonical +
    OffsetText;
end;

function TGocciaTOMLParser.TryParseTimeOnly(const AText: string;
  out ACanonicalText: string): Boolean;
var
  ParsedLength: Integer;
  TimeCanonical: string;
  TimeRec: TTemporalTimeRecord;
begin
  Result := TryParseLocalTime(AText, TimeRec, ParsedLength, TimeCanonical) and
    (ParsedLength = Length(AText));
  if Result then
    ACanonicalText := TimeCanonical
  else
    ACanonicalText := '';
end;

function TGocciaTOMLParser.ParseTokenValue(const AToken: string): TGocciaTOMLNode;
var
  CanonicalText: string;
  DateRec: TTemporalDateRecord;
  ScalarKind: TGocciaTOMLScalarKind;
begin
  if TryParseBoolean(AToken, Result) then
    Exit;
  if TryParseNumber(AToken, Result) then
    Exit;
  if TryParseDateTime(AToken, ScalarKind, CanonicalText) then
  begin
    Result := TGocciaTOMLNode.CreateScalar(
      FTree.NewString(AToken), ScalarKind, CanonicalText);
    Exit;
  end;
  if TryParseTimeOnly(AToken, CanonicalText) then
  begin
    Result := TGocciaTOMLNode.CreateScalar(
      FTree.NewString(AToken), tskTimeLocal, CanonicalText);
    Exit;
  end;
  if TryParseDate(AToken, DateRec) then
  begin
    Result := TGocciaTOMLNode.CreateScalar(
      FTree.NewString(AToken), tskDateLocal, AToken);
    Exit;
  end;

  RaiseParseError('Invalid TOML value: ' + AToken);
end;

end.
