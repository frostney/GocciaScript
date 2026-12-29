unit Goccia.Builtins.Testing.Snapshots;

{$I Goccia.inc}

interface

uses
  Classes,
  Generics.Collections;

type
  TGocciaSnapshotUpdateMode = (sumNone, sumNew, sumAll);

  TGocciaInlineSnapshotEdit = record
    SourcePath: string;
    Line: Integer;
    Column: Integer;
    SnapshotArgumentIndex: Integer;
    Snapshot: string;
  end;

  IGocciaSnapshotHost = interface
    ['{896A22E7-8111-4AA2-B6B6-9B1D37BE71D4}']
    function HasPersistentSource: Boolean;
    function ReadSnapshotFile(out AContent: string): Boolean;
    procedure WriteSnapshotFile(const AContent: string);
    procedure DeleteSnapshotFile;
    { keeps one edit for each place in a source: the same text again adds nothing, and another text raises }
    procedure QueueInlineSnapshot(const AEdit: TGocciaInlineSnapshotEdit);
    procedure FlushInlineSnapshots;
  end;

  { In-memory host adapter for embedders and focused tests. }
  TGocciaMemorySnapshotHost = class(TInterfacedObject, IGocciaSnapshotHost)
  private
    FHasPersistentSource: Boolean;
    FSnapshotContent: string;
    FSnapshotExists: Boolean;
    FInlineEdits: array of TGocciaInlineSnapshotEdit;
    FFlushed: Boolean;
  public
    constructor Create(const AHasPersistentSource: Boolean = True);

    function HasPersistentSource: Boolean;
    function ReadSnapshotFile(out AContent: string): Boolean;
    procedure WriteSnapshotFile(const AContent: string);
    procedure DeleteSnapshotFile;
    procedure QueueInlineSnapshot(const AEdit: TGocciaInlineSnapshotEdit);
    procedure FlushInlineSnapshots;

    function InlineEditCount: Integer;
    function InlineEdit(const AIndex: Integer): TGocciaInlineSnapshotEdit;
    property SnapshotContent: string read FSnapshotContent;
    property SnapshotExists: Boolean read FSnapshotExists;
    property Flushed: Boolean read FFlushed;
  end;

  { asked before the state keeps ABytes more until Finish; raises when there is no room for them }
  TGocciaSnapshotHold = procedure(const ABytes: Int64);

  TGocciaSnapshotState = class
  private
    FHost: IGocciaSnapshotHost;
    FUpdateMode: TGocciaSnapshotUpdateMode;
    FSnapshots: TDictionary<string, string>;
    FUncheckedKeys: TDictionary<string, Boolean>;
    FCounters: TDictionary<string, Integer>;
    { the inline snapshots held for, by their places: the host keeps one edit for each }
    FInlineHeld: TDictionary<string, Boolean>;
    FSnapshotFileExists: Boolean;
    FDirty: Boolean;
    { the names whose counter had no room, each by a byte of its hash: the next snapshot of one, or of a name that
      shares the byte, has no number that is known }
    FUncounted: set of Byte;

    procedure LoadSnapshotFile;
    procedure Hold(const ALength: Int64);
    function ResolveKey(const ATestName, AHint: string; out AKey, AFailureMessage: string): Boolean;
    procedure MarkChecked(const AKey: string);
    function Reconcile(const AKey, AReceived, AExpected: string;
      const AHasSnapshot: Boolean; out AFailureMessage: string): Boolean;
    function SerializeSnapshotFile: string;
  public
    OnHold: TGocciaSnapshotHold;
    constructor Create(const AHost: IGocciaSnapshotHost;
      const AUpdateMode: TGocciaSnapshotUpdateMode);
    destructor Destroy; override;

    function MatchExternal(const ATestName, AHint, AReceived: string;
      out AFailureMessage: string): Boolean;
    function MatchInline(const ATestName, AHint, AReceived,
      AInlineSnapshot: string; const AHasInlineSnapshot: Boolean;
      const ASourcePath: string;
      const ALine, AColumn,
      ASnapshotArgumentIndex: Integer; out AFailureMessage: string): Boolean;
    procedure CheckKey(const ATestName, AHint: string;
      const AKeepExternal: Boolean);
    procedure PreserveTestSnapshots(const ATestName: string);
    procedure Finish(const AErrors: TStrings;
      const AProcessUnchecked: Boolean = True);
  end;

function AddSnapshotLineBreaks(const AValue: string): string;
function RemoveSnapshotLineBreaks(const AValue: string): string;
function EscapeSnapshotTemplateString(const AValue: string): string;

implementation

uses
  Generics.Defaults,
  SysUtils,

  Goccia.EngineFault,
  Goccia.StringBuffer,
  Goccia.StringHash,
  Goccia.TextEncoding,
  Goccia.TextSemantics;

const
  SNAPSHOT_HEADER =
    '// Vitest Snapshot v1, https://vitest.dev/guide/snapshot.html';
  UNICODE_ESCAPE_HEX_DIGITS = 4;
  HEX_NIBBLE_BITS = 4;
  HEX_NIBBLE_SHIFT_SECOND = 4;
  HEX_NIBBLE_SHIFT_THIRD = 8;
  HEX_NIBBLE_SHIFT_TOP = 12;
  HEX_NIBBLE_MASK = $0F;
  HEX_LETTER_OFFSET = 10;
  UPPER_HEX_DIGITS: array[0..15] of WideChar = (
    '0', '1', '2', '3', '4', '5', '6', '7',
    '8', '9', 'A', 'B', 'C', 'D', 'E', 'F'
  );

function AddSnapshotLineBreaks(const AValue: string): string;
begin
  if Pos(#10, AValue) > 0 then
    Result := #10 + AValue + #10
  else
    Result := AValue;
end;

function NormalizeSnapshotNewlines(const AValue: string): string;
begin
  Result := StringReplace(AValue, #13#10, #10, [rfReplaceAll]);
  Result := StringReplace(Result, #13, #10, [rfReplaceAll]);
end;

function RemoveSnapshotLineBreaks(const AValue: string): string;
begin
  if (Length(AValue) > 2) and (AValue[1] = #10) and
     (AValue[Length(AValue)] = #10) then
    Result := Copy(AValue, 2, Length(AValue) - 2)
  else
    Result := AValue;
end;

procedure AppendUnicodeEscape(var ABuffer: TStringBuffer;
  const ACodeUnit: Cardinal);
begin
  ABuffer.Append('\u');
  ABuffer.AppendChar(
    UPPER_HEX_DIGITS[(ACodeUnit shr HEX_NIBBLE_SHIFT_TOP) and HEX_NIBBLE_MASK]);
  ABuffer.AppendChar(
    UPPER_HEX_DIGITS[(ACodeUnit shr HEX_NIBBLE_SHIFT_THIRD) and HEX_NIBBLE_MASK]);
  ABuffer.AppendChar(
    UPPER_HEX_DIGITS[(ACodeUnit shr HEX_NIBBLE_SHIFT_SECOND) and HEX_NIBBLE_MASK]);
  ABuffer.AppendChar(UPPER_HEX_DIGITS[ACodeUnit and HEX_NIBBLE_MASK]);
end;

function FormatWithEscapedSurrogates(const AValue: string;
  const AEscapeTemplate, AEscapeBackslashes: Boolean): string;
var
  Buffer: TStringBuffer;
  CodePoint: Cardinal;
  CodeUnitCount, I: Integer;
begin
  Buffer := TStringBuffer.Create(Length(AValue));
  I := 1;
  while I <= Length(AValue) do
  begin
    if TryReadCodePointAtAllowSurrogates(AValue, I, CodePoint,
         CodeUnitCount) and IsUnicodeSurrogateCodePoint(CodePoint) then
    begin
      AppendUnicodeEscape(Buffer, CodePoint);
      Inc(I, CodeUnitCount);
    end
    else if CodeUnitCount > 1 then
    begin
      Buffer.Append(Copy(AValue, I, CodeUnitCount));
      Inc(I, CodeUnitCount);
    end
    else
    begin
      if (AEscapeBackslashes and (AValue[I] = '\')) or
         (AEscapeTemplate and
          ((AValue[I] = '`') or
           ((AValue[I] = '$') and (I < Length(AValue)) and
            (AValue[I + 1] = '{')))) then
        Buffer.AppendChar('\');
      Buffer.AppendChar(AValue[I]);
      Inc(I);
    end;
  end;
  Result := Buffer.ToString;
end;

function EscapeLoneSurrogates(const AValue: string): string;
begin
  if IsWellFormedUTF16(AValue) then
    Exit(AValue);
  Result := FormatWithEscapedSurrogates(AValue, False, True);
end;

function EscapeSnapshotTemplateString(const AValue: string): string;
begin
  Result := FormatWithEscapedSurrogates(AValue, True, True);
end;

function TryHexDigitValue(const ACharacter: Char;
  out AValue: Cardinal): Boolean;
begin
  if (ACharacter >= '0') and (ACharacter <= '9') then
  begin
    AValue := Ord(ACharacter) - Ord('0');
    Exit(True);
  end;
  if (ACharacter >= 'A') and (ACharacter <= 'F') then
  begin
    AValue := Ord(ACharacter) - Ord('A') + HEX_LETTER_OFFSET;
    Exit(True);
  end;
  if (ACharacter >= 'a') and (ACharacter <= 'f') then
  begin
    AValue := Ord(ACharacter) - Ord('a') + HEX_LETTER_OFFSET;
    Exit(True);
  end;
  AValue := 0;
  Result := False;
end;

function TryReadFourHexDigits(const AContent: string; const AStart: Integer;
  out ACodeUnit: Cardinal): Boolean;
var
  Digit, Value: Cardinal;
  Offset: Integer;
begin
  ACodeUnit := 0;
  if AStart + UNICODE_ESCAPE_HEX_DIGITS - 1 > Length(AContent) then
    Exit(False);
  Value := 0;
  for Offset := 0 to UNICODE_ESCAPE_HEX_DIGITS - 1 do
  begin
    if not TryHexDigitValue(AContent[AStart + Offset], Digit) then
      Exit(False);
    Value := (Value shl HEX_NIBBLE_BITS) or Digit;
  end;
  ACodeUnit := Value;
  Result := True;
end;

function TryReadBracedUnicodeEscape(const AContent: string;
  const AStart: Integer; out ACodePoint: Cardinal;
  out AEndIndex: Integer): Boolean;
var
  Digit, Value: Cardinal;
  Index: Integer;
begin
  ACodePoint := 0;
  AEndIndex := AStart;
  if (AStart > Length(AContent)) or (AContent[AStart] <> '{') then
    Exit(False);
  Index := AStart + 1;
  if (Index > Length(AContent)) or (AContent[Index] = '}') then
    Exit(False);
  Value := 0;
  while (Index <= Length(AContent)) and (AContent[Index] <> '}') do
  begin
    if not TryHexDigitValue(AContent[Index], Digit) then
      Exit(False);
    if Value > (MAX_UNICODE_CODE_POINT shr HEX_NIBBLE_BITS) then
      Exit(False);
    Value := (Value shl HEX_NIBBLE_BITS) or Digit;
    if Value > MAX_UNICODE_CODE_POINT then
      Exit(False);
    Inc(Index);
  end;
  if (Index > Length(AContent)) or (AContent[Index] <> '}') then
    Exit(False);
  ACodePoint := Value;
  AEndIndex := Index;
  Result := True;
end;

function ReadBacktickString(const AContent: string; var AIndex: Integer;
  out AValue: string): Boolean;
var
  BracedEnd: Integer;
  Buffer: TStringBuffer;
  CodePoint: Cardinal;
  Escaped: Boolean;
begin
  Result := False;
  AValue := '';
  if (AIndex > Length(AContent)) or (AContent[AIndex] <> '`') then
    Exit;

  Inc(AIndex);
  Buffer := TStringBuffer.Create;
  Escaped := False;
  while AIndex <= Length(AContent) do
  begin
    if Escaped then
    begin
      if AContent[AIndex] = 'u' then
      begin
        if TryReadFourHexDigits(AContent, AIndex + 1, CodePoint) then
        begin
          Buffer.AppendChar(Char(CodePoint));
          Inc(AIndex, UNICODE_ESCAPE_HEX_DIGITS);
        end
        else if TryReadBracedUnicodeEscape(AContent, AIndex + 1, CodePoint,
                  BracedEnd) then
        begin
          Buffer.Append(CodePointToUTF16(CodePoint));
          AIndex := BracedEnd;
        end
        else
          Buffer.AppendChar('u');
      end
      else
        Buffer.AppendChar(AContent[AIndex]);
      Escaped := False;
    end
    else if AContent[AIndex] = '\' then
      Escaped := True
    else if AContent[AIndex] = '`' then
    begin
      Inc(AIndex);
      AValue := Buffer.ToString;
      Exit(True);
    end
    else
      Buffer.AppendChar(AContent[AIndex]);
    Inc(AIndex);
  end;
end;

function FindNextSnapshotExport(const AContent: string;
  var AIndex: Integer): Boolean;
const
  EXPORT_PREFIX = 'exports[';
var
  Ignored: string;
  Quote: Char;
  Closed: Boolean;
begin
  while AIndex <= Length(AContent) do
  begin
    if (AIndex < Length(AContent)) and (AContent[AIndex] = '/') and
       (AContent[AIndex + 1] = '/') then
    begin
      Inc(AIndex, 2);
      while (AIndex <= Length(AContent)) and
            not (AContent[AIndex] in [#10, #13]) do
        Inc(AIndex);
      Continue;
    end;
    if (AIndex < Length(AContent)) and (AContent[AIndex] = '/') and
       (AContent[AIndex + 1] = '*') then
    begin
      Inc(AIndex, 2);
      Closed := False;
      while AIndex < Length(AContent) do
      begin
        if (AContent[AIndex] = '*') and
           (AContent[AIndex + 1] = '/') then
        begin
          Inc(AIndex, 2);
          Closed := True;
          Break;
        end;
        Inc(AIndex);
      end;
      if not Closed then
        raise Exception.Create('Invalid snapshot file: unterminated comment');
      Continue;
    end;
    if AContent[AIndex] in ['''', '"'] then
    begin
      Quote := AContent[AIndex];
      Inc(AIndex);
      Closed := False;
      while AIndex <= Length(AContent) do
        if AContent[AIndex] = '\' then
          Inc(AIndex, 2)
        else if AContent[AIndex] = Quote then
        begin
          Inc(AIndex);
          Closed := True;
          Break;
        end
        else
          Inc(AIndex);
      if not Closed then
        raise Exception.Create('Invalid snapshot file: unterminated string');
      Continue;
    end;
    if AContent[AIndex] = '`' then
    begin
      if not ReadBacktickString(AContent, AIndex, Ignored) then
        raise Exception.Create(
          'Invalid snapshot file: unterminated template literal');
      Continue;
    end;
    if Copy(AContent, AIndex, Length(EXPORT_PREFIX)) = EXPORT_PREFIX then
    begin
      Inc(AIndex, Length(EXPORT_PREFIX));
      Exit(True);
    end;
    Inc(AIndex);
  end;
  Result := False;
end;

function NaturalSortCode(const ACharacter: Char): Integer; {$IFDEF FPC}inline;{$ENDIF}
var
  CharacterCode: Integer;
begin
  CharacterCode := Ord(ACharacter);
  if (CharacterCode < 45) or (CharacterCode > 127) then
    Exit(CharacterCode);
  if CharacterCode < 46 then
    Exit(65); // -
  if CharacterCode < 48 then
    Exit(CharacterCode - 1);
  if CharacterCode < 58 then
    Exit(CharacterCode + 18); // 0-9
  if CharacterCode < 65 then
    Exit(CharacterCode - 11);
  if CharacterCode < 91 then
    Exit(CharacterCode + 11); // A-Z
  if CharacterCode < 97 then
    Exit(CharacterCode - 37);
  if CharacterCode < 123 then
    Exit(CharacterCode + 5); // a-z
  Result := CharacterCode - 63;
end;

function NaturalCompareText(
  {$IFDEF GOCCIA_FPC_CONSTREF_COMPARERS}constref{$ELSE}const{$ENDIF} ALeft, ARight: string): Integer;
var
  LeftIndex, RightIndex: Integer;
  LeftStart, RightStart, LeftSignificant, RightSignificant: Integer;
  LeftDigits, RightDigits: Integer;
  LeftCode, RightCode: Integer;
  LeftChar, RightChar: Char;
begin
  LeftIndex := 1;
  RightIndex := 1;
  while (LeftIndex <= Length(ALeft)) and (RightIndex <= Length(ARight)) do
  begin
    LeftChar := ALeft[LeftIndex];
    RightChar := ARight[RightIndex];
    if (LeftChar in ['0'..'9']) and (RightChar in ['0'..'9']) then
    begin
      LeftStart := LeftIndex;
      RightStart := RightIndex;
      while (LeftIndex <= Length(ALeft)) and
            (ALeft[LeftIndex] in ['0'..'9']) do
        Inc(LeftIndex);
      while (RightIndex <= Length(ARight)) and
            (ARight[RightIndex] in ['0'..'9']) do
        Inc(RightIndex);
      LeftSignificant := LeftStart;
      while (LeftSignificant < LeftIndex) and
            (ALeft[LeftSignificant] = '0') do
        Inc(LeftSignificant);
      RightSignificant := RightStart;
      while (RightSignificant < RightIndex) and
            (ARight[RightSignificant] = '0') do
        Inc(RightSignificant);
      LeftDigits := LeftIndex - LeftSignificant;
      RightDigits := RightIndex - RightSignificant;
      if LeftDigits < RightDigits then
        Exit(-1);
      if LeftDigits > RightDigits then
        Exit(1);
      while (LeftSignificant < LeftIndex) and
            (RightSignificant < RightIndex) do
      begin
        if ALeft[LeftSignificant] < ARight[RightSignificant] then
          Exit(-1);
        if ALeft[LeftSignificant] > ARight[RightSignificant] then
          Exit(1);
        Inc(LeftSignificant);
        Inc(RightSignificant);
      end;
      if (LeftIndex - LeftStart) < (RightIndex - RightStart) then
        Exit(-1);
      if (LeftIndex - LeftStart) > (RightIndex - RightStart) then
        Exit(1);
      Continue;
    end;

    LeftCode := NaturalSortCode(LeftChar);
    RightCode := NaturalSortCode(RightChar);
    if LeftCode < RightCode then
      Exit(-1);
    if LeftCode > RightCode then
      Exit(1);
    Inc(LeftIndex);
    Inc(RightIndex);
  end;

  Result := Length(ALeft) - Length(ARight);
end;

{ TGocciaMemorySnapshotHost }

constructor TGocciaMemorySnapshotHost.Create(
  const AHasPersistentSource: Boolean);
begin
  inherited Create;
  FHasPersistentSource := AHasPersistentSource;
  FSnapshotContent := '';
  FSnapshotExists := False;
  FFlushed := False;
end;

function TGocciaMemorySnapshotHost.HasPersistentSource: Boolean;
begin
  Result := FHasPersistentSource;
end;

function TGocciaMemorySnapshotHost.ReadSnapshotFile(
  out AContent: string): Boolean;
begin
  AContent := FSnapshotContent;
  Result := FSnapshotExists;
end;

procedure TGocciaMemorySnapshotHost.WriteSnapshotFile(
  const AContent: string);
begin
  FSnapshotContent := AContent;
  FSnapshotExists := True;
end;

procedure TGocciaMemorySnapshotHost.DeleteSnapshotFile;
begin
  FSnapshotContent := '';
  FSnapshotExists := False;
end;

procedure TGocciaMemorySnapshotHost.QueueInlineSnapshot(
  const AEdit: TGocciaInlineSnapshotEdit);
var
  Existing: TGocciaInlineSnapshotEdit;
  Index: Integer;
begin
  for Existing in FInlineEdits do
    if (Existing.SourcePath = AEdit.SourcePath) and
       (Existing.Line = AEdit.Line) and (Existing.Column = AEdit.Column) then
    begin
      if Existing.Snapshot <> AEdit.Snapshot then
        raise Exception.CreateFmt(
          'Conflicting inline snapshots at %s:%d:%d',
          [AEdit.SourcePath, AEdit.Line, AEdit.Column]);
      Exit;
    end;
  Index := Length(FInlineEdits);
  SetLength(FInlineEdits, Index + 1);
  FInlineEdits[Index] := AEdit;
end;

procedure TGocciaMemorySnapshotHost.FlushInlineSnapshots;
begin
  FFlushed := True;
end;

function TGocciaMemorySnapshotHost.InlineEditCount: Integer;
begin
  Result := Length(FInlineEdits);
end;

function TGocciaMemorySnapshotHost.InlineEdit(
  const AIndex: Integer): TGocciaInlineSnapshotEdit;
begin
  Result := FInlineEdits[AIndex];
end;

{ TGocciaSnapshotState }

constructor TGocciaSnapshotState.Create(const AHost: IGocciaSnapshotHost;
  const AUpdateMode: TGocciaSnapshotUpdateMode);
begin
  inherited Create;
  if not Assigned(AHost) then
    raise Exception.Create('Snapshot state requires a host adapter');
  FHost := AHost;
  FUpdateMode := AUpdateMode;
  FSnapshots := TDictionary<string, string>.Create;
  FUncheckedKeys := TDictionary<string, Boolean>.Create;
  FCounters := TDictionary<string, Integer>.Create;
  FInlineHeld := TDictionary<string, Boolean>.Create;
  LoadSnapshotFile;
end;

destructor TGocciaSnapshotState.Destroy;
begin
  FInlineHeld.Free;
  FCounters.Free;
  FUncheckedKeys.Free;
  FSnapshots.Free;
  FHost := nil;
  inherited;
end;

procedure TGocciaSnapshotState.LoadSnapshotFile;
var
  Content, Key, Value: string;
  Index: Integer;
begin
  FSnapshotFileExists := FHost.ReadSnapshotFile(Content);
  if not FSnapshotFileExists then
    Exit;
  try
    Index := 1;
    while Index <= Length(Content) do
    begin
      if not FindNextSnapshotExport(Content, Index) then
        Break;
      if not ReadBacktickString(Content, Index, Key) then
        raise Exception.Create('Invalid snapshot file: expected snapshot key');
      Key := NormalizeSnapshotNewlines(Key);
      while (Index <= Length(Content)) and (Content[Index] <> '=') do
        Inc(Index);
      if Index > Length(Content) then
        raise Exception.Create('Invalid snapshot file: expected "="');
      Inc(Index);
      while (Index <= Length(Content)) and
            (Content[Index] in [' ', #9, #10, #13]) do
        Inc(Index);
      if not ReadBacktickString(Content, Index, Value) then
        raise Exception.Create(
          'Invalid snapshot file: expected snapshot value');
      Value := NormalizeSnapshotNewlines(Value);
      FSnapshots.AddOrSetValue(Key, Value);
      FUncheckedKeys.AddOrSetValue(Key, True);
    end;
  except
    on E: Exception do
    begin
      if IsEngineFault(E) then
        raise;
      FSnapshots.Clear;
      FUncheckedKeys.Clear;
    end;
  end;
end;

{ False: the name's counter had no room before, so AKey's number is not known }
function TGocciaSnapshotState.ResolveKey(const ATestName,
  AHint: string; out AKey, AFailureMessage: string): Boolean;
var
  BaseKey: string;
  Count: Integer;
  HashByte: Byte;
begin
  AFailureMessage := '';
  if AHint <> '' then
    BaseKey := ATestName + ' > ' + AHint
  else
    BaseKey := ATestName;

  if not FCounters.TryGetValue(BaseKey, Count) then
  begin
    HashByte := HashUTF16Units(PWideChar(BaseKey), Length(BaseKey)) and $FF;
    if HashByte in FUncounted then
    begin
      AKey := '';
      AFailureMessage := 'Snapshot `' + EscapeLoneSurrogates(BaseKey) +
        '` has no number: there was no memory to count an earlier one';
      Exit(False);
    end;
    try
      Hold(Length(BaseKey));
    except
      Include(FUncounted, HashByte);
      raise;
    end;
    Count := 0;
  end;
  Inc(Count);
  FCounters.AddOrSetValue(BaseKey, Count);
  AKey := BaseKey + ' ' + IntToStr(Count);
  Result := True;
end;

procedure TGocciaSnapshotState.MarkChecked(const AKey: string);
begin
  FUncheckedKeys.Remove(AKey);
end;

{ A snapshot matcher that ends before it compares (Vitest's markAsChecked, or
  a serializer that throws in its SnapshotState.match) still counts the key
  and marks it checked. AKeepExternal leaves an external snapshot stored under
  the key unchecked, as an inline matcher does. }
procedure TGocciaSnapshotState.CheckKey(const ATestName, AHint: string;
  const AKeepExternal: Boolean);
var
  Failure, Key: string;
begin
  if not ResolveKey(ATestName, AHint, Key, Failure) then
    Exit;
  if not (AKeepExternal and FSnapshots.ContainsKey(Key)) then
    MarkChecked(Key);
end;

procedure TGocciaSnapshotState.PreserveTestSnapshots(
  const ATestName: string);
var
  Key, Suffix: string;
begin
  for Key in FUncheckedKeys.Keys.ToArray do
    if Copy(Key, 1, Length(ATestName)) = ATestName then
    begin
      Suffix := Copy(Key, Length(ATestName) + 1, MaxInt);
      if ((Length(Suffix) > 1) and (Suffix[1] = ' ') and
          (Suffix[2] in ['0'..'9'])) or
         (Copy(Suffix, 1, 3) = ' > ') then
        MarkChecked(Key);
    end;
end;

function TGocciaSnapshotState.Reconcile(const AKey, AReceived,
  AExpected: string; const AHasSnapshot: Boolean;
  out AFailureMessage: string): Boolean;
var
  ExpectedText, ReceivedText: string;
  Matches: Boolean;
begin
  AFailureMessage := '';
  Matches := AHasSnapshot and (Trim(AExpected) = Trim(AReceived));
  if Matches then
    Exit(True);

  if (AHasSnapshot and (FUpdateMode = sumAll)) or
     ((not AHasSnapshot) and (FUpdateMode in [sumNew, sumAll])) then
    Exit(True);

  if AHasSnapshot then
  begin
    ExpectedText := RemoveSnapshotLineBreaks(AExpected);
    ReceivedText := RemoveSnapshotLineBreaks(AReceived);
    if (not IsWellFormedUTF16(ExpectedText)) or
       (not IsWellFormedUTF16(ReceivedText)) then
    begin
      ExpectedText := FormatWithEscapedSurrogates(ExpectedText, False, True);
      ReceivedText := FormatWithEscapedSurrogates(ReceivedText, False, True);
    end;
    AFailureMessage := 'Snapshot `' + EscapeLoneSurrogates(AKey) +
      '` mismatched' + sLineBreak +
      'Expected: ' + ExpectedText + sLineBreak +
      'Received: ' + ReceivedText;
  end
  else
    AFailureMessage := 'Snapshot `' + EscapeLoneSurrogates(AKey) +
      '` is missing';
  Result := False;
end;

{ a record with ALength characters of text }
procedure TGocciaSnapshotState.Hold(const ALength: Int64);
const
  RECORD_BYTES = 128;
begin
  if Assigned(OnHold) then
    OnHold(ALength * SizeOf(Char) + RECORD_BYTES);
end;

function TGocciaSnapshotState.MatchExternal(const ATestName, AHint,
  AReceived: string; out AFailureMessage: string): Boolean;
var
  Key, Expected: string;
  HasSnapshot: Boolean;
begin
  if not FHost.HasPersistentSource then
  begin
    AFailureMessage := 'External snapshots cannot be used from stdin';
    Exit(False);
  end;
  if not ResolveKey(ATestName, AHint, Key, AFailureMessage) then
    Exit(False);
  MarkChecked(Key);
  HasSnapshot := FSnapshots.TryGetValue(Key, Expected);
  Result := Reconcile(Key, AReceived, Expected, HasSnapshot,
    AFailureMessage);
  if not Result then
    Exit;

  { in one step: a refusal holds nothing. One from the file has its key already }
  if HasSnapshot then
    Hold(Length(AReceived))
  else
    Hold(Int64(Length(Key)) + Length(AReceived));
  if (not HasSnapshot) or
     ((FUpdateMode = sumAll) and (Trim(Expected) <> Trim(AReceived))) then
  begin
    FSnapshots.AddOrSetValue(Key, AReceived);
    FDirty := True;
  end
  else
    { Refresh escaping when another snapshot makes the file dirty. }
    FSnapshots.AddOrSetValue(Key, AReceived);
end;

function TGocciaSnapshotState.MatchInline(const ATestName, AHint,
  AReceived, AInlineSnapshot: string; const AHasInlineSnapshot: Boolean;
  const ASourcePath: string;
  const ALine, AColumn,
  ASnapshotArgumentIndex: Integer; out AFailureMessage: string): Boolean;
var
  Edit: TGocciaInlineSnapshotEdit;
  Key, Place: string;
begin
  if not ResolveKey(ATestName, AHint, Key, AFailureMessage) then
    Exit(False);
  { An inline assertion supersedes an old external snapshot with the same key. }
  if not FSnapshots.ContainsKey(Key) then
    MarkChecked(Key);

  Result := Reconcile(Key, AReceived, AInlineSnapshot,
    AHasInlineSnapshot, AFailureMessage);
  if not Result then
    Exit;

  if AHasInlineSnapshot and
     ((FUpdateMode <> sumAll) or
      (Trim(AInlineSnapshot) = Trim(AReceived))) then
    Exit;

  if not FHost.HasPersistentSource then
  begin
    AFailureMessage :=
      'Inline snapshots cannot be created or updated from stdin';
    Exit(False);
  end;

  Edit.SourcePath := ASourcePath;
  Edit.Line := ALine;
  Edit.Column := AColumn;
  Edit.SnapshotArgumentIndex := ASnapshotArgumentIndex;
  Edit.Snapshot := AReceived;
  Place := Format('%s:%d:%d', [ASourcePath, ALine, AColumn]);
  if not FInlineHeld.ContainsKey(Place) then
  begin
    Hold(2 * Int64(Length(Place)) + Length(AReceived));
    FInlineHeld.Add(Place, True);
  end;
  FHost.QueueInlineSnapshot(Edit);
end;

function TGocciaSnapshotState.SerializeSnapshotFile: string;
var
  I: Integer;
  Key: string;
  Keys: TList<string>;
begin
  Keys := TList<string>.Create;
  try
    for Key in FSnapshots.Keys do
      Keys.Add(Key);
    Keys.Sort(TComparer<string>.Construct(NaturalCompareText));

    Result := SNAPSHOT_HEADER + #10#10;
    for I := 0 to Keys.Count - 1 do
    begin
      if I > 0 then
        Result := Result + #10#10;
      Key := Keys[I];
      Result := Result + 'exports[`' + EscapeSnapshotTemplateString(Key) +
        '`] = `' + EscapeSnapshotTemplateString(FSnapshots[Key]) + '`;';
    end;
    Result := Result + #10;
  finally
    Keys.Free;
  end;
end;

procedure TGocciaSnapshotState.Finish(const AErrors: TStrings;
  const AProcessUnchecked: Boolean);
var
  Key: string;
  UncheckedKeys: TArray<string>;
begin
  UncheckedKeys := FUncheckedKeys.Keys.ToArray;
  { an unchecked key may be of a snapshot that was not counted }
  if AProcessUnchecked and (FUncounted = []) and (Length(UncheckedKeys) > 0) then
  begin
    if FUpdateMode = sumAll then
    begin
      for Key in UncheckedKeys do
        FSnapshots.Remove(Key);
      FDirty := True;
    end
    else if FUpdateMode = sumNone then
      for Key in UncheckedKeys do
        AErrors.Add('Obsolete snapshot: ' + EscapeLoneSurrogates(Key));
  end;

  if (FUpdateMode = sumAll) and FSnapshotFileExists and
     (FSnapshots.Count = 0) then
    FHost.DeleteSnapshotFile
  else if FDirty then
  begin
    FHost.WriteSnapshotFile(SerializeSnapshotFile);
  end;
  FHost.FlushInlineSnapshots;
end;

end.
