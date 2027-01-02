unit Goccia.ValueCopy;
{ A copy of a value as text, for what cannot hold the engine's own values: another engine (a nested sandbox run's
  result, Goccia.Sandbox) and a host in another language (Goccia.CLI.HostDevice, whose other side is the npm package's
  value-copy.ts). Its forms, one for each value:

    u undefined   n null   t true   f false
    d<16 hex digits>         a number's bits
    i<length>:<decimal>      a BigInt
    s<length>:<text>         a string, by its UTF-16 code units
    D<16 hex digits>         a Date, by its time's bits
    b<bytes>:<units>         a Uint8Array: two bytes in a code unit, the first one low, the last unit padded with 0
    e0:<name><message>       an error, both as strings (s)
    a<count>:<elements>      an array
    o<count>:<key><value>... an object's own enumerable string keys (s) and their values

  Each engine and host gets values of its own: what two properties shared is there twice. A form can be much shorter
  than what it is read into (an empty Uint8Array has three characters), so a copy's size counts the forms' characters
  and, for each value, what it costs its reader beside them (VALUE_COST and the others). }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$MINFPCONSTPREC 64}
{$POINTERMATH ON}

interface

uses
  Goccia.Core;

type
  PValueWriter = ^TValueWriter;
  { text that grows at its end }
  TValueWriter = record
  private
    FText: UnicodeString;
    FLength: Integer;
    FMost: Integer;
    { what the values cost beside their characters }
    FCosts: Int64;
    { the values since the run's limits were last looked at }
    FUnpolled: Integer;
    FRefusal: UnicodeString;
    procedure Reserve(ACount: Integer);
    function Spend(ACount: Int64): Boolean;
    function PutUnits(AUnits: PWideChar; ACount: Integer): Boolean;
    function PutBits(AForm: WideChar; const ABits: Double): Boolean;
    function PutCount(AForm: WideChar; ACount: Int64): Boolean;
    function PutString(AString: PStr): Boolean;
    function PutBytes(ABytes: PByte; ACount: Integer): Boolean;
    function PutError(AValue: TValue): Boolean;
    function PutArray(AValue: TValue; ADepth, APath: Integer): Boolean;
    function PutObject(AValue: TValue; ADepth, APath: Integer): Boolean;
    function PutValue(AValue: TValue; ADepth, APath: Integer): Boolean;
  public
    { an empty text for a copy of a size of at most AMost (0: no limit but a string's own); past it a RangeError. What
      cannot be copied, a function, a symbol, an object of another kind, a cycle or what is nested past MAX_COPY_DEPTH,
      is a TypeError, "a function" and ARefusal say, or without ARefusal undefined in the copy }
    procedure Start(AMost: Int64; const ARefusal: UnicodeString = '');
    { sets AMost again }
    procedure Limit(AMost: Int64);
    { AText as it is, no value's form }
    procedure PutText(const AText: UnicodeString);
    { a string's form }
    procedure PutStringText(const AText: UnicodeString);
    { AValue's form. False with an exception pending: what a getter threw, a refusal above, the run's limit, or a
      RangeError where the native stack is too low for the value's levels }
    function Put(AValue: TValue): Boolean;
    { the head of an array's form, whose ACount elements the caller puts next }
    function PutArrayHead(ACount: Integer): Boolean;
    function Text: UnicodeString;
    { the copy's }
    function Size: Int64;
  end;

  { reads such a text from its start }
  TValueReader = record
  private
    FText: UnicodeString;
    FAt: Integer;
    FUnpolled: Integer;
    function Bits: Double;
    function GetString(out AValue: TValue): Boolean;
    function GetArray(out AValue: TValue): Boolean;
    function GetObject(out AValue: TValue): Boolean;
    function GetError(out AValue: TValue): Boolean;
    function GetBytes(out AValue: TValue): Boolean;
    function GetBigInt(out AValue: TValue): Boolean;
  public
    procedure Start(const AText: UnicodeString);
    function AtEnd: Boolean;
    { the next code unit, #0 at the end }
    function Next: WideChar;
    { the digits up to the next ':', which goes with them }
    function Count: Integer;
    { a string's form }
    function GetText: UnicodeString;
    { the next value, made in the thread's current engine. False with an exception pending: the engine's memory limit,
      or a spent limit }
    function Get(out AValue: TValue): Boolean;
  end;

const
  { A copy made or read at this depth fits the smallest call stack of a host's, V8's 984 KB }
  MAX_COPY_DEPTH = 1000;

implementation

uses
  SysUtils,

  Goccia.BigIntV,
  Goccia.Date,
  Goccia.ObjModel,
  Goccia.Promise,
  Goccia.Typed,
  Goccia.TypedArrays,
  Goccia.VM;

const
  okPromise = 20;   { Goccia.Promise's }
  okDate = 18;      { Goccia.Date's }
  HEX_DIGITS = 16;
  { the values between two looks at the run's limits }
  POLL_VALUES = 1024;
  FIRST_CAPACITY = 256;
  { in characters, near the bytes the npm package's reader needs; value-copy.ts has them too }
  VALUE_COST = 8;
  OBJECT_COST = 64;
  { an error, whose reader gives it a stack, and a Uint8Array with its buffer }
  LARGE_OBJECT_COST = 256;

{ ---- writing ---- }

procedure TValueWriter.Start(AMost: Int64; const ARefusal: UnicodeString);
begin
  FRefusal := ARefusal;
  FText := '';
  FLength := 0;
  FCosts := 0;
  FUnpolled := 0;
  Limit(AMost);
end;

procedure TValueWriter.Limit(AMost: Int64);
begin
  if (AMost <= 0) or (AMost > MAX_STRING_LENGTH) then
    FMost := MAX_STRING_LENGTH
  else
    FMost := AMost;
end;

function TValueWriter.Text: UnicodeString;
begin
  Result := Copy(FText, 1, FLength);
end;

function TValueWriter.Size: Int64;
begin
  Result := FLength + FCosts;
end;

{ False, with the RangeError pending, where ACount more is too much }
function TValueWriter.Spend(ACount: Int64): Boolean;
begin
  Result := (Size + ACount <= FMost) or
    ThrowError('RangeError', 'A copy of the value is larger than ' + UnicodeString(IntToStr(FMost)) + ' characters');
end;

{ room for ACount more code units }
procedure TValueWriter.Reserve(ACount: Integer);
var
  Capacity: Int64;
begin
  if Int64(FLength) + ACount <= Length(FText) then
    Exit;
  Capacity := Int64(Length(FText)) * 2;
  if Capacity < FIRST_CAPACITY then
    Capacity := FIRST_CAPACITY;
  if Capacity < Int64(FLength) + ACount then
    Capacity := Int64(FLength) + ACount;
  SetLength(FText, Capacity);
end;

procedure TValueWriter.PutText(const AText: UnicodeString);
begin
  if AText = '' then
    Exit;
  Reserve(Length(AText));
  Move(AText[1], FText[FLength + 1], Length(AText) * SizeOf(WideChar));
  Inc(FLength, Length(AText));
end;

procedure TValueWriter.PutStringText(const AText: UnicodeString);
begin
  PutText('s' + UnicodeString(IntToStr(Length(AText))) + ':' + AText);
end;

function TValueWriter.PutUnits(AUnits: PWideChar; ACount: Integer): Boolean;
begin
  if not Spend(ACount) then
    Exit(False);
  if ACount > 0 then
  begin
    Reserve(ACount);
    Move(AUnits^, FText[FLength + 1], ACount * SizeOf(WideChar));
    Inc(FLength, ACount);
  end;
  Result := True;
end;

function TValueWriter.PutBits(AForm: WideChar; const ABits: Double): Boolean;
var
  Form: UnicodeString;
  Bits: QWord;
begin
  Move(ABits, Bits, SizeOf(Bits));
  Form := AForm + UnicodeString(IntToHex(Bits, HEX_DIGITS));
  Result := PutUnits(PWideChar(Form), Length(Form));
end;

function TValueWriter.PutCount(AForm: WideChar; ACount: Int64): Boolean;
var
  Form: UnicodeString;
begin
  Form := AForm + UnicodeString(IntToStr(ACount)) + ':';
  Result := PutUnits(PWideChar(Form), Length(Form));
end;

function TValueWriter.PutArrayHead(ACount: Integer): Boolean;
begin
  Result := PutCount('a', ACount);
end;

{ AString is not looked at once anything allocates in the engine's heap, which nothing here does }
function TValueWriter.PutString(AString: PStr): Boolean;
begin
  Result := PutCount('s', AString^.Len) and PutUnits(StrChars(AString), AString^.Len);
end;

function TValueWriter.PutBytes(ABytes: PByte; ACount: Integer): Boolean;
var
  Units: Integer;
begin
  Units := (Int64(ACount) + 1) div 2;
  Inc(FCosts, LARGE_OBJECT_COST);
  if not PutCount('b', ACount) then
    Exit(False);
  if not Spend(Units) then
    Exit(False);
  if Units > 0 then
  begin
    Reserve(Units);
    FText[FLength + Units] := #0;
    Move(ABytes^, FText[FLength + 1], ACount);
    Inc(FLength, Units);
  end;
  Result := True;
end;

{ its name and message, as an engine reports it: read without running script }
function TValueWriter.PutError(AValue: TValue): Boolean;
var
  Name, Message, OfHost, OfHostMessage: UnicodeString;
  HasName, HasMessage: Boolean;
begin
  HasName := StringDataProperty(AValue, AtomOf('name'), Name);
  HasMessage := StringDataProperty(AValue, AtomOf('message'), Message);
  if not (HasName and HasMessage) and ErrorHeader(AValue, OfHost, OfHostMessage) then
  begin
    if not HasName then
      Name := OfHost;
    if not HasMessage then
      Message := OfHostMessage;
  end;
  if Name = '' then
    Name := 'Error';
  Inc(FCosts, LARGE_OBJECT_COST);
  Result := PutCount('e', 0) and PutCount('s', Length(Name)) and PutUnits(PWideChar(Name), Length(Name)) and
    PutCount('s', Length(Message)) and PutUnits(PWideChar(Message), Length(Message));
end;

{ what a refusal calls AValue, whose kind has no form; '' for one that has }
function UncopiedKind(AValue: TValue): UnicodeString;
begin
  if not IsObject(AValue) then
    Exit('a symbol');
  if IsCallable(AValue) then
    Exit('a function');
  case ObjOf(AValue)^.OKind of
    okPlain:
      { a BigInt's wrapper, and what the web platform's preludes make (a URL, a Blob, a WeakMap) }
      if IsBigInt(ObjOf(AValue)^.Aux1) or HasBuiltinSlot(ObjOf(AValue)) then
        Result := 'an object of a built-in class'
      else
        Result := '';
    okArguments, okArgumentsOrd, okModuleNS:
      Result := '';
    okPromise:
      Result := 'a promise';
    okMap:
      Result := 'a Map';
    okSet:
      Result := 'a Set';
    okRegExp:
      Result := 'a RegExp';
    okProxy:
      Result := 'a Proxy';
  else
    Result := 'an object of a built-in class';
  end;
end;

function TValueWriter.PutArray(AValue: TValue; ADepth, APath: Integer): Boolean;
var
  Index, Count, Base: Integer;
  Element: TValue;
begin
  Base := TempTop;
  PushRoot(AValue);
  {$IFDEF GOCCIA_HIDDEN_CALL_STACK}Inc(NativeDepth, NATIVE_DEPTH_LEVEL);{$ENDIF}
  try
    if not Spend(ArrayLength(ObjOf(AValue))) then
      Exit(False);
    Count := ArrayLength(ObjOf(AValue));
    if not PutCount('a', Count) then
      Exit(False);
    for Index := 0 to Count - 1 do
      if not GetElemV(RootAt(Base), MkInt(Index), Element) or not PutValue(Element, ADepth + 1, APath) then
        Exit(False);
    Result := True;
  finally
    {$IFDEF GOCCIA_HIDDEN_CALL_STACK}Dec(NativeDepth, NATIVE_DEPTH_LEVEL);{$ENDIF}
    PopRoots(TempTop - Base);
  end;
end;

function TValueWriter.PutObject(AValue: TValue; ADepth, APath: Integer): Boolean;
var
  Index, Count, Base: Integer;
  Keys, Value: TValue;
begin
  Base := TempTop;
  PushRoot(AValue);
  {$IFDEF GOCCIA_HIDDEN_CALL_STACK}Inc(NativeDepth, NATIVE_DEPTH_LEVEL);{$ENDIF}
  try
    if not EnumerableOwn(AValue, ENUMERATE_KEYS, Keys) then
      Exit(False);
    PushRoot(Keys);
    Count := ArrayLen(ObjOf(Keys));
    if not PutCount('o', Count) then
      Exit(False);
    { the keys' }
    Inc(FCosts, Int64(Count) * VALUE_COST);
    for Index := 0 to Count - 1 do
      if not PutString(StrOf(ObjOf(RootAt(Base + 1))^.Elements^.Data[Index])) or
        not GetElemV(RootAt(Base), ObjOf(RootAt(Base + 1))^.Elements^.Data[Index], Value) or
        not PutValue(Value, ADepth + 1, APath) then
        Exit(False);
    Result := True;
  finally
    {$IFDEF GOCCIA_HIDDEN_CALL_STACK}Dec(NativeDepth, NATIVE_DEPTH_LEVEL);{$ENDIF}
    PopRoots(TempTop - Base);
  end;
end;

{ APath: where the roots of the objects around AValue start }
function TValueWriter.PutValue(AValue: TValue; ADepth, APath: Integer): Boolean;
var
  Refused: UnicodeString;
  Bytes: PByte;
  Count: Int64;
  Decimal: TValue;
  Index: Integer;
begin
  Inc(FCosts, VALUE_COST);
  Inc(FUnpolled);
  if FUnpolled >= POLL_VALUES then
  begin
    FUnpolled := 0;
    PushRoot(AValue);
    Result := PollDeadlineLimits;
    AValue := RootAt(TempTop - 1);
    PopRoots(1);
    if not Result then
      Exit;
  end;
  if (AValue = VUndefined) or (AValue = VHole) then
    Exit(PutUnits('u', 1));
  if AValue = VNull then
    Exit(PutUnits('n', 1));
  if AValue = VTrue then
    Exit(PutUnits('t', 1));
  if AValue = VFalse then
    Exit(PutUnits('f', 1));
  if IsNumber(AValue) then
    Exit(PutBits('d', NumOf(AValue)));
  if IsString(AValue) then
    Exit(PutString(StrOf(AValue)));
  if IsBigInt(AValue) then
    Exit(ToStringV(AValue, Decimal) and PutCount('i', StrOf(Decimal)^.Len) and
      PutUnits(StrChars(StrOf(Decimal)), StrOf(Decimal)^.Len));
  Refused := '';
  if IsObject(AValue) and not IsCallable(AValue) then
  begin
    Inc(FCosts, OBJECT_COST);
    case ObjOf(AValue)^.OKind of
      okDate:
        Exit(PutBits('D', NumOf(ObjOf(AValue)^.Aux1)));
      okError:
        Exit(PutError(AValue));
    end;
    if ReadBytesOf(AValue, Bytes, Count) = brRead then
      Exit(Spend(Count div 2) and PutBytes(Bytes, Count));
    for Index := APath to TempTop - 1 do
      if RootAt(Index) = AValue then
        Refused := 'a cycle';
    if (Refused = '') and (ADepth > MAX_COPY_DEPTH) then
      Refused := 'a value nested too deeply';
    if (Refused = '') and (ObjOf(AValue)^.OKind <> okArray) then
      Refused := UncopiedKind(AValue);
    { the value has a copy, and this is no place to make it: never undefined in its stead }
    if (Refused = '') and NativeStackLow then
      Exit(ThrowError('RangeError', 'Maximum call stack size exceeded'));
    if (Refused = '') and (ObjOf(AValue)^.OKind = okArray) then
      Exit(PutArray(AValue, ADepth, APath));
  end
  else
    Refused := UncopiedKind(AValue);
  if Refused = '' then
    Exit(PutObject(AValue, ADepth, APath));
  if FRefusal <> '' then
    Exit(ThrowTypeError(Refused + ' ' + FRefusal));
  Result := PutUnits('u', 1);
end;

function TValueWriter.Put(AValue: TValue): Boolean;
var
  Settled: TValue;
begin
  { where a promise has no form, what it was fulfilled with stands for it }
  if (FRefusal = '') and IsPromiseValue(AValue) and (PromiseStatus(AValue, Settled) = 1) then
    AValue := Settled;
  Result := PutValue(AValue, 0, TempTop);
end;

{ ---- reading ---- }

procedure TValueReader.Start(const AText: UnicodeString);
begin
  FText := AText;
  FAt := 1;
  FUnpolled := 0;
end;

function TValueReader.AtEnd: Boolean;
begin
  Result := FAt > Length(FText);
end;

function TValueReader.Next: WideChar;
begin
  if AtEnd then
    Exit(#0);
  Result := FText[FAt];
  Inc(FAt);
end;

function TValueReader.Count: Integer;
var
  Colon: Integer;
begin
  Colon := FAt;
  while (Colon <= Length(FText)) and (FText[Colon] <> ':') do
    Inc(Colon);
  Result := StrToIntDef(string(Copy(FText, FAt, Colon - FAt)), 0);
  FAt := Colon + 1;
end;

function TValueReader.GetText: UnicodeString;
var
  Units: Integer;
begin
  Next;
  Units := Count;
  Result := Copy(FText, FAt, Units);
  Inc(FAt, Units);
end;

function TValueReader.Bits: Double;
var
  Read: QWord;
begin
  Read := StrToQWord('$' + string(Copy(FText, FAt, HEX_DIGITS)));
  Inc(FAt, HEX_DIGITS);
  Move(Read, Result, SizeOf(Result));
end;

function TValueReader.GetString(out AValue: TValue): Boolean;
var
  Units: Integer;
begin
  Units := Count;
  Result := StrFromWideCharsChecked(PWideChar(FText) + FAt - 1, Units, AValue);
  Inc(FAt, Units);
end;

function TValueReader.GetBigInt(out AValue: TValue): Boolean;
begin
  Result := GetString(AValue);
  if not Result then
    Exit;
  PushRoot(AValue);
  Result := ToBigIntV(RootAt(TempTop - 1), AValue);
  PopRoots(1);
end;

function TValueReader.GetBytes(out AValue: TValue): Boolean;
var
  Bytes: TBytes;
begin
  SetLength(Bytes, Count);
  if Length(Bytes) > 0 then
    Move(FText[FAt], Bytes[0], Length(Bytes));
  Inc(FAt, (Length(Bytes) + 1) div 2);
  Result := NewUint8Array(Bytes, AValue);
end;

function TValueReader.GetError(out AValue: TValue): Boolean;
var
  Name, Message: UnicodeString;
  Proto, Text: TValue;
begin
  Count;
  Name := GetText;
  Message := GetText;
  { which collects, so before the prototype is read }
  if not ReserveErrorText(Length(Message), 0, Length(Name)) then
    Exit(False);
  Proto := ErrorProtoOfKind(Name);
  AValue := MakeError(Proto, Message);
  if (Proto = ErrorProto) and (Name <> 'Error') then
  begin
    PushRoot(AValue);
    Result := StrFromUnicodeChecked(Name, Text);
    if Result then
      DefineOwn(RootAt(TempTop - 1), AtomOf('name'), Text, pfHidden);
    AValue := RootAt(TempTop - 1);
    PopRoots(1);
    Exit;
  end;
  Result := True;
end;

function TValueReader.GetArray(out AValue: TValue): Boolean;
var
  Index, Items, Base: Integer;
  Element: TValue;
begin
  Items := Count;
  Base := TempTop;
  PushRoot(MkPtr(NewArray(0, 0)));
  try
    if not EnsureElementsCapChecked(ObjOf(RootAt(Base)), Items) then
      Exit(False);
    for Index := 0 to Items - 1 do
    begin
      if not Get(Element) then
        Exit(False);
      ArrayPush(ObjOf(RootAt(Base)), Element);
    end;
    AValue := RootAt(Base);
    Result := True;
  finally
    PopRoots(TempTop - Base);
  end;
end;

function TValueReader.GetObject(out AValue: TValue): Boolean;
var
  Index, Items, Base: Integer;
  Key: PStr;
  Value: TValue;
begin
  Items := Count;
  Base := TempTop;
  PushRoot(MkPtr(NewPlainObject(ObjectProto, 0)));
  try
    for Index := 0 to Items - 1 do
    begin
      if not AtomOfChecked(GetText, Key) or not Get(Value) then
        Exit(False);
      { an own property whatever its name, __proto__ included. Atoms neither move nor go }
      if not DefineOwnChecked(RootAt(Base), Key, Value, pfDefault) then Exit(False);
    end;
    AValue := RootAt(Base);
    Result := True;
  finally
    PopRoots(TempTop - Base);
  end;
end;

function TValueReader.Get(out AValue: TValue): Boolean;
begin
  AValue := VUndefined;
  Inc(FUnpolled);
  if FUnpolled >= POLL_VALUES then
  begin
    FUnpolled := 0;
    if not PollDeadlineLimits then
      Exit(False);
  end;
  Result := True;
  case Next of
    'n':
      AValue := VNull;
    't':
      AValue := VTrue;
    'f':
      AValue := VFalse;
    'd':
      AValue := MkNumber(Bits);
    'i':
      Result := GetBigInt(AValue);
    's':
      Result := GetString(AValue);
    'D':
      AValue := NewDate(Bits);
    'b':
      Result := GetBytes(AValue);
    'e':
      Result := GetError(AValue);
    'a':
      Result := GetArray(AValue);
    'o':
      Result := GetObject(AValue);
  end;
end;

end.
