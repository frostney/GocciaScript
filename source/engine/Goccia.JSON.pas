unit Goccia.JSON;
{ 25.5 The JSON object: JSON.parse (25.5.1, with the JSON.parse source text access proposal's reviver context),
  JSON.stringify (25.5.2), JSON.rawJSON and JSON.isRawJSON (the same proposal).

  parse reads the JSON grammar (ECMA-404) straight from the source text. With a callable reviver it also keeps a
  parse record per value (its source span, and the records of its elements or entries), the values themselves in
  a rooted array since the collector moves them. stringify appends to one growable buffer; a property whose
  value serializes to undefined is cut back off it. }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$MINFPCONSTPREC 64}
{$POINTERMATH ON}

interface

uses
  Goccia.Core;

procedure InitJSON;
{ 25.5.2 JSON.stringify(V), whatever a script has put in its place: a string, or undefined for what JSON leaves out }
function JSONStringify(V: TValue; var Res: TValue): Boolean;

implementation

uses
  SysUtils, Math, Goccia.NumericText, Goccia.VM, Goccia.ObjModel, Goccia.BigIntV, Goccia.ThreadCleanupRegistry,
  Goccia.ThreadState;

const
  okRawJSON = 28;   { 25.5.3 an object with [[IsRawJSON]]: frozen, null prototype, its rawJSON property }
  {$IFDEF GOCCIA_HIDDEN_CALL_STACK}
  { a host whose call stack the program cannot see (HostPlatform.inc) has only the host's: with V8's default
    984 KB for WebAssembly, JSON.stringify of arrays nested 2,500 deep overflowed it, 2,000 did not }
  MAX_DEPTH = 1000;
  { what a level counts in Goccia.Core's NativeDepth: getters, toJSON and revivers can call JSON's functions again,
    each with levels of its own }
  LEVEL_DEPTH = 4;
  {$ELSE}
  MAX_DEPTH = 10000;
  {$ENDIF}
  { parse polls the run's limits as stringify does (one unit of an instruction limit per value), every
    JSON_POLL_VALUES values behind a countdown, so a small parse pays a compare (and one charge at its end when the
    run counts instructions) and a long one stops at a spent deadline, budget or host abort }
  JSON_POLL_VALUES = 1024;
  { the code units of one string's value, whitespace run or number's digits read between two polls, each poll one
    unit: a single long token stops too }
  JSON_POLL_CHARS = 4096;
  { the code units of a whitespace run read inline before the loop that polls takes over (JWs) }
  JSON_WS_INLINE = 32;
  { a number of at least this many code units is read by JNumberLong, which polls as it scans and hands
    StringToNumber a short text: its first JSON_MAX_SIGNIFICANT_DIGITS significant digits, a sticky '1' when a later
    digit is not zero, and the exponent. StringToNumber keeps 768 significant digits and a sticky digit (Goccia.NumericText),
    fewer than these, so its cut and its rounding decide the value, as they do for the whole text }
  JSON_LONG_NUMBER_CHARS = 1024;
  JSON_MAX_SIGNIFICANT_DIGITS = 800;
  { exponent clamp for a summarized long number: larger than any string length, safe in Int64 }
  JSON_EXPONENT_CLAMP = Int64(10000000000);

type
  TArgs = PValue;

function Arg(Args: TArgs; Argc, I: Integer): TValue; inline;
begin
  if I <= Argc then Result := Args[I] else Result := VUndefined;
end;

{ 7.3.23 EnumerableOwnProperties(O, key): the string keys, through a proxy's traps }
function EnumerableKeys(O: TValue; var Res: TValue): Boolean;
var Keys, KV: TValue; I, N: Integer; D: TPropDesc; Found: Boolean;
begin
  if ObjOf(O)^.OKind <> okProxy then
  begin
    Exit(OwnKeys(ObjOf(O), True, Res));
  end;
  PushRoot(O);
  if not OwnPropertyKeysV(O, Keys) then begin PopRoots(1); Exit(False); end;
  PushRoot(Keys);
  PushRoot(MkPtr(NewArray(0, 4)));
  N := ArrayLen(ObjOf(RootAt(TempTop - 2)));
  for I := 0 to N - 1 do
  begin
    if not PollInterrupt then begin PopRoots(3); Exit(False); end;
    KV := ObjOf(RootAt(TempTop - 2))^.Elements^.Data[I];
    if not IsString(KV) then Continue;
    if not GetOwnPropertyV(RootAt(TempTop - 3), Atomize(StrOf(KV)), D, Found) then begin PopRoots(3); Exit(False); end;
    if Found and D.Enumerable then
      ArrayPush(ObjOf(RootAt(TempTop - 1)), ObjOf(RootAt(TempTop - 2))^.Elements^.Data[I]);
  end;
  Res := RootAt(TempTop - 1);
  PopRoots(3);
  Result := True;
end;

{ 7.3.5 CreateDataProperty: False (no exception) when the object refuses }
function CreateDataProp(O: TValue; Key: PStr; V: TValue): Boolean;
var D: TPropDesc; Ok: Boolean;
begin
  DataDesc(D, V, True, True, True);
  Result := DefineOwnPropertyV(O, Key, D, Ok);
end;

{ O.[[Delete]](Key), its result ignored }
function DeleteProp(O: TValue; Key: PStr): Boolean;
var Ok: Boolean;
begin
  if ObjOf(O)^.OKind = okProxy then Exit(ProxyDelete(O, Key, Ok));
  DeleteIfConfigurable(ObjOf(O), Key);
  Result := True;
end;

{ ---------------- parse ---------------- }

type
  TJRec = class
    ValIdx: Integer;          { its value: the parser's rooted value array }
    SrcStart, SrcLen: Integer;
    IsObj: Boolean;
    Elements: array of TJRec;
    Keys: array of UnicodeString;
    Entries: array of TJRec;
    destructor Destroy; override;
  end;

  TJParser = record
    S: UnicodeString;
    P, N: Integer;            { P: the next character (1-based); N: the length }
    Recs: Boolean;            { keep parse records (a reviver will run) }
    RecVals: Integer;         { TempRoots index of the record value array }
    Depth: Integer;
    PollLeft: Integer;        { the values left before the next poll (JSON_POLL_VALUES at the start) }
  end;

destructor TJRec.Destroy;
var I: Integer;
begin
  for I := 0 to High(Elements) do Elements[I].Free;
  for I := 0 to High(Entries) do Entries[I].Free;
  inherited;
end;

function JErr(var J: TJParser; const What: UnicodeString): Boolean;
begin
  if J.P > J.N then Result := ThrowError('SyntaxError', 'Unexpected end of JSON input')
  else Result := ThrowError('SyntaxError', What + ' in JSON at position ' + UnicodeString(IntToStr(J.P - 1)));
end;

{ the rest of a run of white space that began at Start: read in pieces of JSON_POLL_CHARS code units counted from
  Start, with a poll (one unit) after each whole piece, so the loop over a piece carries no count }
function JWsSkip(var J: TJParser; Start: Integer): Boolean; noinline;
var Base, C, TextEnd, Stop: PWideChar; Whole: Boolean;
begin
  Base := PWideChar(J.S);
  C := Base + (J.P - 1);
  TextEnd := Base + J.N;
  Stop := Base + (Start - 1);
  while True do
  begin
    Stop := Stop + JSON_POLL_CHARS;
    Whole := Stop <= TextEnd;
    if not Whole then Stop := TextEnd;
    while (C < Stop) and ((C^ = ' ') or (C^ = #9) or (C^ = #10) or (C^ = #13)) do Inc(C);
    if (C < Stop) or not Whole then Break;
    J.P := C - Base + 1;
    if not PollInstructionUnits(1) then Exit(False);
  end;
  J.P := C - Base + 1;
  Result := True;
end;

{ white space between tokens. The first JSON_WS_INLINE code units of a run are read here, which covers the
  indentation of a formatted document; a longer run goes on in JWsSkip }
function JWs(var J: TJParser): Boolean; inline;
var Start: Integer;
begin
  Start := J.P;
  while (J.P <= J.N) and ((J.S[J.P] = ' ') or (J.S[J.P] = #9) or (J.S[J.P] = #10) or (J.S[J.P] = #13)) do
  begin
    Inc(J.P);
    if J.P - Start = JSON_WS_INLINE then Exit(JWsSkip(J, Start));
  end;
  Result := True;
end;

function HexDigit(C: WideChar): Integer; inline;
begin
  case C of
    '0'..'9': Result := Ord(C) - Ord('0');
    'a'..'f': Result := Ord(C) - Ord('a') + 10;
    'A'..'F': Result := Ord(C) - Ord('A') + 10;
  else Result := -1;
  end;
end;

{ the poll of a parse: the values read since the last one charged, the countdown reset }
function JPoll(var J: TJParser): Boolean; noinline;
begin
  J.PollLeft := JSON_POLL_VALUES;
  Result := PollInstructionUnits(JSON_POLL_VALUES);
end;

{ JSettle's charge, V (the parsed value) rooted across it }
function JSettleCharge(var J: TJParser; var V: TValue): Boolean; noinline;
begin
  PushRoot(V);
  Result := PollInstructionUnits(QWord(JSON_POLL_VALUES - J.PollLeft));
  V := RootAt(TempTop - 1);
  PopRoots(1);
  J.PollLeft := JSON_POLL_VALUES;
end;

{ the values read since the last poll charged once the parse has read them all. Only a count is owed: without one
  the deadline and an abort are seen at the next back edge or call, so a small parse pays a compare }
function JSettle(var J: TJParser; var V: TValue): Boolean; inline;
begin
  if (J.PollLeft = JSON_POLL_VALUES) or not InstrCountedNow then Exit(True);
  Result := JSettleCharge(J, V);
end;

{ a JSON string at J.P (the opening quote); False with a SyntaxError or a spent limit's abort pending }
function JString(var J: TJParser; var Res: UnicodeString): Boolean;
var Start, I, H, K, Code, Stop, PollLeft: Integer; C: WideChar; Buf: UnicodeString; BL: Integer;
begin
  Inc(J.P);
  Start := J.P;
  { no escape: one copy. The scan polls once per JSON_POLL_CHARS code units it passed, and the escaped path below
    goes on from the scan's count, so a string charges one unit per JSON_POLL_CHARS code units of its value
    however it is written }
  I := J.P;
  while True do
  begin
    Stop := I + JSON_POLL_CHARS;
    if Stop > J.N + 1 then Stop := J.N + 1;
    while (I < Stop) and (J.S[I] <> '"') and (J.S[I] <> '\') and (Ord(J.S[I]) >= $20) do Inc(I);
    if (I < Stop) or (I > J.N) then Break;
    if not PollInstructionUnits(1) then Exit(False);
  end;
  if (I <= J.N) and (J.S[I] = '"') then
  begin
    Res := Copy(J.S, Start, I - Start);
    J.P := I + 1;
    Exit(True);
  end;
  SetLength(Buf, J.N - Start + 1);
  BL := I - Start;
  if BL > 0 then Move(J.S[Start], Buf[1], BL * SizeOf(WideChar));
  J.P := I;
  PollLeft := JSON_POLL_CHARS - BL mod JSON_POLL_CHARS;
  while True do
  begin
    if J.P > J.N then Exit(JErr(J, 'Unterminated string'));
    C := J.S[J.P];
    if C = '"' then Break;
    if Ord(C) < $20 then Exit(JErr(J, 'Bad control character in string literal'));
    if C = '\' then
    begin
      Inc(J.P);
      if J.P > J.N then Exit(JErr(J, 'Bad escaped character'));
      case J.S[J.P] of
        '"': C := '"';
        '\': C := '\';
        '/': C := '/';
        'b': C := #8;
        'f': C := #12;
        'n': C := #10;
        'r': C := #13;
        't': C := #9;
        'u':
          begin
            Code := 0;
            for K := 1 to 4 do
            begin
              if J.P + K > J.N then begin J.P := J.N + 1; Exit(JErr(J, 'Bad Unicode escape')); end;
              H := HexDigit(J.S[J.P + K]);
              if H < 0 then begin J.P := J.P + K; Exit(JErr(J, 'Bad Unicode escape')); end;
              Code := Code * 16 + H;
            end;
            Inc(J.P, 4);
            C := WideChar(Code);
          end;
      else
        Exit(JErr(J, 'Bad escaped character'));
      end;
    end;
    Inc(BL);
    Buf[BL] := C;
    Inc(J.P);
    Dec(PollLeft);
    if PollLeft = 0 then
    begin
      PollLeft := JSON_POLL_CHARS;
      if not PollInstructionUnits(1) then Exit(False);
    end;
  end;
  Inc(J.P);
  SetLength(Buf, BL);
  Res := Buf;
  Result := True;
end;

{ converts a JSON number of at least JSON_LONG_NUMBER_CHARS code units from the components JNumberLong already scanned }
function JNumberLongValue(var J: TJParser; Neg: Boolean; IntStart, IntEnd, FracStart, FracEnd, FirstFracNonZero: Integer;
  HasSticky, HasExp, ExpNeg: Boolean; ExpVal: Int64; var Res: TValue): Boolean; noinline;
var
  IntLen, FracLen, SigLen, TakeFrac: Integer;
  SignedExp, DecimalExp, LeadingFracZeros: Int64;
  Compact: UnicodeString;
begin
  if HasExp then
  begin
    if ExpNeg then SignedExp := -ExpVal else SignedExp := ExpVal;
  end
  else SignedExp := 0;

  IntLen := IntEnd - IntStart;
  FracLen := FracEnd - FracStart;

  if J.S[IntStart] <> '0' then
  begin
    SigLen := IntLen;
    if SigLen > JSON_MAX_SIGNIFICANT_DIGITS then SigLen := JSON_MAX_SIGNIFICANT_DIGITS;
    TakeFrac := 0;
    if (SigLen < JSON_MAX_SIGNIFICANT_DIGITS) and (FracLen > 0) then
    begin
      TakeFrac := JSON_MAX_SIGNIFICANT_DIGITS - SigLen;
      if TakeFrac > FracLen then TakeFrac := FracLen;
    end;
    DecimalExp := Int64(IntLen) - Int64(SigLen + TakeFrac) + SignedExp;
    Compact := '';
    if Neg then Compact := '-';
    Compact := Compact + Copy(J.S, IntStart, SigLen);
    if TakeFrac > 0 then Compact := Compact + Copy(J.S, FracStart, TakeFrac);
    if HasSticky then
    begin
      Compact := Compact + '1';
      Dec(DecimalExp);
    end;
    Compact := Compact + 'e' + UnicodeString(IntToStr(DecimalExp));
    Res := MkNumber(StringToNumber(Compact));
    Exit(True);
  end;

  if FirstFracNonZero = 0 then
  begin
    if Neg then Res := MkDouble(-0.0) else Res := MkInt(0);
    Exit(True);
  end;
  LeadingFracZeros := FirstFracNonZero - FracStart;
  SigLen := FracEnd - FirstFracNonZero;
  if SigLen > JSON_MAX_SIGNIFICANT_DIGITS then SigLen := JSON_MAX_SIGNIFICANT_DIGITS;
  DecimalExp := -LeadingFracZeros - Int64(SigLen) + SignedExp;
  Compact := '';
  if Neg then Compact := '-';
  Compact := Compact + Copy(J.S, FirstFracNonZero, SigLen);
  if HasSticky then
  begin
    Compact := Compact + '1';
    Dec(DecimalExp);
  end;
  Compact := Compact + 'e' + UnicodeString(IntToStr(DecimalExp));
  Res := MkNumber(StringToNumber(Compact));
  Result := True;
end;

{ long JSON numbers (more than JSON_LONG_NUMBER_CHARS code units): rescans from IntStart, polling one unit per
  JSON_POLL_CHARS digits across integer, fraction and exponent, and converts from at most JSON_MAX_SIGNIFICANT_DIGITS
  significant digits plus a sticky digit }
function JNumberLong(var J: TJParser; Neg: Boolean; IntStart: Integer; var Res: TValue): Boolean; noinline;
var
  PollLeft, Stop, Before, IntEnd, FracStart, FracEnd, StickyStart, FirstFracNonZero, IntLen: Integer;
  HasSticky, HasExp, ExpNeg: Boolean;
  ExpVal: Int64;
begin
  J.P := IntStart;
  PollLeft := JSON_POLL_CHARS;
  HasSticky := False;
  if J.S[J.P] = '0' then
  begin
    Inc(J.P);
    Dec(PollLeft);
  end
  else
  begin
    StickyStart := IntStart + JSON_MAX_SIGNIFICANT_DIGITS;
    while True do
    begin
      Stop := J.P + PollLeft;
      if Stop > J.N + 1 then Stop := J.N + 1;
      Before := J.P;
      while (J.P < Stop) and (J.S[J.P] >= '0') and (J.S[J.P] <= '9') do
      begin
        if (not HasSticky) and (J.P >= StickyStart) and (J.S[J.P] <> '0') then HasSticky := True;
        Inc(J.P);
      end;
      Dec(PollLeft, J.P - Before);
      if PollLeft = 0 then
      begin
        PollLeft := JSON_POLL_CHARS;
        if not PollInstructionUnits(1) then Exit(False);
      end;
      if (J.P < Stop) or (J.P > J.N) then Break;
    end;
  end;
  IntEnd := J.P;
  IntLen := IntEnd - IntStart;

  FracStart := J.P;
  FracEnd := J.P;
  FirstFracNonZero := 0;
  if (J.P <= J.N) and (J.S[J.P] = '.') then
  begin
    Inc(J.P);
    if (J.P > J.N) or (J.S[J.P] < '0') or (J.S[J.P] > '9') then Exit(JErr(J, 'Unterminated fractional number'));
    FracStart := J.P;
    if J.S[IntStart] <> '0' then
    begin
      if IntLen >= JSON_MAX_SIGNIFICANT_DIGITS then StickyStart := FracStart
      else StickyStart := FracStart + (JSON_MAX_SIGNIFICANT_DIGITS - IntLen);
    end
    else StickyStart := J.N + 1;
    while True do
    begin
      Stop := J.P + PollLeft;
      if Stop > J.N + 1 then Stop := J.N + 1;
      Before := J.P;
      while (J.P < Stop) and (J.S[J.P] >= '0') and (J.S[J.P] <= '9') do
      begin
        if J.S[J.P] <> '0' then
        begin
          if (J.S[IntStart] = '0') and (FirstFracNonZero = 0) then
          begin
            FirstFracNonZero := J.P;
            StickyStart := FirstFracNonZero + JSON_MAX_SIGNIFICANT_DIGITS;
          end
          else if J.P >= StickyStart then HasSticky := True;
        end;
        Inc(J.P);
      end;
      Dec(PollLeft, J.P - Before);
      if PollLeft = 0 then
      begin
        PollLeft := JSON_POLL_CHARS;
        if not PollInstructionUnits(1) then Exit(False);
      end;
      if (J.P < Stop) or (J.P > J.N) then Break;
    end;
    FracEnd := J.P;
  end;

  HasExp := False;
  ExpNeg := False;
  ExpVal := 0;
  if (J.P <= J.N) and ((J.S[J.P] = 'e') or (J.S[J.P] = 'E')) then
  begin
    HasExp := True;
    Inc(J.P);
    if (J.P <= J.N) and ((J.S[J.P] = '+') or (J.S[J.P] = '-')) then
    begin
      ExpNeg := J.S[J.P] = '-';
      Inc(J.P);
    end;
    if (J.P > J.N) or (J.S[J.P] < '0') or (J.S[J.P] > '9') then Exit(JErr(J, 'Exponent part is missing a number'));
    while True do
    begin
      Stop := J.P + PollLeft;
      if Stop > J.N + 1 then Stop := J.N + 1;
      Before := J.P;
      while (J.P < Stop) and (J.S[J.P] >= '0') and (J.S[J.P] <= '9') do
      begin
        if ExpVal < JSON_EXPONENT_CLAMP then ExpVal := ExpVal * 10 + Ord(J.S[J.P]) - Ord('0');
        Inc(J.P);
      end;
      Dec(PollLeft, J.P - Before);
      if PollLeft = 0 then
      begin
        PollLeft := JSON_POLL_CHARS;
        if not PollInstructionUnits(1) then Exit(False);
      end;
      if (J.P < Stop) or (J.P > J.N) then Break;
    end;
  end;

  Result := JNumberLongValue(J, Neg, IntStart, IntEnd, FracStart, FracEnd, FirstFracNonZero, HasSticky, HasExp, ExpNeg,
    ExpVal, Res);
end;

function JNumber(var J: TJParser; var Res: TValue): Boolean;
var Start, IntStart, Limit, IntVal, Digits: Integer; Neg, Simple: Boolean;
begin
  Start := J.P;
  Limit := Start + JSON_LONG_NUMBER_CHARS;
  if Limit > J.N + 1 then Limit := J.N + 1;
  Neg := False;
  if J.S[J.P] = '-' then begin Neg := True; Inc(J.P); end;
  if J.P > J.N then Exit(JErr(J, 'No number after minus sign'));
  IntStart := J.P;
  IntVal := 0;
  Digits := 0;
  Simple := True;
  if J.S[J.P] = '0' then Inc(J.P)
  else if (J.S[J.P] >= '1') and (J.S[J.P] <= '9') then
    while (J.P < Limit) and (J.S[J.P] >= '0') and (J.S[J.P] <= '9') do
    begin
      if Digits < 9 then IntVal := IntVal * 10 + Ord(J.S[J.P]) - Ord('0');
      Inc(Digits);
      Inc(J.P);
    end
  else Exit(JErr(J, 'Unexpected token'));
  if J.P - Start >= JSON_LONG_NUMBER_CHARS then Exit(JNumberLong(J, Neg, IntStart, Res));
  if (J.P <= J.N) and (J.S[J.P] = '.') then
  begin
    Simple := False;
    Inc(J.P);
    if (J.P > J.N) or (J.S[J.P] < '0') or (J.S[J.P] > '9') then Exit(JErr(J, 'Unterminated fractional number'));
    while (J.P < Limit) and (J.S[J.P] >= '0') and (J.S[J.P] <= '9') do Inc(J.P);
    if J.P - Start >= JSON_LONG_NUMBER_CHARS then Exit(JNumberLong(J, Neg, IntStart, Res));
  end;
  if (J.P <= J.N) and ((J.S[J.P] = 'e') or (J.S[J.P] = 'E')) then
  begin
    Simple := False;
    Inc(J.P);
    if (J.P <= J.N) and ((J.S[J.P] = '+') or (J.S[J.P] = '-')) then Inc(J.P);
    if (J.P > J.N) or (J.S[J.P] < '0') or (J.S[J.P] > '9') then Exit(JErr(J, 'Exponent part is missing a number'));
    while (J.P < Limit) and (J.S[J.P] >= '0') and (J.S[J.P] <= '9') do Inc(J.P);
    if J.P - Start >= JSON_LONG_NUMBER_CHARS then Exit(JNumberLong(J, Neg, IntStart, Res));
  end;
  if Simple and (Digits <= 9) and not (Neg and (IntVal = 0)) then
  begin
    if Neg then Res := MkInt(-IntVal) else Res := MkInt(IntVal);
  end
  else Res := MkNumber(StringToNumber(Copy(J.S, Start, J.P - Start)));
  Result := True;
end;

function JLiteral(var J: TJParser; const Word: UnicodeString): Boolean;
var I: Integer;
begin
  for I := 1 to Length(Word) do
  begin
    if (J.P > J.N) or (J.S[J.P] <> Word[I]) then Exit(JErr(J, 'Unexpected token'));
    Inc(J.P);
  end;
  Result := True;
end;

function NewRec(var J: TJParser; Start: Integer; var V: TValue): TJRec;
begin
  Result := TJRec.Create;
  Result.SrcStart := Start;
  Result.SrcLen := J.P - Start;
  Result.ValIdx := ArrayLen(ObjOf(TempRoots[J.RecVals]));
  { ArrayPush can grow RecVals and collect, moving a young V; read the moved value back }
  ArrayPush(ObjOf(TempRoots[J.RecVals]), V);
  V := ObjOf(TempRoots[J.RecVals])^.Elements^.Data[Result.ValIdx];
end;

{ a JSON value at J.P (white space before it skipped); Rec its parse record when J.Recs }
function JValue(var J: TJParser; var Res: TValue; out Rec: TJRec): Boolean;
var Start: Integer; T: UnicodeString; V: TValue; K: PStr; Sub: TJRec; Elems, Ents: array of TJRec;
  Keys: array of UnicodeString; NE: Integer;
  procedure FreeSubs;
  var X: Integer;
  begin
    for X := 0 to NE - 1 do
      if Elems <> nil then Elems[X].Free else Ents[X].Free;
  end;
begin
  Rec := nil;
  { each value one unit, charged at every JSON_POLL_VALUESth (a countdown: see StringToBigIntV in Goccia.VM) }
  Dec(J.PollLeft);
  if (J.PollLeft = 0) and not JPoll(J) then Exit(False);
  if not JWs(J) then Exit(False);
  if J.P > J.N then Exit(JErr(J, 'Unexpected end'));
  Start := J.P;
  case J.S[J.P] of
    '{':
      begin
        if (J.Depth >= MAX_DEPTH) or NativeStackLow then Exit(ThrowError('RangeError', 'Maximum call stack size exceeded'));
        Inc(J.Depth);
        {$IFDEF GOCCIA_HIDDEN_CALL_STACK}Inc(NativeDepth, LEVEL_DEPTH);{$ENDIF}
        Inc(J.P);
        PushRoot(MkPtr(NewPlainObject(ObjectProto, 4)));
        NE := 0;
        Elems := nil;
        if not JWs(J) then begin PopRoots(1); Exit(False); end;
        if (J.P <= J.N) and (J.S[J.P] = '}') then Inc(J.P)
        else
          while True do
          begin
            if not JWs(J) then begin FreeSubs; PopRoots(1); Exit(False); end;
            if (J.P > J.N) or (J.S[J.P] <> '"') then begin FreeSubs; PopRoots(1); Exit(JErr(J, 'Expected property name')); end;
            if not JString(J, T) then begin FreeSubs; PopRoots(1); Exit(False); end;
            if not JWs(J) then begin FreeSubs; PopRoots(1); Exit(False); end;
            if (J.P > J.N) or (J.S[J.P] <> ':') then begin FreeSubs; PopRoots(1); Exit(JErr(J, 'Expected '':'' after property name')); end;
            Inc(J.P);
            if not JValue(J, V, Sub) then begin FreeSubs; PopRoots(1); Exit(False); end;
            if not AtomOfChecked(T, K) then begin Sub.Free; FreeSubs; PopRoots(1); Exit(False); end;
            { 25.5.1.1: CreateDataProperty, the later of two equal names winning (__proto__ is an own property) }
            DefineOwn(RootAt(TempTop - 1), K, V, pfDefault);
            if J.Recs then
            begin
              SetLength(Ents, NE + 1); SetLength(Keys, NE + 1);
              Ents[NE] := Sub; Keys[NE] := T;
              Inc(NE);
            end;
            if not JWs(J) then begin FreeSubs; PopRoots(1); Exit(False); end;
            if (J.P <= J.N) and (J.S[J.P] = ',') then begin Inc(J.P); Continue; end;
            if (J.P <= J.N) and (J.S[J.P] = '}') then begin Inc(J.P); Break; end;
            FreeSubs;
            PopRoots(1);
            Exit(JErr(J, 'Expected '','' or ''}'' after property value'));
          end;
        Res := RootAt(TempTop - 1);
        PopRoots(1);
        Dec(J.Depth);
        {$IFDEF GOCCIA_HIDDEN_CALL_STACK}Dec(NativeDepth, LEVEL_DEPTH);{$ENDIF}
        if J.Recs then
        begin
          Rec := NewRec(J, Start, Res);
          Rec.IsObj := True;
          Rec.Entries := Ents;
          Rec.Keys := Keys;
        end;
        Exit(True);
      end;
    '[':
      begin
        if (J.Depth >= MAX_DEPTH) or NativeStackLow then Exit(ThrowError('RangeError', 'Maximum call stack size exceeded'));
        Inc(J.Depth);
        {$IFDEF GOCCIA_HIDDEN_CALL_STACK}Inc(NativeDepth, LEVEL_DEPTH);{$ENDIF}
        Inc(J.P);
        PushRoot(MkPtr(NewArray(0, 4)));
        NE := 0;
        Ents := nil;
        if not JWs(J) then begin PopRoots(1); Exit(False); end;
        if (J.P <= J.N) and (J.S[J.P] = ']') then Inc(J.P)
        else
          while True do
          begin
            if not JValue(J, V, Sub) then begin FreeSubs; PopRoots(1); Exit(False); end;
            ArrayPush(ObjOf(RootAt(TempTop - 1)), V);
            if J.Recs then
            begin
              SetLength(Elems, NE + 1);
              Elems[NE] := Sub;
              Inc(NE);
            end;
            if not JWs(J) then begin FreeSubs; PopRoots(1); Exit(False); end;
            if (J.P <= J.N) and (J.S[J.P] = ',') then begin Inc(J.P); Continue; end;
            if (J.P <= J.N) and (J.S[J.P] = ']') then begin Inc(J.P); Break; end;
            FreeSubs;
            PopRoots(1);
            Exit(JErr(J, 'Expected '','' or '']'' after array element'));
          end;
        Res := RootAt(TempTop - 1);
        PopRoots(1);
        Dec(J.Depth);
        {$IFDEF GOCCIA_HIDDEN_CALL_STACK}Dec(NativeDepth, LEVEL_DEPTH);{$ENDIF}
        if J.Recs then
        begin
          Rec := NewRec(J, Start, Res);
          Rec.Elements := Elems;
        end;
        Exit(True);
      end;
    '"':
      begin
        if not JString(J, T) then Exit(False);
        if not StrFromUnicodeChecked(T, Res) then Exit(False);
      end;
    't': begin if not JLiteral(J, 'true') then Exit(False); Res := VTrue; end;
    'f': begin if not JLiteral(J, 'false') then Exit(False); Res := VFalse; end;
    'n': begin if not JLiteral(J, 'null') then Exit(False); Res := VNull; end;
    '-', '0'..'9': if not JNumber(J, Res) then Exit(False);
  else
    Exit(JErr(J, 'Unexpected token'));
  end;
  if J.Recs then Rec := NewRec(J, Start, Res);
  Result := True;
end;

threadvar
  JSrc: UnicodeString;   { the text a reviver's parse records point into }

{ the JSON.parse source text access proposal's InternalizeJSONProperty(holder, name, reviver, parseRecord) }
function Internalize(Holder: TValue; Name: PStr; Reviver: TValue; Rec: TJRec; RecVals, Depth: Integer;
  var Res: TValue): Boolean;
var Val, Ctx, NewEl: TValue; IsArr: Boolean; Len: Int64; I: Int64; KI: Integer; Keys: TValue; K: PStr; N, X: Integer;
  Elems, Ents: array of TJRec; EKeys: array of UnicodeString; Sub: TJRec; CA: array[0..2] of TValue;
  KS: UnicodeString;
begin
  PushRoot(Holder); PushRoot(Reviver);
  if not GetV(Holder, Name, Val) then begin PopRoots(2); Exit(False); end;
  PushRoot(Val);
  PushRoot(MkPtr(NewPlainObject(ObjectProto, 2)));   { the context }
  Elems := nil; Ents := nil; EKeys := nil;
  if (Rec <> nil) and SameValueV(ObjOf(TempRoots[RecVals])^.Elements^.Data[Rec.ValIdx], RootAt(TempTop - 2)) then
  begin
    if not IsObject(RootAt(TempTop - 2)) then
    begin
      { the value's source text, as long as the script's (a string's with its quotes): reserved }
      if not StrFromUnicodeChecked(Copy(JSrc, Rec.SrcStart, Rec.SrcLen), Val) then begin PopRoots(4); Exit(False); end;
      PushRoot(Val);
      DefineOwn(RootAt(TempTop - 2), AtomOf('source'), RootAt(TempTop - 1), pfDefault);
      PopRoots(1);
    end;
    Elems := Rec.Elements;
    Ents := Rec.Entries;
    EKeys := Rec.Keys;
  end;
  Val := RootAt(TempTop - 2);
  if IsObject(Val) then
  begin
    if (Depth >= MAX_DEPTH) or NativeStackLow then begin PopRoots(4); Exit(ThrowError('RangeError', 'Maximum call stack size exceeded')); end;
    {$IFDEF GOCCIA_HIDDEN_CALL_STACK}Inc(NativeDepth, LEVEL_DEPTH);{$ENDIF}
    if not IsArrayV(Val, IsArr) then begin PopRoots(4); Exit(False); end;
    if IsArr then
    begin
      if not LengthOfArrayLike(RootAt(TempTop - 2), Len) then begin PopRoots(4); Exit(False); end;
      I := 0;
      while I < Len do
      begin
        if not PollInterrupt then begin PopRoots(4); Exit(False); end;
        K := IntAtom(I);
        if I <= High(Elems) then Sub := Elems[I] else Sub := nil;
        if not Internalize(RootAt(TempTop - 2), K, RootAt(TempTop - 3), Sub, RecVals, Depth + 1, NewEl) then begin PopRoots(4); Exit(False); end;
        if NewEl = VUndefined then
        begin
          if not DeleteProp(RootAt(TempTop - 2), K) then begin PopRoots(4); Exit(False); end;
        end
        else if not CreateDataProp(RootAt(TempTop - 2), K, NewEl) then begin PopRoots(4); Exit(False); end;
        Inc(I);
      end;
    end
    else
    begin
      if not EnumerableKeys(RootAt(TempTop - 2), Keys) then begin PopRoots(4); Exit(False); end;
      PushRoot(Keys);
      N := ArrayLen(ObjOf(Keys));
      for KI := 0 to N - 1 do
      begin
        K := Atomize(StrOf(ObjOf(RootAt(TempTop - 1))^.Elements^.Data[KI]));
        Sub := nil;
        if EKeys <> nil then
        begin
          KS := StrToUnicode(K);
          for X := High(EKeys) downto 0 do
            if EKeys[X] = KS then begin Sub := Ents[X]; Break; end;
        end;
        if not Internalize(RootAt(TempTop - 3), K, RootAt(TempTop - 4), Sub, RecVals, Depth + 1, NewEl) then begin PopRoots(5); Exit(False); end;
        if NewEl = VUndefined then
        begin
          if not DeleteProp(RootAt(TempTop - 3), K) then begin PopRoots(5); Exit(False); end;
        end
        else if not CreateDataProp(RootAt(TempTop - 3), K, NewEl) then begin PopRoots(5); Exit(False); end;
      end;
      PopRoots(1);
    end;
    {$IFDEF GOCCIA_HIDDEN_CALL_STACK}Dec(NativeDepth, LEVEL_DEPTH);{$ENDIF}
  end;
  CA[0] := MkPtr(Name);
  CA[1] := RootAt(TempTop - 2);
  CA[2] := RootAt(TempTop - 1);
  Result := CallValue(RootAt(TempTop - 3), RootAt(TempTop - 4), @CA[0], 3, Res);
  PopRoots(4);
end;

{ copies SV (a string TValue) into S; for long strings, copies in chunks and polls the run's deadline or abort
  without charging extra instruction units, so a deadline that passes during the copy ends the parse there }
function JCopySource(SV: TValue; var S: UnicodeString): Boolean; noinline;
const
  JSON_COPY_CHUNK = 65536;
var
  Len, Off, Chunk: Integer;
begin
  Len := StrOf(SV)^.Len;
  if Len <= JSON_COPY_CHUNK then
  begin
    S := StrToUnicode(StrOf(SV));
    Exit(True);
  end;
  PushRoot(SV);
  SetLength(S, Len);
  Off := 0;
  while Off < Len do
  begin
    if (Off > 0) and not PollInstructionUnits(0) then
    begin
      S := '';
      PopRoots(1);
      Exit(False);
    end;
    Chunk := Len - Off;
    if Chunk > JSON_COPY_CHUNK then Chunk := JSON_COPY_CHUNK;
    Move(StrChars(StrOf(RootAt(TempTop - 1)))[Off], S[Off + 1], Chunk * SizeOf(WideChar));
    Inc(Off, Chunk);
  end;
  PopRoots(1);
  Result := True;
end;

{ 25.5.1 JSON.parse(text, reviver) }
function JSON_Parse(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var SV, V: TValue; J: TJParser; Rec: TJRec; Saved: UnicodeString;
  {$IFDEF GOCCIA_HIDDEN_CALL_STACK}Nesting: Integer;{$ENDIF}
begin
  if not ToStringV(Arg(Args, Argc, 1), SV) then Exit(False);
  PushRoot(Arg(Args, Argc, 2));
  if not JCopySource(SV, J.S) then begin PopRoots(1); Exit(False); end;
  J.P := 1;
  J.N := Length(J.S);
  J.Depth := 0;
  J.PollLeft := JSON_POLL_VALUES;
  J.Recs := IsCallable(RootAt(TempTop - 1));
  { the record array starts with room for four values: tests/built-ins/JSON/gc/parse-record-growth.js and
    scripts/engine/regress/json-parse-reviver-record-gc.js place a collection on its first growth, the fifth value }
  PushRoot(MkPtr(NewArray(0, 4)));
  J.RecVals := TempTop - 1;
  Rec := nil;
  {$IFDEF GOCCIA_HIDDEN_CALL_STACK}Nesting := NativeDepth;{$ENDIF}
  try
    if not JValue(J, V, Rec) then begin PopRoots(2); Exit(False); end;
    PushRoot(V);
    if not JWs(J) then begin PopRoots(3); Exit(False); end;
    if J.P <= J.N then begin PopRoots(3); Exit(JErr(J, 'Unexpected non-whitespace character after JSON')); end;
    V := RootAt(TempTop - 1);
    if not JSettle(J, V) then begin PopRoots(3); Exit(False); end;
    if not J.Recs then begin Res := V; PopRoots(3); Exit(True); end;
    { 25.5.1 step 11: the root's holder }
    PushRoot(MkPtr(NewPlainObject(ObjectProto, 2)));
    DefineOwn(RootAt(TempTop - 1), AtomOf(''), RootAt(TempTop - 2), pfDefault);
    Saved := JSrc;
    JSrc := J.S;
    try
      Result := Internalize(RootAt(TempTop - 1), AtomOf(''), RootAt(TempTop - 4), Rec, J.RecVals, 0, Res);
    finally
      JSrc := Saved;
    end;
    PopRoots(4);
  finally
    { a parse that fails leaves its levels counted }
    {$IFDEF GOCCIA_HIDDEN_CALL_STACK}NativeDepth := Nesting;{$ENDIF}
    Rec.Free;
  end;
end;

{ ---------------- stringify ---------------- }

type
  TJOut = record
    Buf: UnicodeString;
    Len: Integer;
    Replacer: Integer;        { TempRoots index of the replacer function, -1 none }
    Stack: Integer;           { TempRoots index of the array of objects being serialized }
    PropList: array of PStr;
    HasPropList: Boolean;
    Gap, Indent: UnicodeString;
    Depth: Integer;
    { Buf is outside the heap: the bytes of it charged against the memory limit (OutOk) }
    Charge: THeapExternalCharge;
    Charged: Int64;
  end;

procedure Put(var O: TJOut; const S: UnicodeString); inline;
var L: Integer;
begin
  L := Length(S);
  if L = 0 then Exit;
  if O.Len + L > Length(O.Buf) then SetLength(O.Buf, (O.Len + L) * 2 + 64);
  Move(S[1], O.Buf[O.Len + 1], L * SizeOf(WideChar));
  Inc(O.Len, L);
end;

procedure PutC(var O: TJOut; C: WideChar); inline;
begin
  if O.Len + 1 > Length(O.Buf) then SetLength(O.Buf, O.Len * 2 + 64);
  Inc(O.Len);
  O.Buf[O.Len] := C;
end;

const
  HexDig: array[0..15] of WideChar = ('0', '1', '2', '3', '4', '5', '6', '7', '8', '9', 'a', 'b', 'c', 'd', 'e', 'f');

procedure PutU(var O: TJOut; C: Integer);
begin
  PutC(O, '\'); PutC(O, 'u');
  PutC(O, HexDig[(C shr 12) and 15]); PutC(O, HexDig[(C shr 8) and 15]);
  PutC(O, HexDig[(C shr 4) and 15]); PutC(O, HexDig[C and 15]);
end;

const
  JSON_STRING_POLL_UNITS = 65536;

{ 25.5.2.3 QuoteJSONString: lone surrogates escaped; polls the deadline/abort limits every JSON_STRING_POLL_UNITS
  code units on long strings without charging instruction units }
function TryQuote(var O: TJOut; S: PWideChar; N: Integer): Boolean;
var I, Run, RunLimit, PollLeft: Integer; C: WideChar;
begin
  PutC(O, '"');
  I := 0;
  PollLeft := JSON_STRING_POLL_UNITS;
  while I < N do
  begin
    Run := I;
    RunLimit := I + PollLeft;
    if RunLimit > N then RunLimit := N;
    while (Run < RunLimit) and (Ord(S[Run]) >= $20) and (S[Run] <> '"') and (S[Run] <> '\') and
          ((Ord(S[Run]) < $D800) or (Ord(S[Run]) > $DFFF)) do Inc(Run);
    if Run > I then
    begin
      if O.Len + (Run - I) > Length(O.Buf) then SetLength(O.Buf, (O.Len + Run - I) * 2 + 64);
      Move(S[I], O.Buf[O.Len + 1], (Run - I) * SizeOf(WideChar));
      Inc(O.Len, Run - I);
      Dec(PollLeft, Run - I);
      I := Run;
      if I >= N then Break;
      if PollLeft <= 0 then
      begin
        PollLeft := JSON_STRING_POLL_UNITS;
        if not PollDeadlineLimits then Exit(False);
        Continue;
      end;
    end;
    C := S[I];
    case C of
      '"': begin PutC(O, '\'); PutC(O, '"'); end;
      '\': begin PutC(O, '\'); PutC(O, '\'); end;
      #8: begin PutC(O, '\'); PutC(O, 'b'); end;
      #9: begin PutC(O, '\'); PutC(O, 't'); end;
      #10: begin PutC(O, '\'); PutC(O, 'n'); end;
      #12: begin PutC(O, '\'); PutC(O, 'f'); end;
      #13: begin PutC(O, '\'); PutC(O, 'r'); end;
    else
      if Ord(C) < $20 then PutU(O, Ord(C))
      else if (Ord(C) <= $DBFF) and (I + 1 < N) and (Ord(S[I + 1]) >= $DC00) and (Ord(S[I + 1]) <= $DFFF) then
      begin
        PutC(O, C);
        PutC(O, S[I + 1]);
        Inc(I);
        Dec(PollLeft);
      end
      else PutU(O, Ord(C));   { a lone surrogate }
    end;
    Inc(I);
    Dec(PollLeft);
    if (PollLeft <= 0) and (I < N) then
    begin
      PollLeft := JSON_STRING_POLL_UNITS;
      if not PollDeadlineLimits then Exit(False);
    end;
  end;
  PutC(O, '"');
  Result := True;
end;

function TryQuoteStr(var O: TJOut; S: PStr): Boolean;
begin
  Result := TryQuote(O, StrChars(S), S^.Len);
end;

function SerializeProp(var O: TJOut; Key: PStr; Holder: TValue; var Skip: Boolean): Boolean; forward;
function SerializeValue(var O: TJOut; V: TValue; var Skip: Boolean): Boolean; forward;

{ before each element or member: the text so far within MAX_STRING_LENGTH, the buffer's growth since the last one
  charged against the memory limit (a UnicodeString outside the heap; after a collection when it does not fit: the
  serializers hold their values in roots here) and no limit spent (an array's length is the script's, up to
  2^53 - 1) }
{ the buffer's capacity charged against the memory limit up to Cap code units, after a collection when it does not
  fit (the callers hold their values in roots); False with the refusal, the text given up first }
function OutCharge(var O: TJOut; Cap: Int64): Boolean;
var Grown: Int64;
begin
  Grown := Cap * SizeOf(WideChar) - O.Charged;
  if Grown > 0 then
  begin
    if not O.Charge.TryGrow(Grown) then
    begin
      O.Buf := '';
      O.Len := 0;
      O.Charge.Clear;
      O.Charged := 0;
      Exit(ThrowMemoryLimit);
    end;
    Inc(O.Charged, Grown);
  end;
  Result := True;
end;

{ room for Extra more code units, charged before the buffer grows to hold them: a long string's escaped text, written
  in one go, does not grow the buffer past the limit before a check }
function OutReserve(var O: TJOut; Extra: Int64): Boolean;
var Cap: Int64;
begin
  if O.Len + Extra > MAX_STRING_LENGTH then Exit(ThrowError('RangeError', 'Invalid string length'));
  if O.Len + Extra <= Length(O.Buf) then Exit(True);
  Cap := Max(Int64(Length(O.Buf)) * 2, O.Len + Extra + 64);
  if Cap > MAX_STRING_LENGTH then Cap := O.Len + Extra;
  if not OutCharge(O, Cap) then Exit(False);
  SetLength(O.Buf, Cap);
  Result := True;
end;

{ the code units TryQuote writes for N code units at S }
function TryQuotedLength(S: PWideChar; N: Integer; out Len: Int64): Boolean;
var I, Stop: Integer; C: Word; Total: Int64;
begin
  Total := 2;
  I := 0;
  while I < N do
  begin
    Stop := N;
    if N - I > JSON_STRING_POLL_UNITS then Stop := I + JSON_STRING_POLL_UNITS;
    while I < Stop do
    begin
      C := Ord(S[I]);
      if (C = $22) or (C = $5C) or (C = 8) or (C = 9) or (C = 10) or (C = 12) or (C = 13) then Inc(Total, 2)
      else if C < $20 then Inc(Total, 6)
      else if (C < $D800) or (C > $DFFF) then Inc(Total)
      else if (C <= $DBFF) and (I + 1 < N) and (Ord(S[I + 1]) >= $DC00) and (Ord(S[I + 1]) <= $DFFF) then
      begin
        Inc(Total, 2);
        Inc(I);
      end
      else Inc(Total, 6);   { a lone surrogate }
      Inc(I);
    end;
    if (I < N) and not PollDeadlineLimits then Exit(False);
  end;
  Len := Total;
  Result := True;
end;

{ TryQuoteStr with its escaped text reserved first (OutReserve); S is read again from a root after the reservation,
  which can collect }
function QuoteChecked(var O: TJOut; S: PStr): Boolean;
var EscLen: Int64;
begin
  if not TryQuotedLength(StrChars(S), S^.Len, EscLen) then Exit(False);
  PushRoot(MkPtr(S));
  Result := OutReserve(O, EscLen);
  S := StrOf(RootAt(TempTop - 1));
  PopRoots(1);
  if Result then Result := TryQuoteStr(O, S);
end;

{ before each element or member: the text so far within MAX_STRING_LENGTH, the buffer's growth since the last one
  charged against the memory limit (a UnicodeString outside the heap; after a collection when it does not fit: the
  serializers hold their values in roots here) and no limit spent (an array's length is the script's, up to
  2^53 - 1) }
function OutOk(var O: TJOut): Boolean;
begin
  if O.Len > MAX_STRING_LENGTH then Exit(ThrowError('RangeError', 'Invalid string length'));
  Result := OutCharge(O, Length(O.Buf)) and PollInterrupt;
end;

function InStack(var O: TJOut; V: TValue): Boolean;
var A: PObj; I: Integer;
begin
  A := ObjOf(TempRoots[O.Stack]);
  for I := 0 to ArrayLen(A) - 1 do
    if A^.Elements^.Data[I] = V then Exit(True);
  Result := False;
end;

procedure NewLine(var O: TJOut); inline;
begin
  PutC(O, #10);
  Put(O, O.Indent);
end;

{ 25.5.2.6 SerializeJSONObject }
function SerializeObject(var O: TJOut; V: TValue): Boolean;
var Keys: TValue; I, N, Mark: Integer; Stepback: UnicodeString; Any, Skip: Boolean; K: PStr;
begin
  if InStack(O, V) then Exit(ThrowTypeError('Converting circular structure to JSON'));
  if (O.Depth >= MAX_DEPTH) or NativeStackLow then Exit(ThrowError('RangeError', 'Maximum call stack size exceeded'));
  Inc(O.Depth);
  {$IFDEF GOCCIA_HIDDEN_CALL_STACK}Inc(NativeDepth, LEVEL_DEPTH);{$ENDIF}
  PushRoot(V);
  ArrayPush(ObjOf(TempRoots[O.Stack]), V);
  Stepback := O.Indent;
  O.Indent := O.Indent + O.Gap;
  if O.HasPropList then begin Keys := VUndefined; N := Length(O.PropList); end
  else
  begin
    if not EnumerableKeys(RootAt(TempTop - 1), Keys) then begin PopRoots(1); Exit(False); end;
    N := ArrayLen(ObjOf(Keys));
  end;
  PushRoot(Keys);
  PutC(O, '{');
  Any := False;
  for I := 0 to N - 1 do
  begin
    if not OutOk(O) then begin PopRoots(2); Exit(False); end;
    if O.HasPropList then K := O.PropList[I]
    else K := Atomize(StrOf(ObjOf(RootAt(TempTop - 1))^.Elements^.Data[I]));
    Mark := O.Len;
    if Any then PutC(O, ',');
    if O.Gap <> '' then NewLine(O);
    if not QuoteChecked(O, K) then begin PopRoots(2); Exit(False); end;
    PutC(O, ':');
    if O.Gap <> '' then PutC(O, ' ');
    if not SerializeProp(O, K, RootAt(TempTop - 2), Skip) then begin PopRoots(2); Exit(False); end;
    if Skip then O.Len := Mark else Any := True;
  end;
  if Any and (O.Gap <> '') then
  begin
    PutC(O, #10);
    Put(O, Stepback);
  end;
  PutC(O, '}');
  O.Indent := Stepback;
  with ObjOf(TempRoots[O.Stack])^ do Dec(Elements^.Len);
  PopRoots(2);
  Dec(O.Depth);
  {$IFDEF GOCCIA_HIDDEN_CALL_STACK}Dec(NativeDepth, LEVEL_DEPTH);{$ENDIF}
  Result := True;
end;

{ an ordinary array's own element I, a primitive other than a BigInt (whose prototype may have toJSON): Get(A, I) is
  that value, with no key }
function OwnPrimitiveElement(A: TValue; I: Int64; var V: TValue): Boolean;
var P: PObj;
begin
  Result := False;
  if not IsObject(A) then Exit;
  P := ObjOf(A);
  if (P^.OKind <> okArray) or (P^.Elements = nil) or (I >= P^.Elements^.Len) then Exit;
  V := P^.Elements^.Data[I];
  Result := (V <> VHole) and not IsObject(V) and not IsBigInt(V);
end;

{ 25.5.2.7 SerializeJSONArray }
function SerializeArray(var O: TJOut; V: TValue): Boolean;
var Len, I: Int64; Stepback: UnicodeString; Skip: Boolean; E: TValue;
begin
  if InStack(O, V) then Exit(ThrowTypeError('Converting circular structure to JSON'));
  if (O.Depth >= MAX_DEPTH) or NativeStackLow then Exit(ThrowError('RangeError', 'Maximum call stack size exceeded'));
  Inc(O.Depth);
  {$IFDEF GOCCIA_HIDDEN_CALL_STACK}Inc(NativeDepth, LEVEL_DEPTH);{$ENDIF}
  PushRoot(V);
  ArrayPush(ObjOf(TempRoots[O.Stack]), V);
  Stepback := O.Indent;
  O.Indent := O.Indent + O.Gap;
  if not LengthOfArrayLike(RootAt(TempTop - 1), Len) then begin PopRoots(1); Exit(False); end;
  PutC(O, '[');
  I := 0;
  while I < Len do
  begin
    if not OutOk(O) then begin PopRoots(1); Exit(False); end;
    if I > 0 then PutC(O, ',');
    if O.Gap <> '' then NewLine(O);
    { an index no atom names and no object on the chain can have (a sparse array's hole): undefined, so null; and an
      element of an array's own that is a primitive, which has no toJSON: its value. Neither makes I's atom, which
      would live as long as the engine }
    if (O.Replacer < 0) and IdxAbsent(RootAt(TempTop - 1), I) then Put(O, 'null')
    else if (O.Replacer < 0) and OwnPrimitiveElement(RootAt(TempTop - 1), I, E) then
    begin
      if not SerializeValue(O, E, Skip) then begin PopRoots(1); Exit(False); end;
      if Skip then Put(O, 'null');
    end
    else
    begin
      if not SerializeProp(O, IntAtom(I), RootAt(TempTop - 1), Skip) then begin PopRoots(1); Exit(False); end;
      if Skip then Put(O, 'null');
    end;
    Inc(I);
  end;
  if (Len > 0) and (O.Gap <> '') then
  begin
    PutC(O, #10);
    Put(O, Stepback);
  end;
  PutC(O, ']');
  O.Indent := Stepback;
  with ObjOf(TempRoots[O.Stack])^ do Dec(Elements^.Len);
  PopRoots(1);
  Dec(O.Depth);
  {$IFDEF GOCCIA_HIDDEN_CALL_STACK}Dec(NativeDepth, LEVEL_DEPTH);{$ENDIF}
  Result := True;
end;

{ 25.5.2.2 SerializeJSONProperty(state, key, holder); Skip when it is undefined }
function SerializeProp(var O: TJOut; Key: PStr; Holder: TValue; var Skip: Boolean): Boolean;
var V, F: TValue; CA: array[0..1] of TValue;
begin
  Skip := False;
  PushRoot(Holder);
  if not GetV(Holder, Key, V) then begin PopRoots(1); Exit(False); end;
  if IsObject(V) or IsBigInt(V) then
  begin
    PushRoot(V);
    if not GetV(V, AtomOf('toJSON'), F) then begin PopRoots(2); Exit(False); end;
    if IsCallable(F) then
    begin
      CA[0] := MkPtr(Key);
      if not CallValue(F, RootAt(TempTop - 1), @CA[0], 1, V) then begin PopRoots(2); Exit(False); end;
    end
    else V := RootAt(TempTop - 1);
    PopRoots(1);
  end;
  if O.Replacer >= 0 then
  begin
    CA[0] := MkPtr(Key);
    CA[1] := V;
    if not CallValue(TempRoots[O.Replacer], RootAt(TempTop - 1), @CA[0], 2, V) then begin PopRoots(1); Exit(False); end;
  end;
  PopRoots(1);
  Result := SerializeValue(O, V, Skip);
end;

{ SerializeJSONProperty's steps from 4 on: V after toJSON and the replacer }
function SerializeValue(var O: TJOut; V: TValue; var Skip: Boolean): Boolean;
var S: TValue; D: Double; IsArr: Boolean; Ob: PObj;
begin
  Skip := False;
  if IsObject(V) then
  begin
    Ob := ObjOf(V);
    case Ob^.OKind of
      okNumber: begin if not ToNumberV(V, D) then Exit(False); V := MkNumber(D); end;
      okStringObj: begin if not ToStringV(V, S) then Exit(False); V := S; end;
      okBoolean: V := Ob^.Aux1;
      okRawJSON:
        begin
          if not GetV(V, AtomOf('rawJSON'), S) then Exit(False);
          if IsString(S) then
          begin
            PushRoot(S);
            if not OutReserve(O, StrOf(S)^.Len) then begin PopRoots(1); Exit(False); end;
            S := RootAt(TempTop - 1);
            PopRoots(1);
            Put(O, StrToUnicode(StrOf(S)));
          end;
          Exit(True);
        end;
    else
      if (Ob^.OKind = okPlain) and IsBigInt(Ob^.Aux1) then V := Ob^.Aux1;   { a BigInt wrapper }
    end;
  end;
  if V = VNull then begin Put(O, 'null'); Exit(True); end;
  if V = VTrue then begin Put(O, 'true'); Exit(True); end;
  if V = VFalse then begin Put(O, 'false'); Exit(True); end;
  if IsString(V) then Exit(QuoteChecked(O, StrOf(V)));
  if IsInt(V) then begin Put(O, UnicodeString(IntToStr(IntOf(V)))); Exit(True); end;
  if IsNumber(V) then
  begin
    D := NumOf(V);
    if IsNaN(D) or IsInfinite(D) then Put(O, 'null')
    else Put(O, StrToUnicode(StrOf(NumberToStr(D))));
    Exit(True);
  end;
  if IsBigInt(V) then Exit(ThrowTypeError('Do not know how to serialize a BigInt'));
  if IsObject(V) and not IsCallable(V) then
  begin
    if not IsArrayV(V, IsArr) then Exit(False);
    if IsArr then Exit(SerializeArray(O, V));
    Exit(SerializeObject(O, V));
  end;
  Skip := True;
  Result := True;
end;

{ 25.5.2 JSON.stringify(value, replacer, space) }
function StringifyTo(var O: TJOut; Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var R, Sp, V: TValue; IsArr, Skip, Dup: Boolean; Len, I: Int64; D: Double; K: PStr;
  X, N: Integer; S: UnicodeString; P: PStr;
begin
  R := Arg(Args, Argc, 2);
  PushRoot(Arg(Args, Argc, 1));
  PushRoot(R);
  PushRoot(Arg(Args, Argc, 3));
  N := 3;
  if IsCallable(R) then O.Replacer := TempTop - 2
  else if IsObject(R) then
  begin
    if not IsArrayV(R, IsArr) then begin PopRoots(N); Exit(False); end;
    if IsArr then
    begin
      { the property list: strings and numbers (and their wrappers), each once, in order }
      O.HasPropList := True;
      if not LengthOfArrayLike(RootAt(TempTop - 2), Len) then begin PopRoots(N); Exit(False); end;
      I := 0;
      while I < Len do
      begin
        if not PollInterrupt then begin PopRoots(N); Exit(False); end;
        if not GetV(RootAt(TempTop - 2), IntAtom(I), V) then begin PopRoots(N); Exit(False); end;
        K := nil;
        if IsString(V) then
        begin
          if not AtomizeChecked(StrOf(V), K) then begin PopRoots(N); Exit(False); end;
        end
        else if IsNumber(V) or (IsObject(V) and (ObjOf(V)^.OKind in [okNumber, okStringObj])) then
        begin
          if not ToStringV(V, V) then begin PopRoots(N); Exit(False); end;
          if not AtomizeChecked(StrOf(V), K) then begin PopRoots(N); Exit(False); end;
        end;
        if K <> nil then
        begin
          Dup := False;
          for X := 0 to High(O.PropList) do if O.PropList[X] = K then begin Dup := True; Break; end;
          if not Dup then
          begin
            SetLength(O.PropList, Length(O.PropList) + 1);
            O.PropList[High(O.PropList)] := K;
          end;
        end;
        Inc(I);
      end;
    end;
  end;
  Sp := RootAt(TempTop - 1);
  if IsObject(Sp) then
  begin
    if ObjOf(Sp)^.OKind = okNumber then
    begin
      if not ToNumberV(Sp, D) then begin PopRoots(N); Exit(False); end;
      Sp := MkNumber(D);
    end
    else if ObjOf(Sp)^.OKind = okStringObj then
    begin
      if not ToStringV(Sp, V) then begin PopRoots(N); Exit(False); end;
      Sp := V;
    end;
  end;
  if IsNumber(Sp) then
  begin
    D := NumOf(Sp);
    if IsNaN(D) then D := 0;
    if D > 10 then D := 10;
    if D >= 1 then O.Gap := UnicodeString(StringOfChar(' ', Trunc(D)));
  end
  else if IsString(Sp) then
  begin
    S := StrToUnicode(StrOf(Sp));
    O.Gap := Copy(S, 1, 10);
  end;
  PushRoot(MkPtr(NewArray(0, 8)));
  Inc(N);
  O.Stack := TempTop - 1;
  PushRoot(MkPtr(NewPlainObject(ObjectProto, 1)));
  Inc(N);
  DefineOwn(RootAt(TempTop - 1), AtomOf(''), RootAt(TempTop - 5), pfDefault);
  if not SerializeProp(O, AtomOf(''), RootAt(TempTop - 1), Skip) then begin PopRoots(N); Exit(False); end;
  PopRoots(N);
  if Skip then Res := VUndefined
  else if O.Len > MAX_STRING_LENGTH then Exit(ThrowError('RangeError', 'Invalid string length'))
  else
  begin
    { the text as a heap string: refused before it is made when it does not fit }
    if not HeapReserve(StringBytes(O.Len)) then
    begin
      O.Buf := '';
      O.Charge.Clear;
      O.Charged := 0;
      Exit(ThrowMemoryLimit);
    end;
    P := NewString(O.Len);
    if O.Len <= JSON_STRING_POLL_UNITS then
    begin
      if O.Len > 0 then Move(O.Buf[1], StrChars(P)[0], O.Len * SizeOf(WideChar));
    end
    else
    begin
      X := 0;
      while X < O.Len do
      begin
        N := O.Len - X;
        if N > JSON_STRING_POLL_UNITS then N := JSON_STRING_POLL_UNITS;
        Move(O.Buf[X + 1], StrChars(P)[X], N * SizeOf(WideChar));
        Inc(X, N);
        if (X < O.Len) and not PollDeadlineLimits then
        begin
          O.Buf := '';
          O.Charge.Clear;
          O.Charged := 0;
          Exit(False);
        end;
      end;
    end;
    Res := MkPtr(P);
  end;
  Result := True;
end;

function JSON_Stringify(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var O: TJOut; {$IFDEF GOCCIA_HIDDEN_CALL_STACK}Nesting: Integer;{$ENDIF}
begin
  O.Len := 0;
  O.Replacer := -1;
  O.HasPropList := False;
  O.Gap := '';
  O.Indent := '';
  O.Depth := 0;
  O.Charge := Default(THeapExternalCharge);
  O.Charged := 0;
  SetLength(O.Buf, 64);
  {$IFDEF GOCCIA_HIDDEN_CALL_STACK}Nesting := NativeDepth;{$ENDIF}
  { an exception of the host's can leave through a getter or a toJSON }
  try
    Result := StringifyTo(O, Args, Argc, Res);
  finally
    { and a value that cannot be written leaves its levels counted }
    {$IFDEF GOCCIA_HIDDEN_CALL_STACK}NativeDepth := Nesting;{$ENDIF}
    O.Charge.Clear;
  end;
end;

{ ---------------- rawJSON / isRawJSON ---------------- }

{ JSON.rawJSON(text): a frozen null-prototype object whose rawJSON is the text of one JSON primitive }
function JSON_RawJSON(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var SV, V: TValue; J: TJParser; Rec: TJRec; S: UnicodeString; Ob: PObj; Ok: Boolean;
begin
  if not ToStringV(Arg(Args, Argc, 1), SV) then Exit(False);
  S := StrToUnicode(StrOf(SV));
  if (S = '') or CharInSet(S[1], [#9, #10, #13, ' ']) or CharInSet(S[Length(S)], [#9, #10, #13, ' ']) then
    Exit(ThrowError('SyntaxError', 'Invalid value for JSON.rawJSON'));
  if (S[1] = '{') or (S[1] = '[') then Exit(ThrowError('SyntaxError', 'Invalid value for JSON.rawJSON'));
  PushRoot(SV);
  J.S := S;
  J.P := 1;
  J.N := Length(S);
  J.Depth := 0;
  J.PollLeft := JSON_POLL_VALUES;
  J.Recs := False;
  if not JValue(J, V, Rec) then begin PopRoots(1); Exit(False); end;
  if J.P <= J.N then begin PopRoots(1); Exit(JErr(J, 'Unexpected non-whitespace character after JSON')); end;
  Ob := NewObject(RootShapeFor(VNull), 1, okRawJSON);
  PushRoot(MkPtr(Ob));
  DefineOwn(RootAt(TempTop - 1), AtomOf('rawJSON'), RootAt(TempTop - 2), pfDefault);
  if not SetIntegrityLevel(RootAt(TempTop - 1), True, Ok) then begin PopRoots(2); Exit(False); end;
  Res := RootAt(TempTop - 1);
  PopRoots(2);
  Result := True;
end;

function JSON_IsRawJSON(Args: TArgs; Argc: Integer; var Res: TValue): Boolean;
var V: TValue;
begin
  V := Arg(Args, Argc, 1);
  Res := MkBool(IsObject(V) and (ObjOf(V)^.OKind = okRawJSON));
  Result := True;
end;

function JSONStringify(V: TValue; var Res: TValue): Boolean;
var Base: Integer;
begin
  { this and the argument, as a call would leave them on the value stack }
  Base := TempTop;
  PushRoot(VUndefined);
  PushRoot(V);
  Result := JSON_Stringify(@TempRoots[Base], 1, Res);
  PopRoots(2);
end;

{ JSONTextHook: ParseJSONModule's JSON.parse of the source text }
function JSONText(const S: UnicodeString; var Res: TValue): Boolean;
var A: array[0..1] of TValue;
begin
  A[0] := VUndefined;
  if not StrFromUnicodeChecked(S, A[1]) then Exit(False);
  PushRoot(A[1]);
  Result := JSON_Parse(@A[0], 1, Res);
  PopRoots(1);
end;

procedure InitJSON;
var JS: TValue;
begin
  JSONTextHook := @JSONText;
  if not GetV(GlobalObj, AtomOf('JSON'), JS) then Exit;
  PushRoot(JS);
  DefineNative(RootAt(TempTop - 1), 'parse', JSON_Parse, 2);
  DefineNative(RootAt(TempTop - 1), 'stringify', JSON_Stringify, 3);
  DefineNative(RootAt(TempTop - 1), 'rawJSON', JSON_RawJSON, 1);
  DefineNative(RootAt(TempTop - 1), 'isRawJSON', JSON_IsRawJSON, 1);
  PopRoots(1);
end;

{ the managed threadvars of this unit, released when the thread ends (Goccia.ThreadCleanupRegistry): FPC does not
  finalize a threadvar, and every engine thread leaves its strings, arrays and objects behind otherwise }
procedure GocciaJSONThreadvarCleanup;
begin
  JSrc := '';
end;

initialization
  {$I Goccia.JSON.ThreadState.inc}
  RegisterThreadvarCleanup(@GocciaJSONThreadvarCleanup);
end.
