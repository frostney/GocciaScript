program NativeArgumentsTest;

{ What a native reads its arguments with (Goccia.NativeArguments), what it makes a buffer or a typed array of bytes
  with (Goccia.TypedArrays) and reads one's bytes with (Goccia.Typed). A script calls a native per reader with a value
  given, left out, undefined, NaN, an object with valueOf or toString, and one whose conversion throws. CI also runs it
  with a verified heap and a small nursery (GOCCIA_GC_VERIFY, GOCCIA_NURSERY_KB), where a cell that nothing roots is
  gone. Prints "Native arguments: passed". }

{$mode delphiunicode}{$H+}
{$POINTERMATH ON}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,
  Goccia.Capabilities,
  Goccia.Core,
  Goccia.Embed,
  Goccia.HostAPI,
  Goccia.NativeArguments,
  Goccia.Typed,
  Goccia.TypedArrays,
  Goccia.VM;

const
  DEFAULT_INTEGER = 7;
  NOT_A_NUMBER_INTEGER = -5;
  MEMORY_LIMIT = 64 * 1024 * 1024;
  PAST_THE_MEMORY_LIMIT = 128 * 1024 * 1024;
  OVER_ONE_GIB = '1073741832';   { the most bytes a script's own ArrayBuffer takes, and 8 more }
  TWO_GIB = '2147483648';   { one byte more than a view's length can say }
  ELEMENT_BYTES = 16;
  { an object the engine moves at the next collection, and enough garbage for one }
  MOVES = 'const made = (key, value) => ({ [key]() { for (const i of Array(200).keys()) globalThis.litter = [i, "x" + i]; ' +
    'return value; } }); ';

procedure Check(ACondition: Boolean; const AMessage: string);
begin
  if not ACondition then raise Exception.Create(AMessage);
end;

function Run(AEngine: TGocciaEngine; const ASource: UnicodeString): UnicodeString;
var
  Outcome: TGocciaRunResult;
begin
  Outcome := AEngine.Run('/probe.js', ASource);
  Check(Outcome.Ok, string('the script failed: ' + Outcome.ErrorMessage + ' in ' + ASource));
  Result := Outcome.ResultText;
end;

procedure Expect(AEngine: TGocciaEngine; const ASource, AExpected: UnicodeString);
var
  Actual: UnicodeString;
begin
  { a block of its own: the declarations of one script stay out of the next }
  Actual := Run(AEngine, '{ ' + ASource + ' }');
  Check(Actual = AExpected, string(ASource + ': expected "' + AExpected + '", got "' + Actual + '"'));
end;

{ ---- one native per reader ---- }

function ReadArg(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := Arg(Args, Argc, 1);
  Result := True;
end;

function ReadNumArg(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var
  Number: Double;
begin
  Result := NumArg(Args, Argc, 1, Number);
  if Result then Res := MkNumber(Number);
end;

function ReadIntArg(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var
  Number: Int64;
begin
  Result := IntArg(Args, Argc, 1, DEFAULT_INTEGER, Number);
  if Result then Res := MkNumber(Number);
end;

function ReadIntArgWithNaN(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var
  Number: Int64;
begin
  Result := IntArgWithNaN(Args, Argc, 1, DEFAULT_INTEGER, NOT_A_NUMBER_INTEGER, Number);
  if Result then Res := MkNumber(Number);
end;

{ both arguments as heap strings: the first is read again after the second's conversion, which can collect }
function ReadStrArg(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var
  First, Second: PStr;
  Joined: UnicodeString;
begin
  if not StrArg(Args, Argc, 1, First) then Exit(False);
  if not StrArg(Args, Argc, 2, Second) then Exit(False);
  if Argc >= 1 then First := StrOf(Args[1]);
  Joined := StrToUnicode(First) + '|' + StrToUnicode(Second);
  Res := StrFromUnicode(Joined);
  Result := True;
end;

function ReadStrArgText(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var
  First, Second: UnicodeString;
begin
  if not StrArg(Args, Argc, 1, First) then Exit(False);
  if not StrArg(Args, Argc, 2, Second) then Exit(False);
  Res := StrFromUnicode(First + '|' + Second);
  Result := True;
end;

function ReadPlain(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var
  Text: UnicodeString;
begin
  Str(ArgNum(Args, Argc, 1):0:2, Text);
  Text := Text + '|' + IntToStr(ArgInt(Args, Argc, 1)) + '|' + ArgStr(Args, Argc, 1) + '|' +
    BoolToStr(ArgFlag(Args, Argc, 1), 'true', 'false');
  Res := StrFromUnicode(Text);
  Result := True;
end;

{ (index, count, ...): the readers of values as they are, for an index past the count the native was given: the
  argument on the stack there is not read }
function ReadPastCount(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var
  Index, Count: Integer;
  Number: UnicodeString;
begin
  Index := ArgInt(Args, Argc, 1);
  Count := ArgInt(Args, Argc, 2);
  Check(Index <= Argc, 'readPastCount needs an argument at the index');
  Str(ArgNum(Args, Count, Index):0:0, Number);
  Res := StrFromUnicode(BoolToStr(Arg(Args, Count, Index) = VUndefined, 'undefined', 'a value') + '|' + Number + '|' +
    IntToStr(ArgInt(Args, Count, Index)) + '|' + ArgStr(Args, Count, Index) + '|' +
    BoolToStr(ArgFlag(Args, Count, Index), 'true', 'false'));
  Result := True;
end;

{ ---- bytes ---- }

{ (kind, length): the typed array of the bytes 1, 2, 3 and on; kind -1 makes an ArrayBuffer. A length past the memory
  limit comes without bytes: it is refused before any is read }
function MakeOfBytes(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var
  Bytes: TBytes;
  I, Kind: Integer;
  Len: Int64;
begin
  Kind := ArgInt(Args, Argc, 1);
  Len := ArgInt(Args, Argc, 2);
  if Len <= MEMORY_LIMIT then SetLength(Bytes, Len);
  if Length(Bytes) <= High(Byte) then
    for I := 0 to High(Bytes) do Bytes[I] := I + 1;
  if Kind < 0 then Exit(NewArrayBufferOf(Pointer(Bytes), Len, Res));
  Result := NewTypedArrayOf(Kind, Pointer(Bytes), Len, Res);
end;

{ the bytes of the argument as text, copied before a collection and read after it }
function ReadBytes(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var
  Bytes: TBytes;
  Text: UnicodeString;
  First: PByte;
  I: Integer;
  Len: Int64;
  Outcome: TBytesRead;
begin
  Outcome := CopyBytesOf(Arg(Args, Argc, 1), Bytes);
  Check(ReadBytesOf(Arg(Args, Argc, 1), First, Len) = Outcome, 'ReadBytesOf and CopyBytesOf disagree');
  Check(Len = Length(Bytes), 'ReadBytesOf and CopyBytesOf gave different lengths');
  if Len > 0 then Check(CompareByte(First^, Bytes[0], Len) = 0, 'ReadBytesOf and CopyBytesOf gave different bytes');
  CollectMinor;
  CollectMajor;
  case Outcome of
    brNoBytes: Text := 'no bytes';
    brOutOfBounds: Text := 'out of bounds';
  else
    Text := 'bytes';
    for I := 0 to High(Bytes) do Text := Text + ' ' + IntToStr(Bytes[I]);
  end;
  Res := StrFromUnicode(Text);
  Result := True;
end;

procedure Define(const AName: UnicodeString; ANative: TNativeFn);
begin
  PushRoot(NewNativeFunction(ANative, AName, 1));
  try
    Check(InjectGlobalBinding(AName, RootAt(TempTop - 1)), string('no global ' + AName));
  finally
    PopRoots(1);
  end;
end;

procedure DefineAll;
begin
  Define('readArg', ReadArg);
  Define('readNumArg', ReadNumArg);
  Define('readIntArg', ReadIntArg);
  Define('readIntArgWithNaN', ReadIntArgWithNaN);
  Define('readStrArg', ReadStrArg);
  Define('readStrArgText', ReadStrArgText);
  Define('readPlain', ReadPlain);
  Define('readPastCount', ReadPastCount);
  Define('makeOfBytes', MakeOfBytes);
  Define('readBytes', ReadBytes);
end;

procedure CheckConversions(AEngine: TGocciaEngine);
const
  THROWS = 'const refused = (read, ...args) => { try { return "read " + read(...args); } catch (e) { return e.message; } }; ' +
    'const failing = { valueOf() { throw new Error("no value"); }, toString() { throw new Error("no text"); } }; ';
begin
  Expect(AEngine, '[readArg(), readArg(undefined), readArg(null), readArg(3)].map(String).join();', 'undefined,undefined,null,3');
  Expect(AEngine, 'const o = {}; String(readArg(o) === o);', 'true');

  Expect(AEngine, MOVES + '[readNumArg(), readNumArg(undefined), readNumArg(NaN), readNumArg(null), readNumArg(-1.5), ' +
    'readNumArg("0x10"), readNumArg(true), readNumArg(made("valueOf", 2.5))].join();', 'NaN,NaN,NaN,0,-1.5,16,1,2.5');
  Expect(AEngine, 'String(Object.is(readNumArg(-0), -0));', 'true');
  Expect(AEngine, THROWS + '[refused(readNumArg, failing), refused(readNumArg, 1n), refused(readNumArg, Symbol())].map((m) => ' +
    'm.startsWith("read")).join();', 'false,false,false');
  Expect(AEngine, THROWS + 'refused(readNumArg, failing);', 'no value');

  Expect(AEngine, MOVES + '[readIntArg(), readIntArg(undefined), readIntArg(NaN), readIntArg(null), readIntArg(-1.9), ' +
    'readIntArg("12.7"), readIntArg(made("valueOf", 4.5)), readIntArg(Infinity), readIntArg(-Infinity), readIntArg(9e15)].join();',
    '7,7,0,0,-1,12,4,2147483647,-2147483648,9000000000000000');
  Expect(AEngine, '[readIntArgWithNaN(), readIntArgWithNaN(NaN), readIntArgWithNaN("x"), readIntArgWithNaN(3.9)].join();', '7,-5,-5,3');
  Expect(AEngine, THROWS + 'refused(readIntArg, failing);', 'no value');

  Expect(AEngine, MOVES + '[readStrArg(), readStrArg(undefined, null), readStrArg(1.5, NaN), ' +
    'readStrArg(made("toString", "a" + 1), made("toString", "b" + 2))].join();', 'undefined|undefined,undefined|null,1.5|NaN,a1|b2');
  Expect(AEngine, MOVES + '[readStrArgText(), readStrArgText(undefined, null), readStrArgText(1.5, NaN), ' +
    'readStrArgText(made("toString", "a" + 1), made("toString", "b" + 2))].join();', 'undefined|undefined,undefined|null,1.5|NaN,a1|b2');
  Expect(AEngine, THROWS + 'refused(readStrArg, "x", failing) + ":" + refused(readStrArgText, failing);', 'no text:no text');
  Expect(AEngine, THROWS + 'String(refused(readStrArg, Symbol()).startsWith("read"));', 'false');
end;

{ no conversion: another type is 0, '' or False, and the script's own valueOf never runs }
procedure CheckPlain(AEngine: TGocciaEngine);
begin
  Expect(AEngine, '[readPlain(), readPlain(undefined), readPlain(2.75), readPlain(-2.75), readPlain("12"), readPlain(true), ' +
    'readPlain(1)].join();', '0.00|0||false,0.00|0||false,2.75|2||false,-2.75|-2||false,0.00|0|12|false,0.00|0||true,1.00|1||false');
  Expect(AEngine, 'let ran = 0; const o = { valueOf() { ran++; return 1; }, toString() { ran++; return "x"; } }; ' +
    'readPlain(o) + ":" + ran;', '0.00|0||false:0');
  Expect(AEngine, '[5, "text", true].map((v) => readPastCount(3, 2, v)).join();',
    'undefined|0|0||false,undefined|0|0||false,undefined|0|0||false');
  Expect(AEngine, 'readPastCount(3, 3, "text");', 'a value|0|0|text|false');
end;

procedure CheckMaking(AEngine: TGocciaEngine);
const
  REFUSAL = 'const refusal = (kind, length) => { try { makeOfBytes(kind, length); return "made"; } ' +
    'catch (e) { return e.name + ": " + e.message; } }; ';
  OVER_LIMIT = 'RangeError: Array buffer allocation of ' + OVER_ONE_GIB +
    ' bytes exceeds the memory limit of 67108864 bytes';
var
  Kind: Integer;
begin
  Expect(AEngine, 'const b = makeOfBytes(-1, 3); [b instanceof ArrayBuffer, b.byteLength, b.resizable, new Uint8Array(b).join(" ")].join();',
    'true,3,false,1 2 3');
  for Kind := taInt8 to TAKindCount - 1 do
    Expect(AEngine, UnicodeString(Format('const a = makeOfBytes(%d, %d); const whole = new Uint8Array(a.buffer); ' +
      '[a.length * a.BYTES_PER_ELEMENT, a.byteOffset, a.constructor.name === "%s", Object.getPrototypeOf(a) === %2:s.prototype, ' +
      'whole.length, whole[0], whole[15]].join();', [Kind, ELEMENT_BYTES, string(TANames[Kind])])), '16,0,true,true,16,1,16');
  Expect(AEngine, UnicodeString(Format('makeOfBytes(%d, 0).length + ":" + makeOfBytes(-1, 0).byteLength;', [taFloat64])), '0:0');
  Expect(AEngine, UnicodeString(Format('try { makeOfBytes(%d, 6); "made"; } catch (e) { e.name + ": " + e.message; }', [taInt32])),
    'RangeError: byte length of Int32Array should be a multiple of 4');
  { the memory limit }
  Expect(AEngine, UnicodeString(Format('[-1, %d].map((kind) => { try { makeOfBytes(kind, %d); return "made"; } catch (e) { return e.name; } }).join();',
    [taUint8, PAST_THE_MEMORY_LIMIT])), 'RangeError,RangeError');
  Check(HeapPeakBytes < MEMORY_LIMIT, 'the bytes were made before their memory was reserved');
  { only the memory limit refuses more bytes than a script's own ArrayBuffer takes, and a view's length has 32 bits }
  Expect(AEngine, REFUSAL + '[refusal(-1, ' + OVER_ONE_GIB + '), refusal(' + IntToStr(taUint8) + ', ' +
    OVER_ONE_GIB + ')].join();', OVER_LIMIT + ',' + OVER_LIMIT);
  Expect(AEngine, REFUSAL + '[refusal(' + IntToStr(taUint8) + ', ' + TWO_GIB + '), refusal(' + IntToStr(taFloat64) +
    ', ' + TWO_GIB + ')].join();',
    'RangeError: Invalid typed array length: 2147483648,RangeError: Invalid typed array length: 268435456');
  { what a script made of the globals is not read }
  Expect(AEngine, 'const kept = [ArrayBuffer, Uint8Array]; globalThis.ArrayBuffer = class {}; globalThis.Uint8Array = class {}; ' +
    'const made = [makeOfBytes(-1, 2), makeOfBytes(' + IntToStr(taUint8) + ', 2)]; [globalThis.ArrayBuffer, globalThis.Uint8Array] = kept; ' +
    'made.map((m, i) => Object.getPrototypeOf(m) === kept[i].prototype).join();', 'true,true');
end;

procedure CheckReading(AEngine: TGocciaEngine);
const
  BUFFER = 'const buffer = new Uint8Array([10, 11, 12, 13, 14, 15, 16, 17]).buffer; ';
begin
  Expect(AEngine, BUFFER + '[buffer, new Uint8Array(buffer, 2, 3), new Uint16Array(buffer, 4), new DataView(buffer, 6, 1), new Uint8Array(0)]' +
    '.map((v) => readBytes(v)).join();', 'bytes 10 11 12 13 14 15 16 17,bytes 12 13 14,bytes 14 15 16 17,bytes 16,bytes');
  Expect(AEngine, 'const s = new Uint8Array(new SharedArrayBuffer(4)); s[1] = 9; readBytes(s) + ":" + readBytes(s.buffer);',
    'bytes 0 9 0 0:bytes 0 9 0 0');
  Expect(AEngine, '[readBytes(), readBytes(undefined), readBytes("ab"), readBytes([1]), readBytes({ length: 1, 0: 1 })].join();',
    'no bytes,no bytes,no bytes,no bytes,no bytes');
  Expect(AEngine, BUFFER + 'const views = [new Uint8Array(buffer), new DataView(buffer)]; buffer.transfer(); ' +
    'views.map((v) => readBytes(v)).join();', 'out of bounds,out of bounds');
  Expect(AEngine, 'const r = new ArrayBuffer(8, { maxByteLength: 16 }); const views = [new Uint8Array(r, 4, 4), new Uint8Array(r, 2)]; ' +
    'const before = views.map((v) => readBytes(v)); r.resize(4); before.concat(views.map((v) => readBytes(v))).join();',
    'bytes 0 0 0 0,bytes 0 0 0 0 0 0,out of bounds,bytes 0 0');
end;

var
  Engine: TGocciaEngine;
  Problem: UnicodeString;
begin
  try
    Engine := TGocciaEngine.Create;
    try
      Engine.ResultForm := grfString;
      Engine.MaxMemory := MEMORY_LIMIT;
      Check(Engine.PrepareHost(Problem), string(Problem));
      DefineAll;
      CheckConversions(Engine);
      CheckPlain(Engine);
      CheckMaking(Engine);
      CheckReading(Engine);
    finally
      Engine.Free;
    end;
    WriteLn('Native arguments: passed');
  except
    on E: Exception do
    begin
      WriteLn('Native arguments: ', E.Message);
      Halt(1);
    end;
  end;
end.
