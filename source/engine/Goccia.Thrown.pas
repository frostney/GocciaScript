unit Goccia.Thrown;
{ What a host reports of a value a script threw, read without running any of the script's code: its text and, for an
  error, its parts, its stack and where it was made. }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$MINFPCONSTPREC 64}

interface

uses
  Goccia.Core;

type
  TThrownError = record
    { the value was an object with a string name or message }
    IsError: Boolean;
    Name, Text: UnicodeString;
    { the stack the engine made it with ('' for a value it made none for) }
    Stack: UnicodeString;
    { where it was made; Line 0 when unknown }
    FileName: UnicodeString;
    Line, Column: Integer;
    { the host's suggestion for an error it threw }
    Suggestion: UnicodeString;
    { the language switch that would have let the code run (Goccia.Error.OffByDefault), '' for none }
    Feature: UnicodeString;
  end;

{ a thrown value as text without running script: for a symbol or an object, made from strings the heap already holds
  (an object with a string name or message as Error.prototype.toString joins them, any other object as
  "[object Tag]"); for another primitive, its string ('' for a BigInt whose string an interrupt stopped, or during an
  abort the abort error's text), and then clears Pending }
function ThrownText(V: TValue): UnicodeString;
{ V's parts into R, whose other fields stay as they are: True when the engine recorded a location
  apart from the stack (a syntax or link error's) }
function DescribeThrown(V: TValue; var R: TThrownError): Boolean;

implementation

uses
  SysUtils, Goccia.ObjModel, Goccia.VM;

{ "    at name (source:line:column)": the first located frame line of a stack text (a built-in's "at name (native)"
  line before it names the built-in that raised the error, and has no location) }
procedure FirstFrameOf(const Stack: UnicodeString; var R: TThrownError);
var P, Open, Close, C1, C2: Integer; Loc: UnicodeString;
begin
  P := Pos(#10'    at ', Stack);
  while True do
  begin
    if P = 0 then Exit;
    Close := P + 1;
    while (Close <= Length(Stack)) and (Stack[Close] <> #10) do Inc(Close);
    if Copy(Stack, Close - 9, 9) <> ' (native)' then Break;
    { the next frame line, if any }
    if (Close > Length(Stack)) or (Copy(Stack, Close, 8) <> #10'    at ') then Exit;
    P := Close;
  end;
  Dec(Close);
  if (Close <= P) or (Stack[Close] <> ')') then Exit;
  Open := Close;
  while (Open > P) and (Stack[Open] <> '(') do Dec(Open);
  if Open <= P then Exit;
  Loc := Copy(Stack, Open + 1, Close - Open - 1);
  C2 := Length(Loc);
  while (C2 > 0) and (Loc[C2] <> ':') do Dec(C2);
  C1 := C2 - 1;
  while (C1 > 0) and (Loc[C1] <> ':') do Dec(C1);
  if C1 <= 0 then Exit;
  R.FileName := Copy(Loc, 1, C1 - 1);
  R.Line := StrToIntDef(string(Copy(Loc, C1 + 1, C2 - C1 - 1)), 0);
  R.Column := StrToIntDef(string(Copy(Loc, C2 + 1, MaxInt)), 0);
end;

{ the uncaught value as text without running script, its string properties read with Goccia.ObjModel's
  StringDataProperty (no getter or trap runs): a symbol's descriptive string, an object with a string name or message
  as Error.prototype.toString joins them (20.5.3.4), any other object as "[object Tag]", and a primitive's string. For
  a symbol or an object the text is made from strings the heap already holds, outside the collected heap; only a
  BigInt's string can fail (an interrupt while it is made), which gives '', or during an abort the abort error's text.
  A primitive's path clears Pending }
function ThrownText(V: TValue): UnicodeString;
const
  okDate = 18; { Goccia.Date's }
var S, D: TValue; Tag, N, M, HN, HM: UnicodeString; HasN, HasM: Boolean;
begin
  if IsPtr(V) and (PCell(PtrOf(V))^.Kind = ckSymbol) then
  begin
    D := SymbolDescription(V);
    if D = VUndefined then Exit('Symbol()');
    Exit('Symbol(' + StrToUnicode(StrOf(D)) + ')');
  end;
  if IsObject(V) then
  begin
    if ObjOf(V)^.OKind = okProxy then Exit('[object Proxy]');
    HasN := StringDataProperty(V, AtomOf('name'), N);
    HasM := StringDataProperty(V, AtomOf('message'), M);
    { a host prelude's error (a DOMException) reads them through getters: the name and message it was made with }
    if not (HasN and HasM) and ErrorHeader(V, HN, HM) then
    begin
      if not HasN then N := HN;
      if not HasM then M := HM;
      HasN := True;
      HasM := True;
    end;
    if HasN or HasM then
    begin
      if not HasN then N := 'Error';
      if N = '' then Exit(M);
      if M = '' then Exit(N);
      Exit(N + ': ' + M);
    end;
    if not StringDataProperty(V, SymKey(SymToStringTagW), Tag) then
      case ObjOf(V)^.OKind of
        okArray: Tag := 'Array';
        okArguments, okArgumentsOrd: Tag := 'Arguments';
        okFunction, okNative, okBound: Tag := 'Function';
        okError: Tag := 'Error';
        okBoolean: Tag := 'Boolean';
        okNumber: Tag := 'Number';
        okStringObj: Tag := 'String';
        okDate: Tag := 'Date';
      else Tag := 'Object';
      end;
    Exit('[object ' + Tag + ']');
  end;
  Result := '';
  if ToStringV(V, S) and IsString(S) then Result := StrToUnicode(StrOf(S))
  else if (AbortKind <> 0) and IsObject(Pending) then Result := ThrownText(Pending);
  Pending := VUndefined;
end;

{ from its string data properties only }
function DescribeThrown(V: TValue; var R: TThrownError): Boolean;
var Stack, Text, HN, HM: UnicodeString; HasHeader: Boolean;
begin
  Result := False;
  if not IsObject(V) then Exit;
  PushRoot(V);
  try
    { a host prelude's error (a DOMException) reads name and message through getters: the ones it was made with }
    HasHeader := ErrorHeader(RootAt(TempTop - 1), HN, HM);
    if StringDataProperty(RootAt(TempTop - 1), AtomOf('name'), Text) then
    begin
      R.IsError := True;
      R.Name := Text;
    end
    else if HasHeader then
    begin
      R.IsError := True;
      R.Name := HN;
    end;
    if StringDataProperty(RootAt(TempTop - 1), AtomOf('message'), Text) then
    begin
      R.IsError := True;
      R.Text := Text;
    end
    else if HasHeader then
    begin
      R.IsError := True;
      R.Text := HM;
    end;
    { located only from the provenance the engine recorded when it made the error, never from a thrown value's
      own stack string, which can name any file }
    Result := ErrorSourceLocation(RootAt(TempTop - 1), R.FileName, R.Line, R.Column);
    if ErrorStackProvenance(RootAt(TempTop - 1), Stack) then
    begin
      R.Stack := Stack;
      if not Result then FirstFrameOf(Stack, R);
    end;
    { the host's suggestion for the error it threw (a PermissionDenied's grant) }
    if ErrorHostSuggestion(RootAt(TempTop - 1), Text) then R.Suggestion := Text;
    if ErrorFeature(RootAt(TempTop - 1), Text) then R.Feature := Text;
  finally
    PopRoots(1);
  end;
  Pending := VUndefined;
end;

end.
