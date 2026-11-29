program ClosureCaptureTest;

{ A host reads what a script function closed over (Goccia.VM's ScriptFunctionTemplate, ClosureCaptureCount,
  ClosureCaptureName, ClosureCaptureValue, ScriptFunctionSource): the names and current values of an arrow's, an
  async arrow's, a nested arrow's (an upvalue of an upvalue) and a class method's captures, a write after the closure
  was made, a binding in its temporal dead zone, a capture read by a host callback while the frame that owns it runs
  (an open cell), a lazily compiled arrow before and after its first call, the same functions run from a bytecode
  file, and the answers for what is not a script function. Prints "Closure captures: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.Instructions,
  Goccia.VM;

const
  SOURCE =
    'let later = 1;' + LineEnding +
    'const outer = () => { const deep = "d"; return () => { const mid = 5; return () => deep + later + mid; }; };' +
      LineEnding +
    'globalThis.nested = outer()();' + LineEnding +
    'globalThis.arrow = (x) => later + x;' + LineEnding +
    'let counter = 10;' + LineEnding +
    'globalThis.asyncArrow = async () => counter;' + LineEnding +
    'class K { m() { return later; } }' + LineEnding +
    'globalThis.method = K.prototype.m;' + LineEnding +
    'globalThis.tdz = (() => { const f = () => notYet; return f; let notYet = 1; })();' + LineEnding +
    'const seen = 7;' + LineEnding +
    'globalThis.lazy = () => { return seen + later; };' + LineEnding +
    'globalThis.bump = () => { later = 41; counter = 12; };' + LineEnding +
    'globalThis.bound = arrow.bind(null, 1);' + LineEnding +
    'globalThis.plain = {};' + LineEnding +
    'globalThis.proxyFn = new Proxy(arrow, {});' + LineEnding +
    // read while the arrow's frame runs: live's cell is open, its value the frame's register
    'globalThis.liveRead = (() => { let live = 3; const f = () => live; live = 4; const seen = peek(f, "live");' +
      ' live = 5; return seen; })();' + LineEnding;

procedure Check(ACondition: Boolean; const AMessage: UnicodeString);
begin
  if not ACondition then raise Exception.Create(AMessage);
end;

function Global(const AName: UnicodeString): TValue;
begin
  Result := VUndefined;
  Check(GetV(GlobalObj, AtomOf(AName), Result), 'read ' + AName);
end;

function Names(const F: TValue): UnicodeString;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to ClosureCaptureCount(F) - 1 do
  begin
    if I > 0 then Result := Result + ',';
    Result := Result + ClosureCaptureName(F, I);
  end;
end;

{ capture AName's value as text that names its kind, so a value of another kind never compares equal: 'number 7',
  'string d', 'hole' (the TDZ, VHole itself), 'undefined', 'other'; 'missing' when there is no such capture }
function ValueOf(const F: TValue; const AName: UnicodeString): UnicodeString;
var
  I: Integer;
  V: TValue;
begin
  for I := 0 to ClosureCaptureCount(F) - 1 do
    if ClosureCaptureName(F, I) = AName then
    begin
      V := ClosureCaptureValue(F, I);
      if V = VHole then Exit('hole');
      // (exact: an integer prints as one, anything else as 'fraction', without locale formatting)
      if IsNumber(V) then
      begin
        if NumOf(V) = Int(NumOf(V)) then Exit('number ' + IntToStr(Trunc(NumOf(V))));
        Exit('number fraction');
      end;
      if IsString(V) then Exit('string ' + StrToUnicode(StrOf(V)));
      if V = VUndefined then Exit('undefined');
      Exit('other');
    end;
  Result := 'missing';
end;

{ peek(fn, name): the host's read of fn's capture name, made during the call (undefined when there is none) }
function PeekNative(AArgs: PValue; AArgc: Integer; var ARes: TValue): Boolean;
var
  I: Integer;
  Name: UnicodeString;
begin
  ARes := VUndefined;
  if (AArgc >= 2) and IsString(AArgs[2]) then
  begin
    Name := StrToUnicode(StrOf(AArgs[2]));
    for I := 0 to ClosureCaptureCount(AArgs[1]) - 1 do
      if ClosureCaptureName(AArgs[1], I) = Name then ARes := ClosureCaptureValue(AArgs[1], I);
  end;
  Result := True;
end;

procedure InjectPeek;
var
  F: TValue;
begin
  F := NewNativeFunction(@PeekNative, 'peek', 2);
  PushRoot(F);
  try
    Check(InjectGlobalBinding('peek', RootAt(TempTop - 1)), 'inject peek');
  finally
    PopRoots(1);
  end;
end;

procedure CheckFunctions(const AWhere: UnicodeString; const AFromArtifact: Boolean);
var
  F, Lz: TValue;
  Src: UnicodeString;
  T: PFuncTemplate;
  Order: UnicodeString;
  R: TValue;
begin
  F := Global('arrow');
  Check(ScriptFunctionTemplate(F) <> nil, AWhere + ': an arrow is a script function');
  Check(Names(F) = 'later', AWhere + ': arrow captures ' + Names(F));
  Check(ValueOf(F, 'later') = 'number 1', AWhere + ': arrow later = ' + ValueOf(F, 'later'));
  Check(ScriptFunctionSource(F, Src) and (Src = '(x) => later + x'), AWhere + ': arrow source ' + Src);

  F := Global('asyncArrow');
  Check(Names(F) = 'counter', AWhere + ': async arrow captures ' + Names(F));
  Check(ValueOf(F, 'counter') = 'number 10', AWhere + ': counter = ' + ValueOf(F, 'counter'));

  // an upvalue of an upvalue: deep comes from two functions out
  F := Global('nested');
  Check(ValueOf(F, 'deep') = 'string d', AWhere + ': nested deep = ' + ValueOf(F, 'deep'));
  Check(ValueOf(F, 'mid') = 'number 5', AWhere + ': nested mid = ' + ValueOf(F, 'mid'));
  Check(ValueOf(F, 'later') = 'number 1', AWhere + ': nested later = ' + ValueOf(F, 'later'));

  F := Global('method');
  Check(ScriptFunctionTemplate(F) <> nil, AWhere + ': a class method is a script function');
  Check(ValueOf(F, 'later') = 'number 1', AWhere + ': method later = ' + ValueOf(F, 'later'));

  // a binding whose declaration never ran is a hole
  F := Global('tdz');
  Check(ValueOf(F, 'notYet') = 'hole', AWhere + ': tdz notYet = ' + ValueOf(F, 'notYet'));

  // a function not called yet, then called: the same names, in the same order, and values. A bytecode file has its
  // own compilation's order, so only the set of names is checked there; the source run's order is its template's
  Lz := Global('lazy');
  T := ScriptFunctionTemplate(Lz);
  if not AFromArtifact then Check(T^.Lazy <> nil, AWhere + ': the lazy arrow was compiled before its first call');
  Order := Names(Lz);
  Check((ClosureCaptureCount(Lz) = 2) and ((Order = 'seen,later') or (Order = 'later,seen')),
    AWhere + ': lazy captures before the call ' + Order);
  Check((ValueOf(Lz, 'seen') = 'number 7') and (ValueOf(Lz, 'later') = 'number 1'),
    AWhere + ': lazy values before the call ' +
    ValueOf(Lz, 'seen') + ' ' + ValueOf(Lz, 'later'));
  // reading the captures compiled nothing
  if not AFromArtifact then Check(T^.Lazy <> nil, AWhere + ': reading the captures compiled the lazy arrow');
  PushRoot(Lz);
  try
    R := VUndefined;
    Check(CallValue(RootAt(TempTop - 1), VUndefined, nil, 0, R), AWhere + ': lazy call');
    Check(IsNumber(R) and (NumOf(R) = 8), AWhere + ': lazy did not return 8');
    Check(ScriptFunctionTemplate(RootAt(TempTop - 1))^.Lazy = nil, AWhere + ': lazy compiled at its call');
    Check(Names(RootAt(TempTop - 1)) = Order, AWhere + ': lazy captures after the call ' +
      Names(RootAt(TempTop - 1)) + ', before it ' + Order);
    Check((ValueOf(RootAt(TempTop - 1), 'seen') = 'number 7') and
      (ValueOf(RootAt(TempTop - 1), 'later') = 'number 1'),
      AWhere + ': lazy values after the call ' + ValueOf(RootAt(TempTop - 1), 'seen') + ' ' +
      ValueOf(RootAt(TempTop - 1), 'later'));
  finally
    PopRoots(1);
  end;

  // read during the call, while the cell was open: the value the frame held then
  F := Global('liveRead');
  Check(IsNumber(F) and (NumOf(F) = 4), AWhere + ': an open capture read during the call');

  // a write after the closures were made shows
  F := Global('bump');
  PushRoot(F);
  try
    Check(CallValue(RootAt(TempTop - 1), VUndefined, nil, 0, R), AWhere + ': bump call');
  finally
    PopRoots(1);
  end;
  Check(ValueOf(Global('arrow'), 'later') = 'number 41', AWhere + ': arrow later after the write');
  Check(ValueOf(Global('nested'), 'later') = 'number 41', AWhere + ': nested later after the write');
  Check(ValueOf(Global('asyncArrow'), 'counter') = 'number 12', AWhere + ': counter after the write');

  // what is not a script function
  for Src in ['bound', 'plain', 'proxyFn'] do
  begin
    F := Global(Src);
    Check(ScriptFunctionTemplate(F) = nil, AWhere + ': ' + Src + ' has a template');
    Check(ClosureCaptureCount(F) = -1, AWhere + ': ' + Src + ' has captures');
    Check(ClosureCaptureName(F, 0) = '', AWhere + ': ' + Src + ' has a capture name');
    Check(ClosureCaptureValue(F, 0) = VUndefined, AWhere + ': ' + Src + ' has a capture value');
  end;
  F := Global('Math');
  Check(GetV(F, AtomOf('max'), F), 'Math.max');
  Check((ScriptFunctionTemplate(F) = nil) and (ClosureCaptureCount(F) = -1), AWhere + ': Math.max');
  Check(ClosureCaptureCount(MkNumber(3)) = -1, AWhere + ': a number');
  Check(ClosureCaptureCount(VUndefined) = -1, AWhere + ': undefined');
  Check(not ScriptFunctionSource(VNull, Src), AWhere + ': null has a source');
  // an index out of range
  F := Global('arrow');
  Check((ClosureCaptureName(F, 1) = '') and (ClosureCaptureValue(F, 1) = VUndefined) and
    (ClosureCaptureName(F, -1) = ''), AWhere + ': an index out of range');
end;

procedure FromSource;
var
  Engine: TGocciaEngine;
  R: TGocciaRunResult;
  Err: UnicodeString;
  Profile: TLangProfile;
begin
  Engine := TGocciaEngine.Create;
  try
    // a module under the whole language: only an unrestricted profile compiles functions lazily (Goccia.Eval LazyOn)
    Engine.SourceKind := gskModule;
    Profile := Engine.Profile;
    Profile.Restricted := False;
    Engine.Profile := Profile;
    Check(Engine.PrepareHost(Err), Err);
    InjectPeek;
    R := Engine.Run('/closures.js', SOURCE);
    Check(R.Ok, 'the script failed: ' + R.ErrorMessage);
    CheckFunctions('source', False);
  finally
    Engine.Free;
  end;
end;

procedure FromArtifact;
var
  Engine: TGocciaEngine;
  R: TGocciaRunResult;
  Bytes: TBytes;
  Data: RawByteString;
  Err: UnicodeString;
begin
  Engine := TGocciaEngine.Create;
  try
    Engine.SourceKind := gskModule;
    Check(Engine.PrepareHost(Err), Err);
    InjectPeek;
    Check(Engine.CompileArtifact('/closures.js', SOURCE, Bytes, R), 'could not compile: ' + R.ErrorMessage);
  finally
    Engine.Free;
  end;
  SetString(Data, PAnsiChar(@Bytes[0]), Length(Bytes));
  Engine := TGocciaEngine.Create;
  try
    Engine.SourceKind := gskModule;
    Check(Engine.PrepareHost(Err), Err);
    InjectPeek;
    R := Engine.RunArtifact('/closures.gbc', Data);
    Check(R.Ok, 'the bytecode file failed: ' + R.ErrorMessage);
    CheckFunctions('bytecode file', True);
  finally
    Engine.Free;
  end;
end;

begin
  try
    FromSource;
    FromArtifact;
    WriteLn('Closure captures: passed');
  except
    on E: Exception do
    begin
      WriteLn('Closure captures: FAILED: ', E.Message);
      Halt(1);
    end;
  end;
end.
