program UnrestrictedProfileTest;

{ An embedder's unrestricted profile (TLangProfile.Restricted False, docs/embedding.md, ADR 0306) is the whole
  language on every path an entry takes: TGocciaEngine.Run and CompileArtifact (each artifact then run with
  RunArtifact) as a Script, a Module and a detected entry. Every compatibility switch reads as on without being set,
  the switches it does not turn on (AnnexB's HTML-like comments, WarningUnsupported, StrictTypes) keep their own
  reading, identifiers are the standard's, and no JSX is read. A restricted profile is unchanged: each form is refused
  until its own switch is set. The arguments, Function constructor, ShadowRealm and strict-types cases guard switches
  read at run time (Goccia.Core's Profile helpers, InstallHostFor), which no entry path decided before this test. }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,
  Goccia.Core,
  Goccia.Embed;

type
  { the profile switch a case turns on for its second run of each profile (swNone: none) }
  TSwitch = (swNone, swAsi, swVarDecl, swFuncDecl, swForLoop, swWhileLoop, swLooseEq, swNonStrict, swArgumentsObject,
    swLabels, swForIn, swAnnexB, swWarningUnsupported, swFunctionCtor, swShadowRealm, swStrictTypes);

  { Expected outcomes, each a completion value (String(value)) or '!' and a text the error contains (Outcome). U is an
    unrestricted profile, R a restricted one; Off without the case's switch, On with it; each a Script's then a
    Module's }
  TCase = record
    Name, FileName, Source: UnicodeString;
    Switch: TSwitch;
    UOffScript, UOffModule, UOnScript, UOnModule, ROffScript, ROffModule, ROnScript, ROnModule: UnicodeString;
  end;

  TPath = (pRunScript, pRunModule, pRunDetect, pArtifactScript, pArtifactModule, pArtifactDetect);
  TPaths = set of TPath;

const
  PathNames: array[TPath] of UnicodeString = ('run script', 'run module', 'run detected', 'artifact script',
    'artifact module', 'artifact detected');
  { a Script's paths and a Module's, each source kind named; a detected entry's, the goal left to the source }
  NamedPaths: TPaths = [Low(TPath)..High(TPath)];
  DetectedPaths: TPaths = [pRunDetect, pArtifactDetect];
  Emoji: UnicodeString = #$D83D#$DE00;   { U+1F600: four bytes in UTF-8, two UTF-16 code units }
  Copyright: UnicodeString = #$00A9;     { two bytes in UTF-8 }
  Snowman: UnicodeString = #$2603;       { three bytes in UTF-8 }
  ClosedOmega: UnicodeString = #$A7DD;   { ID_Start, new in Unicode 18.0.0 }
  GraveDot: UnicodeString = #$1ADE;      { ID_Continue and not ID_Start, new in Unicode 18.0.0 }

var
  Failures, Runs: Integer;

procedure SetSwitch(var P: TLangProfile; S: TSwitch);
begin
  case S of
    swNone: ;
    swAsi: P.Asi := True;
    swVarDecl: P.VarDecl := True;
    swFuncDecl: P.FuncDecl := True;
    swForLoop: P.ForLoop := True;
    swWhileLoop: P.WhileLoop := True;
    swLooseEq: P.LooseEq := True;
    swNonStrict: P.NonStrict := True;
    swArgumentsObject: P.ArgumentsObject := True;
    swLabels: P.Labels := True;
    swForIn: P.ForIn := True;
    swAnnexB: P.AnnexB := True;
    swWarningUnsupported: P.WarningUnsupported := True;
    swFunctionCtor: P.FunctionCtor := True;
    swShadowRealm: P.ShadowRealm := True;
    swStrictTypes: P.StrictTypes := True;
  end;
end;

{ a run's completion value, or '!', the error's name and message, and its position when the engine knows it }
function Outcome(const R: TGocciaRunResult): UnicodeString;
begin
  if R.Ok then Exit(R.ResultText);
  Result := '!' + R.ErrorName + ' | ' + R.ErrorMessage;
  if R.ErrorLine > 0 then Result := Result + ' @' + IntToStr(R.ErrorLine) + ':' + IntToStr(R.ErrorColumn);
end;

{ the case's source on one path under profile P: its completion value, or '!' and the error message }
function RunPath(const C: TCase; const P: TLangProfile; Path: TPath): UnicodeString;
var Engine: TGocciaEngine; R: TGocciaRunResult; Bytes: TBytes; Raw: RawByteString; Kind: TGocciaSourceKind;
begin
  case Path of
    pRunScript, pArtifactScript: Kind := gskScript;
    pRunModule, pArtifactModule: Kind := gskModule;
  else
    Kind := gskDetect;
  end;
  try
    Engine := TGocciaEngine.Create;
    try
      Engine.Profile := P;
      Engine.SourceKind := Kind;
      Engine.ResultForm := grfString;
      if Path in [pArtifactScript, pArtifactModule, pArtifactDetect] then
      begin
        R := Default(TGocciaRunResult);
        if not Engine.CompileArtifact(string(C.FileName), C.Source, Bytes, R) then Exit(Outcome(R));
      end
      else
        Exit(Outcome(Engine.Run(string(C.FileName), C.Source)));
    finally
      Engine.Free;
    end;
    SetLength(Raw, Length(Bytes));
    if Length(Bytes) > 0 then Move(Bytes[0], Raw[1], Length(Bytes));
    Engine := TGocciaEngine.Create;
    try
      Engine.Profile := P;
      Engine.SourceKind := Kind;
      Engine.ResultForm := grfString;
      Result := Outcome(Engine.RunArtifact(string(C.FileName) + '.gbc', Raw));
    finally
      Engine.Free;
    end;
  except
    on E: Exception do Result := '!raised ' + UnicodeString(E.ClassName) + ': ' + UnicodeString(E.Message);
  end;
end;

{ an error is expected as '!' and a text its name or message contains; an exception that escaped the engine's API
  ('!raised ...') matches no expectation }
function Matches(const Got, Expected: UnicodeString): Boolean;
begin
  if Copy(Got, 1, 8) = '!raised ' then Exit(False);
  if (Expected <> '') and (Expected[1] = '!') then
    Result := (Got <> '') and (Got[1] = '!') and (Pos(Copy(Expected, 2, MaxInt), Got) > 0)
  else
    Result := Got = Expected;
end;

procedure CheckProfile(const C: TCase; const ProfileName: UnicodeString; const P: TLangProfile;
  const ScriptExpected, ModuleExpected: UnicodeString; Paths: TPaths);
var Path: TPath; Got, Expected: UnicodeString;
begin
  for Path := Low(TPath) to High(TPath) do
  begin
    if not (Path in Paths) then Continue;
    if Path in [pRunModule, pArtifactModule] then Expected := ModuleExpected else Expected := ScriptExpected;
    Got := RunPath(C, P, Path);
    Inc(Runs);
    if Matches(Got, Expected) then
      WriteLn('ok   ', C.Name, ' | ', ProfileName, ' | ', PathNames[Path], ' | ', Got)
    else
    begin
      Inc(Failures);
      WriteLn('FAIL ', C.Name, ' | ', ProfileName, ' | ', PathNames[Path], ' | got ', Got, ' | expected ', Expected);
    end;
  end;
end;

procedure Check(const C: TCase; Paths: TPaths);
var P: TLangProfile;
begin
  P := Default(TLangProfile);
  CheckProfile(C, 'unrestricted', P, C.UOffScript, C.UOffModule, Paths);
  SetSwitch(P, C.Switch);
  CheckProfile(C, 'unrestricted with its switch', P, C.UOnScript, C.UOnModule, Paths);
  P := RecommendedProfile;
  CheckProfile(C, 'restricted', P, C.ROffScript, C.ROffModule, Paths);
  SetSwitch(P, C.Switch);
  CheckProfile(C, 'restricted with its switch', P, C.ROnScript, C.ROnModule, Paths);
end;

{ goccia:ast's parse() without compat takes the host's modes (ADR 0302), which an unrestricted profile has all of,
  with the standard's identifiers; a compat list describes the parse alone, with GocciaScript's identifiers }
procedure CheckAst(const ProfileName: UnicodeString; const P: TLangProfile; const Expected: UnicodeString);
const
  Source = 'import { parse } from "goccia:ast";' +
    'const r = (t, o) => { try { parse(t, o); return "ok"; } catch (e) { return e.name; } };' +
    '[r("var x = 1;", { module: false }), r("const \u{1F600} = 1;", { module: false }),' +
    ' r("const \u{1F600} = 1;", { module: false, compat: [] })].join()';
var Engine: TGocciaEngine; Got: UnicodeString;
begin
  Engine := TGocciaEngine.Create;
  try
    Engine.Profile := P;
    Engine.ConfigJson := '{"experimental-ast": "true"}';
    Engine.SourceKind := gskModule;
    Engine.ResultForm := grfString;
    Got := Outcome(Engine.Run('ast.js', Source));
  finally
    Engine.Free;
  end;
  Inc(Runs);
  if Matches(Got, Expected) then
    WriteLn('ok   goccia:ast parse | ', ProfileName, ' | run module | ', Got)
  else
  begin
    Inc(Failures);
    WriteLn('FAIL goccia:ast parse | ', ProfileName, ' | run module | got ', Got, ' | expected ', Expected);
  end;
end;

procedure Add(const Name, FileName, Source: UnicodeString; Switch: TSwitch;
  const UOffScript, UOffModule, UOnScript, UOnModule, ROffScript, ROffModule, ROnScript, ROnModule: UnicodeString);
var C: TCase;
begin
  C.Name := Name;
  C.FileName := FileName;
  C.Source := Source;
  C.Switch := Switch;
  C.UOffScript := UOffScript;
  C.UOffModule := UOffModule;
  C.UOnScript := UOnScript;
  C.UOnModule := UOnModule;
  C.ROffScript := ROffScript;
  C.ROffModule := ROffModule;
  C.ROnScript := ROnScript;
  C.ROnModule := ROnModule;
  Check(C, NamedPaths);
end;

{ a detected entry (gskDetect) whose module syntax makes it a Module: through Run and through CompileArtifact, each
  expectation for a profile without and with the case's switch }
procedure AddDetected(const Name, Source: UnicodeString; Switch: TSwitch;
  const UOff, UOn, ROff, ROn: UnicodeString);
var C: TCase;
begin
  C := Default(TCase);
  C.Name := Name;
  C.FileName := 'case.js';
  C.Source := Source;
  C.Switch := Switch;
  C.UOffScript := UOff;
  C.UOnScript := UOn;
  C.ROffScript := ROff;
  C.ROnScript := ROn;
  Check(C, DetectedPaths);
end;

{ a form an unrestricted profile reads without its switch, which a restricted one refuses until the switch is set }
procedure AddForm(const Name, Source: UnicodeString; Switch: TSwitch; const Value, Refusal: UnicodeString);
begin
  Add(Name, 'case.js', Source, Switch, Value, Value, Value, Value, Refusal, Refusal, Value, Value);
end;

begin
  Failures := 0;
  Runs := 0;
  AddForm('asi', 'const a = 1' + #10 + 'const b = 2' + #10 + 'a + b', swAsi, '3', '!Expected ";" after variable declaration (automatic semicolon insertion is off by default)');
  AddForm('var', 'var x = 1; x', swVarDecl, '1', '!''var'' declarations are not supported by default');
  AddForm('function declaration', 'function f() { return 2; } f()', swFuncDecl, '2',
    '!''function'' declarations are not supported by default');
  AddForm('for(;;)', 'let s = 0; for (let i = 0; i < 3; i++) s += i; s', swForLoop, '3',
    '!Traditional ''for(;;)'' loops are not supported by default');
  AddForm('while', 'let n = 0; while (n < 3) n++; n', swWhileLoop, '3', '!''while'' loops are not supported by default');
  AddForm('do...while', 'let n = 0; do n++; while (n < 2); n', swWhileLoop, '2',
    '!''do...while'' loops are not supported by default');
  AddForm('loose equality', '1 == "1"', swLooseEq, 'true', '!''=='' (loose equality) is not supported by default');
  AddForm('loose inequality', '1 != "1"', swLooseEq, 'false', '!''!='' (loose inequality) is not supported by default');
  AddForm('labels', 'let r = 0; outer: for (const a of [1, 2]) { for (const b of [1, 2]) { if (b === 2) continue ' +
    'outer; r += a; } } r', swLabels, '3', '!Labeled statements are not supported by default');
  AddForm('for...in', 'const ks = []; for (const k in { a: 1, b: 2 }) ks.push(k); ks.join()', swForIn, 'a,b',
    '!''for...in'' loops are not supported by default');
  { a Module is strict whatever the profile }
  Add('sloppy this', 'case.js', 'const o = { m() { return this; } }; const m = o.m; m() === globalThis', swNonStrict,
    'true', 'false', 'true', 'false', 'false', 'false', 'true', 'false');
  Add('with', 'case.js', 'with ({ w: 6 }) w', swNonStrict,
    '6', '!''with'' statements are not allowed in strict mode', '6',
    '!''with'' statements are not allowed in strict mode', '!''with'' statements are not supported by default',
    '!''with'' statements are not allowed in strict mode', '6', '!''with'' statements are not allowed in strict mode');
  Add('arguments', 'case.js', '({ m() { return arguments.length; } }).m(1, 2)', swArgumentsObject,
    '2', '2', '2', '2', '!arguments is not defined', '!arguments is not defined', '2', '2');
  Add('Function constructor', 'case.js', 'new Function("a", "return a + 1")(1)', swFunctionCtor,
    '2', '2', '2', '2', '!Dynamic code generation is disabled', '!Dynamic code generation is disabled', '2', '2');
  { ShadowRealm is no part of the language (a proposal): its own switch in either profile }
  Add('ShadowRealm', 'case.js', 'typeof ShadowRealm', swShadowRealm,
    'undefined', 'undefined', 'function', 'function', 'undefined', 'undefined', 'function', 'function');
  { escape and unescape are on in an unrestricted profile (InstallHostFor in Goccia.Embed) }
  Add('escape and unescape', 'case.js', 'typeof escape + " " + typeof unescape', swAnnexB,
    'function function', 'function function', 'function function', 'function function',
    'undefined undefined', 'undefined undefined', 'function function', 'function function');
  { ADR 0222: HTML-like comments only under AnnexB, in Script code only, whatever the profile; without them the
    comment's '<' is refused (line 2, column 1) }
  Add('HTML-like comment', 'case.js', 'const h = 1;' + #10 + '<!-- a comment' + #10 + 'h', swAnnexB,
    '!Expected expression @2:1', '!Expected expression @2:1', '1', '!Expected expression @2:1',
    '!Expected expression @2:1', '!Expected expression @2:1', '1', '!Expected expression @2:1');
  { warning recovery is a restricted profile's: it skips a form that is off, and an unrestricted profile has every
    form on }
  Add('warning recovery', 'case.js', 'var x = 1; typeof x', swWarningUnsupported,
    'number', 'number', 'number', 'number', '!''var'' declarations are not supported by default',
    '!''var'' declarations are not supported by default', 'undefined', 'undefined');
  { run-time type checks are a restricted profile's }
  Add('strict types', 'case.ts', 'let n: number = 1; n = "s" as any; typeof n', swStrictTypes,
    'string', 'string', 'string', 'string', 'string', 'string', '!is not assignable to type',
    '!is not assignable to type');
  { ES2026 12.7: an unrestricted profile's identifiers are the standard's; GocciaScript accepts any non-ASCII
    character. The refusal names the whole character, whatever its length in UTF-8, at the column the engine counts
    in UTF-16 code units (the last case's U+1F600 before the refused one counts two) }
  Add('non-ASCII identifier', 'case.js', 'const ' + Emoji + ' = 1; ' + Emoji, swNone,
    '!SyntaxError | Unexpected character: ' + Emoji + ' @1:7', '!SyntaxError | Unexpected character: ' + Emoji + ' @1:7',
    '!SyntaxError | Unexpected character: ' + Emoji + ' @1:7', '!SyntaxError | Unexpected character: ' + Emoji + ' @1:7',
    '1', '1', '1', '1');
  Add('two-byte identifier', 'case.js', 'const ' + Copyright + ' = 1; ' + Copyright, swNone,
    '!SyntaxError | Unexpected character: ' + Copyright + ' @1:7',
    '!SyntaxError | Unexpected character: ' + Copyright + ' @1:7',
    '!SyntaxError | Unexpected character: ' + Copyright + ' @1:7',
    '!SyntaxError | Unexpected character: ' + Copyright + ' @1:7', '1', '1', '1', '1');
  Add('three-byte identifier', 'case.js', 'const ' + Snowman + ' = 1; ' + Snowman, swNone,
    '!SyntaxError | Unexpected character: ' + Snowman + ' @1:7',
    '!SyntaxError | Unexpected character: ' + Snowman + ' @1:7',
    '!SyntaxError | Unexpected character: ' + Snowman + ' @1:7',
    '!SyntaxError | Unexpected character: ' + Snowman + ' @1:7', '1', '1', '1', '1');
  Add('identifier of new characters', 'case.js', 'const ' + ClosedOmega + GraveDot + ' = 1; ' + ClosedOmega + GraveDot,
    swNone, '1', '1', '1', '1', '1', '1', '1', '1');
  Add('new combining mark as an identifier', 'case.js', 'const ' + GraveDot + ' = 1; ' + GraveDot, swNone,
    '!SyntaxError | Unexpected character: ' + GraveDot + ' @1:7',
    '!SyntaxError | Unexpected character: ' + GraveDot + ' @1:7',
    '!SyntaxError | Unexpected character: ' + GraveDot + ' @1:7',
    '!SyntaxError | Unexpected character: ' + GraveDot + ' @1:7', '1', '1', '1', '1');
  Add('identifier after a string', 'case.js', 'const s = "' + Emoji + '"; const ' + Emoji + ' = 1; ' + Emoji, swNone,
    '!SyntaxError | Unexpected character: ' + Emoji + ' @1:23',
    '!SyntaxError | Unexpected character: ' + Emoji + ' @1:23',
    '!SyntaxError | Unexpected character: ' + Emoji + ' @1:23',
    '!SyntaxError | Unexpected character: ' + Emoji + ' @1:23', '1', '1', '1', '1');
  { JSX is the recommended profile's front end; an unrestricted profile refuses its '<' (line 1, column 33) }
  Add('JSX', 'case.jsx', 'const createElement = (t) => t; <b/>', swNone,
    '!Expected expression @1:33', '!Expected expression @1:33', '!Expected expression @1:33',
    '!Expected expression @1:33', 'b', 'b', 'b', 'b');
  { a detected entry with module syntax runs as a Module, which is strict code whatever the profile }
  AddDetected('detected Module', 'export const v = 1; var x = 2; x', swVarDecl,
    '2', '2', '!''var'' declarations are not supported by default', '2');
  AddDetected('detected Module with with', 'export {};' + #10 + 'with ({ w: 6 }) w', swNonStrict,
    '!''with'' statements are not allowed in strict mode', '!''with'' statements are not allowed in strict mode',
    '!''with'' statements are not allowed in strict mode', '!''with'' statements are not allowed in strict mode');
  CheckAst('unrestricted', Default(TLangProfile), 'ok,SyntaxError,ok');
  CheckAst('restricted', RecommendedProfile, 'SyntaxError,ok,ok');
  WriteLn(Runs, ' runs, ', Failures, ' failed');
  if Failures > 0 then Halt(1);
  WriteLn('Unrestricted profile: passed');
end.
