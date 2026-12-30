program HostDataParseTest;

{ The host reads the JSON it is given with the realm's own JSON.parse, and a config or a module descriptor by its own
  properties, whatever a script of an earlier run did (#3507): a script that replaced JSON.parse, made JSON an accessor
  that counts its reads, deleted JSON, or gave Object.prototype a type, extends, modules or module changes nothing
  InjectDataGlobals, InjectInlineGlobal, a JSON module manifest, an inline virtual module's JSON descriptor or a JSON
  config gives the next run, and runs none of the script's code; a descriptor whose type is no string is refused
  without converting it. A config's empty modules or module array clears what the configs it extends define with that
  key, also in one that extends several. Prints "Host data parse: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.VM,
  TestingPascalLibrary,
  TestingPascalLibrary.FileSystem;

var
  Dir: string;

procedure Check(ACondition: Boolean; const AMessage: UnicodeString);
begin
  if not ACondition then raise Exception.Create(AMessage);
end;

procedure WriteTextFile(const Path: string; const Text: UnicodeString);
var
  F: TFileStream;
  Bytes: RawByteString;
begin
  Bytes := UTF8Encode(Text);
  F := TFileStream.Create(Path, fmCreate);
  try
    if Bytes <> '' then F.WriteBuffer(Bytes[1], Length(Bytes));
  finally
    F.Free;
  end;
end;

function NewEngine: TGocciaEngine;
var
  Err: UnicodeString;
begin
  Result := TGocciaEngine.Create;
  Result.SourceKind := gskModule;
  Result.ExposeTimers := False;
  Check(Result.PrepareHost(Err), 'prepare: ' + Err);
end;

{ what the first run did to JSON, then the host's data, then a run that reads it all back }
procedure HostDataAfter(const What, FirstRun: UnicodeString);
var
  E: TGocciaEngine;
  R: TGocciaRunResult;
  Err: UnicodeString;
begin
  E := NewEngine;
  try
    R := E.Run(UnicodeString(Dir) + '/first.js', FirstRun);
    Check(R.Ok, What + ': the first run: ' + R.ErrorMessage);
    Check(E.InjectDataGlobals('{"limit": 10, "nested": {"list": [1, "two", null]}}', '.json', 'settings.json', Err),
      What + ': InjectDataGlobals: ' + Err);
    Check(E.InjectInlineGlobal('retries', '3', Err), What + ': InjectInlineGlobal: ' + Err);
    Check(E.InjectInlineGlobal('label', 'not JSON', Err), What + ': InjectInlineGlobal of a string: ' + Err);
    Check(E.DefineManifestVirtualModules(UnicodeString(Dir) + '/manifest.json', Err),
      What + ': DefineManifestVirtualModules: ' + Err);
    Check(E.DefineInlineVirtualModule('from-inline={"type": "json", "content": {"from": "inline"}}',
      UnicodeString(Dir), Err), What + ': DefineInlineVirtualModule: ' + Err);
    Check(E.DefineInlineVirtualModule('from-inline-js={"content": "export default \"inline JavaScript\";"}',
      UnicodeString(Dir), Err), What + ': DefineInlineVirtualModule without a type: ' + Err);
    Check(E.DefineConfigVirtualModules(UnicodeString(Dir) + '/goccia.json', Err),
      What + ': DefineConfigVirtualModules: ' + Err);
    Check(E.DefineConfigVirtualModules(UnicodeString(Dir) + '/goccia-module.json', Err),
      What + ': DefineConfigVirtualModules of a module definition: ' + Err);
    R := E.Run(UnicodeString(Dir) + '/second.js',
      'import fromManifest from "from-manifest"; import fromInline from "from-inline"; ' +
      'import fromInlineJs from "from-inline-js"; import fromConfig from "from-config"; ' +
      'import fromConfigModule from "from-config-module"; ' +
      'const scriptModules = []; ' +
      'for (const name of ["from-script", "from-script-module"]) { ' +
      '  try { await import(name); scriptModules.push(name); } catch {} } ' +
      'const seen = { limit, nested, retries, label, fromManifest, fromInline, fromInlineJs, fromConfig, ' +
      '  fromConfigModule, scriptModules: scriptModules.join(" ") || "none", reads: globalThis.reads ?? 0, ' +
      '  fromScript: typeof fromScript === "undefined" ? "not injected" : fromScript }; ' +
      'const expected = { limit: 10, nested: { list: [1, "two", null] }, retries: 3, label: "not JSON", ' +
      '  fromManifest: "the manifest''s module", fromInline: { from: "inline" }, fromInlineJs: "inline JavaScript", ' +
      '  fromConfig: "the config''s module", fromConfigModule: "the config''s module definition", ' +
      '  scriptModules: "none", reads: 0, fromScript: "not injected" }; ' +
      'const text = (v) => Array.isArray(v) ? "[" + v.map(text).join(",") + "]" : ' +
      '  typeof v === "object" && v !== null ? "{" + Object.keys(v).map((k) => k + ":" + text(v[k])).join(",") + "}" : ' +
      '  typeof v + " " + String(v); ' +
      'if (text(seen) !== text(expected)) throw new Error(text(seen));');
    Check(R.Ok, What + ': the host''s data: ' + R.ErrorMessage);
  finally
    E.Free;
  end;
end;

{ a descriptor whose type is no string (an array, an object, a function, a symbol) is refused without converting it:
  the error calls no join, toString or Symbol.toPrimitive a script of an earlier run put on a prototype }
procedure TypeIsNotConverted;
var
  E: TGocciaEngine;
  R: TGocciaRunResult;
  Err: UnicodeString;
begin
  E := NewEngine;
  try
    R := E.Run(UnicodeString(Dir) + '/first.js', 'globalThis.ran = []; ' +
      'const replace = (proto, key, name) => Object.defineProperty(proto, key, { value: { [name]() { ' +
      '  ran.push(name); return "the script''s text"; } }[name], writable: true, configurable: true }); ' +
      'replace(Array.prototype, "join", "join"); replace(Object.prototype, "toString", "toString"); ' +
      'replace(Function.prototype, "toString", "Function toString"); ' +
      'replace(Symbol.prototype, "toString", "Symbol toString"); ' +
      'replace(Symbol.prototype, Symbol.toPrimitive, "Symbol.toPrimitive");');
    Check(R.Ok, 'type: the first run: ' + R.ErrorMessage);
    Check(not E.DefineInlineVirtualModule('array-type={"type": ["json"], "content": 1}', UnicodeString(Dir), Err),
      'type: an array type was taken');
    Check(Err = 'Virtual module "array-type" has a type that is not a string', 'type: the error: ' + Err);
    Check(not E.DefineInlineVirtualModule('object-type={"type": {}, "content": 1}', UnicodeString(Dir), Err),
      'type: an object type was taken');
    Check(Err = 'Virtual module "object-type" has a type that is not a string', 'type: the error: ' + Err);
    Check(not E.DefineInlineVirtualModule('number-type={"type": 7, "content": 1}', UnicodeString(Dir), Err),
      'type: a number type was taken');
    Check(Err = 'Virtual module "number-type" has an unknown type "7"', 'type: the error: ' + Err);
    Check(not E.DefineInlineVirtualModule('null-type={"type": null, "content": 1}', UnicodeString(Dir), Err),
      'type: a null type was taken');
    Check(Err = 'Virtual module "null-type" has an unknown type "null"', 'type: the error: ' + Err);
    { a function or a symbol type comes only from a JavaScript manifest }
    Check(not E.DefineModuleManifestVirtualModules(UnicodeString(Dir) + '/function-type.js', Err),
      'type: a function type was taken');
    Check(Err = 'Virtual module "function-type" has a type that is not a string', 'type: the error: ' + Err);
    Check(not E.DefineModuleManifestVirtualModules(UnicodeString(Dir) + '/symbol-type.js', Err),
      'type: a symbol type was taken');
    Check(Err = 'Virtual module "symbol-type" has a type that is not a string', 'type: the error: ' + Err);
    R := E.Run(UnicodeString(Dir) + '/second.js',
      'if (ran.length !== 0) throw new Error("the host ran " + ran.length + " of the script''s functions");');
    Check(R.Ok, 'type: ' + R.ErrorMessage);
  finally
    E.Free;
  end;
end;

{ the modules (from-one, from-two, inline-one, inline-two) a config defines, joined by spaces }
function ModulesOfConfig(const Text: UnicodeString): UnicodeString;
var
  E: TGocciaEngine;
  R: TGocciaRunResult;
  Defined: Boolean;
  Err: UnicodeString;
begin
  WriteTextFile(Dir + '/extending.json', Text);
  E := NewEngine;
  try
    E.ResultForm := grfString;
    Defined := E.DefineConfigVirtualModules(UnicodeString(Dir) + '/extending.json', Err);
    Check(Defined, Text + ': ' + Err);
    R := E.Run(UnicodeString(Dir) + '/found.js',
      'globalThis.found = []; for (const name of ["from-one", "from-two", "inline-one", "inline-two"]) { ' +
      '  try { await import(name); found.push(name); } catch {} }');
    Check(R.Ok, Text + ': ' + R.ErrorMessage);
    E.SourceKind := gskScript;
    R := E.Run(UnicodeString(Dir) + '/names.js', 'found.join(" ");');
    Check(R.Ok, Text + ': ' + R.ErrorMessage);
    Result := R.ResultText;
  finally
    E.Free;
  end;
end;

{ one config that extends two: an empty array clears both of them, and one in the first clears nothing of the second }
procedure EmptyArrayClearsExtendedConfigs;

  procedure CheckModules(const Text, Expected: UnicodeString);
  var
    Found: UnicodeString;
  begin
    Found := ModulesOfConfig(Text);
    Check(Found = Expected, Text + ': found "' + Found + '", expected "' + Expected + '"');
  end;

begin
  WriteTextFile(Dir + '/one.json', '{"modules": {"from-one": {"content": "export default 1;"}}, ' +
    '"module": "inline-one=export default 1;"}');
  WriteTextFile(Dir + '/two.json', '{"modules": {"from-two": {"content": "export default 1;"}}, ' +
    '"module": ["inline-two=export default 1;"]}');
  WriteTextFile(Dir + '/clearing-one.json', '{"extends": "./one.json", "modules": [], "module": []}');
  CheckModules('{"extends": ["./one.json", "./two.json"]}', 'from-one from-two inline-one inline-two');
  CheckModules('{"extends": ["./one.json", "./two.json"], "modules": []}', 'inline-one inline-two');
  CheckModules('{"extends": ["./one.json", "./two.json"], "module": []}', 'from-one from-two');
  CheckModules('{"extends": ["./clearing-one.json", "./two.json"]}', 'from-two inline-two');
  CheckModules('{"extends": ["./two.json", "./clearing-one.json"], "modules": {}}', 'from-two inline-two');
end;

begin
  Dir := CreateUniqueTempDir('goccia-host-data-parse-');
  try
    try
      WriteTextFile(Dir + '/manifest.json',
        '{"from-manifest": {"content": "export default \"the manifest''s module\";"}}');
      WriteTextFile(Dir + '/goccia.json',
        '{"modules": {"from-config": {"content": "export default \"the config''s module\";"}}}');
      WriteTextFile(Dir + '/function-type.js',
        'export default { "function-type": { type: () => "json", content: 1 } };' + LineEnding);
      WriteTextFile(Dir + '/symbol-type.js',
        'export default { "symbol-type": { type: Symbol("json"), content: 1 } };' + LineEnding);
      WriteTextFile(Dir + '/goccia-module.json',
        '{"module": "from-config-module=export default \"the config''s module definition\";"}');
      HostDataAfter('JSON.parse replaced',
        'JSON.parse = () => ({ fromScript: "the script''s JSON.parse ran" });');
      HostDataAfter('JSON an accessor that counts its reads',
        'const json = JSON; globalThis.reads = 0; ' +
        'Object.defineProperty(globalThis, "JSON", { get() { globalThis.reads++; return json; }, configurable: true });');
      HostDataAfter('JSON deleted', 'delete globalThis.JSON;');
      HostDataAfter('Object.prototype given type, extends, modules and module',
        'Object.prototype.type = "text"; Object.prototype.extends = "the-script-s-config.json"; ' +
        'Object.prototype.modules = { "from-script": { content: "export default 1;" } }; ' +
        'Object.prototype.module = "from-script-module=export default 2;";');
      TypeIsNotConverted;
      EmptyArrayClearsExtendedConfigs;
      WriteLn('Host data parse: passed');
    except
      on Ex: Exception do
      begin
        WriteLn('Host data parse: FAILED: ', Ex.Message);
        ExitCode := 1;
      end;
    end;
  finally
    RemoveTempTree(Dir);
  end;
end.
