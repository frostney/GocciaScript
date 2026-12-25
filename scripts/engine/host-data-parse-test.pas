program HostDataParseTest;

{ The host reads the JSON it is given with the realm's own JSON.parse, and a config or a module descriptor by its own
  properties, whatever a script of an earlier run did (#3507): a script that replaced JSON.parse, made JSON an accessor
  that counts its reads, deleted JSON, or gave Object.prototype a type, extends, modules or module changes nothing
  InjectDataGlobals, InjectInlineGlobal, a JSON module manifest, an inline virtual module's JSON descriptor or a JSON
  config gives the next run, and runs none of the script's code. Prints "Host data parse: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.VM;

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
      'const text = (v) => typeof v === "object" && v !== null ? "{" + Object.keys(v).map((k) => k + ":" + text(v[k])).join(",") + "}" : String(v); ' +
      'if (text(seen) !== text(expected)) throw new Error(text(seen));');
    Check(R.Ok, What + ': the host''s data: ' + R.ErrorMessage);
  finally
    E.Free;
  end;
end;

begin
  Dir := IncludeTrailingPathDelimiter(GetTempDir(False)) + 'goccia-host-data-parse-' + IntToStr(GetProcessID);
  try
    try
      Check(ForceDirectories(Dir), 'cannot make ' + UnicodeString(Dir));
      WriteTextFile(Dir + '/manifest.json',
        '{"from-manifest": {"content": "export default \"the manifest''s module\";"}}');
      WriteTextFile(Dir + '/goccia.json',
        '{"modules": {"from-config": {"content": "export default \"the config''s module\";"}}}');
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
      WriteLn('Host data parse: passed');
    except
      on Ex: Exception do
      begin
        WriteLn('Host data parse: FAILED: ', Ex.Message);
        ExitCode := 1;
      end;
    end;
  finally
    DeleteFile(Dir + '/manifest.json');
    DeleteFile(Dir + '/goccia.json');
    DeleteFile(Dir + '/goccia-module.json');
    RemoveDir(Dir);
  end;
end.
