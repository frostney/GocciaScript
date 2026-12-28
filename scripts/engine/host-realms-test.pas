program HostRealmsTest;

{ Goccia.HostAPI CreateHostRealm gives an engine further realms with the host's web globals of their own, for an
  embedder that shows documents beside each other: their classes and prototypes are not the first realm's, what one
  makes is known to the others where the web platform says so (a Blob), and they have neither timers, fetch nor the
  Goccia object. A realm made in the middle of a run charges no instruction to it, and leaves the running realm and
  its roots old. One that cannot be made (no host yet, a bare one, too many) leaves the engine usable, and so do realms
  that pass the memory limit, which end a run that asks for them again and again. CI runs it with the set-up deferred
  and eager (GOCCIA_LAZY_SETUP=0), and with a nursery so small that values move all the time (GOCCIA_NURSERY_KB=16).
  Prints "host realms: ok". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Math,
  SysUtils,

  Goccia.Core,
  Goccia.Embed,
  Goccia.HostAPI,
  Goccia.Instructions,
  Goccia.VM;

var
  { what the last newRealm call left: the running realm before and after it, and the registered roots left young }
  RealmBefore, RealmAfter, YoungLeft: Integer;
  { what the first newRealm call that was refused left in the heap, -1 until one was }
  RefusalLeft: Int64;

procedure Check(const ACondition: Boolean; const AMessage: UnicodeString);
begin
  if not ACondition then raise Exception.Create(AMessage);
end;

{ what the engine holds that something reaches }
function HeldNow: Int64;
begin
  CollectMinor;
  CollectMajor;
  Result := HeapUsedBytes + HeapNativeBytes;
end;

{ newRealm(): the global object of a further realm }
function Host_NewRealm(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var
  I, R: Integer;
  Before: Int64;
begin
  RealmBefore := CurRealm;
  if RefusalLeft < 0 then Before := HeldNow;
  Result := CreateHostRealm(R);
  RealmAfter := CurRealm;
  if not Result then
  begin
    if RefusalLeft < 0 then RefusalLeft := Max(0, HeldNow - Before);
    Exit;
  end;
  SwitchRealm(R);
  Res := GlobalObj;
  YoungLeft := 0;
  for I := 0 to ExtraRootCount - 1 do
    if IsPtr(ExtraRoots[I]^) and GCIsYoung(PtrOf(ExtraRoots[I]^)) then Inc(YoungLeft);
  SwitchRealm(RealmBefore);
end;

procedure AddNewRealm(const AEngine: TGocciaEngine);
var
  Err: UnicodeString;
begin
  Check(AEngine.PrepareHost(Err), 'prepare: ' + Err);
  DefineNative(GlobalObj, 'newRealm', @Host_NewRealm, 0);
end;

function NewEngine(const AIsBare: Boolean = False): TGocciaEngine;
var
  Profile: TLangProfile;
begin
  Result := TGocciaEngine.Create;
  Result.ResultForm := grfString;
  Profile := Result.Profile;
  Profile.FunctionCtor := True;
  Profile.ShadowRealm := True;
  Result.Profile := Profile;
  Result.Bare := AIsBare;
  AddNewRealm(Result);
end;

procedure CheckText(const AEngine: TGocciaEngine; const AWhat, ASource, AExpected: UnicodeString);
var
  R: TGocciaRunResult;
begin
  R := AEngine.Run('host-realms.js', ASource);
  Check(R.Ok, AWhat + ': ' + R.ErrorMessage);
  Check(R.ResultText = AExpected, AWhat + ': ' + R.ResultText + ' instead of ' + AExpected);
end;

procedure CheckGlobals;
var
  Engine: TGocciaEngine;
begin
  Engine := NewEngine;
  try
    { asked before there is another realm: its answer waits in the engine's one queue }
    CheckText(Engine, 'a request waits', 'globalThis.early = null; globalThis.a = undefined;' +
      'fetch("data:text/plain,early").then((r) => r.text()).then((t) => { early = t; }); newRealm(); String(early);', 'null');
    CheckText(Engine, 'a request that waits as a realm is made still settles', 'early;', 'early');
    CheckText(Engine, 'the web globals of a further realm are its own',
      'const names = ["Object", "URL", "URLSearchParams", "TextEncoder", "TextDecoder", "DOMException", "Headers", "Response",' +
      '  "Blob", "File", "EventTarget", "Event", "CustomEvent", "AbortController", "AbortSignal", "structuredClone",' +
      '  "queueMicrotask", "atob", "btoa", "console", "performance"];' +
      'globalThis.a = newRealm(); globalThis.b = newRealm();' +
      'names.filter((n) => a[n] === undefined || a[n] === globalThis[n] || a[n] === b[n]).join();', '');
    Check(RealmBefore = RealmAfter, 'the running realm is the caller''s again');
    Check(YoungLeft = 0, 'the new realm''s registered roots are old');
    CheckText(Engine, 'a further realm has no timers, no fetch and no Goccia object',
      '["setTimeout", "setInterval", "clearTimeout", "fetch", "Goccia"].filter((n) => n in a).join();', '');
    CheckText(Engine, 'its functions work with its own classes',
      'a.Function(''const u = new URL("../x?q=1", "http://host.test/a/b"); const r = new Response("hi", { headers: { a: "b" } });' +
      '  let name = ""; try { atob("*"); } catch (e) { name = e.name + (e instanceof DOMException); }' +
      '  const c = structuredClone({ at: new Date(5), m: new Map([[1, 2]]) });' +
      '  return [u.href, u.searchParams.get("q"), r.headers.get("a"), name, new TextDecoder().decode(new TextEncoder().encode("é")),' +
      '    c.at instanceof Date, c.m.get(1), typeof performance.now(), Object.getPrototypeOf(u) === URL.prototype].join();'')();',
      'http://host.test/x?q=1,1,b,InvalidCharacterErrortrue,é,true,2,number,true');
    CheckText(Engine, 'an object of one realm is not an instance in another, and a clone is one of the realm that clones',
      '[new a.URL("http://x.test") instanceof URL, a.structuredClone(new Date(1)) instanceof a.Date,' +
      '  a.structuredClone([1]) instanceof Array, a.structuredClone([1]) instanceof a.Array].join();',
      'false,true,false,true');
    CheckText(Engine, 'a Blob of one realm is a Blob to another',
      '(await new a.Response(new Blob(["one"])).text()) + (await new Response(new a.Blob(["two"])).text());', 'onetwo');
    CheckText(Engine, 'its AbortSignal.timeout waits in the engine''s timers, which a run ends after',
      'globalThis.aborted = null; { const s = a.AbortSignal.timeout(5);' +
      '  s.addEventListener("abort", () => { aborted = s.reason; }); } String(aborted);', 'null');
    CheckText(Engine, 'its AbortSignal.timeout aborts', '[aborted?.name, aborted instanceof a.DOMException].join();',
      'TimeoutError,true');
    { with the class groups of the further realms built, which leave the engine's one fetch to the first realm }
    CheckText(Engine, 'the first realm''s fetch is asked',
      'globalThis.fetched = null; fetch("data:text/plain,still").then((r) => r.text()).then((t) => { fetched = t; }); String(fetched);',
      'null');
    CheckText(Engine, 'the first realm''s fetch still settles', 'fetched;', 'still');
    CheckText(Engine, 'what a realm changes stays its own',
      'a.Array.prototype.push = 1; a.URL.prototype.x = 1; [typeof [].push, typeof b.Array.prototype.push, "x" in b.URL.prototype].join();',
      'function,function,false');
    CheckText(Engine, 'a further realm keeps ShadowRealm where the first one does',
      '[typeof a.ShadowRealm, a.ShadowRealm === ShadowRealm].join();', 'function,false');
    { the engine has one list of rejected promises, which the first realm hears of }
    CheckText(Engine, 'a further realm has no handler that is never called',
      '["onunhandledrejection", "onrejectionhandled"].map((n) => [n in globalThis, n in a].join()).join();',
      'true,false,true,false');
    CheckText(Engine, 'its rejected promises are the first realm''s to hear of',
      'globalThis.heard = []; onunhandledrejection = (e) => { heard.push(e.reason); e.preventDefault(); };' +
      'a.Function(''Promise.reject("a")'')(); String(heard);', '');
    CheckText(Engine, 'and it has heard of them', 'onunhandledrejection = null; String(heard);', 'a');
  finally
    Engine.Free;
  end;
end;

{ what the preludes hand each other is not looked up where a script can put a value of its own }
procedure CheckPolluted;
var
  Engine: TGocciaEngine;
begin
  Engine := NewEngine;
  try
    CheckText(Engine, 'a further realm made of a polluted one is whole',
      'for (const name of ["furtherRealm", "timers", "bare"]) Object.prototype[name] = 1;' +
      'const b = newRealm(); [new Headers([["a", "b"]]).get("a"), typeof fetch, new b.Headers([["a", "c"]]).get("a"),' +
      '  typeof b.fetch, typeof b.console].join();', 'b,function,c,undefined,object');
  finally
    Engine.Free;
  end;
end;

{ made in the middle of a run: no instruction is charged for it }
procedure CheckInRun;
const
  LOOP = '{ let n = 0; for (const x of [1, 2, 3]) n += x; }';
var
  Engine: TGocciaEngine;
  Plain, WithRealm: TGocciaRunResult;
begin
  Engine := NewEngine;
  try
    Engine.MeasureInstructions := True;
    Plain := Engine.Run('plain.js', '(() => 1)(); ' + LOOP);
    WithRealm := Engine.Run('with-realm.js', 'newRealm(); ' + LOOP);
    Check(Plain.Ok and WithRealm.Ok, 'the runs: ' + Plain.ErrorMessage + WithRealm.ErrorMessage);
    Check(Abs(Int64(WithRealm.InstructionCount) - Int64(Plain.InstructionCount)) < 64,
      'a realm charges nothing to the run that makes it: ' + UnicodeString(IntToStr(Plain.InstructionCount)) + ' and ' +
      UnicodeString(IntToStr(WithRealm.InstructionCount)));
  finally
    Engine.Free;
  end;
end;

{ what the engine holds once more realms were asked for under its limit than a run may be refused in a row }
function HeldAfterRefusals(const AEngine: TGocciaEngine): Int64;
var
  R: TGocciaRunResult;
begin
  R := AEngine.Run('refused-again.js', 'for (const i of Array(200).keys()) { try { newRealm(); } catch { } }');
  Check(R.Aborted = gaMemoryLimit, 'refusals in a row end the run: ' + R.ErrorMessage);
  Result := HeldNow;
end;

procedure CheckRefusals;
var
  Engine: TGocciaEngine;
  Refused: TGocciaRunResult;
  R, Made, Templates: Integer;
  Before, Held, Kept: Int64;
begin
  Engine := TGocciaEngine.Create;
  try
    Check(not CreateHostRealm(R), 'no realm before the host''s globals are there');
    Pending := VUndefined;
  finally
    Engine.Free;
  end;
  Engine := NewEngine(True);
  try
    CheckText(Engine, 'a bare host has no web globals to give',
      'let error = null; try { newRealm(); } catch (e) { error = e; } [error instanceof TypeError, error.message].join();',
      'true,the host has no globals to give another realm');
  finally
    Engine.Free;
  end;
  Engine := NewEngine;
  try
    CheckText(Engine, 'more realms than there can be are refused, and the engine goes on',
      'let made = 0, error = null; try { for (const i of Array(200).keys()) { newRealm(); made++; } } catch (e) { error = e; }' +
      '[made, error instanceof RangeError, error.message, new URL("http://x.test").host].join();',
      '127,true,too many realms,x.test');
  finally
    Engine.Free;
  end;
  { the memory limit: what the engine holds and more by steps, so the limit is met after different realms }
  for Made := 0 to 3 do
  begin
    Engine := NewEngine;
    try
      Before := HeldNow;
      RefusalLeft := -1;
      Engine.MaxMemory := HeapUsedBytes + HeapChargedExternalBytes + (Made + 1) * 512 * 1024;
      if Made = 0 then
      begin
        CheckText(Engine, 'a realm that does not fit is the limit''s RangeError',
          'let error = null; try { newRealm(); } catch (e) { error = e; }' +
          '[error instanceof RangeError, /memory limit/.test(error.message)].join();', 'true,true');
        Templates := TemplateMark;
        Kept := HeldAfterRefusals(Engine) - Before;
        { (the layouts of its objects, which are the engine's, and which the next realm uses again) }
        Check(Kept < 256 * 1024, 'the realms that did not fit left ' + UnicodeString(IntToStr(Kept)) + ' bytes');
        Check(TemplateMark - Templates < 16, 'realms that cannot fit are set up again and again: ' +
          UnicodeString(IntToStr(TemplateMark - Templates)) + ' functions');
      end;
      { (a realm's set-up holds the limit back, and what the realm keeps counts for the code after it) }
      Refused := Engine.Run('refused.js', 'for (const i of Array(40).keys()) newRealm();');
      Check(not Refused.Ok and ((Refused.Aborted = gaMemoryLimit) or (Pos('memory limit', Refused.ErrorMessage) > 0)),
        'realms over the memory limit end the run: ' + Refused.ErrorMessage);
      Check(RealmBefore = RealmAfter, 'the running realm after the last one is the caller''s');
      { the first one that did not fit was set up and dropped, after the realms that did }
      Check((RefusalLeft >= 0) and (RefusalLeft < 256 * 1024), 'the first realm that did not fit left ' +
        UnicodeString(IntToStr(RefusalLeft)) + ' bytes');
      { what is asked for after that keeps nothing: refused again and again, the heap and the objects' layouts stay as they are }
      Held := HeldAfterRefusals(Engine);
      Kept := HeldAfterRefusals(Engine) - Held;
      Check(Kept < 64 * 1024, 'realms that did not fit kept ' + UnicodeString(IntToStr(Kept)) + ' bytes');
      Engine.MaxMemory := 256 * 1024 * 1024;
      CheckText(Engine, 'the engine goes on after a realm that did not fit, with a realm that does',
        '[new URL("http://x.test").host, typeof newRealm().URL].join();', 'x.test,function');
    finally
      Engine.Free;
    end;
  end;
end;

{ each engine of a thread keeps what it needs to make further realms: a bare one beside a whole one, and clones }
procedure CheckEngines;
const
  ASK = '(() => { try { return typeof newRealm().URL; } catch (e) { return e.message; } })();';
var
  Bare, Clone, Whole: TGocciaEngine;
  Settings: TGocciaHostSettings;
  Template: TGocciaEngineTemplate;
begin
  Whole := nil;
  Bare := nil;
  Clone := nil;
  Template := nil;
  try
    Whole := NewEngine;
    Bare := NewEngine(True);
    CheckText(Whole, 'a whole engine beside a bare one', ASK, 'function');
    CheckText(Bare, 'a bare engine beside a whole one', ASK, 'the host has no globals to give another realm');
    CheckText(Whole, 'the whole engine again', ASK, 'function');
    Settings := DefaultHostSettings;
    Template := TGocciaEngineTemplate.Create(Settings);
    Clone := Template.NewEngine;
    Clone.ResultForm := grfString;
    AddNewRealm(Clone);
    CheckText(Clone, 'an engine from a template', ASK, 'function');
    CheckText(Bare, 'the bare engine again', ASK, 'the host has no globals to give another realm');
  finally
    Clone.Free;
    Template.Free;
    Bare.Free;
    Whole.Free;
  end;
end;

begin
  try
    CheckGlobals;
    CheckEngines;
    CheckPolluted;
    CheckInRun;
    CheckRefusals;
    WriteLn('host realms: ok');
  except
    on E: Exception do
    begin
      WriteLn(ErrOutput, 'host realms: ', E.Message);
      Halt(1);
    end;
  end;
end.
