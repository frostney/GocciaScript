program UnhandledRejectionListTest;

{ Goccia.Promise's FirstUnhandledOf over the rejections a host takes since a mark (RejectionMark, TakeRejections), as
  the test runner does for each test: a promise that was handled since, or whose report was canceled, is passed over,
  and the first rejected promise without a handler gives its reason, the next call the next one's; a value that is no
  such list has none. Prints "Unhandled rejection list: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.Promise,
  Goccia.VM;

const
  REJECTED = 'Promise.reject("the reason");';

procedure Check(Condition: Boolean; const Msg: UnicodeString);
begin
  if not Condition then raise Exception.Create(Msg);
end;

{ mark(): the host's mark }
function Mark(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := MkInt(RejectionMark);
  Result := True;
end;

{ takeSince(mark): the rejections tracked since then }
function TakeSince(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := TakeRejections(IntOf(Args[1]));
  Result := True;
end;

{ firstUnhandled(list): the reason FirstUnhandledOf gives, or "none" }
function FirstUnhandled(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var
  Reason: TValue;
begin
  Reason := VUndefined;
  if (Argc >= 1) and FirstUnhandledOf(Args[1], Reason) then Res := Reason
  else Res := StrFromUnicode('none');
  Result := True;
end;

{ canceled(promise): the promise, its report marked as canceled }
function Canceled(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := VUndefined;
  if Argc >= 1 then
  begin
    MarkRejectionNotified(Args[1], True);
    Res := Args[1];
  end;
  Result := True;
end;

procedure CheckSource(Engine: TGocciaEngine; const Source, Expected: UnicodeString);
var
  RunResult: TGocciaRunResult;
begin
  RunResult := Engine.Run('/list.js', Source);
  Check(RunResult.Ok, Source + ' failed: ' + RunResult.ErrorMessage);
  Check(RunResult.ResultText = Expected, Source + ' gave "' + RunResult.ResultText + '", not "' + Expected + '"');
end;

{ what the first unhandled one is of those Source rejects after a mark; the list keeps none it gave out }
procedure CheckList(Engine: TGocciaEngine; const Source, Expected: UnicodeString);
begin
  CheckSource(Engine, '(() => { const m = mark(); ' + Source + ' const list = takeSince(m); ' +
    'return firstUnhandled(list) + ", then " + firstUnhandled(takeSince(m)); })();', Expected + ', then none');
end;

procedure CheckLists;
var
  Engine: TGocciaEngine;
  ErrorText: UnicodeString;
begin
  Engine := TGocciaEngine.Create;
  try
    Engine.ResultForm := grfString;
    Check(Engine.PrepareHost(ErrorText), ErrorText);
    Check(InjectGlobalBinding('firstUnhandled', NewNativeFunction(@FirstUnhandled, 'firstUnhandled', 1)),
      'could not install firstUnhandled');
    Check(InjectGlobalBinding('canceled', NewNativeFunction(@Canceled, 'canceled', 1)),
      'could not install canceled');
    Check(InjectGlobalBinding('mark', NewNativeFunction(@Mark, 'mark', 0)), 'could not install mark');
    Check(InjectGlobalBinding('takeSince', NewNativeFunction(@TakeSince, 'takeSince', 1)),
      'could not install takeSince');
    CheckList(Engine, REJECTED, 'the reason');
    CheckList(Engine, REJECTED + ' Promise.reject("a later one");', 'the reason');
    CheckList(Engine, 'new Promise(() => {}); Promise.resolve("a value"); ' + REJECTED, 'the reason');
    CheckList(Engine, 'canceled(Promise.reject("canceled")); ' + REJECTED, 'the reason');
    { handled while others were tracked before and after it, in either order }
    CheckList(Engine, 'const p = Promise.reject("handled"); ' + REJECTED + ' p.catch(() => {});', 'the reason');
    CheckList(Engine, 'const p = [0, 1, 2, 3].map((i) => Promise.reject(i)); p[1].catch(() => {}); ' +
      'p[0].catch(() => {}); p[3].catch(() => {});', '2');
    CheckList(Engine, 'const p = [0, 1, 2].map((i) => Promise.reject(i)); for (const q of p) q.catch(() => {});',
      'none');
    { a list of many segments, all but one in the middle handled }
    CheckList(Engine, 'const p = Array.from({ length: 5000 }, (_, i) => Promise.reject(i)); ' +
      'for (const q of p) if (q !== p[3333]) q.catch(() => {});', '3333');
    CheckList(Engine, 'canceled(Promise.reject("canceled"));', 'none');
    CheckList(Engine, '', 'none');
    { asked again, a list goes on behind the one it gave, over its segments too }
    CheckSource(Engine, '(() => { const m = mark(); const p = Array.from({ length: 700 }, (_, i) => Promise.reject(i)); ' +
      'for (const q of p) if (q !== p[1] && q !== p[600]) q.catch(() => {}); const list = takeSince(m); ' +
      'return [1, 2, 3].map(() => firstUnhandled(list)).join(); })();', '1,600,none');
    { a rejection from before the mark is not of the list }
    CheckSource(Engine, '(() => { const early = Promise.reject("early"); const m = mark(); ' + REJECTED +
      ' early.catch(() => {}); return firstUnhandled(takeSince(m)); })();', 'the reason');
    CheckSource(Engine, 'firstUnhandled([Promise.reject("in an array")]);', 'none');
    CheckSource(Engine, 'firstUnhandled(new Map());', 'none');
  finally
    Engine.Free;
  end;
end;

begin
  try
    CheckLists;
    WriteLn('Unhandled rejection list: passed');
  except
    on E: Exception do
    begin
      WriteLn('Unhandled rejection list: FAILED: ', E.Message);
      Halt(1);
    end;
  end;
end.
