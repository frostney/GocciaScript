program UnhandledRejectionListTest;

{ Goccia.Promise's FirstUnhandledOf over a list a host built itself: an entry that is no promise, and a promise that
  is not rejected, are passed over, and the first rejected promise without a handler gives its reason. The engine's
  own caller only ever passes promises that were rejected, so no script reaches the other entries. Prints
  "Unhandled rejection list: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.Promise,
  Goccia.VM;

const
  REJECTED = 'Promise.reject("the reason")';

procedure Check(Condition: Boolean; const Msg: UnicodeString);
begin
  if not Condition then raise Exception.Create(Msg);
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

procedure CheckList(Engine: TGocciaEngine; const List, Expected: UnicodeString);
var
  RunResult: TGocciaRunResult;
begin
  RunResult := Engine.Run('/list.js', 'firstUnhandled(' + List + ');');
  Check(RunResult.Ok, List + ' failed: ' + RunResult.ErrorMessage);
  Check(RunResult.ResultText = Expected, List + ' gave "' + RunResult.ResultText + '", not "' + Expected + '"');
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
    CheckList(Engine, '[' + REJECTED + ']', 'the reason');
    CheckList(Engine, '[new Map([[1, 2]]), ' + REJECTED + ']', 'the reason');
    CheckList(Engine, '[{ a: 1 }, [1], () => 1, 1, "s", undefined, ' + REJECTED + ']', 'the reason');
    CheckList(Engine, '[new Promise(() => {}), Promise.resolve("a value"), ' + REJECTED + ']', 'the reason');
    CheckList(Engine, '[canceled(Promise.reject("canceled")), ' + REJECTED + ']', 'the reason');
    CheckList(Engine, '[new Map([[1, 2]])]', 'none');
    CheckList(Engine, '[new Promise(() => {})]', 'none');
    CheckList(Engine, '[Promise.resolve("a value")]', 'none');
    CheckList(Engine, '[(() => { const p = ' + REJECTED + '; p.catch(() => {}); return p; })()]', 'none');
    CheckList(Engine, '[]', 'none');
    CheckList(Engine, 'new Map()', 'none');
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
