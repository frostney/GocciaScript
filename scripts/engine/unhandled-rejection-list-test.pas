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

procedure Check(ACondition: Boolean; const AMessage: UnicodeString);
begin
  if not ACondition then raise Exception.Create(AMessage);
end;

{ firstUnhandled(list): the reason FirstUnhandledOf gives, or "none" }
function FirstUnhandled(AArgs: PValue; AArgc: Integer; var AResult: TValue): Boolean;
var
  Reason: TValue;
begin
  Reason := VUndefined;
  if (AArgc >= 1) and FirstUnhandledOf(AArgs[1], Reason) then AResult := Reason
  else AResult := StrFromUnicode('none');
  Result := True;
end;

procedure CheckList(AEngine: TGocciaEngine; const AList, AExpected: UnicodeString);
var
  RunResult: TGocciaRunResult;
begin
  RunResult := AEngine.Run('/list.js', 'firstUnhandled(' + AList + ');');
  Check(RunResult.Ok, AList + ' failed: ' + RunResult.ErrorMessage);
  Check(RunResult.ResultText = AExpected, AList + ' gave "' + RunResult.ResultText + '", not "' + AExpected + '"');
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
    CheckList(Engine, '[' + REJECTED + ']', 'the reason');
    CheckList(Engine, '[new Map([[1, 2]]), ' + REJECTED + ']', 'the reason');
    CheckList(Engine, '[{ a: 1 }, [1], () => 1, 1, "s", undefined, ' + REJECTED + ']', 'the reason');
    CheckList(Engine, '[new Promise(() => {}), Promise.resolve("a value"), ' + REJECTED + ']', 'the reason');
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
