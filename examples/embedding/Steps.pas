{ Three steps in Free Pascal: run a line of JavaScript, give the script a function, and call one of the script's. The first
  page of gocciascript.dev shows what follows each `step` comment.

  docs/embedding.md says how to build a program with the engine. }
program Steps;

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,

  Goccia.Embed;

{ step: say }
procedure Say(const AValues: IGocciaValues; AData: Pointer;
  const AThis: TGocciaHandle;
  const AArgs: array of TGocciaHandle;
  var AResult: TGocciaHandle);
begin
  if Length(AArgs) = 0 then
    AValues.ThrowError('TypeError', 'say expects a text');
  WriteLn('The script says: ', AValues.ToText(AArgs[0]));
end;

{ step: }
var
  Engine: TGocciaEngine;
  Values: IGocciaValues;
  Answer, Shout, Text: TGocciaHandle;
begin
  { step: run }
  Engine := TGocciaEngine.Create;
  Engine.TimeoutMs := 500;
  Engine.ResultForm := grfValue;
  Values := Engine.Values;

  Answer := Engine.Run('answer.js', '6 * 7').Value;
  WriteLn(Values.ToText(Answer));

  { step: say }
  Values.DefineGlobal('say',
    Values.NewFunction('say', 1, Say, nil, nil));

  Engine.Run('say.js', 'say("good morning")');

  { step: shout }
  Shout := Engine.Run('shout.js',
    '(text) => text.toUpperCase()').Value;
  Text := Values.Call(Shout, Values.Undefined,
    [Values.NewString('coffee')]);

  WriteLn(Values.ToText(Text));

  { step: }
  Engine.Free;
end.
