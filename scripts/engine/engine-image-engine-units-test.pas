program EngineImageEngineUnitsTest;

{ An engine template gets an image in a program linked against the engine target's units, not only the runner's
  (ADR 0274, #2981). The image compares three builds word by word, so a byte an engine keeps that its build left as it
  was on the stack refuses it: a compiled regular expression's start check kept its record's padding, which differed
  between the capture's build threads in a program linked against the engine target's units. For the default
  settings, a deterministic engine and one without timers, the template must be available, and the engine it gives
  must run a script that compiles and runs regular expressions and still be a clone after it (a setting the image does
  not match would have built it in PrepareHost). Prints
  "Engine image on the engine units: passed". }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,
  Goccia.Core,
  Goccia.Embed;

const
  SCRIPT = 'if (!/^(?:a|b)+c$/.test("abac")) throw new Error("test");' + LineEnding +
    'if ("x1y22z".replace(/\d+/g, "") !== "xyz") throw new Error("replace");' + LineEnding +
    'if (!/[é-ÿ]/u.test("café")) throw new Error("class");' + LineEnding;

procedure Check(ACondition: Boolean; const AMessage: UnicodeString);
begin
  if not ACondition then raise Exception.Create(AMessage);
end;

procedure CheckSettings(const What: UnicodeString; const Settings: TGocciaHostSettings);
var
  T: TGocciaEngineTemplate;
  E: TGocciaEngine;
  R: TGocciaRunResult;
begin
  T := TGocciaEngineTemplate.Create(Settings);
  try
    Check(T.Available, What + ': no image: ' + T.Reason);
    E := T.NewEngine;
    try
      R := E.Run('/main.js', SCRIPT);
      Check(R.Ok, What + ': ' + R.ErrorMessage);
      Check(E.Cloned, What + ': the engine was built, not cloned');
    finally
      E.Free;
    end;
  finally
    T.Free;
  end;
end;

var
  S: TGocciaHostSettings;
begin
  {$IF DEFINED(CPU64) AND (DEFINED(LINUX) OR DEFINED(DARWIN))}
  CheckSettings('default', DefaultHostSettings);
  S := DefaultHostSettings;
  S.Deterministic := True;
  CheckSettings('deterministic', S);
  S := DefaultHostSettings;
  S.ExposeTimers := False;
  CheckSettings('without timers', S);
  {$ENDIF}
  WriteLn('Engine image on the engine units: passed');
end.
