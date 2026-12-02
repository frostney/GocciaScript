program ConsecutiveEnginesGCStressTest;

{ Engines created one after another on one thread, every one under GCStress (#2549). A collection at any allocation,
  the next engine's set-up included, scans only that engine's state: the previous engine's realm slots and registered
  roots are cleared when it ends, and Goccia.Weak's state unregisters its roots before it is freed. Each run uses weak
  references, a finalization registry, typed arrays and a module, which reach those roots. }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes,
  SysUtils,
  Goccia.Core,
  Goccia.Embed,
  Goccia.HostAPI;

type
  TOutput = class
  public
    Text: UnicodeString;
    procedure Console(const Method, Line: UnicodeString);
  end;

procedure TOutput.Console(const Method, Line: UnicodeString);
begin
  Text := Text + Line + #10;
end;

const
  ENGINES = 4;
  SOURCE =
    'const target = { name: "target" };' + #10 +
    'const ref = new WeakRef(target);' + #10 +
    'const registry = new FinalizationRegistry(() => {});' + #10 +
    'registry.register({ dropped: true }, "held");' + #10 +
    'const bytes = new Uint8Array([1, 2, 3]);' + #10 +
    'const floats = new Float64Array(bytes);' + #10 +
    'const map = new WeakMap([[target, 1]]);' + #10 +
    'console.log(ref.deref().name, floats[2], map.get(target), [...bytes].join(""));';

var
  Engine: TGocciaEngine;
  Output: TOutput;
  R: TGocciaRunResult;
  I: Integer;
  Failed: Boolean;
begin
  Failed := False;
  Output := TOutput.Create;
  try
    GCStress := True;
    try
      for I := 1 to ENGINES do
      begin
        Output.Text := '';
        Engine := TGocciaEngine.Create;
        try
          Engine.SourceKind := gskModule;
          Engine.OnConsole := Output.Console;
          R := Engine.Run('/engine-' + IntToStr(I) + '.mjs', SOURCE);
          if not R.Ok or (Output.Text <> 'target 3 1 123'#10) then
          begin
            WriteLn(ErrOutput, 'FAIL engine ', I, ': ', R.ErrorMessage, ' ', Output.Text);
            Failed := True;
          end;
          Engine.OnConsole := nil;
        finally
          Engine.Free;
        end;
      end;
    finally
      GCStress := False;
    end;
  finally
    Output.Free;
  end;
  if Failed then Halt(1);
  WriteLn('ok   ', ENGINES, ' engines one after another on one thread, every one under GCStress');
end.
