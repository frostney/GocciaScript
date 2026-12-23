program ChargeCutNurseryTest;

{ A run that creeps up to its memory limit keeps every young value it stores, with heap verification on (`GCVerify`).

  A structure charge (a new property key, a new shape) that takes the heap past the ceiling cuts the nursery's bound to
  its top, so that the next allocation collects (`HeapNativeCharge`). `AllocCell` measured "more than 1/16 of the
  nursery" against that cut bound: when the nursery held under 512 bytes, a 32-byte accessor counted as big and was born
  in old space with no collection. Only arrays and objects born there are remembered, so the collector never updated
  the accessor's getter, which was still in the nursery, and the getter dangled after the next minor collection.

  Each run defines a getter under a new key until the limit refuses, which puts the key's charge between the getter's
  allocation and the accessor's. Where the charge falls depends on the ceiling, so the runs sweep it. The verifier ends
  the process (exit code 70) at an old cell that points into the nursery and is not remembered. }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,
  Goccia.Core,
  Goccia.Embed;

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
  { above what the built-ins take on every target, so that each run has room to creep up to the limit }
  FIRST_CEILING = 3 * 1024 * 1024;
  CEILING_STEP = 1000;
  CEILINGS = 32;
  SOURCE: UnicodeString =
    'for (let i = 0; ; i++) {' + #10 +
    '  Object.defineProperty({}, "g" + i, { get() { return i; }, configurable: true });' + #10 +
    '  if (i === 100) console.log("creeping");' + #10 +
    '}';

var
  Output: TOutput;

function RunUnder(Ceiling: Int64): Boolean;
var Engine: TGocciaEngine; R: TGocciaRunResult; Prof: TLangProfile;
begin
  Output.Text := '';
  Engine := TGocciaEngine.Create;
  try
    Engine.OnConsole := Output.Console;
    Prof := Default(TLangProfile);
    Prof.ForLoop := True;
    Engine.Profile := Prof;
    Engine.SourceKind := gskScript;
    Engine.MaxMemory := Ceiling;
    R := Engine.Run('/charge-cut-nursery.js', SOURCE);
    Engine.OnConsole := nil;
    { the limit ends the run, after it has had room to creep up to it }
    Result := not R.Ok and (Pos('exceeds the configured memory limit', R.ErrorMessage) > 0) and
      (Output.Text = 'creeping'#10);
    if not Result then
      WriteLn(ErrOutput, 'FAIL a limit of ', Ceiling, ' bytes: ', R.ErrorMessage, ' ', Output.Text);
  finally
    Engine.Free;
  end;
end;

var
  I: Integer;
  Failed: Boolean;
begin
  Failed := False;
  Output := TOutput.Create;
  GCVerify := True;
  try
    for I := 0 to CEILINGS - 1 do
      if not RunUnder(FIRST_CEILING + Int64(I) * CEILING_STEP) then Failed := True;
  finally
    GCVerify := False;
    Output.Free;
  end;
  if Failed then Halt(1);
  WriteLn('ok   getters defined up to ', CEILINGS, ' memory limits, each verified at every collection');
end.
