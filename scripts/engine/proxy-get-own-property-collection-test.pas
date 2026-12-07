program ProxyGetOwnPropertyCollectionTest;

{ `Object.getOwnPropertyDescriptor` and `Reflect.getOwnPropertyDescriptor` on a Proxy whose trap creates a real mapped
  `arguments` object (`okArgumentsOrd`), with a single minor collection at each allocation of the run in turn
  (`GCStressAt`) and heap verification on (`GCVerify`).

  `Goccia.gc()` clears the nursery right before `new Proxy(...)`, so the proxy starts at offset 0 of the nursery.
  When `GCStressAt` triggers a minor collection on the `arguments` object allocation inside the trap, the collector
  moves the proxy out and places the mapped `arguments` object at offset 0 — the proxy's old address — without forging
  any cell layout. Before the fix, `GetOwnPropertyV` checked `ObjOf(O)^.OKind = okArgumentsOrd` after `GetOwnPropertyV0`
  through the stale local `O`, mistook the moved proxy for the new mapped `arguments` object, and replaced the
  descriptor's value with the mapped parameter (`"STALE"` instead of `"ok"`). }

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

type
  TCase = record
    Name: string;
    Source: UnicodeString;
    Expected: UnicodeString;
  end;

const
  { the most single-collection runs a case may need: its runs end once the countdown outlasts the run }
  MAX_POINTS = 20000;
  CASES: array[0..2] of TCase = (
    (Name: 'Object.getOwnPropertyDescriptor on a proxy whose trap creates mapped arguments';
     Source:
       'function mapped(x) { return arguments; }' + #10 +
       'const target = { 0: "ok" };' + #10 +
       'let keep = null;' + #10 +
       'const handler = {' + #10 +
       '  getOwnPropertyDescriptor() {' + #10 +
       '    keep = mapped("STALE");' + #10 +
       '    return { value: "ok", writable: true, enumerable: true, configurable: true };' + #10 +
       '  }' + #10 +
       '};' + #10 +
       'Goccia.gc();' + #10 +
       'const proxy = new Proxy(target, handler);' + #10 +
       'const desc = Object.getOwnPropertyDescriptor(proxy, "0");' + #10 +
       'console.log(desc.value + ":" + keep[0]);';
     Expected: 'ok:STALE'#10),
    (Name: 'Reflect.getOwnPropertyDescriptor on a proxy whose trap creates mapped arguments';
     Source:
       'function mapped(x) { return arguments; }' + #10 +
       'const target = { 0: "ok" };' + #10 +
       'let keep = null;' + #10 +
       'const handler = {' + #10 +
       '  getOwnPropertyDescriptor() {' + #10 +
       '    keep = mapped("STALE");' + #10 +
       '    return { value: "ok", writable: true, enumerable: true, configurable: true };' + #10 +
       '  }' + #10 +
       '};' + #10 +
       'Goccia.gc();' + #10 +
       'const proxy = new Proxy(target, handler);' + #10 +
       'const desc = Reflect.getOwnPropertyDescriptor(proxy, "0");' + #10 +
       'console.log(desc.value + ":" + keep[0]);';
     Expected: 'ok:STALE'#10),
    (Name: 'Object.getOwnPropertyDescriptor on a mapped arguments object still reads the live parameter';
     Source:
       'function readMapped(x) {' + #10 +
       '  x = "updated";' + #10 +
       '  return Object.getOwnPropertyDescriptor(arguments, "0").value;' + #10 +
       '}' + #10 +
       'Goccia.gc();' + #10 +
       'console.log(readMapped("initial"));';
     Expected: 'updated'#10)
  );

var
  Failed: Boolean;
  Output: TOutput;

{ the case run once for each allocation the collection can be at; False after the first failure }
function SweepCase(const C: TCase): Boolean;
var Engine: TGocciaEngine; R: TGocciaRunResult; N: Integer; Fired: Boolean; Err: UnicodeString; Prof: TLangProfile;
begin
  Result := True;
  for N := 1 to MAX_POINTS do
  begin
    Output.Text := '';
    Engine := TGocciaEngine.Create;
    try
      Engine.OnConsole := Output.Console;
      Prof := Default(TLangProfile);
      Prof.FuncDecl := True;
      Prof.NonStrict := True;
      Prof.ArgumentsObject := True;
      Engine.Profile := Prof;
      Engine.SourceKind := gskScript;
      { the host's set-up before the countdown: it counts the run's own allocations }
      if not Engine.PrepareHost(Err) then
      begin
        WriteLn(ErrOutput, 'FAIL host set-up: ', Err);
        Exit(False);
      end;
      GCStressAt := N;
      GCStress := True;
      try
        try
          R := Engine.Run('/proxy-get-own-property.js', C.Source);
        except
          on E: Exception do
          begin
            WriteLn(ErrOutput, 'FAIL ', C.Name, ', the collection at allocation ', N, ': ', E.ClassName, ': ', E.Message);
            Exit(False);
          end;
        end;
      finally
        { a countdown the run outlasted: no collection fell in it, and none at a later N will }
        Fired := not GCStress;
        GCStress := False;
        GCStressAt := 0;
      end;
      Engine.OnConsole := nil;
      if not R.Ok or (Output.Text <> C.Expected) then
      begin
        WriteLn(ErrOutput, 'FAIL ', C.Name, ', the collection at allocation ', N, ': ', R.ErrorMessage, ' ', Output.Text);
        Exit(False);
      end;
    finally
      Engine.Free;
    end;
    if not Fired then
    begin
      if N = 1 then
      begin
        WriteLn(ErrOutput, 'FAIL ', C.Name, ': the run made no allocation, so no collection was tested');
        Exit(False);
      end;
      WriteLn('ok   ', C.Name, ': a single collection at each of its ', N - 1, ' allocations');
      Exit;
    end;
  end;
  WriteLn(ErrOutput, 'FAIL ', C.Name, ': still allocating after ', MAX_POINTS, ' allocations');
  Result := False;
end;

var
  I: Integer;
begin
  Failed := False;
  Output := TOutput.Create;
  GCVerify := True;
  try
    for I := Low(CASES) to High(CASES) do
      if not SweepCase(CASES[I]) then Failed := True;
  finally
    GCVerify := False;
    Output.Free;
  end;
  if Failed then Halt(1);
end.
