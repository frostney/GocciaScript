program NewFieldInitCollectionTest;

{ `new C(...)` of a class with instance fields, with a single minor collection at each allocation of the run in
  turn (GCStressAt), and the heap verified (GCVerify: the emptied nursery is poisoned, so a stale pointer into it
  meets a header no cell has). The class is made by the run, so its constructor is young when it is constructed.

  The construct pushed the constructor's frame, which allocates for a rest parameter or an arguments object, and
  then looked up the field initializer through its local copy of the constructor. A collection at that allocation
  moved the constructor, the lookup read the moved cell's old place, found no initializer and skipped the fields,
  and the constructor's `this.#x = ...` threw "Private field #x is not accessible" (#2641, #2655). Collecting at
  every allocation (GCStress alone) never showed it: it tenures each object at the allocation after its own, so the
  constructor, young in a normal run, was already old when the construct copied it. }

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
    { the whole language (Default(TLangProfile)), for `arguments`, which the recommended profile leaves out }
    Unrestricted: Boolean;
  end;

const
  { the most single-collection runs a case may need: its runs end once the countdown outlasts the run }
  MAX_POINTS = 20000;
  CASES: array[0..4] of TCase = (
    (Name: 'a rest parameter, at top level';
     Source: 'class C { #x; y = 1; constructor(...a) { this.#x = a.length; } get x() { return this.#x + this.y; } }' + #10 +
       'console.log(new C(1, 2).x);';
     Expected: '3'#10; Unrestricted: False),
    (Name: 'a rest parameter, inside a function';
     Source: 'const f = () => {' + #10 +
       '  class C { #x; constructor(...a) { this.#x = a.length; } get x() { return this.#x; } }' + #10 +
       '  return new C(1, 2, 3).x;' + #10 +
       '};' + #10 +
       'console.log(f());';
     Expected: '3'#10; Unrestricted: False),
    (Name: 'a class expression with a static block';
     Source: 'const C = class { static n = 0; #x = 0; static { this.n = 5; } constructor(...a) { this.#x = a.length + C.n; } get x() { return this.#x; } };' + #10 +
       'console.log(new C(1, 2).x);';
     Expected: '7'#10; Unrestricted: False),
    { the arguments object, as URL's constructor reads it }
    (Name: 'an arguments object';
     Source: 'class C { #x; constructor() { this.#x = arguments.length; } get x() { return this.#x; } }' + #10 +
       'console.log(new C(1, 2).x);';
     Expected: '2'#10; Unrestricted: True),
    (Name: 'a class with only public fields';
     Source: 'class C { a = 1; b = 2; constructor(...r) { this.c = this.a + this.b + r.length; } }' + #10 +
       'console.log(new C(1).c);';
     Expected: '4'#10; Unrestricted: False)
  );

var
  Failed: Boolean;
  Output: TOutput;

{ the case run once for each allocation the collection can be at; False after the first failure }
function SweepCase(const C: TCase): Boolean;
var Engine: TGocciaEngine; R: TGocciaRunResult; N: Integer; Fired: Boolean; Err: UnicodeString;
begin
  Result := True;
  for N := 1 to MAX_POINTS do
  begin
    Output.Text := '';
    Engine := TGocciaEngine.Create;
    try
      Engine.OnConsole := Output.Console;
      if C.Unrestricted then Engine.Profile := Default(TLangProfile);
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
          R := Engine.Run('/new-field-init.js', C.Source);
        except
          { an access violation from a stale pointer that read the poisoned nursery (a GCVerify finding itself ends
            the process with status 70, its cell and field printed) }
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
