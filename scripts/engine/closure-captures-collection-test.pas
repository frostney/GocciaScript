program ClosureCapturesCollectionTest;

{ A closure over many variables, named in another order than they were declared, with a single minor collection at
  each allocation of the run in turn (GCStressAt), and the heap verified (GCVerify). The engine opens the captures
  that lie below more than 64 others together (OpenCaptures in Goccia.VM): it makes a cell for each before it puts
  them into the list of open ones, so a collection between two of them has to find the ones made so far, and the
  list has to be whole all the while. Closures made before and after share variables with it, and write to them
  while their function runs and after it returned. }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,
  Goccia.Core,
  Goccia.Embed;

const
  PAIRS = 70;
  MAX_POINTS = 20000;   { more than the run's allocations }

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

{ a0 .. a69 and b0 .. b69, each with its own number, so that a wrong variable and a stale one both show. `all` names
  b0 .. b69 and then a69 .. a0: a69 lies below 70 captured ones, so it and the rest of the a are opened together,
  except a60 and a0, which `before` has open }
function TestSource: UnicodeString;
var I: Integer; Lets, Names: UnicodeString;
begin
  Lets := '';
  Names := '';
  for I := 0 to PAIRS - 1 do Lets := Lets + UnicodeString(Format('let a%d = %d;', [I, I]));
  for I := 0 to PAIRS - 1 do
  begin
    Lets := Lets + UnicodeString(Format('let b%d = %d;', [I, 1000 + I]));
    Names := Names + UnicodeString(Format('b%d, ', [I]));
  end;
  for I := PAIRS - 1 downto 0 do Names := Names + UnicodeString(Format('a%d, ', [I]));
  { In a block, so that each run of the engine declares its own. The full collection meets a cell that the one in the
    middle left behind, whether or not something has overwritten it. }
  Result := '{ const make = () => {' + Lets + #10 +
    'const before = { get: () => [b69, a60, a0], set: (v) => { a60 = v; b69 = v; } };' + #10 +
    'const all = () => [' + Names + '];' + #10 +
    'const after = { get: () => [a60, a50, b50], set: (v) => { a50 = v; b50 = v; } };' + #10 +
    'Goccia.gc();' + #10 +
    'before.set(["x"]);' + #10 +
    'a0 = ["zero"];' + #10 +
    'return { before, all, after };' + #10 +
    '};' + #10 +
    'const { before, all, after } = make();' + #10 +
    'console.log(all().join());' + #10 +
    'after.set(["y"]);' + #10 +
    'console.log(all().join(), before.get().join(), after.get().join()); }';
end;

function Expected: UnicodeString;

  function Values(const A50, B50: UnicodeString): UnicodeString;
  var I: Integer;
  begin
    Result := '';
    for I := 0 to PAIRS - 1 do
      case I of
        50: Result := Result + B50 + ',';
        69: Result := Result + 'x,';
      else Result := Result + UnicodeString(IntToStr(1000 + I)) + ',';
      end;
    for I := PAIRS - 1 downto 1 do
      case I of
        50: Result := Result + A50 + ',';
        60: Result := Result + 'x,';
      else Result := Result + UnicodeString(IntToStr(I)) + ',';
      end;
    Result := Result + 'zero';
  end;

begin
  Result := Values('50', '1050') + #10 + Values('y', 'y') + ' x,x,zero x,y,y'#10;
end;

{ one run with the collection at allocation N; Fired is False when the run made fewer }
function RunAt(Engine: TGocciaEngine; N: Integer; Output: TOutput; out Fired: Boolean): Boolean;
var R: TGocciaRunResult;
begin
  Output.Text := '';
  GCStressAt := N;
  GCStress := True;
  try
    try
      R := Engine.Run('/closure-captures.js', TestSource);
    except
      { a stale pointer that read the emptied nursery }
      on E: Exception do
      begin
        WriteLn(ErrOutput, 'FAIL the collection at allocation ', N, ': ', E.ClassName, ': ', E.Message);
        Exit(False);
      end;
    end;
  finally
    Fired := not GCStress;
    GCStress := False;
    GCStressAt := 0;
  end;
  Result := R.Ok and (Output.Text = Expected);
  if not Result then
    WriteLn(ErrOutput, 'FAIL the collection at allocation ', N, ': ', R.ErrorMessage, ' ', Output.Text);
end;

var
  Output: TOutput;
  Engine: TGocciaEngine;
  Err: UnicodeString;
  N: Integer;
  Fired: Boolean;
begin
  Output := TOutput.Create;
  { one engine for every run: making one takes far longer than the run }
  Engine := TGocciaEngine.Create;
  GCVerify := True;
  try
    Engine.OnConsole := Output.Console;
    { the host's set-up before the countdown, which counts the run's own allocations }
    if not Engine.PrepareHost(Err) then
    begin
      WriteLn(ErrOutput, 'FAIL host set-up: ', Err);
      Halt(1);
    end;
    for N := 1 to MAX_POINTS do
    begin
      if not RunAt(Engine, N, Output, Fired) then Halt(1);
      if not Fired then Break;
    end;
    { each capture is an allocation, so a run with fewer did not make the closure }
    if Fired or (N <= 2 * PAIRS) then
    begin
      WriteLn(ErrOutput, 'FAIL: ', N, ' runs do not cover the script''s allocations');
      Halt(1);
    end;
    WriteLn('ok   a closure over ', 2 * PAIRS, ' variables: a single collection at each of the run''s ', N - 1, ' allocations');
  finally
    GCVerify := False;
    Engine.Free;
    Output.Free;
  end;
end.
