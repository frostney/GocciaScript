program JitSetupTest;

{ Run with GOCCIA_JIT_HOT=1 and check the map is empty. Even one entry into a prelude would count.
  The runner check beside this fixture exercises hot application code after the install. }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,
  Goccia.Embed,
  Goccia.VM;

procedure Check(Condition: Boolean; const Msg: UnicodeString);
begin
  if not Condition then raise Exception.Create(Msg);
end;

procedure CheckFailedInstall;
var Engine: TGocciaEngine; Err: UnicodeString;
begin
  Engine := TGocciaEngine.Create;
  try
    Engine.ConfigJson := '{';
    Check(not Engine.PrepareHost(Err) and (Err <> ''), 'invalid host config accepted');
    Check(not JitBlocked, 'failed host install left the JIT blocked');
  finally
    Engine.Free;
  end;
end;

procedure CheckRestrictedInstall;
var Engine: TGocciaEngine; Err: UnicodeString; Signal: IRunAbortSignal;
begin
  Engine := TGocciaEngine.Create;
  try
    Signal := NewRunAbortSignal;
    BeginRunAbort(Signal);
    try
      Check(Engine.PrepareHost(Err), Err);
      Check(RunAbortArmed, 'host install lost the abort handle');
      Check(not JitBlocked, 'an armed abort kept the baseline JIT blocked');
      Signal.Request;
    finally
      Check(EndRunAbort, 'abort request lost');
    end;
    Check(not JitBlocked, 'ending the abort left the JIT blocked');
  finally
    Engine.Free;
  end;
end;

procedure CheckNestedSetup;
var Engine: TGocciaEngine; Err: UnicodeString; WasBlocked: Boolean; Realm: Integer;
begin
  Engine := TGocciaEngine.Create;
  try
    Check(not JitBlocked, 'new engine on a reused thread cannot compile');
    WasBlocked := BeginJitSetup;
    try
      Check(Engine.PrepareHost(Err), Err);
      Check(JitBlocked, 'nested host install enabled the JIT');
      SetMaxFrames(1000);
      Check(JitBlocked, 'refreshing the frame bound enabled the JIT inside setup');
      JitInterpretThread(True);
    finally
      EndJitSetup(WasBlocked);
    end;
    Check(JitBlocked, 'setup lost the interpreter request');
    JitInterpretThread(False);
    Check(not JitBlocked, 'a frame bound kept the baseline JIT blocked');
    SetMaxFrames(0);
    Check(CreateRealm(Realm), 'second realm failed');
    Check(not JitBlocked, 'second realm left the JIT blocked');
  finally
    JitInterpretThread(False);
    Engine.Free;
  end;
end;

procedure CheckInterpreterOnly;
var Engine: TGocciaEngine; Err: UnicodeString;
begin
  JitInterpretThread(True);
  try
    Engine := TGocciaEngine.Create;
    try
      Check(Engine.PrepareHost(Err), Err);
      Check(JitBlocked, 'setup enabled the JIT on an interpreter-only thread');
    finally
      Engine.Free;
    end;
  finally
    JitInterpretThread(False);
  end;
end;

{ A clone on a reused thread clears the previous engine's state. The outer setup belongs to the caller. }
procedure CheckNestedCreation;
var Engine: TGocciaEngine; WasBlocked: Boolean;
begin
  WasBlocked := BeginJitSetup;
  try
    Engine := TGocciaEngine.Create;
    try
      if GetEnvironmentVariable('GOCCIA_CLONE') = '1' then Check(Engine.Cloned, 'expected a clone');
      Check(JitBlocked, 'creating an engine lost the outer setup');
    finally
      Engine.Free;
    end;
  finally
    EndJitSetup(WasBlocked);
  end;
  Check(not JitBlocked, 'nested creation left the JIT blocked');
end;

begin
  CheckFailedInstall;
  CheckRestrictedInstall;
  CheckInterpreterOnly;
  CheckNestedSetup;
  CheckNestedCreation;
  WriteLn('JIT setup: passed');
end.
