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
      Check(JitBlocked, 'host install lost the abort handle');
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
      SetMaxFrames(0);
      Check(JitBlocked, 'refreshing the frame bound enabled the JIT inside setup');
      SetMaxFrames(1000);
    finally
      EndJitSetup(WasBlocked);
    end;
    Check(JitBlocked, 'setup lost the new frame bound');
    SetMaxFrames(0);
    Check(not JitBlocked, 'removing the frame bound left the JIT blocked');
    Check(CreateRealm(Realm), 'second realm failed');
    Check(not JitBlocked, 'second realm left the JIT blocked');
  finally
    Engine.Free;
  end;
end;

begin
  CheckFailedInstall;
  CheckRestrictedInstall;
  CheckNestedSetup;
  WriteLn('JIT setup: passed');
end.
