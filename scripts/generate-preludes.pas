#!/usr/bin/env -Sinstantfpc\_-B\_"--set-cache=./build/instantfpc\_cache"\_-Fu./source/shared
{ Writes the committed includes the engine compiles its JS preludes from:
  source/engine/prelude/*.js into source/generated (Goccia.PreludeIncludes).

    ./scripts/generate-preludes.pas            writes the ones that changed
    ./scripts/generate-preludes.pas --check    fails when one is out of date

  Run it from the repository root. build.pas also writes them whenever it
  compiles an engine program. docs/build-system.md (Prerequisites) explains the
  quoted cache name in the first line. }

{$mode delphi}
{$H+}

uses
  Classes,
  SysUtils,

  Goccia.PreludeIncludes in 'source/shared/Goccia.PreludeIncludes.pas';

var
  CheckOnly: Boolean;
  Stale: TStringList;
  Error: UnicodeString;
  K: Integer;
begin
  CheckOnly := (ParamCount = 1) and (ParamStr(1) = '--check');
  if (ParamCount > 0) and not CheckOnly then
  begin
    WriteLn(ErrOutput, 'Usage: ./scripts/generate-preludes.pas [--check]');
    Halt(2);
  end;
  Stale := TStringList.Create;
  try
    if not UpdatePreludeIncludes(CheckOnly, Stale, Error) then
    begin
      WriteLn(ErrOutput, Error);
      Halt(1);
    end;
    for K := 0 to Stale.Count - 1 do
      if CheckOnly then
        WriteLn(ErrOutput, Stale[K], ': out of date (run ./scripts/generate-preludes.pas)')
      else
        WriteLn('Wrote ', Stale[K]);
    if CheckOnly and (Stale.Count > 0) then
      Halt(1);
    WriteLn(Length(GOCCIA_PRELUDES), ' prelude includes are up to date');
  finally
    Stale.Free;
  end;
end.
