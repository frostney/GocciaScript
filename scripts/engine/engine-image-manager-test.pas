program EngineImageManagerTest;

{ Engine images (Goccia.Clone, ADR 0274) wrap the memory manager taken at start-up, before any thread can call the
  wrappers. A manager installed after start-up is not wrapped: the first image is refused with that reason, and an
  engine is built as before. }

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,
  Goccia.Clone,
  Goccia.Engine;

var
  Base: TMemoryManager;

{ a manager of the program's own, installed after start-up: it forwards to the one it replaced }
function CountingGetMem(Size: PtrUInt): Pointer;
begin
  Result := Base.GetMem(Size);
end;

function BuildBare(Data: Pointer; var Err: UnicodeString): Boolean;
begin
  EngineInit;
  Result := True;
end;

procedure TeardownBare(Data: Pointer);
begin
  EngineDone;
end;

var
  Mine: TMemoryManager;
  Image: TEngineImage;
  Err, Reason: UnicodeString;
begin
  GetMemoryManager(Base);
  Mine := Base;
  Mine.GetMem := @CountingGetMem;
  SetMemoryManager(Mine);
  Image := TEngineImage.Create(@BuildBare, @TeardownBare, nil);
  try
    if Image.Available then
    begin
      WriteLn('FAIL: an image was made over a memory manager installed after start-up');
      Halt(1);
    end;
    if EngineCloningSupported and (Pos('replaced after start-up', Image.Reason) = 0) then
    begin
      WriteLn('FAIL: refused for another reason: ', Image.Reason);
      Halt(1);
    end;
    if Image.Clone(Err) then
    begin
      WriteLn('FAIL: a refused image cloned');
      Halt(1);
    end;
    Reason := Image.Reason;
  finally
    Image.Free;
  end;
  EngineInit;
  EngineDone;
  SetMemoryManager(Base);
  WriteLn('engine image manager test passed: ', Reason);
end.
