unit Goccia.TestSupport;

{ What GocciaScript's test programs need beside lwpt's testing package. The
  `-FaGoccia.TestSupport` in lwpt.toml's [test] flags brings it into every one
  of them, so no program lists it.

  Goccia.FileUtils brings Goccia.ProcessEncoding, so a test program holds text
  as the applications do (ADR 0280). This unit is initialized before every unit
  a program lists, so it brings cthreads, which has to come first. }

{$I Goccia.inc}

interface

{$IFDEF UNIX}
uses
  cthreads;
{$ENDIF}

implementation

uses
  TestingPascalLibrary,

  Goccia.DetailedError,
  Goccia.FileUtils;

{ The host-side context of a failure, which its message leaves out }
function DetailOf(const AError: TObject): AnsiString;
begin
  if AError is EDetailedError then
    Result := EDetailedError(AError).Detail
  else
    Result := '';
end;

initialization
  TestErrorDetail := DetailOf;
end.
