unit Goccia.OSErrors;

{$I Goccia.inc}

{ The last OS error, where the runtime library keeps one. FPC's WASI runtime
  keeps none (it has no GetLastOSError): there the code is 0, whose text
  says only that the host refused. A caller that has the host's errno from a
  WASI call of its own gets that error's text. }

interface

function LastOSErrorCode: Integer;
function LastOSErrorMessage: string;
{ The text of OS error ACode, as LastOSErrorCode or a WASI call gave it }
function OSErrorMessage(const ACode: Integer): string;

implementation

uses
  {$IFDEF WASI}wasiapi,{$ENDIF}
  SysUtils;

function LastOSErrorCode: Integer;
begin
  {$IF DECLARED(GetLastOSError)}
  Result := GetLastOSError;
  {$ELSE}
  Result := 0;
  {$IFEND}
end;

function OSErrorMessage(const ACode: Integer): string;
begin
  {$IF DECLARED(GetLastOSError)}
  Result := SysErrorMessage(ACode);
  {$ELSE}
  case ACode of
    0: Result := 'the host refused the operation';
    {$IFDEF WASI}
    __WASI_ERRNO_ACCES: Result := 'Permission denied';
    __WASI_ERRNO_BADF: Result := 'Bad file descriptor';
    __WASI_ERRNO_DQUOT: Result := 'Disk quota exceeded';
    __WASI_ERRNO_FBIG: Result := 'File too large';
    __WASI_ERRNO_IO: Result := 'Input/output error';
    __WASI_ERRNO_NOSPC: Result := 'No space left on device';
    __WASI_ERRNO_NOTCAPABLE: Result := 'Capabilities insufficient';
    {$ENDIF}
  else
    Result := Format('the host refused the operation (error %d)', [ACode]);
  end;
  {$IFEND}
end;

function LastOSErrorMessage: string;
begin
  Result := OSErrorMessage(LastOSErrorCode);
end;

end.
