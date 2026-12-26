unit Goccia.OSErrors;

{$I Goccia.inc}

{ The last OS error, where the runtime library keeps one. FPC's WASI runtime
  keeps none (it has no GetLastOSError): there the code is 0 and the text
  says only that the host refused. }

interface

function LastOSErrorCode: Integer;
function LastOSErrorMessage: string;
{ The text of OS error ACode, as LastOSErrorCode gave it }
function OSErrorMessage(const ACode: Integer): string;

implementation

uses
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
  Result := 'the host refused the operation';
  {$IFEND}
end;

function LastOSErrorMessage: string;
begin
  Result := OSErrorMessage(LastOSErrorCode);
end;

end.
