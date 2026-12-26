unit Goccia.TextFiles;

{$I Goccia.inc}

interface

uses
  SysUtils;

function ReadUTF8FileText(const APath: string): string;
function ReadFileBytes(const APath: string): TBytes;

implementation

uses
  Goccia.FileUtils;

function ReadUTF8FileText(const APath: string): string;
begin
  Result := Goccia.FileUtils.ReadUTF8FileText(APath);
end;

function ReadFileBytes(const APath: string): TBytes;
begin
  Result := Goccia.FileUtils.ReadFileBytes(APath);
end;

end.
