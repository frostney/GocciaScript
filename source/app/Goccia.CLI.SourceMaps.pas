unit Goccia.CLI.SourceMaps;

{$I Goccia.inc}

interface

uses
  Goccia.SourceMap;

{ True when ASourceMap was written to AMapOutputPath }
function WriteSourceMapIfAvailable(const ASourceMap: TGocciaSourceMap;
  const AMapOutputPath, AGeneratedFileName, ASourceName: string): Boolean;

implementation

uses
  SysUtils;

function WriteSourceMapIfAvailable(const ASourceMap: TGocciaSourceMap;
  const AMapOutputPath, AGeneratedFileName, ASourceName: string): Boolean;
begin
  Result := Assigned(ASourceMap);
  if not Result then
    Exit;

  ASourceMap.FileName := ExtractFileName(AGeneratedFileName);
  ASourceMap.SetSourcePath(0, ExtractFileName(ASourceName));
  ASourceMap.SaveToFile(AMapOutputPath);
end;

end.
