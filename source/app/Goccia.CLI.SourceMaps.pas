unit Goccia.CLI.SourceMaps;

{$I Goccia.inc}

interface

uses
  Goccia.SourceMap;

{ True when ASourceMap was written to AMapOutputPath; a write error names the
  map as AShownMapPath (--hide-paths) }
function WriteSourceMapIfAvailable(const ASourceMap: TGocciaSourceMap;
  const AMapOutputPath, AGeneratedFileName, ASourceName,
  AShownMapPath: string): Boolean;

implementation

uses
  SysUtils;

function WriteSourceMapIfAvailable(const ASourceMap: TGocciaSourceMap;
  const AMapOutputPath, AGeneratedFileName, ASourceName,
  AShownMapPath: string): Boolean;
begin
  Result := Assigned(ASourceMap);
  if not Result then
    Exit;

  ASourceMap.FileName := ExtractFileName(AGeneratedFileName);
  ASourceMap.SetSourcePath(0, ExtractFileName(ASourceName));
  try
    ASourceMap.SaveToFile(AMapOutputPath);
  except
    on E: Exception do
    begin
      E.Message := StringReplace(E.Message, AMapOutputPath, AShownMapPath,
        [rfReplaceAll]);
      raise;
    end;
  end;
end;

end.
