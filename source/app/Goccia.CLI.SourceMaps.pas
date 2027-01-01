unit Goccia.CLI.SourceMaps;

{$I Goccia.inc}

interface

uses
  Goccia.CLI.Options,
  Goccia.SourceMap;

{ True when ASourceMap was written to AMapOutputPath; a write error shows its
  paths as AEngineOptions.ShownPathWhen does with AHidePaths }
function WriteSourceMapIfAvailable(const ASourceMap: TGocciaSourceMap;
  const AMapOutputPath, AGeneratedFileName, ASourceName: string;
  const AEngineOptions: TGocciaEngineOptions;
  const AHidePaths: Boolean): Boolean;

implementation

uses
  SysUtils;

function WriteSourceMapIfAvailable(const ASourceMap: TGocciaSourceMap;
  const AMapOutputPath, AGeneratedFileName, ASourceName: string;
  const AEngineOptions: TGocciaEngineOptions;
  const AHidePaths: Boolean): Boolean;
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
      AEngineOptions.ShowOutputErrorWhen(E, AMapOutputPath, AHidePaths);
      raise;
    end;
  end;
end;

end.
