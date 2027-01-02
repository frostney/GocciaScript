unit Goccia.FFI.LibraryGuard;

{$I Goccia.inc}

interface

uses
  Goccia.DynamicLibraries;

type
  { A library a script opened. Once the script took a symbol from it, the
    library stays loaded until the process ends: its threads, and the cleanup
    functions it registered for a thread's or the process's end, can still run
    its code after the engine is gone (ADR 0431). }
  TGocciaFFILibraryGuard = class
  private
    FHandle: TLibHandle;
    FPath: string;
    FClosed: Boolean;
    FInUse: Boolean;
  public
    { Loads ALoadPath — the path a capability check approved — while
      reporting APath, the spelling the script used, in Path and in errors.
      AWithNeighbours: LoadLibraryWithNeighbours loads it, for which ALoadPath
      must be absolute. }
    constructor Create(const APath, ALoadPath: string;
      const AWithNeighbours: Boolean);

    function FindSymbol(const AName: string): Pointer;
    { The file the platform loader mapped, where it can say; see
      Goccia.DynamicLibraries.LoadedLibraryPath. }
    function LoadedPath: string;
    { Refuses every later FindSymbol, and unloads the library when none was
      ever taken from it. }
    procedure Close;

    property IsClosed: Boolean read FClosed;
    property Path: string read FPath;
  end;

{ The loader's reason for not loading ALoadPath, in brackets for the end of a
  message; '' when it gives none. It can name host files, so it is left out
  when diagnostics hide paths. }
function ShownLoadError(const ALoadPath: string): string;

implementation

uses
  SysUtils,

  Goccia.DiagnosticPaths,
  Goccia.FileUtils;

{ APath, the library as the script named it, in a message: an absolute path as
  diagnostics show it (--hide-paths, Goccia.DiagnosticPaths) }
function ShownLibraryPath(const APath: string): string;
begin
  if IsAbsoluteHostPath(APath) then
    Result := ShownHostPath(APath)
  else
    Result := APath;
end;

function ShownLoadError(const ALoadPath: string): string;
begin
  Result := LoadLibraryError;
  if StackPathRoot <> '' then Result := '';
  Result := StringReplace(Result, ALoadPath + ': ', '', [rfReplaceAll]);
  if Result <> '' then Result := ' (' + Result + ')';
end;

constructor TGocciaFFILibraryGuard.Create(const APath, ALoadPath: string;
  const AWithNeighbours: Boolean);
begin
  inherited Create;
  FPath := APath;
  if AWithNeighbours then
    FHandle := LoadLibraryWithNeighbours(ALoadPath)
  else
    FHandle := LoadLibrary(ALoadPath);
  if FHandle = NilHandle then
    raise Exception.Create('Failed to load library: ' +
      ShownLibraryPath(APath) + ShownLoadError(ALoadPath));
end;

function TGocciaFFILibraryGuard.LoadedPath: string;
begin
  Result := LoadedLibraryPath(FHandle);
end;

function TGocciaFFILibraryGuard.FindSymbol(const AName: string): Pointer;
begin
  if FClosed then
    raise Exception.Create('Cannot look up symbol in closed library: ' +
      ShownLibraryPath(FPath));
  Result := GetProcedureAddress(FHandle, AName);
  if not Assigned(Result) then
    raise Exception.Create('Symbol not found: ' + AName + ' in ' +
      ShownLibraryPath(FPath));
  FInUse := True;
end;

procedure TGocciaFFILibraryGuard.Close;
begin
  if FClosed then Exit;

  FClosed := True;
  if not FInUse then
    UnloadLibrary(FHandle);
end;

end.
