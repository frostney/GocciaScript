unit Goccia.FFI.LibraryGuard;

{$I Goccia.inc}

interface

uses
  Goccia.DynamicLibraries;

type
  TGocciaFFIDependentGuard = class
  protected
    function GetIsClosed: Boolean; virtual; abstract;
  public
    procedure RetainDependent; virtual; abstract;
    procedure ReleaseDependent; virtual; abstract;
    function ClosedErrorMessage: string; virtual; abstract;

    property IsClosed: Boolean read GetIsClosed;
  end;

  TGocciaFFILibraryGuard = class(TGocciaFFIDependentGuard)
  private
    FHandle: TLibHandle;
    FPath: string;
    FClosed: Boolean;
    FOwnerAttached: Boolean;
    FDependentCount: Integer;

    procedure Unload;
  protected
    function GetIsClosed: Boolean; override;
  public
    constructor Create(const APath: string); overload;
    { Loads ALoadPath — the path a capability check approved — while
      reporting APath, the spelling the script used, in Path and in errors.
      AWithNeighbours: what the library needs is also looked for in its own
      directory, for which ALoadPath must be absolute. }
    constructor Create(const APath, ALoadPath: string;
      const AWithNeighbours: Boolean); overload;
    destructor Destroy; override;

    procedure RetainDependent; override;
    procedure ReleaseDependent; override;
    procedure ReleaseOwner;
    function FindSymbol(const AName: string): Pointer;
    { The file the platform loader mapped, where it can say; see
      Goccia.DynamicLibraries.LoadedLibraryPath. }
    function LoadedPath: string;
    function ClosedErrorMessage: string; override;
    procedure Close;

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
  Goccia.Error.Messages,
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

constructor TGocciaFFILibraryGuard.Create(const APath: string);
begin
  Create(APath, APath, False);
end;

constructor TGocciaFFILibraryGuard.Create(const APath, ALoadPath: string;
  const AWithNeighbours: Boolean);
begin
  inherited Create;
  FPath := APath;
  FOwnerAttached := True;
  if AWithNeighbours then
    FHandle := LoadLibraryWithNeighbours(ALoadPath)
  else
    FHandle := LoadLibrary(ALoadPath);
  if FHandle = NilHandle then
    raise Exception.Create('Failed to load library: ' +
      ShownLibraryPath(APath) + ShownLoadError(ALoadPath));
end;

destructor TGocciaFFILibraryGuard.Destroy;
begin
  Unload;
  inherited;
end;

function TGocciaFFILibraryGuard.GetIsClosed: Boolean;
begin
  Result := FClosed;
end;

procedure TGocciaFFILibraryGuard.Unload;
begin
  if FHandle <> NilHandle then
  begin
    UnloadLibrary(FHandle);
    FHandle := NilHandle;
  end;
end;

procedure TGocciaFFILibraryGuard.RetainDependent;
begin
  // Logical close invalidates dependents but still defers physical unload.
  Inc(FDependentCount);
end;

procedure TGocciaFFILibraryGuard.ReleaseDependent;
begin
  Assert(FDependentCount > 0);
  Dec(FDependentCount);
  if FDependentCount <> 0 then Exit;

  if not FOwnerAttached then
  begin
    Free;
    Exit;
  end;

  if FClosed then
    Unload;
end;

procedure TGocciaFFILibraryGuard.ReleaseOwner;
begin
  Assert(FOwnerAttached);
  FOwnerAttached := False;
  if FDependentCount = 0 then
    Free;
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
end;

function TGocciaFFILibraryGuard.ClosedErrorMessage: string;
begin
  Result := SErrorFFIPointerLibraryClosed;
end;

procedure TGocciaFFILibraryGuard.Close;
begin
  if FClosed then Exit;

  FClosed := True;
  if FDependentCount = 0 then
    Unload;
end;

end.
