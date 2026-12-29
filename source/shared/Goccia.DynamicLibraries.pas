unit Goccia.DynamicLibraries;

{$I Goccia.inc}

interface

{$IF DEFINED(FPC) AND NOT DEFINED(GOCCIA_NO_DYNAMIC_LIBRARIES)}
uses
  DynLibs;
{$IFEND}

type
  {$IFDEF GOCCIA_NO_DYNAMIC_LIBRARIES}
  TLibHandle = NativeInt;
  {$ELSE}
    {$IFDEF FPC}
    TLibHandle = DynLibs.TLibHandle;
    {$ELSE}
    TLibHandle = NativeUInt;
    {$ENDIF}
  {$ENDIF}

const
  NilHandle = TLibHandle(0);

function LoadLibrary(const APath: string): TLibHandle;
procedure UnloadLibrary(const AHandle: TLibHandle);
function GetProcedureAddress(const AHandle: TLibHandle;
  const AName: string): Pointer;
{ The file the platform loader actually mapped for AHandle, where the
  platform can say (Windows: GetModuleFileNameW); empty elsewhere. }
function LoadedLibraryPath(const AHandle: TLibHandle): string;
{ The file that holds this code: the program, or the shared library it is
  linked into. Empty where LoadedLibraryPath is. }
function OwnLibraryPath: string;

implementation

{$IFNDEF GOCCIA_NO_DYNAMIC_LIBRARIES}
  {$IFDEF FPC}
    {$IFDEF MSWINDOWS}
uses
  Windows;
    {$ENDIF}
  {$ELSE}
uses
  Winapi.Windows;
  {$ENDIF}
{$ENDIF}

function LoadLibrary(const APath: string): TLibHandle;
begin
  {$IFDEF GOCCIA_NO_DYNAMIC_LIBRARIES}
  Result := NilHandle;
  {$ELSE}
    {$IFDEF FPC}
    Result := DynLibs.LoadLibrary(APath);
    {$ELSE}
    Result := TLibHandle(Winapi.Windows.LoadLibraryW(PWideChar(APath)));
    {$ENDIF}
  {$ENDIF}
end;

procedure UnloadLibrary(const AHandle: TLibHandle);
begin
  {$IFNDEF GOCCIA_NO_DYNAMIC_LIBRARIES}
    {$IFDEF FPC}
    DynLibs.UnloadLibrary(AHandle);
    {$ELSE}
    Winapi.Windows.FreeLibrary(HMODULE(AHandle));
    {$ENDIF}
  {$ENDIF}
end;

function GetProcedureAddress(const AHandle: TLibHandle;
  const AName: string): Pointer;
{$IFNDEF GOCCIA_NO_DYNAMIC_LIBRARIES}
var
  SymbolName: RawByteString;
  I: Integer;
{$ENDIF}
begin
  {$IFDEF GOCCIA_NO_DYNAMIC_LIBRARIES}
  Result := nil;
  {$ELSE}
  SetLength(SymbolName, Length(AName));
  for I := 1 to Length(AName) do
  begin
    if Ord(AName[I]) > $7F then
      Exit(nil);
    SymbolName[I] := AnsiChar(Ord(AName[I]));
  end;
    {$IFDEF FPC}
    Result := DynLibs.GetProcedureAddress(AHandle, SymbolName);
    {$ELSE}
    Result := Winapi.Windows.GetProcAddress(HMODULE(AHandle),
      PAnsiChar(SymbolName));
    {$ENDIF}
  {$ENDIF}
end;

function LoadedLibraryPath(const AHandle: TLibHandle): string;
{$IFNDEF GOCCIA_NO_DYNAMIC_LIBRARIES}
{$IFDEF MSWINDOWS}
const
  MAX_MODULE_PATH = 32768;
var
  Buffer: array of WideChar;
  Length_: Cardinal;
  WidePath: UnicodeString;
{$ENDIF}
{$ENDIF}
begin
  Result := '';
  {$IFNDEF GOCCIA_NO_DYNAMIC_LIBRARIES}
  {$IFDEF MSWINDOWS}
  SetLength(Buffer, MAX_MODULE_PATH);
  Length_ := GetModuleFileNameW(HMODULE(AHandle), @Buffer[0],
    MAX_MODULE_PATH);
  if (Length_ > 0) and (Length_ < MAX_MODULE_PATH) then
  begin
    SetString(WidePath, PWideChar(@Buffer[0]), Length_);
    Result := string(WidePath);
  end;
  {$ENDIF}
  {$ENDIF}
end;

{$IFNDEF GOCCIA_NO_DYNAMIC_LIBRARIES}
{$IFDEF MSWINDOWS}
function GetModuleHandleExW(AFlags: UInt32; AAddress: Pointer;
  out AModule: TLibHandle): LongBool; stdcall; external 'kernel32';
{$ENDIF}
{$ENDIF}

function OwnLibraryPath: string;
{$IFNDEF GOCCIA_NO_DYNAMIC_LIBRARIES}
{$IFDEF MSWINDOWS}
const
  FLAG_UNCHANGED_REFCOUNT = 2;
  FLAG_FROM_ADDRESS = 4;
var
  Module: TLibHandle;
{$ENDIF}
{$ENDIF}
begin
  Result := '';
  {$IFNDEF GOCCIA_NO_DYNAMIC_LIBRARIES}
  {$IFDEF MSWINDOWS}
  if GetModuleHandleExW(FLAG_UNCHANGED_REFCOUNT or FLAG_FROM_ADDRESS,
    @LoadedLibraryPath, Module) then
    Result := LoadedLibraryPath(Module);
  {$ENDIF}
  {$ENDIF}
end;

end.
