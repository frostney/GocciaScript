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
{ LoadLibrary for an absolute APath. On Windows what the library needs is looked
  for in its own directory first; elsewhere this is LoadLibrary, as a library
  names those directories itself. }
function LoadLibraryWithNeighbours(const APath: string): TLibHandle;
{ Why the last load on this thread gave NilHandle, in the platform's
  words; '' when it does not say. Ask before any other call to the loader. }
function LoadLibraryError: string;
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
uses
    {$IFDEF MSWINDOWS}
  Windows,
    {$ENDIF}
  SysUtils;
  {$ELSE}
uses
  System.SysUtils,
  Winapi.Windows;
  {$ENDIF}
{$ENDIF}

{$IF DEFINED(MSWINDOWS) AND NOT DEFINED(GOCCIA_NO_DYNAMIC_LIBRARIES)}
function SetThreadErrorMode(ANewMode: UInt32; AOldMode: PUInt32): LongBool;
  stdcall; external 'kernel32';

{ Windows can report a library that does not fit in a box of its own, such as
  "Entry Point Not Found", and the load then waits until somebody closes it.
  The caller reports the error instead. }
function LoadWithoutErrorBox(const APath: string;
  const AFlags: UInt32): TLibHandle;
var
  OldMode, LoadError: UInt32;
begin
  SetThreadErrorMode(SEM_FAILCRITICALERRORS, @OldMode);
  Result := TLibHandle(LoadLibraryExW(PWideChar(UnicodeString(APath)), 0,
    AFlags));
  LoadError := GetLastError;
  SetThreadErrorMode(OldMode, nil);
  SetLastError(LoadError);
end;
{$IFEND}

function LoadLibrary(const APath: string): TLibHandle;
begin
  {$IF DEFINED(GOCCIA_NO_DYNAMIC_LIBRARIES)}
  Result := NilHandle;
  {$ELSEIF DEFINED(MSWINDOWS)}
  Result := LoadWithoutErrorBox(APath, 0);
  {$ELSE}
  Result := DynLibs.LoadLibrary(APath);
  {$IFEND}
end;

function LoadLibraryWithNeighbours(const APath: string): TLibHandle;
begin
  {$IF DEFINED(MSWINDOWS) AND NOT DEFINED(GOCCIA_NO_DYNAMIC_LIBRARIES)}
  Result := LoadWithoutErrorBox(APath, LOAD_WITH_ALTERED_SEARCH_PATH);
  { That looks in the library's directory in place of the program's, where the
    plain load still finds what the library needs. }
  if (Result <> NilHandle) or (GetLastError <> ERROR_MOD_NOT_FOUND) then
    Exit;
  {$IFEND}
  Result := LoadLibrary(APath);
end;

function LoadLibraryError: string;
begin
  {$IF DEFINED(GOCCIA_NO_DYNAMIC_LIBRARIES)}
  Result := '';
  {$ELSEIF DEFINED(MSWINDOWS)}
  { not GetLoadErrorStr, which gives nothing for a message with a placeholder,
    as that of a library for another processor }
  Result := Trim(SysErrorMessage(GetLastError));
  {$ELSE}
  Result := Trim(UTF8ToString(RawByteString(DynLibs.GetLoadErrorStr)));
  {$IFEND}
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
