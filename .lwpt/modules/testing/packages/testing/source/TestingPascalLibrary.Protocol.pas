unit TestingPascalLibrary.Protocol;

{$I Shared.inc}

interface

const
  TEST_INVENTORY_ENVIRONMENT = 'TESTING_PASCAL_LIBRARY_INVENTORY';
  TEST_INVENTORY_EXECUTABLE_ENVIRONMENT =
    'TESTING_PASCAL_LIBRARY_INVENTORY_EXECUTABLE';
  TEST_ACTIVE_CASE_FILE_ENVIRONMENT =
    'TESTING_PASCAL_LIBRARY_ACTIVE_CASE_FILE';
  TEST_INVENTORY_MODE_ONLY = 'only';
  TEST_INVENTORY_MODE_REPORT = 'report';
  TEST_INVENTORY_PREFIX = 'tpl-inventory-v1'#9;

function CurrentTestInventoryMode: string;
function ConsumeCurrentTestInventoryMode: string;
function ConsumeActiveTestCaseFile: string;

implementation

uses
  SysUtils
  {$IFDEF MSWINDOWS}
  , Windows
  {$ENDIF}
  ;

{$IFDEF UNIX}
function CUnsetEnvironmentVariable(AName: PAnsiChar): LongInt; cdecl;
  {$IFDEF DARWIN}
  external name 'unsetenv';
  {$ELSE}
  external 'c' name 'unsetenv';
  {$ENDIF}

{ The runtime passes children the array that the process started with. The C
  library can move to an array of its own, as it does on macOS 26 when a
  framework loads. unsetenv then leaves the first array as it was. }
procedure RemoveRuntimeEntries(const AName: AnsiString);
var
  Source, Target: PPAnsiChar;
  Prefix: AnsiString;
begin
  Prefix := AName + '=';
  Source := envp;
  Target := envp;
  if Source = nil then Exit;
  while Source^ <> nil do
  begin
    if StrLComp(Source^, PAnsiChar(Prefix), Length(Prefix)) <> 0 then
    begin
      Target^ := Source^;
      Inc(Target);
    end;
    Inc(Source);
  end;
  Target^ := nil;
end;
{$ENDIF}

procedure ClearEnvironmentVariable(const AName: string);
{$IFDEF UNIX}
var
  Name: AnsiString;
{$ENDIF}
{$IFDEF MSWINDOWS}
var
  Name: UnicodeString;
{$ENDIF}
begin
  {$IFDEF UNIX}
  Name := AnsiString(AName);
  if CUnsetEnvironmentVariable(PAnsiChar(Name)) <> 0 then
    raise Exception.CreateFmt('failed to consume test inventory variable %s',
      [AName]);
  RemoveRuntimeEntries(Name);
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  Name := UnicodeString(AName);
  if not Windows.SetEnvironmentVariableW(PWideChar(Name), nil) then
    raise Exception.CreateFmt('failed to consume test inventory variable %s',
      [AName]);
  {$ENDIF}
end;

function CurrentTestInventoryMode: string;
var
  ExpectedExecutable: string;
begin
  Result := SysUtils.GetEnvironmentVariable(TEST_INVENTORY_ENVIRONMENT);
  ExpectedExecutable := SysUtils.GetEnvironmentVariable(
    TEST_INVENTORY_EXECUTABLE_ENVIRONMENT);
  if (Result = '') or (ExpectedExecutable = '')
     or not SameFileName(ExpandFileName(ParamStr(0)),
       ExpandFileName(ExpectedExecutable)) then
    Result := '';
end;

function ConsumeCurrentTestInventoryMode: string;
begin
  Result := CurrentTestInventoryMode;
  if Result = '' then Exit;
  { The request authorizes exactly this process. Clearing it before any test
    body runs prevents same-executable subprocesses from inheriting a second
    valid report request. }
  ClearEnvironmentVariable(TEST_INVENTORY_ENVIRONMENT);
  ClearEnvironmentVariable(TEST_INVENTORY_EXECUTABLE_ENVIRONMENT);
end;

function ConsumeActiveTestCaseFile: string;
begin
  Result := SysUtils.GetEnvironmentVariable(TEST_ACTIVE_CASE_FILE_ENVIRONMENT);
  if Result = '' then Exit;
  { The first test program owns the marker. Consuming the path before its test
    bodies run prevents nested test programs from overwriting the outer case. }
  ClearEnvironmentVariable(TEST_ACTIVE_CASE_FILE_ENVIRONMENT);
end;

end.
