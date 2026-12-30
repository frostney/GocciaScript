unit TestingPascalLibrary;

{$I Shared.inc}

interface

uses
  Generics.Collections,
  SysUtils,

  TestingPascalLibrary.Protocol;

type
  // Forward declarations
  TTestSuite = class;
  TTestRunner = class;

  // Test method procedure type
  TTestMethod = procedure of object;

  // Test result types
  TTestStatus = (tsPass, tsFail, tsSkip);

  TTestResult = record
    Name: string;
    SuiteName: string;
    Status: TTestStatus;
    ErrorMessage: string;
    { What TestErrorDetail gave for the failure, '' for nothing. }
    ErrorDetail: string;
    Duration: Int64; // milliseconds
  end;

  // Test registration record
  TTestRegistration = record
    Name: string;
    Method: TTestMethod;
    Skip: Boolean;
    SkipReason: string;
  end;

  { The context of a failure that its message leaves out, '' for none. }
  TTestErrorDetail = function(const AError: TObject): AnsiString;

  // Exception for test assertions
  ETestAssertionError = class(Exception);

  // Generic expect record for fluent assertions
  // Using a record (not a class) so Expect<T>('hello').ToBe('hello') needs no Free.
  // Defined as a standalone type (not a method on TTestSuite) to avoid
  // FPC 3.2.2 AArch64 compiler crash with cross-unit generic method specialization.
  TExpect<T> = record
  private
    FActual: T;
    class function FormatValue(const AValue: T): string; static;
  public
    procedure ToBe(const AExpected: T);
  end;

  // Base test suite class
  TTestSuite = class
  private
    FName: string;
    FRunner: TTestRunner;
    FCurrentTestName: string;
    FTests: TList<TTestRegistration>;
    FHasAssertions: Boolean;
  protected
    // Lifecycle hooks
    procedure BeforeAll; virtual;
    procedure AfterAll; virtual;
    procedure BeforeEach; virtual;
    procedure AfterEach; virtual;

    // Test registration
    procedure Test(const AName: string; const AMethod: TTestMethod);
    procedure Skip(const AName: string; const AMethod: TTestMethod; const AReason: string = '');


    // Override this to register your tests
    procedure SetupTests; virtual; abstract;
  public
    constructor Create(const AName: string);
    destructor Destroy; override;
    property Name: string read FName;
    property Tests: TList<TTestRegistration> read FTests;

    // Assertion helper
    procedure Fail(const AMessage: string);
  end;

  TTestSuiteClass = class of TTestSuite;

  // Test runner
  TTestRunner = class
  private
    FSuites: TObjectList<TTestSuite>;
    FResults: TList<TTestResult>;
    FSilent: Boolean;
    FStartTime: TDateTime;

    procedure RunTest(const ASuite: TTestSuite; const ATest: TTestRegistration);
    procedure PrintResults;
    procedure PrintSummary;
  public
    constructor Create;
    destructor Destroy; override;

    procedure AddSuite(const ASuiteClass: TTestSuiteClass); overload;
    procedure AddSuite(const ASuite: TTestSuite); overload;
    function InventoryLine: string;
    procedure Run;

    property Results: TList<TTestResult> read FResults;
    { For a runner that a test starts and then reads through Results. A silent
      Run writes nothing, leaves ExitCode alone, and does not answer the
      inventory request or name its cases as the active test case. }
    property Silent: Boolean read FSilent write FSilent;
  end;

// Standalone generic function for fluent assertions: Expect<string>('hello').ToBe('hello')
function Expect<T>(const AValue: T): TExpect<T>;

// Global test runner instance
var
  TestRunnerProgram: TTestRunner;
  _ActiveTestSuite: TTestSuite;
  { Set by a project whose errors carry more than a message, such as a path
    that a user must not see. The runner prints it below the message. }
  TestErrorDetail: TTestErrorDetail = nil;

function TestResultToExitCode: Integer;

implementation

uses
  DateUtils,
  Generics.Defaults,
  TypInfo
  {$IFDEF MSWINDOWS}
  , Windows
  {$ENDIF}
  ;

{$IFDEF DARWIN}
function Pthread_setname_np(const AName: PChar): Integer; cdecl;
  external 'c' name 'pthread_setname_np';
{$ENDIF}

var
  CurrentDescribeSuite: TTestSuite;

{$IFDEF MSWINDOWS}
const
  MOVEFILE_WRITE_THROUGH_TESTING = $00000008;
{$ENDIF}

function ReplaceActiveTestCaseFile(const ATemporaryPath,
  ATargetPath: string): Boolean;
{$IFDEF MSWINDOWS}
var
  TargetPath, TemporaryPath: UnicodeString;
{$ENDIF}
begin
  {$IFDEF MSWINDOWS}
  TemporaryPath := UnicodeString(ATemporaryPath);
  TargetPath := UnicodeString(ATargetPath);
  Result := Windows.MoveFileExW(PWideChar(TemporaryPath), PWideChar(TargetPath),
    MOVEFILE_REPLACE_EXISTING or MOVEFILE_WRITE_THROUGH_TESTING);
  {$ELSE}
  Result := RenameFile(ATemporaryPath, ATargetPath);
  {$ENDIF}
end;

procedure PublishActiveTestCase(const APath, ASuiteName,
  ATestName: string);
var
  MarkerFile: TextFile;
  TemporaryPath: string;
begin
  if APath = '' then Exit;
  TemporaryPath := APath + '.tmp-' + IntToStr(GetProcessID);
  try
    AssignFile(MarkerFile, TemporaryPath);
    Rewrite(MarkerFile);
    try
      WriteLn(MarkerFile, ASuiteName + ' > ' + ATestName);
      Flush(MarkerFile);
    finally
      CloseFile(MarkerFile);
    end;
    if not ReplaceActiveTestCaseFile(TemporaryPath, APath) then
      raise Exception.CreateFmt('failed to publish active test case at %s',
        [APath]);
  except
    SysUtils.DeleteFile(TemporaryPath);
    raise;
  end;
end;

function TestResultToExitCode: Integer;
var
  TestResult: TTestResult;
begin
  Result := 0;
  for TestResult in TestRunnerProgram.Results do
  begin
    if TestResult.Status = tsFail then
      Result := 1;
  end;
end;

{ TExpect<T> }

class function TExpect<T>.FormatValue(const AValue: T): string;
var
  P: Pointer;
  FS: TFormatSettings;
begin
  P := @AValue;
  case PTypeInfo(TypeInfo(T))^.Kind of
    tkUString:
      Result := '"' + string(PUnicodeString(P)^) + '"';
    tkWString:
      Result := '"' + string(PWideString(P)^) + '"';
    tkLString, tkAString:
      Result := '"' + PAnsiString(P)^ + '"';
    tkSString:
      Result := '"' + PShortString(P)^ + '"';
    tkFloat:
      begin
        FS := DefaultFormatSettings;
        FS.DecimalSeparator := '.';
        Result := FloatToStr(PDouble(P)^, FS);
      end;
    tkInteger:
      Result := IntToStr(PInteger(P)^);
    tkInt64:
      Result := IntToStr(PInt64(P)^);
    tkBool:
      if PBoolean(P)^ then Result := 'True'
      else Result := 'False';
    tkEnumeration:
      Result := IntToStr(PByte(P)^);
  else
    Result := '<value>';
  end;
end;

procedure TExpect<T>.ToBe(const AExpected: T);
var
  Comparer: IEqualityComparer<T>;
begin
  if Assigned(_ActiveTestSuite) then
    _ActiveTestSuite.FHasAssertions := True;
  Comparer := TEqualityComparer<T>.Default;
  if not Comparer.Equals(FActual, AExpected) then
    raise ETestAssertionError.CreateFmt('Expected %s to be %s',
      [FormatValue(FActual), FormatValue(AExpected)]);
end;

function Expect<T>(const AValue: T): TExpect<T>;
begin
  Result.FActual := AValue;
end;

{ TTestSuite }

constructor TTestSuite.Create(const AName: string);
begin
  inherited Create;
  FName := AName;
  FTests := TList<TTestRegistration>.Create;
  FHasAssertions := False;
end;

destructor TTestSuite.Destroy;
begin
  FTests.Free;
  inherited Destroy;
end;

procedure TTestSuite.BeforeAll;
begin
  // Override in derived classes
end;

procedure TTestSuite.AfterAll;
begin
  // Override in derived classes
end;

procedure TTestSuite.BeforeEach;
begin
  // Override in derived classes
end;

procedure TTestSuite.AfterEach;
begin
  // Override in derived classes
end;

procedure TTestSuite.Test(const AName: string; const AMethod: TTestMethod);
var
  Registration: TTestRegistration;
begin
  Registration.Name := AName;
  Registration.Method := AMethod;
  Registration.Skip := False;
  Registration.SkipReason := '';
  FTests.Add(Registration);
end;

procedure TTestSuite.Skip(const AName: string; const AMethod: TTestMethod; const AReason: string);
var
  Registration: TTestRegistration;
begin
  Registration.Name := AName;
  Registration.Method := AMethod;
  Registration.Skip := True;
  Registration.SkipReason := AReason;
  FTests.Add(Registration);
end;

procedure TTestSuite.Fail(const AMessage: string);
begin
  raise ETestAssertionError.Create(AMessage);
end;

{ TTestRunner }

constructor TTestRunner.Create;
begin
  inherited Create;
  FSuites := TObjectList<TTestSuite>.Create;
  FResults := TList<TTestResult>.Create;
end;

destructor TTestRunner.Destroy;
begin
  FSuites.Free;
  FResults.Free;
  inherited Destroy;
end;

procedure TTestRunner.AddSuite(const ASuiteClass: TTestSuiteClass);
var
  Suite: TTestSuite;
begin
  Suite := ASuiteClass.Create(ASuiteClass.ClassName);
  Suite.FRunner := Self;
  Suite.SetupTests;
  FSuites.Add(Suite);
end;

procedure TTestRunner.AddSuite(const ASuite: TTestSuite);
begin
  ASuite.FRunner := Self;
  ASuite.SetupTests;
  FSuites.Add(ASuite);
end;

procedure TTestRunner.RunTest(const ASuite: TTestSuite; const ATest: TTestRegistration);
var
  PreviousSuite: TTestSuite;
  Result: TTestResult;
  StartTime: TDateTime;

  { The first failure is the test's own; one from AfterEach only follows it. }
  procedure RecordFailure(const AError: TObject);
  var
    Message: string;
  begin
    if AError is Exception then Message := Exception(AError).Message
    else Message := AError.ClassName;
    if Result.Status = tsFail then
    begin
      Result.ErrorMessage := Result.ErrorMessage
        + ' (AfterEach also failed: ' + Message + ')';
      Exit;
    end;
    Result.Status := tsFail;
    Result.ErrorMessage := Message;
    if Assigned(TestErrorDetail) then
      Result.ErrorDetail := TestErrorDetail(AError);
  end;

  procedure RunStep(const AStep: TTestMethod);
  begin
    try
      AStep;
    except
      on E: Exception do RecordFailure(E);
    end;
  end;

begin
  Result := Default(TTestResult);
  Result.Name := ATest.Name;
  Result.SuiteName := ASuite.Name;
  if ATest.Skip then
  begin
    Result.Status := tsSkip;
    Result.ErrorMessage := ATest.SkipReason;
    FResults.Add(Result);
    Exit;
  end;

  ASuite.FCurrentTestName := ATest.Name;
  ASuite.FHasAssertions := False;
  { A test may run a runner of its own and assert afterwards. }
  PreviousSuite := _ActiveTestSuite;
  _ActiveTestSuite := ASuite;

  StartTime := Now;
  Result.Status := tsPass;
  try
    RunStep(ASuite.BeforeEach);
    if Result.Status = tsPass then
    begin
      try
        RunStep(ATest.Method);
      finally
        { An object that is no Exception leaves Run when the test raised it.
          One from AfterEach must not replace it. }
        try
          ASuite.AfterEach;
        except
          on E: TObject do RecordFailure(E);
        end;
      end;
    end;
  finally
    _ActiveTestSuite := PreviousSuite;
  end;
  if (Result.Status = tsPass) and not ASuite.FHasAssertions then
  begin
    Result.Status := tsFail;
    Result.ErrorMessage := 'Test has no assertions';
  end;

  Result.Duration := MilliSecondsBetween(Now, StartTime);
  FResults.Add(Result);
end;

procedure TTestRunner.Run;
var
  ActiveTestCaseFile: string;
  InventoryMode: string;
  Suite: TTestSuite;
  Test: TTestRegistration;
  TestResult: TTestResult;
  {$IFDEF DARWIN}
  DiagnosticThreadName: string;
  {$ENDIF}
begin
  ActiveTestCaseFile := '';
  if not FSilent then
  begin
    InventoryMode := ConsumeCurrentTestInventoryMode;
    if InventoryMode <> '' then WriteLn(InventoryLine);
    if InventoryMode = TEST_INVENTORY_MODE_ONLY then Halt(0);
    ActiveTestCaseFile := ConsumeActiveTestCaseFile;

    WriteLn;
    WriteLn('Running tests...');
    WriteLn;
  end;

  FStartTime := Now;

  for Suite in FSuites do
  begin
    if not FSilent then WriteLn('  ', Suite.Name);

    Suite.BeforeAll;
    try
      for Test in Suite.Tests do
      begin
        Suite.FCurrentTestName := Test.Name;
        {$IFDEF DARWIN}
        if not FSilent then
        begin
          DiagnosticThreadName := Copy('test: ' + Test.Name, 1, 63);
          Pthread_setname_np(PChar(DiagnosticThreadName));
        end;
        {$ENDIF}
        PublishActiveTestCase(ActiveTestCaseFile, Suite.Name, Test.Name);
        RunTest(Suite, Test);
      end;
    finally
      Suite.AfterAll;
    end;
  end;

  if FSilent then Exit;
  PrintResults;
  PrintSummary;

  { A failing suite fails the process by default: lwpt test (and any
    CI gating on it) reads the program's exit code, and requiring
    every consumer test program to remember the
    `ExitCode := TestResultToExitCode` boilerplate proved error-prone
    — a program that omitted it exited 0 with failing assertions and
    lwpt test reported the suite as passing. Computed from this
    runner's own results; a nonzero ExitCode already set elsewhere is
    never lowered. Harnesses that run a deliberately failing suite on
    a throwaway runner (see the canary) reset ExitCode afterwards. }
  for TestResult in FResults do
    if TestResult.Status = tsFail then
    begin
      if ExitCode = 0 then
        ExitCode := 1;
      Break;
    end;
end;

function TTestRunner.InventoryLine: string;
var
  Suite: TTestSuite;
  TestCount: Integer;
begin
  TestCount := 0;
  for Suite in FSuites do Inc(TestCount, Suite.Tests.Count);
  Result := TEST_INVENTORY_PREFIX + IntToStr(FSuites.Count) + #9
    + IntToStr(TestCount);
end;

procedure TTestRunner.PrintResults;
var
  Result: TTestResult;
  StatusString: string;
  StatusColor: string;
begin
  WriteLn;
  WriteLn('Test Results:');
  WriteLn('=============');

  for Result in FResults do
  begin
    case Result.Status of
      tsPass:
        begin
          StatusString := '✓';
          StatusColor := #27 + '[32m'; // Green
        end;
      tsFail:
        begin
          StatusString := '✗';
          StatusColor := #27 + '[31m'; // Red
        end;
      tsSkip:
        begin
          StatusString := '○';
          StatusColor := #27 + '[33m'; // Yellow
        end;
    end;

    Write(StatusColor, '  ', StatusString, ' ', #27 + '[0m');
    Write(Result.SuiteName, ' › ', Result.Name);

    if Result.Duration > 0 then
      Write(Format(' (%d ms)', [Result.Duration]));

    WriteLn;

    if Result.Status = tsFail then
    begin
      WriteLn('    Error: ', Result.ErrorMessage);
      if Result.ErrorDetail <> '' then
        WriteLn('    Detail: ', Result.ErrorDetail);
    end;

    if (Result.Status = tsSkip) and (Result.ErrorMessage <> '') then
      WriteLn('    Skipped: ', Result.ErrorMessage);
  end;
end;

procedure TTestRunner.PrintSummary;
var
  TotalTests, PassedTests, FailedTests, SkippedTests: Integer;
  Duration: Int64;
  Result: TTestResult;
begin
  TotalTests := 0;
  PassedTests := 0;
  FailedTests := 0;
  SkippedTests := 0;

  for Result in FResults do
  begin
    Inc(TotalTests);
    case Result.Status of
      tsPass: Inc(PassedTests);
      tsFail: Inc(FailedTests);
      tsSkip: Inc(SkippedTests);
    end;
  end;

  Duration := MilliSecondsBetween(Now, FStartTime);

  WriteLn;
  WriteLn('Summary:');
  WriteLn('========');
  WriteLn(Format('Total:   %d tests', [TotalTests]));

  if PassedTests > 0 then
    WriteLn(Format(#27'[32mPassed:  %d'#27'[0m', [PassedTests]));

  if FailedTests > 0 then
    WriteLn(Format(#27'[31mFailed:  %d'#27'[0m', [FailedTests]));

  if SkippedTests > 0 then
    WriteLn(Format(#27'[33mSkipped: %d'#27'[0m', [SkippedTests]));

  WriteLn(Format('Time:    %d ms', [Duration]));
  WriteLn;

  if FailedTests > 0 then
    WriteLn(#27'[31mTESTS FAILED'#27'[0m')
  else
    WriteLn(#27'[32mALL TESTS PASSED'#27'[0m');
end;

initialization
  TestRunnerProgram := TTestRunner.Create;

finalization
  TestRunnerProgram.Free;

end.
