program Goccia.Modules.Virtual.Test;

{$I Goccia.inc}

uses
  Classes,
  SysUtils,

  ProcessEncoding,
  TestingPascalLibrary,

  Goccia.Modules.Virtual,
  Goccia.TestSetup;

type
  { Under the applications' string manager (ProcessEncoding, which this program uses) a character outside the code
    page converts to '?' in an `in` test, so a virtual address once took its first non-ASCII character for the start
    of a query. }
  TVirtualModuleAddressTests = class(TTestSuite)
  private
    procedure TestRelativeImportKeepsANonASCIIDirectory;
    procedure TestRelativeImportStillDropsTheQuery;
  public
    procedure SetupTests; override;
  end;

procedure TVirtualModuleAddressTests.SetupTests;
begin
  Test('A relative import keeps a non-ASCII directory of its importer', TestRelativeImportKeepsANonASCIIDirectory);
  Test('A relative import still drops its importer''s query and fragment', TestRelativeImportStillDropsTheQuery);
end;

procedure TVirtualModuleAddressTests.TestRelativeImportKeepsANonASCIIDirectory;
begin
  Expect<string>(ResolveRelativeVirtualAddress('./b.js', 'mem:/caf' + #$00E9 + '/a.js')).ToBe(
    'mem:/caf' + #$00E9 + '/b.js');
  Expect<string>(ResolveRelativeVirtualAddress('./b.js', 'mem:/' + #$65E5 + #$672C + '/a.js')).ToBe(
    'mem:/' + #$65E5 + #$672C + '/b.js');
  Expect<string>(ResolveRelativeVirtualAddress('./b.js', 'mem:/x' + #$0100 + 'y/a.js?v=1')).ToBe(
    'mem:/x' + #$0100 + 'y/b.js');
end;

procedure TVirtualModuleAddressTests.TestRelativeImportStillDropsTheQuery;
begin
  Expect<string>(ResolveRelativeVirtualAddress('./b.js', 'mem:/lib/a.js?v=1')).ToBe('mem:/lib/b.js');
  Expect<string>(ResolveRelativeVirtualAddress('./b.js', 'mem:/lib/a.js#x')).ToBe('mem:/lib/b.js');
end;

begin
  TestRunnerProgram.AddSuite(TVirtualModuleAddressTests.Create('Virtual module addresses'));
  RunGocciaTests;

  ExitCode := TestResultToExitCode;
end.
