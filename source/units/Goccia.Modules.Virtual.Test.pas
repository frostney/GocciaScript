program Goccia.Modules.Virtual.Test;

{$I Goccia.inc}

uses
  Classes,
  SysUtils,

  TestingPascalLibrary,

  Goccia.Modules.Virtual,
  Goccia.ProcessEncoding,
  Goccia.TestSetup;

type
  { Under the applications' string manager (Goccia.ProcessEncoding, which this program uses) a character outside the code
    page converts to '?' in an `in` test, so a virtual address once took its first non-ASCII character for the start
    of a query. }
  TVirtualModuleAddressTests = class(TTestSuite)
  private
    procedure TestRelativeImportKeepsANonASCIIDirectory;
    procedure TestRelativeImportStillDropsTheQuery;
    procedure TestDotDotAfterAMalformedSegmentIsKept;
    procedure TestNonASCIISegmentsStayApartUnderAnASCIICodePage;
  public
    procedure SetupTests; override;
  end;

procedure TVirtualModuleAddressTests.SetupTests;
begin
  Test('A relative import keeps a non-ASCII directory of its importer', TestRelativeImportKeepsANonASCIIDirectory);
  Test('A relative import still drops its importer''s query and fragment', TestRelativeImportStillDropsTheQuery);
  Test('A `..` after a segment with an unpaired surrogate or a NUL is kept', TestDotDotAfterAMalformedSegmentIsKept);
  Test('Two addresses that differ only in a non-ASCII segment stay apart under an ASCII code page',
    TestNonASCIISegmentsStayApartUnderAnASCIICodePage);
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

procedure TVirtualModuleAddressTests.TestDotDotAfterAMalformedSegmentIsKept;
begin
  { folding it would name mem:/y.js, another module (ADR 0372) }
  Expect<string>(ResolveRelativeVirtualAddress('./dir' + #$D800 + '/../y.js', 'mem:/a.js')).ToBe(
    'mem:/dir' + #$D800 + '/../y.js');
  Expect<string>(ResolveRelativeVirtualAddress('./dir' + #0 + '/../../y.js', 'mem:/lib/a.js')).ToBe(
    'mem:/lib/dir' + #0 + '/../../y.js');
  { before the segment, `..` and `.` fold as in any address }
  Expect<string>(ResolveRelativeVirtualAddress('../d/./x' + #$DC00 + '/../y.js', 'mem:/lib/a.js')).ToBe(
    'mem:/d/x' + #$DC00 + '/../y.js');
  Expect<string>(ResolveRelativeVirtualAddress('./dir/../y.js', 'mem:/a.js')).ToBe('mem:/y.js');
end;

procedure TVirtualModuleAddressTests.TestRelativeImportStillDropsTheQuery;
begin
  Expect<string>(ResolveRelativeVirtualAddress('./b.js', 'mem:/lib/a.js?v=1')).ToBe('mem:/lib/b.js');
  Expect<string>(ResolveRelativeVirtualAddress('./b.js', 'mem:/lib/a.js#x')).ToBe('mem:/lib/b.js');
end;

{ an ASCII system code page (no shipped program has one any more, ADR 0280):
  a list of the code page's strings would turn both segments into '?' }
procedure TVirtualModuleAddressTests.TestNonASCIISegmentsStayApartUnderAnASCIICodePage;
const
  CP_ASCII = 20127;
var
  Registry: TGocciaVirtualModuleRegistry;
  Saved: TSystemCodePage;
  First, Second: string;
begin
  First := 'mem:/' + #$65E5 + '/a.js';
  Second := 'mem:/' + #$672C + '/a.js';
  Saved := DefaultSystemCodePage;
  DefaultSystemCodePage := CP_ASCII;
  try
    Registry := TGocciaVirtualModuleRegistry.Create;
    try
      Registry.AddText(First, '', vmctJavaScript, 'export const which = "first";');
      Registry.AddText(Second, '', vmctJavaScript, 'export const which = "second";');
      Expect<string>(Registry.CanonicalAddress(First, '')).ToBe(First);
      Expect<string>(Registry.CanonicalAddress(Second, '')).ToBe(Second);
      Expect<Boolean>(Registry.Contains(First)).ToBe(True);
      Expect<Boolean>(Registry.Contains(Second)).ToBe(True);
      Expect<string>(ResolveRelativeVirtualAddress('../' + #$672C + '/a.js', First)).ToBe(Second);
    finally
      Registry.Free;
    end;
  finally
    DefaultSystemCodePage := Saved;
  end;
end;

begin
  TestRunnerProgram.AddSuite(TVirtualModuleAddressTests.Create('Virtual module addresses'));
  RunGocciaTests;

  ExitCode := TestResultToExitCode;
end.
