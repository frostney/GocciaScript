program Goccia.IntlLocaleResolver.Test;

{$I Goccia.inc}

uses
  SysUtils,

  TestingPascalLibrary,

  Goccia.AllocationCounter,
  Goccia.IntlICU,
  Goccia.IntlLocaleResolver,
  Goccia.IntlTypes;

type
  TIntlLocaleResolverTests = class(TTestSuite)
  private
    procedure TestAvailableLocalesAllocations;
  public
    procedure SetupTests; override;
  end;

procedure TIntlLocaleResolverTests.SetupTests;
begin
  // the available locales are read once per process, so this is the only test
  Test('Reading the available locales allocates little for each',
    TestAvailableLocalesAllocations);
end;

// A process's first use of Intl reads them, about 860, so work that each of
// them repeats is work a script waits for. A count holds on a busy machine
// where a time does not. Each takes about 25; a comparison with every earlier
// one takes 850 more, decoding the CLDR keys it is looked up among 150 more,
// and a round trip through ICU 9 more. What ICU allocates itself is not
// counted, so a call into it that hands back little is not seen here.
procedure TIntlLocaleResolverTests.TestAvailableLocalesAllocations;
const
  MAX_ALLOCATIONS_PER_LOCALE = 30;
  { the set itself, which is empty without ICU }
  FIXED_ALLOCATIONS = 100;
var
  Locales: Goccia.IntlTypes.TStringArray;
  Allocations: Int64;
begin
  // ICU itself is loaded outside the count
  TryICUGetAvailableLocales(Locales);
  StartCountingAllocations;
  try
    HasAvailableLocales;
  finally
    Allocations := StopCountingAllocations;
  end;
  Expect<Boolean>(HasAvailableLocales).ToBe(Length(Locales) > 0);
  if Allocations > FIXED_ALLOCATIONS +
     Int64(Length(Locales)) * MAX_ALLOCATIONS_PER_LOCALE then
    Fail(Format('%d allocations for %d locales; expected at most %d each',
      [Allocations, Length(Locales), MAX_ALLOCATIONS_PER_LOCALE]));
end;

begin
  TestRunnerProgram.AddSuite(TIntlLocaleResolverTests.Create(
    'IntlLocaleResolver'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
