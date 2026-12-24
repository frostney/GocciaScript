program IntlLocaleResolver.Test;

{$I Shared.inc}

uses
  SysUtils,

  AllocationCounter,
  IntlICU,
  IntlLocaleResolver,
  IntlTypes,
  TestingPascalLibrary;

type
  TIntlLocaleResolverTests = class(TTestSuite)
  private
    procedure TestAvailableLocalesAllocations;
    procedure TestAvailableLocales;
    procedure TestCanonicalTagWithoutVariants;
  public
    procedure SetupTests; override;
  end;

procedure TIntlLocaleResolverTests.SetupTests;
begin
  // first: the available locales are read once per process
  Test('Reading the available locales allocates in proportion to their number',
    TestAvailableLocalesAllocations);
  Test('IsAvailableLocale finds ICU''s language and regional locales',
    TestAvailableLocales);
  Test('CanonicalizeUnicodeLocaleId adds no variant to a tag without one',
    TestCanonicalTagWithoutVariants);
end;

// A process's first use of Intl reads them, so a scan of the list per locale,
// or ICU's round trip for each, is tens of milliseconds a script waits. Both
// allocate strings, and a count holds on a busy machine where a time does not.
procedure TIntlLocaleResolverTests.TestAvailableLocalesAllocations;
const
  MAX_ALLOCATIONS_PER_LOCALE = 60;
var
  Locales: IntlTypes.TStringArray;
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
  if Allocations > Int64(Length(Locales)) * MAX_ALLOCATIONS_PER_LOCALE then
    Fail(Format('%d allocations for %d locales; expected at most %d each',
      [Allocations, Length(Locales), MAX_ALLOCATIONS_PER_LOCALE]));
end;

procedure TIntlLocaleResolverTests.TestAvailableLocales;
begin
  Expect<Boolean>(HasAvailableLocales).ToBe(IntlICUAvailable);
  Expect<Boolean>(IsAvailableLocale('en')).ToBe(IntlICUAvailable);
  Expect<Boolean>(IsAvailableLocale('ar-EG')).ToBe(IntlICUAvailable);
  Expect<Boolean>(IsAvailableLocale('zh-Hant-TW')).ToBe(IntlICUAvailable);
  Expect<Boolean>(IsAvailableLocale('es-419')).ToBe(IntlICUAvailable);
  // an ICU ID, a Unicode extension, an unknown language and no tag at all
  Expect<Boolean>(IsAvailableLocale('ar_EG')).ToBe(False);
  Expect<Boolean>(IsAvailableLocale('en-US-u-va-posix')).ToBe(False);
  Expect<Boolean>(IsAvailableLocale('xx')).ToBe(False);
  Expect<Boolean>(IsAvailableLocale('')).ToBe(False);
end;

procedure TIntlLocaleResolverTests.TestCanonicalTagWithoutVariants;
begin
  // ICU reads a private-use lvariant subtag as a variant of its own
  Expect<string>(CanonicalizeUnicodeLocaleId('en-x-lvariant-foobar'))
    .ToBe('en-x-lvariant-foobar');
  Expect<string>(CanonicalizeUnicodeLocaleId('EN-latn-us'))
    .ToBe('en-Latn-US');
  Expect<string>(CanonicalizeUnicodeLocaleId('sl-rozaj-biske-1994'))
    .ToBe('sl-1994-biske-rozaj');
end;

begin
  TestRunnerProgram.AddSuite(TIntlLocaleResolverTests.Create(
    'IntlLocaleResolver'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
