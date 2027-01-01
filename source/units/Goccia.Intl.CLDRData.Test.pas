program Goccia.Intl.CLDRData.Test;

{$I Goccia.inc}

uses
  SysUtils,

  TestingPascalLibrary,

  Goccia.Intl.CLDRData,
  Goccia.IntlTypes;

type
  TIntlCLDRDataTests = class(TTestSuite)
  private
    procedure TestPluralRulesOfALanguage;
    procedure TestPluralRulesFallBackToTheLanguage;
    procedure TestPluralRulesOfATagWithItsOwnEntry;
    procedure TestPluralRulesOfAnUnknownLanguage;
  public
    procedure SetupTests; override;
  end;

// The categories the embedded data has rules for, or 'none' without an entry.
// Scripts see this data only where ICU cannot name a locale's categories.
function PluralCategories(const ALocale: string; const ACardinal: Boolean): string;
var
  Rules: TIntlPluralRuleSet;
begin
  if not TryGetPluralRules(ALocale, ACardinal, Rules) then
    Exit('none');
  Result := '';
  if Rules.Zero <> '' then Result := Result + 'zero ';
  if Rules.One <> '' then Result := Result + 'one ';
  if Rules.Two <> '' then Result := Result + 'two ';
  if Rules.Few <> '' then Result := Result + 'few ';
  if Rules.Many <> '' then Result := Result + 'many ';
  if Rules.Other <> '' then Result := Result + 'other';
end;

procedure TIntlCLDRDataTests.SetupTests;
begin
  Test('Plural rules of a language', TestPluralRulesOfALanguage);
  Test('Plural rules of a tag with a script or a region are its language''s',
    TestPluralRulesFallBackToTheLanguage);
  Test('Plural rules of a tag with its own entry',
    TestPluralRulesOfATagWithItsOwnEntry);
  Test('An unknown language has no plural rules',
    TestPluralRulesOfAnUnknownLanguage);
end;

procedure TIntlCLDRDataTests.TestPluralRulesOfALanguage;
begin
  Expect<string>(PluralCategories('en', True)).ToBe('one other');
  Expect<string>(PluralCategories('en', False)).ToBe('one two few other');
  Expect<string>(PluralCategories('ar', True)).ToBe(
    'zero one two few many other');
end;

procedure TIntlCLDRDataTests.TestPluralRulesFallBackToTheLanguage;
begin
  Expect<string>(PluralCategories('en-US', True)).ToBe('one other');
  Expect<string>(PluralCategories('en-US', False)).ToBe('one two few other');
  Expect<string>(PluralCategories('pl-PL', True)).ToBe('one few many other');
  Expect<string>(PluralCategories('sr-Latn-RS', True)).ToBe('one few other');
end;

procedure TIntlCLDRDataTests.TestPluralRulesOfATagWithItsOwnEntry;
var
  Portugal, Brazil, Portuguese: TIntlPluralRuleSet;
begin
  // 0 is "one" in pt and "other" in pt-PT, so their rules for "one" differ
  Expect<Boolean>(TryGetPluralRules('pt', True, Portuguese)).ToBe(True);
  Expect<Boolean>(TryGetPluralRules('pt-PT', True, Portugal)).ToBe(True);
  Expect<Boolean>(TryGetPluralRules('pt-BR', True, Brazil)).ToBe(True);
  Expect<Boolean>(Portugal.One = Portuguese.One).ToBe(False);
  Expect<string>(Brazil.One).ToBe(Portuguese.One);
end;

procedure TIntlCLDRDataTests.TestPluralRulesOfAnUnknownLanguage;
begin
  Expect<string>(PluralCategories('qaa', True)).ToBe('none');
  Expect<string>(PluralCategories('qaa-Latn-US', True)).ToBe('none');
  Expect<string>(PluralCategories('', True)).ToBe('none');
end;

begin
  TestRunnerProgram.AddSuite(TIntlCLDRDataTests.Create('IntlCLDRData'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
