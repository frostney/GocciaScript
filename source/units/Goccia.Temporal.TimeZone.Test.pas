program Goccia.Temporal.TimeZone.Test;

{$I Goccia.inc}

uses
  {$IFDEF UNIX}
  BaseUnix,
  {$ENDIF}
  SysUtils,

  TestingPascalLibrary,

  Goccia.Temporal.TimeZone,
  Goccia.Temporal.TimeZoneAliases;

type
  TTemporalTimeZoneTests = class(TTestSuite)
  private
    procedure TestLinuxZoneInfoLink;
    procedure TestRelativeZoneInfoLink;
    procedure TestMacOSDefaultZoneInfoLink;
    procedure TestMacOSTimeZoneDatabaseLink;
    procedure TestDotSegmentsAreResolved;
    procedure TestTargetOutsideZoneInfoFallsBackToUTC;
    procedure TestZoneInfoPrefixNeedsDirectoryBoundary;
    procedure TestEmptyOrBareDirectoryFallsBackToUTC;
    procedure TestAliasTableIsSorted;
    procedure TestAliasesResolveInAnyCase;
    procedure TestUnknownNamesHaveNoAlias;
    procedure TestIdentifiersEqual;
    {$IFDEF UNIX}
    procedure TestSystemTimeZoneFollowsLocalTimeLink;
    {$ENDIF}
  public
    procedure SetupTests; override;
  end;

procedure TTemporalTimeZoneTests.SetupTests;
begin
  Test('a /usr/share/zoneinfo link names its zone', TestLinuxZoneInfoLink);
  Test('a relative link resolves against /etc', TestRelativeZoneInfoLink);
  Test('a macOS zoneinfo.default link names its zone',
    TestMacOSDefaultZoneInfoLink);
  Test('a macOS /var/db/timezone link names its zone',
    TestMacOSTimeZoneDatabaseLink);
  Test('dot segments in the link are resolved', TestDotSegmentsAreResolved);
  Test('a link outside zoneinfo falls back to UTC',
    TestTargetOutsideZoneInfoFallsBackToUTC);
  Test('the zoneinfo prefix must end at a directory boundary',
    TestZoneInfoPrefixNeedsDirectoryBoundary);
  Test('an empty link or the bare directory falls back to UTC',
    TestEmptyOrBareDirectoryFallsBackToUTC);
  Test('the alias table is sorted for its search', TestAliasTableIsSorted);
  Test('a link and its primary resolve in any case',
    TestAliasesResolveInAnyCase);
  Test('a name the table lacks has no alias', TestUnknownNamesHaveNoAlias);
  Test('zones are equal when their primary identifiers are',
    TestIdentifiersEqual);
  {$IFDEF UNIX}
  Test('the system time zone follows the /etc/localtime link',
    TestSystemTimeZoneFollowsLocalTimeLink);
  {$ENDIF}
end;

procedure TTemporalTimeZoneTests.TestLinuxZoneInfoLink;
begin
  Expect<string>(TimeZoneIdFromLocalTimeLink(
    '/usr/share/zoneinfo/Europe/London')).ToBe('Europe/London');
  Expect<string>(TimeZoneIdFromLocalTimeLink(
    '/usr/share/zoneinfo/Etc/UTC')).ToBe('Etc/UTC');
  Expect<string>(TimeZoneIdFromLocalTimeLink(
    '/usr/share/zoneinfo/America/Argentina/Buenos_Aires')).ToBe(
    'America/Argentina/Buenos_Aires');
end;

procedure TTemporalTimeZoneTests.TestRelativeZoneInfoLink;
begin
  Expect<string>(TimeZoneIdFromLocalTimeLink(
    '../usr/share/zoneinfo/America/New_York')).ToBe('America/New_York');
end;

procedure TTemporalTimeZoneTests.TestMacOSDefaultZoneInfoLink;
begin
  Expect<string>(TimeZoneIdFromLocalTimeLink(
    '/usr/share/zoneinfo.default/Asia/Tokyo')).ToBe('Asia/Tokyo');
end;

procedure TTemporalTimeZoneTests.TestMacOSTimeZoneDatabaseLink;
begin
  Expect<string>(TimeZoneIdFromLocalTimeLink(
    '/var/db/timezone/zoneinfo/Europe/Berlin')).ToBe('Europe/Berlin');
end;

procedure TTemporalTimeZoneTests.TestDotSegmentsAreResolved;
begin
  Expect<string>(TimeZoneIdFromLocalTimeLink(
    '/usr/share/zoneinfo/./Europe/../Europe/Paris')).ToBe('Europe/Paris');
  Expect<string>(TimeZoneIdFromLocalTimeLink(
    '/usr//share/zoneinfo/Australia/Sydney')).ToBe('Australia/Sydney');
end;

procedure TTemporalTimeZoneTests.TestTargetOutsideZoneInfoFallsBackToUTC;
begin
  Expect<string>(TimeZoneIdFromLocalTimeLink(
    '/opt/zones/Europe/London')).ToBe('UTC');
  Expect<string>(TimeZoneIdFromLocalTimeLink(
    '/usr/share/zoneinfo/../Europe/London')).ToBe('UTC');
end;

procedure TTemporalTimeZoneTests.TestZoneInfoPrefixNeedsDirectoryBoundary;
begin
  Expect<string>(TimeZoneIdFromLocalTimeLink(
    '/usr/share/zoneinfoextra/Europe/London')).ToBe('UTC');
end;

procedure TTemporalTimeZoneTests.TestEmptyOrBareDirectoryFallsBackToUTC;
begin
  Expect<string>(TimeZoneIdFromLocalTimeLink('')).ToBe('UTC');
  Expect<string>(TimeZoneIdFromLocalTimeLink('/usr/share/zoneinfo')).ToBe(
    'UTC');
  Expect<string>(TimeZoneIdFromLocalTimeLink('/usr/share/zoneinfo/')).ToBe(
    'UTC');
end;

procedure TTemporalTimeZoneTests.TestAliasTableIsSorted;
var
  Index: Integer;
begin
  for Index := 1 to TIME_ZONE_ALIAS_COUNT - 1 do
    Expect<Boolean>(LowerCase(string(TIME_ZONE_ALIASES[Index - 1].Identifier)) <
      LowerCase(string(TIME_ZONE_ALIASES[Index].Identifier))).ToBe(True);
end;

procedure TTemporalTimeZoneTests.TestAliasesResolveInAnyCase;
var
  Identifier, Primary: string;
  Index: Integer;
begin
  for Index := 0 to TIME_ZONE_ALIAS_COUNT - 1 do
  begin
    Identifier := string(TIME_ZONE_ALIASES[Index].Identifier);
    Expect<Integer>(FindTimeZoneAlias(Identifier)).ToBe(Index);
    Expect<Integer>(FindTimeZoneAlias(LowerCase(Identifier))).ToBe(Index);
    Expect<Integer>(FindTimeZoneAlias(UpperCase(Identifier))).ToBe(Index);
    // A primary identifier has an entry of its own, naming itself.
    Expect<Boolean>(TryKnownPrimaryTimeZoneIdentifier(
      string(TIME_ZONE_ALIASES[Index].PrimaryIdentifier), Primary)).ToBe(True);
    Expect<string>(Primary).ToBe(
      string(TIME_ZONE_ALIASES[Index].PrimaryIdentifier));
  end;
end;

procedure TTemporalTimeZoneTests.TestUnknownNamesHaveNoAlias;
begin
  Expect<Integer>(FindTimeZoneAlias('')).ToBe(-1);
  Expect<Integer>(FindTimeZoneAlias('!')).ToBe(-1);
  Expect<Integer>(FindTimeZoneAlias('Africa/Abidjan')).ToBe(-1);
  Expect<Integer>(FindTimeZoneAlias('UT')).ToBe(-1);
  Expect<Integer>(FindTimeZoneAlias('UTCx')).ToBe(-1);
  Expect<Integer>(FindTimeZoneAlias('zzz')).ToBe(-1);
end;

procedure TTemporalTimeZoneTests.TestIdentifiersEqual;
begin
  Expect<Boolean>(TimeZoneIdentifiersEqual('Etc/GMT+0', 'zulu')).ToBe(True);
  Expect<Boolean>(TimeZoneIdentifiersEqual('utc', 'Etc/Greenwich')).ToBe(True);
  Expect<Boolean>(TimeZoneIdentifiersEqual('Asia/Calcutta',
    'Asia/Kolkata')).ToBe(True);
  Expect<Boolean>(TimeZoneIdentifiersEqual('Asia/Calcutta', 'UTC')).ToBe(False);
  Expect<Boolean>(TimeZoneIdentifiersEqual('Africa/Abidjan',
    'Africa/Accra')).ToBe(False);
  Expect<Boolean>(TimeZoneIdentifiersEqual('+01:00', '+0100')).ToBe(True);
  Expect<Boolean>(TimeZoneIdentifiersEqual('+00:00', 'UTC')).ToBe(False);
end;

{$IFDEF UNIX}
{ Reads the machine's own link independently of GetSystemTimeZoneId, so this
  holds whatever zone the machine is set to. }
procedure TTemporalTimeZoneTests.TestSystemTimeZoneFollowsLocalTimeLink;
var
  Expected: string;
begin
  Expected := TimeZoneIdFromLocalTimeLink(string(fpReadLink('/etc/localtime')));
  if not IsValidTimeZone(Expected) then
    Expected := 'UTC';
  Expect<string>(GetSystemTimeZoneId).ToBe(Expected);
end;
{$ENDIF}

begin
  TestRunnerProgram.AddSuite(TTemporalTimeZoneTests.Create(
    'Temporal time zone'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
