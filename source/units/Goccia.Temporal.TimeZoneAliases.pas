{ The time zone links GocciaScript resolves whatever the tz database in use
  says of them: CLDR's primary identifier of each link, and of UTC's aliases
  UTC itself (ECMA-402 6.5.1 AvailableNamedTimeZoneIdentifiers). }
unit Goccia.Temporal.TimeZoneAliases;

{$I Goccia.inc}

interface

type
  TTimeZoneAliasName = string[32];

  TTimeZoneAlias = record
    Identifier: TTimeZoneAliasName;
    PrimaryIdentifier: TTimeZoneAliasName;
  end;

const
  TIME_ZONE_ALIAS_COUNT = 248;

  { Sorted by Identifier in ASCII lower case, which FindTimeZoneAlias searches
    by. A primary identifier has an entry of its own, naming itself. }
  TIME_ZONE_ALIASES: array[0..TIME_ZONE_ALIAS_COUNT - 1] of TTimeZoneAlias = (
    (Identifier: 'Africa/Asmara'; PrimaryIdentifier: 'Africa/Asmara'),
    (Identifier: 'Africa/Asmera'; PrimaryIdentifier: 'Africa/Asmara'),
    (Identifier: 'Africa/Bamako'; PrimaryIdentifier: 'Africa/Bamako'),
    (Identifier: 'Africa/Cairo'; PrimaryIdentifier: 'Africa/Cairo'),
    (Identifier: 'Africa/Timbuktu'; PrimaryIdentifier: 'Africa/Bamako'),
    (Identifier: 'Africa/Tripoli'; PrimaryIdentifier: 'Africa/Tripoli'),
    (Identifier: 'America/Adak'; PrimaryIdentifier: 'America/Adak'),
    (Identifier: 'America/Anchorage'; PrimaryIdentifier: 'America/Anchorage'),
    (Identifier: 'America/Argentina/Buenos_Aires'; PrimaryIdentifier: 'America/Argentina/Buenos_Aires'),
    (Identifier: 'America/Argentina/Catamarca'; PrimaryIdentifier: 'America/Argentina/Catamarca'),
    (Identifier: 'America/Argentina/ComodRivadavia'; PrimaryIdentifier: 'America/Argentina/Catamarca'),
    (Identifier: 'America/Argentina/Cordoba'; PrimaryIdentifier: 'America/Argentina/Cordoba'),
    (Identifier: 'America/Argentina/Jujuy'; PrimaryIdentifier: 'America/Argentina/Jujuy'),
    (Identifier: 'America/Argentina/Mendoza'; PrimaryIdentifier: 'America/Argentina/Mendoza'),
    (Identifier: 'America/Atikokan'; PrimaryIdentifier: 'America/Atikokan'),
    (Identifier: 'America/Atka'; PrimaryIdentifier: 'America/Adak'),
    (Identifier: 'America/Buenos_Aires'; PrimaryIdentifier: 'America/Argentina/Buenos_Aires'),
    (Identifier: 'America/Catamarca'; PrimaryIdentifier: 'America/Argentina/Catamarca'),
    (Identifier: 'America/Chicago'; PrimaryIdentifier: 'America/Chicago'),
    (Identifier: 'America/Coral_Harbour'; PrimaryIdentifier: 'America/Atikokan'),
    (Identifier: 'America/Cordoba'; PrimaryIdentifier: 'America/Argentina/Cordoba'),
    (Identifier: 'America/Denver'; PrimaryIdentifier: 'America/Denver'),
    (Identifier: 'America/Detroit'; PrimaryIdentifier: 'America/Detroit'),
    (Identifier: 'America/Edmonton'; PrimaryIdentifier: 'America/Edmonton'),
    (Identifier: 'America/Ensenada'; PrimaryIdentifier: 'America/Tijuana'),
    (Identifier: 'America/Fort_Wayne'; PrimaryIdentifier: 'America/Indiana/Indianapolis'),
    (Identifier: 'America/Godthab'; PrimaryIdentifier: 'America/Nuuk'),
    (Identifier: 'America/Halifax'; PrimaryIdentifier: 'America/Halifax'),
    (Identifier: 'America/Havana'; PrimaryIdentifier: 'America/Havana'),
    (Identifier: 'America/Indiana/Indianapolis'; PrimaryIdentifier: 'America/Indiana/Indianapolis'),
    (Identifier: 'America/Indiana/Knox'; PrimaryIdentifier: 'America/Indiana/Knox'),
    (Identifier: 'America/Indianapolis'; PrimaryIdentifier: 'America/Indiana/Indianapolis'),
    (Identifier: 'America/Iqaluit'; PrimaryIdentifier: 'America/Iqaluit'),
    (Identifier: 'America/Jamaica'; PrimaryIdentifier: 'America/Jamaica'),
    (Identifier: 'America/Jujuy'; PrimaryIdentifier: 'America/Argentina/Jujuy'),
    (Identifier: 'America/Kentucky/Louisville'; PrimaryIdentifier: 'America/Kentucky/Louisville'),
    (Identifier: 'America/Knox_IN'; PrimaryIdentifier: 'America/Indiana/Knox'),
    (Identifier: 'America/Los_Angeles'; PrimaryIdentifier: 'America/Los_Angeles'),
    (Identifier: 'America/Louisville'; PrimaryIdentifier: 'America/Kentucky/Louisville'),
    (Identifier: 'America/Manaus'; PrimaryIdentifier: 'America/Manaus'),
    (Identifier: 'America/Mazatlan'; PrimaryIdentifier: 'America/Mazatlan'),
    (Identifier: 'America/Mendoza'; PrimaryIdentifier: 'America/Argentina/Mendoza'),
    (Identifier: 'America/Mexico_City'; PrimaryIdentifier: 'America/Mexico_City'),
    (Identifier: 'America/Montreal'; PrimaryIdentifier: 'America/Toronto'),
    (Identifier: 'America/New_York'; PrimaryIdentifier: 'America/New_York'),
    (Identifier: 'America/Nipigon'; PrimaryIdentifier: 'America/Toronto'),
    (Identifier: 'America/Noronha'; PrimaryIdentifier: 'America/Noronha'),
    (Identifier: 'America/Nuuk'; PrimaryIdentifier: 'America/Nuuk'),
    (Identifier: 'America/Panama'; PrimaryIdentifier: 'America/Panama'),
    (Identifier: 'America/Pangnirtung'; PrimaryIdentifier: 'America/Iqaluit'),
    (Identifier: 'America/Phoenix'; PrimaryIdentifier: 'America/Phoenix'),
    (Identifier: 'America/Porto_Acre'; PrimaryIdentifier: 'America/Rio_Branco'),
    (Identifier: 'America/Rainy_River'; PrimaryIdentifier: 'America/Winnipeg'),
    (Identifier: 'America/Regina'; PrimaryIdentifier: 'America/Regina'),
    (Identifier: 'America/Rio_Branco'; PrimaryIdentifier: 'America/Rio_Branco'),
    (Identifier: 'America/Rosario'; PrimaryIdentifier: 'America/Argentina/Cordoba'),
    (Identifier: 'America/Santa_Isabel'; PrimaryIdentifier: 'America/Tijuana'),
    (Identifier: 'America/Santiago'; PrimaryIdentifier: 'America/Santiago'),
    (Identifier: 'America/Sao_Paulo'; PrimaryIdentifier: 'America/Sao_Paulo'),
    (Identifier: 'America/Shiprock'; PrimaryIdentifier: 'America/Denver'),
    (Identifier: 'America/St_Johns'; PrimaryIdentifier: 'America/St_Johns'),
    (Identifier: 'America/St_Thomas'; PrimaryIdentifier: 'America/St_Thomas'),
    (Identifier: 'America/Thunder_Bay'; PrimaryIdentifier: 'America/Toronto'),
    (Identifier: 'America/Tijuana'; PrimaryIdentifier: 'America/Tijuana'),
    (Identifier: 'America/Toronto'; PrimaryIdentifier: 'America/Toronto'),
    (Identifier: 'America/Vancouver'; PrimaryIdentifier: 'America/Vancouver'),
    (Identifier: 'America/Virgin'; PrimaryIdentifier: 'America/St_Thomas'),
    (Identifier: 'America/Whitehorse'; PrimaryIdentifier: 'America/Whitehorse'),
    (Identifier: 'America/Winnipeg'; PrimaryIdentifier: 'America/Winnipeg'),
    (Identifier: 'America/Yellowknife'; PrimaryIdentifier: 'America/Edmonton'),
    (Identifier: 'Antarctica/McMurdo'; PrimaryIdentifier: 'Antarctica/McMurdo'),
    (Identifier: 'Antarctica/South_Pole'; PrimaryIdentifier: 'Antarctica/McMurdo'),
    (Identifier: 'Arctic/Longyearbyen'; PrimaryIdentifier: 'Arctic/Longyearbyen'),
    (Identifier: 'Asia/Ashgabat'; PrimaryIdentifier: 'Asia/Ashgabat'),
    (Identifier: 'Asia/Ashkhabad'; PrimaryIdentifier: 'Asia/Ashgabat'),
    (Identifier: 'Asia/Calcutta'; PrimaryIdentifier: 'Asia/Kolkata'),
    (Identifier: 'Asia/Choibalsan'; PrimaryIdentifier: 'Asia/Ulaanbaatar'),
    (Identifier: 'Asia/Chongqing'; PrimaryIdentifier: 'Asia/Shanghai'),
    (Identifier: 'Asia/Chungking'; PrimaryIdentifier: 'Asia/Shanghai'),
    (Identifier: 'Asia/Dacca'; PrimaryIdentifier: 'Asia/Dhaka'),
    (Identifier: 'Asia/Dhaka'; PrimaryIdentifier: 'Asia/Dhaka'),
    (Identifier: 'Asia/Harbin'; PrimaryIdentifier: 'Asia/Shanghai'),
    (Identifier: 'Asia/Ho_Chi_Minh'; PrimaryIdentifier: 'Asia/Ho_Chi_Minh'),
    (Identifier: 'Asia/Hong_Kong'; PrimaryIdentifier: 'Asia/Hong_Kong'),
    (Identifier: 'Asia/Istanbul'; PrimaryIdentifier: 'Europe/Istanbul'),
    (Identifier: 'Asia/Jerusalem'; PrimaryIdentifier: 'Asia/Jerusalem'),
    (Identifier: 'Asia/Kashgar'; PrimaryIdentifier: 'Asia/Urumqi'),
    (Identifier: 'Asia/Kathmandu'; PrimaryIdentifier: 'Asia/Kathmandu'),
    (Identifier: 'Asia/Katmandu'; PrimaryIdentifier: 'Asia/Kathmandu'),
    (Identifier: 'Asia/Kolkata'; PrimaryIdentifier: 'Asia/Kolkata'),
    (Identifier: 'Asia/Macao'; PrimaryIdentifier: 'Asia/Macau'),
    (Identifier: 'Asia/Macau'; PrimaryIdentifier: 'Asia/Macau'),
    (Identifier: 'Asia/Makassar'; PrimaryIdentifier: 'Asia/Makassar'),
    (Identifier: 'Asia/Nicosia'; PrimaryIdentifier: 'Asia/Nicosia'),
    (Identifier: 'Asia/Rangoon'; PrimaryIdentifier: 'Asia/Yangon'),
    (Identifier: 'Asia/Saigon'; PrimaryIdentifier: 'Asia/Ho_Chi_Minh'),
    (Identifier: 'Asia/Seoul'; PrimaryIdentifier: 'Asia/Seoul'),
    (Identifier: 'Asia/Shanghai'; PrimaryIdentifier: 'Asia/Shanghai'),
    (Identifier: 'Asia/Singapore'; PrimaryIdentifier: 'Asia/Singapore'),
    (Identifier: 'Asia/Taipei'; PrimaryIdentifier: 'Asia/Taipei'),
    (Identifier: 'Asia/Tehran'; PrimaryIdentifier: 'Asia/Tehran'),
    (Identifier: 'Asia/Tel_Aviv'; PrimaryIdentifier: 'Asia/Jerusalem'),
    (Identifier: 'Asia/Thimbu'; PrimaryIdentifier: 'Asia/Thimphu'),
    (Identifier: 'Asia/Thimphu'; PrimaryIdentifier: 'Asia/Thimphu'),
    (Identifier: 'Asia/Tokyo'; PrimaryIdentifier: 'Asia/Tokyo'),
    (Identifier: 'Asia/Ujung_Pandang'; PrimaryIdentifier: 'Asia/Makassar'),
    (Identifier: 'Asia/Ulaanbaatar'; PrimaryIdentifier: 'Asia/Ulaanbaatar'),
    (Identifier: 'Asia/Ulan_Bator'; PrimaryIdentifier: 'Asia/Ulaanbaatar'),
    (Identifier: 'Asia/Urumqi'; PrimaryIdentifier: 'Asia/Urumqi'),
    (Identifier: 'Asia/Yangon'; PrimaryIdentifier: 'Asia/Yangon'),
    (Identifier: 'Atlantic/Faeroe'; PrimaryIdentifier: 'Atlantic/Faroe'),
    (Identifier: 'Atlantic/Faroe'; PrimaryIdentifier: 'Atlantic/Faroe'),
    (Identifier: 'Atlantic/Jan_Mayen'; PrimaryIdentifier: 'Arctic/Longyearbyen'),
    (Identifier: 'Atlantic/Reykjavik'; PrimaryIdentifier: 'Atlantic/Reykjavik'),
    (Identifier: 'Australia/ACT'; PrimaryIdentifier: 'Australia/Sydney'),
    (Identifier: 'Australia/Adelaide'; PrimaryIdentifier: 'Australia/Adelaide'),
    (Identifier: 'Australia/Brisbane'; PrimaryIdentifier: 'Australia/Brisbane'),
    (Identifier: 'Australia/Broken_Hill'; PrimaryIdentifier: 'Australia/Broken_Hill'),
    (Identifier: 'Australia/Canberra'; PrimaryIdentifier: 'Australia/Sydney'),
    (Identifier: 'Australia/Currie'; PrimaryIdentifier: 'Australia/Hobart'),
    (Identifier: 'Australia/Darwin'; PrimaryIdentifier: 'Australia/Darwin'),
    (Identifier: 'Australia/Hobart'; PrimaryIdentifier: 'Australia/Hobart'),
    (Identifier: 'Australia/LHI'; PrimaryIdentifier: 'Australia/Lord_Howe'),
    (Identifier: 'Australia/Lord_Howe'; PrimaryIdentifier: 'Australia/Lord_Howe'),
    (Identifier: 'Australia/Melbourne'; PrimaryIdentifier: 'Australia/Melbourne'),
    (Identifier: 'Australia/North'; PrimaryIdentifier: 'Australia/Darwin'),
    (Identifier: 'Australia/NSW'; PrimaryIdentifier: 'Australia/Sydney'),
    (Identifier: 'Australia/Perth'; PrimaryIdentifier: 'Australia/Perth'),
    (Identifier: 'Australia/Queensland'; PrimaryIdentifier: 'Australia/Brisbane'),
    (Identifier: 'Australia/South'; PrimaryIdentifier: 'Australia/Adelaide'),
    (Identifier: 'Australia/Sydney'; PrimaryIdentifier: 'Australia/Sydney'),
    (Identifier: 'Australia/Tasmania'; PrimaryIdentifier: 'Australia/Hobart'),
    (Identifier: 'Australia/Victoria'; PrimaryIdentifier: 'Australia/Melbourne'),
    (Identifier: 'Australia/West'; PrimaryIdentifier: 'Australia/Perth'),
    (Identifier: 'Australia/Yancowinna'; PrimaryIdentifier: 'Australia/Broken_Hill'),
    (Identifier: 'Brazil/Acre'; PrimaryIdentifier: 'America/Rio_Branco'),
    (Identifier: 'Brazil/DeNoronha'; PrimaryIdentifier: 'America/Noronha'),
    (Identifier: 'Brazil/East'; PrimaryIdentifier: 'America/Sao_Paulo'),
    (Identifier: 'Brazil/West'; PrimaryIdentifier: 'America/Manaus'),
    (Identifier: 'Canada/Atlantic'; PrimaryIdentifier: 'America/Halifax'),
    (Identifier: 'Canada/Central'; PrimaryIdentifier: 'America/Winnipeg'),
    (Identifier: 'Canada/Eastern'; PrimaryIdentifier: 'America/Toronto'),
    (Identifier: 'Canada/Mountain'; PrimaryIdentifier: 'America/Edmonton'),
    (Identifier: 'Canada/Newfoundland'; PrimaryIdentifier: 'America/St_Johns'),
    (Identifier: 'Canada/Pacific'; PrimaryIdentifier: 'America/Vancouver'),
    (Identifier: 'Canada/Saskatchewan'; PrimaryIdentifier: 'America/Regina'),
    (Identifier: 'Canada/Yukon'; PrimaryIdentifier: 'America/Whitehorse'),
    (Identifier: 'CET'; PrimaryIdentifier: 'Europe/Brussels'),
    (Identifier: 'Chile/Continental'; PrimaryIdentifier: 'America/Santiago'),
    (Identifier: 'Chile/EasterIsland'; PrimaryIdentifier: 'Pacific/Easter'),
    (Identifier: 'CST6CDT'; PrimaryIdentifier: 'America/Chicago'),
    (Identifier: 'Cuba'; PrimaryIdentifier: 'America/Havana'),
    (Identifier: 'EET'; PrimaryIdentifier: 'Europe/Athens'),
    (Identifier: 'Egypt'; PrimaryIdentifier: 'Africa/Cairo'),
    (Identifier: 'Eire'; PrimaryIdentifier: 'Europe/Dublin'),
    (Identifier: 'EST'; PrimaryIdentifier: 'America/Panama'),
    (Identifier: 'EST5EDT'; PrimaryIdentifier: 'America/New_York'),
    (Identifier: 'Etc/GMT'; PrimaryIdentifier: 'UTC'),
    (Identifier: 'Etc/GMT+0'; PrimaryIdentifier: 'UTC'),
    (Identifier: 'Etc/GMT-0'; PrimaryIdentifier: 'UTC'),
    (Identifier: 'Etc/GMT0'; PrimaryIdentifier: 'UTC'),
    (Identifier: 'Etc/Greenwich'; PrimaryIdentifier: 'UTC'),
    (Identifier: 'Etc/UCT'; PrimaryIdentifier: 'UTC'),
    (Identifier: 'Etc/Universal'; PrimaryIdentifier: 'UTC'),
    (Identifier: 'Etc/UTC'; PrimaryIdentifier: 'UTC'),
    (Identifier: 'Etc/Zulu'; PrimaryIdentifier: 'UTC'),
    (Identifier: 'Europe/Athens'; PrimaryIdentifier: 'Europe/Athens'),
    (Identifier: 'Europe/Belfast'; PrimaryIdentifier: 'Europe/London'),
    (Identifier: 'Europe/Brussels'; PrimaryIdentifier: 'Europe/Brussels'),
    (Identifier: 'Europe/Chisinau'; PrimaryIdentifier: 'Europe/Chisinau'),
    (Identifier: 'Europe/Dublin'; PrimaryIdentifier: 'Europe/Dublin'),
    (Identifier: 'Europe/Istanbul'; PrimaryIdentifier: 'Europe/Istanbul'),
    (Identifier: 'Europe/Kiev'; PrimaryIdentifier: 'Europe/Kyiv'),
    (Identifier: 'Europe/Kyiv'; PrimaryIdentifier: 'Europe/Kyiv'),
    (Identifier: 'Europe/Lisbon'; PrimaryIdentifier: 'Europe/Lisbon'),
    (Identifier: 'Europe/London'; PrimaryIdentifier: 'Europe/London'),
    (Identifier: 'Europe/Moscow'; PrimaryIdentifier: 'Europe/Moscow'),
    (Identifier: 'Europe/Nicosia'; PrimaryIdentifier: 'Asia/Nicosia'),
    (Identifier: 'Europe/Tiraspol'; PrimaryIdentifier: 'Europe/Chisinau'),
    (Identifier: 'Europe/Uzhgorod'; PrimaryIdentifier: 'Europe/Kyiv'),
    (Identifier: 'Europe/Warsaw'; PrimaryIdentifier: 'Europe/Warsaw'),
    (Identifier: 'Europe/Zaporozhye'; PrimaryIdentifier: 'Europe/Kyiv'),
    (Identifier: 'GB'; PrimaryIdentifier: 'Europe/London'),
    (Identifier: 'GB-Eire'; PrimaryIdentifier: 'Europe/London'),
    (Identifier: 'GMT'; PrimaryIdentifier: 'UTC'),
    (Identifier: 'GMT+0'; PrimaryIdentifier: 'UTC'),
    (Identifier: 'GMT-0'; PrimaryIdentifier: 'UTC'),
    (Identifier: 'GMT0'; PrimaryIdentifier: 'UTC'),
    (Identifier: 'Greenwich'; PrimaryIdentifier: 'UTC'),
    (Identifier: 'Hongkong'; PrimaryIdentifier: 'Asia/Hong_Kong'),
    (Identifier: 'HST'; PrimaryIdentifier: 'Pacific/Honolulu'),
    (Identifier: 'Iceland'; PrimaryIdentifier: 'Atlantic/Reykjavik'),
    (Identifier: 'Iran'; PrimaryIdentifier: 'Asia/Tehran'),
    (Identifier: 'Israel'; PrimaryIdentifier: 'Asia/Jerusalem'),
    (Identifier: 'Jamaica'; PrimaryIdentifier: 'America/Jamaica'),
    (Identifier: 'Japan'; PrimaryIdentifier: 'Asia/Tokyo'),
    (Identifier: 'Kwajalein'; PrimaryIdentifier: 'Pacific/Kwajalein'),
    (Identifier: 'Libya'; PrimaryIdentifier: 'Africa/Tripoli'),
    (Identifier: 'MET'; PrimaryIdentifier: 'Europe/Brussels'),
    (Identifier: 'Mexico/BajaNorte'; PrimaryIdentifier: 'America/Tijuana'),
    (Identifier: 'Mexico/BajaSur'; PrimaryIdentifier: 'America/Mazatlan'),
    (Identifier: 'Mexico/General'; PrimaryIdentifier: 'America/Mexico_City'),
    (Identifier: 'MST'; PrimaryIdentifier: 'America/Phoenix'),
    (Identifier: 'MST7MDT'; PrimaryIdentifier: 'America/Denver'),
    (Identifier: 'Navajo'; PrimaryIdentifier: 'America/Denver'),
    (Identifier: 'NZ'; PrimaryIdentifier: 'Pacific/Auckland'),
    (Identifier: 'NZ-CHAT'; PrimaryIdentifier: 'Pacific/Chatham'),
    (Identifier: 'Pacific/Auckland'; PrimaryIdentifier: 'Pacific/Auckland'),
    (Identifier: 'Pacific/Chatham'; PrimaryIdentifier: 'Pacific/Chatham'),
    (Identifier: 'Pacific/Chuuk'; PrimaryIdentifier: 'Pacific/Chuuk'),
    (Identifier: 'Pacific/Easter'; PrimaryIdentifier: 'Pacific/Easter'),
    (Identifier: 'Pacific/Enderbury'; PrimaryIdentifier: 'Pacific/Kanton'),
    (Identifier: 'Pacific/Honolulu'; PrimaryIdentifier: 'Pacific/Honolulu'),
    (Identifier: 'Pacific/Johnston'; PrimaryIdentifier: 'Pacific/Honolulu'),
    (Identifier: 'Pacific/Kanton'; PrimaryIdentifier: 'Pacific/Kanton'),
    (Identifier: 'Pacific/Kwajalein'; PrimaryIdentifier: 'Pacific/Kwajalein'),
    (Identifier: 'Pacific/Pago_Pago'; PrimaryIdentifier: 'Pacific/Pago_Pago'),
    (Identifier: 'Pacific/Pohnpei'; PrimaryIdentifier: 'Pacific/Pohnpei'),
    (Identifier: 'Pacific/Ponape'; PrimaryIdentifier: 'Pacific/Pohnpei'),
    (Identifier: 'Pacific/Samoa'; PrimaryIdentifier: 'Pacific/Pago_Pago'),
    (Identifier: 'Pacific/Truk'; PrimaryIdentifier: 'Pacific/Chuuk'),
    (Identifier: 'Pacific/Yap'; PrimaryIdentifier: 'Pacific/Chuuk'),
    (Identifier: 'Poland'; PrimaryIdentifier: 'Europe/Warsaw'),
    (Identifier: 'Portugal'; PrimaryIdentifier: 'Europe/Lisbon'),
    (Identifier: 'PRC'; PrimaryIdentifier: 'Asia/Shanghai'),
    (Identifier: 'PST8PDT'; PrimaryIdentifier: 'America/Los_Angeles'),
    (Identifier: 'ROC'; PrimaryIdentifier: 'Asia/Taipei'),
    (Identifier: 'ROK'; PrimaryIdentifier: 'Asia/Seoul'),
    (Identifier: 'Singapore'; PrimaryIdentifier: 'Asia/Singapore'),
    (Identifier: 'Turkey'; PrimaryIdentifier: 'Europe/Istanbul'),
    (Identifier: 'UCT'; PrimaryIdentifier: 'UTC'),
    (Identifier: 'Universal'; PrimaryIdentifier: 'UTC'),
    (Identifier: 'US/Alaska'; PrimaryIdentifier: 'America/Anchorage'),
    (Identifier: 'US/Aleutian'; PrimaryIdentifier: 'America/Adak'),
    (Identifier: 'US/Arizona'; PrimaryIdentifier: 'America/Phoenix'),
    (Identifier: 'US/Central'; PrimaryIdentifier: 'America/Chicago'),
    (Identifier: 'US/East-Indiana'; PrimaryIdentifier: 'America/Indiana/Indianapolis'),
    (Identifier: 'US/Eastern'; PrimaryIdentifier: 'America/New_York'),
    (Identifier: 'US/Hawaii'; PrimaryIdentifier: 'Pacific/Honolulu'),
    (Identifier: 'US/Indiana-Starke'; PrimaryIdentifier: 'America/Indiana/Knox'),
    (Identifier: 'US/Michigan'; PrimaryIdentifier: 'America/Detroit'),
    (Identifier: 'US/Mountain'; PrimaryIdentifier: 'America/Denver'),
    (Identifier: 'US/Pacific'; PrimaryIdentifier: 'America/Los_Angeles'),
    (Identifier: 'US/Samoa'; PrimaryIdentifier: 'Pacific/Pago_Pago'),
    (Identifier: 'UTC'; PrimaryIdentifier: 'UTC'),
    (Identifier: 'W-SU'; PrimaryIdentifier: 'Europe/Moscow'),
    (Identifier: 'WET'; PrimaryIdentifier: 'Europe/Lisbon'),
    (Identifier: 'Zulu'; PrimaryIdentifier: 'UTC')
  );

{ The index in TIME_ZONE_ALIASES of AIdentifier in any ASCII case, or -1. }
function FindTimeZoneAlias(const AIdentifier: string): Integer;

implementation

function ASCIILower(const ACode: Integer): Integer; inline;
begin
  if (ACode >= Ord('A')) and (ACode <= Ord('Z')) then
    Result := ACode + 32
  else
    Result := ACode;
end;

{ AIdentifier against AName in ASCII lower case: below, at or above zero.
  Compared in place: converting AName to a string would allocate one for each
  entry a search looks at. }
function CompareWithName(const AIdentifier: string;
  const AName: TTimeZoneAliasName): Integer;
var
  Index: Integer;
begin
  for Index := 1 to Length(AName) do
  begin
    if Index > Length(AIdentifier) then
      Exit(-1);
    Result := ASCIILower(Ord(AIdentifier[Index])) -
      ASCIILower(Ord(AName[Index]));
    if Result <> 0 then
      Exit;
  end;
  Result := Length(AIdentifier) - Length(AName);
end;

function FindTimeZoneAlias(const AIdentifier: string): Integer;
var
  Low, High, Mid, Order: Integer;
begin
  Low := 0;
  High := TIME_ZONE_ALIAS_COUNT - 1;
  while Low <= High do
  begin
    Mid := (Low + High) div 2;
    Order := CompareWithName(AIdentifier, TIME_ZONE_ALIASES[Mid].Identifier);
    if Order = 0 then
      Exit(Mid);
    if Order < 0 then
      High := Mid - 1
    else
      Low := Mid + 1;
  end;
  Result := -1;
end;

end.
