unit Goccia.Temporal;
{ Temporal: the spec's operations and objects are written in JS (prelude/temporal.js -> Goccia.Temporal.inc) and
  snapshotted; this unit gives the prelude what JS cannot reach: the clock, the time zone database and the system
  time zone. Zones come as TZif files from GOCCIA_TZDIR or /usr/share/zoneinfo, the zone and link names from that
  directory's tzdata.zi, as in Goccia (ADR 0034); without them (Windows, a macOS without tzdata.zi) from the tz
  data the binary embeds (Goccia.Temporal.TimeZoneData). The prelude parses them and caches each zone. }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$MINFPCONSTPREC 64}

interface

uses
  Goccia.Core;

procedure InitTemporal;
{ what the Temporal prelude returns, for the Intl prelude and Goccia.Date (undefined before InitTemporal): its
  deferred build's group (Goccia.LazySetup), whose result is the internals Intl formats Temporal values with,
  whenBuilt, and instantOfDate, Date.prototype.toTemporalInstant's instant of a time value, which runs the build first
  when nothing has }
function TemporalInternals: TValue;

implementation

uses
  {$IFDEF UNIX}BaseUnix, {$ENDIF}SysUtils, Classes, Goccia.BigInteger, Goccia.Instructions, Goccia.VM, Goccia.BigIntV,
  Goccia.Snapshot, Goccia.Temporal.Utils, Goccia.Temporal.Calendar, Goccia.Temporal.TimeZone,
  Goccia.Temporal.TimeZoneData, Goccia.EngineFault, Goccia.LazySetup,
  Goccia.ThreadState, Goccia.ProcessEncoding;

{$I Goccia.Temporal.inc}

const
  SYSTEM_ZONE_DIR = '/usr/share/zoneinfo/';

{ GOCCIA_TZDIR ('' when unset), read before the system's zone directory for each file, as GocciaScript reads it: a
  path whose bytes are read as UTF-8, as every file name is (EnvironmentHostPath, ADR 0340) }
function EnvZoneDir: string;
begin
  Result := EnvironmentHostPath('GOCCIA_TZDIR');
  if Result <> '' then Result := IncludeTrailingPathDelimiter(Result);
end;

{ the file's bytes as a string of code units 0..255, or undefined when it cannot be read }
function FileBytes(const Path: string): TValue;
var F: TFileStream; B: TBytes; S: UnicodeString; I: Integer;
begin
  Result := VUndefined;
  if not FileExists(Path) then Exit;
  try
    F := TFileStream.Create(Path, fmOpenRead or fmShareDenyNone);
    try
      SetLength(B, F.Size);
      if Length(B) > 0 then F.ReadBuffer(B[0], Length(B));
    finally
      F.Free;
    end;
  except
    on E: Exception do
    begin
      { without memory for it the file is not absent }
      if IsEngineFault(E) or (E is EOutOfMemory) then raise;
      Exit;
    end;
  end;
  SetLength(S, Length(B));
  for I := 0 to High(B) do S[I + 1] := WideChar(B[I]);
  Result := StrFromUnicode(S);
end;

{ nowNs(): the current time, nanoseconds since the epoch, as a BigInt }
function Temporal_NowNs(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Ns: Int64; Ms: Double;
begin
  if EpochOverride(Ms) then
  begin
    Res := BigToValue(TBigInteger.FromInt64(Trunc(Ms)).Multiply(TBigInteger.FromInt64(1000000)));
    Exit(True);
  end;
  { the host's epoch clock (the deterministic profile's, or a provider module's, which may throw), else the system's }
  if not HostEpochNs(Ns) then Exit(False);
  Res := BigToValue(TBigInteger.FromInt64(Ns));
  Result := True;
end;

{ the embedded tz data's file for zone Name, as FileBytes gives a file; undefined when it has none }
function EmbeddedZoneBytes(const Name: string): TValue;
var B: TBytes; S: UnicodeString; I: Integer;
begin
  Result := VUndefined;
  if not TryGetEmbeddedTimeZoneFile(Name, B) then Exit;
  SetLength(S, Length(B));
  for I := 0 to High(B) do S[I + 1] := WideChar(B[I]);
  Result := StrFromUnicode(S);
end;

{ the embedded tz data's names as tzdata.zi lines: a name whose primary identifier is another is a link to it }
function EmbeddedZoneIndex: TValue;
var Names: TEmbeddedTimeZoneFileNameArray; Text: TStringBuilder; I: Integer; Primary: string;
begin
  Result := VUndefined;
  if not TryGetEmbeddedTimeZoneFileNames(Names) or (Length(Names) = 0) then Exit;
  Text := TStringBuilder.Create;
  try
    for I := 0 to High(Names) do
      if TryKnownPrimaryTimeZoneIdentifier(Names[I], Primary) and (Primary <> Names[I]) then
        Text.Append('L ').Append(Primary).Append(' ').Append(Names[I]).Append(#10)
      else
        Text.Append('Z ').Append(Names[I]).Append(#10);
    Result := StrFromUnicode(UnicodeString(Text.ToString));
  finally
    Text.Free;
  end;
end;

{ tzData(name): the zone's TZif file; only names made of the characters of IANA zone names, so no path can
  leave the zone directory }
function Temporal_TzData(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Name: UnicodeString; I: Integer;
begin
  Res := VUndefined;
  Result := True;
  if (Argc < 1) or not IsString(Args[1]) then Exit;
  Name := StrToUnicode(StrOf(Args[1]));
  if (Name = '') or (Length(Name) > 256) or (Name[1] = '/') or (Pos('..', Name) > 0) then Exit;
  for I := 1 to Length(Name) do
    if not CharInSet(Name[I], TIME_ZONE_NAME_CHARS) then Exit;
  if EnvZoneDir <> '' then Res := FileBytes(EnvZoneDir + string(Name));
  {$IFDEF UNIX}
  if Res = VUndefined then Res := FileBytes(SYSTEM_ZONE_DIR + string(Name));
  {$ENDIF}
  if Res = VUndefined then Res := EmbeddedZoneBytes(string(Name));
end;

{ tzIndex(): the zone directory's tzdata.zi (its Z and L lines name every zone and link) }
function Temporal_TzIndex(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := VUndefined;
  if EnvZoneDir <> '' then Res := FileBytes(EnvZoneDir + 'tzdata.zi');
  {$IFDEF UNIX}
  if Res = VUndefined then Res := FileBytes(SYSTEM_ZONE_DIR + 'tzdata.zi');
  {$ENDIF}
  if Res = VUndefined then Res := EmbeddedZoneIndex;
  Result := True;
end;

{ systemTZ(): TZ, else the zone /etc/localtime links to, else undefined }
function Temporal_SystemTZ(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var S: string; P: Integer;
begin
  Res := VUndefined;
  Result := True;
  S := UTF8Encode(TimeZoneOverride);
  if S = '' then S := GetEnvironmentVariable('TZ');
  if (S <> '') and (S[1] = ':') then Delete(S, 1, 1);
  if S = '' then
  begin
    {$IFDEF UNIX}
    S := fpReadLink('/etc/localtime');
    P := Pos('zoneinfo/', S);
    if P > 0 then S := Copy(S, P + Length('zoneinfo/'), MaxInt) else S := '';
    {$ELSE}
    { the system's zone as GocciaScript names it (Windows' zone mapped to its IANA name) }
    S := GetSystemTimeZoneId;
    {$ENDIF}
  end;
  if S <> '' then Res := StrFromUnicode(UnicodeString(S));
end;

{ calOp(op, calendar, ...): the non-ISO calendars' arithmetic (Goccia.Temporal.Calendar, over ICU), all in ISO
  and calendar year/month/day integers; null where the calendar cannot represent the date (reject) or ICU fails
    0 ISOToDate(cal, y, m, d)  -> [year, month, monthCode, day, era, eraYear, dayOfWeek, dayOfYear, daysInMonth,
                                    daysInYear, monthsInYear, inLeapYear] (era and eraYear undefined without eras)
    1 DateToISO(cal, year, monthOrCode, isCode, isLeap, day, constrain) -> [y, m, d]
    2 Add(cal, y, m, d, years, months, weeks, days, constrain)          -> [y, m, d]
    3 MonthDayRef(cal, refYear, monthOrCode, isCode, isLeap, day)        -> [y, m, d]
    4 YearFromEra(cal, era, eraYear)                                     -> year
    5 MonthsInYear(cal, year)                                            -> count
    6 UsesEra(cal)                                                        -> boolean
    7 EraFromYear(cal, year)                                              -> [era, eraYear]
    8 TimeZoneEquals(zone, otherZone)                                     -> boolean (named zones: the same primary
                                                                             identifier, as Intl.supportedValuesOf lists them)
    9 PrimaryTimeZone(zone)                                               -> the zone's primary identifier, if known }
function Temporal_CalOp(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var Op: Integer; Cal: string; D: TTemporalDateRecord; Info: TTemporalCalendarDateInfo; A: PObj; N, I: Integer;
  Era: string; EraYear: Integer; HasEra: Boolean;
  function IArg(K: Integer): Int64;
  begin
    if (K <= Argc) and IsNumber(Args[K]) then Result := Trunc(NumOf(Args[K])) else Result := 0;
  end;
  function BArg(K: Integer): Boolean;
  begin
    Result := (K <= Argc) and ToBool(Args[K]);
  end;
  function SArg(K: Integer): string;
  begin
    if (K <= Argc) and IsString(Args[K]) then Result := string(StrToUnicode(StrOf(Args[K]))) else Result := '';
  end;
  procedure Triple(const R: TTemporalDateRecord);
  begin
    A := NewArray(3, 3);
    A^.Elements^.Data[0] := MkInt(R.Year);
    A^.Elements^.Data[1] := MkInt(R.Month);
    A^.Elements^.Data[2] := MkInt(R.Day);
    Res := MkPtr(A);
  end;
begin
  Result := True;
  Res := VNull;
  Op := IArg(1);
  Cal := SArg(2);
  case Op of
    0:
      if TryGetCalendarDateInfo(Cal, IArg(3), IArg(4), IArg(5), Info) then
      begin
        PushRoot(MkPtr(NewArray(12, 12)));
        A := ObjOf(RootAt(TempTop - 1));
        for I := 0 to 11 do A^.Elements^.Data[I] := VUndefined;
        A^.Elements^.Data[0] := MkInt(Info.Date.Year);
        A^.Elements^.Data[1] := MkInt(Info.Date.Month);
        A^.Elements^.Data[3] := MkInt(Info.Date.Day);
        A^.Elements^.Data[5] := MkInt(Info.EraYear);
        A^.Elements^.Data[6] := MkInt(Info.DayOfWeek);
        A^.Elements^.Data[7] := MkInt(Info.DayOfYear);
        A^.Elements^.Data[8] := MkInt(Info.DaysInMonth);
        A^.Elements^.Data[9] := MkInt(Info.DaysInYear);
        A^.Elements^.Data[10] := MkInt(Info.MonthsInYear);
        A^.Elements^.Data[11] := MkBool(Info.InLeapYear);
        if not Info.HasEra then A^.Elements^.Data[5] := VUndefined;
        { strings last: each allocation may move the array }
        PushRoot(StrFromUnicode(UnicodeString(Info.MonthCode)));
        ValueArrayStore(ObjOf(RootAt(TempTop - 2))^.Elements, 2, RootAt(TempTop - 1));
        PopRoots(1);
        if Info.HasEra then
        begin
          PushRoot(StrFromUnicode(UnicodeString(Info.Era)));
          ValueArrayStore(ObjOf(RootAt(TempTop - 2))^.Elements, 4, RootAt(TempTop - 1));
          PopRoots(1);
        end;
        Res := RootAt(TempTop - 1);
        PopRoots(1);
      end;
    1:
      if TryResolveCalendarDateToISO(Cal, IArg(3), IArg(4), IArg(7), BArg(5), BArg(6), BArg(8), D) then Triple(D);
    2:
      if TryAddCalendarDate(Cal, IArg(3), IArg(4), IArg(5), IArg(6), IArg(7), IArg(8), IArg(9), BArg(10), D) then
        Triple(D);
    3:
      if TryCalendarMonthDayInISOYear(Cal, IArg(3), IArg(4), IArg(7), BArg(5), BArg(6), D) then Triple(D);
    4:
      if TryCalendarYearFromEra(Cal, SArg(3), IArg(4), N) then Res := MkInt(N);
    5:
      if TryCalendarMonthsInYear(Cal, IArg(3), N) then Res := MkInt(N);
    6:
      Res := MkBool(TemporalCalendarUsesEra(Cal));
    7:
      if TryCalendarEraFromYear(Cal, IArg(3), Era, EraYear, HasEra) and HasEra then
      begin
        PushRoot(MkPtr(NewArray(2, 2)));
        ObjOf(RootAt(TempTop - 1))^.Elements^.Data[1] := MkInt(EraYear);
        PushRoot(StrFromUnicode(UnicodeString(Era)));
        ValueArrayStore(ObjOf(RootAt(TempTop - 2))^.Elements, 0, RootAt(TempTop - 1));
        PopRoots(1);
        Res := RootAt(TempTop - 1);
        PopRoots(1);
      end;
    8:
      Res := MkBool(TimeZoneIdentifiersEqual(Cal, SArg(3)));
    9:
      if TryKnownPrimaryTimeZoneIdentifier(Cal, Era) then Res := StrFromUnicode(UnicodeString(Era));
  end;
end;

threadvar
  TemporalInternalsV: TValue;
  TemporalRootedGen: Integer;

function TemporalInternals: TValue;
begin
  if SameEngine(TemporalRootedGen) then Result := TemporalInternalsV else Result := VUndefined;
end;

procedure InitTemporal;
var T: PFuncTemplate; Err: UnicodeString; Clo, Fn, R: TValue; CA: array[0..7] of TValue; I, Mark: Integer; Ok: Boolean;
begin
  Mark := LazyMark;
  if FirstInEngine(TemporalRootedGen) then AddRoot(@TemporalInternalsV);
  RealmVals([@TemporalInternalsV]);
  TemporalInternalsV := VUndefined;
  if not CompilePrelude('<temporal>', TemporalSrc, pkBuiltins, T, Err) then raise Exception.Create('temporal prelude: ' + string(Err));
  if not MakeScriptClosure(T, Clo) then raise Exception.Create('temporal prelude closure');
  if not CallValue(Clo, VUndefined, nil, 0, Fn) then raise Exception.Create('temporal prelude run');
  PushRoot(Fn);
  { each native stays rooted while the next one is allocated }
  PushRoot(NewNativeFunction(Temporal_NowNs, 'nowNs', 0));
  PushRoot(NewNativeFunction(Temporal_TzData, 'tzData', 1));
  PushRoot(NewNativeFunction(Temporal_TzIndex, 'tzIndex', 0));
  PushRoot(NewNativeFunction(Temporal_SystemTZ, 'systemTZ', 0));
  PushRoot(NewNativeFunction(MarkIntrinsicClass, 'markIntrinsic', 1));
  PushRoot(NewNativeFunction(Temporal_CalOp, 'calOp', 8));
  PushRoot(LazyNatives);
  CA[0] := GlobalObj;
  for I := 1 to 7 do CA[I] := RootAt(TempTop - 8 + I);
  Ok := CallValue(RootAt(TempTop - 8), VUndefined, @CA[0], 8, R);
  PopRoots(7);
  if Ok then TemporalInternalsV := R;
  { the build now in eager mode (Goccia.LazySetup) }
  if Ok then Ok := LazyFinishInstall(Mark);
  if not Ok then
  begin
    PopRoots(1);
    if ToStringV(Pending, R) and IsString(R) then
      raise Exception.Create('temporal prelude call: ' + string(StrToUnicode(StrOf(R))));
    raise Exception.Create('temporal prelude call');
  end;
  PopRoots(1);
end;

initialization
  {$I Goccia.Temporal.ThreadState.inc}

end.
