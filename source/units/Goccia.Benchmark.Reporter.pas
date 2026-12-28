unit Goccia.Benchmark.Reporter;

{$I Goccia.inc}

interface

uses
  Goccia.CLI.JSON.Reporter,
  Goccia.StringBuffer;

type
  TBenchmarkEntry = record
    Suite: string;
    Name: string;
    OpsPerSec: Double;
    MeanMs: Double;
    Iterations: Int64;
    VariancePercentage: Double;
    SetupMs: Double;
    TeardownMs: Double;
    MinOpsPerSec: Double;
    MaxOpsPerSec: Double;
    SampleCount: Integer;
    MinSampleMs: Double;
    P25Ms: Double;
    MedianMs: Double;
    P75Ms: Double;
    P99Ms: Double;
    P999Ms: Double;
    MaxSampleMs: Double;
    SummaryScope: Integer;
    BoxplotScope: Integer;
    Error: string;
  end;

  TBenchmarkFileResult = record
    FileName: string;
    LexTimeNanoseconds: Int64;
    ParseTimeNanoseconds: Int64;
    CompileTimeNanoseconds: Int64;
    ExecuteTimeNanoseconds: Int64;
    Entries: array of TBenchmarkEntry;
    TotalBenchmarks: Integer;
    DurationNanoseconds: Int64;
    DeterministicProfile: Boolean;
    { the file's error object in a JSON report when the runner gives one (a spent limit, by its own type and
      message); without it a failed file is a BenchmarkError }
    HasErrorInfo: Boolean;
    ErrorInfo: TCLIJSONErrorInfo;
  end;

  TBenchmarkReportFormat = (brfConsole, brfText, brfCSV, brfJSON,
    brfCompactJSON);

  TBenchmarkReporter = class
  private
    FFiles: array of TBenchmarkFileResult;
    FFileCount: Integer;
    { the rendered report: a TStringList would hold each line as an AnsiString, which loses a lone surrogate }
    FOutput: TStringBuffer;
    FFormat: TBenchmarkReportFormat;
    FWallClockDurationNanoseconds: Int64;
    FJobCount: Integer;
    FMemoryStats: TCLIJSONMemoryStats;
    FRenderCompact: Boolean;

    procedure AddLine(const ALine: string);
    procedure RenderConsole;
    procedure RenderText;
    procedure RenderCSV;
    procedure RenderJSON;
    procedure RenderScopedViews(const AFile: TBenchmarkFileResult;
      const AIndent: string);

    function GetFileResult(AIndex: Integer): TBenchmarkFileResult;
    function FormatOpsPerSec(const AOps: Double): string;
  public
    constructor Create;

    procedure AddFileResult(const AResult: TBenchmarkFileResult);
    procedure Render(const AFormat: TBenchmarkReportFormat);
    procedure WriteToFile(const AFileName: string);
    procedure WriteToStdOut;
    function HasFailures: Boolean;
    property FileCount: Integer read FFileCount;
    property Files[AIndex: Integer]: TBenchmarkFileResult read GetFileResult;
    property WallClockDurationNanoseconds: Int64 read FWallClockDurationNanoseconds write FWallClockDurationNanoseconds;
    property JobCount: Integer read FJobCount write FJobCount;
    property MemoryStats: TCLIJSONMemoryStats read FMemoryStats write FMemoryStats;
  end;

function ParseReportFormat(const S: string): TBenchmarkReportFormat;

implementation

uses
  Math,
  SysUtils,

  Goccia.ConsoleStreams,
  Goccia.CSVFields,
  Goccia.HostOutputFiles,
  Goccia.JSON.Utils,
  Goccia.NumericText,
  Goccia.TimingUtils;

type
  TBenchmarkCSVField = (bcfFile, bcfSuite, bcfName, bcfOpsPerSec,
    bcfVariancePercentage, bcfMeanMs, bcfIterations, bcfSetupMs,
    bcfTeardownMs, bcfMinOpsPerSec, bcfMaxOpsPerSec, bcfSampleCount,
    bcfMinSampleMs, bcfP25Ms, bcfMedianMs, bcfP75Ms, bcfP99Ms, bcfP999Ms,
    bcfMaxSampleMs, bcfSummaryScope, bcfBoxplotScope, bcfRelativeMedian,
    bcfRelativeLow, bcfRelativeHigh, bcfRelativeInconclusive, bcfError);
  TBenchmarkCSVFields = array[TBenchmarkCSVField] of string;

const
  BENCHMARK_CSV_HEADER: TBenchmarkCSVFields = ('file', 'suite', 'name',
    'ops_per_sec', 'variance_percentage', 'mean_ms', 'iterations', 'setup_ms',
    'teardown_ms', 'min_ops_per_sec', 'max_ops_per_sec', 'sample_count',
    'min_sample_ms', 'p25_ms', 'median_ms', 'p75_ms', 'p99_ms', 'p999_ms',
    'max_sample_ms', 'summary_scope', 'boxplot_scope', 'relative_median',
    'relative_low', 'relative_high', 'relative_inconclusive', 'error');

  { the width of a benchmark's name column in the console and text formats }
  NAME_COLUMN_WIDTH = 30;
  PLUS_MINUS = #$00B1;

{ AName padded with spaces to the name column. The report's texts are appended rather than formatted: Format converts
  a string argument, and the format string itself, to the system code page. }
function PadName(const AName: string): string;
begin
  Result := AName;
  if Length(Result) < NAME_COLUMN_WIDTH then
    Result := Result + StringOfChar(' ', NAME_COLUMN_WIDTH - Length(Result));
end;

function JoinCSVFields(const AFields: TBenchmarkCSVFields): string;
var
  Field: TBenchmarkCSVField;
begin
  Result := '';
  for Field := Low(TBenchmarkCSVField) to High(TBenchmarkCSVField) do
  begin
    if Field <> Low(TBenchmarkCSVField) then
      Result := Result + ',';
    Result := Result + EscapeCSVField(AFields[Field], ',');
  end;
end;

function IsPositiveFinite(const AValue: Double): Boolean;
begin
  Result := (AValue > 0) and not Math.IsNan(AValue) and
    not Math.IsInfinite(AValue);
end;

function IsValidBenchmarkEntry(const AEntry: TBenchmarkEntry;
  const ADeterministicProfile: Boolean): Boolean;
begin
  if ADeterministicProfile then
    Result := (AEntry.Error = '') and (AEntry.Iterations > 0)
  else
    Result := (AEntry.Error = '') and IsPositiveFinite(AEntry.OpsPerSec) and
      IsPositiveFinite(AEntry.MeanMs) and (AEntry.Iterations > 0);
end;

function FormatSampleTime(const AMilliseconds: Double): string;
var
  FormatSettings: TFormatSettings;
begin
  FormatSettings := CreateInvariantFormatSettings;
  if AMilliseconds < 0.001 then
    Result := SysUtils.Format('%.2f ns', [AMilliseconds * 1000000],
      FormatSettings)
  else if AMilliseconds < 1 then
    Result := SysUtils.Format('%.2f us', [AMilliseconds * 1000],
      FormatSettings)
  else
    Result := SysUtils.Format('%.2f ms', [AMilliseconds], FormatSettings);
end;

function ScaleSample(const AValue, AMinimum, AMaximum: Double;
  const AWidth: Integer): Integer;
begin
  if AMaximum <= AMinimum then
    Exit(0);
  Result := Round(((AValue - AMinimum) / (AMaximum - AMinimum)) *
    (AWidth - 1));
  if Result < 0 then
    Result := 0
  else if Result >= AWidth then
    Result := AWidth - 1;
end;

function BuildInterquartileBar(const AEntry: TBenchmarkEntry;
  const AMinimum, AMaximum: Double): string;
const
  BAR_WIDTH = 24;
var
  I, MinimumOffset, P25Offset, MedianOffset, P75Offset,
    P99Offset: Integer;
begin
  Result := StringOfChar(' ', BAR_WIDTH);
  MinimumOffset := ScaleSample(AEntry.MinSampleMs, AMinimum, AMaximum,
    BAR_WIDTH) + 1;
  P25Offset := ScaleSample(AEntry.P25Ms, AMinimum, AMaximum, BAR_WIDTH) + 1;
  MedianOffset := ScaleSample(AEntry.MedianMs, AMinimum, AMaximum,
    BAR_WIDTH) + 1;
  P75Offset := ScaleSample(AEntry.P75Ms, AMinimum, AMaximum, BAR_WIDTH) + 1;
  P99Offset := ScaleSample(AEntry.P99Ms, AMinimum, AMaximum, BAR_WIDTH) + 1;

  for I := MinimumOffset to P99Offset do
    Result[I] := '-';
  for I := P25Offset to P75Offset do
    Result[I] := '=';
  Result[MinimumOffset] := '|';
  Result[P99Offset] := '|';
  if P25Offset = P75Offset then
    Result[P25Offset] := '|'
  else
  begin
    Result[P25Offset] := '[';
    Result[P75Offset] := ']';
    Result[MedianOffset] := '|';
  end;
end;

function BenchmarkDisplayName(const AEntry: TBenchmarkEntry): string;
begin
  if AEntry.Suite = '' then
    Result := AEntry.Name
  else
    Result := AEntry.Suite + ' > ' + AEntry.Name;
end;

function FindFastestSummaryEntry(const AFile: TBenchmarkFileResult;
  const AScope: Integer): Integer;
var
  I: Integer;
begin
  Result := -1;
  for I := 0 to Length(AFile.Entries) - 1 do
    if (AFile.Entries[I].SummaryScope = AScope) and
      (AFile.Entries[I].Error = '') and (AFile.Entries[I].MedianMs > 0) and
      ((Result < 0) or
       (AFile.Entries[I].MedianMs < AFile.Entries[Result].MedianMs)) then
      Result := I;
end;

procedure CalculateRelativeComparison(const AEntry, AFastest: TBenchmarkEntry;
  const AIsBaseline: Boolean; out ARatio, ALowRatio, AHighRatio: Double;
  out AInconclusive: Boolean);
begin
  if AIsBaseline then
  begin
    ARatio := 1;
    ALowRatio := 1;
    AHighRatio := 1;
    AInconclusive := False;
    Exit;
  end;
  ARatio := AEntry.MedianMs / AFastest.MedianMs;
  if (AFastest.P75Ms > 0) and (AFastest.P25Ms > 0) then
  begin
    ALowRatio := AEntry.P25Ms / AFastest.P75Ms;
    AHighRatio := AEntry.P75Ms / AFastest.P25Ms;
  end
  else
  begin
    ALowRatio := ARatio;
    AHighRatio := ARatio;
  end;
  AInconclusive := (ALowRatio <= 1) and (AHighRatio >= 1);
end;

function FormatJSONNumber(const AValue: Double;
  const AFormatSettings: TFormatSettings): string;
begin
  if Math.IsNan(AValue) or Math.IsInfinite(AValue) then
    Exit('null');

  Result := SysUtils.Format('%.6f', [AValue], AFormatSettings);
end;

function FormatJSONPercentage(const AValue: Double;
  const AFormatSettings: TFormatSettings): string;
begin
  if Math.IsNan(AValue) or Math.IsInfinite(AValue) then
    Exit('null');

  Result := SysUtils.Format('%.4f', [AValue], AFormatSettings);
end;

function ParseReportFormat(const S: string): TBenchmarkReportFormat;
var
  Lower: string;
begin
  Lower := LowerCase(S);
  if Lower = 'text' then
    Result := brfText
  else if (Lower = 'csv') then
    Result := brfCSV
  else if (Lower = 'json') then
    Result := brfJSON
  else if (Lower = 'compact-json') then
    Result := brfCompactJSON
  else
    Result := brfConsole;
end;

{ TBenchmarkReporter }

constructor TBenchmarkReporter.Create;
begin
  inherited Create;
  FOutput := TStringBuffer.Create;
  FFormat := brfConsole;
  FFileCount := 0;
  FWallClockDurationNanoseconds := 0;
  FJobCount := 1;
  FMemoryStats := DefaultCLIJSONMemoryStats;
  FRenderCompact := False;
  SetLength(FFiles, 0);
end;

procedure TBenchmarkReporter.AddLine(const ALine: string);
begin
  FOutput.AppendLine(ALine);
end;

function TBenchmarkReporter.GetFileResult(AIndex: Integer): TBenchmarkFileResult;
begin
  Result := FFiles[AIndex];
end;

procedure TBenchmarkReporter.AddFileResult(const AResult: TBenchmarkFileResult);
begin
  Inc(FFileCount);
  SetLength(FFiles, FFileCount);
  FFiles[FFileCount - 1] := AResult;
end;

function TBenchmarkReporter.FormatOpsPerSec(const AOps: Double): string;
var
  IntOps: Int64;
  S: string;
  I, Len: Integer;
begin
  IntOps := Round(AOps);
  S := IntToStr(IntOps);
  Len := Length(S);

  Result := '';
  for I := 1 to Len do
  begin
    if (I > 1) and ((Len - I + 1) mod 3 = 0) then
      Result := Result + ',';
    Result := Result + S[I];
  end;
end;

procedure TBenchmarkReporter.RenderScopedViews(
  const AFile: TBenchmarkFileResult; const AIndent: string);
var
  Scope, MaximumBoxplotScope, MaximumSummaryScope, I, Count, Rank,
    CandidateIndex, FastestIndex: Integer;
  MinimumSample, MaximumSample, Ratio, LowRatio, HighRatio: Double;
  Inconclusive: Boolean;
  Printed: array of Boolean;
begin
  MaximumBoxplotScope := 0;
  MaximumSummaryScope := 0;
  for I := 0 to Length(AFile.Entries) - 1 do
  begin
    if AFile.Entries[I].BoxplotScope > MaximumBoxplotScope then
      MaximumBoxplotScope := AFile.Entries[I].BoxplotScope;
    if AFile.Entries[I].SummaryScope > MaximumSummaryScope then
      MaximumSummaryScope := AFile.Entries[I].SummaryScope;
  end;

  for Scope := 1 to MaximumBoxplotScope do
  begin
    Count := 0;
    MinimumSample := MaxDouble;
    MaximumSample := 0;
    for I := 0 to Length(AFile.Entries) - 1 do
      if (AFile.Entries[I].BoxplotScope = Scope) and
        (AFile.Entries[I].Error = '') and
        (AFile.Entries[I].SampleCount > 0) then
      begin
        Inc(Count);
        if AFile.Entries[I].MinSampleMs < MinimumSample then
          MinimumSample := AFile.Entries[I].MinSampleMs;
        if AFile.Entries[I].P99Ms > MaximumSample then
          MaximumSample := AFile.Entries[I].P99Ms;
      end;
    if Count = 0 then
      Continue;

    AddLine('');
    AddLine(AIndent + 'boxplot');
    for I := 0 to Length(AFile.Entries) - 1 do
      if (AFile.Entries[I].BoxplotScope = Scope) and
        (AFile.Entries[I].Error = '') and
        (AFile.Entries[I].SampleCount > 0) then
        AddLine(AIndent + '  ' + PadName(BenchmarkDisplayName(AFile.Entries[I])) + ' ' +
          BuildInterquartileBar(AFile.Entries[I], MinimumSample, MaximumSample));
    AddLine(SysUtils.Format('%s  %s .. %s (p99)',
      [AIndent, FormatSampleTime(MinimumSample),
       FormatSampleTime(MaximumSample)]));
  end;

  for Scope := 1 to MaximumSummaryScope do
  begin
    Count := 0;
    for I := 0 to Length(AFile.Entries) - 1 do
      if (AFile.Entries[I].SummaryScope = Scope) and
        (AFile.Entries[I].Error = '') and
        (AFile.Entries[I].SampleCount > 0) then
        Inc(Count);
    if Count < 2 then
      Continue;

    FastestIndex := FindFastestSummaryEntry(AFile, Scope);
    if FastestIndex < 0 then
      Continue;
    SetLength(Printed, Length(AFile.Entries));
    AddLine('');
    AddLine(AIndent + 'summary');
    AddLine(AIndent + '  fastest: ' +
      BenchmarkDisplayName(AFile.Entries[FastestIndex]));
    for Rank := 0 to Count - 1 do
    begin
      CandidateIndex := -1;
      for I := 0 to Length(AFile.Entries) - 1 do
        if not Printed[I] and (AFile.Entries[I].SummaryScope = Scope) and
          (AFile.Entries[I].Error = '') and
          (AFile.Entries[I].SampleCount > 0) and
          ((CandidateIndex < 0) or
           (AFile.Entries[I].MedianMs <
            AFile.Entries[CandidateIndex].MedianMs)) then
          CandidateIndex := I;
      if CandidateIndex < 0 then
        Break;
      Printed[CandidateIndex] := True;
      if CandidateIndex = FastestIndex then
        Continue;

      CalculateRelativeComparison(AFile.Entries[CandidateIndex],
        AFile.Entries[FastestIndex], False, Ratio, LowRatio, HighRatio,
        Inconclusive);
      if Inconclusive then
        AddLine(AIndent + SysUtils.Format('  %6.2fx median (%.2fx..%.2fx IQR; inconclusive)  ',
          [Ratio, LowRatio, HighRatio]) + BenchmarkDisplayName(AFile.Entries[CandidateIndex]))
      else
        AddLine(AIndent + SysUtils.Format('  %6.2fx faster (%.2fx..%.2fx IQR)        ',
          [Ratio, LowRatio, HighRatio]) + BenchmarkDisplayName(AFile.Entries[CandidateIndex]));
    end;
  end;
end;

procedure TBenchmarkReporter.Render(const AFormat: TBenchmarkReportFormat);
begin
  FOutput.Clear;
  FFormat := AFormat;
  FRenderCompact := AFormat = brfCompactJSON;
  case AFormat of
    brfConsole:     RenderConsole;
    brfText:        RenderText;
    brfCSV:         RenderCSV;
    brfJSON:        RenderJSON;
    brfCompactJSON: RenderJSON;
  end;
end;

procedure TBenchmarkReporter.RenderConsole;
var
  F, E: Integer;
  Entry: TBenchmarkEntry;
  CurrentSuite: string;
  TotalBenchmarks: Integer;
  TotalDurationNanoseconds: Int64;
  HasSetupTeardown: Boolean;
begin
  TotalBenchmarks := 0;
  TotalDurationNanoseconds := 0;

  for F := 0 to FFileCount - 1 do
  begin
    if FFileCount > 1 then
      AddLine('Running benchmark: ' + FFiles[F].FileName);

    if FFiles[F].CompileTimeNanoseconds > 0 then
      AddLine(SysUtils.Format('  Lex: %s | Parse: %s | Compile: %s | Execute: %s | Total: %s',
        [FormatDuration(FFiles[F].LexTimeNanoseconds), FormatDuration(FFiles[F].ParseTimeNanoseconds),
         FormatDuration(FFiles[F].CompileTimeNanoseconds), FormatDuration(FFiles[F].ExecuteTimeNanoseconds),
         FormatDuration(FFiles[F].LexTimeNanoseconds + FFiles[F].ParseTimeNanoseconds + FFiles[F].CompileTimeNanoseconds + FFiles[F].ExecuteTimeNanoseconds)]))
    else
      AddLine(SysUtils.Format('  Lex: %s | Parse: %s | Execute: %s | Total: %s',
        [FormatDuration(FFiles[F].LexTimeNanoseconds), FormatDuration(FFiles[F].ParseTimeNanoseconds), FormatDuration(FFiles[F].ExecuteTimeNanoseconds),
         FormatDuration(FFiles[F].LexTimeNanoseconds + FFiles[F].ParseTimeNanoseconds + FFiles[F].ExecuteTimeNanoseconds)]));
    AddLine('');

    CurrentSuite := '';
    for E := 0 to Length(FFiles[F].Entries) - 1 do
    begin
      Entry := FFiles[F].Entries[E];

      if Entry.Suite <> CurrentSuite then
      begin
        CurrentSuite := Entry.Suite;
        if CurrentSuite <> '' then
          AddLine('  ' + CurrentSuite);
      end;

      if Entry.Error <> '' then
        AddLine('    ' + PadName(Entry.Name) + '  ERROR: ' + Entry.Error)
      else if Entry.VariancePercentage > 0 then
        AddLine('    ' + PadName(Entry.Name) + SysUtils.Format('  %12s ops/sec  ', [FormatOpsPerSec(Entry.OpsPerSec)]) +
          PLUS_MINUS + SysUtils.Format('%5.2f%%  %10.4f ms/op  (%d iterations)',
          [Entry.VariancePercentage, Entry.MeanMs, Entry.Iterations]))
      else
        AddLine('    ' + PadName(Entry.Name) + SysUtils.Format('  %12s ops/sec  %10.4f ms/op  (%d iterations)',
          [FormatOpsPerSec(Entry.OpsPerSec), Entry.MeanMs, Entry.Iterations]));

      if (Entry.Error = '') and (Entry.MinOpsPerSec > 0) and (Entry.MaxOpsPerSec > 0) then
        AddLine('    ' + PadName('') + SysUtils.Format('  range: %s .. %s ops/sec',
          [FormatOpsPerSec(Entry.MinOpsPerSec), FormatOpsPerSec(Entry.MaxOpsPerSec)]));

      if (Entry.Error = '') and (Entry.SampleCount > 0) then
      begin
        AddLine('    ' + PadName('') + SysUtils.Format(
          '  p75 %9s  p99 %9s  p999 %9s  (%d samples)',
          [FormatSampleTime(Entry.P75Ms), FormatSampleTime(Entry.P99Ms),
           FormatSampleTime(Entry.P999Ms), Entry.SampleCount]));
        AddLine('    ' + PadName('') + '  ' + BuildInterquartileBar(Entry, Entry.MinSampleMs, Entry.P99Ms));
      end;

      HasSetupTeardown := (Entry.SetupMs > 0) or (Entry.TeardownMs > 0);
      if HasSetupTeardown and (Entry.Error = '') then
      begin
        if (Entry.SetupMs > 0) and (Entry.TeardownMs > 0) then
          AddLine('    ' + PadName('') + SysUtils.Format('  setup: %.4fms  teardown: %.4fms', [Entry.SetupMs, Entry.TeardownMs]))
        else if Entry.SetupMs > 0 then
          AddLine('    ' + PadName('') + SysUtils.Format('  setup: %.4fms', [Entry.SetupMs]))
        else
          AddLine('    ' + PadName('') + SysUtils.Format('  teardown: %.4fms', [Entry.TeardownMs]));
      end;
    end;

    RenderScopedViews(FFiles[F], '  ');

    TotalBenchmarks := TotalBenchmarks + FFiles[F].TotalBenchmarks;
    TotalDurationNanoseconds := TotalDurationNanoseconds + FFiles[F].DurationNanoseconds;

    if F < FFileCount - 1 then
      AddLine('');
  end;

  if FWallClockDurationNanoseconds > 0 then
    TotalDurationNanoseconds := FWallClockDurationNanoseconds;

  AddLine('');
  AddLine('Benchmark Summary');
  AddLine(SysUtils.Format('  Total benchmarks: %d', [TotalBenchmarks]));
  AddLine(SysUtils.Format('  Total duration: %s', [FormatDuration(TotalDurationNanoseconds)]));
end;

procedure TBenchmarkReporter.RenderText;
var
  F, E: Integer;
  Entry: TBenchmarkEntry;
  TotalBenchmarks: Integer;
  TotalDurationNanoseconds: Int64;
  Line: string;
begin
  TotalBenchmarks := 0;
  TotalDurationNanoseconds := 0;

  for F := 0 to FFileCount - 1 do
  begin
    AddLine(FFiles[F].FileName);

    for E := 0 to Length(FFiles[F].Entries) - 1 do
    begin
      Entry := FFiles[F].Entries[E];

      if Entry.Error <> '' then
        AddLine(Entry.Suite + ' > ' + Entry.Name + ': ERROR: ' + Entry.Error)
      else
      begin
        if Entry.VariancePercentage > 0 then
          Line := Entry.Suite + ' > ' + Entry.Name + ': ' + FormatOpsPerSec(Entry.OpsPerSec) + ' ops/sec ' +
            PLUS_MINUS + SysUtils.Format('%.2f%% (%.4f ms/op, %d iterations, range %s..%s)',
            [Entry.VariancePercentage, Entry.MeanMs, Entry.Iterations,
             FormatOpsPerSec(Entry.MinOpsPerSec), FormatOpsPerSec(Entry.MaxOpsPerSec)])
        else
          Line := Entry.Suite + ' > ' + Entry.Name + ': ' + FormatOpsPerSec(Entry.OpsPerSec) +
            SysUtils.Format(' ops/sec (%.4f ms/op, %d iterations)', [Entry.MeanMs, Entry.Iterations]);

        if Entry.SetupMs > 0 then
          Line := Line + SysUtils.Format(' setup=%.4fms', [Entry.SetupMs]);
        if Entry.TeardownMs > 0 then
          Line := Line + SysUtils.Format(' teardown=%.4fms', [Entry.TeardownMs]);
        if Entry.SampleCount > 0 then
          Line := Line + SysUtils.Format(
            ' p75=%s p99=%s p999=%s samples=%d %s',
            [FormatSampleTime(Entry.P75Ms), FormatSampleTime(Entry.P99Ms),
             FormatSampleTime(Entry.P999Ms), Entry.SampleCount,
             BuildInterquartileBar(Entry, Entry.MinSampleMs, Entry.P99Ms)]);

        AddLine(Line);
      end;
    end;

    RenderScopedViews(FFiles[F], '');

    TotalBenchmarks := TotalBenchmarks + FFiles[F].TotalBenchmarks;
    TotalDurationNanoseconds := TotalDurationNanoseconds + FFiles[F].DurationNanoseconds;
  end;

  if FWallClockDurationNanoseconds > 0 then
    TotalDurationNanoseconds := FWallClockDurationNanoseconds;

  AddLine('');
  AddLine(SysUtils.Format('Total: %d benchmarks in %s',
    [TotalBenchmarks, FormatDuration(TotalDurationNanoseconds)]));
end;

procedure TBenchmarkReporter.RenderCSV;
var
  F, E, FastestIndex: Integer;
  Entry: TBenchmarkEntry;
  Field: TBenchmarkCSVField;
  Fields: TBenchmarkCSVFields;
  Ratio, LowRatio, HighRatio: Double;
  Inconclusive: Boolean;
  CSVFormatSettings: TFormatSettings;
begin
  CSVFormatSettings := CreateInvariantFormatSettings;
  AddLine(JoinCSVFields(BENCHMARK_CSV_HEADER));

  for F := 0 to FFileCount - 1 do
  begin
    for E := 0 to Length(FFiles[F].Entries) - 1 do
    begin
      Entry := FFiles[F].Entries[E];

      for Field := Low(TBenchmarkCSVField) to High(TBenchmarkCSVField) do
        Fields[Field] := '';
      Fields[bcfFile] := FFiles[F].FileName;
      Fields[bcfSuite] := Entry.Suite;
      Fields[bcfName] := Entry.Name;
      if Entry.SummaryScope > 0 then
        Fields[bcfSummaryScope] := IntToStr(Entry.SummaryScope);
      if Entry.BoxplotScope > 0 then
        Fields[bcfBoxplotScope] := IntToStr(Entry.BoxplotScope);

      if Entry.Error <> '' then
        Fields[bcfError] := Entry.Error
      else
      begin
        Fields[bcfOpsPerSec] := SysUtils.Format('%.6f', [Entry.OpsPerSec],
          CSVFormatSettings);
        Fields[bcfVariancePercentage] := SysUtils.Format('%.4f',
          [Entry.VariancePercentage], CSVFormatSettings);
        Fields[bcfMeanMs] := SysUtils.Format('%.6f', [Entry.MeanMs],
          CSVFormatSettings);
        Fields[bcfIterations] := IntToStr(Entry.Iterations);
        Fields[bcfSetupMs] := SysUtils.Format('%.6f', [Entry.SetupMs],
          CSVFormatSettings);
        Fields[bcfTeardownMs] := SysUtils.Format('%.6f', [Entry.TeardownMs],
          CSVFormatSettings);
        Fields[bcfMinOpsPerSec] := SysUtils.Format('%.6f',
          [Entry.MinOpsPerSec], CSVFormatSettings);
        Fields[bcfMaxOpsPerSec] := SysUtils.Format('%.6f',
          [Entry.MaxOpsPerSec], CSVFormatSettings);
        Fields[bcfSampleCount] := IntToStr(Entry.SampleCount);
        Fields[bcfMinSampleMs] := SysUtils.Format('%.6f',
          [Entry.MinSampleMs], CSVFormatSettings);
        Fields[bcfP25Ms] := SysUtils.Format('%.6f', [Entry.P25Ms],
          CSVFormatSettings);
        Fields[bcfMedianMs] := SysUtils.Format('%.6f', [Entry.MedianMs],
          CSVFormatSettings);
        Fields[bcfP75Ms] := SysUtils.Format('%.6f', [Entry.P75Ms],
          CSVFormatSettings);
        Fields[bcfP99Ms] := SysUtils.Format('%.6f', [Entry.P99Ms],
          CSVFormatSettings);
        Fields[bcfP999Ms] := SysUtils.Format('%.6f', [Entry.P999Ms],
          CSVFormatSettings);
        Fields[bcfMaxSampleMs] := SysUtils.Format('%.6f',
          [Entry.MaxSampleMs], CSVFormatSettings);
        if Entry.SummaryScope > 0 then
        begin
          FastestIndex := FindFastestSummaryEntry(FFiles[F],
            Entry.SummaryScope);
          if FastestIndex >= 0 then
          begin
            CalculateRelativeComparison(Entry,
              FFiles[F].Entries[FastestIndex], E = FastestIndex, Ratio,
              LowRatio, HighRatio, Inconclusive);
            Fields[bcfRelativeMedian] := SysUtils.Format('%.6f', [Ratio],
              CSVFormatSettings);
            Fields[bcfRelativeLow] := SysUtils.Format('%.6f', [LowRatio],
              CSVFormatSettings);
            Fields[bcfRelativeHigh] := SysUtils.Format('%.6f', [HighRatio],
              CSVFormatSettings);
            Fields[bcfRelativeInconclusive] := LowerCase(
              BoolToStr(Inconclusive, True));
          end;
        end;
      end;
      AddLine(JoinCSVFields(Fields));
    end;
  end;
end;

procedure TBenchmarkReporter.RenderJSON;
var
  F, E, FastestIndex: Integer;
  Entry: TBenchmarkEntry;
  TotalBenchmarks: Integer;
  TotalDurationNanoseconds: Int64;
  Timing: TCLIJSONTiming;
  FileTiming: TCLIJSONTiming;
  ErrorInfo: TCLIJSONErrorInfo;
  JSONFormatSettings: TFormatSettings;
  FileOk: Boolean;
  ValidFileBenchmarkCount: Integer;
  FilesJSON, FileJSON, BenchmarksJSON, BenchmarkJSON, ExtraJSON: string;
  FileErrorJSON, FileErrorMessage, SummaryScopeJSON, BoxplotScopeJSON,
    RelativeJSON: string;
  Ratio, LowRatio, HighRatio: Double;
  Inconclusive: Boolean;
begin
  TotalBenchmarks := 0;
  TotalDurationNanoseconds := 0;
  FilesJSON := '';
  JSONFormatSettings := CreateInvariantFormatSettings;

  for F := 0 to FFileCount - 1 do
  begin
    FileTiming.LexTimeNanoseconds := FFiles[F].LexTimeNanoseconds;
    FileTiming.ParseTimeNanoseconds := FFiles[F].ParseTimeNanoseconds;
    FileTiming.CompileTimeNanoseconds := FFiles[F].CompileTimeNanoseconds;
    FileTiming.ExecuteTimeNanoseconds := FFiles[F].ExecuteTimeNanoseconds;
    FileTiming.TotalTimeNanoseconds := FFiles[F].LexTimeNanoseconds +
      FFiles[F].ParseTimeNanoseconds + FFiles[F].CompileTimeNanoseconds +
      FFiles[F].ExecuteTimeNanoseconds;

    BenchmarksJSON := '';
    ValidFileBenchmarkCount := 0;
    FileOk := (FFiles[F].TotalBenchmarks > 0) and
      (Length(FFiles[F].Entries) > 0);
    FileErrorMessage := '';
    if not FileOk then
      FileErrorMessage := 'Benchmark file produced no measurements';
    for E := 0 to Length(FFiles[F].Entries) - 1 do
    begin
      Entry := FFiles[F].Entries[E];

      if Entry.SummaryScope > 0 then
        SummaryScopeJSON := IntToStr(Entry.SummaryScope)
      else
        SummaryScopeJSON := 'null';
      if Entry.BoxplotScope > 0 then
        BoxplotScopeJSON := IntToStr(Entry.BoxplotScope)
      else
        BoxplotScopeJSON := 'null';
      RelativeJSON := 'null';
      if (Entry.Error = '') and (Entry.SummaryScope > 0) then
      begin
        FastestIndex := FindFastestSummaryEntry(FFiles[F],
          Entry.SummaryScope);
        if FastestIndex >= 0 then
        begin
          CalculateRelativeComparison(Entry,
            FFiles[F].Entries[FastestIndex], E = FastestIndex, Ratio,
            LowRatio, HighRatio, Inconclusive);
          RelativeJSON := SysUtils.Format(
            '{"median":%s,"low":%s,"high":%s,"inconclusive":%s}',
            [FormatJSONNumber(Ratio, JSONFormatSettings),
             FormatJSONNumber(LowRatio, JSONFormatSettings),
             FormatJSONNumber(HighRatio, JSONFormatSettings),
             LowerCase(BoolToStr(Inconclusive, True))]);
        end;
      end;

      if IsValidBenchmarkEntry(Entry, FFiles[F].DeterministicProfile) then
        Inc(ValidFileBenchmarkCount)
      else if FileOk then
      begin
        FileOk := False;
        if Entry.Error <> '' then
          FileErrorMessage := Entry.Error
        else
          FileErrorMessage := 'Benchmark "' + Entry.Name + '" produced no measurements';
      end;

      { the texts are concatenated, not formatted: Format converts a string argument to the system code page }
      BenchmarkJSON := '{"suite":"' + EscapeJSONString(Entry.Suite) + '","name":"' +
        EscapeJSONString(Entry.Name) + '",';
      if Entry.Error <> '' then
        BenchmarkJSON := BenchmarkJSON + SysUtils.Format('"summaryScope":%s,"boxplotScope":%s,',
          [SummaryScopeJSON, BoxplotScopeJSON]) + '"error":"' + EscapeJSONString(Entry.Error) + '"}'
      else
        BenchmarkJSON := BenchmarkJSON + SysUtils.Format(
          '"opsPerSec":%s,' +
          '"variancePercentage":%s,"meanMs":%s,"iterations":%d,' +
          '"setupMs":%s,"teardownMs":%s,"minOpsPerSec":%s,' +
          '"maxOpsPerSec":%s,"sampleCount":%d,"minSampleMs":%s,' +
          '"p25Ms":%s,"medianMs":%s,"p75Ms":%s,"p99Ms":%s,' +
          '"p999Ms":%s,"maxSampleMs":%s,"summaryScope":%s,' +
          '"boxplotScope":%s,"relative":%s}',
          [FormatJSONNumber(Entry.OpsPerSec, JSONFormatSettings),
           FormatJSONPercentage(Entry.VariancePercentage, JSONFormatSettings),
           FormatJSONNumber(Entry.MeanMs, JSONFormatSettings), Entry.Iterations,
           FormatJSONNumber(Entry.SetupMs, JSONFormatSettings),
           FormatJSONNumber(Entry.TeardownMs, JSONFormatSettings),
           FormatJSONNumber(Entry.MinOpsPerSec, JSONFormatSettings),
           FormatJSONNumber(Entry.MaxOpsPerSec, JSONFormatSettings),
           Entry.SampleCount,
           FormatJSONNumber(Entry.MinSampleMs, JSONFormatSettings),
           FormatJSONNumber(Entry.P25Ms, JSONFormatSettings),
           FormatJSONNumber(Entry.MedianMs, JSONFormatSettings),
           FormatJSONNumber(Entry.P75Ms, JSONFormatSettings),
           FormatJSONNumber(Entry.P99Ms, JSONFormatSettings),
           FormatJSONNumber(Entry.P999Ms, JSONFormatSettings),
           FormatJSONNumber(Entry.MaxSampleMs, JSONFormatSettings),
           SummaryScopeJSON, BoxplotScopeJSON, RelativeJSON]);

      if BenchmarksJSON <> '' then
        BenchmarksJSON := BenchmarksJSON + ',';
      BenchmarksJSON := BenchmarksJSON + BenchmarkJSON;
    end;

    if (ValidFileBenchmarkCount = 0) and FileOk then
    begin
      FileOk := False;
      FileErrorMessage := 'Benchmark file produced no valid measurements';
    end;

    if FileOk then
      FileErrorJSON := 'null'
    else if FFiles[F].HasErrorInfo then
      FileErrorJSON := BuildCLIErrorObjectJSON(FFiles[F].ErrorInfo)
    else
    begin
      ErrorInfo := DefaultCLIJSONErrorInfo;
      ErrorInfo.ErrorType := 'BenchmarkError';
      ErrorInfo.Message := FileErrorMessage;
      ErrorInfo.FileName := FFiles[F].FileName;
      FileErrorJSON := BuildCLIErrorObjectJSON(ErrorInfo);
    end;

    FileJSON :=
      '{' +
        BuildCLIFileBaseJSON(FFiles[F].FileName, FileOk, '', '', '',
          FileErrorJSON, FileTiming, '"memory":null', FRenderCompact) + ',' +
        SysUtils.Format('"lexTimeNanoseconds":%d,', [FFiles[F].LexTimeNanoseconds]) +
        SysUtils.Format('"parseTimeNanoseconds":%d,', [FFiles[F].ParseTimeNanoseconds]) +
        SysUtils.Format('"compileTimeNanoseconds":%d,', [FFiles[F].CompileTimeNanoseconds]) +
        SysUtils.Format('"executeTimeNanoseconds":%d,', [FFiles[F].ExecuteTimeNanoseconds]) +
        '"benchmarks":[' + BenchmarksJSON + ']' +
      '}';
    if FilesJSON <> '' then
      FilesJSON := FilesJSON + ',';
    FilesJSON := FilesJSON + FileJSON;

    TotalBenchmarks := TotalBenchmarks + FFiles[F].TotalBenchmarks;
    TotalDurationNanoseconds := TotalDurationNanoseconds + FFiles[F].DurationNanoseconds;
  end;

  if FWallClockDurationNanoseconds > 0 then
    TotalDurationNanoseconds := FWallClockDurationNanoseconds;

  Timing.LexTimeNanoseconds := 0;
  Timing.ParseTimeNanoseconds := 0;
  Timing.CompileTimeNanoseconds := 0;
  Timing.ExecuteTimeNanoseconds := 0;
  for F := 0 to FFileCount - 1 do
  begin
    Timing.LexTimeNanoseconds := Timing.LexTimeNanoseconds +
      FFiles[F].LexTimeNanoseconds;
    Timing.ParseTimeNanoseconds := Timing.ParseTimeNanoseconds +
      FFiles[F].ParseTimeNanoseconds;
    Timing.CompileTimeNanoseconds := Timing.CompileTimeNanoseconds +
      FFiles[F].CompileTimeNanoseconds;
    Timing.ExecuteTimeNanoseconds := Timing.ExecuteTimeNanoseconds +
      FFiles[F].ExecuteTimeNanoseconds;
  end;
  Timing.TotalTimeNanoseconds := Timing.LexTimeNanoseconds +
    Timing.ParseTimeNanoseconds + Timing.CompileTimeNanoseconds +
    Timing.ExecuteTimeNanoseconds;

  ExtraJSON :=
    SysUtils.Format('"jobCount":%d,', [FJobCount]) +
    SysUtils.Format('"totalBenchmarks":%d,', [TotalBenchmarks]) +
    SysUtils.Format('"totalDurationNanoseconds":%d', [TotalDurationNanoseconds]);
  AddLine(BuildCLIReportJSON(not HasFailures, '', '', '', 'null',
    Timing, FMemoryStats, FJobCount, FJobCount, FilesJSON, ExtraJSON,
    FRenderCompact));
end;

procedure TBenchmarkReporter.WriteToFile(const AFileName: string);
begin
  WriteHostOutputText(AFileName, FOutput.ToString);
end;

{ A JSON or CSV report is for a program to read, so UTF-8 under every locale; the console and text reports are console
  text, in the locale's code page. }
procedure TBenchmarkReporter.WriteToStdOut;
begin
  if FFormat in [brfCSV, brfJSON, brfCompactJSON] then
    WriteUTF8(Output, FOutput.ToString)
  else
    Write(FOutput.ToString);
end;

function TBenchmarkReporter.HasFailures: Boolean;
var
  F, E: Integer;
  Entry: TBenchmarkEntry;
  ValidBenchmarkCount: Integer;
begin
  if FFileCount = 0 then
    Exit(True);

  ValidBenchmarkCount := 0;
  for F := 0 to FFileCount - 1 do
  begin
    if Length(FFiles[F].Entries) = 0 then
      Exit(True);

    for E := 0 to Length(FFiles[F].Entries) - 1 do
    begin
      Entry := FFiles[F].Entries[E];
      if not IsValidBenchmarkEntry(Entry, FFiles[F].DeterministicProfile) then
        Exit(True);
      Inc(ValidBenchmarkCount);
    end;
  end;

  Result := ValidBenchmarkCount = 0;
end;

end.
