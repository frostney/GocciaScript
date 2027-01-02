unit Goccia.Eval;
{ Parsing and compiling at run time: the script entry and the Function constructor. }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$MINFPCONSTPREC 64}
{$POINTERMATH ON}

interface

uses
  SysUtils, Goccia.SourcePipeline, Goccia.Core, Goccia.Instructions, Goccia.VM, Goccia.Compiler;

{ Goal: see CompileProgram (0 isolated, 1 a Script, 2 global eval code) }
{ 16.2.1.7.1 ParseModule + compile (goal 3): the template, and the module info (the caller owns it); Err /
  ErrName on failure }
function ParseAndCompileModule(const Source, FileName: UnicodeString; Id: Integer; var T: PFuncTemplate;
  var Info: TModuleInfo; var Err, ErrName: UnicodeString; ScriptCompanion: Boolean = False): Boolean;
function ParseAndCompile(const Source, FileName: UnicodeString; AsExpression: Boolean; var T: PFuncTemplate;
  var Err: UnicodeString; Goal: Integer = 0): Boolean;
{ throws the error of a compile that failed with Err: ErrName's, or the memory limit's when Err is its refusal of a
  regular expression, which then counts as any other native's does; False }
function ThrowCompileError(const ErrName, Err: UnicodeString): Boolean;
procedure InitEval;
{ every function compiled with its code now (On), as for a bytecode file, or lazily again as GOCCIA_LAZY says }
procedure SetEagerCompile(On: Boolean); noinline;
{ whether SetEagerCompile(True) is in force, for a caller that sets it for a while and puts it back }
function EagerCompileOn: Boolean; noinline;
{ how many warnings the last ParseAndCompileModule's restricted-profile parse found, counted before they were delivered
  (so a compile a warning handler starts does not change it); 0 for an unrestricted or lazy compile }
function LastParseWarningCount: Integer; noinline;
{ sets a TGocciaParser's options from the active language profile (Goccia.Core) }
procedure ApplyProfileOptions(P: TObject; Module: Boolean);
{ the front-end options (Goccia.SourcePipeline) for the active profile and the goal (HostPipelineOptions): a
  restricted profile's are the CLIs', an unrestricted profile's read the whole language with the standard's
  identifiers }
function ActivePipelineOptions(Module: Boolean): TGocciaSourcePipelineOptions;
{ an entry file, parsed by the active profile's front end (HostPipelineOptions; SourceType 0 detect, 1 Script, 2
  Module): a Script compiled (goal 1) into T; a Module reported (IsModule), and when ActiveProfile.Restricted,
  ModuleKey is given, and the source has no leading BOM on a detected entry, its parsed program is kept for the
  next ParseAndCompileModule of that key and source so Goccia.Modules compiles it without parsing the text again }
function HostCompileEntry(const Source, FileName: UnicodeString; SourceType: Integer; var T: PFuncTemplate;
  out IsModule: Boolean; var Err: UnicodeString; ReturnLast: Boolean = False;
  const ModuleKey: UnicodeString = ''): Boolean;
{ an entry compiled for a bytecode artifact (TGocciaEngine.CompileArtifact): under a restricted profile (without a
  leading BOM on a detected entry), parses once and compiles either a Script (goal 1) or a Module (goal 3, Id 0,
  Info owned by the caller) with its completion value kept; unrestricted profiles delegate modules to
  ParseAndCompileModule }
function HostCompileEntryArtifact(const Source, FileName: UnicodeString; SourceType: Integer; var T: PFuncTemplate;
  var Info: TModuleInfo; out IsModule: Boolean; var Err, ErrName: UnicodeString): Boolean;
{ frees any parsed entry module kept by HostCompileEntry }
procedure ClearParsedEntryModule;

type
  { a warning of an imported module's parse under a restricted profile (Goccia.Embed OnModuleWarning) }
  TModuleWarningHook = procedure(const FileName, Message, Suggestion: UnicodeString; Line, Column: Integer)
    of object;

threadvar
  { given each warning of a module's parse as the module compiles; nil to drop them }
  ModuleWarningHook: TModuleWarningHook;
  { the entry module's path while it runs: its warnings went to the host from HostCompileEntry already }
  ModuleWarningEntry: UnicodeString;
  { why the last ParseAndCompile failed: 1 the parser rejected the source (an early error; ParseErrorName is
    the ECMAScript error it stands for), 2 the engine's compiler does not support a construct }
  CompileFailKind: Integer;
  ParseErrorName: UnicodeString;
  { where HostCompileEntry's source was rejected (0 when the error has no position) and the fix the parser
    suggests ('' for none), and the language switch that lets the source through ('' for none) }
  ParseErrorLine, ParseErrorColumn: Integer;
  ParseErrorSuggestion, ParseErrorFeature: UnicodeString;
  { the next module compiled keeps its completion value as its function's result (a host that reports an entry
    module's last value); cleared by the compile }
  ModuleReturnLast: Boolean;
  { the warnings of the last HostCompileEntry's parse (warning-unsupported-features: what the parser recovered
    from), in source order }
  EntryWarningCount: Integer;
  EntryWarningMessages, EntryWarningSuggestions: array of UnicodeString;
  EntryWarningLines, EntryWarningColumns: array of Integer;
  { the import declarations and re-exports of the last HostCompileEntry's explicit Script (GocciaScript accepts
    them there, docs/language.md, Entry source type), as the source of a module of only them, each at its own
    line and column; '' when it has none }
  ScriptImportSource: UnicodeString;

implementation

uses
  Classes, Goccia.TimingUtils, Goccia.TextSemantics, Goccia.OrderedStringMap, Goccia.Modules.Phases, Goccia.Coverage.Hints, Goccia.Lexer, Goccia.Parser, Goccia.AST.Node, Goccia.AST.Expressions, Goccia.AST.Statements, Goccia.Error, Goccia.SourceSpan, Goccia.SourceMap, Goccia.OriginMap, Goccia.Scan,
  Goccia.PreParse, Goccia.Lazy, Goccia.Snapshot, Goccia.Artifact, Goccia.Profiler.Compile, Goccia.ThreadCleanupRegistry, Goccia.EngineFault, Goccia.NativeLimits{$IFDEF GOCCIA_FAULT_INJECTION}, Goccia.FaultInjection{$ENDIF},
  Goccia.ThreadState, Goccia.Error.Messages, Goccia.NativeStackBounds;

function ThrowCompileError(const ErrName, Err: UnicodeString): Boolean;
begin
  if Err = SErrorMemoryLimitExceeded then Result := ThrowMemoryLimit else Result := ThrowError(ErrName, Err);
end;

function ParseFailureName(E: Exception): UnicodeString;
begin
  if E is EHeapExternalMemoryLimit then Exit('RangeError');
  if E is TGocciaReferenceError then Exit('ReferenceError');
  Result := 'SyntaxError';
end;

procedure RecordCompileFailure(E: Exception; var Err, ErrName: UnicodeString;
  SourceMap: TGocciaSourceMap = nil);
var OrigLine, OrigCol: Integer;
begin
  ParseErrorLine := 0;
  ParseErrorColumn := 0;
  ParseErrorSuggestion := '';
  ParseErrorFeature := '';
  { the run's limits stopped the compile (Goccia.VM CompileStopDue), or its deadline passed or its host asked to stop
    before the compile failed on its own: the failure is the run's abort, and the error a caller throws for it is the
    one the abort throws at a back edge. The look reads the clock, so a deadline the timer thread has not marked yet
    counts too }
  if (E is ECompileStopped) or CompileStopDue(True) then
  begin
    Err := AbortErrorMessage;
    ErrName := AbortErrorName;
    ParseErrorName := ErrName;
    Exit;
  end;
  Err := UnicodeString(E.Message);
  ErrName := ParseFailureName(E);
  ParseErrorName := ErrName;
  if E is TGocciaError then
  begin
    ParseErrorLine := TGocciaError(E).Line;
    ParseErrorColumn := TGocciaError(E).Column;
    ParseErrorSuggestion := UnicodeString(TGocciaError(E).Suggestion);
    if E is TGocciaSyntaxError then ParseErrorFeature := UnicodeString(TGocciaSyntaxError(E).Feature);
  end
  else if E is EEarlySyntaxError then
  begin
    ParseErrorLine := EEarlySyntaxError(E).Line;
    ParseErrorColumn := EEarlySyntaxError(E).Column;
    if (SourceMap <> nil) and (ParseErrorLine > 0) and
       SourceMap.Translate(ParseErrorLine, ParseErrorColumn, OrigLine, OrigCol) then
    begin
      ParseErrorLine := OrigLine;
      ParseErrorColumn := OrigCol;
    end;
  end;
end;

{ FPC 3.3.1 writes a call of a procedural threadvar as a direct call of the variable in its GNU assembler output
  (`call U_$...`, for the AFL build, -Aas): called through a local copy, it is called through a register }
procedure CallModuleWarningHook(const FileName, Message, Suggestion: UnicodeString; Line, Column: Integer);
var H: TModuleWarningHook;
begin
  H := ModuleWarningHook;
  H(FileName, Message, Suggestion, Line, Column);
end;


{ the compile profile leaves the host's own code out (a prelude's, named like <goccia:console>) }
procedure ExcludeHostSource(const FileName: UnicodeString);
var P: TGocciaCompileProfiler;
begin
  P := TGocciaCompileProfiler.Instance;
  if (P <> nil) and (Length(FileName) > 2) and (FileName[1] = '<') and (FileName[Length(FileName)] = '>') and
     (Pos(':', FileName) > 0) then
    P.ExcludeFile(FileName);
end;

threadvar
  LazyMode: Integer;   { GOCCIA_LAZY: 0 not read yet, 1 off (GOCCIA_LAZY=0), 2 on (the default) }

threadvar
  RoundTripMode: Integer;   { GOCCIA_ARTIFACT_ROUNDTRIP: 0 not read yet, 1 off, 2 on }

{ GOCCIA_ARTIFACT_ROUNDTRIP=1 (a test mode): every Script and module compiled goes through a bytecode file (written,
  read back and verified, Goccia.Artifact) before it runs, and nothing compiles lazily }
function RoundTripOn: Boolean;
begin
  if RoundTripMode = 0 then
    if GetEnvironmentVariable('GOCCIA_ARTIFACT_ROUNDTRIP') = '1' then RoundTripMode := 2 else RoundTripMode := 1;
  Result := RoundTripMode = 2;
end;

{ T (and a module's Info) replaced by what a bytecode file of them reads back as; a failure is fatal: the test
  mode exists to find what the format or the verifier gets wrong }
procedure RoundTrip(var T: PFuncTemplate; var Info: TModuleInfo; const FileName: UnicodeString; Id: Integer);
var A, B: TGocciaArtifact; Bytes: TBytes; Err: UnicodeString; Unr: Boolean;
begin
  A := Default(TGocciaArtifact);
  A.SourcePath := FileName;
  A.Profile := CurrentArtifactProfile(Info <> nil, False, Unr);
  A.Unrestricted := Unr;
  A.Top := T;
  A.Info := Info;
  A.ScriptImports := '';
  try
    Bytes := SaveArtifact(A);
  except
    on E: Exception do
    begin
      if IsEngineFault(E) then raise;
      WriteLn(ErrOutput, 'artifact round trip: ', FileName, ': cannot write: ', E.Message);
      Halt(70);
    end;
  end;
  Err := '';
  if not LoadArtifact(PByte(Bytes), Length(Bytes), FileName, Id, B, Err) then
  begin
    WriteLn(ErrOutput, 'artifact round trip: ', FileName, ': rejected: ', Err);
    Halt(70);
  end;
  if Info <> nil then Info.Free;
  T := B.Top;
  Info := B.Info;
end;

procedure SetEagerCompile(On: Boolean);
begin
  if On then LazyMode := 1 else LazyMode := 0;
end;

function EagerCompileOn: Boolean;
begin
  Result := LazyMode = 1;
end;

threadvar
  ModuleParseWarnings: Integer;

function LastParseWarningCount: Integer;
begin
  Result := ModuleParseWarnings;
end;

function LazyOn: Boolean;
begin
  if LazyMode = 0 then
  begin
    if (GetEnvironmentVariable('GOCCIA_LAZY') = '0') or RoundTripOn then LazyMode := 1 else LazyMode := 2;
    { the round trip compiles everything as for a bytecode file }
    if RoundTripOn then SetArtifactCompile(True);
  end;
  { the pre-parser does not apply a restricted profile's early errors to the bodies it skips }
  { coverage lists the statements of a function that is never called: every function compiles with its file }
  Result := (LazyMode = 2) and not ActiveProfile.Restricted and not CompileCoverage;
end;

{ the compatibility forms of profile Pr (Goccia.Core TLangProfile), the one place a switch is read for the parse:
  each form under its switch in a restricted profile, every form in an unrestricted one (ADR 0306). AnnexB is no form
  an unrestricted profile turns on: its HTML-like comments follow the switch alone (ADR 0222). }
function ProfileCompatibility(const Pr: TLangProfile): TGocciaCompatibilityFlags;
var Unrestricted: Boolean;
begin
  Unrestricted := not Pr.Restricted;
  Result := [];
  if Unrestricted or Pr.Asi then Include(Result, cfASI);
  if Unrestricted or Pr.VarDecl then Include(Result, cfVar);
  if Unrestricted or Pr.FuncDecl then Include(Result, cfFunction);
  if Unrestricted or Pr.ForLoop then Include(Result, cfTraditionalFor);
  if Unrestricted or Pr.WhileLoop then Include(Result, cfWhileLoops);
  if Unrestricted or Pr.LooseEq then Include(Result, cfLooseEquality);
  if Unrestricted or Pr.NonStrict then Include(Result, cfNonStrictMode);
  if Unrestricted or Pr.ArgumentsObject then Include(Result, cfArgumentsObject);
  if Unrestricted or Pr.Labels then Include(Result, cfLabel);
  if Unrestricted or Pr.ForIn then Include(Result, cfForIn);
  if Pr.AnnexB then Include(Result, cfAnnexB);
end;

{ the active profile's parser options for the raw parser: its forms (ProfileCompatibility), and a restricted
  profile's warning recovery }
procedure ProfileOptions(var Opts: TGocciaParserOptions; Module: Boolean);
var Pr: TLangProfile; C: TGocciaCompatibilityFlags;
begin
  Pr := ActiveProfile;
  C := ProfileCompatibility(Pr);
  Opts.AutomaticSemicolonInsertion := cfASI in C;
  Opts.VarDeclarationsEnabled := cfVar in C;
  Opts.FunctionDeclarationsEnabled := cfFunction in C;
  Opts.TraditionalForLoopsEnabled := cfTraditionalFor in C;
  Opts.WhileLoopsEnabled := cfWhileLoops in C;
  Opts.LooseEqualityEnabled := cfLooseEquality in C;
  Opts.NonStrictModeEnabled := not Module and (cfNonStrictMode in C);
  Opts.LabelStatementsEnabled := cfLabel in C;
  Opts.ForInLoopsEnabled := cfForIn in C;
  Opts.WarningUnsupportedFeatures := Pr.Restricted and Pr.WarningUnsupported;
  if Module then
  begin
    Opts.ModuleSource := True;
    Opts.ImportMetaAllowed := True;
  end;
end;

procedure ApplyProfileOptions(P: TObject; Module: Boolean);
var Opts: TGocciaParserOptions;
begin
  Opts := TGocciaParser(P).Options;
  ProfileOptions(Opts, Module);
  TGocciaParser(P).ApplyOptions(Opts);
end;

procedure ScriptOptions(P: TGocciaParser);
begin
  ApplyProfileOptions(P, False);
end;

{ LastModuleInfo, taken: through a noinline routine (an inline threadvar load here got FPC 3.3.1's absolute
  relocation, tlsscan.py) }
function TakeLastModuleInfo: TModuleInfo; noinline;
begin
  Result := LastModuleInfo;
  LastModuleInfo := nil;
end;

procedure ModuleOptions(P: TGocciaParser);
begin
  ApplyProfileOptions(P, True);
end;

{ the active profile's front end (Goccia.SourcePipeline) and the goal, which stDetect leaves to the source (ADR 0140):
  the profile's forms (ProfileCompatibility), as the raw parser has them (ProfileOptions). A restricted profile's
  front end is the CLIs': the JSX preprocessor and warning recovery. An unrestricted one reads the standard's
  identifiers, as ParseAndCompile and ParseAndCompileModule do for it with the lexer and parser directly (ADR 0306). }
function HostPipelineOptions(SourceType: TGocciaSourceType): TGocciaSourcePipelineOptions;
var Pr: TLangProfile;
begin
  Pr := ActiveProfile;
  Result := TGocciaSourcePipeline.DefaultOptions;
  Result.Compatibility := ProfileCompatibility(Pr);
  if not Pr.Restricted then
    Result.StandardIdentifiers := True
  else
  begin
    Result.Preprocessors := [ppJSX];
    Result.WarningUnsupportedFeatures := Pr.WarningUnsupported;
  end;
  Result.SourceType := SourceType;
  Result.CollectCoverageHints := CompileCoverage;
end;

function ActivePipelineOptions(Module: Boolean): TGocciaSourcePipelineOptions;
begin
  if Module then Result := HostPipelineOptions(stModule) else Result := HostPipelineOptions(stScript);
end;

type PModuleDeclarationLocations = ^TModuleDeclarationLocations;

{ The JSX origin map identifies unchanged ranges by offset, including text after
  an expansion on the same line. The diagnostic source map is line-oriented. }
procedure MapModuleDeclarationLocations(Prog: TGocciaProgram; Origin: TGocciaOriginMap;
  const Source: string; out Locations: TModuleDeclarationLocations);
var Coordinates: IGocciaSourceCoordinates; I, Offset: Integer; N: TGocciaStatement; Span: TGocciaSourceSpan;
begin
  if Origin = nil then Exit;
  Coordinates := TGocciaSourceCoordinates.Create(Source);
  SetLength(Locations, Prog.Body.Count);
  for I := 0 to Prog.Body.Count - 1 do
  begin
    N := Prog.Body[I];
    if not ((N is TGocciaImportDeclaration) or (N is TGocciaReExportDeclaration)) then Continue;
    Span := N.Span;
    if (Span.Length = 0) or not Origin.MapVerbatim(Span.StartOffset, Span.EndOffset, Offset) then Continue;
    Coordinates.PositionAtOffset(Offset, Locations[I].Line, Locations[I].Column);
    Coordinates.PositionAtOffset(Offset + Span.Length - 1, Locations[I].EndLine, Locations[I].EndColumn);
  end;
end;

type
  { where the source's first top-level import or export declaration starts, in the source's own coordinates }
  TModuleDeclarationAt = record
    Found, IsImport: Boolean;
    Line, Column: Integer;
  end;
  PModuleDeclarationAt = ^TModuleDeclarationAt;
  PGocciaSourceMap = ^TGocciaSourceMap;

{ Source parsed by the active profile's front end (HostPipelineOptions); Settled the goal it was parsed with }
function HostParse(const Source, FileName: UnicodeString; SourceType: TGocciaSourceType;
  out Settled: TGocciaSourceType; Locations: PModuleDeclarationLocations = nil;
  ModuleDeclaration: PModuleDeclarationAt = nil;
  SourceMap: PGocciaSourceMap = nil): TGocciaProgram;
var Lines: TStringList; R: TGocciaSourcePipelineResult; I, Offset: Integer; Start: TGocciaModuleDeclarationStart;
  Coordinates: IGocciaSourceCoordinates;
begin
  EntryWarningCount := 0;
  { the newline rewrite and the line split look at the run's limits as they go, as the parse does }
  Lines := CreateFileTextLines(NormalizeNewlinesToLF(Source, @CheckCompileLimitsNow), @CheckCompileLimitsNow);
  try
    R := TGocciaSourcePipeline.Parse(Lines, FileName, HostPipelineOptions(SourceType));
    try
      EntryWarningCount := R.WarningCount;
      SetLength(EntryWarningMessages, R.WarningCount);
      SetLength(EntryWarningSuggestions, R.WarningCount);
      SetLength(EntryWarningLines, R.WarningCount);
      SetLength(EntryWarningColumns, R.WarningCount);
      for I := 0 to R.WarningCount - 1 do
      begin
        EntryWarningMessages[I] := R.Warnings[I].Message;
        EntryWarningSuggestions[I] := R.Warnings[I].Suggestion;
        EntryWarningLines[I] := R.Warnings[I].Line;
        EntryWarningColumns[I] := R.Warnings[I].Column;
      end;
      Settled := R.SourceType;
      if ModuleDeclaration <> nil then
      begin
        ModuleDeclaration^ := Default(TModuleDeclarationAt);
        Start := R.ModuleDeclarationStart;
        if Start.Found then
        begin
          ModuleDeclaration^.Found := True;
          ModuleDeclaration^.IsImport := Start.IsImport;
          ModuleDeclaration^.Line := Start.Line;
          ModuleDeclaration^.Column := Start.Column;
          { a preprocessor's expansion earlier on the line moves the parsed column: map the token back }
          if (R.OriginMap <> nil) and R.OriginMap.MapVerbatim(Start.StartOffset, Start.EndOffset, Offset) then
          begin
            Coordinates := TGocciaSourceCoordinates.Create(StringListToSourceText(Lines));
            Coordinates.PositionAtOffset(Offset, ModuleDeclaration^.Line, ModuleDeclaration^.Column);
          end;
        end;
      end;
      if (Locations <> nil) and (R.OriginMap <> nil) then
        MapModuleDeclarationLocations(R.ProgramNode, R.OriginMap, StringListToSourceText(Lines), Locations^);
      if SourceMap <> nil then
        SourceMap^ := R.TakeSourceMap;
      Result := R.TakeProgramNode;
    finally
      R.Free;
    end;
  finally
    Lines.Free;
  end;
end;

{ the export declarations of a Script's top level replaced by the declarations they export, and export lists
  dropped. The program's list owns its statements: the export nodes taken out are not freed, since each owns the
  declaration that now stands in its place (one entry's few nodes, once a run) }
procedure ScriptExportsAsDeclarations(Prog: TGocciaProgram);
var I: Integer; N: TGocciaStatement; D: TGocciaStatement;
begin
  Prog.Body.OwnsObjects := False;
  try
    for I := Prog.Body.Count - 1 downto 0 do
    begin
      N := Prog.Body[I];
      D := nil;
      if N is TGocciaExportVariableDeclaration then D := TGocciaExportVariableDeclaration(N).Declaration
      else if N is TGocciaExportDestructuringDeclaration then D := TGocciaExportDestructuringDeclaration(N).Declaration
      else if N is TGocciaExportFunctionDeclaration then D := TGocciaExportFunctionDeclaration(N).Declaration
      else if N is TGocciaExportClassDeclaration then D := TGocciaExportClassDeclaration(N).Declaration
      else if N is TGocciaExportEnumDeclaration then D := TGocciaExportEnumDeclaration(N).Declaration
      else if N is TGocciaExportNamespaceDeclaration then D := TGocciaExportNamespaceDeclaration(N).Declaration
      else if N is TGocciaExportDeclaration then
      begin
        Prog.Body.Delete(I);
        Continue;
      end;
      if D <> nil then
      begin
        MoveIgnoreNext(Prog.CoverageHints, N.Span.StartOffset, D.Span.StartOffset);
        Prog.Body[I] := D;
      end;
    end;
  finally
    Prog.Body.OwnsObjects := True;
  end;
end;

{ Keep each original declaration in its place in the companion module. The parser's span includes its
  full text, so a combined import and two imports on the same line keep their original coordinates. }
function ScriptImportsAsModule(Prog: TGocciaProgram; const Locations: TModuleDeclarationLocations): UnicodeString;
var I, AtLine, AtColumn: Integer; N: TGocciaStatement; Location: TModuleDeclarationLocation;
begin
  Result := '';
  AtLine := 1;
  AtColumn := 1;
  for I := 0 to Prog.Body.Count - 1 do
  begin
    N := Prog.Body[I];
    if not ((N is TGocciaImportDeclaration) or (N is TGocciaReExportDeclaration)) then Continue;
    if (I < Length(Locations)) and (Locations[I].Line > 0) then
      Location := Locations[I]
    else
    begin
      Location.Line := N.Line;
      Location.Column := N.Column;
      Location.EndLine := N.Span.EndLine;
      Location.EndColumn := N.Span.EndColumn;
    end;
    if Location.Line > AtLine then
    begin
      Result := Result + StringOfChar(#10, Location.Line - AtLine);
      AtColumn := 1;
    end;
    if Location.Column > AtColumn then Result := Result + StringOfChar(' ', Location.Column - AtColumn);
    Result := Result + N.Span.Text;
    AtLine := Location.EndLine;
    AtColumn := Location.EndColumn + 1;
  end;
  for I := Prog.Body.Count - 1 downto 0 do
    if (Prog.Body[I] is TGocciaImportDeclaration) or (Prog.Body[I] is TGocciaReExportDeclaration) then
      Prog.Body.Delete(I);
end;

{ a .cjs entry is always a Script and keeps none of GocciaScript's acceptance of module syntax there (ADR 0212): its
  first import or export declaration is a SyntaxError, as Node.js makes one in a CommonJS file, also when the parse
  erased it (a type-only one, or one warning recovery skipped). ECMA-262 has no ImportDeclaration or
  ExportDeclaration in a ScriptBody (16.1, 16.2.2, 16.2.3) }
procedure RefuseModuleDeclarations(const Declaration: TModuleDeclarationAt; const FileName: UnicodeString);
var What: string;
begin
  if not Declaration.Found then Exit;
  if Declaration.IsImport then What := 'an import' else What := 'an export';
  raise TGocciaSyntaxError.Create(
    Format('A .cjs file is always a Script, and %s declaration belongs to a module', [What]),
    Declaration.Line, Declaration.Column, FileName, nil,
    'Rename the file to .mjs to run it as a module; import() loads a module from a Script');
end;

type
  { the parsed AST of an entry module from HostCompileEntry, handed to the next ParseAndCompileModule for the
    same module key and source so a module entry is lexed and parsed once }
  TParsedEntryModule = record
    Key: UnicodeString;
    Source: UnicodeString;
    ProfileName: UnicodeString;
    Prog: TGocciaProgram;
    Locations: TModuleDeclarationLocations;
    SourceMap: TGocciaSourceMap;
    Warnings: Integer;
  end;

threadvar
  ParsedEntry: TParsedEntryModule;

procedure ClearParsedEntryModule;
begin
  ParsedEntry.SourceMap.Free;
  ParsedEntry.Prog.Free;
  ParsedEntry := Default(TParsedEntryModule);
end;

function TakeParsedEntryModule(const Source, FileName: UnicodeString; var Prog: TGocciaProgram;
  var Locations: TModuleDeclarationLocations; var SourceMap: TGocciaSourceMap; var ProfileName: UnicodeString;
  var Warnings: Integer): Boolean;
begin
  Result := (ParsedEntry.Prog <> nil) and (ParsedEntry.Key = FileName) and (ParsedEntry.Source = Source);
  if not Result then Exit;
  Prog := ParsedEntry.Prog;
  Locations := ParsedEntry.Locations;
  SourceMap := ParsedEntry.SourceMap;
  ProfileName := ParsedEntry.ProfileName;
  Warnings := ParsedEntry.Warnings;
  ParsedEntry := Default(TParsedEntryModule);
end;

function StripLeadingBOM(const Source: UnicodeString): UnicodeString;
begin
  if (Source <> '') and (Source[1] = #$FEFF) then Result := Copy(Source, 2, MaxInt)
  else Result := Source;
end;

procedure CompileParsedModule(Prog: TGocciaProgram; const FileName: UnicodeString; Id: Integer;
  ReturnLast: Boolean; const Locations: TModuleDeclarationLocations; const ProfileName: UnicodeString;
  var T: PFuncTemplate; var Info: TModuleInfo; SourceMap: TGocciaSourceMap = nil);
begin
  CompilingModuleId := Id;
  try
    T := CompileProgram(Prog, FileName, ReturnLast, 3, Locations, ProfileName, SourceMap);
    Info := TakeLastModuleInfo;
    if RoundTripOn then RoundTrip(T, Info, FileName, Id);
  finally
    CompilingModuleId := 0;
  end;
end;

procedure ReportModuleWarnings(const FileName: UnicodeString); forward;

function HostCompileEntryIn(const Source, FileName: UnicodeString; SourceType: Integer; var T: PFuncTemplate;
  var Info: TModuleInfo; out IsModule: Boolean; var Err, ErrName: UnicodeString; ReturnLast, CompileModule: Boolean;
  const ModuleKey: UnicodeString): Boolean;
var EntrySource: UnicodeString; Prog: TGocciaProgram; Goal: TGocciaSourceType; NoInfo: TModuleInfo;
  Locations: TModuleDeclarationLocations; ModuleDeclaration: TModuleDeclarationAt; Map: TGocciaSourceMap;
  SavedReturnLast: Boolean;
begin
  Result := False;
  IsModule := False;
  Info := nil;
  ErrName := '';
  ScriptImportSource := '';
  if not CompileModule then ClearParsedEntryModule;
  Prog := nil;
  Map := nil;
  try
    try
      case SourceType of
        1, 3: Goal := stScript;
        2: Goal := stModule;
      else
        Goal := stDetect;
      end;
      { Only explicit module entries strip a leading UTF-8 BOM before parsing, matching Goccia.Modules.ReadSource
        while keeping Script BOM behaviour unchanged (such as rejecting a hashbang after a BOM). }
      if Goal = stModule then EntrySource := StripLeadingBOM(Source)
      else EntrySource := Source;
      Prog := HostParse(EntrySource, FileName, Goal, Goal, @Locations, @ModuleDeclaration, @Map);
      if Goal = stModule then
      begin
        IsModule := True;
        if CompileModule then
        begin
          if not ActiveProfile.Restricted then
          begin
            { an unrestricted Module compiles as Goccia.Modules compiles the modules it imports (ParseAndCompileModule),
              so the artifact holds the code a run of the source gets; the parse above settled the goal }
            SavedReturnLast := ModuleReturnLast;
            ModuleReturnLast := ReturnLast;
            try
              Exit(ParseAndCompileModule(StripLeadingBOM(EntrySource), FileName, 0, T, Info, Err, ErrName, False));
            finally
              ModuleReturnLast := SavedReturnLast;
            end;
          end;
          { A detected module that began with a BOM was parsed with the BOM intact so a Script result keeps its
            original positions; re-parse without the BOM so artifact link locations match ReadSource (1:1). }
          if (EntrySource <> '') and (EntrySource[1] = #$FEFF) then
          begin
            FreeAndNil(Map);
            FreeAndNil(Prog);
            EntrySource := StripLeadingBOM(EntrySource);
            Prog := HostParse(EntrySource, FileName, stModule, Goal, @Locations, @ModuleDeclaration, @Map);
          end;
          ReportModuleWarnings(FileName);
          ExcludeHostSource(FileName);
          CompileParsedModule(Prog, FileName, 0, ReturnLast, Locations, FileName, T, Info, Map);
          Exit(True);
        end;
        if ActiveProfile.Restricted and (ModuleKey <> '') and ((EntrySource = '') or (EntrySource[1] <> #$FEFF)) then
        begin
          ParsedEntry.Key := ModuleKey;
          ParsedEntry.Source := EntrySource;
          ParsedEntry.ProfileName := FileName;
          ParsedEntry.Prog := Prog;
          ParsedEntry.Locations := Locations;
          ParsedEntry.SourceMap := Map;
          ParsedEntry.Warnings := EntryWarningCount;
          Prog := nil;
          Map := nil;
        end;
        Exit(True);
      end;
      if SourceType = 3 then RefuseModuleDeclarations(ModuleDeclaration, FileName);
      { an explicit Script keeps GocciaScript's acceptance of export declarations (docs/language.md, Entry source
        type): each declares its binding as it would without export, and an export list declares nothing }
      if SourceType = 1 then
      begin
        ScriptImportSource := ScriptImportsAsModule(Prog, Locations);
        ScriptExportsAsDeclarations(Prog);
      end;
      {$IFDEF GOCCIA_FAULT_INJECTION}
      InjectFaultAt('compile-entry');   { inside the handler below, which makes any other exception a SyntaxError }
      {$ENDIF}
      T := CompileProgram(Prog, FileName, ReturnLast, 1, nil, '', Map);
      if RoundTripOn then
      begin
        NoInfo := nil;
        RoundTrip(T, NoInfo, FileName, 0);
      end;
      Result := True;
    except
      on E: Exception do
      begin
        if IsEngineFault(E) then raise;
        { the system had no memory for it, which is no fault of the source: the run ends }
        if E is EOutOfMemory then raise;
        RecordCompileFailure(E, Err, ErrName, Map);
      end;
    end;
  finally
    Map.Free;
    Prog.Free;
  end;
end;

function HostCompileEntry(const Source, FileName: UnicodeString; SourceType: Integer; var T: PFuncTemplate;
  out IsModule: Boolean; var Err: UnicodeString; ReturnLast: Boolean; const ModuleKey: UnicodeString): Boolean;
var NoInfo: TModuleInfo; ErrName: UnicodeString;
begin
  Result := HostCompileEntryIn(Source, FileName, SourceType, T, NoInfo, IsModule, Err, ErrName, ReturnLast, False,
    ModuleKey);
end;

function HostCompileEntryArtifact(const Source, FileName: UnicodeString; SourceType: Integer; var T: PFuncTemplate;
  var Info: TModuleInfo; out IsModule: Boolean; var Err, ErrName: UnicodeString): Boolean;
begin
  Result := HostCompileEntryIn(Source, FileName, SourceType, T, Info, IsModule, Err, ErrName, True, True, '');
end;

{ a module with lazy functions: as LazyParseAndCompile, goal 3 }
function LazyParseAndCompileModule(const Source, FileName: UnicodeString; Id: Integer; var T: PFuncTemplate;
  var Info: TModuleInfo; var Err, ErrName: UnicodeString; out Ok: Boolean): Boolean;
var PP: TPreParser; LS: TLazySource; L: TGocciaLexer; P: TGocciaParser; Prog: TGocciaProgram; SrcMark: Integer;
begin
  Result := False;
  Ok := False;
  LS := nil;
  PP := nil;
  SrcMark := LazySourceMark;
  try
    try
      { the scanner skips a hashbang as it is created, looking at the limits as it goes }
      PP := TPreParser.Create(PWideChar(Source), Length(Source), pgModule, True);
      PP.ParseProgram;
      LS := BuildLazySource(Source, FileName, PP);
    except
      on E: EHeapExternalMemoryLimit do
      begin
        RecordCompileFailure(E, Err, ErrName);
        Exit(True);
      end;
      on E: ECompileStopped do
      begin
        RecordCompileFailure(E, Err, ErrName);
        Exit(True);
      end;
      on EScanError do Exit;
    end;
  finally
    PP.Free;
  end;
  if LS = nil then Exit;
  Result := True;
  LS.IsModule := True;
  LS.ModuleId := Id;
  L := nil; P := nil; Prog := nil;
  try
    try
      L := TGocciaLexer.Create(LS.Text, FileName);
      LS.Coords := L.SourceCoordinates;
      LS.CoordsRef := LS.Coords;
      L.StandardIdentifiers := True;
      P := TGocciaParser.CreateFromLexer(L, FileName, nil);
      ModuleOptions(P);
      P.SetFunctionBodySkipper(@LazyBodySkipper, LS);
      P.SetEarlyErrorsChecked(True);
      Prog := P.Parse;
      L.Tokens.Clear;
      CompilingModuleId := Id;
      CurLazySource := LS;
      try
        T := CompileProgram(Prog, FileName, ModuleReturnLast, 3);
      finally
        CurLazySource := nil;
      end;
      Info := TakeLastModuleInfo;
      Ok := True;
    except
      on E: Exception do
      begin
        if IsEngineFault(E) then raise;
        { the system had no memory for it, which is no fault of the source: the run ends }
        if E is EOutOfMemory then raise;
        RecordCompileFailure(E, Err, ErrName);
      end;
    end;
  finally
    CompilingModuleId := 0;
    Prog.Free;
    P.Free;
    L.Free;
    { a failed compile's templates are gone (CompileProgram), and with them every stub that read this source }
    if not Ok then FreeLazySourcesFrom(SrcMark);
  end;
end;

{ a Script with lazy functions (Goccia.Lazy): pre-parsed, then parsed with the eligible bodies skipped and compiled
  with stubs for them. False when the source goes the eager way (a syntax error, whose message the eager parse
  gives, or nothing to defer); otherwise Ok and Err are the result }
function LazyParseAndCompile(const Source, FileName: UnicodeString; var T: PFuncTemplate; var Err: UnicodeString;
  out Ok: Boolean): Boolean;
var PP: TPreParser; LS: TLazySource; L: TGocciaLexer; P: TGocciaParser; Prog: TGocciaProgram; ErrName: UnicodeString;
  SrcMark: Integer;
begin
  Result := False;
  Ok := False;
  LS := nil;
  PP := nil;
  SrcMark := LazySourceMark;
  try
    try
      { the scanner skips a hashbang as it is created, looking at the limits as it goes }
      PP := TPreParser.Create(PWideChar(Source), Length(Source), pgScript, False);
      { the pre-parse finds the bodies the parse skips: it lexes as the parse does }
      PP.Scanner.HTMLComments := ProfileHTMLComments;
      PP.ParseProgram;
      LS := BuildLazySource(Source, FileName, PP);
    except
      on E: EHeapExternalMemoryLimit do
      begin
        CompileFailKind := 1;
        RecordCompileFailure(E, Err, ErrName);
        Exit(True);
      end;
      on E: ECompileStopped do
      begin
        RecordCompileFailure(E, Err, ErrName);
        Exit(True);
      end;
      on EScanError do Exit;
    end;
  finally
    PP.Free;
  end;
  if LS = nil then Exit;
  Result := True;
  CompileFailKind := 1;
  L := nil; P := nil; Prog := nil;
  try
    try
      L := TGocciaLexer.Create(LS.Text, FileName);
      LS.Coords := L.SourceCoordinates;
      LS.CoordsRef := LS.Coords;
      L.HTMLComments := LS.HTMLComments;
      L.StandardIdentifiers := True;
      P := TGocciaParser.CreateFromLexer(L, FileName, nil);
      ScriptOptions(P);
      P.SetFunctionBodySkipper(@LazyBodySkipper, LS);
      P.SetEarlyErrorsChecked(True);
      Prog := P.Parse;
      L.Tokens.Clear;
      CompileFailKind := 2;
      CurLazySource := LS;
      try
        T := CompileProgram(Prog, FileName, False, 1);
      finally
        CurLazySource := nil;
      end;
      CompileFailKind := 0;
      Ok := True;
    except
      on E: Exception do
      begin
        if IsEngineFault(E) then raise;
        { the system had no memory for it, which is no fault of the source: the run ends }
        if E is EOutOfMemory then raise;
        if (E is EEarlySyntaxError) or (E is EHeapExternalMemoryLimit) then CompileFailKind := 1;
        RecordCompileFailure(E, Err, ErrName);
      end;
    end;
  finally
    Prog.Free;
    P.Free;
    L.Free;
    { a failed compile's templates are gone (CompileProgram), and with them every stub that read this source }
    if not Ok then FreeLazySourcesFrom(SrcMark);
  end;
end;

type
  { the function node whose body block starts at Target (a lazily compiled method, in its container's parse) }
  TBodyFinder = class(TGocciaASTChildVisitor)
  public
    Target: Integer;
    Found: Boolean;
    Params: TGocciaParameterArray;
    Body: TGocciaASTNode;
    procedure VisitChild(const ANode: TGocciaASTNode); override;
    procedure EnterPart(const AKind: TGocciaASTPartKind; const AStartOffset, AEndOffset: Integer;
      const AFlags: TGocciaASTPartFlags); override;
    procedure LeavePart; override;
  end;

procedure TBodyFinder.VisitChild(const ANode: TGocciaASTNode);
var B: TGocciaASTNode;
begin
  if (ANode = nil) or Found then Exit;
  CountStep;
  B := nil;
  if ANode is TGocciaFunctionExpression then B := TGocciaFunctionExpression(ANode).Body
  else if ANode is TGocciaArrowFunctionExpression then B := TGocciaArrowFunctionExpression(ANode).Body
  else if ANode is TGocciaGetterExpression then B := TGocciaGetterExpression(ANode).Body
  else if ANode is TGocciaSetterExpression then B := TGocciaSetterExpression(ANode).Body
  else if ANode is TGocciaClassMethod then B := TGocciaClassMethod(ANode).Body;
  if (B <> nil) and (B is TGocciaBlockStatement) and (B.Span.StartOffset = Target) then
  begin
    Found := True;
    Body := B;
    if ANode is TGocciaFunctionExpression then Params := TGocciaFunctionExpression(ANode).Parameters
    else if ANode is TGocciaArrowFunctionExpression then Params := TGocciaArrowFunctionExpression(ANode).Parameters
    else if ANode is TGocciaSetterExpression then Params := TGocciaSetterExpression(ANode).Parameters
    else if ANode is TGocciaClassMethod then Params := TGocciaClassMethod(ANode).Parameters
    else Params := nil;
    Exit;
  end;
  ANode.ForEachChild(Self);
end;

procedure TBodyFinder.EnterPart(const AKind: TGocciaASTPartKind; const AStartOffset, AEndOffset: Integer;
  const AFlags: TGocciaASTPartFlags);
begin
end;

procedure TBodyFinder.LeavePart;
begin
end;

{ LazyCompileHook: a lazy template's function, parsed from its own source range and compiled, moved into the
  template (its closures keep the stub's upvalues, name and source text) }
var
  { GOCCIA_LAZY_DEBUG set: 1, not: 0, not read yet: -1 }
  LazyDebug: Integer = -1;

function LazyCompileIn(T: PFuncTemplate): Boolean; forward;

{ lazy sources exist only under the unrestricted profile (LazyOn): their functions compile under it, whatever
  profile is active when they are first called }
function LazyCompile(T: PFuncTemplate): Boolean;
var Saved: TLangProfile;
begin
  Saved := ActiveProfile;
  SetActiveProfile(Default(TLangProfile));
  try
    Result := LazyCompileIn(T);
  finally
    SetActiveProfile(Saved);
  end;
end;

function LazyCompileIn(T: PFuncTemplate): Boolean;
var St: PLazyStub; LS, PrevSrc: TLazySource; R: ^TLazyRec; L: TGocciaLexer; P: TGocciaParser; E: TGocciaExpression;
  NT: PFuncTemplate; SaveUp: array of TUpvalDesc; SaveUpNames: array of PStr; SaveName: PStr; SaveRange: TGocciaLazySourceText;
  Finder: TBodyFinder; IsMethod: Boolean; PrevModule: Integer;
  Arena, PrevArena: TGocciaASTArena; Msg, ErrorName: UnicodeString; TS0, TS1, TSa, TSb: Int64; RStart, RStop: Integer;
  Head: TFuncTemplate; Mark: Integer;
  Failed, Stopped: Boolean;
begin
  St := PLazyStub(T^.Lazy);
  { a compile that failed on the source fails the same way again: its error, without a parse or a compile (#3005) }
  if St^.Failed then Exit(ThrowError(St^.FailName, St^.FailMsg));
  TS0 := GetNanoseconds;
  if St^.Src = nil then
  begin
    if St^.Bodies <> nil then Exit(ReadArtifactBody(T));
    Exit(MaterializeSnapshotTemplate(T));
  end;
  LS := St^.Src;
  R := @LS.Recs[St^.Id];
  if LazyDebug < 0 then
    if GetEnvironmentVariable('GOCCIA_LAZY_DEBUG') <> '' then LazyDebug := 1 else LazyDebug := 0;
  if LazyDebug = 1 then
    WriteLn(ErrOutput, 'lazy compile ', St^.CompileName, ' (', LS.FileName, ' ', R^.Start, '..', R^.Stop, ', module ',
      LS.IsModule, ', method ', R^.CStart >= 0, ')');
  L := nil; P := nil; Finder := nil;
  Msg := '';
  ErrorName := 'SyntaxError';
  Failed := False;
  IsMethod := R^.CStart >= 0;
  Head := T^;
  Mark := TemplateMark;
  Arena := TGocciaASTArena.Create;
  try
    try
      { a method is parsed with its object literal or class, the other bodies there skipped }
      if IsMethod then begin RStart := R^.CStart; RStop := R^.CStop; end
      else begin RStart := R^.Start; RStop := R^.Stop; end;
      if (LS.Lexer <> nil) and not LS.LexerBusy then
      begin
        L := TGocciaLexer(LS.Lexer);
        L.Restart(RStart, RStop);
      end
      else
      begin
        L := TGocciaLexer.Create(LS.Text, LS.FileName, LS.Coords);
        L.HTMLComments := LS.HTMLComments;
        L.StandardIdentifiers := True;
        L.SetRange(RStart, RStop);
        if LS.Lexer = nil then LS.Lexer := L;
      end;
      if L = LS.Lexer then LS.LexerBusy := True;
      P := TGocciaParser.CreateFromLexer(L, LS.FileName, nil);
      if LS.IsModule then ModuleOptions(P) else ScriptOptions(P);
      if IsMethod then
      begin
        { the container's own context }
        P.SetStrictMode(ffCtxStrict in R^.Flags);
        P.SetFunctionContext(ffCtxAwait in R^.Flags, ffCtxYield in R^.Flags);
      end
      else P.SetStrictMode(St^.IsStrict);
      P.SetFunctionBodySkipper(@LazyBodySkipper, LS);
      P.SetEarlyErrorsChecked(True);
      LS.Compiling := St^.Id;
      LS.SkipOutside := IsMethod;
      LS.TargetStart := R^.Start;
      LS.TargetStop := R^.Stop;
      PrevArena := ActivateASTArena(Arena);
      TSa := GetNanoseconds;
      try
        E := P.ParseExpressionUnchecked;
      finally
        RestoreASTArena(PrevArena);
        LS.Compiling := -1;
        LS.SkipOutside := False;
      end;
      TSb := GetNanoseconds;
      Inc(LazySetupNs, TSa - TS0);
      Inc(LazyParseNs, TSb - TSa);
      Inc(LazyTokens, L.Tokens.Count);
      Inc(LazyChars, R^.Stop - R^.Start);
      Finder := TBodyFinder.Create;
      Finder.Target := R^.Body;
      Finder.VisitChild(E);
      if not Finder.Found or not P.AtEnd then
        raise Exception.Create('lazy compile: the function is not in its source range (' + E.ClassName + ' found ' +
          BoolToStr(Finder.Found, True) + ' at end ' + BoolToStr(P.AtEnd, True) + ')');
      PrevSrc := CurLazySource;
      PrevModule := CompilingModuleId;
      CurLazySource := LS;
      { a Script's functions keep the stub's ModuleId (Goccia.Modules MarkScriptTemplates) }
      if LS.IsModule then CompilingModuleId := LS.ModuleId else CompilingModuleId := T^.ModuleId;
      try
        NT := CompileLazyFunction(Finder.Params, Finder.Body, St, LS.FileName);
      finally
        CurLazySource := PrevSrc;
        CompilingModuleId := PrevModule;
      end;
      SaveUp := T^.Upvals;
      SaveUpNames := T^.UpvalNames;
      SaveName := T^.Name;
      SaveRange := T^.SourceRange;
      T^ := NT^;
      T^.Upvals := SaveUp;
      T^.UpvalNames := SaveUpNames;
      T^.Name := SaveName;
      T^.SourceRange := SaveRange;
      T^.Lazy := nil;
      FinishTemplate(T);
      { NT stays registered, emptied: T owns its arrays and IC memory now }
      Finalize(NT^);
      FillChar(NT^, SizeOf(TFuncTemplate), 0);
      Dispose(St);
    except
      on Ex: Exception do
      begin
        if IsEngineFault(Ex) then raise;
        { nothing of what was compiled stays: the function waits for its next call as before }
        T^ := Head;
        FreeTemplatesFrom(Mark);
        { the system had no memory for it: the run ends, as it does everywhere }
        if Ex is EOutOfMemory then raise;
        Failed := True;
        Msg := UnicodeString(Ex.Message);
        if Ex is EHeapExternalMemoryLimit then ErrorName := 'RangeError';
        { a first call deep in a recursion, which left the function too little native stack: any call's error there. Near
          the top of the stack it is the function that is nested too deep }
        if (Ex.Message = SErrorNestingStackExhausted) and NativeStackQuarterUsed then
        begin
          Msg := SErrorMaxCallStackExceeded;
          ErrorName := 'RangeError';
        end;
        { the run's limits stopped the compile, or it failed after they were spent: the error is the abort's
          (RecordCompileFailure) }
        Stopped := (Ex is ECompileStopped) or CompileStopDue(True);
        if Stopped then
        begin
          Msg := AbortErrorMessage;
          ErrorName := AbortErrorName;
        end;
        { the source's own error, which every later compile meets again: the parser's or the compiler's, not one the
          run's limits, a memory refusal or the native stack left (a later call, a later run, may compile) }
        if ((Ex is ECompileError) or (Ex is TGocciaError)) and not Stopped and
           (Ex.Message <> SErrorNestingStackExhausted) and
           not ((Ex is EEarlySyntaxError) and EEarlySyntaxError(Ex).Transient) then
        begin
          St^.Failed := True;
          St^.FailName := ErrorName;
          St^.FailMsg := Msg;
        end;
      end;
    end;
  finally
    Finder.Free;
    P.Free;
    if (L <> nil) and (L = LS.Lexer) then
    begin
      LS.LexerBusy := False;
      L.Tokens.Reset;
    end
    else L.Free;
    Arena.Free;
  end;
  TS1 := GetNanoseconds;
  Inc(LazyCompileCount);
  Inc(LazyCompileNs, TS1 - TS0);
  if Failed then Exit(ThrowCompileError(ErrorName, Msg));
  Result := True;
end;

{ the warnings HostParse kept for a module, given to the host's hook (an entry's go to its own OnWarning) }
procedure ReportModuleWarnings(const FileName: UnicodeString);
var I: Integer;
begin
  if Assigned(ModuleWarningHook) and (FileName <> ModuleWarningEntry) then
    for I := 0 to EntryWarningCount - 1 do
      CallModuleWarningHook(FileName, EntryWarningMessages[I], EntryWarningSuggestions[I], EntryWarningLines[I],
        EntryWarningColumns[I]);
end;

function ParseAndCompileModule(const Source, FileName: UnicodeString; Id: Integer; var T: PFuncTemplate;
  var Info: TModuleInfo; var Err, ErrName: UnicodeString; ScriptCompanion: Boolean): Boolean;
var L: TGocciaLexer; P: TGocciaParser; Prog: TGocciaProgram; Settled: TGocciaSourceType;
  Locations: TModuleDeclarationLocations; N: TGocciaStatement; Warned: Integer; Map: TGocciaSourceMap;
  ProfileName: UnicodeString;
begin
  Info := nil;
  ModuleParseWarnings := 0;
  ExcludeHostSource(FileName);
  if not ScriptCompanion and LazyOn and LazyParseAndCompileModule(Source, FileName, Id, T, Info, Err, ErrName, Result) then
    Exit;
  Result := False;
  L := nil; P := nil; Prog := nil; Map := nil;
  ProfileName := FileName;
  try
    try
      if not ScriptCompanion and ActiveProfile.Restricted and
         TakeParsedEntryModule(Source, FileName, Prog, Locations, Map, ProfileName, Warned) then
      begin
        ExcludeHostSource(ProfileName);
        ModuleParseWarnings := Warned;
      end
      else if ScriptCompanion then
      begin
        { Parse the explicit Script's declarations with its original goal. The parser's binding map
          already coalesced repeated specifiers in the same import. The module compiler still checks
          duplicate names across declarations. }
        Prog := HostParse(Source, FileName, stScript, Settled, @Locations, nil, @Map);
        for N in Prog.Body do
          if N is TGocciaImportDeclaration then TGocciaImportDeclaration(N).DuplicateBinding := ''
          else if not (N is TGocciaReExportDeclaration) then
            RaiseEarlyError('Expected a Script import or re-export declaration', N);
      end
      else if ActiveProfile.Restricted then
      begin
        Prog := HostParse(Source, FileName, stModule, Settled, @Locations, nil, @Map);
        Warned := EntryWarningCount;
        ReportModuleWarnings(FileName);
        ModuleParseWarnings := Warned;
      end
      else
      begin
        L := TGocciaLexer.Create(Source, FileName);
        L.StandardIdentifiers := True;
        L.CollectComments := CompileCoverage;
        P := TGocciaParser.CreateFromLexer(L, FileName, nil);
        ModuleOptions(P);
        Prog := P.Parse;
        if CompileCoverage then Prog.CoverageHints := L.TakeCoverageHints;
        L.Tokens.Clear;
      end;
      CompileParsedModule(Prog, FileName, Id, ModuleReturnLast, Locations, ProfileName, T, Info, Map);
      Result := True;
    except
      on E: Exception do
      begin
        if IsEngineFault(E) then raise;
        { the system had no memory for it, which is no fault of the source: the run ends }
        if E is EOutOfMemory then raise;
        RecordCompileFailure(E, Err, ErrName, Map);
      end;
    end;
  finally
    Map.Free;
    Prog.Free;
    P.Free;
    L.Free;
  end;
end;

type
  { a test of the parsed program before it is compiled: False, with the SyntaxError's text in Err, refuses it }
  TParsedProgramCheck = function(Prog: TGocciaProgram; var Err: UnicodeString): Boolean;

function ParseAndCompileChecked(const Source, FileName: UnicodeString; AsExpression: Boolean; var T: PFuncTemplate;
  var Err: UnicodeString; Goal: Integer; Check: TParsedProgramCheck; ParseOnly: Boolean = False): Boolean;
var L: TGocciaLexer; P: TGocciaParser; Prog: TGocciaProgram; Settled: TGocciaSourceType; NoInfo: TModuleInfo;
  Map: TGocciaSourceMap; ErrName: UnicodeString;
begin
  ExcludeHostSource(FileName);
  if (Goal = 1) and not AsExpression and LazyOn and LazyParseAndCompile(Source, FileName, T, Err, Result) then Exit;
  Result := False;
  CompileFailKind := 1;
  L := nil; P := nil; Prog := nil; Map := nil;
  try
    try
      if (Goal = 1) and not AsExpression and ActiveProfile.Restricted then
        Prog := HostParse(Source, FileName, stScript, Settled, nil, nil, @Map)
      else
      begin
        L := TGocciaLexer.Create(Source, FileName);
        L.HTMLComments := ProfileHTMLComments;   { B.1.1: Script, eval and Function code, under compat-annex-b }
        L.StandardIdentifiers := True;
        L.CollectComments := CompileCoverage;
        P := TGocciaParser.CreateFromLexer(L, FileName, nil);   { source lines: built only if an error needs them }
        ScriptOptions(P);
        CompileFailKind := 1;
        { goal 4 (a direct eval in function code): the private names of its caller's classes are visible; the
          compiler checks each against the caller's bindings (AllPrivateIdentifiersValid) }
        if Goal = 4 then Prog := P.ParseUnchecked else Prog := P.Parse;
        if CompileCoverage then Prog.CoverageHints := L.TakeCoverageHints;
        L.Tokens.Clear;
      end;
      if Assigned(Check) and not Check(Prog, Err) then
      begin
        ParseErrorName := 'SyntaxError';
        Exit;
      end;
      { a parse that only validates: nothing is compiled, and T is left as it was }
      if ParseOnly then
      begin
        CompileFailKind := 0;
        Exit(True);
      end;
      CompileFailKind := 2;
      T := CompileProgram(Prog, FileName, AsExpression, Goal, nil, '', Map);
      if (Goal = 1) and not AsExpression and RoundTripOn then
      begin
        NoInfo := nil;
        RoundTrip(T, NoInfo, FileName, 0);
      end;
      CompileFailKind := 0;
      Result := True;
    except
      on E: Exception do
      begin
        if IsEngineFault(E) then raise;
        { the system had no memory for it, which is no fault of the source: the run ends }
        if E is EOutOfMemory then raise;
        if (E is EEarlySyntaxError) or (E is EHeapExternalMemoryLimit) then CompileFailKind := 1;
        RecordCompileFailure(E, Err, ErrName, Map);
      end;
    end;
  finally
    { a template keeps nothing of these: the AST, then the parser, then the lexer, which owns the source
      coordinates the AST's spans point at. Before, every eval and Function call leaked all three. }
    Map.Free;
    Prog.Free;
    P.Free;
    L.Free;
  end;
end;

function ParseAndCompile(const Source, FileName: UnicodeString; AsExpression: Boolean; var T: PFuncTemplate;
  var Err: UnicodeString; Goal: Integer): Boolean;
begin
  Result := ParseAndCompileChecked(Source, FileName, AsExpression, T, Err, Goal, nil);
end;

{ whether a parsed source is the function expression CreateDynamicFunction wrapped its text in, and nothing else:
  one expression statement, and in it the function whose source range is the whole text but its parentheses. Text
  that ends the function early, in the parameters or the body, leaves more than that: another statement, or an
  expression around the function. The test is on the parse, before anything compiles or runs }
function IsWholeDynamicFunction(Prog: TGocciaProgram): Boolean;
var E: TGocciaExpression; Whole: string; Start, Len: Integer;
begin
  Result := False;
  if (Prog.Body.Count <> 1) or not (Prog.Body[0] is TGocciaExpressionStatement) then Exit;
  E := TGocciaExpressionStatement(Prog.Body[0]).Expression;
  if not (E is TGocciaFunctionExpression) then Exit;
  { a return type the parser erased: only parameter text that closes the list can write one there }
  if TGocciaFunctionExpression(E).ReturnType <> '' then Exit;
  if not TGocciaFunctionExpression(E).SourceRange.GetRange(Whole, Start, Len) then Exit;
  Result := (Start = 1) and (Start + Len = Length(Whole) - 1);
end;

function CheckDynamicParams(Prog: TGocciaProgram; var Err: UnicodeString): Boolean;
begin
  Result := IsWholeDynamicFunction(Prog);
  if not Result then Err := 'Function parameters are not FormalParameters';
end;

function CheckDynamicSource(Prog: TGocciaProgram; var Err: UnicodeString): Boolean;
begin
  Result := IsWholeDynamicFunction(Prog);
  if not Result then Err := 'Function body is not a FunctionBody';
end;

{ CreateDynamicFunction's source, the function expression it wraps the parameters and body in, compiled; the
  wrapper's function keyword is the engine's, so a restricted profile parses it with compat-function on. As in
  GocciaScript, the function is non-strict unless its body says "use strict" (this is then the global object
  for a call without a receiver), whatever the profile makes other code. }
function CompileDynamic(const Src: UnicodeString; var T: PFuncTemplate; var Err: UnicodeString;
  Check: TParsedProgramCheck = nil; ParseOnly: Boolean = False): Boolean;
var Saved, Pr: TLangProfile;
begin
  Saved := ActiveProfile;
  Pr := Saved;
  Pr.FuncDecl := True;
  Pr.NonStrict := True;
  SetActiveProfile(Pr);
  DynFuncAnonymous := True;
  try
    Result := ParseAndCompileChecked(Src, '<Function>', True, T, Err, 0, Check, ParseOnly);
  finally
    DynFuncAnonymous := False;
    SetActiveProfile(Saved);
  end;
end;

{ 20.2.1.1.1 CreateDynamicFunction: Function, GeneratorFunction, AsyncFunction and AsyncGeneratorFunction
  (NativeData 0-3) }
function Function_Ctor(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
const
  Heads: array[0..3] of UnicodeString = ('(function anonymous(', '(function* anonymous(', '(async function anonymous(',
    '(async function* anonymous(');
  CtorNames: array[0..3] of UnicodeString = ('Function', 'GeneratorFunction', 'AsyncFunction',
    'AsyncGeneratorFunction');
var I: Integer; Params, Body, Src, Err: UnicodeString; S: TValue; T: PFuncTemplate; Clo: TValue; Kind: Integer;
  Prof: TGocciaCompileProfiler; Ident, Err2: UnicodeString; Depth, Depth2: Integer; T2: PFuncTemplate;
  ParamsOk: Boolean;
begin
  Kind := NativeData;
  { a restricted profile creates functions from strings only with unsafe-function-constructor; the host audits
    the decision either way }
  if not ProfileFunctionCtor then
  begin
    if not AuditDecision(akFunctionConstructor, False, CtorNames[Kind], 'dynamic code generation is disabled') then
      Exit(False);
    Exit(ThrowError('TypeError', 'Dynamic code generation is disabled. Pass --unsafe-function-constructor to enable the Function constructor'));
  end;
  if not AuditDecision(akFunctionConstructor, True, CtorNames[Kind], 'dynamic code generation is enabled') then
    Exit(False);
  Params := '';
  Body := '';
  for I := 1 to Argc do
  begin
    if not ToStringV(Args[I], S) then Exit(False);
    if I = Argc then Body := StrToUnicode(StrOf(S))
    else
    begin
      { steps 12-13: P is the parameter strings joined with a comma, an empty one included }
      if I > 1 then Params := Params + ',';
      Params := Params + StrToUnicode(StrOf(S));
    end;
  end;
  { the compile profile: the source is a unit of its own (its kind, its parameters length-prefixed, its body: no
    split of the same text between them makes another), and so are its parameters and its body parsed on their
    own: the parameters' parse is the check below, the body's a parse for the profile alone (the whole source
    decides) }
  Prof := TGocciaCompileProfiler.Instance;
  Depth := -1;
  Depth2 := -1;
  if Prof <> nil then
  begin
    Ident := IntToStr(Kind) + ':' + IntToStr(Length(Params)) + ':' + Params + Body;
    Depth := Prof.UnitDepth;
    Prof.BeginUnit('<Function>', Ident);
    Depth2 := Prof.UnitDepth;
  end;
  try
    { ES2026 20.2.1.1.1 CreateDynamicFunction steps 17-18: the parameters parse as FormalParameters on their own,
      before the body: in a function with an empty body, which must then be the whole source and nothing else. A
      comment, template, string or bracket they open, or a parenthesis they close (with a return type after it,
      too), is refused here, where no body text can end it. The parse only validates: the whole source below
      compiles the parameters again. Empty parameter text is FormalParameters as it stands, and is parsed only
      for the compile profile }
    ParamsOk := True;
    if (Params <> '') or (Prof <> nil) then
    begin
      if Prof <> nil then Prof.BeginUnit('<Function:params>', Ident);
      ParamsOk := CompileDynamic(Heads[Kind] + Params + #10') {'#10'})', T, Err, @CheckDynamicParams, True);
      if Prof <> nil then Prof.EndUnitTo(Depth2);
    end;
    if not ParamsOk then Exit(ThrowCompileError('SyntaxError', Err));
    if Prof <> nil then
    begin
      Prof.BeginUnit('<Function:body>', Ident);
      CompileDynamic(Heads[Kind] + #10') {'#10 + Body + #10'})', T2, Err2);
      Prof.EndUnitTo(Depth2);
      Pending := VUndefined;
    end;
    { steps 19-24: the body as a FunctionBody, then the source as the function expression. With the parameters
      known to be FormalParameters, the source is that one function exactly when the body is a FunctionBody; the
      test is on the parse, so no text of either runs when it is not }
    Src := Heads[Kind] + Params + #10') {'#10 + Body + #10'})';
    if not CompileDynamic(Src, T, Err, @CheckDynamicSource) then Exit(ThrowCompileError('SyntaxError', Err));
  finally
    if Prof <> nil then Prof.EndUnitTo(Depth);
  end;
  { the compiled source is that function expression alone: running it makes the function and runs nothing else }
  if not MakeScriptClosure(T, Clo) then Exit(False);
  Result := CallValue(Clo, VUndefined, nil, 0, Res);
  ReleaseScriptCode(T);
end;

function AsyncIter_Self(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
begin
  Res := Args[0];
  Result := True;
end;

procedure InitEval;
var F: TValue;
  function Proto(Parent: TValue; var Slot: TValue): TValue;
  begin
    AddRoot(@Slot);
    Slot := MkPtr(NewPlainObject(Parent, 8));
    Result := Slot;
  end;
  procedure Ctor(const Name: UnicodeString; Kind: Integer; ProtoV: TValue);
  var C: TValue;
  begin
    PushRoot(ProtoV);
    C := NewNativeFunctionData(Function_Ctor, Name, 1, Kind);
    PushRoot(C);
    SetProto(ObjOf(C), RootAt(TempTop - 3));   { [[Prototype]]: %Function% }
    DefineOwn(RootAt(TempTop - 1), AtomPrototype, RootAt(TempTop - 2), 0);
    DefineOwn(RootAt(TempTop - 2), AtomConstructor, RootAt(TempTop - 1), pfConfigurable);
    PopRoots(2);
  end;
  procedure Tag(O: TValue; const T: UnicodeString);
  begin
    DefineOwn(O, SymKey(SymToStringTagW), MkPtr(AtomOf(T)), pfConfigurable);
  end;
begin
  { the round trip (GOCCIA_ARTIFACT_ROUNDTRIP) compiles everything as for a bytecode file }
  SetArtifactCompile(RoundTripOn);
  LazyCompileHook := @LazyCompile;
  PreParseRegExpCheck := RegExpValidateHook;
  F := NewNativeFunction(Function_Ctor, 'Function', 1);
  PushRoot(F);
  DefineOwn(RootAt(TempTop - 1), AtomPrototype, FunctionProto, 0);
  DefineOwn(FunctionProto, AtomConstructor, RootAt(TempTop - 1), pfHidden);
  DefineOwn(GlobalObj, AtomOf('Function'), RootAt(TempTop - 1), pfHidden);
  { 27.3 - 27.7: the function and iterator intrinsics of generators and async code }
  Proto(FunctionProto, GenFunctionProto);
  Proto(FunctionProto, AsyncFunctionProto);
  Proto(FunctionProto, AsyncGenFunctionProto);
  Proto(ObjectProto, AsyncIteratorProto);
  Proto(AsyncIteratorProto, AsyncGeneratorProto);
  Proto(AsyncIteratorProto, AsyncFromSyncIterProto);
  Ctor('GeneratorFunction', 1, GenFunctionProto);
  Ctor('AsyncFunction', 2, AsyncFunctionProto);
  Ctor('AsyncGeneratorFunction', 3, AsyncGenFunctionProto);
  DefineOwn(GenFunctionProto, AtomPrototype, GeneratorProto, pfConfigurable);
  DefineOwn(GeneratorProto, AtomConstructor, GenFunctionProto, pfConfigurable);
  DefineOwn(AsyncGenFunctionProto, AtomPrototype, AsyncGeneratorProto, pfConfigurable);
  DefineOwn(AsyncGeneratorProto, AtomConstructor, AsyncGenFunctionProto, pfConfigurable);
  Tag(GenFunctionProto, 'GeneratorFunction');
  Tag(AsyncFunctionProto, 'AsyncFunction');
  Tag(AsyncGenFunctionProto, 'AsyncGeneratorFunction');
  Tag(AsyncGeneratorProto, 'AsyncGenerator');
  F := NewNativeFunction(AsyncIter_Self, '[Symbol.asyncIterator]', 0);
  DefineOwn(AsyncIteratorProto, SymKey(SymAsyncIterator), F, pfHidden);
  GenFunctionShape := FnShapeFor(GenFunctionProto);
  AsyncFunctionShape := FnShapeFor(AsyncFunctionProto);
  AsyncGenFunctionShape := FnShapeFor(AsyncGenFunctionProto);
  PopRoots(1);
end;

{ the managed threadvars of this unit, released when the thread ends (Goccia.ThreadCleanupRegistry): FPC does not
  finalize a threadvar, and every engine thread leaves its strings, arrays and objects behind otherwise }
procedure GocciaEvalThreadvarCleanup;
begin
  ClearParsedEntryModule;
  ModuleWarningEntry := '';
  ParseErrorName := '';
  ParseErrorSuggestion := '';
  ParseErrorFeature := '';
  EntryWarningMessages := nil;
  EntryWarningSuggestions := nil;
  EntryWarningLines := nil;
  EntryWarningColumns := nil;
  ScriptImportSource := '';
end;

initialization
  {$I Goccia.Eval.ThreadState.inc}
  RegisterThreadvarCleanup(@GocciaEvalThreadvarCleanup);
end.
