unit Goccia.SourcePipeline;

{$I Goccia.inc}

interface

uses
  Classes,
  Generics.Collections,

  Goccia.AST.Node,
  Goccia.JSX.Transformer,
  Goccia.Lexer,
  Goccia.OriginMap,
  Goccia.Parser,
  Goccia.SourceMap,
  Goccia.Token,
  Goccia.UnicodeStringList;

type
  TGocciaPreprocessor = (ppJSX);
  TGocciaPreprocessors = set of TGocciaPreprocessor;

  TGocciaCompatibility = (cfASI, cfVar, cfFunction, cfTraditionalFor,
    cfWhileLoops, cfLooseEquality, cfNonStrictMode, cfArgumentsObject,
    cfLabel, cfForIn, cfAnnexB, cfExperimentalJSModuleSource);
  TGocciaCompatibilityFlags = set of TGocciaCompatibility;

  { The goal symbol an entry's source is parsed and run with (ES2026 §16.1
    Script, §16.2 Module). stDetect leaves it to the source (ADR 0140): a
    top-level import or export declaration or valid top-level await makes
    it a Module; ambiguous await may fall back to Script. A parse settles it; see
    TGocciaSourcePipelineResult.SourceType. }
  TGocciaSourceType = (stScript, stModule, stDetect);

  TGocciaSourcePipelineOptions = record
    Preprocessors: TGocciaPreprocessors;
    Compatibility: TGocciaCompatibilityFlags;
    LabelStatementsEnabled: Boolean;
    ForInLoopsEnabled: Boolean;
    ExperimentalJSModuleSourceEnabled: Boolean;
    WarningUnsupportedFeatures: Boolean;
    SourceType: TGocciaSourceType;
    InheritedStrictMode: Boolean;
    { Opt-in comment trivia. The parser has no use for comments; a tool that
      reads the parse result may. Off by default so an ordinary run does not
      pay for the array. }
    CollectComments: Boolean;
    { Opt-in reading of Istanbul's comment hints, for a run with coverage
      (TGocciaProgram.CoverageHints). Off by default, as the comments are. }
    CollectCoverageHints: Boolean;
    { Opt-in copy of the committed token stream, lexed with the goals the
      parser chose. The provider package crawl reads literal import
      specifiers from it, and `goccia:ast` reports it. With the JSX
      preprocessor on, it also asks the transformer for the JSX tokens the
      lexer never sees. Off by default. }
    CollectTokens: Boolean;
    { Opt-in record of where erased type syntax was, which `goccia:ast`
      reports in its expression view. Off by default. }
    RecordTypeRanges: Boolean;
    { ES2026 12.7 identifiers: a non-ASCII character in an identifier must be
      ID_Start or ID_Continue (TGocciaLexer.StandardIdentifiers). Off by
      default: GocciaScript accepts any non-ASCII character there. }
    StandardIdentifiers: Boolean;
  end;

  { One token of TGocciaSourcePipelineResult.Tokens. Offsets index the text
    the lexer read, which is the preprocessed text when a preprocessor ran.
    The Lexeme of a template without substitutions is the text it stands for,
    as a string's is; the parts of one with substitutions have none. }
  TGocciaSourceToken = record
    TokenType: TGocciaTokenType;
    Lexeme: string;
    StartOffset: Integer;  // 0-based, inclusive
    EndOffset: Integer;    // 0-based, exclusive
    ContainsEscape: Boolean;
  end;

  TGocciaSourceTokenArray = array of TGocciaSourceToken;

  TGocciaSourcePipelineWarning = record
    Message: string;
    Suggestion: string;
    Line: Integer;
    Column: Integer;
    GeneratedLine: Integer;
    GeneratedColumn: Integer;
  end;

  TGocciaSourcePipelineResult = class
  private
    FProgramNode: TGocciaProgram;
    FSourceMap: TGocciaSourceMap;
    FOriginMap: TGocciaOriginMap;
    FGeneratedSourceLines: TStringList;
    FLexTimeNanoseconds: Int64;
    FParseTimeNanoseconds: Int64;
    FParsePassCount: Integer;
    FComments: TGocciaCommentSpanArray;
    FTokens: TGocciaSourceTokenArray;
    FJSXTokens: TGocciaJSXTokenArray;
    FJSXComments: TGocciaCommentSpanArray;
    FSourceType: TGocciaSourceType;
    FModuleDeclarationStart: TGocciaModuleDeclarationStart;
    FTopLevelAwaitExpression: Boolean;
    FTopLevelAwaitStatement: Boolean;
    FWarnings: array of TGocciaSourcePipelineWarning;
    FWarningCount: Integer;

    procedure AddWarning(const AMessage, ASuggestion: string;
      const ALine, AColumn, AGeneratedLine, AGeneratedColumn: Integer);
    function GetWarning(const AIndex: Integer): TGocciaSourcePipelineWarning;
  public
    destructor Destroy; override;

    function TakeProgramNode: TGocciaProgram;
    function TakeSourceMap: TGocciaSourceMap;
    function TakeGeneratedSourceLines: TStringList;

    property ProgramNode: TGocciaProgram read FProgramNode;
    property SourceMap: TGocciaSourceMap read FSourceMap;
    { Which offsets of the generated source are which offsets of the original.
      Assigned exactly when a preprocessor rewrote the text; nil means the two
      are the same string. }
    property OriginMap: TGocciaOriginMap read FOriginMap;
    { The program's first top-level import or export declaration, where its
      parse met it (TGocciaParser.ModuleDeclarationStart) }
    property ModuleDeclarationStart: TGocciaModuleDeclarationStart
      read FModuleDeclarationStart;
    property GeneratedSourceLines: TStringList read FGeneratedSourceLines;
    { Empty unless the run asked for comments. Ordered by start offset. }
    property Comments: TGocciaCommentSpanArray read FComments;
    { Empty unless the run asked for tokens. In source order, EOF last. }
    property Tokens: TGocciaSourceTokenArray read FTokens;
    { Empty unless the run asked for tokens and the JSX preprocessor rewrote
      the text. In source order, and measured in the original text. }
    property JSXTokens: TGocciaJSXTokenArray read FJSXTokens;
    { Empty unless the run asked for comments and the JSX preprocessor
      removed some: the comments between attributes and in containers that
      hold nothing else, which the lexer never sees. In source order, and
      measured in the original text, unlike Comments. }
    property JSXComments: TGocciaCommentSpanArray read FJSXComments;
    { Totals include failed attempts before a successful fallback. }
    property ParsePassCount: Integer read FParsePassCount;
    property LexTimeNanoseconds: Int64 read FLexTimeNanoseconds;
    property ParseTimeNanoseconds: Int64 read FParseTimeNanoseconds;
    { The goal the source was parsed with: the options' SourceType, or for
      stDetect the goal the parse settled on. Never stDetect. }
    property SourceType: TGocciaSourceType read FSourceType;
    property WarningCount: Integer read FWarningCount;
    property Warnings[const AIndex: Integer]: TGocciaSourcePipelineWarning
      read GetWarning;
  end;

  TGocciaSourcePipelineModuleResult = class
  private
    FProgramNode: TGocciaProgram;
    FWarnings: array of TGocciaSourcePipelineWarning;
    FWarningCount: Integer;

    procedure AddWarning(const AWarning: TGocciaSourcePipelineWarning);
    function GetWarning(const AIndex: Integer): TGocciaSourcePipelineWarning;
  public
    destructor Destroy; override;

    function TakeProgramNode: TGocciaProgram;

    property ProgramNode: TGocciaProgram read FProgramNode;
    property WarningCount: Integer read FWarningCount;
    property Warnings[const AIndex: Integer]: TGocciaSourcePipelineWarning
      read GetWarning;
  end;

  TGocciaSourcePipelineOptionsScope = class
  private
    FOptions: TGocciaSourcePipelineOptions;
    FPrevious: TGocciaSourcePipelineOptionsScope;
    FNext: TGocciaSourcePipelineOptionsScope;

    constructor Create(const AOptions: TGocciaSourcePipelineOptions);
  public
    destructor Destroy; override;
  end;

  TGocciaSourcePipeline = class
  public
    class function DefaultOptions: TGocciaSourcePipelineOptions; static;
    class function CurrentOptionsOrDefault: TGocciaSourcePipelineOptions; static;
    class function ActivateOptions(
      const AOptions: TGocciaSourcePipelineOptions): TGocciaSourcePipelineOptionsScope; static;
    class function Parse(const ASource: TStringList; const AFileName: string;
      const AOptions: TGocciaSourcePipelineOptions;
      const ADeclaredPrivateNames: TStrings = nil): TGocciaSourcePipelineResult; static;
    class function ParseModuleSource(const ASource: string;
      const AFileName: string;
      const AOptions: TGocciaSourcePipelineOptions): TGocciaSourcePipelineModuleResult; static;
  end;

const
  COMPATIBILITY_MODE_PREFIX = 'compat-';

  COMPATIBILITY_MODE_ASI = 'asi';
  COMPATIBILITY_MODE_VAR = 'var';
  COMPATIBILITY_MODE_FUNCTION = 'function';
  COMPATIBILITY_MODE_TRADITIONAL_FOR_LOOP = 'traditional-for-loop';
  COMPATIBILITY_MODE_WHILE_LOOPS = 'while-loops';
  COMPATIBILITY_MODE_LOOSE_EQUALITY = 'loose-equality';
  COMPATIBILITY_MODE_NON_STRICT_MODE = 'non-strict-mode';
  COMPATIBILITY_MODE_ARGUMENTS_OBJECT = 'arguments-object';
  COMPATIBILITY_MODE_LABEL = 'label';
  COMPATIBILITY_MODE_FOR_IN_LOOP = 'for-in-loop';
  COMPATIBILITY_MODE_ANNEX_B = 'annex-b';

  { User-facing names for the `--compat-*` language modes (each CLI flag /
    `goccia.json` key without its `compat-` prefix). `cfExperimentalJSModuleSource`
    is a runtime module-loading switch rather than a `--compat-*` mode, so its
    entry is empty. }
  COMPATIBILITY_MODE_NAMES: array[TGocciaCompatibility] of string = (
    COMPATIBILITY_MODE_ASI,
    COMPATIBILITY_MODE_VAR,
    COMPATIBILITY_MODE_FUNCTION,
    COMPATIBILITY_MODE_TRADITIONAL_FOR_LOOP,
    COMPATIBILITY_MODE_WHILE_LOOPS,
    COMPATIBILITY_MODE_LOOSE_EQUALITY,
    COMPATIBILITY_MODE_NON_STRICT_MODE,
    COMPATIBILITY_MODE_ARGUMENTS_OBJECT,
    COMPATIBILITY_MODE_LABEL,
    COMPATIBILITY_MODE_FOR_IN_LOOP,
    COMPATIBILITY_MODE_ANNEX_B,
    ''
  );

function TryParseCompatibilityModeName(const AName: string;
  out AFlag: TGocciaCompatibility): Boolean;

implementation

uses
  SysUtils,

  Goccia.AST.BindingPatterns,
  Goccia.AST.Statements,
  Goccia.Coverage.Hints,
  Goccia.EngineFault,
  Goccia.Error,
  Goccia.Error.Messages,
  Goccia.Error.OffByDefault,
  Goccia.FileExtensions,
  Goccia.NativeLimits,
  Goccia.OrderedStringMap,
  Goccia.Profiler.Compile,
  Goccia.SourceSpan,
  Goccia.TextSemantics,
  Goccia.ThreadState,
  Goccia.TimingUtils;

threadvar
  // Non-owning "active scope" pointer, save/restored around each pipeline run
  // (nil at rest), so it is not a thread-exit leak (object-reference threadvar
  // audit, #892).
  GActiveSourcePipelineOptionsScope: TGocciaSourcePipelineOptionsScope;

function TryParseCompatibilityModeName(const AName: string;
  out AFlag: TGocciaCompatibility): Boolean;
var
  Candidate: TGocciaCompatibility;
begin
  if AName = '' then
    Exit(False);
  for Candidate := Low(TGocciaCompatibility) to High(TGocciaCompatibility) do
    if COMPATIBILITY_MODE_NAMES[Candidate] = AName then
    begin
      AFlag := Candidate;
      Exit(True);
    end;
  Result := False;
end;

function SourceTextToLines(const ASource: string): TStringList;
begin
  Result := CreateFileTextLines(NormalizeNewlinesToLF(ASource));
end;

{ A copy of ASource's lines, made a line at a time so the copy looks at the
  run's limits as it goes (Goccia.NativeLimits CheckCompileLimits): its
  settings are a new list's, as those of the lists copied are. }
function CloneStringList(const ASource: TStrings): TStringList;
var
  I, Steps: Integer;
begin
  Result := TStringList.Create;
  if not Assigned(ASource) then
    Exit;
  try
    Result.Capacity := ASource.Count;
    Steps := COMPILE_LIMIT_STEPS;
    for I := 0 to ASource.Count - 1 do
    begin
      Dec(Steps);
      if Steps <= 0 then
        CheckCompileLimits(Steps);
      Result.AddObject(ASource[I], ASource.Objects[I]);
    end;
  except
    Result.Free;
    raise;
  end;
end;

function ApplyPreprocessors(const ASource, AFileName: string;
  const AOptions: TGocciaSourcePipelineOptions;
  out ASourceMap: TGocciaSourceMap;
  out AOriginMap: TGocciaOriginMap;
  out AJSXTokens: TGocciaJSXTokenArray;
  out AJSXComments: TGocciaCommentSpanArray): string;
var
  JSXResult: TGocciaJSXTransformResult;
begin
  Result := ASource;
  ASourceMap := nil;
  AOriginMap := nil;
  AJSXTokens := nil;
  AJSXComments := nil;

  // '.ts' sources never contain JSX, so '<' stays type syntax there: running
  // the transformer would rewrite a generic arrow function such as
  // `<T>(x: T) => x` into a bogus JSX element before the parser sees it.
  // Every other extension keeps its current behaviour, including JSX in '.js'
  // (transformed, with the non-JSX-extension warning).
  if (ppJSX in AOptions.Preprocessors) and
     not IsJSXExcludedExtension(ExtractFileExt(AFileName)) then
  begin
    JSXResult := TGocciaJSXTransformer.Transform(Result, AFileName,
      DEFAULT_JSX_FACTORY_NAME, DEFAULT_JSX_FRAGMENT_NAME,
      AOptions.CollectTokens,
      AOptions.CollectComments or AOptions.CollectCoverageHints,
      cfASI in AOptions.Compatibility);
    Result := JSXResult.Source;
    ASourceMap := JSXResult.SourceMap;
    AOriginMap := JSXResult.OriginMap;
    AJSXTokens := JSXResult.Tokens;
    AJSXComments := JSXResult.Comments;
  end;
end;

{ The hints among a source's comments. A comment between JSX tags is not in
  the text the lexer read, and is before no code, so only a hint for the whole
  file counts there. }
function CoverageHintsOf(const ALexer: TGocciaLexer; const ASource: string;
  const AJSXComments: TGocciaCommentSpanArray): TGocciaCoverageHints;
var
  I: Integer;
  Kind: TGocciaCoverageHintKind;
begin
  Result := ALexer.TakeCoverageHints;
  for I := 0 to High(AJSXComments) do
    if ReadCoverageHint(ASource, AJSXComments[I], Kind) and
       (Kind = chkFile) then
      Result.IgnoreFile := True;
end;

procedure BuildParserOptionsForSourcePipeline(
  const AOptions: TGocciaSourcePipelineOptions;
  out AParserOptions: TGocciaParserOptions);
begin
  FillChar(AParserOptions, SizeOf(AParserOptions), 0);
  AParserOptions.AutomaticSemicolonInsertion := cfASI in AOptions.Compatibility;
  AParserOptions.VarDeclarationsEnabled := cfVar in AOptions.Compatibility;
  AParserOptions.FunctionDeclarationsEnabled := cfFunction in AOptions.Compatibility;
  AParserOptions.TraditionalForLoopsEnabled := cfTraditionalFor in AOptions.Compatibility;
  AParserOptions.WhileLoopsEnabled := cfWhileLoops in AOptions.Compatibility;
  AParserOptions.LooseEqualityEnabled := cfLooseEquality in AOptions.Compatibility;
  AParserOptions.NonStrictModeEnabled := (cfNonStrictMode in AOptions.Compatibility) and
    (AOptions.SourceType <> stModule);
  AParserOptions.InheritedStrictMode := AOptions.InheritedStrictMode;
  AParserOptions.ModuleSource := AOptions.SourceType = stModule;
  AParserOptions.ImportMetaAllowed := AOptions.SourceType = stModule;
  AParserOptions.LabelStatementsEnabled := AOptions.LabelStatementsEnabled or
    (cfLabel in AOptions.Compatibility);
  AParserOptions.ForInLoopsEnabled := AOptions.ForInLoopsEnabled or
    (cfForIn in AOptions.Compatibility);
  AParserOptions.WarningUnsupportedFeatures := AOptions.WarningUnsupportedFeatures;
  AParserOptions.RecordTypeRanges := AOptions.RecordTypeRanges;
end;

type
  { The names a module's top level declares, each once, in the order the
    module first declares it, so an early error names the same binding the
    source order would. A hash map rather than a list: each check is one
    lookup, so the module's early errors cost time linear in its
    declarations instead of quadratic. }
  TModuleDeclaredNames = TOrderedStringMap<Boolean>;

  { The import declaration that binds each imported name, for the early error
    that reports a later conflict at the name; its position is found only
    when that error is raised (#2769). }
  TModuleImportBindingSites = TOrderedStringMap<TGocciaImportDeclaration>;

procedure AddNameOnce(const ANames: TModuleDeclaredNames;
  const AName: string);
begin
  if AName <> '' then
    ANames.Add(AName, True);
end;

procedure CollectTopLevelModuleDeclarationNames(const AStmt: TGocciaStatement;
  const AVarNames, ALexicalNames: TModuleDeclaredNames);
var
  I, J: Integer;
  Names: TUnicodeStringList;
  VarDecl: TGocciaVariableDeclaration;
begin
  if AStmt is TGocciaVariableDeclaration then
  begin
    VarDecl := TGocciaVariableDeclaration(AStmt);
    for I := 0 to High(VarDecl.Variables) do
    begin
      Names := TUnicodeStringList.Create;
      try
        CollectVariableInfoBindingNames(VarDecl.Variables[I], Names, True);
        for J := 0 to Names.Count - 1 do
          if VarDecl.IsVar then
            AddNameOnce(AVarNames, Names[J])
          else
            AddNameOnce(ALexicalNames, Names[J]);
      finally
        Names.Free;
      end;
    end;
    Exit;
  end;

  if AStmt is TGocciaExportVariableDeclaration then
  begin
    CollectTopLevelModuleDeclarationNames(
      TGocciaExportVariableDeclaration(AStmt).Declaration, AVarNames,
      ALexicalNames);
    Exit;
  end;

  if AStmt is TGocciaFunctionDeclaration then
    AddNameOnce(ALexicalNames, TGocciaFunctionDeclaration(AStmt).Name)
  else if AStmt is TGocciaExportFunctionDeclaration then
    AddNameOnce(ALexicalNames,
      TGocciaExportFunctionDeclaration(AStmt).Declaration.Name)
  else if AStmt is TGocciaClassDeclaration then
    AddNameOnce(ALexicalNames,
      TGocciaClassDeclaration(AStmt).ClassDefinition.Name)
  else if AStmt is TGocciaExportClassDeclaration then
    AddNameOnce(ALexicalNames,
      TGocciaExportClassDeclaration(AStmt).Declaration.ClassDefinition.Name)
  else if AStmt is TGocciaEnumDeclaration then
    AddNameOnce(ALexicalNames, TGocciaEnumDeclaration(AStmt).Name)
  else if AStmt is TGocciaExportEnumDeclaration then
    AddNameOnce(ALexicalNames,
      TGocciaExportEnumDeclaration(AStmt).Declaration.Name)
  else if (AStmt is TGocciaNamespaceDeclaration) and
          TGocciaNamespaceDeclaration(AStmt).IsInstantiated then
    AddNameOnce(ALexicalNames, TGocciaNamespaceDeclaration(AStmt).Name)
  else if (AStmt is TGocciaExportNamespaceDeclaration) and
          TGocciaExportNamespaceDeclaration(AStmt).Declaration.IsInstantiated then
    AddNameOnce(ALexicalNames,
      TGocciaExportNamespaceDeclaration(AStmt).Declaration.Name)
  else if AStmt is TGocciaExportDefaultDeclaration then
    if TGocciaExportDefaultDeclaration(AStmt).LocalName <>
       GOCCIA_DEFAULT_EXPORT_BINDING then
      AddNameOnce(ALexicalNames,
        TGocciaExportDefaultDeclaration(AStmt).LocalName);
end;

procedure RaiseModuleRedeclaration(const AName, AFileName: string;
  const ASourceLines: TStringList; const ALine: Integer = 0;
  const AColumn: Integer = 0);
begin
  raise TGocciaSyntaxError.Create(
    Format(SErrorIdentifierAlreadyDeclared, [AName]),
    ALine, AColumn, AFileName, ASourceLines);
end;

{ ES2026 §16.2.1.1 Static Semantics: Early Errors, Module: the
  LexicallyDeclaredNames of a module, which include the BoundNames of its
  import declarations (§8.2.4), have no duplicate, and none of them is also
  a VarDeclaredName. }
procedure ValidateModuleEarlyErrors(const AProgram: TGocciaProgram;
  const AFileName: string; const ASourceLines: TStringList);
var
  I: Integer;
  ImportDecl: TGocciaImportDeclaration;
  ImportedNames: TModuleImportBindingSites;
  ImportedPair: TModuleImportBindingSites.TKeyValuePair;
  ImportPair: TStringStringMap.TKeyValuePair;
  LexicalNames: TModuleDeclaredNames;
  Stmt: TGocciaStatement;
  VarPair: TModuleDeclaredNames.TKeyValuePair;
  VarNames: TModuleDeclaredNames;
  Steps: Integer;

  { raises AName's redeclaration at the AOccurrence-th (from 1) place where
    ADecl binds it (#2769), or at ADecl when that place is not recorded }
  procedure RaiseImportRedeclaration(const ADecl: TGocciaImportDeclaration;
    const AName: string; const AOccurrence: Integer = 1);
  var
    Line, Column: Integer;
  begin
    Line := ADecl.Line;
    Column := ADecl.Column;
    ADecl.Span.MovePositionToOffset(ADecl.SpecifierOffset(AName, AOccurrence),
      Line, Column);
    RaiseModuleRedeclaration(AName, AFileName, ASourceLines, Line, Column);
  end;

  procedure AddImportedName(const AName: string);
  begin
    if AName = '' then
      Exit;
    if ImportedNames.ContainsKey(AName) then
      RaiseImportRedeclaration(ImportDecl, AName);
    ImportedNames.Add(AName, ImportDecl);
  end;

begin
  if not Assigned(AProgram) then
    Exit;

  VarNames := TModuleDeclaredNames.Create;
  LexicalNames := TModuleDeclaredNames.Create;
  ImportedNames := TModuleImportBindingSites.Create;
  try
    Steps := COMPILE_LIMIT_STEPS;
    for I := 0 to AProgram.Body.Count - 1 do
    begin
      Dec(Steps);
      if Steps <= 0 then
        CheckCompileLimits(Steps);
      Stmt := AProgram.Body[I];
      if Stmt is TGocciaImportDeclaration then
      begin
        ImportDecl := TGocciaImportDeclaration(Stmt);
        if ImportDecl.DuplicateBinding <> '' then
          RaiseImportRedeclaration(ImportDecl, ImportDecl.DuplicateBinding, 2);
        AddImportedName(ImportDecl.NamespaceName);
        for ImportPair in ImportDecl.Imports do
          AddImportedName(ImportPair.Key);
      end
      else
        CollectTopLevelModuleDeclarationNames(Stmt, VarNames, LexicalNames);
    end;

    for VarPair in VarNames do
    begin
      Dec(Steps);
      if Steps <= 0 then
        CheckCompileLimits(Steps);
      if LexicalNames.ContainsKey(VarPair.Key) then
        RaiseModuleRedeclaration(VarPair.Key, AFileName, ASourceLines);
    end;
    for ImportedPair in ImportedNames do
      if LexicalNames.ContainsKey(ImportedPair.Key) or
         VarNames.ContainsKey(ImportedPair.Key) then
        RaiseImportRedeclaration(ImportedPair.Value, ImportedPair.Key);
  finally
    ImportedNames.Free;
    LexicalNames.Free;
    VarNames.Free;
  end;
end;

{ TGocciaSourcePipelineOptionsScope }

constructor TGocciaSourcePipelineOptionsScope.Create(
  const AOptions: TGocciaSourcePipelineOptions);
begin
  inherited Create;
  FOptions := AOptions;
  FPrevious := GActiveSourcePipelineOptionsScope;
  if Assigned(FPrevious) then
    FPrevious.FNext := Self;
  GActiveSourcePipelineOptionsScope := Self;
end;

destructor TGocciaSourcePipelineOptionsScope.Destroy;
begin
  if GActiveSourcePipelineOptionsScope = Self then
    GActiveSourcePipelineOptionsScope := FPrevious;
  if Assigned(FPrevious) then
    FPrevious.FNext := FNext;
  if Assigned(FNext) then
    FNext.FPrevious := FPrevious;
  inherited Destroy;
end;

{ TGocciaSourcePipelineResult }

destructor TGocciaSourcePipelineResult.Destroy;
begin
  FProgramNode.Free;
  FSourceMap.Free;
  FOriginMap.Free;
  FGeneratedSourceLines.Free;
  inherited;
end;

procedure TGocciaSourcePipelineResult.AddWarning(const AMessage,
  ASuggestion: string; const ALine, AColumn, AGeneratedLine,
  AGeneratedColumn: Integer);
begin
  Inc(FWarningCount);
  SetLength(FWarnings, FWarningCount);
  FWarnings[FWarningCount - 1].Message := AMessage;
  FWarnings[FWarningCount - 1].Suggestion := ASuggestion;
  FWarnings[FWarningCount - 1].Line := ALine;
  FWarnings[FWarningCount - 1].Column := AColumn;
  FWarnings[FWarningCount - 1].GeneratedLine := AGeneratedLine;
  FWarnings[FWarningCount - 1].GeneratedColumn := AGeneratedColumn;
end;

function TGocciaSourcePipelineResult.GetWarning(
  const AIndex: Integer): TGocciaSourcePipelineWarning;
begin
  if (AIndex < 0) or (AIndex >= FWarningCount) then
    raise ERangeError.CreateFmt('Source pipeline warning index out of range: %d',
      [AIndex]);
  Result := FWarnings[AIndex];
end;

function TGocciaSourcePipelineResult.TakeProgramNode: TGocciaProgram;
begin
  Result := FProgramNode;
  FProgramNode := nil;
end;

function TGocciaSourcePipelineResult.TakeSourceMap: TGocciaSourceMap;
begin
  Result := FSourceMap;
  FSourceMap := nil;
end;

function TGocciaSourcePipelineResult.TakeGeneratedSourceLines: TStringList;
begin
  Result := FGeneratedSourceLines;
  FGeneratedSourceLines := nil;
end;

{ TGocciaSourcePipelineModuleResult }

destructor TGocciaSourcePipelineModuleResult.Destroy;
begin
  FProgramNode.Free;
  inherited;
end;

procedure TGocciaSourcePipelineModuleResult.AddWarning(
  const AWarning: TGocciaSourcePipelineWarning);
begin
  Inc(FWarningCount);
  SetLength(FWarnings, FWarningCount);
  FWarnings[FWarningCount - 1] := AWarning;
end;

function TGocciaSourcePipelineModuleResult.GetWarning(
  const AIndex: Integer): TGocciaSourcePipelineWarning;
begin
  if (AIndex < 0) or (AIndex >= FWarningCount) then
    raise ERangeError.CreateFmt('Source pipeline module warning index out of range: %d',
      [AIndex]);
  Result := FWarnings[AIndex];
end;

function TGocciaSourcePipelineModuleResult.TakeProgramNode: TGocciaProgram;
begin
  Result := FProgramNode;
  FProgramNode := nil;
end;

{ TGocciaSourcePipeline }

class function TGocciaSourcePipeline.DefaultOptions: TGocciaSourcePipelineOptions;
begin
  Result.Preprocessors := [];
  Result.Compatibility := [];
  Result.LabelStatementsEnabled := False;
  Result.ForInLoopsEnabled := False;
  Result.ExperimentalJSModuleSourceEnabled := False;
  Result.WarningUnsupportedFeatures := False;
  Result.SourceType := stScript;
  Result.InheritedStrictMode := False;
  Result.CollectComments := False;
  Result.CollectCoverageHints := False;
  Result.CollectTokens := False;
  Result.RecordTypeRanges := False;
  Result.StandardIdentifiers := False;
end;

class function TGocciaSourcePipeline.CurrentOptionsOrDefault: TGocciaSourcePipelineOptions;
begin
  if Assigned(GActiveSourcePipelineOptionsScope) then
    Result := GActiveSourcePipelineOptionsScope.FOptions
  else
    Result := DefaultOptions;
end;

class function TGocciaSourcePipeline.ActivateOptions(
  const AOptions: TGocciaSourcePipelineOptions): TGocciaSourcePipelineOptionsScope;
begin
  Result := TGocciaSourcePipelineOptionsScope.Create(AOptions);
end;

{ One parse of ASource with the goal AOptions names. For stDetect the parser
  settles the goal (ADR 0140), and the result records it. AParseAsModule
  reports a detected Module whose parse is not usable as one:
  --compat-non-strict-mode parsed it as sloppy Script code, and a Module is
  strict throughout; or compat-annex-b read an HTML-like comment, which a
  Module does not have (ES2026 B.1.1, ADR 0222). AHTMLCommentRead reports,
  even for a parse that failed, whether the lexer had read an HTML-like
  comment by then. }
function ParseSourceWithGoal(const ASource: TStringList;
  const AFileName: string;
  const AOptions: TGocciaSourcePipelineOptions;
  const ADeclaredPrivateNames: TStrings;
  var ALexTime, AParseTime: Int64;
  var AParsePassCount: Integer;
  out AParseAsModule, AAmbiguousAwait, AHTMLCommentRead: Boolean;
  const AScriptAwaitFallback: Boolean = False): TGocciaSourcePipelineResult;
var
  SourceText, OriginalSourceText: string;
  Lexer: TGocciaLexer;
  Parser: TGocciaParser;
  ParserOptions: TGocciaParserOptions;
  ParserWarning: TGocciaParserWarning;
  NextTemplate: Integer;
  PreprocessorSourceMap: TGocciaSourceMap;
  PreprocessorOriginMap: TGocciaOriginMap;
  PreprocessorJSXTokens: TGocciaJSXTokenArray;
  PreprocessorJSXComments: TGocciaCommentSpanArray;
  StartTime, ParseStart, ParseEnd, ParsePhaseTime: Int64;
  OrigLine, OrigCol, I, Steps: Integer;
  CompileProfiler: TGocciaCompileProfiler;
begin
  AParseAsModule := False;
  Steps := COMPILE_LIMIT_STEPS;
  AAmbiguousAwait := False;
  AHTMLCommentRead := False;
  Result := TGocciaSourcePipelineResult.Create;
  try
    StartTime := GetNanoseconds;
    if Assigned(ASource) then
      SourceText := StringListToSourceText(ASource)
    else
      SourceText := '';
    OriginalSourceText := SourceText;

    try
      SourceText := ApplyPreprocessors(SourceText, AFileName, AOptions,
        PreprocessorSourceMap, PreprocessorOriginMap, PreprocessorJSXTokens,
        PreprocessorJSXComments);
    except
      on E: TGocciaError do
      begin
        // A preprocessor error is already positioned in the original source —
        // no source map exists yet — so only the source context is missing for
        // the caret display the parser errors below get for free.
        E.TranslatePosition(E.Line, E.Column, ASource);
        raise;
      end;
    end;
    Result.FSourceMap := PreprocessorSourceMap;
    Result.FOriginMap := PreprocessorOriginMap;
    Result.FJSXTokens := PreprocessorJSXTokens;
    Result.FJSXComments := PreprocessorJSXComments;
    if Assigned(Result.FSourceMap) then
    begin
      Result.FSourceMap.SetSourceContent(0, OriginalSourceText);
      if not IsJSXNativeExtension(ExtractFileExt(AFileName)) then
        Result.AddWarning(
          'JSX syntax found in source with a non-JSX extension',
          'Use a .jsx or .tsx extension for JSX source',
          1, 1, 1, 1);
    end;

    try
      // the line table is as long as the source: it looks at the run's limits
      // as it is built
      Lexer := TGocciaLexer.Create(SourceText, AFileName,
        TGocciaSourceCoordinates.Create(SourceText, @CheckCompileLimitsNow));
      Lexer.MeasureScanTime := True;
      Lexer.CollectComments := AOptions.CollectComments or
        AOptions.CollectCoverageHints;
      Lexer.StandardIdentifiers := AOptions.StandardIdentifiers;
      // ES2026 B.1.1: Script code only, and only under compat-annex-b. A
      // detected entry is read as a Script until its goal is known.
      Lexer.HTMLComments := (cfAnnexB in AOptions.Compatibility) and
        (AOptions.SourceType <> stModule);
      try
        Parser := TGocciaParser.CreateFromLexer(Lexer, AFileName,
          Lexer.SourceLines);
        Parser.PreprocessorOriginMap := PreprocessorOriginMap;
        BuildParserOptionsForSourcePipeline(AOptions, ParserOptions);
        ParserOptions.DetectModuleGoal := AOptions.SourceType = stDetect;
        ParserOptions.ScriptAwaitFallback := AScriptAwaitFallback;
        Parser.ApplyOptions(ParserOptions);
        try
          CompileProfiler := TGocciaCompileProfiler.Instance;
          if Assigned(CompileProfiler) and Assigned(Result.FSourceMap) then
            CompileProfiler.PushSourceMap(AFileName, Result.FSourceMap);
          try
            Inc(AParsePassCount);
            ParseStart := GetNanoseconds;
            if Assigned(ADeclaredPrivateNames) then
              Result.FProgramNode :=
                Parser.ParseWithPrivateNames(ADeclaredPrivateNames)
            else
              Result.FProgramNode := Parser.Parse;
            Result.FSourceType := AOptions.SourceType;
            Result.FModuleDeclarationStart := Parser.ModuleDeclarationStart;
            Result.FTopLevelAwaitExpression := Parser.TopLevelAwaitExpression;
            Result.FTopLevelAwaitStatement := Parser.TopLevelAwaitStatement;
            if AOptions.SourceType = stDetect then
            begin
              if Parser.ModuleSyntaxDetected then
                Result.FSourceType := stModule
              else
                Result.FSourceType := stScript;
              AParseAsModule := (Result.FSourceType = stModule) and
                (ParserOptions.NonStrictModeEnabled or Lexer.HTMLCommentRead);
            end;
            // ES2027 §16.1.1 / §8.6.6: ScriptBody must not ContainsUsing.
            // Wait for source-goal detection: a later export makes this a module.
            if Result.FSourceType = stScript then
              for I := 0 to Result.FProgramNode.Body.Count - 1 do
              begin
                Dec(Steps);
                if Steps <= 0 then
                  CheckCompileLimits(Steps);
                if Result.FProgramNode.Body[I] is TGocciaUsingDeclaration then
                  raise TGocciaSyntaxError.Create(
                    'Using declarations are not allowed at the top level of a script',
                    Result.FProgramNode.Body[I].Line,
                    Result.FProgramNode.Body[I].Column, AFileName,
                    Lexer.SourceLines);
              end;
            if (Result.FSourceType = stModule) and not AParseAsModule then
              ValidateModuleEarlyErrors(Result.FProgramNode, AFileName,
                Lexer.SourceLines);
          finally
            if Assigned(CompileProfiler) and Assigned(Result.FSourceMap) then
              CompileProfiler.PopSourceMap;
            // Capture even a failed parse, while the lexer still owns its scan time.
            ParseEnd := GetNanoseconds;
            Inc(ALexTime, (ParseStart - StartTime) + Lexer.ScanTimeNanoseconds);
            ParsePhaseTime := ParseEnd - ParseStart;
            if ParsePhaseTime > Lexer.ScanTimeNanoseconds then
              Inc(AParseTime, ParsePhaseTime - Lexer.ScanTimeNanoseconds);
          end;
          Result.FGeneratedSourceLines := CloneStringList(Lexer.SourceLines);
          if AOptions.CollectComments then
            Result.FComments := Lexer.TakeComments;
          if AOptions.CollectCoverageHints then
            Result.FProgramNode.CoverageHints := CoverageHintsOf(Lexer,
              OriginalSourceText, PreprocessorJSXComments);
          if AOptions.CollectTokens then
          begin
            SetLength(Result.FTokens, Lexer.Tokens.Count);
            NextTemplate := 0;
            for I := 0 to Lexer.Tokens.Count - 1 do
            begin
              Result.FTokens[I].TokenType := Lexer.Tokens[I].TokenType;
              if Lexer.Tokens[I].TokenType = gttTemplate then
                Result.FTokens[I].Lexeme := Lexer.Tokens.TemplateValueInOrder(
                  Lexer.Tokens[I], NextTemplate).Cooked
              else
                Result.FTokens[I].Lexeme := Lexer.Tokens[I].Lexeme;
              Result.FTokens[I].StartOffset :=
                Lexer.Tokens[I].Span.StartOffset;
              Result.FTokens[I].EndOffset := Lexer.Tokens[I].Span.EndOffset;
              Result.FTokens[I].ContainsEscape :=
                Lexer.Tokens[I].ContainsEscape;
            end;
          end;

          for I := 0 to Parser.WarningCount - 1 do
          begin
            ParserWarning := Parser.GetWarning(I);
            OrigLine := ParserWarning.Line;
            OrigCol := ParserWarning.Column;
            if Assigned(Result.FSourceMap) then
              Result.FSourceMap.Translate(ParserWarning.Line,
                ParserWarning.Column, OrigLine, OrigCol);
            Result.AddWarning(ParserWarning.Message, ParserWarning.Suggestion,
              OrigLine, OrigCol, ParserWarning.Line, ParserWarning.Column);
          end;
        finally
          AAmbiguousAwait := Parser.AmbiguousTopLevelAwait;
          AHTMLCommentRead := Lexer.HTMLCommentRead;
          Parser.Free;
        end;
      finally
        Lexer.Free;
      end;
    except
      on E: TGocciaError do
      begin
        if Assigned(Result.FSourceMap) and
           Result.FSourceMap.Translate(E.Line, E.Column, OrigLine, OrigCol) then
          E.TranslatePosition(OrigLine, OrigCol, ASource);
        raise;
      end;
    end;
    Result.FLexTimeNanoseconds := ALexTime;
    Result.FParseTimeNanoseconds := AParseTime;
    Result.FParsePassCount := AParsePassCount;
  except
    Result.Free;
    raise;
  end;
end;

{ A detected entry whose Script reading failed after reading an HTML-like
  comment under compat-annex-b, read again as a Module, which has no such
  comments (ES2026 B.1.1, §16.2.1.7.1 ParseModule; ADR 0227): `a <!--b` is
  `a < !--b` there, and a line-leading `-->` is `-- >`. The Module reading
  counts only when it parses and has what makes a detected entry a Module
  (ADR 0140): an import or export declaration, a top-level await expression,
  a top-level for await statement, or a top-level await using declaration or
  for (await using … of …) head (ADR 0230). Otherwise nil, and the Script
  reading's error stands. }
function ParseModuleReadingAfterHTMLComment(const ASource: TStringList;
  const AFileName: string;
  const AOptions: TGocciaSourcePipelineOptions;
  const ADeclaredPrivateNames: TStrings;
  var ALexTime, AParseTime: Int64;
  var AParsePassCount: Integer): TGocciaSourcePipelineResult;
var
  ModuleOptions: TGocciaSourcePipelineOptions;
  ParseAsModule, AmbiguousAwait, HTMLCommentRead: Boolean;
begin
  ModuleOptions := AOptions;
  ModuleOptions.SourceType := stModule;
  try
    Result := ParseSourceWithGoal(ASource, AFileName, ModuleOptions,
      ADeclaredPrivateNames, ALexTime, AParseTime, AParsePassCount,
      ParseAsModule, AmbiguousAwait, HTMLCommentRead);
  except
    on ModuleError: TGocciaSyntaxError do
      Exit(nil);
  end;
  if not Result.FModuleDeclarationStart.Found and
     not Result.FTopLevelAwaitExpression and
     not Result.FTopLevelAwaitStatement then
    FreeAndNil(Result);
end;

{ The readings of a source: its own, and those a detected goal needs. }
function ParseReadings(const ASource: TStringList;
  const AFileName: string;
  const AOptions: TGocciaSourcePipelineOptions;
  const ADeclaredPrivateNames: TStrings): TGocciaSourcePipelineResult;
var
  ModuleOptions: TGocciaSourcePipelineOptions;
  ParseAsModule, AmbiguousAwait, RetryAmbiguousAwait: Boolean;
  HTMLCommentRead, RetryHTMLCommentRead: Boolean;
  LexTime, ParseTime: Int64;
  ParsePassCount: Integer;
begin
  LexTime := 0;
  ParseTime := 0;
  ParsePassCount := 0;
  try
    Result := ParseSourceWithGoal(ASource, AFileName, AOptions,
      ADeclaredPrivateNames, LexTime, ParseTime, ParsePassCount,
      ParseAsModule, AmbiguousAwait, HTMLCommentRead);
  except
    on E: TGocciaSyntaxError do
    begin
      if AOptions.SourceType <> stDetect then
        raise;
      Result := nil;
      RetryHTMLCommentRead := False;
      // Only the ambiguous top-level await reading permits a Script retry.
      if AmbiguousAwait then
        try
          Result := ParseSourceWithGoal(ASource, AFileName, AOptions,
            ADeclaredPrivateNames, LexTime, ParseTime, ParsePassCount,
            ParseAsModule, RetryAmbiguousAwait, RetryHTMLCommentRead, True);
        except
          on ScriptError: TGocciaSyntaxError do
            Result := nil;
        end;
      // A Script reading that failed after an HTML-like comment gets a Module
      // reading without them (ADR 0227).
      if not Assigned(Result) and (HTMLCommentRead or RetryHTMLCommentRead) then
        Result := ParseModuleReadingAfterHTMLComment(ASource, AFileName,
          AOptions, ADeclaredPrivateNames, LexTime, ParseTime, ParsePassCount);
      // When every reading fails, the first diagnostic stands.
      if not Assigned(Result) then
        raise;
      Exit;
    end;
  end;
  if not ParseAsModule then
    Exit;
  { A detected Module under --compat-non-strict-mode needs a strict parse, and
    one whose parse read an HTML-like comment under compat-annex-b a parse
    without them. Only ambiguous await may fall back to Script if that Module
    parse fails. }
  FreeAndNil(Result);
  ModuleOptions := AOptions;
  ModuleOptions.SourceType := stModule;
  try
    Result := ParseSourceWithGoal(ASource, AFileName, ModuleOptions,
      ADeclaredPrivateNames, LexTime, ParseTime, ParsePassCount,
      ParseAsModule, RetryAmbiguousAwait, RetryHTMLCommentRead);
  except
    on E: TGocciaSyntaxError do
    begin
      if (AOptions.SourceType <> stDetect) or not AmbiguousAwait then
        raise;
      // The Module diagnostic wins if Script also fails.
      try
        Result := ParseSourceWithGoal(ASource, AFileName, AOptions,
          ADeclaredPrivateNames, LexTime, ParseTime, ParsePassCount,
          ParseAsModule, RetryAmbiguousAwait, RetryHTMLCommentRead, True);
      except
        on ScriptError: TGocciaSyntaxError do
          Result := nil;
      end;
      if not Assigned(Result) then
        raise;
    end;
  end;
end;

{ Whether a line break is what comes before the token at ALine and AColumn, or
  before the one word in front of it on its line, as in `type A` for a token
  A. A block comment that ends on the line and starts on an earlier one holds
  the line break. }
function FollowsLineBreak(const ASource: TStringList;
  const ALine, AColumn: Integer): Boolean;
var
  Before: string;
  At, CommentEnd: Integer;

  procedure SkipWhitespaceAndComments;
  begin
    while At <= Length(Before) do
      if IsECMAScriptWhitespaceCodePoint(Ord(Before[At])) then
        Inc(At)
      else if (Before[At] = '/') and (At < Length(Before)) and
         (Before[At + 1] = '*') then
      begin
        CommentEnd := Pos('*/', Before, At + 2);
        if CommentEnd = 0 then
          Exit;
        At := CommentEnd + 2;
      end
      else
        Exit;
  end;

begin
  if (ALine <= 1) or (ALine > ASource.Count) then
    Exit(False);
  Before := Copy(SourceLineText(ASource, ALine - 1), 1, AColumn - 1);
  At := 1;
  CommentEnd := Pos('*/', Before);
  if (CommentEnd > 0) and (Pos('/*', Copy(Before, 1, CommentEnd)) = 0) then
    At := CommentEnd + 2;
  SkipWhitespaceAndComments;
  while (At <= Length(Before)) and CharInSet(Before[At], ['a'..'z']) do
    Inc(At);
  SkipWhitespaceAndComments;
  Result := At > Length(Before);
end;

{ A form that is off by default names its switch where the parser meets it. Two
  switches change how other source is read instead, so that the error is about
  what the parser found in place of what they allow: a `;` that a line break
  stands for, and what only non-strict code may do. The source is then read
  again with such a switch on, and the error names the switch when that helps
  (ADR 0442). Only a source that is refused is read again. }
procedure NameSwitchThatHelps(const AError: TGocciaSyntaxError;
  const ASource: TStringList; const AFileName: string;
  const AOptions: TGocciaSourcePipelineOptions;
  const ADeclaredPrivateNames: TStrings);
type
  { How a reading ends: past the refused token, before it, or with the error it
    had. Past it the source parses, or its first error is further on. An error
    that a second switch settles counts too, wherever it is: a `with` is only
    reported once the whole source is read. So does another error at the same
    token once strict mode is off: `010` is refused at the token after it. A
    reading that fails in another way, such as for want of memory, settles
    nothing: the source keeps its error. }
  TReadingEnd = (reParses, rePast, reBefore, reSame);
const
  EVERY_SWITCH_BUT_ANNEX_B = [cfASI..cfForIn];

  function ReadWith(const ASwitches: TGocciaCompatibilityFlags): TReadingEnd;
  var
    Options: TGocciaSourcePipelineOptions;
  begin
    Options := AOptions;
    Options.Compatibility := Options.Compatibility + ASwitches;
    try
      try
        ParseReadings(ASource, AFileName, Options, ADeclaredPrivateNames).Free;
      except
        on E: TGocciaSyntaxError do
        begin
          { what comes after a `;` can need another switch in its turn }
          if ASwitches = [cfASI] then
            NameSwitchThatHelps(E, ASource, AFileName, Options,
              ADeclaredPrivateNames);
          raise;
        end;
      end;
      Result := reParses;
    except
      on E: TGocciaSyntaxError do
        if (E.Line = AError.Line) and (E.Column = AError.Column) then
        begin
          if (E.Message <> AError.Message) and
             ((E.Feature <> '') or (cfNonStrictMode in ASwitches)) then
            Result := rePast
          else
            Result := reSame;
        end
        else if (E.Feature <> '') or (E.Line > AError.Line) or
           (E.Line = AError.Line) and (E.Column > AError.Column) then
          Result := rePast
        else
          Result := reBefore;
      on E: Exception do
      begin
        { a run that its limits stop has no error but theirs }
        if IsEngineFault(E) or (E is ECompileStopped) then
          raise;
        Result := reSame;
      end;
    end;
  end;

begin
  if (AError.Feature <> '') or not Assigned(ASource) then
    Exit;
  if not (cfASI in AOptions.Compatibility) and
     FollowsLineBreak(ASource, AError.Line, AError.Column) and
     (ReadWith([cfASI]) in [reParses, rePast]) then
  begin
    if Pos('";"', AError.Message) = 0 then
      AError.Message := 'Expected ";" before this line';
    AError.Message := AError.Message +
      OFF_BY_DEFAULT[obdAutomaticSemicolon].Message;
    AError.Suggestion := OffByDefaultSuggestion(obdAutomaticSemicolon);
    AError.Feature := OFF_BY_DEFAULT[obdAutomaticSemicolon].Switch;
    Exit;
  end;
  { With every switch on the whole source has to parse: only then is it known to
    be a script, since one `import` or `export` further on makes it strict. }
  if not (cfNonStrictMode in AOptions.Compatibility) and
     (AOptions.SourceType <> stModule) and
     (ReadWith(EVERY_SWITCH_BUT_ANNEX_B) = reParses) and
     (ReadWith([cfNonStrictMode]) <> reSame) then
  begin
    if AError.Suggestion <> '' then
      AError.Suggestion := AError.Suggestion + '. ';
    AError.Suggestion := AError.Suggestion +
      OFF_BY_DEFAULT[obdNonStrictCode].Instead;
    AError.Feature := OFF_BY_DEFAULT[obdNonStrictCode].Switch;
  end;
end;

class function TGocciaSourcePipeline.Parse(const ASource: TStringList;
  const AFileName: string;
  const AOptions: TGocciaSourcePipelineOptions;
  const ADeclaredPrivateNames: TStrings): TGocciaSourcePipelineResult;
begin
  try
    Result := ParseReadings(ASource, AFileName, AOptions,
      ADeclaredPrivateNames);
  except
    on E: TGocciaSyntaxError do
    begin
      NameSwitchThatHelps(E, ASource, AFileName, AOptions,
        ADeclaredPrivateNames);
      raise;
    end;
  end;
end;

class function TGocciaSourcePipeline.ParseModuleSource(const ASource: string;
  const AFileName: string;
  const AOptions: TGocciaSourcePipelineOptions): TGocciaSourcePipelineModuleResult;
var
  ModuleOptions: TGocciaSourcePipelineOptions;
  PipelineResult: TGocciaSourcePipelineResult;
  SourceLines: TStringList;
  I: Integer;
begin
  ModuleOptions := AOptions;
  ModuleOptions.SourceType := stModule;
  SourceLines := SourceTextToLines(ASource);
  try
    PipelineResult := Parse(SourceLines, AFileName, ModuleOptions);
    try
      Result := TGocciaSourcePipelineModuleResult.Create;
      try
        Result.FProgramNode := PipelineResult.TakeProgramNode;
        for I := 0 to PipelineResult.WarningCount - 1 do
          Result.AddWarning(PipelineResult.Warnings[I]);
      except
        Result.Free;
        raise;
      end;
    finally
      PipelineResult.Free;
    end;
  finally
    SourceLines.Free;
  end;
end;

initialization
  {$I Goccia.SourcePipeline.ThreadState.inc}

end.
