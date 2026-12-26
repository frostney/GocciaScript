unit Goccia.Parser;

{$I Goccia.inc}

interface

uses
  Classes,
  Generics.Collections,

  Goccia.AST.Expressions,
  Goccia.AST.Node,
  Goccia.AST.Statements,
  Goccia.BigInteger,
  Goccia.HashMap,
  Goccia.Lexer,
  Goccia.Modules.Phases,
  Goccia.NestingLimit,
  Goccia.OrderedStringMap,
  Goccia.OriginMap,
  Goccia.Parser.TypeGrammar,
  Goccia.Parser.TypeRanges,
  Goccia.Profiler.Compile,
  Goccia.SourceSpan,
  Goccia.Token,
  Goccia.UnicodeStringList;

type
  // A level of nesting open in the parser; see TGocciaParser.LeaveNesting.
  TGocciaNestingFrame = record
    Links: Integer;
    ChildHeight: Integer;
  end;

  TGocciaParserWarning = record
    Message: string;
    Suggestion: string;
    Line: Integer;
    Column: Integer;
  end;

  TGocciaParserOptions = record
    AutomaticSemicolonInsertion: Boolean;
    VarDeclarationsEnabled: Boolean;
    FunctionDeclarationsEnabled: Boolean;
    TraditionalForLoopsEnabled: Boolean;
    WhileLoopsEnabled: Boolean;
    LooseEqualityEnabled: Boolean;
    NonStrictModeEnabled: Boolean;
    InheritedStrictMode: Boolean;
    ModuleSource: Boolean;
    ImportMetaAllowed: Boolean;
    { Parse source whose goal is not chosen yet (ADR 0140): as Script, while
      recording whether a top-level statement is an import or export
      declaration. The goal-dependent errors, import.meta and a `with`
      statement, are held until Parse returns, which settles the goal and
      raises the one that applies. }
    DetectModuleGoal: Boolean;
    ScriptAwaitFallback: Boolean;
    LabelStatementsEnabled: Boolean;
    ForInLoopsEnabled: Boolean;
    WarningUnsupportedFeatures: Boolean;
    { Record where erased type syntax was, for `goccia:ast`'s expression
      view (ADR 0172). Nothing that runs a program reads what this records,
      so nothing that runs one turns it on. }
    RecordTypeRanges: Boolean;
  end;

  TGocciaPrivateNameReference = record
    Name: string;
    Line: Integer;
    Column: Integer;
  end;

  TGocciaPrivateNameDeclarationKind = (
    pndField,
    pndMethod,
    pndGetter,
    pndSetter
  );

  TGocciaPrivateClassContext = class
  private
    FDeclaredNames: TUnicodeStringList;
    FReferences: array of TGocciaPrivateNameReference;
    function DeclarationNameOf(const AEntry: string): string;
    function DeclarationKindOf(const AEntry: string): TGocciaPrivateNameDeclarationKind;
    function DeclarationStaticOf(const AEntry: string): Boolean;
    function IsAccessorPair(const AExistingKind, ANewKind: TGocciaPrivateNameDeclarationKind;
      const AExistingStatic, ANewStatic: Boolean): Boolean;
  public
    constructor Create;
    destructor Destroy; override;

    function DeclareName(const AName: string;
      const AKind: TGocciaPrivateNameDeclarationKind;
      const AIsStatic: Boolean): Boolean;
    procedure AddReference(const AName: string; const ALine, AColumn: Integer);
    function HasDeclaration(const AName: string): Boolean;
    function ReferenceCount: Integer;
    function GetReference(const AIndex: Integer): TGocciaPrivateNameReference;
  end;

  // What the type argument list that a '<' opens can belong to, by the token
  // after it. A list that is none, such as `< b + 1 >`, can belong to nothing.
  // tauInstantiation is a list on a value that no call follows, `f<string>;`
  // (TypeScript's instantiation expression).
  TGocciaTypeArgumentUse = (tauCall, tauConstructor, tauInstantiation);
  TGocciaTypeArgumentUses = set of TGocciaTypeArgumentUse;
  // The same by the source offset of the '<'.
  TGocciaTypeArgumentStarts = THashMap<Integer, TGocciaTypeArgumentUses>;

  { A host that compiles function bodies on demand (lazy compilation): given
    the 0-based source offset of a function body's opening brace, whether the
    parser should skip the body, the offset of its closing brace and the
    host's id for the function. }
  TGocciaFunctionBodySkipper = function(const AData: Pointer;
    const ABodyOffset: Integer; out ACloseOffset, ALazyId: Integer): Boolean;

  { The first top-level statement of the last Parse that starts as an import
    or export declaration, where it starts: met before the statement is
    parsed, so a declaration the parse erases (a type-only one, or one warning
    recovery skips) is found too. Offsets are in the parsed text. }
  TGocciaModuleDeclarationStart = record
    Found: Boolean;
    IsImport: Boolean;
    Line, Column: Integer;
    StartOffset, EndOffset: Integer;
  end;

  TGocciaParser = class
  private
    type
      // Result of TryConsumeAsyncFunction: whether 'async function' was detected
      TAsyncFunctionCheck = (
        afcNotMatched,  // Not 'async function' (different line or no function token)
        afcDisabled,    // Matched but disabled; warning issued and body skipped
        afcReady        // 'function' consumed; caller should proceed with parsing
      );
      // Open brackets tracked by the token-level type scanners so computed
      // property keys (`[expr]` inside `{ ... }`) and parameter/destructuring
      // defaults (`= expr` inside `(...)`, `[...]`, `{...}`) are stepped over
      // as expressions rather than type syntax. Each entry keeps its opener's
      // index in FTokens (for O(1) paren matching and unclosed-bracket errors)
      // and its trailing open-angle run length (for O(1) OpenAngleRun).
      TTypeBracketKind = (
        tbkParenthesis,
        tbkBracket,
        tbkBraceKey,
        tbkBraceType,
        tbkSubstitution,
        tbkTypeArguments,
        tbkTypeParameters
      );
      TTypeBracketKinds = set of TTypeBracketKind;
      TTypeTokenSet = set of TGocciaTokenType;
      TTypeBracketEntry = record
        Kind: TTypeBracketKind;
        TokenIndex: Integer;
        AngleRun: Integer;
      end;
      TTypeBracketStack = record
        Items: array of TTypeBracketEntry;
        Count: Integer;
        AngleDepth: Integer;
        LastClosedParenOpenIndex: Integer;
        LastClosedParenCloseIndex: Integer;
        LastClosedTypeArguments: Boolean;
        procedure Initialize;
        procedure Open(const ABracket: TTypeBracketKind;
          const ATokenIndex: Integer);
        procedure OpenAngles(const ATokenType: TGocciaTokenType;
          const ATokenIndex: Integer; const AFirstAsArguments: Boolean);
        function Close(const ABrackets: TTypeBracketKinds;
          const ATokenIndex: Integer = -1): Boolean;
        function CloseAngles(const ACount: Integer;
          out AClosedTypeArguments: Boolean): Boolean;
        function StepToken(const ATokenType: TGocciaTokenType;
          const ATokenIndex: Integer;
          const AAllowLeftShiftOpen: Boolean = False;
          const AOpenAnglesAsArguments: Boolean = True): Boolean;
        function OpenAngleRun: Integer; {$IFDEF FPC}inline;{$ENDIF}
        function HasTop: Boolean; {$IFDEF FPC}inline;{$ENDIF}
        function Top: TTypeBracketKind; {$IFDEF FPC}inline;{$ENDIF}
        function TopTokenIndex: Integer; {$IFDEF FPC}inline;{$ENDIF}
        function InObjectType: Boolean; {$IFDEF FPC}inline;{$ENDIF}
        function InMemberType: Boolean; {$IFDEF FPC}inline;{$ENDIF}
        procedure SetMemberTypeOpen(const AOpen: Boolean); {$IFDEF FPC}inline;{$ENDIF}
      end;
      // How far WalkTypeAliasAngles has walked the tokens of a type alias's
      // type, from the token after its '='.
      TTypeAliasAngleWalk = record
        // The next token to step over.
        NextIndex: Integer;
        // The '<' still open outside every parenthesis and square bracket,
        // where a '<' or '>' compares in an expression; and of those, the ones
        // outside every brace too, opened at the type's top level.
        AngleDepth: Integer;
        TopAngleDepth: Integer;
        // The '(' and '[', and the '{', still open.
        BracketDepth: Integer;
        BraceDepth: Integer;
        // The first token that closes more '<' than are open, or a ')' or ']'
        // that closes nothing, where the walk stopped: -1 when none.
        FaultIndex: Integer;
      end;
      TTypeExpressionCheckMode = (
        tecmSkip,
        tecmValidate,
        tecmProbeKey
      );
      TTypeScannerStepResult = (
        tssrToken,
        tssrSkipped,
        tssrBracketError
      );
      // How a type scanner reads a '<<': as a token that opens nothing; as the
      // two lists it opens where a generic function type is the first type
      // argument of a type name, `Array<<T>(x: T) => T>`
      // (LeftShiftOpensGenericFunctionType); or as two lists wherever it
      // stands, which is how the type of an assertion counts it.
      TTypeLeftShiftReading = (
        tlsrToken,
        tlsrGenericFunctionType,
        tlsrLists
      );
      // What SkipUntilSemicolon is skipping, so ASI applies the type-continuation
      // rule only to real type positions inside skipped declarations and `var`.
      // ssmTypeAlias is a type alias's type, from the token after its '='
      // (SkipTypeAliasDeclaration), ssmTypeDeclaration the rest of an
      // `import type`. ssmStatement is a statement that a skipped body holds,
      // and ssmExpressionStatement one that starts as an expression statement,
      // which ends at a line break it cannot go on across with or without ASI,
      // as ExpressionStatement ends it.
      TSkipSemicolonMode = (
        ssmTypeAlias,
        ssmTypeDeclaration,
        ssmAmbientDeclaration,
        ssmVarDeclaration,
        ssmStatement,
        ssmExpressionStatement
      );
      // Bracket classification tracked by speculative token scans so a
      // TypeScript non-null '!' after a call or expression closer is told apart
      // from a logical '!' after a statement head or block.
      TScanBracketKind = (
        sbkExpressionParen,
        sbkStatementHeadParen,
        sbkForHeadParen,
        sbkBracket,
        sbkObjectBrace,
        sbkBlockBrace
      );
      TScanPendingHead = (
        sphNone,
        sphStatementHead,
        sphForHead
      );
      // Progress through the left-hand side of a `for (...)` head at depth 0,
      // so the scan knows when an unescaped `of` is the `for...of` operator
      // rather than an identifier operand.
      TScanForHeadPhase = (
        fhpStart,
        fhpDeclKeyword,
        fhpTarget,
        fhpTargetAssertionStart,
        fhpTargetAssertion,
        fhpBody
      );
      // How a malformed for head is refused where it has no `;` of its own
      // (RefuseMalformedForHead): at a token where `of` or `in` goes, after a
      // declaration's binding (fhrOfOrIn); after a target, as for fhrOfOrIn,
      // or at the token after a target that is only `let` or `using` that
      // cannot follow an operand, as the name it cannot be (fhrTarget); at the
      // first token of a head that begins no target (fhrNoTarget).
      TForHeadRefusal = (fhrOfOrIn, fhrTarget, fhrNoTarget);
      TScanBracketEntry = record
        Kind: TScanBracketKind;
        QuestionDepth: Integer;
        ForHeadPhase: TScanForHeadPhase;
        // The opening bracket's index in FTokens when the scan that pushed
        // it records the groups it passes (RecordsGroups), else -1.
        OpenIndex: Integer;
      end;
      TScanLexicalState = record
        NeedsOperand: Boolean;
        PreviousWasCompleteOperand: Boolean;
        ColonWasExpression: Boolean;
        PendingHead: TScanPendingHead;
        StackBase: Integer;
        // Whether the scan records each group it passes whole in the token
        // list, for a later scan to step over (SkipToRecordedGroupClose).
        RecordsGroups: Boolean;
      end;
      // An early error on one name a binding pattern binds, raised at the
      // name's position (CheckPatternBindingNames).
      TBindingNameCheck = procedure(const AName: string;
        const ALine, AColumn: Integer) of object;
  private
    FTokens: TGocciaTokenList;
    FLexer: TGocciaLexer;
    // The last `/` or `/=` ScanAsOperator gave back: the token index it was
    // asked for, the source offset its scan started from, and what it read.
    // A later ask at the same place answers from these instead of scanning
    // the comments and white space before the slash again.
    FGivenBackIndex: Integer;
    FGivenBackOffset: Integer;
    FGivenBackType: TGocciaTokenType;
    FGivenBackLine: Integer;
    FGivenBackColumn: Integer;
    // The thread's compile profile when --profile=compile is on, else nil
    // (Goccia.Profiler.Compile).
    FCompileProfile: TGocciaCompileProfiler;
    FCurrent: Integer;
    // Tokens left before the next look at the run's deadline
    // (Goccia.NativeLimits CheckCompileLimits).
    FLimitCountdown: Integer;
    FFileName: string;
    // Call-site type arguments are TypeScript-only: `a < b > (c)` is a
    // comparison chain in JavaScript. Resolved once from the source file's
    // extension; see IsTypeScriptExtension.
    FAllowsTypeScriptOnlySyntax: Boolean;
    // A `.tsx` file keeps every comparison that runs as one where a value's
    // type arguments could close (CanFollowInstantiationTypeArguments).
    FIsTSXFile: Boolean;
    // Which text a preprocessor wrote rather than copied; nil when nothing
    // rewrote the source. Not owned.
    FPreprocessorOriginMap: TGocciaOriginMap;
    // By its source offset, what a '<' that a type argument probe has read
    // from can open (SkipTypeArgumentList).
    FTypeArgumentStarts: TGocciaTypeArgumentStarts;
    // The first operand of the expression the next Unary reads, already
    // read: the target of a for head that no `of` or `in` followed, which
    // ReadTraditionalForHead goes on with as the first operand of the head's
    // init (ForStatement).
    FSeededOperand: TGocciaExpression;
    // The token index just past the last `new X` parsed with no argument
    // list, or -1: a call's type arguments read there could be X's tag's.
    FBareNewEnd: Integer;
    // Reusable bracket stack for speculative token scans.
    FScanBracketStack: array of TScanBracketEntry;
    FScanBracketTop: Integer;
    // The open groups on FScanBracketStack below this index have passed a
    // template literal with substitutions or a bracket that pairs with none,
    // so they are not recorded when they close (PopScanBracket).
    FScanRecordableFrom: Integer;
    FSourceLinesField: TStringList;
    function GetSourceLinesLazily: TStringList;
    // Only error messages read the source lines: built on first use (from the
    // lexer, which builds them lazily too) when none were passed in.
    property FSourceLines: TStringList read GetSourceLinesLazily;
  private
    FWarnings: array of TGocciaParserWarning;
    FWarningCount: Integer;
    FInAsyncFunction: Integer;
    FInGeneratorFunction: Integer;
    FFunctionDepth: Integer;
    FHasTopLevelAwait: Boolean;
    FTopLevelAwaitExpression: Boolean;
    FTopLevelAwaitStatement: Boolean;
    FPrivateClassContexts: TObjectList<TGocciaPrivateClassContext>;
    FActiveLabels: TUnicodeStringList;
    FActiveIterationLabels: TUnicodeStringList;
    FDirectLabelStart: Integer;
    // the next Statement is the body of if, a loop, with or a label (not a
    // StatementListItem): `let` there is an identifier when a line break follows it
    FSubStatementNext: Boolean;
    FSubStatement: Boolean;
    { the next Statement is one of the program's own (Parse sets it), where an
      import or export declaration may appear (ES2026 §16.2 ModuleItem) }
    FTopLevelStatementNext: Boolean;
    FTopLevelStatement: Boolean;
    { Where the last module specifier consumed was, for the declaration that
      is built after it (RecordModuleSpecifier). }
    FModuleSpecifierStart: Integer;
    // The `with` clause attributes of the import or re-export being parsed.
    FImportAttributes: TGocciaImportAttributeRangeArray;
    FModuleSpecifierEnd: Integer;
    { Where each specifier of the import or export being parsed was, for the
      declaration that is built after them (RecordSpecifierRanges). }
    FSpecifiers: TGocciaModuleSpecifierArray;
    FSkipPrivateNameValidation: Integer;
    FAutomaticSemicolonInsertion: Boolean;
    FVarDeclarationsEnabled: Boolean;
    FFunctionDeclarationsEnabled: Boolean;
    FTraditionalForLoopsEnabled: Boolean;
    FWhileLoopsEnabled: Boolean;
    FLooseEqualityEnabled: Boolean;
    FNonStrictModeEnabled: Boolean;
    FInheritedStrictMode: Boolean;
    FModuleSource: Boolean;
    FImportMetaAllowed: Boolean;
    FDetectModuleGoal: Boolean;
    FScriptAwaitFallback: Boolean;
    FAmbiguousTopLevelAwait: Boolean;
    FDeferredAwaitIdentifier: TGocciaToken;
    FStaticBlockFunctionDepth: Integer;
    // FFunctionDepth inside the namespace body being parsed, -1 outside one:
    // return is refused at its top level, as in a class static block
    FNamespaceBodyFunctionDepth: Integer;
    FPlainArrowParamFunctionDepth: Integer;
    FInClassFieldInitializer: Boolean;
    // The FFunctionDepth of the innermost class field initializer and of the
    // innermost parameter list around the token, -1 outside one: a function
    // in either is deeper, so its own body does not count
    FClassFieldInitializerFunctionDepth: Integer;
    FParameterListFunctionDepth: Integer;
    // super.x / super[x] is allowed here: false in a plain function's body and parameters (ES2026 15.2.1)
    FSuperPropertyAllowed: Boolean;
    // `export default @d abstract class`: the default export's decorated
    // class may carry TypeScript's `abstract` (Primary, gttAt). Set only
    // when the exported value starts with its decorators.
    FDefaultAbstractClassAllowed: Boolean;
    FRecordTypeRanges: Boolean;
    // The last overload signature ParseFunctionBodyExpression read, for the
    // statement that erases it.
    FSignatureParameters: TGocciaParameterArray;
    FSignatureTypeRanges: TGocciaTypeRangeArray;
    FModuleSyntaxDetected: Boolean;
    FModuleDeclarationStart: TGocciaModuleDeclarationStart;
    FDeferredImportMetaLine: Integer;
    FDeferredImportMetaColumn: Integer;
    FDeferredWithLine: Integer;
    FDeferredWithColumn: Integer;
    // Where the non-strict reading of a detected source first met a lexical binding named `let` through an escape
    // (RejectLetAsLexicalBinding); line 0 while it has met none.
    FDeferredLetNameLine: Integer;
    FDeferredLetNameColumn: Integer;
    FLabelStatementsEnabled: Boolean;
    FForInLoopsEnabled: Boolean;
    FWarningUnsupportedFeatures: Boolean;
    FStrictModeActive: Boolean;
    FStrictModeSourceActive: Boolean;
    FEarlyErrorsChecked: Boolean;
    FBodySkipper: TGocciaFunctionBodySkipper;
    FBodySkipperData: Pointer;
    FAllowInExpression: Boolean;
    // Levels of nesting open at the current token; see EnterNesting and
    // Goccia.NestingLimit.
    FNestingDepth: Integer;
    // One per open level of nesting, FNestingFrames[0] for the top level:
    // the chain links parsed directly in the level, and the greatest height
    // of the levels it has closed (see LeaveNesting).
    FNestingFrames: array[0..MAX_NESTING_DEPTH] of TGocciaNestingFrame;
    // How many conditional consequents (`c ? HERE : alt`) the AssignmentExpression
    // being parsed sits in, counting through the productions that continue it:
    // a conditional's alternate, an arrow's concise body and an assignment's
    // right-hand side. Every other AssignmentExpression starts again at 0. While
    // it is non-zero an arrow head followed by `: Type =>` is only an arrow with
    // a return type if enough ':' follow its body to close those consequents
    // (see ReturnTypedArrowClosesConsequents).
    FConditionalConsequentDepth: Integer;
    // How many generic function type heads are being read ahead, one inside
    // the other (ReadsGenericFunctionTypeHead), the index of the '<<' that
    // started the outermost look, and the index of the one whose look stopped
    // at the limit on nesting (-1 for none).
    FGenericFunctionTypeHeadDepth: Integer;
    FGenericFunctionTypeHeadOuter: Integer;
    FGenericFunctionTypeHeadLimitFor: Integer;
    // ADR 0134 static detection: what the function being parsed contains
    // so far (TGocciaDirectEvalUsage).
    FDirectEvalUsage: TGocciaDirectEvalUsage;
    // The parameter and binding element defaults the last
    // ValidateTypeSyntaxTokens read, for the type grammar that checks the same
    // run after it (CheckTypeGrammar).
    FTypeDefaults: TGocciaTypeExpressionSpans;
    FTypeDefaultCount: Integer;
    // What the type grammar reuses from one run to the next.
    FTypeGrammarScratch: TGocciaTypeGrammarScratch;

    // Open one level of nesting, or raise the SyntaxError for nesting past
    // MAX_NESTING_DEPTH. Every recursive production enters one before it
    // recurses and leaves it after; a raise abandons the parse, and the
    // public entry points start the count at zero. LeaveNesting also bounds
    // the height of the tree the level built, by MAX_TREE_HEIGHT.
    procedure EnterNesting; {$IFDEF FPC}inline;{$ENDIF}
    procedure LeaveNesting; {$IFDEF FPC}inline;{$ENDIF}
    procedure ResetNesting;
    procedure RaiseNestingLimitExceeded;
    procedure RaiseTreeHeightExceeded;
    function NestedUnary: TGocciaExpression;
    // A link of a chain the parser builds in a loop (`a + b + c`,
    // `a.b().c`, `p as x as y`). The loop does not recurse, but the tree it
    // builds is as tall as the chain is long, and every later pass walks it
    // recursively, so the link counts toward the height of the open level.
    procedure CountChainLink; {$IFDEF FPC}inline;{$ENDIF}
    procedure AddWarning(const AMessage, ASuggestion: string; const ALine, AColumn: Integer);
    procedure AddUnsupportedFeatureWarning(const AMessage, ASuggestion: string; const ALine, AColumn: Integer);
    procedure PushPrivateClassContext;
    procedure PopPrivateClassContext;
    procedure ValidateCurrentPrivateClassContext;
    procedure ValidateParameterEarlyErrors(
      const AParameters: TGocciaParameterArray;
      const ALine, AColumn: Integer;
      const ARejectDuplicateBindingNames, ARejectAwaitExpression,
      ARejectYieldExpression: Boolean;
      const ARejectStrictBindingNames: Boolean = False);
    procedure ValidateStrictFunctionBindingName(const AName: string;
      const AFunction: TGocciaFunctionExpression;
      const ALine, AColumn: Integer);
    procedure DeclarePrivateName(const AName: string;
      const AKind: TGocciaPrivateNameDeclarationKind = pndField;
      const AIsStatic: Boolean = False);
    procedure RecordPrivateNameReference(const AName: string; const ALine, AColumn: Integer);
    function CurrentPrivateClassContext: TGocciaPrivateClassContext;
    function HasVisiblePrivateNameDeclaration(const AName: string): Boolean;
    procedure EnterFunctionLabelScope(out ASavedActiveLabels,
      ASavedActiveIterationLabels: TUnicodeStringList;
      out ASavedDirectLabelStart: Integer);
    function EnterDirectEvalScope: TGocciaDirectEvalUsage;
    function LeaveDirectEvalScope(
      const AOuterUsage: TGocciaDirectEvalUsage): TGocciaDirectEvalUsage;
    procedure NoteDirectEvalCandidate(const ACall: TGocciaCallExpression);
    function ParseClassFieldInitializer: TGocciaExpression;
    function ParseClassStaticBlockBody: TGocciaBlockStatement;
    procedure LeaveFunctionLabelScope(const ASavedActiveLabels,
      ASavedActiveIterationLabels: TUnicodeStringList;
      const ASavedDirectLabelStart: Integer);
    procedure RewindTo(const AIndex: Integer);
    function SplitGreaterInTypeSyntax(const AOpenAngles: Integer;
      const ASplitExcess: Boolean = False): Boolean;
    procedure EnsureToken(const AIndex: Integer;
      const ALexicalGoal: TGocciaLexicalGoal);
    function SourceSpanAtPosition(const ALine,
      AColumn: Integer): TGocciaSourceSpan;
    function SourceSpanFromToken(const AToken: TGocciaToken): TGocciaSourceSpan;

    function AsksAsOperator(const AIndex: Integer): Boolean; {$IFDEF FPC}inline;{$ENDIF}
    function ScanAsOperator(const AIndex: Integer; out ALine,
      AColumn: Integer): TGocciaTokenType;
    function SlashGivenBack: Boolean;
    function AskedTokenType: TGocciaTokenType;
    function CursorLine: Integer;
    function CursorColumn: Integer;
    function IsAtEnd: Boolean; {$IFDEF FPC}inline;{$ENDIF}
    function Peek: TGocciaToken; {$IFDEF FPC}inline;{$ENDIF}
    function PeekWithLexicalGoal(
      const ALexicalGoal: TGocciaLexicalGoal): TGocciaToken; {$IFDEF FPC}inline;{$ENDIF}
    function Previous: TGocciaToken; {$IFDEF FPC}inline;{$ENDIF}
    function Advance: TGocciaToken;
    function AdvanceWithLexicalGoal(
      const ALexicalGoal: TGocciaLexicalGoal): TGocciaToken;
    function Check(const ATokenType: TGocciaTokenType): Boolean; {$IFDEF FPC}inline;{$ENDIF}
    function CheckWithLexicalGoal(const ATokenType: TGocciaTokenType;
      const ALexicalGoal: TGocciaLexicalGoal): Boolean; {$IFDEF FPC}inline;{$ENDIF}
    function CheckNext(const ATokenType: TGocciaTokenType): Boolean; {$IFDEF FPC}inline;{$ENDIF}
    function AsyncParameterFollowerGoal: TGocciaLexicalGoal;
    function CheckNextWithLexicalGoal(const ATokenType: TGocciaTokenType;
      const ALexicalGoal: TGocciaLexicalGoal): Boolean; {$IFDEF FPC}inline;{$ENDIF}
    function CheckNextIdentifierBindingWithLexicalGoal(
      const ALexicalGoal: TGocciaLexicalGoal): Boolean; {$IFDEF FPC}inline;{$ENDIF}
    function IsAwaitOperandStart: Boolean;
    function IsAwaitOperandWithoutAwaitContext: Boolean;
    procedure CountTakenToken; {$IFDEF FPC}inline;{$ENDIF}
    function Match(const ATokenTypes: array of TGocciaTokenType): Boolean; overload;
    function Match(const ATokenType: TGocciaTokenType): Boolean; overload; {$IFDEF FPC}inline;{$ENDIF}
    function MatchWithLexicalGoal(const ATokenType: TGocciaTokenType;
      const ALexicalGoal: TGocciaLexicalGoal): Boolean; {$IFDEF FPC}inline;{$ENDIF}
    function Consume(const ATokenType: TGocciaTokenType; const AMessage: string): TGocciaToken; overload;
    function Consume(const ATokenType: TGocciaTokenType; const AMessage, ASuggestion: string): TGocciaToken; overload;
    procedure ConsumeSemicolonOrASI(const AMessage, ASuggestion: string);
    function AdvanceStringLiteral: TGocciaToken;
    function ConsumeStringLiteral(const AMessage, ASuggestion: string): TGocciaToken;
    function ConsumeModuleSpecifier(const AMessage: string): string;
    procedure RecordModuleSpecifier(const ADeclaration: TGocciaStatement);
    procedure RecordImportAttribute(const AKeyToken, AValueToken: TGocciaToken);
    procedure AddSpecifierRange(const AKind: TGocciaASTPartKind;
      const AStartOffset, AEndOffset: Integer; const ATypeOnly: Boolean;
      const AName, ALocalName: string; const ANameOffset: Integer);
    procedure RecordSpecifierRanges(const ADeclaration: TGocciaStatement);
    procedure RecordErasedModuleParts(const AStatement: TGocciaEmptyStatement;
      const AFirstToken: Integer);
    function KeyRangeAtPrevious(const APrivate: Boolean): TGocciaASTPartRange;
    procedure RecordTypeAssertion(const AExpression: TGocciaExpression;
      const AKind: TGocciaTypeAssertionKind; const AStartOffset,
      AEndOffset: Integer; const ATypeRanges: TGocciaTypeRangeArray = nil);
    function TryParseTypeAssertion(const AOperand: TGocciaExpression;
      const AForTarget: Boolean = False): Boolean;
    procedure ConsumeDoWhileSemicolonOrASI(
      const AMessage, ASuggestion: string);
    function CheckSemicolonOrASI: Boolean;
    function HasLineTerminatorBetween(const ABefore,
      AAfter: TGocciaToken): Boolean; {$IFDEF FPC}inline;{$ENDIF}
    function HasLineTerminatorBeforePeek: Boolean;
    function NextLineStartsStatementAfterDot(
      const ALexicalGoal: TGocciaLexicalGoal): Boolean;
    procedure RaiseLineTerminatorBeforeArrow;
    function IsIdentifierNameToken(
      const ATokenType: TGocciaTokenType): Boolean;
    function IsIdentifierBindingToken(
      const ATokenType: TGocciaTokenType): Boolean;
    function IsLabelIdentifierToken(
      const ATokenType: TGocciaTokenType): Boolean;
    function ConsumeLiteralPropertyName(const AMessage,
      ASuggestion: string): string;
    function ConsumeModuleExportName(const AMessage, ASuggestion: string): TGocciaToken;
    function IsReservedKeywordName(const AName: string): Boolean;
    function CheckUnescapedIdentifierKeyword(const AKeyword: string): Boolean;
    function CheckUnescapedIdentifierKeywordWithLexicalGoal(
      const AKeyword: string;
      const ALexicalGoal: TGocciaLexicalGoal): Boolean;
    function CheckEscapedIdentifierKeyword(const AKeyword: string): Boolean;
    function EffectiveNonStrictModeEnabled: Boolean;
    function IsModuleDeclarationStart: Boolean;
    procedure RaiseImportMetaOutsideModuleError(const ALine, AColumn: Integer);
    procedure RaiseDecoratorsBothSidesOfExport;
    procedure RaiseModuleWithStatementError(const ALine, AColumn: Integer);
    function ScriptRefusesTopLevelAwait: Boolean;
    procedure CheckAwaitStatement(const AConstruct: string);
    procedure RefuseAwaitExpressionWithoutAwaitContext;
    procedure RefuseAwaitUsingInSyncFunction;
    procedure RefuseAwaitInClassStaticBlock;
    procedure RaiseAwaitOutsideAsync(const AConstruct, ASuggestion: string);
    procedure RaiseScriptTopLevelAwait(const AConstruct: string;
      const ALine, AColumn: Integer);
    procedure SettleDetectedModuleGoal;
    function IsLexicalDeclarationStart: Boolean;
    function IsForHeadLexicalDeclarationStart: Boolean;
    function ForHeadLetOfIsDeclaration: Boolean;
    function ForInOfFollowsBindingAt(const AIndex: Integer): Boolean;
    function StatementIsDirective(const AStatement: TGocciaStatement;
      out AIsUseStrict, AHasStrictForbiddenEscape: Boolean): Boolean;
    function IsAwaitOperatorContext: Boolean;
    function IsAwaitUsingDeclarationStart: Boolean; overload;
    function IsAwaitUsingDeclarationStart(
      out ADroppedGoalSensitiveToken: Boolean;
      const AInForHead: Boolean = False): Boolean; overload;
    procedure ValidateAwaitIdentifier(const AToken: TGocciaToken);
    procedure ValidateReservedIdentifierName(const AToken: TGocciaToken;
      const AStrictMode: Boolean);
    procedure ValidateIdentifierReference(const AToken: TGocciaToken);
    procedure RejectEvalOrArgumentsBinding(const AName: string;
      const ALine, AColumn: Integer);
    procedure RejectStrictLetBinding(const AName: string; const ALine, AColumn: Integer);
    procedure RaiseLetAsLexicalBinding(const ALine, AColumn: Integer);
    procedure RejectLetAsLexicalBinding(const AName: string;
      const ALine, AColumn: Integer);
    procedure CheckPatternBindingNames(
      const APattern: TGocciaDestructuringPattern;
      const ACheck: TBindingNameCheck);
    procedure ValidateIdentifierBinding(const AToken: TGocciaToken);
    procedure ValidateShorthandImportBinding(const AToken: TGocciaToken);
    function IsErasedEvalOrArgumentsSpecifier(const AIsTypeOnly: Boolean;
      const AToken: TGocciaToken): Boolean;
    procedure ValidateImportBinding(const AToken: TGocciaToken);
    function ConsumeImportBinding(const AMessage, ASuggestion: string): TGocciaToken;
    // Raised out of line: a message built by concatenation is a managed
    // temporary, which in FPC gives the routine that holds it an implicit
    // exception frame on every call, not only when it raises.
    procedure RaiseReservedWordError(const AToken: TGocciaToken;
      const APrefix, ASuffix: string; const ASuggestion: string = '');
    function ConvertFractionLiteral(const ADigits: string): Double;
    function ConsumeIdentifierBinding(const AMessage: string): TGocciaToken; overload;
    function ConsumeIdentifierBinding(const AMessage,
      ASuggestion: string): TGocciaToken; overload;
    function ConsumeClassBindingName(const AMessage,
      ASuggestion: string): TGocciaToken;
    function ConsumeVarBindingName(const AMessage,
      ASuggestion: string): TGocciaToken;
    function ConsumeLoopVarBindingName(const AMessage,
      ASuggestion: string): TGocciaToken;
    function ConsumeLexicalBindingName(const AMessage,
      ASuggestion: string): TGocciaToken;
    // ES2026 B.3.9: outside strict mode code a (non-optional) call expression
    // is an assignment target that throws a ReferenceError when evaluated
    function IsWebCompatCallTarget(const AExpr: TGocciaExpression): Boolean;
    function IsArrowFunction: Boolean;
    function ReturnTypedArrowClosesConsequents(
      const ATypeStart, ATypeEnd: Integer): Boolean;
    procedure SkipAssignmentExpressionForProbe;
    function ExtractSourceRange(const AStartLine, AStartColumn: Integer): string;
    function ExtractSourceRangeLazy(const AStartLine, AStartColumn: Integer): TGocciaLazySourceText;
    function ConvertNumberLiteral(const ALexeme: string): Double;
    function ConvertBigIntLiteralName(const ALexeme: string): string;
    function ConvertBigIntLiteral(const ALexeme: string): TBigInteger;
    function CheckContextualKeyword(const AKeyword: string): Boolean;
    function CheckContextualKeywordWithLexicalGoal(const AKeyword: string;
      const ALexicalGoal: TGocciaLexicalGoal): Boolean;
    function MatchContextualKeyword(const AKeyword: string): Boolean;
    function MatchContextualKeywordWithLexicalGoal(const AKeyword: string;
      const ALexicalGoal: TGocciaLexicalGoal): Boolean;
    function DefaultLexicalGoal: TGocciaLexicalGoal; {$IFDEF FPC}inline;{$ENDIF}

    // Expression parsing (private)
    function Conditional: TGocciaExpression;
    function LogicalOr: TGocciaExpression;
    function NullishCoalescing: TGocciaExpression;
    function LogicalAnd: TGocciaExpression;
    function ParseMemberAccessSegment(const AReceiver: TGocciaExpression;
      const AAllowOptionalCall: Boolean): TGocciaExpression;
    function CallPositionToken(const ACallee: TGocciaExpression;
      const ACalleeEnd, AOpenParen: TGocciaToken): TGocciaToken;

    // Parameter list parsing (shared by arrow functions, class methods, object methods)
    function ParseParameterList: TGocciaParameterArray; overload;
    function ParseParameterList(
      out AThisParameter: TGocciaTypeRangeArray): TGocciaParameterArray; overload;
    procedure RecordAmbientModuleName(const AStatement: TGocciaEmptyStatement;
      const AFirstToken: Integer);

    // Getter/setter expression parsing (shared by object literals and class bodies)
    function ParseGetterExpression(
      const AAllowSignature: Boolean = False): TGocciaGetterExpression;
    function ParseGetterExpressionImpl(
      const AAllowSignature: Boolean): TGocciaGetterExpression;
    function ParseSetterExpression(
      const AAllowSignature: Boolean = False): TGocciaSetterExpression;
    function ParseSetterExpressionImpl(
      const AAllowSignature: Boolean): TGocciaSetterExpression;
    function ClassMemberSignatureEnds: Boolean;

    // Auto-accessor desugaring (TC39 proposal-decorators)
    function AutoAccessorStorageName(const AMemberName: string;
      const AIsComputed: Boolean; const AElementIndex: Integer): string;
    function BuildAutoAccessorGetter(const AStorageName: string;
      const ALine, AColumn: Integer): TGocciaGetterExpression;
    function BuildAutoAccessorSetter(const AStorageName: string;
      const ALine, AColumn: Integer): TGocciaSetterExpression;

    // Function body parsing: (params) { stmts } -> function expression
    function ParseFunctionBodyExpression(const ALine, AColumn: Integer; const AIsAsync: Boolean = False; const AIsGenerator: Boolean = False; const AAllowSignature: Boolean = False; const AIsMethod: Boolean = False): TGocciaExpression;
    function ParseFunctionBodyExpressionImpl(const ALine, AColumn: Integer; const AIsAsync: Boolean; const AIsGenerator: Boolean; const AAllowSignature: Boolean): TGocciaExpression;
    function ParseFunctionBodyBlock(const AParameters: TGocciaParameterArray = nil): TGocciaBlockStatement;

    // Destructuring pattern parsing
    function ParsePattern: TGocciaDestructuringPattern;
    function UnguardedPattern: TGocciaDestructuringPattern;
    function ParseArrayPattern: TGocciaArrayDestructuringPattern;
    function ParseObjectPattern: TGocciaObjectDestructuringPattern;
    function IsAssignmentPattern(const AExpr: TGocciaExpression): Boolean;
    procedure CheckStrictAssignmentName(const AName: string; const ALine, AColumn: Integer);
    function ConvertToPattern(const AExpr: TGocciaExpression): TGocciaDestructuringPattern;
    // the target of a for-in / for-of head: ES2026 B.3.9 lets non-strict code
    // name a call there, which calls, then throws a ReferenceError on each
    // iteration (a member target whose base expression does that)
    function ForHeadTargetPattern(const AExpr: TGocciaExpression): TGocciaDestructuringPattern;
    procedure SkipDestructuringPattern;
    function SkipArrowDefaultExpression: Boolean;
    function TokenRequiresFollowingOperand(
      const ATokenType: TGocciaTokenType): Boolean;
    function TokenCanFollowOperand(
      const ATokenType: TGocciaTokenType): Boolean;
    function TokenExpectsFollowingOperand(
      const APreviousType, ACurrentType: TGocciaTokenType): Boolean;
    procedure InitScanLexicalState(out AState: TScanLexicalState);
    procedure EndScanLexicalState(const AState: TScanLexicalState);
    procedure PushScanBracket(const AKind: TScanBracketKind;
      const AOpenIndex: Integer);
    procedure AdvanceForHeadOnOperand(const AState: TScanLexicalState);
    function PopScanBracket(const AState: TScanLexicalState;
      const AFallback: TScanBracketKind;
      const ACloseType: TGocciaTokenType): TScanBracketKind;
    procedure SkipToRecordedGroupClose; {$IFDEF FPC}inline;{$ENDIF}
    procedure CountArrowProbeToken; {$IFDEF FPC}inline;{$ENDIF}
    function IsNonNullAssertionScanToken(
      const AState: TScanLexicalState): Boolean;
    function IsObjectLiteralBrace(
      const AState: TScanLexicalState): Boolean;
    procedure UpdateScanStateForNonBracketToken(
      var AState: TScanLexicalState;
      const APreviousType, ACurrentType: TGocciaTokenType);
    procedure AdvanceScanLexicalState(var AState: TScanLexicalState;
      const ACurrentType: TGocciaTokenType);
    procedure FinishScanTemplate(var AState: TScanLexicalState);
    // TC39 Pattern Matching
    function ParseMatchExpression: TGocciaMatchExpression;
    function ParseMatchPattern: TGocciaMatchPattern;
    function ParseMatchPatternOr: TGocciaMatchPattern;
    function UnguardedMatchPatternOr: TGocciaMatchPattern;
    function ParseMatchPatternAnd: TGocciaMatchPattern;
    function ParseMatchPatternUnary: TGocciaMatchPattern;
    function ParseMatchPatternPostfix: TGocciaMatchPattern;
    function ParseMatchPatternAtom: TGocciaMatchPattern;
    function ParseGuardMatchPattern: TGocciaGuardMatchPattern;
    function ParseArrayMatchPattern(const ALine, AColumn: Integer): TGocciaArrayMatchPattern;
    function ParseObjectMatchPattern(const ALine, AColumn: Integer): TGocciaObjectMatchPattern;
    function ParsePatternValueExpression: TGocciaExpression;
    function IsMatchExpressionAhead: Boolean;
    procedure CollectMatchPatternBindings(const APattern: TGocciaMatchPattern;
      const ANames: TOrderedStringMap<TGocciaDeclarationType>);
    procedure ValidateMatchPatternEarlyErrors(const APattern: TGocciaMatchPattern);
    // Type annotation helpers (Types as Comments)
    function CollectTypeAnnotation(const ATerminators: array of TGocciaTokenType;
      const AContextualTerminator: string = '';
      const ASecondaryContextualTerminator: string = '';
      const AAllowInitialObjectType: Boolean = False;
      const ARequireType: Boolean = False): string; overload;
    { The same, for an annotation after a `:`, with what the parse records of
      it (TypeRangesBetween). }
    function CollectTypeAnnotation(const ATerminators: array of TGocciaTokenType;
      const AContextualTerminator, ASecondaryContextualTerminator: string;
      const AAllowInitialObjectType, ARequireType: Boolean;
      out ATypeRanges: TGocciaTypeRangeArray): string; overload;
    function CollectTypeAnnotationTokens(
      const ATerminators: array of TGocciaTokenType;
      const AContextualTerminator: string;
      const ASecondaryContextualTerminator: string;
      const AAllowInitialObjectType: Boolean;
      const AInExpression: Boolean = False;
      const ACompleteTypeTerminator: string = '';
      const ARaiseOnBracketError: Boolean = False): string;
    function IsIndexOrMappedMemberStart(const ABracketIndex,
      ALastIndex: Integer): Boolean;
    procedure RaiseLeftShiftNotTypeSyntax(const AToken: TGocciaToken;
      const ATokenIndex: Integer);
    procedure RaiseUnexpectedTypeBracket(const AToken: TGocciaToken);
    procedure RaiseUnclosedTypeBracket(const AToken: TGocciaToken);
    procedure CheckUnclosedTypeBracket(const AStack: TTypeBracketStack);
    function TryGetTypeExpressionStopTokens(const AStack: TTypeBracketStack;
      const AIndex, ALastIndex: Integer; const AUseLexer: Boolean;
      out AStopTokens: TTypeTokenSet): Boolean;
    function TrySkipTypeExpressionCallTypeArguments(var AIndex: Integer;
      const ALastIndex: Integer; const AUseLexer, AAfterNew: Boolean;
      const AStarts: TGocciaTypeArgumentStarts): Boolean;
    function SkipTypeExpression(var AIndex: Integer; const ALastIndex: Integer;
      const AStopTokens: TTypeTokenSet; const AUseLexer: Boolean;
      const ACheckMode: TTypeExpressionCheckMode = tecmSkip;
      const ARaiseOnBracketError: Boolean = False;
      const AArrowProbe: Boolean = False): Boolean;
    function FinishSkippedTypeExpression(const AOpenToken: TGocciaToken;
      const AStopTokens: TTypeTokenSet; var AIndex: Integer;
      const ALastIndex: Integer;
      const AUseLexer, ARaiseOnBracketError: Boolean): TTypeScannerStepResult;
    procedure UpdateTypeObjectMemberBoundary(var AStack: TTypeBracketStack;
      const APreviousIndex, ATypeStartIndex: Integer;
      const ACurrent: TGocciaToken);
    function LeftShiftFollowsTypeName(const AStack: TTypeBracketStack;
      const ATypeStartIndex: Integer): Boolean;
    function ReadsGenericFunctionTypeHead: Boolean;
    function LeftShiftOpensGenericFunctionType(
      const AStack: TTypeBracketStack;
      const ATypeStartIndex: Integer): Boolean;
    function IsGenericFunctionTypeLeftShift(
      const ATokenIndex: Integer): Boolean; {$IFDEF FPC}inline;{$ENDIF}
    function ReadsTemplateTypeSubstitutions: Boolean;
    function DeclarationHeadLeftShiftReading(
      const AStack: TTypeBracketStack): TTypeLeftShiftReading;
    function StepTypeScannerToken(var AStack: TTypeBracketStack;
      const AStartIndex: Integer; const ARaiseOnBracketError: Boolean;
      const ALeftShift: TTypeLeftShiftReading;
      out ASkippedStart: Integer): TTypeScannerStepResult;
    function TryStepTypeTokenRangeExpression(var AStack: TTypeBracketStack;
      var AIndex: Integer; const AStartIndex, ALastIndex: Integer;
      const ACheckMode: TTypeExpressionCheckMode;
      const ARaiseOnBracketError: Boolean;
      out AOutcome: TTypeScannerStepResult): Boolean;
    function IsFunctionTypeParameterList(const AStartIndex,
      AEndIndex: Integer): Boolean;
    procedure ValidateTypeSyntaxTokens(const AStartIndex, AEndIndex: Integer;
      const AInExpression: Boolean = False);
    procedure RecordTypeDefault(const AStartIndex, AEndIndex: Integer);
    procedure RaiseCallAfterFieldType;
    procedure CheckTypeGrammar(const AStartIndex, AEndIndex: Integer;
      const AContext: TGocciaTypeGrammarContext);
    procedure RaiseTypeGrammarFault(const AStartIndex, AEndIndex: Integer;
      const AContext: TGocciaTypeGrammarContext);
    procedure RaiseEarlierTypeGrammarFault(const AStartIndex,
      AEndIndex: Integer; const AContext: TGocciaTypeGrammarContext;
      const ALine, AColumn: Integer);
    function IsPredicateTargetToken(const AToken: TGocciaToken): Boolean;
    function IsTypeEntityOrMemberName(const ATokenIndex,
      ATypeStartIndex: Integer): Boolean;
    function IsReturnTypeStart(const ATokenIndex,
      ATypeStartIndex: Integer; const ACloseParenIndex: Integer = -1;
      const AOpenParenIndex: Integer = -1): Boolean;
    function IsAssertsTarget(const ATokenIndex,
      ATypeStartIndex: Integer): Boolean;
    function IsReturnTypePredicateTarget(const ATokenIndex,
      ATypeStartIndex: Integer; const ANext: TGocciaToken;
      const ACloseParenIndex: Integer = -1;
      const AOpenParenIndex: Integer = -1): Boolean;
    function IsMappedTypeIn(const ATokenIndex,
      ATypeStartIndex: Integer): Boolean;
    function IsTypeParameterModifier(const ATokenIndex,
      ATypeStartIndex: Integer; const ANext: TGocciaToken;
      const AInTypeParameters: Boolean): Boolean;
    function CanStartAbstractConstructorType(const ATokenIndex,
      ATypeStartIndex: Integer; const ANext: TGocciaToken;
      const ACloseParenIndex: Integer = -1;
      const AOpenParenIndex: Integer = -1): Boolean;
    function TypeTokenExpectsOperandCore(const ATokenIndex,
      ATypeStartIndex: Integer; const ANext: TGocciaToken;
      const AInTypeParameters: Boolean;
      const ACloseParenIndex, AOpenParenIndex: Integer): Boolean;
    function TypeTokenExpectsOperand(const ATokenIndex,
      ATypeStartIndex: Integer; const ANext: TGocciaToken;
      const AInTypeParameters: Boolean = False;
      const ACloseParenIndex: Integer = -1;
      const AOpenParenIndex: Integer = -1): Boolean;
    function TypeTokenEndsType(const ATokenIndex, ATypeStartIndex: Integer;
      const ANext: TGocciaToken; const AClosedTypeArguments,
      AInTypeParameters: Boolean; const ACloseParenIndex: Integer = -1;
      const AOpenParenIndex: Integer = -1): Boolean;
    function DotContinuesAcrossLineBreak(
      const ALexicalGoal: TGocciaLexicalGoal): Boolean;
    function ClosesLeadingTypeParameters(const ATokenIndex,
      ATypeStartIndex: Integer): Boolean;
    function TakesConstraintAcrossLineBreak(const ATokenIndex,
      ATypeStartIndex: Integer): Boolean;
    function TypeContinuesAcrossLineBreak(const ATokenIndex,
      ATypeStartIndex: Integer; const AClosesImportType: Boolean;
      const ALexicalGoal: TGocciaLexicalGoal): Boolean;
    function CollectExpressionTypeAnnotation(
      const AForTarget: Boolean = False): string;
    function CollectGenericParameters(
      const ARaiseOnBracketError: Boolean = True): string; overload;
    function CollectGenericParameters(
      out ATypeRanges: TGocciaTypeRangeArray): string; overload;
    { What the parse records of type syntax it erases (ADR 0172): the tokens
      from AStartIndex up to AEndIndex read as ASyntax, or nil when the parse
      does not record type ranges. Called once the parse, or the probe that
      collected them, has decided the tokens are type syntax. The reader
      never raises, so it cannot fail a probe either. }
    function TypeRangesBetween(const ASyntax: TGocciaTypeSyntax;
      const AStartIndex, AEndIndex: Integer): TGocciaTypeRangeArray;
    function TryCollectNewExpressionTypeArguments(
      out ATypeArguments: TGocciaTypeRangeArray;
      const AStarts: TGocciaTypeArgumentStarts = nil): Boolean;
    function TryCollectCallExpressionTypeArguments(
      out ATypeArguments: TGocciaTypeRangeArray;
      out AInstantiation: Boolean;
      const AArgumentsOnly: Boolean = False;
      const AStarts: TGocciaTypeArgumentStarts = nil): Boolean;
    function TrySkipElementTypeArguments(
      out ATypeArguments: TGocciaTypeRangeArray): Boolean;
    function FollowsPreprocessorText: Boolean;
    function SkipToGenericArrowParameters(
      out AGenericParametersEnd: Integer): Boolean;
    function IsGenericArrowFunctionAfterAwait: Boolean;
    function TryParseGenericArrowFunction(
      out AExpression: TGocciaExpression;
      const AAsyncToken: TGocciaToken = nil): Boolean;
    function ParseDefiniteAssignmentAssertion(
      const AIsConst: Boolean): Boolean;
    procedure RejectDefiniteAssignmentWithoutAnnotation;
    procedure SkipUntilSemicolon(
      const AMode: TSkipSemicolonMode = ssmTypeDeclaration);
    procedure SkipToGroupClose(const AOpenType, ACloseType: TGocciaTokenType;
      const ABlock, AKindFollowsAsync: Boolean);
    procedure SkipBlock;
    procedure SkipBalancedParens(const AKindFollowsAsync: Boolean = False);
    procedure SkipStatementOrBlock;
    procedure SkipTemplateLiteral;
    procedure SkipTemplateAsGroups;
    function TrySkipTemplateLiteral: Boolean;
    function SkipTypeArgumentList(
      const AStarts: TGocciaTypeArgumentStarts): TGocciaTypeArgumentUses;
    function CanFollowConstructorTypeArguments(const AGreater,
      AFollower: TGocciaToken): Boolean;
    function CanFollowInstantiationTypeArguments(const AGreater,
      AFollower: TGocciaToken): Boolean;
    function TryReadTypeArgumentList(const AUses: TGocciaTypeArgumentUses;
      const AStarts: TGocciaTypeArgumentStarts;
      out ATypeArguments: TGocciaTypeRangeArray;
      out AUse: TGocciaTypeArgumentUse): Boolean;
    procedure SkipUnsupportedFunctionSignature(
      const AIsAsync: Boolean = False);
    // Centralized 'async function' check: enforces same-line constraint,
    // handles disabled-mode fallback.  Call after consuming the 'async' token.
    function TryConsumeAsyncFunction(
      const AAsyncLine, AAsyncColumn: Integer): TAsyncFunctionCheck;
    function IsTypeOnlySpecifierModifier: Boolean;
    procedure SkipInterfaceDeclaration;
    procedure RaiseSyntaxErrorAtCursor(const AMessage, ASuggestion: string);
    procedure RaiseSlashNotTypeSyntax;
    procedure RaiseOperatorAfterType(const AStartIndex, APreviousIndex: Integer);
    procedure SkipDeclarationTypeList(var ABracketStack: TTypeBracketStack;
      const AStartIndex: Integer);
    procedure SkipHeritageNameList(var ABracketStack: TTypeBracketStack;
      const AStartIndex: Integer; const AAfterKeywordMessage,
      ANameSuggestion, AEndMessage, AEndSuggestion,
      AExtendsSuggestion: string);
    procedure SkipBracedBody;
    function IsTypeDeclaration(const ANextTokens, ALaterLineTokens,
      AAfterWordNameTokens: TTypeTokenSet;
      const AAfterExportDefault: Boolean = False): Boolean;
    function StartsTypeAliasStatement: Boolean;
    procedure SkipTypeAliasDeclaration;
    function StartTypeAliasAngleWalk(
      const AFirstIndex: Integer): TTypeAliasAngleWalk;
    procedure WalkTypeAliasAngles(var AWalk: TTypeAliasAngleWalk;
      const ALastIndex: Integer);
    function StartsInterfaceStatement: Boolean;
    function StartsNamespaceStatement: Boolean;
    function NamespaceDeclaration: TGocciaNamespaceDeclaration;
    procedure NamespaceBodyStatement(const AWritten,
      ABody: TObjectList<TGocciaASTNode>);
    function IsAmbientDeclarationStart: Boolean;
    procedure RequireAmbientDeclarationName(const ANameIndex: Integer;
      const AMessage, ASuggestion: string);
    procedure SkipAmbientClassExtendsExpression;
    procedure SkipAmbientClass(const AAllowAnonymous: Boolean);
    procedure SkipAmbientDeclaration;
    function MatchAbstractClassModifier: Boolean;
    function ExportedOverloadOr(const AStatement: TGocciaStatement;
      const ALine, AColumn: Integer): TGocciaStatement;

    function BitwiseOr: TGocciaExpression;
    function BitwiseXor: TGocciaExpression;
    function BitwiseAnd: TGocciaExpression;
    function Equality: TGocciaExpression;
    function Comparison: TGocciaExpression;
    function ComparisonSlow: TGocciaExpression;
    function ComparisonTail(const ALeft: TGocciaExpression): TGocciaExpression;
    function Shift: TGocciaExpression;
    function Addition: TGocciaExpression;
    function Multiplication: TGocciaExpression;
    function Exponentiation: TGocciaExpression;
    // A BinaryExpression whose operands are checked: an arrow function or
    // a yield is an AssignmentExpression, never an operand of an operator.
    function MakeBinary(const ALeft: TGocciaExpression;
      const AOperator: TGocciaTokenType; const ARight: TGocciaExpression;
      const ASpan: TGocciaSourceSpan): TGocciaExpression;
    procedure RejectAssignmentOnlyOperand(const AOperand: TGocciaExpression);
    function Unary: TGocciaExpression;
    function UnarySlow: TGocciaExpression;
    function Call: TGocciaExpression;
    function CallTail(const ACallee: TGocciaExpression): TGocciaExpression;
    function ParseTaggedTemplate(const ATag: TGocciaExpression;
      const ATemplateToken: TGocciaToken): TGocciaTaggedTemplateExpression;
    function ParseTemplateLiteral(const AToken: TGocciaToken): TGocciaExpression;
    function ConsumeTemplateContinuation: TGocciaToken;
    function ParseImportCallExpression(const AToken: TGocciaToken;
      const APhase: TGocciaImportCallPhase): TGocciaImportCallExpression;
    function Primary: TGocciaExpression;
    function PrimarySlow: TGocciaExpression;
    function ArrayLiteral: TGocciaExpression;
    function ObjectLiteral: TGocciaExpression;
    function ArrowFunction(const AIsAsync: Boolean = False;
      const AStart: TGocciaToken = nil): TGocciaExpression;
    function Assignment: TGocciaExpression;
    function AssignmentInheritingConsequentDepth: TGocciaExpression;
    function UnguardedAssignment: TGocciaExpression;
    function ParseYieldExpression: TGocciaExpression;
    function UnguardedAssignmentRest(const ALeft: TGocciaExpression): TGocciaExpression;
    function AssignmentAllowIn: TGocciaExpression;
    function AssignmentNoIn: TGocciaExpression;
    function ExpressionAllowIn: TGocciaExpression;
    function ExpressionNoIn: TGocciaExpression;
    function ClassExpression(const AStart: TGocciaToken = nil): TGocciaExpression;

    // Statement parsing
    // These return the base TGocciaStatement type; narrowing to specific subtypes
    // (e.g., TGocciaIfStatement) would improve type safety but requires updating all callers.
    function Statement: TGocciaStatement;
    function UnguardedStatement: TGocciaStatement;
    function StatementWithoutDirectLabels: TGocciaStatement;
    function IterationBodyStatement: TGocciaStatement;
    function IsLabelledFunctionDeclaration(
      const AStatement: TGocciaStatement): Boolean;
    procedure RejectLabelledFunctionStatementBody(
      const AStatement: TGocciaStatement; const ALine, AColumn: Integer);
    procedure RejectFunctionStatementBody(
      const AStatement: TGocciaStatement; const ALine, AColumn: Integer);
    function DeclarationStatement: TGocciaStatement;
    function ExpressionStatement: TGocciaStatement;
    function BlockStatement(const AFunctionsAreVar: Boolean = False): TGocciaBlockStatement;
    function IfStatement: TGocciaStatement;
    function VarStatement: TGocciaStatement;
    function ForStatement: TGocciaStatement;
    function TargetForForHead: TGocciaExpression;
    function ForHeadStartsWithAwaitOperator(const ALine, AColumn,
      AHeadStart: Integer): Boolean;
    function ScansAsForInInitializerHead: Boolean;
    function UsingStatementNoIn: TGocciaStatement;
    function UsingOfIsDeclaredWithInitializer: Boolean;
    function ForHeadHasOwnSemicolon(const AFrom: Integer;
      const AAfterOperand, AFromDivides: Boolean): Boolean;
    function ForHeadStartsWithAwaitUsingAndToken(const AAt: Integer): Boolean;
    procedure RefuseForHead(const AToken: TGocciaToken);
    procedure RefuseForAwaitHead(const AAt: Integer;
      const ARefusal: TForHeadRefusal; const AAfterOperand,
      AFromDivides: Boolean; const AHeadStart: Integer);
    procedure RefuseMalformedForHead(const AAt: Integer;
      const ARefusal: TForHeadRefusal; const AHeadStart: Integer);
    procedure RaiseForTraditionalHeadError(const AErrorSuggestion: string;
      const ALine, AColumn, AHeadStart, ARefuseAt: Integer;
      const ARefusal: TForHeadRefusal; const AAfterOperand, AFromDivides: Boolean;
      const AFeatureOff: Boolean);
    function ReadTraditionalForHead(const ALine, AColumn, AWarningsBefore,
      AHeadStart: Integer; const ASeed: TGocciaExpression;
      const ARefuseAt: Integer; const ARefusal: TForHeadRefusal;
      const AAfterOperand, AFromDivides: Boolean): TGocciaStatement;
    function ReadTraditionalDeclarationHead(const ALine, AColumn,
      AWarningsBefore, AHeadStart, ADeclLine, ADeclColumn: Integer;
      const AIsConst, AIsVar: Boolean; const AFirstName: string;
      const AFirstNameOffset: Integer;
      const AFirstPattern: TGocciaDestructuringPattern;
      const AAfterFirstBinding, AVarLine, AVarColumn: Integer): TGocciaStatement;
    function FinishTraditionalForHead(const ALine, AColumn, AWarningsBefore,
      AHeadStart: Integer; const AInit: TGocciaStatement;
      const AVarLine, AVarColumn: Integer): TGocciaStatement;
    function SkipUnsupportedLoop(const AMessage, ASuggestion: string;
      const ALine, AColumn, AHeadStart: Integer): TGocciaStatement;
    function ReadsTraditionalForHeads: Boolean; inline;
    function ReadsForInHeads: Boolean; inline;
    function ReadsVarForHeads: Boolean; inline;
    function SkipLoopReadWhole(const AKindEnabled: Boolean;
      const AKindMessage, AKindSuggestion: string;
      const ALine, AColumn, AVarLine, AVarColumn,
      AWarningsBefore: Integer): TGocciaStatement;
    function LooksLikeForInInitializerHead: Boolean;
    function WhileStatement: TGocciaStatement;
    function DoWhileStatement: TGocciaStatement;
    function WithStatement: TGocciaStatement;
    { AStartLine/AStartColumn name the declaration's first token when it is
      not the 'function' keyword — `async function` starts one token earlier,
      and both the node's span and Function.prototype.toString have to say so. }
    function FunctionStatement(const AIsAsync: Boolean = False;
      const AIsGenerator: Boolean = False;
      const AStartLine: Integer = 0;
      const AStartColumn: Integer = 0): TGocciaStatement;
    function ReturnStatement: TGocciaStatement;
    function ThrowStatement: TGocciaStatement;
    function TryStatement: TGocciaStatement;
    procedure EnsureMethodParameterList(const AAllowTypeParameters: Boolean);
    function ClassMethod(const AIsStatic: Boolean = False; const AIsAsync: Boolean = False; const AIsGenerator: Boolean = False): TGocciaClassMethod;
    function ClassMethodImpl(const AIsStatic: Boolean; const AIsAsync: Boolean; const AIsGenerator: Boolean): TGocciaClassMethod;
    function ClassDeclaration(
      const AStart: TGocciaToken = nil): TGocciaStatement;
    function DecoratedClassDeclaration(const ADecorators: TGocciaDecoratorList;
      const AStart: TGocciaToken): TGocciaStatement;
    function ParseDecorators(
      const AInClassBody: Boolean = False): TGocciaDecoratorList;
    function ParseDecoratorExpression(
      const AInClassBody: Boolean): TGocciaExpression;
    function EnumDeclaration: TGocciaStatement;
    function ImportDeclaration: TGocciaStatement;
    function ExportDeclaration(
      const ALeadingDecorators: TGocciaDecoratorList;
      const ALeadingStart: TGocciaToken): TGocciaStatement;
    function CollectImplementsClause: string;
    function ParseClassBody(const AClassName: string): TGocciaClassDefinition;
    function ParseClassBodyImpl(const AClassName: string): TGocciaClassDefinition;
    function UsingStatement: TGocciaStatement;
    function SwitchStatement: TGocciaStatement;
    function BreakStatement: TGocciaStatement;
    function ContinueStatement: TGocciaStatement;
    function LabeledStatement: TGocciaStatement;
    function ParseProgram: TGocciaProgram;
    function ParseInArena: TGocciaProgram;
    procedure BeginProfiledFunction(const ALine, AColumn: Integer);
    procedure EndProfiledFunction;
  public
    constructor Create(const ATokens: TGocciaTokenList;
      const AFileName: string; const ASourceLines: TStringList);
    constructor CreateFromLexer(const ALexer: TGocciaLexer;
      const AFileName: string; const ASourceLines: TStringList);
    destructor Destroy; override;
    function Parse: TGocciaProgram;
    function ParseUnchecked: TGocciaProgram;
    function ParseWithPrivateNames(const ADeclaredNames: TStrings): TGocciaProgram;
    function ParseExpressionUnchecked: TGocciaExpression;
    { Skips the function bodies ASkipper chooses: each becomes a
      TGocciaLazyFunctionBody (a host's lazy compilation; the host has checked
      the bodies' syntax itself) }
    procedure SetFunctionBodySkipper(const ASkipper: TGocciaFunctionBodySkipper;
      const AData: Pointer);
    { Parses as strict mode code from the start: a function of strict code
      that a host parses on its own }
    procedure SetStrictMode(const AStrict: Boolean);
    { Parses as the body of an async function or a generator from the
      start: code of such a function that a host parses on its own }
    procedure SetFunctionContext(const AAsync, AGenerator: Boolean);
    { Skips the checks for early errors that only reject a source (reserved
      words, duplicate and conflicting bindings, parameter restrictions): a
      host whose own pre-parse already checked this source for every early
      error }
    procedure SetEarlyErrorsChecked(const AChecked: Boolean);
    { Where the type arguments of a `new` expression end that open at AOffset,
      the 0-based offset of a '<': the offset after their '>', or -1 when
      they do not read as a list, so the '<' compares, or the lexer refuses
      what follows. For a preprocessor that has to know before there is a
      parse: it asks a parser of its own, on a lexer over its input, which
      moves to AOffset. }
    function NewTypeArgumentsEnd(const AOffset: Integer): Integer;
    function Expression: TGocciaExpression;
    function AtEnd: Boolean;
    function GetWarning(const AIndex: Integer): TGocciaParserWarning; {$IFDEF FPC}inline;{$ENDIF}
    procedure ApplyOptions(const AOptions: TGocciaParserOptions);
    function Options: TGocciaParserOptions;
    property WarningCount: Integer read FWarningCount;
    { The map of the preprocessor that rewrote the source, if one did. The
      JSX transformer writes an element's type arguments after the call it
      writes, so a '<' after text it wrote opens type arguments in any file
      (TryCollectCallExpressionTypeArguments). }
    property PreprocessorOriginMap: TGocciaOriginMap
      read FPreprocessorOriginMap write FPreprocessorOriginMap;
    { With DetectModuleGoal: whether the last Parse found a top-level import
      or export declaration, so the source is a Module. }
    property AmbiguousTopLevelAwait: Boolean read FAmbiguousTopLevelAwait;
    { Whether the last Parse met a top-level await expression, the await that
      makes detection settle on Module (ADR 0140). A top-level for await or
      await using sets HasTopLevelAwait on the program and
      TopLevelAwaitStatement, not this. }
    property TopLevelAwaitExpression: Boolean read FTopLevelAwaitExpression;
    { Whether the last Parse met a for await statement, an await using
      declaration or a for (await using …) head outside functions and class
      bodies, a top-level block's included (CheckAwaitStatement): top-level
      await, [+Await] grammar only, which settles a detected entry on Module
      (SettleDetectedModuleGoal; ADR 0230). }
    property TopLevelAwaitStatement: Boolean read FTopLevelAwaitStatement;
    property ModuleSyntaxDetected: Boolean read FModuleSyntaxDetected;
    property ModuleDeclarationStart: TGocciaModuleDeclarationStart
      read FModuleDeclarationStart;
  end;

implementation

uses
  Math,
  SysUtils,

  Goccia.AST.BindingPatterns,
  Goccia.ClassMask,
  Goccia.Constants,
  Goccia.Constants.PropertyNames,
  Goccia.Error,
  Goccia.Error.Messages,
  Goccia.Error.Suggestions,
  Goccia.FileExtensions,
  Goccia.Keywords.Contextual,
  Goccia.Keywords.Reserved,
  Goccia.NativeLimits,
  Goccia.NativeStackBounds,
  Goccia.NumericText,
  Goccia.StringBuffer,
  Goccia.TextEncoding,
  Goccia.TextSemantics,
  Goccia.ThreadState;

function IsInOptionalChain(AExpr: TGocciaExpression): Boolean; forward;

// Terminators for the return-type annotation in the speculative arrow-function
// probe (`(params) : Type => body`).
//
// The probe reaches this point for a plain parenthesized expression followed by
// a colon too — which is exactly a ternary with a parenthesized consequent,
// `cond ? (x) : y`. With only '=>' as a terminator the collector scanned past
// the end of the statement looking for an arrow, found an unrelated one later
// in the file, and concluded the ternary was an arrow function; the conditional
// then reported a missing ':'. None of the tokens below can appear at depth 0
// inside a real return type, so they bound the probe to its own expression:
// ';' and ',' end the annotation, and ')' ']' '}' are unbalanced closers that
// prove the scan has left the construct it started in. '?' and ':' are
// deliberately absent so conditional return types still collect whole.
const
  ARROW_RETURN_TYPE_TERMINATORS: array[0..5] of TGocciaTokenType = (
    gttArrow, gttSemicolon, gttComma,
    gttRightParen, gttRightBracket, gttRightBrace);

const
  SWithStatementNeedsNonStrictMode =
    '''with'' statements require --compat-non-strict-mode';
  SSuggestWithStatementNonStrictMode =
    'Use explicit property access, or enable --compat-non-strict-mode';
  SUnexpectedEvalOrArgumentsInStrictMode =
    'Unexpected eval or arguments in strict mode';
  SDecoratorGrammar = 'A decorator is a name, names joined by ".", one ' +
    'call of them, or an expression in parentheses';
  // The tokens that start an operand of await, apart from names, `<` and a
  // regular expression: those that cannot follow a variable named `await` on
  // its line, and those that go on with the expression after such a name.
  AWAIT_OPERAND_ONLY_TOKENS = [gttNumber, gttBigInt, gttString, gttTrue,
    gttFalse, gttNull, gttThis, gttSuper, gttNew, gttFunction, gttClass,
    gttImport, gttLeftBrace, gttTypeof, gttVoid, gttBitwiseNot, gttDelete,
    gttHash, gttAt];
  AWAIT_OPERAND_OR_NAME_TAIL_TOKENS = [gttLeftParen, gttLeftBracket,
    gttTemplate, gttTemplateHead, gttPlus, gttMinus, gttIncrement,
    gttDecrement, gttNot];
  SAwaitInFunctionParameters =
    'await is not allowed in function parameters';
  SForHeadNeedsOfOrIn =
    'Expected "of" or "in" after the left-hand side of a for loop';
  SSuggestForOfHead =
    'Use ''for (const item of iterable)''';
  SForAwaitHeadNeedsOf =
    'Expected "of" after the left-hand side of a for await loop';
  STraditionalForLoopsDisabled =
    'Traditional ''for(;;)'' loops are not supported by default in GocciaScript';
  SSuggestTraditionalForLoops =
    'Use for...of/array methods, or enable --compat-traditional-for-loop';
  SForInLoopsDisabled =
    '''for...in'' loops are not supported by default in GocciaScript';
  SSuggestForInLoops =
    'Use Object.keys()/Object.entries() with for...of, or enable --compat-for-in-loop';
  SVarDeclarationsDisabled =
    '''var'' declarations are not supported in GocciaScript';
  SSuggestLetOrConst = 'Use ''let'' or ''const'' instead';

type
  TGocciaTokenTypeSet = set of TGocciaTokenType;
  // Source lines only feed error messages; building them is a pass over the
  // whole source, so validators that may raise get them on demand.
  TGocciaSourceLinesFunc = function: TStringList of object;

const
  INITIAL_SCAN_BRACKET_CAPACITY = 32;

  // ES2026 §13.15 Assignment Operators (all sixteen assignment tokens).
  ASSIGNMENT_OPERATOR_TOKENS = [
    gttAssign, gttPlusAssign, gttMinusAssign, gttStarAssign, gttSlashAssign,
    gttPercentAssign, gttPowerAssign, gttNullishCoalescingAssign,
    gttLogicalAndAssign, gttLogicalOrAssign,
    gttBitwiseAndAssign, gttBitwiseOrAssign, gttBitwiseXorAssign,
    gttLeftShiftAssign, gttRightShiftAssign, gttUnsignedRightShiftAssign];

  // The tokens that can name a type alias, an interface, a namespace, a
  // module or an ambient enum, class or function: every word TypeScript takes
  // as an identifier there. `as`, `from`, `static` and `let` are such words
  // with token types of their own.
  DECLARED_NAME_TOKENS: TGocciaTokenTypeSet = [gttIdentifier, gttAs, gttFrom,
    gttStatic, gttLet];

  // What goes on a declaration after its name and any type parameters: `=`
  // after a type alias's, and the body or `extends` after an interface's.
  // Where a caller passes one of these, IsTypeDeclaration asks for one of its
  // tokens after a name that is `as`, `from`, `let` or `static`.
  AFTER_ALIAS_NAME_TOKENS: TGocciaTokenTypeSet = [gttAssign];
  AFTER_INTERFACE_NAME_TOKENS: TGocciaTokenTypeSet = [gttLeftBrace,
    gttExtends];

  // What ends the type of an `as` or `satisfies` assertion
  // (CollectExpressionTypeAnnotation).
  ASSERTED_TYPE_TERMINATORS: array[0..46] of TGocciaTokenType = (
    gttSemicolon, gttComma, gttRightParen, gttRightBracket, gttRightBrace,
    gttColon, gttQuestion, gttAnd, gttOr, gttNullishCoalescing,
    gttPlus, gttMinus, gttStar, gttSlash, gttPercent, gttPower,
    gttLess, gttLessEqual, gttGreater, gttGreaterEqual,
    gttLeftShift, gttRightShift, gttUnsignedRightShift, gttBitwiseXor,
    gttEqual, gttNotEqual, gttLooseEqual, gttLooseNotEqual,
    gttAssign, gttPlusAssign, gttMinusAssign, gttStarAssign, gttSlashAssign,
    gttPercentAssign, gttPowerAssign, gttLeftShiftAssign, gttRightShiftAssign,
    gttUnsignedRightShiftAssign, gttBitwiseAndAssign, gttBitwiseOrAssign,
    gttBitwiseXorAssign, gttNullishCoalescingAssign,
    gttLogicalAndAssign, gttLogicalOrAssign, gttInstanceof, gttIn, gttAs);

  // What makes type arguments a call's or a tagged template's: a '(' or a
  // template after them. A class's `extends` expression, ambient or not, goes
  // on past type arguments only before one of these (#3115).
  CALL_TYPE_ARGUMENT_FOLLOWERS: TGocciaTokenTypeSet = [gttLeftParen,
    gttTemplate, gttTemplateHead];

  // The tokens that start an expression in TypeScript's isStartOfExpression,
  // less '(', '[', a template, '<', '+', '-' and '/', which the type argument
  // follower rules weigh apart (CanFollowConstructorTypeArguments).
  TYPESCRIPT_EXPRESSION_STARTS = [gttNumber, gttBigInt, gttString,
    gttRegex, gttTrue, gttFalse, gttNull, gttIdentifier, gttLet, gttStatic,
    gttFrom, gttClass, gttNew, gttThis, gttSuper, gttImport, gttFunction,
    gttTypeof, gttVoid, gttDelete, gttNot, gttBitwiseNot, gttIncrement,
    gttDecrement, gttSlashAssign, gttLeftBrace, gttHash, gttAt];

  // What a `/` scans as: an operator under the Div goal, a regular expression
  // under the RegExp goal (AsksAsOperator).
  SLASH_TOKENS: TGocciaTokenTypeSet = [gttSlash, gttSlashAssign, gttRegex];

  // The operators of an expression that continue no type, which a committed
  // annotation refuses after a complete type (CollectTypeAnnotationTokens).
  // `<`, `>` and the shifts are type brackets, `=` ends an annotation, and `-`
  // can sign a literal type, but not after a complete one.
  OPERATORS_AFTER_NO_TYPE: TGocciaTokenTypeSet = [gttPlus, gttMinus, gttStar,
    gttSlash, gttSlashAssign, gttPercent, gttPower, gttEqual, gttNotEqual,
    gttLooseEqual, gttLooseNotEqual, gttLessEqual, gttAnd, gttOr,
    gttNullishCoalescing, gttBitwiseXor, gttIncrement, gttDecrement,
    gttPlusAssign, gttMinusAssign, gttStarAssign, gttPercentAssign,
    gttPowerAssign, gttNullishCoalescingAssign, gttLogicalAndAssign,
    gttLogicalOrAssign, gttBitwiseAndAssign, gttBitwiseOrAssign,
    gttBitwiseXorAssign];

{ TGocciaPrivateClassContext }

constructor TGocciaPrivateClassContext.Create;
begin
  inherited Create;
  FDeclaredNames := TUnicodeStringList.Create;
end;

destructor TGocciaPrivateClassContext.Destroy;
begin
  FDeclaredNames.Free;
  inherited;
end;

function TGocciaPrivateClassContext.DeclarationNameOf(
  const AEntry: string): string;
var
  FirstSep, SecondSep: Integer;
begin
  FirstSep := Pos(':', AEntry);
  SecondSep := Pos(':', Copy(AEntry, FirstSep + 1, MaxInt));
  if SecondSep > 0 then
    SecondSep := SecondSep + FirstSep;
  if SecondSep > 0 then
    Result := Copy(AEntry, SecondSep + 1, MaxInt)
  else
    Result := AEntry;
end;

function TGocciaPrivateClassContext.DeclarationKindOf(
  const AEntry: string): TGocciaPrivateNameDeclarationKind;
begin
  if AEntry = '' then
    Exit(pndField);
  case AEntry[1] of
    '1': Result := pndMethod;
    '2': Result := pndGetter;
    '3': Result := pndSetter;
  else
    Result := pndField;
  end;
end;

function TGocciaPrivateClassContext.DeclarationStaticOf(
  const AEntry: string): Boolean;
begin
  Result := (Length(AEntry) >= 3) and (AEntry[3] = '1');
end;

function TGocciaPrivateClassContext.IsAccessorPair(
  const AExistingKind, ANewKind: TGocciaPrivateNameDeclarationKind;
  const AExistingStatic, ANewStatic: Boolean): Boolean;
begin
  Result := (AExistingStatic = ANewStatic) and
    (((AExistingKind = pndGetter) and (ANewKind = pndSetter)) or
     ((AExistingKind = pndSetter) and (ANewKind = pndGetter)));
end;

function TGocciaPrivateClassContext.DeclareName(const AName: string;
  const AKind: TGocciaPrivateNameDeclarationKind;
  const AIsStatic: Boolean): Boolean;
var
  Entry: string;
  I: Integer;
begin
  // The search reads every name the class declared so far, as many as its
  // source has: a look at the run's limits at each call (Goccia.NativeLimits).
  CheckCompileLimitsNow;
  for I := 0 to FDeclaredNames.Count - 1 do
    if DeclarationNameOf(FDeclaredNames[I]) = AName then
    begin
      if IsAccessorPair(DeclarationKindOf(FDeclaredNames[I]), AKind,
        DeclarationStaticOf(FDeclaredNames[I]), AIsStatic) then
        Continue;
      Exit(False);
    end;

  Entry := Chr(Ord('0') + Ord(AKind)) + ':' +
    Chr(Ord('0') + Ord(AIsStatic)) + ':' + AName;
  FDeclaredNames.Add(Entry);
  Result := True;
end;

procedure TGocciaPrivateClassContext.AddReference(const AName: string; const ALine, AColumn: Integer);
var
  Index: Integer;
begin
  Index := Length(FReferences);
  SetLength(FReferences, Index + 1);
  FReferences[Index].Name := AName;
  FReferences[Index].Line := ALine;
  FReferences[Index].Column := AColumn;
end;

function TGocciaPrivateClassContext.HasDeclaration(const AName: string): Boolean;
var
  I: Integer;
begin
  // as DeclareName: a search of every declared name, a look at the limits
  CheckCompileLimitsNow;
  for I := 0 to FDeclaredNames.Count - 1 do
    if DeclarationNameOf(FDeclaredNames[I]) = AName then
      Exit(True);
  Result := False;
end;

function TGocciaPrivateClassContext.ReferenceCount: Integer;
begin
  Result := Length(FReferences);
end;

function TGocciaPrivateClassContext.GetReference(const AIndex: Integer): TGocciaPrivateNameReference;
begin
  Result := FReferences[AIndex];
end;

constructor TGocciaParser.Create(const ATokens: TGocciaTokenList;
  const AFileName: string; const ASourceLines: TStringList);
begin
  FTokens := ATokens;
  // No lexer: an enum's string-literal member names bind nothing in later
  // initializers (EnumDeclaration asks the lexer which names are identifiers).
  FLexer := nil;
  FCompileProfile := TGocciaCompileProfiler.Instance;
  FFileName := AFileName;
  FAllowsTypeScriptOnlySyntax := IsTypeScriptFileName(AFileName);
  FIsTSXFile := SameText(ExtractFileExt(AFileName), EXT_TSX);
  FSourceLinesField := ASourceLines;
  FCurrent := 0;
  FWarningCount := 0;
  FInAsyncFunction := 0;
  FStaticBlockFunctionDepth := -1;
  FNamespaceBodyFunctionDepth := -1;
  FPlainArrowParamFunctionDepth := -1;
  FInClassFieldInitializer := False;
  FClassFieldInitializerFunctionDepth := -1;
  FParameterListFunctionDepth := -1;
  FSuperPropertyAllowed := True;
  FInGeneratorFunction := 0;
  FFunctionDepth := 0;
  FHasTopLevelAwait := False;
  FPrivateClassContexts := TObjectList<TGocciaPrivateClassContext>.Create(True);
  FActiveLabels := TUnicodeStringList.Create;
  FActiveIterationLabels := TUnicodeStringList.Create;
  FDirectLabelStart := -1;
  FBareNewEnd := -1;
  FAllowInExpression := True;
  FConditionalConsequentDepth := 0;
  FGenericFunctionTypeHeadDepth := 0;
  FGenericFunctionTypeHeadOuter := -1;
  FGenericFunctionTypeHeadLimitFor := -1;
end;

function TGocciaParser.GetSourceLinesLazily: TStringList;
begin
  if not Assigned(FSourceLinesField) and Assigned(FLexer) then
    FSourceLinesField := FLexer.SourceLines;
  Result := FSourceLinesField;
end;

constructor TGocciaParser.CreateFromLexer(const ALexer: TGocciaLexer;
  const AFileName: string; const ASourceLines: TStringList);
begin
  FTokens := ALexer.Tokens;
  FLexer := ALexer;
  FGivenBackIndex := -1;
  FCompileProfile := TGocciaCompileProfiler.Instance;
  FFileName := AFileName;
  FAllowsTypeScriptOnlySyntax := IsTypeScriptFileName(AFileName);
  FIsTSXFile := SameText(ExtractFileExt(AFileName), EXT_TSX);
  FSourceLinesField := ASourceLines;
  FCurrent := 0;
  FWarningCount := 0;
  FInAsyncFunction := 0;
  FStaticBlockFunctionDepth := -1;
  FNamespaceBodyFunctionDepth := -1;
  FPlainArrowParamFunctionDepth := -1;
  FInClassFieldInitializer := False;
  FClassFieldInitializerFunctionDepth := -1;
  FParameterListFunctionDepth := -1;
  FSuperPropertyAllowed := True;
  FInGeneratorFunction := 0;
  FFunctionDepth := 0;
  FHasTopLevelAwait := False;
  FPrivateClassContexts := TObjectList<TGocciaPrivateClassContext>.Create(True);
  FActiveLabels := TUnicodeStringList.Create;
  FActiveIterationLabels := TUnicodeStringList.Create;
  FDirectLabelStart := -1;
  FBareNewEnd := -1;
  FAllowInExpression := True;
  FConditionalConsequentDepth := 0;
  FGenericFunctionTypeHeadDepth := 0;
  FGenericFunctionTypeHeadOuter := -1;
  FGenericFunctionTypeHeadLimitFor := -1;
end;

function TGocciaParser.SourceSpanAtPosition(const ALine,
  AColumn: Integer): TGocciaSourceSpan;
var
  EndOffset, Offset: Integer;
begin
  { Span construction must not call Peek: scanning lookahead under the default
    lexical goal can consume a goal-sensitive slash before its caller selects
    the correct InputElement grammar. Previous already carries the canonical
    source-coordinate resolver. }
  Offset := Previous.Span.OffsetAtPosition(ALine, AColumn);
  if Offset < 0 then
    Exit(TGocciaSourceSpan.Empty);

  EndOffset := Previous.Span.EndOffset;
  if EndOffset < Offset then
    EndOffset := Offset;
  Result := Previous.Span.InSameSource(Offset, EndOffset);
end;

{ The span from AToken's start to the end of the last token consumed: what
  SourceSpanAtPosition(AToken.StartLine, AToken.Column) gives, without working
  out a line and column only to turn them back into an offset. }
function TGocciaParser.SourceSpanFromToken(
  const AToken: TGocciaToken): TGocciaSourceSpan;
var
  EndOffset: Integer;
begin
  EndOffset := Previous.Span.EndOffset;
  if EndOffset < AToken.Span.StartOffset then
    EndOffset := AToken.Span.StartOffset;
  Result := Previous.Span.InSameSource(AToken.Span.StartOffset, EndOffset);
end;

procedure TGocciaParser.ApplyOptions(const AOptions: TGocciaParserOptions);
begin
  FAutomaticSemicolonInsertion := AOptions.AutomaticSemicolonInsertion;
  FVarDeclarationsEnabled := AOptions.VarDeclarationsEnabled;
  FFunctionDeclarationsEnabled := AOptions.FunctionDeclarationsEnabled;
  FTraditionalForLoopsEnabled := AOptions.TraditionalForLoopsEnabled;
  FWhileLoopsEnabled := AOptions.WhileLoopsEnabled;
  FLooseEqualityEnabled := AOptions.LooseEqualityEnabled;
  FNonStrictModeEnabled := AOptions.NonStrictModeEnabled;
  FInheritedStrictMode := AOptions.InheritedStrictMode;
  FModuleSource := AOptions.ModuleSource;
  FImportMetaAllowed := AOptions.ImportMetaAllowed;
  FDetectModuleGoal := AOptions.DetectModuleGoal;
  FScriptAwaitFallback := AOptions.ScriptAwaitFallback;
  FLabelStatementsEnabled := AOptions.LabelStatementsEnabled;
  FForInLoopsEnabled := AOptions.ForInLoopsEnabled;
  FWarningUnsupportedFeatures := AOptions.WarningUnsupportedFeatures;
  FRecordTypeRanges := AOptions.RecordTypeRanges;
end;

function TGocciaParser.Options: TGocciaParserOptions;
begin
  Result.AutomaticSemicolonInsertion := FAutomaticSemicolonInsertion;
  Result.VarDeclarationsEnabled := FVarDeclarationsEnabled;
  Result.FunctionDeclarationsEnabled := FFunctionDeclarationsEnabled;
  Result.TraditionalForLoopsEnabled := FTraditionalForLoopsEnabled;
  Result.WhileLoopsEnabled := FWhileLoopsEnabled;
  Result.LooseEqualityEnabled := FLooseEqualityEnabled;
  Result.NonStrictModeEnabled := FNonStrictModeEnabled;
  Result.InheritedStrictMode := FInheritedStrictMode;
  Result.ModuleSource := FModuleSource;
  Result.ImportMetaAllowed := FImportMetaAllowed;
  Result.DetectModuleGoal := FDetectModuleGoal;
  Result.ScriptAwaitFallback := FScriptAwaitFallback;
  Result.LabelStatementsEnabled := FLabelStatementsEnabled;
  Result.ForInLoopsEnabled := FForInLoopsEnabled;
  Result.WarningUnsupportedFeatures := FWarningUnsupportedFeatures;
  Result.RecordTypeRanges := FRecordTypeRanges;
end;

destructor TGocciaParser.Destroy;
begin
  FTypeArgumentStarts.Free;
  FActiveIterationLabels.Free;
  FActiveLabels.Free;
  FPrivateClassContexts.Free;
  inherited;
end;

// Out of line: building the message needs managed temporaries, and the
// callers of EnterNesting, which run for every expression and statement, stay
// without the implicit exception frame those bring.
procedure TGocciaParser.RaiseNestingLimitExceeded;
var
  Message: string;
begin
  if FNestingDepth > MAX_NESTING_DEPTH then
    Message := Format(SErrorNestingLimitExceeded, [MAX_NESTING_DEPTH])
  else
    Message := SErrorNestingStackExhausted;
  raise TGocciaSyntaxError.Create(Message, CursorLine, CursorColumn, FFileName,
    FSourceLines, SSuggestNestingLimitExceeded);
end;

procedure TGocciaParser.RaiseTreeHeightExceeded;
begin
  raise TGocciaSyntaxError.Create(
    Format(SErrorTreeHeightExceeded, [MAX_TREE_HEIGHT]), Peek.StartLine,
    Peek.Column, FFileName, FSourceLines, SSuggestNestingLimitExceeded);
end;

procedure TGocciaParser.ResetNesting;
begin
  FNestingDepth := 0;
  FNestingFrames[0].Links := 0;
  FNestingFrames[0].ChildHeight := 0;
end;

procedure TGocciaParser.EnterNesting;
begin
  Inc(FNestingDepth);
  if NestingDepthExceeded(FNestingDepth) then
    RaiseNestingLimitExceeded;
  FNestingFrames[FNestingDepth].Links := 0;
  FNestingFrames[FNestingDepth].ChildHeight := 0;
end;

// The height of the tree a level builds, counted bottom up: the tallest
// level it closed, plus every chain link parsed directly in it, plus one for
// the level. A path down from the level's node passes through some of its
// links and then into at most one of the levels it closed, so this holds
// however a chain continues after a nested level (`f(g(x).y.z).w`), which a
// count of the links open at the current token would miss. Links of sibling
// chains (`a.b + c.d`) are all counted, so the count can be above the real
// height. A level can also add a few nodes of its own (an object literal and
// its property, a class and its method); MAX_NESTING_DEPTH bounds how many
// levels there are, and the limits are measured on such shapes.
procedure TGocciaParser.LeaveNesting;
var
  Height: Integer;
begin
  Height := FNestingFrames[FNestingDepth].ChildHeight +
    FNestingFrames[FNestingDepth].Links + 1;
  Dec(FNestingDepth);
  if Height > FNestingFrames[FNestingDepth].ChildHeight then
  begin
    FNestingFrames[FNestingDepth].ChildHeight := Height;
    if Height > MAX_TREE_HEIGHT then
      RaiseTreeHeightExceeded;
  end;
end;

// The level's height only grows until LeaveNesting computes it, so checking
// it here rejects the same trees, before anything walks the chain: the
// parser itself recurses down a chain that is used as a template tag
// (ExpressionIsOptionalChain), so that check must never see a chain taller
// than the limit.
//
// A chain costs the parser no stack, but the passes after it recurse once
// per link, some of them (the compiler's closure scan, freeing the tree)
// without a stack check of their own. So, as EnterNesting does past
// NESTING_UNCHECKED_DEPTH levels, every NESTING_UNCHECKED_DEPTH links the
// level also checks that the native stack left holds those passes: source
// parsed on a small stack, or at the bottom of a deep native re-entry, is
// refused here.
procedure TGocciaParser.CountChainLink;
var
  Height: Integer;
begin
  Inc(FNestingFrames[FNestingDepth].Links);
  Height := FNestingFrames[FNestingDepth].ChildHeight +
    FNestingFrames[FNestingDepth].Links + 1;
  if Height > MAX_TREE_HEIGHT then
    RaiseTreeHeightExceeded;
  if (FNestingFrames[FNestingDepth].Links mod NESTING_UNCHECKED_DEPTH = 0) and
    TreeTooTallForNativeStack(Height) then
    RaiseNestingLimitExceeded;
end;

// The operand of a prefix operator: `!!!x` recurses once per operator.
function TGocciaParser.NestedUnary: TGocciaExpression;
begin
  EnterNesting;
  Result := Unary;
  LeaveNesting;
end;

procedure TGocciaParser.AddWarning(const AMessage, ASuggestion: string; const ALine, AColumn: Integer);
begin
  Inc(FWarningCount);
  SetLength(FWarnings, FWarningCount);
  FWarnings[FWarningCount - 1].Message := AMessage;
  FWarnings[FWarningCount - 1].Suggestion := ASuggestion;
  FWarnings[FWarningCount - 1].Line := ALine;
  FWarnings[FWarningCount - 1].Column := AColumn;
end;

procedure TGocciaParser.AddUnsupportedFeatureWarning(const AMessage,
  ASuggestion: string; const ALine, AColumn: Integer);
begin
  if FWarningUnsupportedFeatures then
    AddWarning(AMessage, ASuggestion, ALine, AColumn)
  else
    raise TGocciaUnsupportedFeatureError.Create(AMessage, ALine, AColumn,
      FFileName, FSourceLines, ASuggestion);
end;

procedure TGocciaParser.ValidateParameterEarlyErrors(
  const AParameters: TGocciaParameterArray;
  const ALine, AColumn: Integer;
  const ARejectDuplicateBindingNames, ARejectAwaitExpression,
  ARejectYieldExpression, ARejectStrictBindingNames: Boolean);
var
  I: Integer;
  Word: string;
begin
  if FEarlyErrorsChecked then
    Exit;
  // ES2026 §15.1.1, §15.3.1, §15.4.1, §15.8.1, §15.9.1:
  // parameter-list early errors depend on the syntactic form and the
  // active Await/Yield grammar parameters.
  if ParameterListHasDuplicateBindingNames(AParameters, FCompileProfile) and
     (ARejectDuplicateBindingNames or not ParameterListIsSimple(AParameters)) then
    raise TGocciaSyntaxError.Create(
      'Duplicate parameter name not allowed',
      ALine, AColumn, FFileName, FSourceLines);

  if ARejectAwaitExpression and
     (ParameterListContainsExpressionClass(AParameters, TGocciaAwaitExpression) or
      ParameterListBindsName(AParameters, KEYWORD_AWAIT)) then
    raise TGocciaSyntaxError.Create(
      SAwaitInFunctionParameters,
      ALine, AColumn, FFileName, FSourceLines);

  if ARejectYieldExpression and
     (ParameterListContainsExpressionClass(AParameters, TGocciaYieldExpression) or
      ParameterListBindsName(AParameters, KEYWORD_YIELD)) then
    raise TGocciaSyntaxError.Create(
      'yield is not allowed in function parameters',
      ALine, AColumn, FFileName, FSourceLines);

  if ARejectStrictBindingNames then
    for I := 0 to High(AParameters) do
      if AParameters[I].IsPattern then
        CheckPatternBindingNames(AParameters[I].Pattern,
          RejectEvalOrArgumentsBinding)
      else
        RejectEvalOrArgumentsBinding(AParameters[I].Name, AParameters[I].Line,
          AParameters[I].Column);

  // ES2026 §13.1.1: let, yield and the strict mode reserved words are no
  // BindingIdentifier of strict mode code, which a function with a "use
  // strict" directive makes of its parameters retroactively.
  if ARejectStrictBindingNames then
    for I := Low(StrictModeReservedKeywords) to High(StrictModeReservedKeywords) + 2 do
    begin
      if I <= High(StrictModeReservedKeywords) then
        Word := StrictModeReservedKeywords[I]
      else if I = High(StrictModeReservedKeywords) + 1 then
        Word := KEYWORD_LET
      else
        Word := KEYWORD_YIELD;
      if ParameterListBindsName(AParameters, Word) then
        raise TGocciaSyntaxError.Create(
          'Unexpected strict mode reserved word ''' + Word + ''' in parameters',
          ALine, AColumn, FFileName, FSourceLines);
    end;
end;

procedure TGocciaParser.ValidateStrictFunctionBindingName(
  const AName: string; const AFunction: TGocciaFunctionExpression;
  const ALine, AColumn: Integer);
begin
  if Assigned(AFunction) and AFunction.ParsedInStrictMode then
  begin
    RejectEvalOrArgumentsBinding(AName, ALine, AColumn);
    if IsStrictModeReservedKeyword(AName) or (AName = KEYWORD_LET) or (AName = KEYWORD_YIELD) then
      raise TGocciaSyntaxError.Create(
        'Unexpected strict mode reserved word ''' + AName + ''' as a function name',
        ALine, AColumn, FFileName, FSourceLines);
  end;
end;

function TGocciaParser.ExtractSourceRange(const AStartLine, AStartColumn: Integer): string;
var
  StartOffset, EndOffset: Integer;
  SourceText: string;
begin
  StartOffset := Previous.Span.OffsetAtPosition(AStartLine, AStartColumn);
  if StartOffset < 0 then
    Exit('');

  SourceText := Previous.Span.Source;
  EndOffset := Previous.Span.EndOffset;
  if (StartOffset > Length(SourceText)) or (EndOffset < StartOffset) then
    Exit('');

  Result := Copy(SourceText, StartOffset + 1, EndOffset - StartOffset);
end;

// ExtractSourceRange without the copy: the range of the source the node keeps
// until its text is read.
function TGocciaParser.ExtractSourceRangeLazy(const AStartLine, AStartColumn: Integer): TGocciaLazySourceText;
var
  StartOffset, EndOffset: Integer;
  SourceText: string;
begin
  Result := Default(TGocciaLazySourceText);
  StartOffset := Previous.Span.OffsetAtPosition(AStartLine, AStartColumn);
  if StartOffset < 0 then
    Exit;
  SourceText := Previous.Span.Source;
  EndOffset := Previous.Span.EndOffset;
  if (StartOffset > Length(SourceText)) or (EndOffset < StartOffset) then
    Exit;
  if EndOffset > Length(SourceText) then
    EndOffset := Length(SourceText);
  Result.SetRange(SourceText, StartOffset, EndOffset - StartOffset);
end;

procedure TGocciaParser.PushPrivateClassContext;
begin
  FPrivateClassContexts.Add(TGocciaPrivateClassContext.Create);
end;

procedure TGocciaParser.PopPrivateClassContext;
begin
  if FPrivateClassContexts.Count > 0 then
    FPrivateClassContexts.Delete(FPrivateClassContexts.Count - 1);
end;

function TGocciaParser.CurrentPrivateClassContext: TGocciaPrivateClassContext;
begin
  if FPrivateClassContexts.Count = 0 then
    Exit(nil);
  Result := FPrivateClassContexts[FPrivateClassContexts.Count - 1];
end;

function TGocciaParser.HasVisiblePrivateNameDeclaration(const AName: string): Boolean;
var
  I: Integer;
begin
  for I := FPrivateClassContexts.Count - 1 downto 0 do
    if FPrivateClassContexts[I].HasDeclaration(AName) then
      Exit(True);
  Result := False;
end;

{ ADR 0134 static detection. Each function-like construct collects its own
  TGocciaDirectEvalUsage: EnterDirectEvalScope starts an empty collection and
  returns the enclosing one, and LeaveDirectEvalScope returns what was
  collected and puts the enclosing one back. }
function TGocciaParser.EnterDirectEvalScope: TGocciaDirectEvalUsage;
begin
  Result := FDirectEvalUsage;
  FDirectEvalUsage := [];
end;

function TGocciaParser.LeaveDirectEvalScope(
  const AOuterUsage: TGocciaDirectEvalUsage): TGocciaDirectEvalUsage;
begin
  Result := FDirectEvalUsage;
  FDirectEvalUsage := AOuterUsage;
end;

{ ES2026 §13.3.6.1: a call whose callee is the plain identifier `eval`, not an
  optional call, is a direct eval when the callee is %eval% at run time. The
  test is the compiler's IsDirectEvalCall, so every call the compiler compiles
  as a direct eval site is counted here. }
procedure TGocciaParser.NoteDirectEvalCandidate(
  const ACall: TGocciaCallExpression);
begin
  if ACall.Optional or not (ACall.Callee is TGocciaIdentifierExpression) or
     (TGocciaIdentifierExpression(ACall.Callee).Name <> IDENTIFIER_EVAL) then
    Exit;
  Include(FDirectEvalUsage, deuDirectEval);
  if EffectiveNonStrictModeEnabled then
    Include(FDirectEvalUsage, deuSloppyDirectEval);
end;

{ A class field initializer and a static block run as functions of their own
  (ES2026 §15.7.10 ClassFieldDefinitionEvaluation, §15.7.11
  ClassStaticBlockDefinitionEvaluation), so a direct eval in one is not in the
  function that contains the class. Class code is strict by ES2026 §11.2.2,
  so the compiler needs nothing recorded for them: their direct eval calls
  are never sloppy. }
function TGocciaParser.ParseClassFieldInitializer: TGocciaExpression;
var
  OuterDirectEvalUsage: TGocciaDirectEvalUsage;
  SavedInAsyncFunction: Integer;
  SavedInClassFieldInitializer: Boolean;
  SavedClassFieldInitializerFunctionDepth: Integer;
begin
  OuterDirectEvalUsage := EnterDirectEvalScope;
  // An initializer runs as a method of its own (§15.7.10), never as part of
  // the async function around the class: await there is no AwaitExpression
  // but an identifier (a SyntaxError in module code, where await is
  // reserved), as engines and test262's staging tests treat it
  SavedInAsyncFunction := FInAsyncFunction;
  SavedInClassFieldInitializer := FInClassFieldInitializer;
  SavedClassFieldInitializerFunctionDepth := FClassFieldInitializerFunctionDepth;
  FInAsyncFunction := 0;
  FInClassFieldInitializer := True;
  FClassFieldInitializerFunctionDepth := FFunctionDepth;
  try
    Result := AssignmentAllowIn;
  finally
    FInAsyncFunction := SavedInAsyncFunction;
    FInClassFieldInitializer := SavedInClassFieldInitializer;
    FClassFieldInitializerFunctionDepth := SavedClassFieldInitializerFunctionDepth;
    LeaveDirectEvalScope(OuterDirectEvalUsage);
  end;
end;

{ ES2026 §14.2.1, §14.12.1, §15.2.1 and §15.7.1: declarations in
  a statement list. Functions are lexical in blocks and case blocks, but var
  scoped in function bodies and static blocks. Only ordinary block functions
  may repeat in non-strict compatibility code (B.3.2). Membership is hashed;
  the lists retain duplicates within a binding pattern until checked here. }
threadvar   { per thread: each one fills its own, so none reads a half-written entry }
  DeclMaskCache: TClassMaskCache;
const
  DeclMaskClasses: array[0..1] of TClass = (
    TGocciaFunctionDeclaration,
    TGocciaExportFunctionDeclaration);

procedure ValidateStatementListDeclarations(
  const ANodes: array of TGocciaASTNode;
  const AFunctionsAreVar, AAllowDuplicateFunctions: Boolean;
  const AParameterNames: TUnicodeStringList;
  const AFileName: string; const ASourceLines: TGocciaSourceLinesFunc);
var
  Profile: TGocciaCompileProfiler;
  LexicalNames, VarNames, FunctionNames, StatementNames,
    MergeableNames, EnumNames: TUnicodeStringList;
  Node: TGocciaASTNode;
  Declaration: TGocciaFunctionDeclaration;
  Namespace: TGocciaNamespaceDeclaration;
  IsLexicalFunction, AllowRepeatedFunction: Boolean;
  I, J, Steps: Integer;
  DeclMask: Cardinal;

  procedure RaiseAlreadyDeclared(const AName: string);
  begin
    raise TGocciaSyntaxError.Create(
      Format(SErrorIdentifierAlreadyDeclared, [AName]), Node.Line,
      Node.Column, AFileName, ASourceLines(), SSuggestAlreadyDeclared);
  end;

begin
  if Length(ANodes) = 0 then
    Exit;
  Profile := TGocciaCompileProfiler.Instance;
  LexicalNames := TUnicodeStringList.Create;
  VarNames := TUnicodeStringList.Create;
  FunctionNames := TUnicodeStringList.Create;
  StatementNames := TUnicodeStringList.Create;
  MergeableNames := TUnicodeStringList.Create;
  EnumNames := TUnicodeStringList.Create;
  try
    // A long statement list, a program's top level among them, looks at the
    // run's limits as it goes (Goccia.NativeLimits CheckCompileLimits).
    Steps := COMPILE_LIMIT_STEPS;
    for I := 0 to High(ANodes) do
    begin
      Dec(Steps);
      if Steps <= 0 then
        CheckCompileLimits(Steps);
      Node := ANodes[I];
      // A namespace (#1551) merges with a function, class, enum or namespace
      // of its name declared before it in the list, as TypeScript's
      // declaration merging allows: it then binds nothing of its own. Any
      // other declaration of its name, before or after it, is one too many,
      // and so is a function or class after it (TS2434). A namespace that is
      // not instantiated declares no value at all.
      Namespace := nil;
      if Node is TGocciaNamespaceDeclaration then
        Namespace := TGocciaNamespaceDeclaration(Node)
      else if Node is TGocciaExportNamespaceDeclaration then
        Namespace := TGocciaExportNamespaceDeclaration(Node).Declaration;
      if Assigned(Namespace) then
      begin
        // An enum is frozen when its declaration ends (proposal-enum), so a
        // namespace that would add values to it has nowhere to put them.
        if Namespace.IsInstantiated and
           BindingNameSeen(EnumNames, Namespace.Name, Profile) then
          raise TGocciaSyntaxError.Create(
            Format(SErrorNamespaceMergesEnum, [Namespace.Name]), Node.Line,
            Node.Column, AFileName, ASourceLines(), SSuggestNamespaceMergesEnum);
        if Namespace.IsInstantiated and
           not BindingNameSeen(MergeableNames, Namespace.Name, Profile) then
        begin
          if BindingNameSeen(LexicalNames, Namespace.Name, Profile) or
             BindingNameSeen(VarNames, Namespace.Name, Profile) or
             (Assigned(AParameterNames) and
              BindingNameSeen(AParameterNames, Namespace.Name, Profile)) then
            RaiseAlreadyDeclared(Namespace.Name);
          LexicalNames.Add(Namespace.Name);
          MergeableNames.Add(Namespace.Name);
        end;
        Continue;
      end;
DeclMask := ClassMaskOf(DeclMaskCache, DeclMaskClasses, Node);
      Declaration := nil;
      if ((DeclMask and Cardinal(1)) <> 0) then
        Declaration := TGocciaFunctionDeclaration(Node)
      else if ((DeclMask and Cardinal(2)) <> 0) then
        Declaration := TGocciaExportFunctionDeclaration(Node).Declaration;
      IsLexicalFunction := not AFunctionsAreVar and Assigned(Declaration);
      AllowRepeatedFunction := False;
      StatementNames.Clear;
      if IsLexicalFunction then
      begin
        StatementNames.Add(Declaration.Name);
        AllowRepeatedFunction := AAllowDuplicateFunctions and
          not Declaration.FunctionExpression.IsAsync and
          not Declaration.FunctionExpression.IsGenerator;
      end
      else
        CollectLexicallyDeclaredNames(Node, StatementNames);
      for J := 0 to StatementNames.Count - 1 do
      begin
        // one statement may declare as many names as its source has
        Dec(Steps);
        if Steps <= 0 then
          CheckCompileLimits(Steps);
        if (BindingNameSeen(LexicalNames, StatementNames[J], Profile) and
            not (AllowRepeatedFunction and
                 BindingNameSeen(FunctionNames, StatementNames[J], Profile))) or
           BindingNameSeen(VarNames, StatementNames[J], Profile) or
           (Assigned(AParameterNames) and
            BindingNameSeen(AParameterNames, StatementNames[J], Profile)) then
          RaiseAlreadyDeclared(StatementNames[J]);
        LexicalNames.Add(StatementNames[J]);
        if AllowRepeatedFunction then
          FunctionNames.Add(StatementNames[J]);
      end;
      // what a namespace after it may merge with
      if Assigned(Declaration) then
        MergeableNames.Add(Declaration.Name)
      else if Node is TGocciaClassDeclaration then
        MergeableNames.Add(TGocciaClassDeclaration(Node).ClassDefinition.Name)
      else if Node is TGocciaExportClassDeclaration then
        MergeableNames.Add(
          TGocciaExportClassDeclaration(Node).Declaration.ClassDefinition.Name)
      else if (Node is TGocciaExportDefaultDeclaration) and
              TGocciaExportDefaultDeclaration(Node).IsDirectDeclaration and
              (TGocciaExportDefaultDeclaration(Node).LocalName <>
               GOCCIA_DEFAULT_EXPORT_BINDING) then
        // export default function f() {} and export default class C {}
        MergeableNames.Add(TGocciaExportDefaultDeclaration(Node).LocalName)
      else if Node is TGocciaEnumDeclaration then
      begin
        MergeableNames.Add(TGocciaEnumDeclaration(Node).Name);
        EnumNames.Add(TGocciaEnumDeclaration(Node).Name);
      end
      else if Node is TGocciaExportEnumDeclaration then
      begin
        MergeableNames.Add(TGocciaExportEnumDeclaration(Node).Declaration.Name);
        EnumNames.Add(TGocciaExportEnumDeclaration(Node).Declaration.Name);
      end;
      if IsLexicalFunction then
        Continue;
      StatementNames.Clear;
      // Standard VarDeclaredNames excludes Annex B's conditional synthetic
      // vars: a lexical shadow suppresses those vars instead of conflicting.
      CollectVarBindingNamesFromNode(Node, StatementNames);
      for J := 0 to StatementNames.Count - 1 do
      begin
        Dec(Steps);
        if Steps <= 0 then
          CheckCompileLimits(Steps);
        if BindingNameSeen(LexicalNames, StatementNames[J], Profile) then
          RaiseAlreadyDeclared(StatementNames[J]);
        VarNames.Add(StatementNames[J]);
      end;
    end;
  finally
    EnumNames.Free;
    MergeableNames.Free;
    StatementNames.Free;
    FunctionNames.Free;
    VarNames.Free;
    LexicalNames.Free;
  end;
end;

// ES2026 §14.7.4.1, §14.7.5.1 and §14.15.1: loop/catch bindings
// cannot repeat, or conflict with vars in their body. A simple catch parameter
// permits the legacy var redeclaration (B.3.4), but never a lexical declaration.
procedure ValidateScopedStatementBindingsOf(const ANode: TGocciaStatement;
  const AFileName: string; const ASourceLines: TGocciaSourceLinesFunc);
var
  Profile: TGocciaCompileProfiler;
  Names, SeenNames, VarNames: TUnicodeStringList;
  Body: TGocciaStatement;
  Pattern: TGocciaDestructuringPattern;
  BindingName: string;
  RejectVarNames, IsCatch: Boolean;
  DeclarationNodes: array of TGocciaASTNode;
  I: Integer;
begin
  if not ((ANode is TGocciaForStatement) or
          (ANode is TGocciaForOfStatement) or
          (ANode is TGocciaForInStatement) or
          (ANode is TGocciaTryStatement)) then
    Exit;
  Profile := TGocciaCompileProfiler.Instance;
  Names := TUnicodeStringList.Create;
  SeenNames := TUnicodeStringList.Create;
  VarNames := TUnicodeStringList.Create;
  try
    Pattern := nil;
    BindingName := '';
    Body := nil;
    IsCatch := False;
    RejectVarNames := True;
    if ANode is TGocciaForStatement then
    begin
      CollectLexicallyDeclaredNames(TGocciaForStatement(ANode).Init, Names);
      Body := TGocciaForStatement(ANode).Body;
    end
    else if ANode is TGocciaForOfStatement then
    begin
      if TGocciaForOfStatement(ANode).IsVar then
        Exit;
      Pattern := TGocciaForOfStatement(ANode).BindingPattern;
      BindingName := TGocciaForOfStatement(ANode).BindingName;
      Body := TGocciaForOfStatement(ANode).Body;
    end
    else if ANode is TGocciaForInStatement then
    begin
      if TGocciaForInStatement(ANode).IsVar then
        Exit;
      Pattern := TGocciaForInStatement(ANode).BindingPattern;
      BindingName := TGocciaForInStatement(ANode).BindingName;
      Body := TGocciaForInStatement(ANode).Body;
    end
    else if ANode is TGocciaTryStatement then
    begin
      IsCatch := True;
      Pattern := TGocciaTryStatement(ANode).CatchBindingPattern;
      BindingName := TGocciaTryStatement(ANode).CatchParam;
      Body := TGocciaTryStatement(ANode).CatchBlock;
      RejectVarNames := Assigned(Pattern);
    end;
    if Assigned(Pattern) then
      CollectPatternBindingNames(Pattern, Names)
    else if BindingName <> '' then
      Names.Add(BindingName);
    if Names.Count = 0 then
      Exit;
    if RejectVarNames then
      CollectVarBindingNamesFromNode(Body, VarNames);
    for I := 0 to Names.Count - 1 do
    begin
      if BindingNameSeen(SeenNames, Names[I], Profile) or BindingNameSeen(VarNames, Names[I], Profile) then
        raise TGocciaSyntaxError.Create(
          Format(SErrorIdentifierAlreadyDeclared, [Names[I]]), ANode.Line,
          ANode.Column, AFileName, ASourceLines(), SSuggestAlreadyDeclared);
      SeenNames.Add(Names[I]);
    end;
    if IsCatch and Assigned(Body) then
    begin
      SetLength(DeclarationNodes, TGocciaBlockStatement(Body).Nodes.Count);
      for I := 0 to High(DeclarationNodes) do
        DeclarationNodes[I] := TGocciaBlockStatement(Body).Nodes[I];
      ValidateStatementListDeclarations(DeclarationNodes, False, True,
        SeenNames, AFileName, ASourceLines);
    end;
  finally
    VarNames.Free;
    SeenNames.Free;
    Names.Free;
  end;
end;

// Called for every statement; only loops and try statements bind anything
// here. The check runs before the validator's managed locals, which would
// cost an exception frame per call.
threadvar   { per thread: each one fills its own, so none reads a half-written entry }
  ScopedMaskCache: TClassMaskCache;
const
  ScopedMaskClasses: array[0..3] of TClass = (
    TGocciaForStatement,
    TGocciaForOfStatement,
    TGocciaForInStatement,
    TGocciaTryStatement);

procedure ValidateScopedStatementBindings(const ANode: TGocciaStatement;
  const AFileName: string; const ASourceLines: TGocciaSourceLinesFunc);
var
  ScopedMask: Cardinal;
begin
ScopedMask := ClassMaskOf(ScopedMaskCache, ScopedMaskClasses, ANode);
  if (((ScopedMask and Cardinal(1)) <> 0)) or (((ScopedMask and Cardinal(2)) <> 0)) or
     (((ScopedMask and Cardinal(4)) <> 0)) or (((ScopedMask and Cardinal(8)) <> 0)) then
    ValidateScopedStatementBindingsOf(ANode, AFileName, ASourceLines);
end;

function TGocciaParser.ParseClassStaticBlockBody: TGocciaBlockStatement;
var
  SavedStaticBlockFunctionDepth: Integer;
  SavedPlainArrowParamFunctionDepth: Integer;
  SavedInClassFieldInitializer: Boolean;
  SavedClassFieldInitializerFunctionDepth: Integer;
  SavedParameterListFunctionDepth: Integer;
  OuterDirectEvalUsage: TGocciaDirectEvalUsage;
begin
  OuterDirectEvalUsage := EnterDirectEvalScope;
  SavedStaticBlockFunctionDepth := FStaticBlockFunctionDepth;
  SavedInClassFieldInitializer := FInClassFieldInitializer;
  SavedPlainArrowParamFunctionDepth := FPlainArrowParamFunctionDepth;
  FStaticBlockFunctionDepth := FFunctionDepth;
  SavedClassFieldInitializerFunctionDepth := FClassFieldInitializerFunctionDepth;
  SavedParameterListFunctionDepth := FParameterListFunctionDepth;
  // the block's code is not the parameters or the initializer around the class
  FPlainArrowParamFunctionDepth := -1;
  FInClassFieldInitializer := False;
  FClassFieldInitializerFunctionDepth := -1;
  FParameterListFunctionDepth := -1;
  try
    Result := BlockStatement(True);
  finally
    FStaticBlockFunctionDepth := SavedStaticBlockFunctionDepth;
    FPlainArrowParamFunctionDepth := SavedPlainArrowParamFunctionDepth;
    FInClassFieldInitializer := SavedInClassFieldInitializer;
    FClassFieldInitializerFunctionDepth := SavedClassFieldInitializerFunctionDepth;
    FParameterListFunctionDepth := SavedParameterListFunctionDepth;
    LeaveDirectEvalScope(OuterDirectEvalUsage);
  end;
end;

procedure TGocciaParser.EnterFunctionLabelScope(out ASavedActiveLabels,
  ASavedActiveIterationLabels: TUnicodeStringList;
  out ASavedDirectLabelStart: Integer);
begin
  ASavedActiveLabels := FActiveLabels;
  ASavedActiveIterationLabels := FActiveIterationLabels;
  ASavedDirectLabelStart := FDirectLabelStart;

  FActiveLabels := TUnicodeStringList.Create;
  FActiveIterationLabels := TUnicodeStringList.Create;
  FDirectLabelStart := -1;
end;

procedure TGocciaParser.LeaveFunctionLabelScope(const ASavedActiveLabels,
  ASavedActiveIterationLabels: TUnicodeStringList;
  const ASavedDirectLabelStart: Integer);
begin
  FActiveIterationLabels.Free;
  FActiveLabels.Free;
  FActiveLabels := ASavedActiveLabels;
  FActiveIterationLabels := ASavedActiveIterationLabels;
  FDirectLabelStart := ASavedDirectLabelStart;
end;

// ES2026 §15.7.7 Static Semantics: AllPrivateIdentifiersValid
procedure TGocciaParser.ValidateCurrentPrivateClassContext;
var
  Context: TGocciaPrivateClassContext;
  ParentContext: TGocciaPrivateClassContext;
  Ref: TGocciaPrivateNameReference;
  I: Integer;
begin
  Context := CurrentPrivateClassContext;
  if not Assigned(Context) then
    Exit;
  if FSkipPrivateNameValidation > 0 then
    Exit;

  for I := 0 to Context.ReferenceCount - 1 do
  begin
    Ref := Context.GetReference(I);
    if not HasVisiblePrivateNameDeclaration(Ref.Name) then
    begin
      if FPrivateClassContexts.Count > 1 then
      begin
        ParentContext := FPrivateClassContexts[FPrivateClassContexts.Count - 2];
        ParentContext.AddReference(Ref.Name, Ref.Line, Ref.Column);
        Continue;
      end;
      raise TGocciaSyntaxError.Create(
        Format('Private field ''#%s'' must be declared in an enclosing class', [Ref.Name]),
        Ref.Line, Ref.Column, FFileName, FSourceLines,
        SSuggestDeclarePrivateField);
    end;
  end;
end;

procedure TGocciaParser.DeclarePrivateName(const AName: string;
  const AKind: TGocciaPrivateNameDeclarationKind; const AIsStatic: Boolean);
var
  Context: TGocciaPrivateClassContext;
begin
  Context := CurrentPrivateClassContext;
  if Assigned(Context) and not Context.DeclareName(AName, AKind, AIsStatic) then
    raise TGocciaSyntaxError.Create(
      Format('Duplicate private field ''#%s''', [AName]),
      Previous.StartLine, Previous.Column, FFileName, FSourceLines,
      SSuggestDeclarePrivateField);
end;

procedure TGocciaParser.RecordPrivateNameReference(const AName: string; const ALine, AColumn: Integer);
var
  Context: TGocciaPrivateClassContext;
begin
  Context := CurrentPrivateClassContext;
  if not Assigned(Context) then
  begin
    if FSkipPrivateNameValidation > 0 then
      Exit;
    raise TGocciaSyntaxError.Create(
      Format('Private field ''#%s'' must be declared in an enclosing class', [AName]),
      ALine, AColumn, FFileName, FSourceLines,
      SSuggestDeclarePrivateField);
  end;
  Context.AddReference(AName, ALine, AColumn);
end;

function TGocciaParser.GetWarning(const AIndex: Integer): TGocciaParserWarning;
begin
  Result := FWarnings[AIndex];
end;

function TGocciaParser.ParseWithPrivateNames(const ADeclaredNames: TStrings): TGocciaProgram;
var
  I: Integer;
begin
  PushPrivateClassContext;
  try
    if Assigned(ADeclaredNames) then
      for I := 0 to ADeclaredNames.Count - 1 do
        DeclarePrivateName(ADeclaredNames[I]);

    Result := Parse;
    try
      ValidateCurrentPrivateClassContext;
    except
      Result.Free;
      raise;
    end;
  finally
    PopPrivateClassContext;
  end;
end;

function TGocciaParser.ParseExpressionUnchecked: TGocciaExpression;
begin
  ResetNesting;
  Inc(FSkipPrivateNameValidation);
  try
    Result := Expression;
  finally
    Dec(FSkipPrivateNameValidation);
  end;
end;

procedure TGocciaParser.SetFunctionBodySkipper(
  const ASkipper: TGocciaFunctionBodySkipper; const AData: Pointer);
begin
  FBodySkipper := ASkipper;
  FBodySkipperData := AData;
end;

procedure TGocciaParser.SetStrictMode(const AStrict: Boolean);
begin
  FStrictModeActive := AStrict;
  FStrictModeSourceActive := AStrict;
end;

procedure TGocciaParser.SetEarlyErrorsChecked(const AChecked: Boolean);
begin
  FEarlyErrorsChecked := AChecked;
end;

procedure TGocciaParser.SetFunctionContext(const AAsync, AGenerator: Boolean);
begin
  FInAsyncFunction := Ord(AAsync);
  FInGeneratorFunction := Ord(AGenerator);
  if AAsync or AGenerator then
    FFunctionDepth := 1;
end;

function TGocciaParser.ParseUnchecked: TGocciaProgram;
begin
  Inc(FSkipPrivateNameValidation);
  try
    Result := Parse;
  finally
    Dec(FSkipPrivateNameValidation);
  end;
end;

{ Moves back to the token at AIndex, where another reading of the source
  starts. A type collector on the way may have split a '>' off a '>=', '>>='
  or '>>>=' token (SplitGreaterInTypeSyntax); the new reading may be an
  expression, where each of those is one operator, so the lexer scans them
  again. Every backtrack goes through here. }
procedure TGocciaParser.RewindTo(const AIndex: Integer);
begin
  FCurrent := AIndex;
  if Assigned(FLexer) then
    FLexer.UnsplitFrom(AIndex);
end;

{ In type syntax a '>' closes a type argument list whatever follows it:

    const xs: Array<number>=[];
    const m: Map<string, Array<number>>=new Map();
    const f = (a: number): Array<number>=>[a];

  The lexer takes the longest operator, so those read '>=', '>>=' and '>=' '>'.
  TypeScript's scanner returns a single '>' and lets the expression parser ask
  for the longer operators; here the type collectors ask the other way round.
  With AOpenAngles type argument lists open and a '>=', '>>=' or '>>>=' at
  FCurrent that has no more '>' than that, the first '>' is split off and the
  rest is scanned again, which gives '=', '=>' or the next token to split.
  True when the token at FCurrent became '>'.

  A token with more '>' than open lists is left alone, and so is every token
  of a parser built over a token list, which has no lexer to scan again.

  Two places set ASplitExcess so a token with more '>' than open lists is split
  too, a '>>' or '>>>' included:
  - The type of an `as` or `satisfies` assertion, where an operator can follow
    the type (`v as Array<number>>= 2` is `(v as Array<number>) >= 2`).
  - Every list CollectGenericParameters and SkipDeclarationTypeList read. Most
    belong to a declaration's head: the type parameters of a class, a method,
    a function (skipped ones included), an interface and a type alias, and
    the type arguments in the heritage clauses. The list closes at its own
    '>' and the head reports the leftover '>', '>>', '>=' or '>>=' instead of
    an unclosed '<' (#3137, ADR 0329). The others are read by probes of the kind
    described next: SkipToGenericArrowParameters for an arrow function,
    ReadsTemplateTypeSubstitutions for the type arguments before a template
    literal, and IsTypeDeclaration for the name after `type` or `interface`.

  The collectors also run inside speculative probes over source that turns
  out to be an expression, such as `c ? (a) : b < d >= e`. This never raises,
  and RewindTo undoes the split when the probe backs out. }
function TGocciaParser.SplitGreaterInTypeSyntax(
  const AOpenAngles: Integer; const ASplitExcess: Boolean): Boolean;
var
  Closers: Integer;
  ClosesOnly: Boolean;
begin
  Result := False;
  // a '>' is asked for (AsksAsOperator)
  if (AOpenAngles <= 0) or not Assigned(FLexer) or SlashGivenBack then
    Exit;
  // A '>>' or '>>>' that only closes lists stays whole: the collectors count
  // its '>' themselves.
  ClosesOnly := False;
  case Peek.TokenType of
    gttGreaterEqual: Closers := 1;
    gttRightShiftAssign: Closers := 2;
    gttUnsignedRightShiftAssign: Closers := 3;
    gttRightShift:
      begin
        Closers := 2;
        ClosesOnly := True;
      end;
    gttUnsignedRightShift:
      begin
        Closers := 3;
        ClosesOnly := True;
      end;
  else
    Exit;
  end;
  if AOpenAngles < Closers then
  begin
    if not ASplitExcess then
      Exit;
  end
  else if ClosesOnly then
    Exit;
  Result := FLexer.SplitGreater(FCurrent);
end;

procedure TGocciaParser.EnsureToken(const AIndex: Integer;
  const ALexicalGoal: TGocciaLexicalGoal);
var
  Token: TGocciaToken;
  TokenGoal: TGocciaLexicalGoal;
begin
  if Assigned(FLexer) then
    while FTokens.Count <= AIndex do
    begin
      TokenGoal := ALexicalGoal;
      if FTokens.Count = 0 then
        TokenGoal := glgInputElementHashbangOrRegExp;
      // Each token scanned counts toward the next look at the run's limits:
      // a skip that moves FCurrent past tokens reads them only here.
      Dec(FLimitCountdown);
      if FLimitCountdown <= 0 then
        CheckCompileLimits(FLimitCountdown);
      Token := FLexer.ScanNextToken(TokenGoal);
      if Token.TokenType = gttEOF then
        Break;
    end;
end;

{ The readers that ask whether the next token is one particular token other
  than a `/` (Check, Match, CheckNext, Consume, the checks for a contextual
  keyword and the ASI checks) read a token not yet scanned as an operator is
  read: under the Div goal. Only a `/` reads differently under the two goals
  (TGocciaLexer.HasGoalSensitiveTokenSince), so the answer is the one the
  RegExp goal gives. Where no expression can start, as after `if` or after a
  property's name, a `/` is then the operator it looks like, and the reader
  that refuses it reports it where it stands, as it reports a `+`. Under the
  RegExp goal it started a regular expression that ran on to the end of the
  line (#3438).

  Where an expression can start, the reader that parses it decides what a `/`
  is: a `/` or `/=` read so is given back unscanned, and the next reader scans
  it again under its own goal. Every other token is kept. A parser built over a
  token list has its tokens already, and the first token, which can be a
  hashbang, is scanned under its own goal. }
function TGocciaParser.AsksAsOperator(const AIndex: Integer): Boolean;
begin
  Result := (AIndex > 0) and (AIndex = FTokens.Count) and Assigned(FLexer);
end;

// The token at AIndex, the next one to scan (AsksAsOperator), read under the
// Div goal: its type and where it starts. A `/` or `/=` is given back unscanned.
function TGocciaParser.ScanAsOperator(const AIndex: Integer; out ALine,
  AColumn: Integer): TGocciaTokenType;
var
  Checkpoint: TGocciaLexerCheckpoint;
  Token: TGocciaToken;
begin
  Checkpoint := FLexer.CreateCheckpoint;
  if (AIndex = FGivenBackIndex) and (Checkpoint.Current = FGivenBackOffset) then
  begin
    ALine := FGivenBackLine;
    AColumn := FGivenBackColumn;
    Exit(FGivenBackType);
  end;
  EnsureToken(AIndex, glgInputElementDiv);
  Token := FTokens[FTokens.Count - 1];
  Result := Token.TokenType;
  ALine := Token.StartLine;
  AColumn := Token.Column;
  if Result in [gttSlash, gttSlashAssign] then
  begin
    FLexer.RestoreCheckpoint(Checkpoint);
    FGivenBackIndex := AIndex;
    FGivenBackOffset := Checkpoint.Current;
    FGivenBackType := Result;
    FGivenBackLine := ALine;
    FGivenBackColumn := AColumn;
  end;
end;

// For a reader that asks for a token other than a `/`: reads the token at the
// cursor as an operator when it is not scanned yet (AsksAsOperator), and
// answers whether it is a `/` or `/=`, given back unscanned.
function TGocciaParser.SlashGivenBack: Boolean;
var
  Line, Column: Integer;
begin
  Result := AsksAsOperator(FCurrent) and
    (ScanAsOperator(FCurrent, Line, Column) in [gttSlash, gttSlashAssign]);
end;

// The type of the token at the cursor, for a reader that asks for a name where
// no expression starts: a token not yet scanned is read as an operator
// (AsksAsOperator), and a `/` or `/=` is given back unscanned.
function TGocciaParser.AskedTokenType: TGocciaTokenType;
var
  Line, Column: Integer;
begin
  if AsksAsOperator(FCurrent) then
    Exit(ScanAsOperator(FCurrent, Line, Column));
  Result := Peek.TokenType;
end;

// Where the token at the cursor starts, for an error raised there. A token not
// yet scanned is read as an operator (AsksAsOperator), so that a `/` where an
// expression could not start is reported where it stands, not as a regular
// expression that never ends (#3438). Where an expression can start, its
// reader has scanned the token already.
function TGocciaParser.CursorLine: Integer;
var
  Column: Integer;
begin
  if AsksAsOperator(FCurrent) then
    ScanAsOperator(FCurrent, Result, Column)
  else
    Result := Peek.StartLine;
end;

function TGocciaParser.CursorColumn: Integer;
var
  Line: Integer;
begin
  if AsksAsOperator(FCurrent) then
    ScanAsOperator(FCurrent, Line, Result)
  else
    Result := Peek.Column;
end;

function TGocciaParser.IsAtEnd: Boolean;
begin
  Result := Check(gttEOF);
end;

function TGocciaParser.AtEnd: Boolean;
begin
  Result := IsAtEnd;
end;

function TGocciaParser.DefaultLexicalGoal: TGocciaLexicalGoal;
begin
  if FCurrent = 0 then
    Result := glgInputElementHashbangOrRegExp
  else
    Result := glgInputElementRegExp;
end;

function TGocciaParser.Peek: TGocciaToken;
begin
  // A token already scanned needs neither EnsureToken nor the list's
  // range-checked getter.
  if FCurrent < FTokens.Count then
    Exit(FTokens.At(FCurrent));
  EnsureToken(FCurrent, DefaultLexicalGoal);
  Result := FTokens[FCurrent];
end;

function TGocciaParser.PeekWithLexicalGoal(
  const ALexicalGoal: TGocciaLexicalGoal): TGocciaToken;
begin
  // EnsureToken only scans past the end, so a scanned token is final.
  if FCurrent < FTokens.Count then
    Exit(FTokens.At(FCurrent));
  EnsureToken(FCurrent, ALexicalGoal);
  Result := FTokens[FCurrent];
end;

function TGocciaParser.Previous: TGocciaToken;
begin
  if (FCurrent >= 1) and (FCurrent <= FTokens.Count) then
    Exit(FTokens.At(FCurrent - 1));
  Result := FTokens[FCurrent - 1];
end;

function TGocciaParser.Advance: TGocciaToken;
begin
  // Every token the parse takes here, a token read again after a rewind
  // included, counts toward the next look at the run's deadline. A template's
  // tail (AdvanceWithLexicalGoal) follows a substitution whose tokens come
  // through here, so it needs no count of its own.
  Dec(FLimitCountdown);
  if FLimitCountdown <= 0 then
    CheckCompileLimits(FLimitCountdown);
  if (FCurrent < FTokens.Count) and (FTokens.At(FCurrent).TokenType <> gttEOF) then
  begin
    Inc(FCurrent);
    Exit(FTokens.At(FCurrent - 1));
  end;
  EnsureToken(FCurrent, DefaultLexicalGoal);
  if FTokens[FCurrent].TokenType <> gttEOF then
  begin
    Inc(FCurrent);
    Result := Previous;
  end
  else
    Result := FTokens[FCurrent];
end;

function TGocciaParser.AdvanceWithLexicalGoal(
  const ALexicalGoal: TGocciaLexicalGoal): TGocciaToken;
begin
  EnsureToken(FCurrent, ALexicalGoal);
  if FTokens[FCurrent].TokenType <> gttEOF then
  begin
    Inc(FCurrent);
    Result := Previous;
  end
  else
    Result := FTokens[FCurrent];
end;

function TGocciaParser.Check(const ATokenType: TGocciaTokenType): Boolean;
var
  CurrentType: TGocciaTokenType;
begin
  if FCurrent < FTokens.Count then
    CurrentType := FTokens.At(FCurrent).TokenType
  else
  begin
    if not (ATokenType in SLASH_TOKENS) and SlashGivenBack then
      Exit(False);
    EnsureToken(FCurrent, DefaultLexicalGoal);
    CurrentType := FTokens[FCurrent].TokenType;
  end;
  if ATokenType = gttEOF then
    Result := CurrentType = gttEOF
  else
    Result := (CurrentType <> gttEOF) and (CurrentType = ATokenType);
end;

function TGocciaParser.CheckWithLexicalGoal(
  const ATokenType: TGocciaTokenType;
  const ALexicalGoal: TGocciaLexicalGoal): Boolean;
var
  CurrentType: TGocciaTokenType;
begin
  if FCurrent < FTokens.Count then
    CurrentType := FTokens.At(FCurrent).TokenType
  else
  begin
    EnsureToken(FCurrent, ALexicalGoal);
    CurrentType := FTokens[FCurrent].TokenType;
  end;
  if ATokenType = gttEOF then
    Result := CurrentType = gttEOF
  else
    Result := (CurrentType <> gttEOF) and (CurrentType = ATokenType);
end;

function TGocciaParser.CheckNext(const ATokenType: TGocciaTokenType): Boolean;
var
  Line, Column: Integer;
begin
  EnsureToken(FCurrent, DefaultLexicalGoal);
  // the token after the cursor is read as an operator (AsksAsOperator)
  if (FTokens[FCurrent].TokenType <> gttEOF) and
     not (ATokenType in SLASH_TOKENS) and AsksAsOperator(FCurrent + 1) then
    Exit(ScanAsOperator(FCurrent + 1, Line, Column) = ATokenType);
  EnsureToken(FCurrent + 1, glgInputElementRegExp);
  if FCurrent + 1 >= FTokens.Count then
    Exit(False);
  Result := FTokens[FCurrent + 1].TokenType = ATokenType;
end;

// At the name after `async`: the goal of the token after that name. It is
// `=>` in an async arrow function, which both goals read alike, and after
// `of` the start of a for await head's iterable, where a `/` starts a
// regular expression.
function TGocciaParser.AsyncParameterFollowerGoal: TGocciaLexicalGoal;
begin
  if CheckUnescapedIdentifierKeywordWithLexicalGoal(KEYWORD_OF,
       glgInputElementDiv) then
    Result := glgInputElementRegExp
  else
    Result := glgInputElementDiv;
end;

function TGocciaParser.CheckNextWithLexicalGoal(
  const ATokenType: TGocciaTokenType;
  const ALexicalGoal: TGocciaLexicalGoal): Boolean;
begin
  EnsureToken(FCurrent, DefaultLexicalGoal);
  EnsureToken(FCurrent + 1, ALexicalGoal);
  if FCurrent + 1 >= FTokens.Count then
    Exit(False);
  Result := FTokens[FCurrent + 1].TokenType = ATokenType;
end;

function TGocciaParser.CheckNextIdentifierBindingWithLexicalGoal(
  const ALexicalGoal: TGocciaLexicalGoal): Boolean;
begin
  EnsureToken(FCurrent, DefaultLexicalGoal);
  EnsureToken(FCurrent + 1, ALexicalGoal);
  Result := (FCurrent + 1 < FTokens.Count) and
    IsIdentifierBindingToken(FTokens[FCurrent + 1].TokenType);
end;

function TGocciaParser.IsAwaitOperandStart: Boolean;
var
  NextType: TGocciaTokenType;
begin
  EnsureToken(FCurrent + 1, glgInputElementRegExp);
  if FCurrent + 1 >= FTokens.Count then
    Exit(False);

  NextType := FTokens[FCurrent + 1].TokenType;
  // What Primary and Unary can start an operand with. `as`, `from` and
  // `static` lex as tokens of their own, so an operand named with one of them
  // (`await as(x)`) starts here through IsIdentifierBindingToken, the same set
  // the binding sites take; `@` starts a decorated class expression
  // (`await @dec class {}`). Strict code refuses `static` as a name, but it
  // does so inside Primary, in the message that names the reserved word, so
  // counting it here is what reports that rather than a missing operand.
  // `let` is the asymmetric one: Primary refuses it as a name outright in
  // strict code, so it counts as a start only where Primary takes it.
  // `<` starts one only as a generic arrow function's type parameters, which
  // UnarySlow then refuses as it refuses every arrow without parentheses.
  if NextType = gttLess then
    Exit(IsGenericArrowFunctionAfterAwait);
  Result := IsIdentifierBindingToken(NextType) or
    (NextType in AWAIT_OPERAND_ONLY_TOKENS + AWAIT_OPERAND_OR_NAME_TAIL_TOKENS +
      [gttRegex]) or ((NextType = gttLet) and EffectiveNonStrictModeEnabled);
end;

// With `await` at FCurrent and '<' after it: whether a generic arrow function
// follows. The answer is no where `await` can be a name: in a Script, where
// `await < 3` is a comparison, and while the goal is still being detected,
// about which the '<' says nothing.
function TGocciaParser.IsGenericArrowFunctionAfterAwait: Boolean;
var
  SavedCurrent, GenericParametersEnd: Integer;
  SavedLexer: TGocciaLexerCheckpoint;
begin
  if (FInAsyncFunction = 0) and not FModuleSource and
     not FModuleSyntaxDetected and
     (FStaticBlockFunctionDepth <> FFunctionDepth) then
    Exit(False);
  SavedCurrent := FCurrent;
  if Assigned(FLexer) then
    SavedLexer := FLexer.CreateCheckpoint;
  FCurrent := SavedCurrent + 1;
  try
    Result := SkipToGenericArrowParameters(GenericParametersEnd);
  finally
    RewindTo(SavedCurrent);
    if Assigned(FLexer) then
      FLexer.RestoreCheckpoint(SavedLexer);
  end;
end;

// With `await` at FCurrent where it is not the operator (IsAwaitOperatorContext
// is false): whether the token after it can only be the operand of one, as in
// `() => { await load(); }`. In module code await is never a name, so any
// operand counts. In a Script it is one, and `await (x)`, `await [0]`,
// `await + 1`, a tagged template, `await!` and an `await` that ends its line
// are valid there. The words that continue an expression or a for head after
// the name (`await is P`, `await of xs`) count in neither, nor does `as`,
// which has a token type of its own. A `{` counts though
// `class C extends await {}` is valid: a heritage does not come through Unary.
function TGocciaParser.IsAwaitOperandWithoutAwaitContext: Boolean;
var
  Next: TGocciaToken;
  AwaitIsReserved: Boolean;
begin
  // after the name `await`, a `/` divides
  EnsureToken(FCurrent + 1, glgInputElementDiv);
  if FCurrent + 1 >= FTokens.Count then
    Exit(False);
  Next := FTokens[FCurrent + 1];
  AwaitIsReserved := FModuleSource or FModuleSyntaxDetected;
  if not AwaitIsReserved and
     HasLineTerminatorBetween(FTokens[FCurrent], Next) then
    Exit(False);

  if Next.TokenType = gttIdentifier then
    Exit((Next.Lexeme <> KEYWORD_IS) and (Next.Lexeme <> KEYWORD_OF) and
      (Next.Lexeme <> KEYWORD_SATISFIES));
  Result := (Next.TokenType in AWAIT_OPERAND_ONLY_TOKENS + [gttFrom, gttStatic]) or
    (AwaitIsReserved and (Next.TokenType in AWAIT_OPERAND_OR_NAME_TAIL_TOKENS));
end;

// A token taken other than through Advance counts as Advance's do: a list of
// holes (`[,,,]`) moves only through Match.
procedure TGocciaParser.CountTakenToken;
begin
  Dec(FLimitCountdown);
  if FLimitCountdown <= 0 then
    CheckCompileLimits(FLimitCountdown);
end;

function TGocciaParser.Match(const ATokenTypes: array of TGocciaTokenType): Boolean;
var
  TokenType: TGocciaTokenType;
  CurrentType: TGocciaTokenType;
  AsksForSlash: Boolean;
begin
  AsksForSlash := False;
  for TokenType in ATokenTypes do
    if TokenType in SLASH_TOKENS then
      AsksForSlash := True;
  if not AsksForSlash and SlashGivenBack then
    Exit(False);
  EnsureToken(FCurrent, DefaultLexicalGoal);
  CurrentType := FTokens[FCurrent].TokenType;
  if CurrentType = gttEOF then
    Exit(False);

  for TokenType in ATokenTypes do
  begin
    if CurrentType = TokenType then
    begin
      CountTakenToken;
      Inc(FCurrent);
      Exit(True);
    end;
  end;
  Result := False;
end;

function TGocciaParser.Match(const ATokenType: TGocciaTokenType): Boolean;
var
  CurrentType: TGocciaTokenType;
begin
  if not (ATokenType in SLASH_TOKENS) and SlashGivenBack then
    Exit(False);
  EnsureToken(FCurrent, DefaultLexicalGoal);
  CurrentType := FTokens[FCurrent].TokenType;
  if (CurrentType <> gttEOF) and (CurrentType = ATokenType) then
  begin
    CountTakenToken;
    Inc(FCurrent);
    Exit(True);
  end;
  Result := False;
end;

function TGocciaParser.MatchWithLexicalGoal(
  const ATokenType: TGocciaTokenType;
  const ALexicalGoal: TGocciaLexicalGoal): Boolean;
var
  CurrentType: TGocciaTokenType;
begin
  EnsureToken(FCurrent, ALexicalGoal);
  CurrentType := FTokens[FCurrent].TokenType;
  if (CurrentType <> gttEOF) and (CurrentType = ATokenType) then
  begin
    CountTakenToken;
    Inc(FCurrent);
    Exit(True);
  end;
  Result := False;
end;

function TGocciaParser.Consume(const ATokenType: TGocciaTokenType;
  const AMessage: string): TGocciaToken;
begin
  Result := Consume(ATokenType, AMessage, '');
end;

// A token not yet scanned is read as an operator (AsksAsOperator), so a `/`
// in its place is reported where it stands (#3438).
function TGocciaParser.Consume(const ATokenType: TGocciaTokenType;
  const AMessage, ASuggestion: string): TGocciaToken;
var
  Error: TGocciaSyntaxError;
  Line, Column: Integer;
begin
  if Check(ATokenType) then
    Exit(Advance);

  if not (ATokenType in SLASH_TOKENS) and AsksAsOperator(FCurrent) then
    ScanAsOperator(FCurrent, Line, Column)
  else
  begin
    Line := Peek.StartLine;
    Column := Peek.Column;
  end;
  Error := TGocciaSyntaxError.Create(AMessage, Line, Column,
    FFileName, FSourceLines);
  if ASuggestion <> '' then
    Error.Suggestion := ASuggestion;
  raise Error;
end;

function StringLiteralSourceHasStrictForbiddenEscape(const ASource: string;
  const AFirst, ALast: Integer): Boolean; forward;

// ES2026 §12.9.4.1 Static Semantics: Early Errors: in strict code no
// StringLiteral holds a LegacyOctalEscapeSequence or a
// NonOctalDecimalEscapeSequence. The rule is on the literal wherever the
// grammar uses one, so every reader that takes the string token at the
// cursor as a StringLiteral takes it here: a string expression, a property,
// class element or binding pattern key, an enum member name, a module
// specifier, a module export name, and an import attribute's key or value.
// The strictness is the code's the string is in (a class body is strict code
// in a non-strict file). A string in a type annotation is not a StringLiteral
// of ECMA-262 and is not read here. The error names the string's first
// character.
function TGocciaParser.AdvanceStringLiteral: TGocciaToken;
var
  Span: TGocciaSourceSpan;
begin
  Result := Advance;
  if not FStrictModeActive then
    Exit;
  Span := Result.Span;
  if StringLiteralSourceHasStrictForbiddenEscape(Span.Source,
       Span.StartOffset + 1, Span.EndOffset) then
    raise TGocciaSyntaxError.Create(
      'Strict mode string literals must not contain decimal escapes',
      Result.StartLine, Result.Column, FFileName, FSourceLines);
end;

// Consume for a string token taken as a StringLiteral.
function TGocciaParser.ConsumeStringLiteral(const AMessage,
  ASuggestion: string): TGocciaToken;
begin
  if Check(gttString) then
    Exit(AdvanceStringLiteral);
  // Raises: the token at the cursor is no string.
  Result := Consume(gttString, AMessage, ASuggestion);
end;

// ES2026 §12.10.1 Rules of Automatic Semicolon Insertion: a LineTerminator
// separates two adjacent tokens when the earlier one ends on a line before
// the one the later one starts on. A token can span lines (a template literal
// or the part of one after a substitution, a string with a LineContinuation
// or an unescaped U+2028 or U+2029); the line break inside it is part of the
// token, so the check compares the earlier token's end line with the later
// token's start line. A multi-line comment between them still counts.
function TGocciaParser.HasLineTerminatorBetween(const ABefore,
  AAfter: TGocciaToken): Boolean;
begin
  Result := LineTerminatorBetween(ABefore, AAfter);
end;

// ES2026 §12.10.1 [no LineTerminator here] between the previous token and Peek
function TGocciaParser.HasLineTerminatorBeforePeek: Boolean;
var
  Line, Column: Integer;
begin
  // where the next token starts is the same under either goal
  if AsksAsOperator(FCurrent) then
  begin
    ScanAsOperator(FCurrent, Line, Column);
    Exit(Previous.EndLine < Line);
  end;
  Result := HasLineTerminatorBetween(Previous, Peek);
end;

{ After a '.' that ends a line under ASI: whether the next line is a statement
  of its own, so that the '.' names nothing. TypeScript (parseRightSideOfDot)
  reads the next line's first word as the member unless a second word follows
  it on that line: `typeof shapes.` / `unit = 2` names `shapes.unit`, while in
  `typeof shapes.` / `let unit = 2` the name is missing and the second line is
  a declaration. ALexicalGoal is the goal the caller scans its own next token
  with; a word scans the same under every goal, so the look ahead changes no
  token the caller or the statement parser would have read differently. }
function TGocciaParser.NextLineStartsStatementAfterDot(
  const ALexicalGoal: TGocciaLexicalGoal): Boolean;
begin
  Result := False;
  if not FAutomaticSemicolonInsertion or not HasLineTerminatorBeforePeek or
     not IsIdentifierNameToken(Peek.TokenType) then
    Exit;
  EnsureToken(FCurrent + 1, ALexicalGoal);
  Result := (FCurrent + 1 < FTokens.Count) and
    IsIdentifierNameToken(FTokens[FCurrent + 1].TokenType) and
    not HasLineTerminatorBetween(Peek, FTokens[FCurrent + 1]);
end;

// ES2026 §15.3 / §15.9: an arrow's parameters and its `=>` share a line
procedure TGocciaParser.RaiseLineTerminatorBeforeArrow;
begin
  raise TGocciaSyntaxError.Create('Line break before "=>" is not allowed',
    CursorLine, CursorColumn, FFileName, FSourceLines,
    SSuggestArrowSameLine);
end;

// ES2026 §12.10 Automatic Semicolon Insertion
{ The module path of an import or re-export, remembering where it was. }
function TGocciaParser.ConsumeModuleSpecifier(const AMessage: string): string;
var
  Token: TGocciaToken;
begin
  Token := ConsumeStringLiteral(AMessage, SSuggestProvideModulePath);
  FModuleSpecifierStart := Token.Span.StartOffset;
  FModuleSpecifierEnd := Token.Span.EndOffset;
  Result := Token.Lexeme;
end;

{ An assertion is erased, so the expression it applies to would end before
  its text. When the expression was already parenthesized, the assertion
  starts at the parenthesis: `((x) as T)` keeps only its outer pair, and the
  assertion has to cover the inner one. }
procedure TGocciaParser.RecordTypeAssertion(
  const AExpression: TGocciaExpression;
  const AKind: TGocciaTypeAssertionKind; const AStartOffset,
  AEndOffset: Integer; const ATypeRanges: TGocciaTypeRangeArray);
begin
  if AExpression.HasParenRange and
     (AExpression.ParenEndOffset <= AStartOffset) then
    AExpression.AddTypeAssertion(AKind, AExpression.ParenStartOffset,
      AEndOffset, ATypeRanges)
  else
    AExpression.AddTypeAssertion(AKind, AStartOffset, AEndOffset, ATypeRanges);
end;

{ One `as` or `satisfies` assertion on AOperand, where one starts at the
  current token: the word, its type, and the record of both. TypeScript takes
  neither word as an operator after a line break: there it starts the next
  statement, as in `as(1)`. AForTarget marks the target of a for-in or for-of
  loop, `for (x as T of xs)`, whose asserted type ends at the loop's `of`. }
function TGocciaParser.TryParseTypeAssertion(
  const AOperand: TGocciaExpression; const AForTarget: Boolean): Boolean;
var
  Kind: TGocciaTypeAssertionKind;
  Word: string;
  AssertionStart, TypeStart: Integer;
begin
  if CheckWithLexicalGoal(gttAs, glgInputElementDiv) and
     not HasLineTerminatorBeforePeek then
  begin
    Kind := takAs;
    Word := KEYWORD_AS;
    Advance;
  end
  else if not HasLineTerminatorBeforePeek and
    MatchContextualKeywordWithLexicalGoal(KEYWORD_SATISFIES,
      glgInputElementDiv) then
  begin
    Kind := takSatisfies;
    Word := KEYWORD_SATISFIES;
  end
  else
    Exit(False);

  AssertionStart := Previous.Span.StartOffset;
  TypeStart := FCurrent;
  if (Kind = takAs) and Check(gttConst) then
    Advance
  else if CollectExpressionTypeAnnotation(AForTarget) = '' then
    raise TGocciaSyntaxError.Create(
      Format('Expected type annotation after "%s"', [Word]),
      CursorLine, CursorColumn, FFileName, FSourceLines);
  RecordTypeAssertion(AOperand, Kind, AssertionStart,
    Previous.Span.EndOffset, TypeRangesBetween(tsType, TypeStart, FCurrent));
  Result := True;
end;

procedure TGocciaParser.RecordModuleSpecifier(
  const ADeclaration: TGocciaStatement);
begin
  if ADeclaration is TGocciaImportDeclaration then
  begin
    TGocciaImportDeclaration(ADeclaration).SetModuleSpecifierRange(
      FModuleSpecifierStart, FModuleSpecifierEnd);
    TGocciaImportDeclaration(ADeclaration).SetAttributeRanges(
      FImportAttributes);
  end
  else if ADeclaration is TGocciaReExportDeclaration then
  begin
    TGocciaReExportDeclaration(ADeclaration).SetModuleSpecifierRange(
      FModuleSpecifierStart, FModuleSpecifierEnd);
    TGocciaReExportDeclaration(ADeclaration).SetAttributeRanges(
      FImportAttributes);
  end;
  FImportAttributes := nil;
  RecordSpecifierRanges(ADeclaration);
end;

{ An attribute runs from its key to its value. }
procedure TGocciaParser.RecordImportAttribute(const AKeyToken,
  AValueToken: TGocciaToken);
var
  Attribute: TGocciaImportAttributeRange;
begin
  Attribute.StartOffset := AKeyToken.Span.StartOffset;
  Attribute.EndOffset := AValueToken.Span.EndOffset;
  Attribute.Key.Flags := [];
  Attribute.Key.StartOffset := AKeyToken.Span.StartOffset;
  Attribute.Key.EndOffset := AKeyToken.Span.EndOffset;
  if AKeyToken.TokenType = gttString then
    Attribute.Key.Kind := apkKeyString
  else
    Attribute.Key.Kind := apkKeyIdentifier;
  Attribute.ValueStartOffset := AValueToken.Span.StartOffset;
  Attribute.ValueEndOffset := AValueToken.Span.EndOffset;
  SetLength(FImportAttributes, Length(FImportAttributes) + 1);
  FImportAttributes[High(FImportAttributes)] := Attribute;
end;

{ A specifier's range runs from its first token, `type` included, to its
  last, with the binding or export name and offset for compiler early errors. }
procedure TGocciaParser.AddSpecifierRange(const AKind: TGocciaASTPartKind;
  const AStartOffset, AEndOffset: Integer; const ATypeOnly: Boolean;
  const AName, ALocalName: string; const ANameOffset: Integer);
var
  Flags: TGocciaASTPartFlags;
  Index: Integer;
begin
  Flags := [];
  if ATypeOnly then
    Include(Flags, apfTypeOnly);
  Index := Length(FSpecifiers);
  SetLength(FSpecifiers, Index + 1);
  FSpecifiers[Index].Range.Kind := AKind;
  FSpecifiers[Index].Range.StartOffset := AStartOffset;
  FSpecifiers[Index].Range.EndOffset := AEndOffset;
  FSpecifiers[Index].Range.Flags := Flags;
  FSpecifiers[Index].Name := AName;
  FSpecifiers[Index].LocalName := ALocalName;
  FSpecifiers[Index].NameOffset := ANameOffset;
end;

procedure TGocciaParser.RecordSpecifierRanges(
  const ADeclaration: TGocciaStatement);
begin
  if ADeclaration is TGocciaImportDeclaration then
    TGocciaImportDeclaration(ADeclaration).SetSpecifiers(FSpecifiers)
  else if ADeclaration is TGocciaReExportDeclaration then
    TGocciaReExportDeclaration(ADeclaration).SetSpecifiers(FSpecifiers)
  else if ADeclaration is TGocciaExportDeclaration then
    TGocciaExportDeclaration(ADeclaration).SetSpecifiers(FSpecifiers);
  FSpecifiers := nil;
end;

{ The specifiers and the module path of an erased `import type` or
  `export type` statement, read back from the tokens it consumed. It reads
  only consumed tokens, so it lexes nothing ahead, and it never raises: an
  `import type` is skipped, so this runs on text the parser has not otherwise
  looked at, and an `export type` list or wildcard was already read as a
  value export is. A shape that is not an import or export clause
  (`import type A = require("m")`) records nothing. }
procedure TGocciaParser.RecordErasedModuleParts(
  const AStatement: TGocciaEmptyStatement; const AFirstToken: Integer);
var
  Parts: TGocciaASTPartRangeArray;
  I, Last, ClauseStart, SpecifierStart, SpecifierEnd: Integer;
  IsImport: Boolean;
  ListKind: TGocciaASTPartKind;

  function At(const AIndex: Integer): TGocciaTokenType;
  begin
    if AIndex <= Last then
      Result := FTokens[AIndex].TokenType
    else
      Result := gttEOF;
  end;

begin
  IsImport := AStatement.ErasedTypeKind = etkImport;
  if IsImport then
    ListKind := apkImportSpecifier
  else
    ListKind := apkExportSpecifier;
  Last := FCurrent - 1;
  I := AFirstToken;

  // An import's default binding, then the comma before a clause.
  if IsImport and not (At(I) in [gttLeftBrace, gttStar, gttEOF]) then
  begin
    AppendPartRange(Parts, apkImportDefaultSpecifier,
      FTokens[I].Span.StartOffset, FTokens[I].Span.EndOffset, [apfTypeOnly]);
    Inc(I);
    if At(I) = gttComma then
      Inc(I)
    else if At(I) <> gttFrom then
      Exit;
  end;

  if IsImport and (At(I) = gttFrom) then
  begin
    // A default binding alone: no clause follows it.
  end
  else if At(I) = gttStar then
  begin
    // `* as ns`; `export type * from` and `export type * as ns from` have no
    // specifier node.
    ClauseStart := I;
    Inc(I);
    if At(I) = gttAs then
    begin
      Inc(I);
      if At(I) = gttEOF then
        Exit;
      if IsImport then
        AppendPartRange(Parts, apkImportNamespaceSpecifier,
          FTokens[ClauseStart].Span.StartOffset, FTokens[I].Span.EndOffset,
          [apfTypeOnly]);
      Inc(I);
    end
    else if IsImport then
      Exit;
  end
  else if At(I) = gttLeftBrace then
  begin
    Inc(I);
    while not (At(I) in [gttRightBrace, gttEOF]) do
    begin
      SpecifierStart := FTokens[I].Span.StartOffset;
      SpecifierEnd := SpecifierStart;
      while not (At(I) in [gttComma, gttRightBrace, gttEOF]) do
      begin
        SpecifierEnd := FTokens[I].Span.EndOffset;
        Inc(I);
      end;
      if SpecifierEnd > SpecifierStart then
        AppendPartRange(Parts, ListKind, SpecifierStart, SpecifierEnd,
          [apfTypeOnly]);
      if At(I) = gttComma then
        Inc(I);
    end;
    if At(I) = gttRightBrace then
      Inc(I);
  end
  else
    Exit;

  if (At(I) = gttFrom) and (At(I + 1) = gttString) then
    AppendPartRange(Parts, apkModuleSpecifier,
      FTokens[I + 1].Span.StartOffset, FTokens[I + 1].Span.EndOffset, []);

  AStatement.SetModuleParts(Parts);
end;

{ The key just consumed, as a range. The key is one token, preceded by the
  `#` token of a private name; `get`, `static`, `async` and `*` before it are
  not part of it. }
function TGocciaParser.KeyRangeAtPrevious(
  const APrivate: Boolean): TGocciaASTPartRange;
begin
  Result.Flags := [];
  Result.StartOffset := Previous.Span.StartOffset;
  Result.EndOffset := Previous.Span.EndOffset;
  case Previous.TokenType of
    gttString: Result.Kind := apkKeyString;
    gttNumber: Result.Kind := apkKeyNumeric;
    gttBigInt: Result.Kind := apkKeyBigInt;
  else
    Result.Kind := apkKeyIdentifier;
  end;
  if APrivate and (FCurrent >= 2) and
     (FTokens[FCurrent - 2].TokenType = gttHash) then
    Result.StartOffset := FTokens[FCurrent - 2].Span.StartOffset;
end;

procedure TGocciaParser.ConsumeSemicolonOrASI(const AMessage, ASuggestion: string);
begin
  if Check(gttSemicolon) then
  begin
    Advance;
    Exit;
  end;

  // ES2026 §12.10 rules 2-3: } and EOF always terminate a statement.
  // These are mandatory ASI points in the spec and apply regardless of
  // whether full ASI is enabled.
  if Check(gttRightBrace) or Check(gttEOF) then
    Exit;

  if not FAutomaticSemicolonInsertion then
  begin
    Consume(gttSemicolon, AMessage, ASuggestion);
    Exit;
  end;

  // ES2026 §12.10 rule 1: newline between previous and current token
  if HasLineTerminatorBeforePeek then
    Exit;

  Consume(gttSemicolon, AMessage, ASuggestion);
end;

// ES2026 §12.10.1 rule 1: do-while's trailing semicolon may be inserted
// after the condition's closing ")" even without a line terminator.
procedure TGocciaParser.ConsumeDoWhileSemicolonOrASI(
  const AMessage, ASuggestion: string);
begin
  if Check(gttSemicolon) then
  begin
    Advance;
    Exit;
  end;

  if Check(gttRightBrace) or Check(gttEOF) then
    Exit;

  if not FAutomaticSemicolonInsertion then
  begin
    Consume(gttSemicolon, AMessage, ASuggestion);
    Exit;
  end;

  if HasLineTerminatorBeforePeek or
     (Previous.TokenType = gttRightParen) then
    Exit;

  Consume(gttSemicolon, AMessage, ASuggestion);
end;

// ES2026 §12.10 Check whether ASI would apply at current position
function TGocciaParser.CheckSemicolonOrASI: Boolean;
begin
  if Check(gttSemicolon) then
    Exit(True);
  // ES2026 §12.10 rules 2-3: } and EOF always terminate a statement
  if Check(gttRightBrace) or Check(gttEOF) then
    Exit(True);
  if not FAutomaticSemicolonInsertion then
    Exit(False);
  Result := HasLineTerminatorBeforePeek;
end;

// ES2026 §16.2.2.1 Static Semantics: Early Errors for ModuleExportName
function IsWellFormedModuleExportName(const AName: string): Boolean;
var
  ByteLength: Integer;
  CodePoint: Cardinal;
  Index: Integer;
begin
  Index := 1;
  while Index <= Length(AName) do
  begin
    if (not TryReadCodePointAtAllowSurrogates(AName, Index, CodePoint,
       ByteLength)) or IsUnicodeSurrogateCodePoint(CodePoint) then
      Exit(False);
    Inc(Index, ByteLength);
  end;
  Result := True;
end;

function TGocciaParser.IsIdentifierNameToken(
  const ATokenType: TGocciaTokenType): Boolean;
begin
  case ATokenType of
    gttIdentifier,
    gttTrue, gttFalse, gttNull,
    gttConst, gttLet, gttClass, gttEnum, gttExtends, gttNew, gttThis,
    gttSuper, gttStatic, gttReturn, gttIf, gttElse, gttFor, gttWhile, gttDo,
    gttSwitch, gttCase, gttDefault, gttBreak, gttContinue, gttThrow, gttTry, gttCatch,
    gttFinally, gttImport, gttExport, gttFrom, gttAs,
    gttVar, gttWith, gttFunction, gttTypeof, gttVoid, gttInstanceof, gttIn,
    gttDelete:
      Exit(True);
  end;
  Result := False;
end;

function TGocciaParser.IsIdentifierBindingToken(
  const ATokenType: TGocciaTokenType): Boolean;
begin
  case ATokenType of
    gttIdentifier,
    gttAs, gttFrom, gttStatic:
      Exit(True);
  end;
  Result := False;
end;

// ES2026 §13.1 LabelIdentifier : Identifier
// ES2026 §13.1.1 Static Semantics: Early Errors
// `as`, `from` and `async` are Identifiers everywhere; `let` and `static` are
// Identifiers only outside strict mode code. `async` lexes as gttIdentifier.
function TGocciaParser.IsLabelIdentifierToken(
  const ATokenType: TGocciaTokenType): Boolean;
begin
  case ATokenType of
    gttIdentifier, gttAs, gttFrom:
      Result := True;
    gttLet, gttStatic:
      Result := EffectiveNonStrictModeEnabled;
  else
    Result := False;
  end;
end;

// ES2026 §13.2.5 LiteralPropertyName:
// IdentifierName, StringLiteral, or NumericLiteral.
function TGocciaParser.ConsumeLiteralPropertyName(const AMessage,
  ASuggestion: string): string;
begin
  if Check(gttString) then
    Exit(AdvanceStringLiteral.Lexeme);

  if Check(gttNumber) then
    Exit(NumberToString(ConvertNumberLiteral(Advance.Lexeme)));

  if Check(gttBigInt) then
    Exit(ConvertBigIntLiteralName(Advance.Lexeme));

  if not IsIdentifierNameToken(AskedTokenType) then
    RaiseSyntaxErrorAtCursor(AMessage, ASuggestion);
  Result := Advance.Lexeme;
end;

function TGocciaParser.ConsumeModuleExportName(
  const AMessage, ASuggestion: string): TGocciaToken;
begin
  if Check(gttString) then
  begin
    if not IsWellFormedModuleExportName(Peek.Lexeme) then
      raise TGocciaSyntaxError.Create(
        'String-literal module export names must be well-formed Unicode',
        CursorLine, CursorColumn, FFileName, FSourceLines,
        SSuggestExportNameSurrogatePair);
    Exit(AdvanceStringLiteral);
  end;

  if not IsIdentifierNameToken(AskedTokenType) then
    RaiseSyntaxErrorAtCursor(AMessage, ASuggestion);
  Result := Advance;
end;

function TGocciaParser.IsReservedKeywordName(const AName: string): Boolean;
begin
  Result := IsReservedKeyword(AName) and (AName <> KEYWORD_LET);
end;

function TGocciaParser.CheckUnescapedIdentifierKeyword(
  const AKeyword: string): Boolean;
begin
  // a word is asked for (AsksAsOperator)
  if SlashGivenBack then
    Exit(False);
  Result := CheckUnescapedIdentifierKeywordWithLexicalGoal(
    AKeyword, DefaultLexicalGoal);
end;

function TGocciaParser.CheckUnescapedIdentifierKeywordWithLexicalGoal(
  const AKeyword: string;
  const ALexicalGoal: TGocciaLexicalGoal): Boolean;
var
  Token: TGocciaToken;
begin
  if FCurrent < FTokens.Count then
    Token := FTokens.At(FCurrent)
  else
  begin
    EnsureToken(FCurrent, ALexicalGoal);
    Token := FTokens[FCurrent];
  end;
  Result := (Token.TokenType = gttIdentifier) and
    (Token.Lexeme = AKeyword) and not Token.ContainsEscape;
end;

function TGocciaParser.CheckEscapedIdentifierKeyword(
  const AKeyword: string): Boolean;
var
  Token: TGocciaToken;
begin
  // a word is asked for (AsksAsOperator)
  if SlashGivenBack then
    Exit(False);
  EnsureToken(FCurrent, DefaultLexicalGoal);
  Token := FTokens[FCurrent];
  Result := (Token.TokenType = gttIdentifier) and
    (Token.Lexeme = AKeyword) and Token.ContainsEscape;
end;

function TGocciaParser.EffectiveNonStrictModeEnabled: Boolean;
begin
  Result := FNonStrictModeEnabled and not FStrictModeActive;
end;

function TGocciaParser.IsLexicalDeclarationStart: Boolean;
var
  NextToken: TGocciaToken;
begin
  if Check(gttConst) then
    Exit(True);

  if not Check(gttLet) then
    Exit(False);

  if not EffectiveNonStrictModeEnabled then
    Exit(True);

  EnsureToken(FCurrent + 1, glgInputElementDiv);
  if FCurrent + 1 >= FTokens.Count then
    Exit(False);

  NextToken := FTokens[FCurrent + 1];
  if NextToken.TokenType = gttLeftBracket then
    Exit(True);

  // ES2026 §14.3.1: a LexicalDeclaration has no [no LineTerminator here] after
  // let, so in a statement list `let` followed by a binding identifier on the
  // next line declares it (`let \n yield` in a generator is then an early
  // error, not two statements).
  if not FSubStatement and (IsIdentifierBindingToken(NextToken.TokenType) or
     (NextToken.TokenType = gttLet) or
     ((NextToken.TokenType = gttIdentifier) and
      ((NextToken.Lexeme = 'yield') or (NextToken.Lexeme = 'await')))) then
    Exit(True);

  if IsIdentifierBindingToken(NextToken.TokenType) and
     not (FAutomaticSemicolonInsertion and HasLineTerminatorBetween(Peek, NextToken)) then
    Exit(True);

  if FAutomaticSemicolonInsertion and HasLineTerminatorBetween(Peek, NextToken) then
    Exit(False);

  Result := NextToken.TokenType = gttLeftBrace;
end;

// ES2026 §14.7.4 ForStatement, §14.7.5 ForInOfStatement: after `for (`,
// whether `const` or `let` starts a LexicalDeclaration or ForDeclaration.
// Outside strict mode code `let` is also an Identifier, and the grammar's
// lookahead decides between the two:
//   for ( [lookahead ≠ let [] Expression ; ... ; ... )
//   for ( [lookahead ≠ let [] LeftHandSideExpression in ... )
//   for ( [lookahead ∉ { let, async of }] LeftHandSideExpression of ... )
//   for await ( [lookahead ≠ let] LeftHandSideExpression of ... )
// So `let` starts the declaration when a binding follows it (`[`, an opening
// brace or a BindingIdentifier) and is the identifier otherwise, as in
// `for (let in o)`, `for (let; ; )` and `for (let.x = 0; ; )`. A line break
// between `let` and the binding changes nothing: §12.10.1 inserts a semicolon
// only before a token that no production allows, and never as one of the two
// semicolons of a for header.
function TGocciaParser.IsForHeadLexicalDeclarationStart: Boolean;
var
  NextToken: TGocciaToken;
begin
  if Check(gttConst) then
    Exit(True);

  if not Check(gttLet) then
    Exit(False);

  if not EffectiveNonStrictModeEnabled then
    Exit(True);

  EnsureToken(FCurrent + 1, glgInputElementDiv);
  if FCurrent + 1 >= FTokens.Count then
    Exit(False);

  // `let [` is never the expression, `let` before an opening brace has no
  // expression reading, and `let let` is a declaration whose name is the
  // early error (§14.3.1.1 and §14.7.5.1: BoundNames contains "let").
  NextToken := FTokens[FCurrent + 1];
  if NextToken.TokenType in [gttLeftBracket, gttLeftBrace, gttLet] then
    Exit(True);

  if not IsIdentifierBindingToken(NextToken.TokenType) then
    Exit(False);

  if (NextToken.TokenType = gttIdentifier) and
     (NextToken.Lexeme = KEYWORD_OF) and not NextToken.ContainsEscape then
    Exit(ForHeadLetOfIsDeclaration);

  Result := True;
end;

// Whether AToken is a word that follows the binding of a for-in or for-of
// declaration: `in`, `of`, or `is`, this language's pattern filter. One
// written with an escape, which is an identifier token whatever it spells,
// counts only with AAllowEscaped.
function IsForBindingFollower(const AToken: TGocciaToken;
  const AAllowEscaped: Boolean): Boolean;
begin
  if AToken.TokenType = gttIn then
    Exit(True);
  Result := (AToken.TokenType = gttIdentifier) and
    (AAllowEscaped or not AToken.ContainsEscape) and
    ((AToken.Lexeme = KEYWORD_OF) or (AToken.Lexeme = KEYWORD_IN) or
     (AToken.Lexeme = KEYWORD_IS));
end;

// After `for (` in non-strict code, at `let of`: whether that declares `of`.
// `for (let of xs)` reads as a for-of loop that assigns to `let`, which the
// lookahead of ES2026 §14.7.5 forbids, so `let of` can only be the
// declaration. It is one where a ForDeclaration or LexicalDeclaration goes on
// after the name: `of`, `in`, an initializer, `,` or `;`, and this language's
// pattern filter (`is`) and type annotation. Before any other token no
// production fits; the answer is then no, and the expression parse reports
// the forbidden target. Looks one token past `of` and never raises.
function TGocciaParser.ForHeadLetOfIsDeclaration: Boolean;
var
  AfterName: TGocciaToken;
  SavedLexer: TGocciaLexerCheckpoint;
begin
  Result := False;
  if Assigned(FLexer) then
    SavedLexer := FLexer.CreateCheckpoint;
  try
    // The division goal: none of the tokens asked for depends on the goal,
    // and under it a `/` cannot raise an unterminated-regex error.
    EnsureToken(FCurrent + 2, glgInputElementDiv);
  except
    on TGocciaLexerError do
    begin
      // A token that does not scan continues no declaration. Give it back,
      // so that the parse that reaches it scans it from its start.
      if Assigned(FLexer) then
        FLexer.RestoreCheckpoint(SavedLexer);
      Exit;
    end;
  end;
  if FCurrent + 2 >= FTokens.Count then
    Exit;

  AfterName := FTokens[FCurrent + 2];
  Result := (AfterName.TokenType in
      [gttAssign, gttComma, gttSemicolon, gttColon]) or
    IsForBindingFollower(AfterName, False);
end;

// In a for head, whether the token at AIndex is the one that follows the
// binding of a for-in or for-of declaration: `in`, `of` or `is`, this
// language's pattern filter. The caller is at a token that stands where the
// binding goes and cannot be one. A yes means the head is a for-in or for-of
// head all the same, so what is wrong with it is that token, as in
// `for (let let of xs)` (ES2026 §14.7.5.1: the BoundNames of a ForDeclaration
// may not contain "let"), and it is no for(init; test; update) loop. That holds
// whatever the rest of the head is, a `;` of its own included: the token is no
// binding in either reading, so this look needs no scan of the head. An `in`,
// `of` or `is` written with an escape counts too: the head is read as that
// loop, and the escape is an error of its own. Scans no further than AIndex,
// never raises, and on a no gives back what it scanned, so that the parse
// which reaches that token scans it under its own goal.
function TGocciaParser.ForInOfFollowsBindingAt(const AIndex: Integer): Boolean;
var
  SavedLexer: TGocciaLexerCheckpoint;
begin
  Result := False;
  if Assigned(FLexer) then
    SavedLexer := FLexer.CreateCheckpoint;
  try
    // The division goal: none of the tokens asked for depends on the goal,
    // and under it a `/` cannot raise an unterminated-regex error.
    EnsureToken(AIndex, glgInputElementDiv);
    if AIndex < FTokens.Count then
      Result := IsForBindingFollower(FTokens[AIndex], True);
  except
    // A token that does not scan follows no binding.
    on TGocciaLexerError do
      Result := False;
  end;
  if not Result and Assigned(FLexer) then
    FLexer.RestoreCheckpoint(SavedLexer);
end;

function TGocciaParser.StatementIsDirective(const AStatement: TGocciaStatement;
  out AIsUseStrict, AHasStrictForbiddenEscape: Boolean): Boolean;
var
  Expression: TGocciaExpression;
  SourceText: string;
begin
  Result := False;
  AIsUseStrict := False;
  AHasStrictForbiddenEscape := False;

  if not (AStatement is TGocciaExpressionStatement) then
    Exit;

  Expression := TGocciaExpressionStatement(AStatement).Expression;
  if not (Expression is TGocciaLiteralExpression) or Expression.Parenthesized then
    Exit;

  if TGocciaLiteralExpression(Expression).Kind <> lkString then
    Exit;

  Result := True;
  SourceText := TGocciaLiteralExpression(Expression).SourceText;
  AHasStrictForbiddenEscape := StringLiteralSourceHasStrictForbiddenEscape(
    SourceText, 1, Length(SourceText));
  AIsUseStrict := (SourceText = #34 + USE_STRICT_DIRECTIVE + #34) or
    (SourceText = #39 + USE_STRICT_DIRECTIVE + #39);
end;

// ES2026 §15.8 AwaitExpression: `await` is the operator where the grammar's
// [Await] parameter is set: in an async function (§15.8), in a class static
// block (§15.7 ClassStaticBlockStatementList) and at the top level of a
// Module (§16.2). FStaticBlockFunctionDepth covers the parameters of a plain
// arrow directly in the block too (§15.3 ArrowParameters[?Yield, ?Await]).
// While the source type is still being detected, the top level counts as a
// Module's until the file is retried as a Script. The grammar passes [Await]
// on to a class field's Initializer as well, but this parser reads await as a
// name in every one (ParseClassFieldInitializer), as V8 does for an instance
// field; JavaScriptCore refuses it inside a static block. An async function in
// the initializer has its await again, which FInAsyncFunction counts.
function TGocciaParser.IsAwaitOperatorContext: Boolean;
begin
  Result := (FInAsyncFunction > 0) or
    (not FInClassFieldInitializer and
     ((FStaticBlockFunctionDepth = FFunctionDepth) or
      ((FFunctionDepth = 0) and (FModuleSource or
       (FDetectModuleGoal and not FScriptAwaitFallback)))));
end;

function TGocciaParser.IsAwaitUsingDeclarationStart: Boolean;
var
  Ignored: Boolean;
begin
  Result := IsAwaitUsingDeclarationStart(Ignored);
end;

// AInForHead: after `for (`, `await using let` before `in`, `of` or `is` is
// the declaration too: no expression has two names in a row, so its `let` is
// the name it cannot be (ES2027 §14.7.5.1) whatever follows. Before `in` the
// token is reported all the same, though a for-in head takes no using
// declaration at all (its ForDeclaration is [~Using]). `await using` before
// any other token that cannot be the binding is read by the parse as the
// expression it is in the head of a for(init; test; update) loop,
// `await using - 1`, and refused where it is none (RefuseMalformedForHead).
function TGocciaParser.IsAwaitUsingDeclarationStart(
  out ADroppedGoalSensitiveToken: Boolean;
  const AInForHead: Boolean): Boolean;
var
  AwaitToken, UsingToken, BindingToken: TGocciaToken;
  SavedLexer: TGocciaLexerCheckpoint;
begin
  ADroppedGoalSensitiveToken := False;
  if not CheckUnescapedIdentifierKeyword(KEYWORD_AWAIT) then
    Exit(False);

  if Assigned(FLexer) then
    SavedLexer := FLexer.CreateCheckpoint;
  // Scan the token after `await` under the division goal so `/` never raises
  // an unterminated-regex error; drop any goal-sensitive token (`/` or `/=`)
  // so the committed parser chooses the goal for `+Await` vs identifier code.
  EnsureToken(FCurrent + 1, glgInputElementDiv);
  if FCurrent + 1 >= FTokens.Count then
    Exit(False);

  AwaitToken := FTokens[FCurrent];
  UsingToken := FTokens[FCurrent + 1];
  if (UsingToken.TokenType <> gttIdentifier) or
     (UsingToken.Lexeme <> KEYWORD_USING) or
     UsingToken.ContainsEscape or
     HasLineTerminatorBetween(AwaitToken, UsingToken) then
  begin
    if Assigned(FLexer) and
       FLexer.HasGoalSensitiveTokenSince(SavedLexer.TokenCount) then
    begin
      FLexer.RestoreCheckpoint(SavedLexer);
      ADroppedGoalSensitiveToken := True;
    end;
    Exit(False);
  end;

  // After identifier `using`, `/` divides (`await using / 2`), so the
  // division goal matches what the expression parser would scan.
  EnsureToken(FCurrent + 2, glgInputElementDiv);
  if FCurrent + 2 >= FTokens.Count then
    Exit(False);

  BindingToken := FTokens[FCurrent + 2];
  if HasLineTerminatorBetween(UsingToken, BindingToken) then
    Exit(False);
  Result := IsIdentifierBindingToken(BindingToken.TokenType) or
    (AInForHead and (BindingToken.TokenType = gttLet) and
     ForInOfFollowsBindingAt(FCurrent + 3));
end;

// ES2026 §13.1.1: await is reserved in Module identifiers. During
// detection defer the diagnostic until the source goal has settled.
procedure TGocciaParser.ValidateAwaitIdentifier(const AToken: TGocciaToken);
begin
  if AToken.Lexeme <> KEYWORD_AWAIT then
    Exit;
  if FModuleSource then
    raise TGocciaSyntaxError.Create('Module code must not use await as an identifier',
      AToken.StartLine, AToken.Column, FFileName, FSourceLines);
  if FDetectModuleGoal and not Assigned(FDeferredAwaitIdentifier) then
    FDeferredAwaitIdentifier := AToken;
end;

procedure TGocciaParser.ValidateReservedIdentifierName(
  const AToken: TGocciaToken; const AStrictMode: Boolean);
begin
  // ES2026 §12.7.2 ReservedWord: `debugger` is a reserved word, however it is
  // written, and an escaped reserved word is a SyntaxError.
  if AToken.Lexeme = KEYWORD_DEBUGGER then
    raise TGocciaSyntaxError.Create('Unexpected reserved word "debugger"',
      AToken.StartLine, AToken.Column, FFileName, FSourceLines);
  if AToken.ContainsEscape and IsReservedKeywordName(AToken.Lexeme) then
    raise TGocciaSyntaxError.Create(
      'Keyword must not contain escaped characters',
      AToken.StartLine, AToken.Column, FFileName, FSourceLines);
  if AStrictMode and IsStrictModeReservedKeyword(AToken.Lexeme) then
    RaiseReservedWordError(AToken, 'Strict mode code must not use reserved word ''',
      ''' as an identifier');
end;

procedure TGocciaParser.ValidateIdentifierReference(const AToken: TGocciaToken);
begin
  ValidateAwaitIdentifier(AToken);
  if FEarlyErrorsChecked then
    Exit;
  ValidateReservedIdentifierName(AToken, not EffectiveNonStrictModeEnabled);
end;

// ES2026 §13.1.1 Static Semantics: Early Errors (BindingIdentifier)
// The rule holds in strict code only, and this does not ask: each caller knows whether its binding is strict.
procedure TGocciaParser.RejectEvalOrArgumentsBinding(const AName: string;
  const ALine, AColumn: Integer);
begin
  if FEarlyErrorsChecked then
    Exit;
  if (AName = IDENTIFIER_EVAL) or (AName = IDENTIFIER_ARGUMENTS) then
    raise TGocciaSyntaxError.Create(SUnexpectedEvalOrArgumentsInStrictMode,
      ALine, AColumn, FFileName, FSourceLines);
end;

// ES2026 §13.1.1: in strict mode code no BindingIdentifier has the
// StringValue "let", in which an escape is resolved (§13.1.2). Written plainly
// `let` is a token that no binding takes, so only `l\u0065t` and the like get
// here. The compiler reports such a name in a declaration that it compiles;
// the parser reports it in a declaration of a loop's head, which a loop of a
// kind that is off never reaches the compiler with (#3087). A function's name
// and its parameters keep the compiler's error.
procedure TGocciaParser.RejectStrictLetBinding(const AName: string;
  const ALine, AColumn: Integer);
begin
  if FEarlyErrorsChecked or EffectiveNonStrictModeEnabled or
     (AName <> KEYWORD_LET) then
    Exit;
  raise TGocciaSyntaxError.Create(
    'Unexpected strict mode reserved word ''let''', ALine, AColumn,
    FFileName, FSourceLines);
end;

procedure TGocciaParser.RaiseLetAsLexicalBinding(const ALine,
  AColumn: Integer);
begin
  raise TGocciaSyntaxError.Create('let is disallowed as a lexically bound name',
    ALine, AColumn, FFileName, FSourceLines);
end;

// ES2026 §14.3.1.1 and §14.7.5.1 Static Semantics: Early Errors
// A let or const declaration, as a statement or in a for head, may not bind the name "let". The ES2027 draft says
// the same of a using and an await using declaration (§14.3.1.1, §14.7.5.1), and TC39 Pattern Matching §30.1.1 of
// a let or const binding in a match pattern. The name is the binding's StringValue (ES2026 §13.1.2), in which an
// escape is resolved, so writing the name with one is no way around the rule. Only non-strict code needs it here:
// written plainly, `let` is a token that no lexical binding takes, and in strict mode code the name is a reserved
// word, reported as one.
// A source whose goal is detected is read as a non-strict Script first and, once it is found to be a Module, again
// as strict code, which reports the name as that reserved word (TGocciaSourcePipeline.Parse). So during detection
// the error is held: SettleDetectedModuleGoal raises it for a Script, and ParseProgram when the parse stops on
// another error before the goal is known.
// Strict code reports the name here as the reserved word, as the compiler
// reports it in a declaration that it compiles (RejectStrictLetBinding), so
// that a loop head's binding is reported while the loop is off too (#3087).
procedure TGocciaParser.RejectLetAsLexicalBinding(const AName: string;
  const ALine, AColumn: Integer);
begin
  if FEarlyErrorsChecked or (AName <> KEYWORD_LET) then
    Exit;
  if not EffectiveNonStrictModeEnabled then
    RejectStrictLetBinding(AName, ALine, AColumn);
  if not FDetectModuleGoal then
    RaiseLetAsLexicalBinding(ALine, AColumn)
  // Only the first error a Script would report is held: an import.meta held already comes before this name.
  else if (FDeferredLetNameLine = 0) and (FDeferredImportMetaLine = 0) then
  begin
    FDeferredLetNameLine := ALine;
    FDeferredLetNameColumn := AColumn;
  end;
end;

// Runs ACheck on each name APattern binds, however deep in it; a name in a default value is no binding.
procedure TGocciaParser.CheckPatternBindingNames(
  const APattern: TGocciaDestructuringPattern;
  const ACheck: TBindingNameCheck);
var
  I: Integer;
begin
  if not Assigned(APattern) then
    Exit;
  if APattern is TGocciaIdentifierDestructuringPattern then
    ACheck(TGocciaIdentifierDestructuringPattern(APattern).Name,
      APattern.Line, APattern.Column)
  else if APattern is TGocciaAssignmentDestructuringPattern then
    CheckPatternBindingNames(
      TGocciaAssignmentDestructuringPattern(APattern).Left, ACheck)
  else if APattern is TGocciaRestDestructuringPattern then
    CheckPatternBindingNames(
      TGocciaRestDestructuringPattern(APattern).Argument, ACheck)
  else if APattern is TGocciaArrayDestructuringPattern then
    for I := 0 to TGocciaArrayDestructuringPattern(APattern).Elements.Count - 1 do
      CheckPatternBindingNames(
        TGocciaArrayDestructuringPattern(APattern).Elements[I], ACheck)
  else if APattern is TGocciaObjectDestructuringPattern then
    for I := 0 to TGocciaObjectDestructuringPattern(APattern).Properties.Count - 1 do
      CheckPatternBindingNames(
        TGocciaObjectDestructuringPattern(APattern).Properties[I].Pattern,
        ACheck);
end;

procedure TGocciaParser.ValidateIdentifierBinding(const AToken: TGocciaToken);
begin
  ValidateAwaitIdentifier(AToken);
  if FEarlyErrorsChecked then
    Exit;
  // debugger is a reserved word (ES2026 12.7.2), however it is written
  if AToken.Lexeme = KEYWORD_DEBUGGER then
    raise TGocciaSyntaxError.Create('Unexpected reserved word "debugger"', AToken.StartLine, AToken.Column, FFileName,
      FSourceLines);
  if AToken.ContainsEscape and IsReservedKeywordName(AToken.Lexeme) then
    raise TGocciaSyntaxError.Create(
      'Keyword must not contain escaped characters',
      AToken.StartLine, AToken.Column, FFileName, FSourceLines);
  if (not EffectiveNonStrictModeEnabled) and
     IsStrictModeReservedKeyword(AToken.Lexeme) then
    RaiseReservedWordError(AToken, 'Strict mode code must not bind reserved word ''',
      '''');
  if not EffectiveNonStrictModeEnabled then
    RejectEvalOrArgumentsBinding(AToken.Lexeme, AToken.StartLine, AToken.Column);
end;

// An import specifier without `as` (`import { x }`, `import { type x }`): its name is also its ImportedBinding, a
// BindingIdentifier (ES2026 §16.2.2), so a reserved word such as `default` must be renamed with `as`, as TypeScript
// requires of a type-only one too.
procedure TGocciaParser.ValidateShorthandImportBinding(const AToken: TGocciaToken);
begin
  if not IsIdentifierBindingToken(AToken.TokenType) then
    RaiseReservedWordError(AToken, '''', ''' is a reserved word and cannot be an import binding',
      SSuggestImportReservedWordAs);
  ValidateIdentifierBinding(AToken);
  ValidateImportBinding(AToken);
end;

// A type-only import specifier (`import { type eval }`, `import { type T as arguments }`) is erased and binds no
// variable, so the rule against binding `eval` or `arguments` does not reach it, and TypeScript accepts both names
// there. The binding checks say nothing else about these two names, so such a specifier skips them.
function TGocciaParser.IsErasedEvalOrArgumentsSpecifier(const AIsTypeOnly: Boolean;
  const AToken: TGocciaToken): Boolean;
begin
  Result := AIsTypeOnly and IsIdentifierBindingToken(AToken.TokenType) and
    ((AToken.Lexeme = IDENTIFIER_EVAL) or (AToken.Lexeme = IDENTIFIER_ARGUMENTS));
end;

// An ImportedBinding is a BindingIdentifier in module code, which is strict: beyond what ValidateIdentifierBinding
// refuses for every binding, `yield` is an early error there (ES2026 §13.1.1), as tsc reports it (TS1214). So is
// `let` written with an escape, `l\u0065t`, whose StringValue is "let" (§13.1.2), with the message the other strict
// mode reserved words get here, a type-only specifier's included, as tsc 5.9.3 reports it (TS1214) (#3086).
procedure TGocciaParser.ValidateImportBinding(const AToken: TGocciaToken);
begin
  if FEarlyErrorsChecked then
    Exit;
  if (not EffectiveNonStrictModeEnabled) and (AToken.Lexeme = KEYWORD_YIELD) then
    RaiseReservedWordError(AToken, 'Strict mode code must not bind reserved word ''', '''');
  // No strictness test, as for eval and arguments below.
  if AToken.Lexeme = KEYWORD_LET then
    RaiseReservedWordError(AToken, 'Strict mode code must not bind reserved word ''', '''');
  // No strictness test: to ECMAScript an import declaration is module code, which
  // is always strict, so the name is checked even where this build accepts an
  // import in a non-strict script (docs/language.md)
  RejectEvalOrArgumentsBinding(AToken.Lexeme, AToken.StartLine, AToken.Column);
end;

function TGocciaParser.ConsumeImportBinding(const AMessage, ASuggestion: string): TGocciaToken;
begin
  Result := ConsumeIdentifierBinding(AMessage, ASuggestion);
  ValidateImportBinding(Result);
end;

procedure TGocciaParser.RaiseReservedWordError(const AToken: TGocciaToken;
  const APrefix, ASuffix: string; const ASuggestion: string);
begin
  raise TGocciaSyntaxError.Create(APrefix + AToken.Lexeme + ASuffix,
    AToken.StartLine, AToken.Column, FFileName, FSourceLines, ASuggestion);
end;

function TGocciaParser.ConvertFractionLiteral(const ADigits: string): Double;
begin
  Result := ConvertNumberLiteral('.' + ADigits);
end;

function TGocciaParser.ConsumeIdentifierBinding(
  const AMessage: string): TGocciaToken;
begin
  if not IsIdentifierBindingToken(AskedTokenType) then
    RaiseSyntaxErrorAtCursor(AMessage, '');
  Result := Advance;
  ValidateIdentifierBinding(Result);
end;

function TGocciaParser.ConsumeIdentifierBinding(const AMessage,
  ASuggestion: string): TGocciaToken;
begin
  if not IsIdentifierBindingToken(AskedTokenType) then
    RaiseSyntaxErrorAtCursor(AMessage, ASuggestion);
  Result := Advance;
  ValidateIdentifierBinding(Result);
end;

// ES2026 §11.2.2: all parts of a ClassDeclaration or ClassExpression are strict mode code.
function TGocciaParser.ConsumeClassBindingName(const AMessage,
  ASuggestion: string): TGocciaToken;
var
  SavedStrictModeActive: Boolean;
  SavedStrictModeSourceActive: Boolean;
begin
  SavedStrictModeActive := FStrictModeActive;
  SavedStrictModeSourceActive := FStrictModeSourceActive;
  FStrictModeActive := True;
  FStrictModeSourceActive := True;
  try
    Result := ConsumeIdentifierBinding(AMessage, ASuggestion);
  finally
    FStrictModeActive := SavedStrictModeActive;
    FStrictModeSourceActive := SavedStrictModeSourceActive;
  end;
end;

function TGocciaParser.IsWebCompatCallTarget(const AExpr: TGocciaExpression): Boolean;
begin
  Result := EffectiveNonStrictModeEnabled and (AExpr is TGocciaCallExpression) and
    not IsInOptionalChain(AExpr);
end;

function TGocciaParser.ConsumeVarBindingName(const AMessage,
  ASuggestion: string): TGocciaToken;
begin
  if Check(gttLet) and EffectiveNonStrictModeEnabled then
    Exit(Advance);
  Result := ConsumeIdentifierBinding(AMessage, ASuggestion);
end;

// The name of a var binding in a loop's head, which strict code may not name
// `let` through an escape (RejectStrictLetBinding).
function TGocciaParser.ConsumeLoopVarBindingName(const AMessage,
  ASuggestion: string): TGocciaToken;
begin
  Result := ConsumeVarBindingName(AMessage, ASuggestion);
  RejectStrictLetBinding(Result.Lexeme, Result.StartLine, Result.Column);
end;

// The name of a let, const, using or await using binding, or of a let, const or as binding in a match pattern.
function TGocciaParser.ConsumeLexicalBindingName(const AMessage,
  ASuggestion: string): TGocciaToken;
begin
  Result := ConsumeIdentifierBinding(AMessage, ASuggestion);
  RejectLetAsLexicalBinding(Result.Lexeme, Result.StartLine, Result.Column);
end;

function TGocciaParser.Expression: TGocciaExpression;
var
  Expressions: TObjectList<TGocciaExpression>;
  Line, Column: Integer;
begin
  Result := Assignment;
  if not MatchWithLexicalGoal(gttComma, glgInputElementDiv) then
    Exit;

  Line := Result.Line;
  Column := Result.Column;
  Expressions := TObjectList<TGocciaExpression>.Create(True);
  try
    Expressions.Add(Result);
    repeat
      Expressions.Add(Assignment);
    until not MatchWithLexicalGoal(gttComma, glgInputElementDiv);
    Result := TGocciaSequenceExpression.Create(Expressions, SourceSpanAtPosition(Line, Column));
  except
    Expressions.Free;
    raise;
  end;
end;

function TGocciaParser.ExpressionNoIn: TGocciaExpression;
var
  SavedAllowInExpression: Boolean;
begin
  SavedAllowInExpression := FAllowInExpression;
  FAllowInExpression := False;
  try
    Result := Expression;
  finally
    FAllowInExpression := SavedAllowInExpression;
  end;
end;

function TGocciaParser.ExpressionAllowIn: TGocciaExpression;
var
  SavedAllowInExpression: Boolean;
begin
  SavedAllowInExpression := FAllowInExpression;
  FAllowInExpression := True;
  try
    Result := Expression;
  finally
    FAllowInExpression := SavedAllowInExpression;
  end;
end;

function TGocciaParser.AssignmentNoIn: TGocciaExpression;
var
  SavedAllowInExpression: Boolean;
begin
  SavedAllowInExpression := FAllowInExpression;
  FAllowInExpression := False;
  try
    Result := Assignment;
  finally
    FAllowInExpression := SavedAllowInExpression;
  end;
end;

function TGocciaParser.AssignmentAllowIn: TGocciaExpression;
var
  SavedAllowInExpression: Boolean;
begin
  SavedAllowInExpression := FAllowInExpression;
  FAllowInExpression := True;
  try
    Result := Assignment;
  finally
    FAllowInExpression := SavedAllowInExpression;
  end;
end;

function TGocciaParser.Conditional: TGocciaExpression;
var
  Condition, Consequent, Alternate: TGocciaExpression;
  NumberToken, QuestionToken: TGocciaToken;
  Line, Column: Integer;
  MatchedQuestion: Boolean;
  SavedAllowInExpression: Boolean;
  SavedConsequentDepth: Integer;
begin
  Result := LogicalOr;

  MatchedQuestion := MatchWithLexicalGoal(gttQuestion, glgInputElementDiv);
  if MatchedQuestion or
     (Check(gttOptionalChaining) and CheckNext(gttNumber)) then
  begin
    if MatchedQuestion then
    begin
      Line := Previous.StartLine;
      Column := Previous.Column;
      Condition := Result;
      // ConditionalExpression : ShortCircuitExpression ? AssignmentExpression[+In]
      //   : AssignmentExpression. The ':' belongs to this conditional, so inside
      // the consequent a `(x) : T =>` head is only a return-typed arrow when its
      // body is followed by that ':' (FConditionalConsequentDepth).
      SavedAllowInExpression := FAllowInExpression;
      SavedConsequentDepth := FConditionalConsequentDepth;
      FAllowInExpression := True;
      FConditionalConsequentDepth := SavedConsequentDepth + 1;
      try
        Consequent := AssignmentInheritingConsequentDepth;
      finally
        FConditionalConsequentDepth := SavedConsequentDepth;
        FAllowInExpression := SavedAllowInExpression;
      end;
    end
    else
    begin
      // OptionalChainingPunctuator is ?. only when the lookahead is not a
      // DecimalDigit. If the lexer already formed ?. before a decimal literal,
      // recover the intended ternary tokenization: ? .DecimalDigits.
      QuestionToken := Advance;
      Line := QuestionToken.StartLine;
      Column := QuestionToken.Column;
      NumberToken := Advance;
      Condition := Result;
      Consequent := TGocciaLiteralExpression.CreateNumber(
        ConvertFractionLiteral(NumberToken.Lexeme), NumberToken.Span);
    end;
    Consume(gttColon, 'Expected ":" in conditional expression',
      SSuggestTernaryColon);
    // ECMAScript spec: AssignmentExpression, which still closes whatever
    // consequents enclose this conditional.
    Alternate := AssignmentInheritingConsequentDepth;
    Result := TGocciaConditionalExpression.Create(Condition, Consequent,
      Alternate, SourceSpanAtPosition(Line, Column));
  end;
end;

function TGocciaParser.CheckContextualKeyword(const AKeyword: string): Boolean;
begin
  // a word is asked for (AsksAsOperator)
  if SlashGivenBack then
    Exit(False);
  Result := CheckContextualKeywordWithLexicalGoal(AKeyword,
    DefaultLexicalGoal);
end;

function TGocciaParser.CheckContextualKeywordWithLexicalGoal(
  const AKeyword: string;
  const ALexicalGoal: TGocciaLexicalGoal): Boolean;
begin
  Result := CheckUnescapedIdentifierKeywordWithLexicalGoal(AKeyword,
    ALexicalGoal);
  if (not Result) and (AKeyword = KEYWORD_AS) then
    Result := CheckWithLexicalGoal(gttAs, ALexicalGoal);
end;

function TGocciaParser.MatchContextualKeyword(const AKeyword: string): Boolean;
begin
  // a word is asked for (AsksAsOperator)
  if SlashGivenBack then
    Exit(False);
  Result := MatchContextualKeywordWithLexicalGoal(AKeyword,
    DefaultLexicalGoal);
end;

function TGocciaParser.MatchContextualKeywordWithLexicalGoal(
  const AKeyword: string;
  const ALexicalGoal: TGocciaLexicalGoal): Boolean;
begin
  Result := CheckContextualKeywordWithLexicalGoal(AKeyword, ALexicalGoal);
  if Result then
    Advance;
end;

function TGocciaParser.LogicalOr: TGocciaExpression;
var
  Op: TGocciaToken;
  Right: TGocciaExpression;
begin
  Result := NullishCoalescing;
  while PeekWithLexicalGoal(glgInputElementDiv).TokenType = gttOr do
  begin
    Op := Advance;
    Right := NullishCoalescing;
    if ((Result is TGocciaBinaryExpression) and
        (TGocciaBinaryExpression(Result).Operator = gttNullishCoalescing) and
        not Result.Parenthesized) or
       ((Right is TGocciaBinaryExpression) and
        (TGocciaBinaryExpression(Right).Operator = gttNullishCoalescing) and
        not Right.Parenthesized) then
      raise TGocciaSyntaxError.Create(
        'Nullish coalescing cannot be mixed with logical OR without parentheses',
        Op.StartLine, Op.Column, FFileName, FSourceLines);
    Result := MakeBinary(Result, Op.TokenType, Right,
      Op.Span);
    CountChainLink;
  end;
end;

function TGocciaParser.NullishCoalescing: TGocciaExpression;
var
  Op: TGocciaToken;
  Right: TGocciaExpression;
begin
  Result := LogicalAnd;
  while PeekWithLexicalGoal(glgInputElementDiv).TokenType = gttNullishCoalescing do
  begin
    Op := Advance;
    Right := LogicalAnd;
    if ((Result is TGocciaBinaryExpression) and
        (TGocciaBinaryExpression(Result).Operator = gttAnd) and
        not Result.Parenthesized) or
       ((Right is TGocciaBinaryExpression) and
        (TGocciaBinaryExpression(Right).Operator = gttAnd) and
        not Right.Parenthesized) then
      raise TGocciaSyntaxError.Create(
        'Nullish coalescing cannot be mixed with logical AND without parentheses',
        Op.StartLine, Op.Column, FFileName, FSourceLines);
    Result := MakeBinary(Result, Op.TokenType, Right,
      Op.Span);
    CountChainLink;
  end;
end;

function TGocciaParser.LogicalAnd: TGocciaExpression;
var
  Op: TGocciaToken;
begin
  Result := BitwiseOr;
  while PeekWithLexicalGoal(glgInputElementDiv).TokenType = gttAnd do
  begin
    Op := Advance;
    Result := MakeBinary(Result, Op.TokenType,
      BitwiseOr, Op.Span);
    CountChainLink;
  end;
end;

function TGocciaParser.Equality: TGocciaExpression;
var
  DiscardedLeft: TGocciaExpression;
  Op: TGocciaToken;
  Right: TGocciaExpression;
begin
  Result := Comparison;
  while PeekWithLexicalGoal(glgInputElementDiv).TokenType in [gttEqual, gttNotEqual, gttLooseEqual, gttLooseNotEqual] do
  begin
    Op := Advance;
    Right := Comparison;
    if Op.TokenType in [gttLooseEqual, gttLooseNotEqual] then
    begin
      if FLooseEqualityEnabled then
        Result := MakeBinary(
          Result, Op.TokenType, Right, Op.Span)
      else
      begin
        DiscardedLeft := Result;
        try
          if Op.TokenType = gttLooseEqual then
            AddUnsupportedFeatureWarning('''=='' (loose equality) is not supported in GocciaScript',
              'Use ''==='' (strict equality), or enable --compat-loose-equality',
              Op.StartLine, Op.Column)
          else
            AddUnsupportedFeatureWarning('''!='' (loose inequality) is not supported in GocciaScript',
              'Use ''!=='' (strict inequality), or enable --compat-loose-equality',
              Op.StartLine, Op.Column);
          Result := TGocciaLiteralExpression.CreateUndefined(Op.Span);
        finally
          DiscardedLeft.Free;
          Right.Free;
        end;
      end;
    end
    else
      Result := MakeBinary(
        Result, Op.TokenType, Right, Op.Span);
    CountChainLink;
  end;
end;

// The relational loop without the rest: `#x in`, `is`, `as` and `satisfies`
// need string locals, which cost an exception frame on every call, so they
// sit in ComparisonSlow and ComparisonTail.
function TGocciaParser.Comparison: TGocciaExpression;
var
  Op, Next: TGocciaToken;
begin
  // ES2026 §13.10 RelationalExpression : PrivateIdentifier in ShiftExpression.
  // `#x in obj` is a relational expression itself, so it is the left operand
  // of whatever relational operator or assertion follows: `#x in obj < 2`.
  if Check(gttHash) and not Assigned(FSeededOperand) then
    Result := ComparisonSlow
  else
    Result := Shift;
  while (PeekWithLexicalGoal(glgInputElementDiv).TokenType in
         [gttGreater, gttGreaterEqual, gttLess, gttLessEqual, gttInstanceof,
          gttIn]) and
        (FAllowInExpression or
         (PeekWithLexicalGoal(glgInputElementDiv).TokenType <> gttIn)) do
  begin
    Op := Advance;
    Result := MakeBinary(Result, Op.TokenType, Shift,
      Op.Span);
    CountChainLink;
  end;
  Next := PeekWithLexicalGoal(glgInputElementDiv);
  if (Next.TokenType = gttAs) or ((Next.TokenType = gttIdentifier) and
     ((Next.Lexeme = KEYWORD_IS) or (Next.Lexeme = KEYWORD_AS) or
      (Next.Lexeme = KEYWORD_SATISFIES))) then
    Result := ComparisonTail(Result);
end;

// `#x in obj`: Comparison comes here at a '#'.
function TGocciaParser.ComparisonSlow: TGocciaExpression;
var
  PrivateToken: TGocciaToken;
  PrivateName: string;
  PrivateNameSpan: TGocciaSourceSpan;
begin
  if not FAllowInExpression then
    raise TGocciaSyntaxError.Create(
      'The ''in'' operator is not allowed in this for-loop initializer',
      CursorLine, CursorColumn, FFileName, FSourceLines);
  PrivateToken := Advance;
  PrivateName := Consume(gttIdentifier,
    'Expected private field name after "#"',
    SSuggestPrivateFieldMustFollow).Lexeme;
  RecordPrivateNameReference(PrivateName, Previous.StartLine, Previous.Column);
  PrivateNameSpan := PrivateToken.Span.Cover(Previous.Span);
  Consume(gttIn, 'Expected "in" after private field name',
    SSuggestExpressionExpected);
  // ES2026 §13.10 RelationalExpression : PrivateIdentifier in ShiftExpression
  Result := MakeBinary(
    TGocciaPrivateIdentifierExpression.Create(PrivateName, PrivateNameSpan),
    gttIn, Shift, PrivateToken.Span);
  CountChainLink;
end;

function TGocciaParser.ComparisonTail(const ALeft: TGocciaExpression): TGocciaExpression;
var
  Op: TGocciaToken;
  Pattern: TGocciaMatchPattern;

  // TC39 Pattern Matching §13.10 RelationalExpression :
  //   RelationalExpression [no LineTerminator here] `is` MatchPattern
  // A line that starts with `is` is a statement of its own, such as `is(1)`.
  procedure ParseIsExpressions;
  begin
    while CheckContextualKeywordWithLexicalGoal(KEYWORD_IS,
      glgInputElementDiv) and not HasLineTerminatorBeforePeek do
    begin
      Op := Advance;
      Pattern := ParseMatchPattern;
      Result := TGocciaIsExpression.Create(Result, Pattern, Op.Span);
      CountChainLink;
    end;
  end;

  { TypeScript gives `as` and `satisfies` the precedence of the relational
    operators and then goes on with the binary expression, the asserted value
    as its left operand: `v as number + 1` is `(v as number) + 1`, and
    `a + v as number * 2` is `((a + v) as number) * 2`. Each operator takes a
    right operand of its own level, as the loops of those levels do. The
    operators that bind looser than a relational one are left to Comparison's
    callers. }
  procedure ParseOperatorsAfterAssertion;
  var
    Right: TGocciaExpression;
  begin
    while True do
    begin
      case PeekWithLexicalGoal(glgInputElementDiv).TokenType of
        gttPower:
          begin
            // ES2026 §13.6: a unary expression is not the base of '**', and
            // the assertion around it is erased.
            if ((Result is TGocciaUnaryExpression) or
                (Result is TGocciaAwaitExpression)) and
               not Result.Parenthesized then
              raise TGocciaSyntaxError.Create(
                'Unary expressions must be parenthesized before exponentiation',
                Result.Line, Result.Column, FFileName, FSourceLines);
            Op := Advance;
            EnterNesting;
            Right := Exponentiation; // Right associative
            LeaveNesting;
          end;
        gttStar, gttSlash, gttPercent:
          begin
            Op := Advance;
            Right := Exponentiation;
          end;
        gttPlus, gttMinus:
          begin
            Op := Advance;
            Right := Multiplication;
          end;
        gttLeftShift, gttRightShift, gttUnsignedRightShift:
          begin
            Op := Advance;
            Right := Addition;
          end;
        gttGreater, gttGreaterEqual, gttLess, gttLessEqual, gttInstanceof:
          begin
            Op := Advance;
            Right := Shift;
          end;
        gttIn:
          begin
            if not FAllowInExpression then
              Exit;
            Op := Advance;
            Right := Shift;
          end;
      else
        Exit;
      end;
      Result := MakeBinary(Result, Op.TokenType, Right, Op.Span);
      CountChainLink;
    end;
  end;
begin
  Result := ALeft;
  ParseIsExpressions;

  while TryParseTypeAssertion(Result) do
  begin
    CountChainLink;
    ParseOperatorsAfterAssertion;
  end;

  ParseIsExpressions;
end;

function TGocciaParser.Addition: TGocciaExpression;
var
  Op: TGocciaToken;
begin
  Result := Multiplication;
  while PeekWithLexicalGoal(glgInputElementDiv).TokenType in [gttPlus, gttMinus] do
  begin
    Op := Advance;
    Result := MakeBinary(Result, Op.TokenType,
      Multiplication, Op.Span);
    CountChainLink;
  end;
end;

function TGocciaParser.Multiplication: TGocciaExpression;
var
  Op: TGocciaToken;
begin
  Result := Exponentiation;
  while PeekWithLexicalGoal(glgInputElementDiv).TokenType in [gttStar, gttSlash, gttPercent] do
  begin
    Op := Advance;
    Result := MakeBinary(Result, Op.TokenType,
      Exponentiation, Op.Span);
    CountChainLink;
  end;
end;

procedure TGocciaParser.RejectAssignmentOnlyOperand(
  const AOperand: TGocciaExpression);
begin
  // ES2026 §13.5 - §13.13 and §15.8: the operands of the unary and binary
  // operators and of `await` are UnaryExpression and narrower productions;
  // ArrowFunction and AsyncArrowFunction are AssignmentExpressions only. So is
  // YieldExpression, which never reaches this check: the unary parser rejects
  // `yield` where an operand starts.
  // (exact class: it has no subclasses, and a class walk per operand shows in parse time)
  if Assigned(AOperand) and not AOperand.Parenthesized and
     (AOperand.ClassType = TGocciaArrowFunctionExpression) then
    raise TGocciaSyntaxError.Create(
      'An arrow function or yield expression must be parenthesized to be an operand',
      AOperand.Line, AOperand.Column, FFileName, FSourceLines,
      SSuggestExpressionExpected);
end;

function TGocciaParser.MakeBinary(const ALeft: TGocciaExpression;
  const AOperator: TGocciaTokenType; const ARight: TGocciaExpression;
  const ASpan: TGocciaSourceSpan): TGocciaExpression;
begin
  RejectAssignmentOnlyOperand(ALeft);
  RejectAssignmentOnlyOperand(ARight);
  Result := TGocciaBinaryExpression.Create(ALeft, AOperator, ARight, ASpan);
end;

function TGocciaParser.Exponentiation: TGocciaExpression;
var
  Operator: TGocciaToken;
  Right: TGocciaExpression;
begin
  Result := Unary;

  if MatchWithLexicalGoal(gttPower, glgInputElementDiv) then
  begin
    Operator := Previous;
    if ((Result is TGocciaUnaryExpression) or
        (Result is TGocciaAwaitExpression)) and
       not Result.Parenthesized then
      raise TGocciaSyntaxError.Create(
        'Unary expressions must be parenthesized before exponentiation',
        Result.Line, Result.Column, FFileName, FSourceLines);
    EnterNesting;
    Right := Exponentiation; // Right associative
    LeaveNesting;
    Result := MakeBinary(Result, Operator.TokenType,
      Right, Operator.Span);
  end;
end;

// Most unary levels hold no operator: go straight to Call. UnarySlow has a
// string local (an `await #x` name), which costs an exception frame per call.
function TGocciaParser.Unary: TGocciaExpression;
var
  Token: TGocciaToken;
begin
  // The operand ForStatement read as a for head's target (FSeededOperand).
  if Assigned(FSeededOperand) then
  begin
    Result := FSeededOperand;
    FSeededOperand := nil;
    Exit;
  end;
  Token := Peek;
  case Token.TokenType of
    gttNot, gttMinus, gttPlus, gttTypeof, gttVoid, gttBitwiseNot, gttDelete,
    gttIncrement, gttDecrement:
      Exit(UnarySlow);
    gttIdentifier:
      if (Token.Lexeme = KEYWORD_AWAIT) or (Token.Lexeme = KEYWORD_YIELD) then
        Exit(UnarySlow);
  end;
  Result := Call;
end;

{ Whether type arguments that no call follows were erased from AExpr,
  `f<string>` (TypeScript's instantiation expression, CallTail). What is left
  is the value `f`, but it is no reference: TypeScript does not let it be
  assigned to or updated (TS2364, TS2357), and neither does this parser. }
function IsInstantiationExpression(const AExpr: TGocciaExpression): Boolean;
var
  I: Integer;
begin
  Result := False;
  if not Assigned(AExpr) then
    Exit;
  for I := 0 to AExpr.TypeAssertionCount - 1 do
    if AExpr.TypeAssertions[I].Kind = takInstantiation then
      Exit(True);
end;

function TGocciaParser.UnarySlow: TGocciaExpression;
var
  Operator: TGocciaToken;
  PrivateToken: TGocciaToken;
  PrivateName: string;
  Right: TGocciaExpression;
  IsAwaitOperand: Boolean;
begin
  // ES2026 §15.8.2: AwaitExpression is available only with +Await.
  // Detection tries the Module reading first; an explicit Script does not.
  if FDetectModuleGoal and not FScriptAwaitFallback and
     (FFunctionDepth = 0) and (FStaticBlockFunctionDepth < 0) and
     not FInClassFieldInitializer and
     CheckUnescapedIdentifierKeyword(KEYWORD_AWAIT) then
  begin
    try
      IsAwaitOperand := IsAwaitOperandStart;
    except
      on TGocciaLexerError do
      begin
        // The token after `await` is lexed under the regular-expression
        // goal; a lexer error from scanning `/` as a regular expression
        // (`await / 2;`, `await /= 2;`, an invalid flag in `await /x/zz;`)
        // may not occur in a Script, which reads the same text as division.
        // Mark top-level await ambiguous so that detection retries as a
        // Script (a lexer error that also fails there reports this one).
        FAmbiguousTopLevelAwait := True;
        raise;
      end;
    end;
    if IsAwaitOperand then
    begin
      FAmbiguousTopLevelAwait := True;
      if Assigned(FDeferredAwaitIdentifier) then
        raise TGocciaSyntaxError.Create('Module code must not use await as an identifier',
          FDeferredAwaitIdentifier.StartLine, FDeferredAwaitIdentifier.Column,
          FFileName, FSourceLines);
    end;
  end;
  if IsAwaitOperatorContext and
     CheckUnescapedIdentifierKeyword(KEYWORD_AWAIT) and
     IsAwaitOperandStart then
  begin
    RefuseAwaitInClassStaticBlock;
    if FFunctionDepth = 0 then
    begin
      FHasTopLevelAwait := True;
      FTopLevelAwaitExpression := True;
    end;
    Operator := Advance; // consume 'await'
    if Check(gttHash) then
    begin
      PrivateToken := Advance;
      PrivateName := Consume(gttIdentifier, 'Expected private field name after "#"',
        SSuggestPrivateFieldMustFollow).Lexeme;
      RecordPrivateNameReference(PrivateName, Previous.StartLine, Previous.Column);
      Right := TGocciaPrivateMemberExpression.Create(
        TGocciaThisExpression.Create(PrivateToken.Span),
        PrivateName, PrivateToken.Span.Cover(Previous.Span));
    end
    else
      Right := NestedUnary;
    RejectAssignmentOnlyOperand(Right);
    Result := TGocciaAwaitExpression.Create(Right, Operator.Span);
    Exit;
  end;
  if (FInAsyncFunction > 0) and
     CheckUnescapedIdentifierKeyword(KEYWORD_AWAIT) and
     not IsAwaitOperandStart then
    raise TGocciaSyntaxError.Create('Expected expression after "await"',
      CursorLine, CursorColumn, FFileName, FSourceLines,
      SSuggestExpressionExpected);
  RefuseAwaitExpressionWithoutAwaitContext;

  // ES2026 §13.5 - §13.13: YieldExpression is an AssignmentExpression and
  // cannot appear unparenthesized as a unary or binary operand.
  if (FInGeneratorFunction > 0) and CheckUnescapedIdentifierKeyword(KEYWORD_YIELD) then
    raise TGocciaSyntaxError.Create(
      'An arrow function or yield expression must be parenthesized to be an operand',
      CursorLine, CursorColumn, FFileName, FSourceLines,
      SSuggestExpressionExpected);

  case Peek.TokenType of
    gttNot, gttMinus, gttPlus, gttTypeof, gttVoid, gttBitwiseNot, gttDelete:
      begin
        Operator := Advance;
        Right := NestedUnary;
        RejectAssignmentOnlyOperand(Right);
        if (Operator.TokenType = gttDelete) and
           (Right is TGocciaIdentifierExpression) and
           not EffectiveNonStrictModeEnabled then
          raise TGocciaSyntaxError.Create(
            'Delete of an unqualified identifier in strict mode',
            Operator.StartLine, Operator.Column, FFileName, FSourceLines);
        Result := TGocciaUnaryExpression.Create(Operator.TokenType, Right,
          Operator.Span);
      end;
    gttIncrement, gttDecrement:
      begin
        // Prefix increment/decrement (++x, --x)
        Operator := Advance;
        Right := NestedUnary;

        // ES2026 B.3.9: ++f() calls, then throws a ReferenceError
        if IsWebCompatCallTarget(Right) then
          Exit(TGocciaCallAssignmentTargetExpression.Create(Right, Operator.Span));
        // Only allow on identifiers and member expressions
        if not ((Right is TGocciaIdentifierExpression) or
                (Right is TGocciaMemberExpression) or
                (Right is TGocciaPrivateMemberExpression)) or
           IsInstantiationExpression(Right) then
          raise TGocciaSyntaxError.Create('Invalid target for increment/decrement',
            Operator.StartLine, Operator.Column, FFileName, FSourceLines,
            SSuggestValidIncrementTarget);
        if Right is TGocciaIdentifierExpression then
          CheckStrictAssignmentName(TGocciaIdentifierExpression(Right).Name, Right.Line, Right.Column)
        else if IsInOptionalChain(Right) then
          raise TGocciaSyntaxError.Create('Invalid target for increment/decrement',
            Operator.StartLine, Operator.Column, FFileName, FSourceLines,
            SSuggestValidIncrementTarget);

        Result := TGocciaIncrementExpression.Create(Right, Operator.TokenType, True,
          Operator.Span);
      end
  else
    Result := Call;
  end;
end;

function ExpressionIsOptionalChain(
  const AExpr: TGocciaExpression): Boolean; forward;

{ A dotted member is located at its property name, where V8 reports a failed
  read (`obj.x` at `x`); a computed or private member stays at its `[` or `.`. }
function TGocciaParser.ParseMemberAccessSegment(
  const AReceiver: TGocciaExpression;
  const AAllowOptionalCall: Boolean): TGocciaExpression;
var
  Arguments: TObjectList<TGocciaExpression>;
  Argument: TGocciaExpression;
  PropertyName: string;
  Token, SegmentToken, OpenParen: TGocciaToken;
  SpreadSpan: TGocciaSourceSpan;
  IsOptionalChain: Boolean;
  CurrentType: TGocciaTokenType;
begin
  CurrentType := PeekWithLexicalGoal(glgInputElementDiv).TokenType;
  SegmentToken := Advance;
  Token := SegmentToken;
  IsOptionalChain := CurrentType = gttOptionalChaining;

  if IsOptionalChain and (AReceiver is TGocciaSuperExpression) then
    raise TGocciaSyntaxError.Create(
      'Optional chaining is not allowed directly on super',
      SegmentToken.StartLine, SegmentToken.Column, FFileName, FSourceLines);

  case CurrentType of
    gttDot, gttOptionalChaining:
      begin
        if Check(gttHash) then
        begin
          Advance;
          Token := Consume(gttIdentifier, 'Expected private field name after "#"',
            SSuggestPrivateFieldMustFollow);
          PropertyName := Token.Lexeme;
          RecordPrivateNameReference(PropertyName, Token.StartLine, Token.Column);
          Result := TGocciaPrivateMemberExpression.Create(
            AReceiver, PropertyName, SourceSpanFromToken(SegmentToken),
            IsOptionalChain);
        end
        else if Check(gttLeftBracket) and IsOptionalChain then
        begin
          Advance;
          Argument := ExpressionAllowIn;
          Consume(gttRightBracket, 'Expected "]" after computed member expression',
            SSuggestCloseBracketComputedProperty);
          Result := TGocciaMemberExpression.Create(AReceiver, Argument,
            SourceSpanFromToken(SegmentToken), True);
        end
        else if Check(gttLeftParen) and IsOptionalChain and AAllowOptionalCall then
        begin
          { An optional call follows `?.`, never a name, so it is located at
            its `(`, as V8 locates it. }
          OpenParen := Advance;
          Arguments := TObjectList<TGocciaExpression>.Create(True);
          try
            if not Check(gttRightParen) then
            begin
              repeat
                if Match(gttSpread) then
                begin
                  // Read before the argument is parsed: a call's arguments
                  // have no fixed evaluation order (see ArrayLiteral).
                  SpreadSpan := Previous.Span;
                  Argument := TGocciaSpreadExpression.Create(AssignmentAllowIn,
                    SpreadSpan);
                end
                else
                  Argument := AssignmentAllowIn;
                Arguments.Add(Argument);
              until not MatchWithLexicalGoal(gttComma, glgInputElementDiv) or Check(gttRightParen);
            end;
            Consume(gttRightParen, 'Expected ")" after arguments',
              SSuggestCloseParenArguments);
            Result := TGocciaCallExpression.Create(AReceiver, Arguments,
              SourceSpanFromToken(OpenParen), True);
          except
            Arguments.Free;
            raise;
          end;
        end
        else
        begin
          if IsIdentifierNameToken(AskedTokenType) then
          begin
            Token := Advance;
            PropertyName := Token.Lexeme;
          end
          else
            RaiseSyntaxErrorAtCursor('Expected property name after "."',
              SSuggestPropertyNameIdentifier);

          Result := TGocciaMemberExpression.Create(AReceiver, PropertyName,
            False, SourceSpanFromToken(Token), IsOptionalChain);
        end;
      end;
    gttLeftBracket:
      begin
        Argument := ExpressionAllowIn;
        Consume(gttRightBracket, 'Expected "]" after computed member expression',
          SSuggestCloseBracketComputedProperty);
        Result := TGocciaMemberExpression.Create(AReceiver, Argument,
          SourceSpanFromToken(SegmentToken));
      end;
  else
    raise TGocciaSyntaxError.Create('Expected member access',
      Token.StartLine, Token.Column, FFileName, FSourceLines);
  end;
end;

{ ECMA-262 does not say where a call is. A call is located where V8 locates
  it, so that a stack trace, an audit event and a PermissionDenied name the
  column V8 does: at the name the `(` follows when that name is an
  identifier — the callee `f` of `f()`, `super` of `super()`, or the property
  `b` of `a.b()` — and at the `(` otherwise. V8 keys this on the token, not on
  the callee: a reserved-word property (`p.catch()`), a private name
  (`this.#m()`), a parenthesized callee (`(f)()`) and type arguments
  (`f<T>()`) all put the call at its `(`. }
function TGocciaParser.CallPositionToken(const ACallee: TGocciaExpression;
  const ACalleeEnd, AOpenParen: TGocciaToken): TGocciaToken;
begin
  Result := AOpenParen;
  if ACallee is TGocciaPrivateMemberExpression then
    Exit;
  case ACalleeEnd.TokenType of
    gttIdentifier, gttLet, gttStatic, gttFrom, gttAs, gttSuper:
      Result := ACalleeEnd;
  end;
end;

// Most primaries have no postfix part. The loop's locals are managed (type
// argument arrays), which gives a function an implicit exception frame and
// initialization on entry, so that loop sits in CallTail and only runs
// when a postfix token follows.
function TGocciaParser.Call: TGocciaExpression;
begin
  Result := Primary;
  // ES2026 §15.3: an ArrowFunction is an AssignmentExpression, never a
  // MemberExpression, so a block-bodied one takes no call or member suffix:
  // `() => {}` then `[` or `(` on the next line ends the statement by ASI
  if (Result is TGocciaArrowFunctionExpression) and
     (Previous.TokenType = gttRightBrace) then
    Exit;
  case PeekWithLexicalGoal(glgInputElementDiv).TokenType of
    gttLeftParen, gttDot, gttOptionalChaining, gttLeftBracket,
    gttNot, gttIncrement, gttDecrement, gttTemplate, gttTemplateHead, gttLess:
      Result := CallTail(Result);
  end;
end;

function TGocciaParser.CallTail(const ACallee: TGocciaExpression): TGocciaExpression;
var
  Arguments: TObjectList<TGocciaExpression>;
  Arg: TGocciaExpression;
  { Call-site type arguments, read in the iteration before the one that
    builds their call. }
  PendingTypeArguments, TypeArguments: TGocciaTypeRangeArray;
  Token: TGocciaToken;
  SpreadSpan: TGocciaSourceSpan;
  Line, Column, ListStart: Integer;
  CurrentType: TGocciaTokenType;
  Instantiation: Boolean;
begin
  Result := ACallee;

  while True do
  begin
    CurrentType := PeekWithLexicalGoal(glgInputElementDiv).TokenType;
    case CurrentType of
      gttLeftParen:
        begin
          { Taken before the arguments, which may hold calls of their own. }
          TypeArguments := PendingTypeArguments;
          PendingTypeArguments := nil;
          { The token before the `(`, read before Advance consumes the `(`:
            Pascal does not fix the order a call's arguments are evaluated. }
          Token := Previous;
          Token := CallPositionToken(Result, Token, Advance);
          Arguments := TObjectList<TGocciaExpression>.Create(True);
          try
            if not Check(gttRightParen) then
            begin
              repeat
                if Match(gttSpread) then
                begin
                  // Read before the argument is parsed: a call's arguments
                  // have no fixed evaluation order (see ArrayLiteral).
                  SpreadSpan := Previous.Span;
                  Arg := TGocciaSpreadExpression.Create(AssignmentAllowIn,
                    SpreadSpan);
                end
                else
                  Arg := AssignmentAllowIn;
                Arguments.Add(Arg);
              until not MatchWithLexicalGoal(gttComma, glgInputElementDiv) or Check(gttRightParen);
            end;

            Consume(gttRightParen, 'Expected ")" after arguments',
              SSuggestCloseParenArguments);
            Result := TGocciaCallExpression.Create(Result, Arguments,
              SourceSpanFromToken(Token));
            Result.AddTypeRanges(TypeArguments);
            NoteDirectEvalCandidate(TGocciaCallExpression(Result));
          except
            Arguments.Free;
            raise;
          end;
          CountChainLink;
        end;
      gttDot, gttOptionalChaining, gttLeftBracket:
        begin
          // A private name is a member only after one of the first two (ES2026
          // §13.3): a `#` right after an operand is no part of its chain, so
          // under ASI the private member on the line after a field's
          // initializer starts a member of the class.
          // A link counts once its operands are parsed: an argument or a
          // computed key is a sibling of the callee, not nested in its chain.
          Result := ParseMemberAccessSegment(Result, True);
          CountChainLink;
        end;
      gttNot:
        begin
          // TypeScript non-null assertion (postfix '!'): `a.b!.c`, `f()!.x`,
          // `arr[0]!.y`, `a?.b!.c`, `x!++`. Types-as-comments, so it is erased
          // — Result is left untouched and the chain continues, which keeps
          // optional-chain short-circuiting and assignment targets intact.
          //
          // Restricted production: no LineTerminator before the '!', matching
          // TypeScript. Without this, `const a = b` / newline / `!fn()` under
          // ASI would absorb the next statement's leading '!'.
          //
          // '!=' and '!==' lex as single tokens (gttLooseNotEqual /
          // gttNotEqual), so a comparison never reaches this branch.
          if HasLineTerminatorBeforePeek then
            Break;

          Token := Advance;
          RecordTypeAssertion(Result, takNonNull, Token.Span.StartOffset,
            Token.Span.EndOffset);
          CountChainLink;
        end;
      gttIncrement, gttDecrement:
        begin
          if HasLineTerminatorBeforePeek then
            Break;

          // Postfix increment/decrement (x++, x--)
          // ES2026 §13.4 restricted production: no LineTerminator between the
          // LeftHandSideExpression and the ++/--.  If a newline precedes the
          // operator, do not consume it here — it becomes a prefix operator on
          // the next statement (with ASI inserting a semicolon, or with an
          // explicit semicolon required otherwise).
          Token := Advance;
          Line := Token.StartLine;
          Column := Token.Column;

          // ES2026 B.3.9: f()++ calls, then throws a ReferenceError
          if IsWebCompatCallTarget(Result) then
            Result := TGocciaCallAssignmentTargetExpression.Create(Result, Token.Span)
          else
          begin
            // Only allow on identifiers and member expressions
            if not ((Result is TGocciaIdentifierExpression) or
                    (Result is TGocciaMemberExpression) or
                    (Result is TGocciaPrivateMemberExpression)) or
               IsInstantiationExpression(Result) then
              raise TGocciaSyntaxError.Create('Invalid target for increment/decrement',
                Line, Column, FFileName, FSourceLines,
                SSuggestValidIncrementTarget);
            if Result is TGocciaIdentifierExpression then
              CheckStrictAssignmentName(TGocciaIdentifierExpression(Result).Name, Result.Line, Result.Column)
            else if IsInOptionalChain(Result) then
              raise TGocciaSyntaxError.Create('Invalid target for increment/decrement',
                Line, Column, FFileName, FSourceLines,
                SSuggestValidIncrementTarget);

            Result := TGocciaIncrementExpression.Create(Result, Token.TokenType, False,
              SourceSpanAtPosition(Line, Column));
          end;
        end;
      gttTemplate, gttTemplateHead:
        begin
          // ES2026 §13.3.11 Tagged Templates: tag`...`
          if ExpressionIsOptionalChain(Result) then
            raise TGocciaSyntaxError.Create(
              'Optional chains cannot be used as unparenthesized template tags',
              CursorLine, CursorColumn, FFileName, FSourceLines);
          TypeArguments := PendingTypeArguments;
          PendingTypeArguments := nil;
          Token := Advance;
          Result := ParseTaggedTemplate(Result, Token);
          Result.AddTypeRanges(TypeArguments);
          CountChainLink;
        end;
      gttLess:
        begin
          // Call-site type arguments — `fn<T>(x)`, erased like every other type
          // annotation. Anything the probe declines is left for the relational
          // operator, so the loop must end rather than consume the '<'.
          // After `new X` with no argument list, any type arguments before a
          // template were already probed inside `new`'s callee (`PrimarySlow`);
          // if `new` declined them, `CallTail` must not take a template here
          // and reorder them to `(new X)<T>`x``, so only a call's '(' follows.
          // A list that no call follows, `f<string>;`, is erased from the
          // value it applies to and recorded on it, as an assertion is: the
          // value goes on as the chain's link (TypeScript's instantiation
          // expression), and it is no assignment target
          // (IsInstantiationExpression).
          ListStart := Peek.Span.StartOffset;
          if not TryCollectCallExpressionTypeArguments(PendingTypeArguments,
            Instantiation,
            (Result is TGocciaNewExpression) and (FBareNewEnd = FCurrent)) then
            Break;
          if Instantiation then
          begin
            RecordTypeAssertion(Result, takInstantiation, ListStart,
              Previous.Span.EndOffset, PendingTypeArguments);
            PendingTypeArguments := nil;
          end;
        end;
    else
      Break;
    end;
  end;
end;

// Validate that all characters in a string are hexadecimal digits.
function IsValidHexString(const AValue: string): Boolean;
var
  I: Integer;
begin
  if Length(AValue) = 0 then
    Exit(False);
  for I := 1 to Length(AValue) do
    if not CharInSet(AValue[I], ['0'..'9', 'a'..'f', 'A'..'F']) then
      Exit(False);
  Result := True;
end;

// Whether the string literal ASource[AFirst..ALast], its quotes included,
// holds an escape strict code refuses: a LegacyOctalEscapeSequence (`\1`,
// `\07`, `\0` before a digit) or a NonOctalDecimalEscapeSequence (`\8`, `\9`).
function StringLiteralSourceHasStrictForbiddenEscape(const ASource: string;
  const AFirst, ALast: Integer): Boolean;
var
  I: Integer;
begin
  if (AFirst < 1) or (ALast > Length(ASource)) then
    Exit(False);
  I := AFirst + 1; // Skip opening quote.
  while I < ALast do
  begin
    if ASource[I] <> '\' then
    begin
      Inc(I);
      Continue;
    end;

    Inc(I);
    if I >= ALast then
      Exit(False);

    case ASource[I] of
      #10:
        Inc(I);
      #13:
        begin
          Inc(I);
          if (I < ALast) and (ASource[I] = #10) then
            Inc(I);
        end;
      '0':
        begin
          if (I < ALast) and
             CharInSet(ASource[I + 1], ['0'..'9']) then
            Exit(True);
          Inc(I);
        end;
      '1'..'9':
        Exit(True);
    else
      Inc(I);
    end;
  end;

  Result := False;
end;

function TryExtractRegexTokenParts(const ALexeme: string; out APattern,
  AFlags: string): Boolean;
const
  REGEX_SEPARATOR = #0;
var
  PatternLength: Integer;
  PatternStart: Integer;
  SeparatorPos: Integer;
begin
  Result := False;
  SeparatorPos := Pos(REGEX_SEPARATOR, ALexeme);
  if SeparatorPos <= 0 then
    Exit;

  if not TryStrToInt(Copy(ALexeme, 1, SeparatorPos - 1), PatternLength) then
  begin
    APattern := Copy(ALexeme, 1, SeparatorPos - 1);
    AFlags := Copy(ALexeme, SeparatorPos + 1, MaxInt);
    Exit(True);
  end;

  if (PatternLength < 0) or
     (SeparatorPos + PatternLength > Length(ALexeme)) then
    Exit;

  PatternStart := SeparatorPos + 1;
  APattern := Copy(ALexeme, PatternStart, PatternLength);
  AFlags := Copy(ALexeme, PatternStart + PatternLength, MaxInt);
  Result := True;
end;

procedure AppendTemplateString(var AStrings: TGocciaTemplateStrings;
  const AValue: string);
var
  Count: Integer;
begin
  Count := Length(AStrings);
  SetLength(AStrings, Count + 1);
  AStrings[Count] := AValue;
end;

procedure AppendTemplateCookedValid(var AValues: TGocciaTemplateCookedValid;
  const AValue: Boolean);
var
  Count: Integer;
begin
  Count := Length(AValues);
  SetLength(AValues, Count + 1);
  AValues[Count] := AValue;
end;

procedure AppendTemplateSegment(const AToken: TGocciaToken;
  const ATagged: Boolean; const AFileName: string; const ASourceLines: TGocciaSourceLinesFunc;
  var ACookedStrings, ARawStrings: TGocciaTemplateStrings;
  var ACookedValid: TGocciaTemplateCookedValid);
var
  Cooked, Raw: string;
  CookedIsValid: Boolean;
begin
  Cooked := AToken.TemplateValue.Cooked;
  Raw := AToken.TemplateValue.Raw;
  CookedIsValid := AToken.TemplateValue.CookedValid;
  if (not ATagged) and not CookedIsValid then
    raise TGocciaSyntaxError.Create('Invalid escape sequence in template literal',
      AToken.StartLine, AToken.Column, AFileName, ASourceLines(), '');

  AppendTemplateString(ACookedStrings, Cooked);
  AppendTemplateString(ARawStrings, Raw);
  AppendTemplateCookedValid(ACookedValid, CookedIsValid);
end;

function TGocciaParser.ConsumeTemplateContinuation: TGocciaToken;
begin
  Result := AdvanceWithLexicalGoal(glgInputElementTemplateTail);
  if not (Result.TokenType in [gttTemplateMiddle, gttTemplateTail]) then
    raise TGocciaSyntaxError.Create('Expected template continuation',
      Result.StartLine, Result.Column, FFileName, FSourceLines,
      SSuggestCloseTemplate);
end;

// ES2026 §13.3.11 Tagged Templates
// TC39 Template Literal Revision: malformed escapes produce undefined cooked
// values for tagged templates while preserving each raw segment.
function TGocciaParser.ParseTaggedTemplate(const ATag: TGocciaExpression;
  const ATemplateToken: TGocciaToken): TGocciaTaggedTemplateExpression;
var
  CookedStrings, RawStrings: TGocciaTemplateStrings;
  CookedValid: TGocciaTemplateCookedValid;
  Expressions: TObjectList<TGocciaExpression>;
  TemplateToken: TGocciaToken;
begin
  SetLength(CookedStrings, 0);
  SetLength(RawStrings, 0);
  SetLength(CookedValid, 0);
  Expressions := TObjectList<TGocciaExpression>.Create(True);
  TemplateToken := ATemplateToken;

  try
    repeat
      AppendTemplateSegment(TemplateToken, True, FFileName, GetSourceLinesLazily,
        CookedStrings, RawStrings, CookedValid);
      if TemplateToken.TokenType in [gttTemplate, gttTemplateTail] then
        Break;

      Expressions.Add(ExpressionAllowIn);
      Consume(gttRightBrace, 'Expected "}" after template expression',
        SSuggestCloseTemplate);
      TemplateToken := ConsumeTemplateContinuation;
    until False;
  except
    Expressions.Free;
    raise;
  end;

  // From the template's first character.
  Result := TGocciaTaggedTemplateExpression.Create(ATag, CookedStrings, RawStrings,
    CookedValid, Expressions, SourceSpanFromToken(ATemplateToken));
end;

// ES2026 §13.2.8 Template Literals
// TC39 Template Literal Revision: untagged templates with malformed escape
// sequences raise SyntaxError at parse time.
function TGocciaParser.ParseTemplateLiteral(const AToken: TGocciaToken): TGocciaExpression;
var
  CookedSegments, RawSegments: TGocciaTemplateStrings;
  CookedValid: TGocciaTemplateCookedValid;
  Parts: TObjectList<TGocciaExpression>;
  TemplateToken: TGocciaToken;
begin
  SetLength(CookedSegments, 0);
  SetLength(RawSegments, 0);
  SetLength(CookedValid, 0);
  AppendTemplateSegment(AToken, False, FFileName, GetSourceLinesLazily,
    CookedSegments, RawSegments, CookedValid);

  if AToken.TokenType = gttTemplate then
  begin
    Result := TGocciaTemplateLiteralExpression.Create(CookedSegments[0], AToken.Span);
    Exit;
  end;

  Parts := TObjectList<TGocciaExpression>.Create(True);
  TemplateToken := AToken;

  try
    while True do
    begin
      Parts.Add(TGocciaLiteralExpression.CreateString(
        CookedSegments[Length(CookedSegments) - 1], TemplateToken.Span));

      Parts.Add(ExpressionAllowIn);
      Consume(gttRightBrace, 'Expected "}" after template expression',
        SSuggestCloseTemplate);
      TemplateToken := ConsumeTemplateContinuation;

      AppendTemplateSegment(TemplateToken, False, FFileName, GetSourceLinesLazily,
        CookedSegments, RawSegments, CookedValid);
      if TemplateToken.TokenType = gttTemplateTail then
      begin
        Parts.Add(TGocciaLiteralExpression.CreateString(
          CookedSegments[Length(CookedSegments) - 1], TemplateToken.Span));
        Break;
      end;
    end;
  except
    Parts.Free;
    raise;
  end;

  { From the head to the tail, so the node's span is the whole template and
    not only its first segment. }
  Result := TGocciaTemplateWithInterpolationExpression.Create(Parts,
    AToken.Span.Cover(TemplateToken.Span));
end;

// ES2026 §13.3.10 ImportCall — import(specifier [, options] [,])
function TGocciaParser.ParseImportCallExpression(const AToken: TGocciaToken;
  const APhase: TGocciaImportCallPhase): TGocciaImportCallExpression;
var
  Specifier: TGocciaExpression;
  Options: TGocciaExpression;
begin
  Consume(gttLeftParen, 'Expected "(" after import call phase',
    SSuggestDynamicImportSyntax);
  Specifier := AssignmentAllowIn;
  Options := nil;

  if MatchWithLexicalGoal(gttComma, glgInputElementDiv) then
  begin
    if not Check(gttRightParen) then
    begin
      Options := AssignmentAllowIn;
      MatchWithLexicalGoal(gttComma, glgInputElementDiv);
    end;
  end;

  Consume(gttRightParen, 'Expected ")" after import() specifier',
    SSuggestDynamicImportSyntax);
  Result := TGocciaImportCallExpression.Create(Specifier, Options, APhase,
    SourceSpanFromToken(AToken));
end;

function ExpressionIsOptionalChain(
  const AExpr: TGocciaExpression): Boolean;
var
  CallExpr: TGocciaCallExpression;
  MemberExpr: TGocciaMemberExpression;
  PrivateExpr: TGocciaPrivateMemberExpression;
begin
  if not Assigned(AExpr) then
    Exit(False);

  if AExpr is TGocciaMemberExpression then
  begin
    MemberExpr := TGocciaMemberExpression(AExpr);
    Exit(MemberExpr.Optional or
      ExpressionIsOptionalChain(MemberExpr.ObjectExpr));
  end;

  if AExpr is TGocciaPrivateMemberExpression then
  begin
    PrivateExpr := TGocciaPrivateMemberExpression(AExpr);
    Exit(PrivateExpr.Optional or
      ExpressionIsOptionalChain(PrivateExpr.ObjectExpr));
  end;

  if AExpr is TGocciaCallExpression then
  begin
    CallExpr := TGocciaCallExpression(AExpr);
    Exit(CallExpr.Optional or
      ExpressionIsOptionalChain(CallExpr.Callee));
  end;

  Result := False;
end;

function WrapOptionalChainParentheses(
  const AExpr: TGocciaExpression): TGocciaExpression;
var
  Expressions: TObjectList<TGocciaExpression>;
begin
  Expressions := TObjectList<TGocciaExpression>.Create(True);
  try
    Expressions.Add(AExpr);
    Result := TGocciaSequenceExpression.Create(Expressions, AExpr.Span);
    Result.Parenthesized := True;
  except
    Expressions.Free;
    raise;
  end;
end;

// The common primaries without managed locals: PrimarySlow's strings and
// arrays give it an implicit exception frame and initialization on entry.
function TGocciaParser.Primary: TGocciaExpression;
var
  Token: TGocciaToken;
begin
  Token := Peek;
  case Token.TokenType of
    gttTrue:
      begin
        Token := Advance;
        Exit(TGocciaLiteralExpression.CreateBoolean(True, Token.Span));
      end;
    gttFalse:
      begin
        Token := Advance;
        Exit(TGocciaLiteralExpression.CreateBoolean(False, Token.Span));
      end;
    gttNull:
      begin
        Token := Advance;
        Exit(TGocciaLiteralExpression.CreateNull(Token.Span));
      end;
    gttNumber:
      begin
        Token := Advance;
        Exit(TGocciaLiteralExpression.CreateNumber(ConvertNumberLiteral(Token.Lexeme), Token.Span));
      end;
    gttThis:
      begin
        Token := Advance;
        Exit(TGocciaThisExpression.Create(Token.Span));
      end;
    gttIdentifier, gttAs, gttFrom, gttStatic:
      // PrimarySlow's identifier branch, for a name that is not `async`.
      if (Token.Lexeme <> KEYWORD_ASYNC) and not IsMatchExpressionAhead then
      begin
        Token := Advance;
        ValidateIdentifierReference(Token);
        Exit(TGocciaIdentifierExpression.Create(Token.Lexeme, Token.Span));
      end;
  end;
  Result := PrimarySlow;
end;

function TGocciaParser.PrimarySlow: TGocciaExpression;
var
  AbstractAllowed: Boolean;
  Token: TGocciaToken;
  SpreadSpan: TGocciaSourceSpan;
  Expr: TGocciaExpression;
  TypeRanges, PendingTypeRanges: TGocciaTypeRangeArray;
  Name: string;
  NameOffset: Integer;
  Args: TObjectList<TGocciaExpression>;
  Decorators: TGocciaDecoratorList;
  Parameters: TGocciaParameterArray;
  ArrowFn: TGocciaArrowFunctionExpression;
  ArrowBody: TGocciaASTNode;
  RegexFlags: string;
  RegexPattern: string;
  SourceText: string;
  Line, Column: Integer;
  AsyncStartLine, AsyncStartColumn: Integer;
  NameLine, NameColumn: Integer;
  IsGenerator: Boolean;
  SavedInAsyncFunction, SavedInGeneratorFunction: Integer;
  OuterDirectEvalUsage, ArrowDirectEvalUsage: TGocciaDirectEvalUsage;
begin
  case Peek.TokenType of
    gttTrue:
      begin
        Token := Advance;
        Result := TGocciaLiteralExpression.CreateBoolean(True, Token.Span);
      end;
    gttFalse:
      begin
        Token := Advance;
        Result := TGocciaLiteralExpression.CreateBoolean(False, Token.Span);
      end;
    gttNull:
      begin
        Token := Advance;
        Result := TGocciaLiteralExpression.CreateNull(Token.Span);
      end;
    gttNumber:
      begin
        Token := Advance;
        Result := TGocciaLiteralExpression.CreateNumber(ConvertNumberLiteral(Token.Lexeme), Token.Span);
      end;
    gttBigInt:
      begin
        Token := Advance;
        Result := TGocciaLiteralExpression.CreateBigInt(
          ConvertBigIntLiteral(Token.Lexeme), Token.Span);
      end;
    gttString:
      begin
        Token := AdvanceStringLiteral;
        SourceText := ExtractSourceRange(Token.StartLine, Token.Column);
        Result := TGocciaLiteralExpression.CreateString(Token.Lexeme,
          Token.Span, SourceText);
      end;
    gttTemplate, gttTemplateHead:
      begin
        Token := Advance;
        Result := ParseTemplateLiteral(Token);
      end;
    gttRegex:
      begin
        Token := Advance;
        if TryExtractRegexTokenParts(Token.Lexeme, RegexPattern, RegexFlags) then
          Result := TGocciaRegexLiteralExpression.Create(
            RegexPattern, RegexFlags, Token.Span)
        else
          Result := TGocciaRegexLiteralExpression.Create(Token.Lexeme, '', Token.Span);
      end;
    gttThis:
      begin
        Token := Advance;
        Result := TGocciaThisExpression.Create(Token.Span);
      end;
    gttSuper:
      begin
        Token := Advance;
        if not FSuperPropertyAllowed and (Check(gttDot) or Check(gttLeftBracket)) then
          raise TGocciaSyntaxError.Create('"super" property access is only valid in methods', Token.StartLine, Token.Column,
            FFileName, FSourceLines, '');
        Result := TGocciaSuperExpression.Create(Token.Span);
      end;
    gttImport:
      begin
        Token := Advance;
        if Check(gttLeftParen) then
          Result := ParseImportCallExpression(Token, icpEvaluation)
        else
        begin
          Consume(gttDot, 'Expected "." or "(" after "import" in expression context',
            SSuggestDynamicImportSyntax);
          if CheckUnescapedIdentifierKeyword(KEYWORD_META) then
          begin
            // ES2026 §13.3.12 MetaProperty — import.meta
            if FDetectModuleGoal and not FImportMetaAllowed then
            begin
              if FDeferredImportMetaLine = 0 then
              begin
                FDeferredImportMetaLine := Token.StartLine;
                FDeferredImportMetaColumn := Token.Column;
              end;
            end
            else if not FImportMetaAllowed then
              RaiseImportMetaOutsideModuleError(Token.StartLine, Token.Column);
            Advance;
            Result := TGocciaImportMetaExpression.Create(SourceSpanFromToken(Token));
          end
          else if CheckUnescapedIdentifierKeyword(KEYWORD_SOURCE) then
          begin
            // TC39 Source Phase Imports — import.source(specifier)
            Advance;
            Result := ParseImportCallExpression(Token, icpSource);
          end
          else if CheckUnescapedIdentifierKeyword(KEYWORD_DEFER) then
          begin
            // TC39 Deferred Imports Evaluation — import.defer(specifier)
            Advance;
            Result := ParseImportCallExpression(Token, icpDefer);
          end
          else
            raise TGocciaSyntaxError.Create(
              'Expected "meta", "source", or "defer" after "import."',
              CursorLine, CursorColumn, FFileName, FSourceLines,
              SSuggestImportMetaSyntax);
        end;
      end;
    gttClass:
      begin
        Advance;
        Result := ClassExpression;
      end;
    gttAt:
      begin
        Token := Peek;
        AbstractAllowed := FDefaultAbstractClassAllowed;
        FDefaultAbstractClassAllowed := False;
        Decorators := ParseDecorators;
        if AbstractAllowed then
          MatchAbstractClassModifier;
        Consume(gttClass, 'Decorators can only be applied to class expressions',
          SSuggestDecoratorsOnlyClasses);
        Result := ClassExpression(Token);
        TGocciaClassExpression(Result).ClassDefinition.FDecorators :=
          Decorators;
      end;
    gttNew:
      begin
        Token := Advance;
        Line := Token.StartLine;
        Column := Token.Column;
        // ES2026 §13.3.12 MetaProperty — new.target
        if Check(gttDot) and CheckNext(gttIdentifier) and
           (FTokens[FCurrent + 1].Lexeme = KEYWORD_TARGET) then
        begin
          if FTokens[FCurrent + 1].ContainsEscape then
            raise TGocciaSyntaxError.Create(
              'new.target must not contain escaped characters',
              FTokens[FCurrent + 1].StartLine, FTokens[FCurrent + 1].Column,
              FFileName, FSourceLines);
          Advance; // consume '.'
          Advance; // consume 'target'
          Result := TGocciaNewTargetExpression.Create(SourceSpanFromToken(Token));
          Exit;
        end;
        // Parse the callee: class name with optional member access (e.g. new a.B.C())
        // but NOT call expressions — those belong to the outer Call loop.
        // `new new new C` nests a Primary per `new`, and the callee's
        // member chain is as deep as it is long.
        EnterNesting;
        Expr := Primary;
        // Each look past the callee below takes the division goal: a `new`
        // expression's callee is a complete operand, so the tokens this loop
        // takes as continuing it are '.', '[', '<', a template tag and the
        // argument list's '('. A '/' there divides what `new` constructs
        // (`new Date/1e3`), and ES2026 §12 lets a token be scanned under one
        // goal only, so the default goal would fix it as the opener of a
        // regular expression literal. Such a literal stays on one line
        // (§12.9.5), so it swallows the text up to the next '/' on that line
        // and reports its error there rather than at the division.
        // The type-argument probe takes that goal for the token after its '>'
        // too, and in TypeScript a '/' there divides as well.
        TypeRanges := nil;
        // ES2026 §13.3 MemberExpression: members and templates go on with the
        // callee in any order (`new A`t`.B(x)`). Type arguments before a
        // template belong to that tagged template inside `new`'s callee
        // (`new A<T>`t``, `new A<B>`t`<C>`u``); type arguments followed by
        // anything else belong to `new` itself (`new A<T>(x)`, `new A<T>`,
        // `new A<B>`t`<C>(x)`).
        while True do
        begin
          if PeekWithLexicalGoal(glgInputElementDiv).TokenType in
             [gttDot, gttLeftBracket] then
          begin
            Expr := ParseMemberAccessSegment(Expr, False);
            CountChainLink;
            Continue;
          end;
          if TryCollectNewExpressionTypeArguments(PendingTypeRanges) then
          begin
            if PeekWithLexicalGoal(glgInputElementDiv).TokenType in
               [gttTemplate, gttTemplateHead] then
            begin
              Token := Advance;
              Expr := ParseTaggedTemplate(Expr, Token);
              Expr.AddTypeRanges(PendingTypeRanges);
              CountChainLink;
              Continue;
            end;
            TypeRanges := PendingTypeRanges;
            Break;
          end;
          if CheckWithLexicalGoal(gttOptionalChaining, glgInputElementDiv) then
            raise TGocciaSyntaxError.Create(
              'Optional chaining is not allowed in an unparenthesized new expression',
              CursorLine, CursorColumn, FFileName, FSourceLines);
          if PeekWithLexicalGoal(glgInputElementDiv).TokenType in
             [gttTemplate, gttTemplateHead] then
          begin
            Token := Advance;
            Expr := ParseTaggedTemplate(Expr, Token);
            CountChainLink;
          end
          else
            Break;
        end;
        LeaveNesting;
        // Parse constructor arguments if present
        if MatchWithLexicalGoal(gttLeftParen, glgInputElementDiv) then
        begin
          Args := TObjectList<TGocciaExpression>.Create(True);
          try
            if not Check(gttRightParen) then
            begin
              repeat
                if Match(gttSpread) then
                begin
                  // Read before the argument is parsed: a call's arguments
                  // have no fixed evaluation order (see ArrayLiteral).
                  SpreadSpan := Previous.Span;
                  Args.Add(TGocciaSpreadExpression.Create(AssignmentAllowIn,
                    SpreadSpan));
                end
                else
                  Args.Add(AssignmentAllowIn);
              until not MatchWithLexicalGoal(gttComma, glgInputElementDiv) or Check(gttRightParen);
            end;
            Consume(gttRightParen, 'Expected ")" after constructor arguments',
              SSuggestCloseParenConstructorArguments);
          except
            Args.Free;
            raise;
          end;
          Result := TGocciaNewExpression.Create(Expr, Args, SourceSpanAtPosition(Line, Column));
        end
        else
        begin
          Args := TObjectList<TGocciaExpression>.Create(True);
          Result := TGocciaNewExpression.Create(Expr, Args, SourceSpanAtPosition(Line, Column));
          FBareNewEnd := FCurrent;
        end;
        Result.AddTypeRanges(TypeRanges);
      end;
    gttIdentifier, gttAs, gttFrom, gttStatic:
      begin
        if IsMatchExpressionAhead then
        begin
          Result := ParseMatchExpression;
          Exit;
        end;

        Token := Advance;
        Name := Token.Lexeme;
        ValidateIdentifierReference(Token);

        // async arrow function: async (params) => body
        if (Name = KEYWORD_ASYNC) and not Token.ContainsEscape and
           not HasLineTerminatorBetween(Token,
             PeekWithLexicalGoal(glgInputElementDiv)) and
           CheckWithLexicalGoal(gttLeftParen, glgInputElementDiv) then
        begin
          Advance; // consume '('
          if IsArrowFunction() then
          begin
            Expr := ArrowFunction(True);
            TGocciaArrowFunctionExpression(Expr).IsAsync := True;
            // Override source text to include `async` prefix
            TGocciaArrowFunctionExpression(Expr).SourceRange :=
              ExtractSourceRangeLazy(Token.StartLine, Token.Column);
            Result := Expr;
          end
          else
          begin
            FCurrent := FCurrent - 1; // back up past '('
            Result := TGocciaIdentifierExpression.Create(Name, Token.Span);
          end;
        end
        // async generic arrow function: async <T>(params) => body. Only an
        // arrow can follow the type parameter list, so `async < b` stays a
        // comparison.
        else if (Name = KEYWORD_ASYNC) and not Token.ContainsEscape and
                not HasLineTerminatorBetween(Token,
                  PeekWithLexicalGoal(glgInputElementDiv)) and
                CheckWithLexicalGoal(gttLess, glgInputElementDiv) and
                TryParseGenericArrowFunction(Result, Token) then
          // TryParseGenericArrowFunction has set Result.
        // async single-param arrow: async x => body. After `async of` an
        // expression starts unless `=>` follows, since `async of` is
        // otherwise only the target and `of` of a for await head,
        // `for await (async of /x/)`: a `/` there starts a regular expression.
        else if (Name = KEYWORD_ASYNC) and not Token.ContainsEscape and
                not HasLineTerminatorBetween(Token,
                  PeekWithLexicalGoal(glgInputElementDiv)) and
                IsIdentifierBindingToken(
                  PeekWithLexicalGoal(glgInputElementDiv).TokenType) and
                CheckNextWithLexicalGoal(gttArrow, AsyncParameterFollowerGoal) then
        begin
          Line := Token.StartLine;
          Column := Token.Column;
          Token := Advance; // consume param identifier
          Name := Token.Lexeme;
          ValidateIdentifierBinding(Token);
          // ES2026 §15.9 async [no LineTerminator here]
          // AsyncArrowBindingIdentifier [no LineTerminator here] =>
          if HasLineTerminatorBeforePeek then
            RaiseLineTerminatorBeforeArrow;
          Consume(gttArrow, 'Expected "=>" in async arrow function',
            SSuggestArrowFunctionSyntax);

          SetLength(Parameters, 1);
          Parameters[0].Name := Name;
          Parameters[0].DefaultValue := nil;
          Parameters[0].Pattern := nil;
          Parameters[0].IsPattern := False;
          Parameters[0].IsRest := False;
          Parameters[0].IsOptional := False;
          Parameters[0].TypeAnnotation := '';
          Parameters[0].StartOffset := Token.Span.StartOffset;
          Parameters[0].EndOffset := Token.Span.EndOffset;
          Parameters[0].Line := Token.StartLine;
          Parameters[0].Column := Token.Column;


          SavedInAsyncFunction := FInAsyncFunction;
          SavedInGeneratorFunction := FInGeneratorFunction;
          Inc(FFunctionDepth);
          if Assigned(FCompileProfile) then
            BeginProfiledFunction(Line, Column);
          FInAsyncFunction := 1;
          FInGeneratorFunction := 0;
          OuterDirectEvalUsage := EnterDirectEvalScope;
          try
            if Match(gttLeftBrace) then
              ArrowBody := ParseFunctionBodyBlock(Parameters)
            else
              ArrowBody := AssignmentInheritingConsequentDepth;
          finally
            ArrowDirectEvalUsage := LeaveDirectEvalScope(OuterDirectEvalUsage);
            FInGeneratorFunction := SavedInGeneratorFunction;
            FInAsyncFunction := SavedInAsyncFunction;
            Dec(FFunctionDepth);
            if Assigned(FCompileProfile) then
              EndProfiledFunction;
          end;


          if HasUseStrictDirective(ArrowBody) then
            ValidateParameterEarlyErrors(Parameters, Line, Column, True,
              True, False, True);

          ArrowFn := TGocciaArrowFunctionExpression.Create(Parameters, ArrowBody, SourceSpanAtPosition(Line, Column));
          ArrowFn.IsAsync := True;
          ArrowFn.SourceRange := ExtractSourceRangeLazy(Line, Column);
          ArrowFn.DirectEvalUsage := ArrowDirectEvalUsage;
          Result := ArrowFn;
        end
        else if (Name = KEYWORD_ASYNC) and not Token.ContainsEscape then
        begin
          AsyncStartLine := Token.StartLine;
          AsyncStartColumn := Token.Column;
          case TryConsumeAsyncFunction(AsyncStartLine, AsyncStartColumn) of
            afcNotMatched:
              Result := TGocciaIdentifierExpression.Create(Name, Token.Span);
            afcDisabled:
              Result := TGocciaLiteralExpression.CreateUndefined(Token.Span);
            afcReady:
            begin
              IsGenerator := False;
              if CheckWithLexicalGoal(gttStar, glgInputElementDiv) then
              begin
                Advance;
                IsGenerator := True;
              end;
              Name := '';
              NameOffset := 0;
              NameLine := AsyncStartLine;
              NameColumn := AsyncStartColumn;
              if IsIdentifierBindingToken(
                   PeekWithLexicalGoal(glgInputElementDiv).TokenType) then
              begin
                Token := Advance;
                ValidateIdentifierBinding(Token);
                Name := Token.Lexeme;
                NameOffset := Token.Span.StartOffset;
                NameLine := Token.StartLine;
                NameColumn := Token.Column;
              end;
              if CheckWithLexicalGoal(gttLess, glgInputElementDiv) then
                CollectGenericParameters(TypeRanges)
              else
                TypeRanges := nil;
              Result := ParseFunctionBodyExpression(AsyncStartLine, AsyncStartColumn, True, IsGenerator);
              Result.AddTypeRanges(TypeRanges);
              ValidateStrictFunctionBindingName(Name,
                TGocciaFunctionExpression(Result), NameLine, NameColumn);
              TGocciaFunctionExpression(Result).SourceRange := ExtractSourceRangeLazy(AsyncStartLine, AsyncStartColumn);
              TGocciaFunctionExpression(Result).IsAsync := True;
              TGocciaFunctionExpression(Result).IsGenerator := IsGenerator;
              // ES2026 §15.6: AsyncGeneratorDeclaration / AsyncGeneratorExpression have
              // their own `prototype` property.  Plain `async function` does not.
              TGocciaFunctionExpression(Result).HasOwnPrototype := IsGenerator;
              if Name <> '' then
              begin
                TGocciaFunctionExpression(Result).Name := Name;
                TGocciaFunctionExpression(Result).NameOffset := NameOffset;
              end;
            end;
          end;
        end
        else
          Result := TGocciaIdentifierExpression.Create(Name, Token.Span);
      end;
    gttLet:
      begin
        if not EffectiveNonStrictModeEnabled then
          raise TGocciaSyntaxError.Create('Expected expression',
            CursorLine, CursorColumn, FFileName, FSourceLines,
            SSuggestExpressionExpected);

        Token := Advance;
        Result := TGocciaIdentifierExpression.Create(Token.Lexeme,
          Token.Span);
      end;
    gttLeftParen:
      begin
        Token := Advance;
        // The expression inside counts as a level of nesting (Assignment);
        // an arrow function's body does too.
        // Check for arrow function by looking for pattern: () => or (id) => or (id, id) =>
        if IsArrowFunction() then
          Result := ArrowFunction
        else
        begin
          Expr := ExpressionAllowIn;
          Consume(gttRightParen, 'Expected ")" after expression',
            SSuggestCloseParenExpression);
          Expr.MarkParenthesized(Token.Span.StartOffset,
            Previous.Span.EndOffset);
          // The one-element sequence marks where a parenthesized chain ends;
          // the compiler and goccia:ast look through it (ChainInParentheses,
          // Goccia.AST.Report).
          if ExpressionIsOptionalChain(Expr) then
            Result := WrapOptionalChainParentheses(Expr)
          else
            Result := Expr;
        end;
      end;
    gttFunction:
      begin
        Token := Advance;
        if not FFunctionDeclarationsEnabled then
        begin
          AddUnsupportedFeatureWarning('''function'' expressions are not supported in GocciaScript',
            'Use arrow functions: const f = (...) => { ... }; for wrappers needing call-site this, use method shorthand: ({ m(...) {} }).m',
            Token.StartLine, Token.Column);
          SkipUnsupportedFunctionSignature;
          Result := TGocciaLiteralExpression.CreateUndefined(Token.Span);
        end
        else if CheckWithLexicalGoal(gttStar, glgInputElementDiv) then
        begin
          Advance;
          Name := '';
          NameOffset := 0;
          NameLine := Token.StartLine;
          NameColumn := Token.Column;
          if IsIdentifierBindingToken(
               PeekWithLexicalGoal(glgInputElementDiv).TokenType) then
          begin
            Name := ConsumeIdentifierBinding(
              'Expected generator function name').Lexeme;
            NameOffset := Previous.Span.StartOffset;
            NameLine := Previous.StartLine;
            NameColumn := Previous.Column;
          end;
          if CheckWithLexicalGoal(gttLess, glgInputElementDiv) then
            CollectGenericParameters(TypeRanges)
          else
            TypeRanges := nil;
          Result := ParseFunctionBodyExpression(Token.StartLine, Token.Column, False, True);
          Result.AddTypeRanges(TypeRanges);
          ValidateStrictFunctionBindingName(Name,
            TGocciaFunctionExpression(Result), NameLine, NameColumn);
          TGocciaFunctionExpression(Result).SourceRange := ExtractSourceRangeLazy(Token.StartLine, Token.Column);
          TGocciaFunctionExpression(Result).IsGenerator := True;
          // ES2026 §15.5: GeneratorDeclaration / GeneratorExpression have their own
          // `prototype` data property (per OrdinaryFunctionCreate + MakeConstructor).
          TGocciaFunctionExpression(Result).HasOwnPrototype := True;
          if Name <> '' then
          begin
            TGocciaFunctionExpression(Result).Name := Name;
            TGocciaFunctionExpression(Result).NameOffset := NameOffset;
          end;
        end
        else
        begin
          Name := '';
          NameOffset := 0;
          NameLine := Token.StartLine;
          NameColumn := Token.Column;
          // (let names a function expression outside strict mode code)
          if IsIdentifierBindingToken(
               PeekWithLexicalGoal(glgInputElementDiv).TokenType) or
             (Check(gttLet) and EffectiveNonStrictModeEnabled) then
          begin
            Name := ConsumeVarBindingName(
              'Expected function name', '').Lexeme;
            NameOffset := Previous.Span.StartOffset;
            NameLine := Previous.StartLine;
            NameColumn := Previous.Column;
          end;
          if CheckWithLexicalGoal(gttLess, glgInputElementDiv) then
            CollectGenericParameters(TypeRanges)
          else
            TypeRanges := nil;
          Result := ParseFunctionBodyExpression(Token.StartLine, Token.Column);
          Result.AddTypeRanges(TypeRanges);
          ValidateStrictFunctionBindingName(Name,
            TGocciaFunctionExpression(Result), NameLine, NameColumn);
          TGocciaFunctionExpression(Result).SourceRange := ExtractSourceRangeLazy(Token.StartLine, Token.Column);
          // ES2026 §15.2: FunctionDeclaration / FunctionExpression have their own
          // `prototype` data property whose `[[Value]]` is a fresh ordinary object
          // and whose `constructor` data property points back at the function.
          TGocciaFunctionExpression(Result).HasOwnPrototype := True;
          if Name <> '' then
          begin
            TGocciaFunctionExpression(Result).Name := Name;
            TGocciaFunctionExpression(Result).NameOffset := NameOffset;
          end;
        end;
      end;
    gttLeftBracket:
      begin
        Advance;
        Result := ArrayLiteral;
      end;
    gttLeftBrace:
      begin
        Advance;
        Result := ObjectLiteral;
      end;
    gttLess:
      begin
        // A '<' only reaches Primary in operand position, where a relational
        // operator is impossible — `a < b > (c)` consumes its '<' in the
        // comparison parser and never lands here. The only expression that can
        // start with '<' is a generic arrow function, so probe for one and keep
        // the previous "Expected expression" error when it is not.
        if not TryParseGenericArrowFunction(Result) then
          raise TGocciaSyntaxError.Create('Expected expression',
            CursorLine, CursorColumn, FFileName, FSourceLines,
            SSuggestExpressionExpected);
      end
  else
    raise TGocciaSyntaxError.Create('Expected expression',
      CursorLine, CursorColumn, FFileName, FSourceLines,
      SSuggestExpressionExpected);
  end;
end;

// `<T,>(v: T): T => v` and friends. The type parameter list is collected
// speculatively: it must be followed by '(' opening a real arrow parameter
// list. True leaves the cursor past that '(', as ArrowFunction expects it;
// otherwise the parser cursor and lexer are rewound to the '<'.
function TGocciaParser.SkipToGenericArrowParameters(
  out AGenericParametersEnd: Integer): Boolean;
var
  SavedCurrent: Integer;
  SavedLexer: TGocciaLexerCheckpoint;
begin
  Result := False;
  SavedCurrent := FCurrent;
  AGenericParametersEnd := SavedCurrent;
  if Assigned(FLexer) then
    SavedLexer := FLexer.CreateCheckpoint;
  try
    try
      if CollectGenericParameters(False) = '' then
        Exit;
      AGenericParametersEnd := FCurrent;
      if not CheckWithLexicalGoal(gttLeftParen, glgInputElementDiv) then
        Exit;
      Advance; // consume '(' so IsArrowFunction probes from the parameter list
      Result := IsArrowFunction;
    except
      // A lexer error inside the probe only means "not a generic arrow"; the
      // rewound source is re-parsed and reports the genuine error.
      on E: TGocciaLexerError do
        Result := False;
    end;
  finally
    if not Result then
    begin
      RewindTo(SavedCurrent);
      if Assigned(FLexer) then
        FLexer.RestoreCheckpoint(SavedLexer);
    end;
  end;
end;

// Parses the generic arrow function at '<', or returns False with nothing
// read so the caller can report its own error. With AAsyncToken, the `async`
// already consumed before the '<', the arrow is async and its text starts at
// that token.
function TGocciaParser.TryParseGenericArrowFunction(
  out AExpression: TGocciaExpression;
  const AAsyncToken: TGocciaToken): Boolean;
var
  GenericParametersEnd: Integer;
  SavedCurrent: Integer;
  Line, Column: Integer;
begin
  Result := False;
  AExpression := nil;

  Line := Peek.StartLine;
  Column := Peek.Column;
  SavedCurrent := FCurrent;
  if not SkipToGenericArrowParameters(GenericParametersEnd) then
    Exit;

  { Committed: this really is a generic arrow, so the type parameter list is
    type syntax and can be held to it. ArrowFunction resumes inside the
    parameter list and never revisits the list, so this is the only place it
    can be checked. }
  ValidateTypeSyntaxTokens(SavedCurrent, GenericParametersEnd);

  if Assigned(AAsyncToken) then
  begin
    Line := AAsyncToken.StartLine;
    Column := AAsyncToken.Column;
    AExpression := ArrowFunction(True, AAsyncToken);
    TGocciaArrowFunctionExpression(AExpression).IsAsync := True;
  end
  else
    AExpression := ArrowFunction(False, FTokens[SavedCurrent]);
  AExpression.AddTypeRanges(TypeRangesBetween(tsTypeParameters, SavedCurrent,
    GenericParametersEnd));
  // ArrowFunction anchors its source text at the '(' it was entered on; widen
  // it to include the type parameter list and any `async`.
  TGocciaArrowFunctionExpression(AExpression).SourceRange :=
    ExtractSourceRangeLazy(Line, Column);
  Result := True;
end;

function TGocciaParser.ParseMatchExpression: TGocciaMatchExpression;
var
  MatchToken: TGocciaToken;
  Subject: TGocciaExpression;
  Clauses: TGocciaMatchClauseList;
  Pattern: TGocciaMatchPattern;
  ClauseExpression, DefaultExpression: TGocciaExpression;
begin
  MatchToken := Advance; // contextual "match"
  Consume(gttLeftParen, 'Expected "(" after "match"',
    SSuggestCloseParenExpression);
  Subject := Expression;
  Consume(gttRightParen, 'Expected ")" after match subject',
    SSuggestCloseParenExpression);
  Consume(gttLeftBrace, 'Expected "{" before match clauses',
    SSuggestCloseBlock);

  Clauses := TGocciaMatchClauseList.Create(True);
  DefaultExpression := nil;
  try
    while not Check(gttRightBrace) and not IsAtEnd do
    begin
      if Match(gttDefault) then
      begin
        if Assigned(DefaultExpression) then
          raise TGocciaSyntaxError.Create('Duplicate default match clause',
            Previous.StartLine, Previous.Column, FFileName, FSourceLines,
            'Keep only one default clause in this match expression');
        Consume(gttColon, 'Expected ":" after default match clause',
          SSuggestTernaryColon);
        DefaultExpression := Assignment;
      end
      else
      begin
        Pattern := ParseMatchPattern;
        Consume(gttColon, 'Expected ":" after match pattern',
          SSuggestTernaryColon);
        ClauseExpression := Assignment;
        Clauses.Add(TGocciaMatchClause.Create(Pattern, ClauseExpression));
      end;

      if Check(gttSemicolon) or Check(gttComma) then
        Advance
      else if not Check(gttRightBrace) then
        Consume(gttSemicolon, 'Expected ";" after match clause',
          SSuggestAddSemicolon);
    end;

    Consume(gttRightBrace, 'Expected "}" after match clauses',
      SSuggestCloseBlock);
  except
    Clauses.Free;
    raise;
  end;
  Result := TGocciaMatchExpression.Create(Subject, Clauses,
    DefaultExpression, MatchToken.Span);
end;

function TGocciaParser.IsMatchExpressionAhead: Boolean;
  function TryScanWithGoal(const ALexicalGoal: TGocciaLexicalGoal;
    out ALexError: Boolean): Boolean;
  var
    SavedCurrent: Integer;
    SavedLexer: TGocciaLexerCheckpoint;
    ScanIndex, Depth: Integer;
  begin
    Result := False;
    ALexError := False;
    SavedCurrent := FCurrent;
    if Assigned(FLexer) then
      SavedLexer := FLexer.CreateCheckpoint;

    try
      try
        if not (CheckContextualKeywordWithLexicalGoal(KEYWORD_MATCH,
          ALexicalGoal) and
          CheckNextWithLexicalGoal(gttLeftParen, ALexicalGoal)) then
          Exit;

        ScanIndex := FCurrent + 1;
        Depth := 0;
        EnsureToken(ScanIndex, ALexicalGoal);
        while ScanIndex < FTokens.Count do
        begin
          // Skip a template literal whole so its '${ ... }' substitution
          // closer (a gttRightBrace under this goal) and any parentheses in
          // the substitution are not miscounted as discriminant structure.
          // SkipTemplateLiteral works off the live cursor, so drive it from
          // ScanIndex and resume the index scan past the template; the outer
          // finally restores FCurrent (see SkipTemplateLiteral).
          if FTokens[ScanIndex].TokenType in [gttTemplateHead, gttTemplate] then
          begin
            FCurrent := ScanIndex;
            SkipTemplateLiteral;
            ScanIndex := FCurrent;
            EnsureToken(ScanIndex, ALexicalGoal);
            Continue;
          end;
          case FTokens[ScanIndex].TokenType of
            gttLeftParen:
              Inc(Depth);
            gttRightParen:
              begin
                Dec(Depth);
                if Depth = 0 then
                begin
                  EnsureToken(ScanIndex + 1, ALexicalGoal);
                  Result := (ScanIndex + 1 < FTokens.Count) and
                    (FTokens[ScanIndex + 1].TokenType = gttLeftBrace);
                  Exit;
                end;
                if Depth < 0 then
                  Exit;
              end;
            gttEOF:
              Exit;
          end;
          Inc(ScanIndex);
          EnsureToken(ScanIndex, ALexicalGoal);
        end;
      except
        on E: TGocciaLexerError do
        begin
          ALexError := True;
          Result := False;
        end;
      end;
    finally
      RewindTo(SavedCurrent);
      // Keep the speculatively-scanned tokens cached on the normal path. Drop
      // them (rewinding the lexer) only when a lex error means the group is
      // retried under the other goal, or when a goal-sensitive token was
      // scanned and must be re-lexed under the parser's real goal (issue #808).
      if Assigned(FLexer) and
        (ALexError or FLexer.HasGoalSensitiveTokenSince(SavedLexer.TokenCount)) then
        FLexer.RestoreCheckpoint(SavedLexer);
    end;
  end;

var
  LexError: Boolean;
begin
  // A match expression starts with an unescaped identifier `match`. An
  // already-scanned name token reads the same under either goal, so any
  // other spelling settles it here, without the probes' lexer checkpoint and
  // exception frames: this runs for every identifier primary.
  if (FCurrent < FTokens.Count) and
     (FTokens.At(FCurrent).TokenType in [gttIdentifier, gttAs, gttFrom, gttStatic]) and
     (FTokens.At(FCurrent).Lexeme <> KEYWORD_MATCH) then
    Exit(False);
  Result := TryScanWithGoal(glgInputElementRegExp, LexError);
  if (not Result) and LexError then
    Result := TryScanWithGoal(glgInputElementDiv, LexError);
end;

function TGocciaParser.ParseMatchPattern: TGocciaMatchPattern;
begin
  Result := ParseMatchPatternOr;
  ValidateMatchPatternEarlyErrors(Result);
end;

// Every nested match pattern (an array or object element, a parenthesized
// pattern, an extractor argument) is parsed from here.
function TGocciaParser.ParseMatchPatternOr: TGocciaMatchPattern;
begin
  EnterNesting;
  Result := UnguardedMatchPatternOr;
  LeaveNesting;
end;

function TGocciaParser.UnguardedMatchPatternOr: TGocciaMatchPattern;
var
  Patterns: TGocciaMatchPatternList;
  Line, Column: Integer;
begin
  Result := ParseMatchPatternAnd;
  if not CheckContextualKeyword(KEYWORD_OR) then
    Exit;

  Line := Result.Line;
  Column := Result.Column;
  Patterns := TGocciaMatchPatternList.Create(True);
  Patterns.Add(Result);
  try
    while MatchContextualKeyword(KEYWORD_OR) do
      Patterns.Add(ParseMatchPatternAnd);
  except
    Patterns.Free;
    raise;
  end;
  Result := TGocciaOrMatchPattern.Create(Patterns, SourceSpanAtPosition(Line, Column));
end;

function TGocciaParser.ParseMatchPatternAnd: TGocciaMatchPattern;
var
  Patterns: TGocciaMatchPatternList;
  Line, Column: Integer;
begin
  Result := ParseMatchPatternUnary;
  if not CheckContextualKeyword(KEYWORD_AND) then
    Exit;

  Line := Result.Line;
  Column := Result.Column;
  Patterns := TGocciaMatchPatternList.Create(True);
  Patterns.Add(Result);
  try
    while MatchContextualKeyword(KEYWORD_AND) do
      Patterns.Add(ParseMatchPatternUnary);
  except
    Patterns.Free;
    raise;
  end;
  Result := TGocciaAndMatchPattern.Create(Patterns, SourceSpanAtPosition(Line, Column));
end;

function TGocciaParser.ParseMatchPatternUnary: TGocciaMatchPattern;
var
  Token: TGocciaToken;
begin
  if MatchContextualKeyword(KEYWORD_NOT) then
  begin
    Token := Previous;
    EnterNesting;
    Result := TGocciaNotMatchPattern.Create(ParseMatchPatternUnary,
      Token.Span);
    LeaveNesting;
  end
  else
    Result := ParseMatchPatternPostfix;
end;

function TGocciaParser.ParseMatchPatternPostfix: TGocciaMatchPattern;
var
  Token: TGocciaToken;
  Name: string;
  DeclarationType: TGocciaDeclarationType;
  Guard: TGocciaMatchPattern;
  Patterns: TGocciaMatchPatternList;
begin
  Result := ParseMatchPatternAtom;
  while True do
  begin
    // The `as` that names a matched value sits on the line of its pattern,
    // like the operators ComparisonTail reads: a line that starts with `as`
    // is a statement of its own, such as `as(1)` after `x is 5`.
    if CheckContextualKeyword(KEYWORD_AS) and
       not HasLineTerminatorBeforePeek then
    begin
      Token := Advance;
      DeclarationType := dtLet;
      if Match(gttConst) then
        DeclarationType := dtConst
      else if Match(gttLet) then
        DeclarationType := dtLet;
      Name := ConsumeLexicalBindingName('Expected binding name after "as"',
        SSuggestProvideVariableName).Lexeme;
      Result := TGocciaAsMatchPattern.Create(Result, Name, DeclarationType,
        Token.Span);
      TGocciaAsMatchPattern(Result).NameOffset := Previous.Span.StartOffset;
      CountChainLink;
    end
    // A postfix guard without `and` sits on the line of its pattern: a line
    // that starts with `if` after a complete pattern is not read as a guard.
    // Where a statement can end it starts an `if` statement; inside brackets,
    // a match arm, a `for` head or `catch`, the caller reports the token it
    // expects there. The draft has no postfix form; its equivalent is
    // `Pattern and if (...)`.
    else if Check(gttIf) and not HasLineTerminatorBeforePeek then
    begin
      Guard := ParseGuardMatchPattern;
      Patterns := TGocciaMatchPatternList.Create(True);
      Patterns.Add(Result);
      Patterns.Add(Guard);
      Result := TGocciaAndMatchPattern.Create(Patterns, Result.Span);
      CountChainLink;
    end
    else
      Break;
  end;
end;

function TGocciaParser.ParseMatchPatternAtom: TGocciaMatchPattern;
var
  Token: TGocciaToken;
  DeclarationType: TGocciaDeclarationType;
  Name: string;
  ExpressionNode: TGocciaExpression;
  Arguments: TGocciaMatchPatternList;
  RestPattern: TGocciaMatchPattern;
  HasRestWildcard: Boolean;
begin
  if Match(gttLeftBracket) then
    Exit(ParseArrayMatchPattern(Previous.StartLine, Previous.Column));

  if Match(gttLeftBrace) then
    Exit(ParseObjectMatchPattern(Previous.StartLine, Previous.Column));

  if Match(gttLeftParen) then
  begin
    Result := ParseMatchPatternOr;
    Consume(gttRightParen, 'Expected ")" after pattern',
      SSuggestCloseParenExpression);
    Exit;
  end;

  if Match(gttLess) or Match(gttLessEqual) or Match(gttGreater) or Match(gttGreaterEqual) then
  begin
    Token := Previous;
    Exit(TGocciaRelationalMatchPattern.Create(Token.TokenType,
      ParsePatternValueExpression, Token.Span));
  end;

  if Check(gttIdentifier) and (Peek.Lexeme = '_') then
  begin
    Token := Advance;
    Exit(TGocciaWildcardMatchPattern.Create(Token.Span));
  end;

  if Match(gttConst) or Match(gttLet) then
  begin
    Token := Previous;
    if Token.TokenType = gttConst then
      DeclarationType := dtConst
    else
      DeclarationType := dtLet;
    Name := ConsumeLexicalBindingName('Expected binding name in pattern',
      SSuggestProvideVariableName).Lexeme;
    Result := TGocciaBindingMatchPattern.Create(Name, DeclarationType,
      Token.Span);
    TGocciaBindingMatchPattern(Result).NameOffset := Previous.Span.StartOffset;
    Exit;
  end;

  if Check(gttIf) then
    Exit(ParseGuardMatchPattern);

  ExpressionNode := ParsePatternValueExpression;

  if Match(gttLeftParen) then
  begin
    Arguments := TGocciaMatchPatternList.Create(True);
    RestPattern := nil;
    HasRestWildcard := False;
    try
      if not Check(gttRightParen) then
      begin
        repeat
          if Match(gttSpread) then
          begin
            if Check(gttIdentifier) and (Peek.Lexeme = '_') then
            begin
              Advance;
              HasRestWildcard := True;
            end
            else
              RestPattern := ParseMatchPatternOr;
            Break;
          end
          else
            Arguments.Add(ParseMatchPatternOr);
        until not Match(gttComma) or Check(gttRightParen);
      end;
      Consume(gttRightParen, 'Expected ")" after extractor pattern',
        SSuggestCloseParenArguments);
    except
      Arguments.Free;
      raise;
    end;
    Exit(TGocciaExtractorMatchPattern.Create(ExpressionNode, Arguments,
      RestPattern, HasRestWildcard, ExpressionNode.Span));
  end;

  Result := TGocciaValueMatchPattern.Create(ExpressionNode,
    ExpressionNode.Span);
end;

// TC39 Pattern Matching §30.1 IfPattern[Yield, Await] :
//   `if` `(` Expression[+In, ?Yield, ?Await] `)`
function TGocciaParser.ParseGuardMatchPattern: TGocciaGuardMatchPattern;
var
  Token: TGocciaToken;
  Condition: TGocciaExpression;
begin
  Token := Advance;
  Consume(gttLeftParen, 'Expected "(" after pattern guard',
    SSuggestCloseParenExpression);
  Condition := ExpressionAllowIn;
  Consume(gttRightParen, 'Expected ")" after pattern guard',
    SSuggestCloseParenExpression);
  Result := TGocciaGuardMatchPattern.Create(Condition, Token.Span);
end;

function TGocciaParser.ParseArrayMatchPattern(const ALine, AColumn: Integer): TGocciaArrayMatchPattern;
var
  Elements: TGocciaMatchPatternList;
  RestPattern: TGocciaMatchPattern;
  HasRestWildcard: Boolean;
begin
  Elements := TGocciaMatchPatternList.Create(True);
  RestPattern := nil;
  HasRestWildcard := False;

  try
    while not Check(gttRightBracket) and not IsAtEnd do
    begin
      if Check(gttComma) then
        Elements.Add(nil)
      else if Match(gttSpread) then
      begin
        if Check(gttIdentifier) and (Peek.Lexeme = '_') then
        begin
          Advance;
          HasRestWildcard := True;
        end
        else
          RestPattern := ParseMatchPatternOr;
        Break;
      end
      else
        Elements.Add(ParseMatchPatternOr);

      if not Match(gttComma) then
        Break;
    end;

    Consume(gttRightBracket, 'Expected "]" after array pattern',
      SSuggestCloseBracketArray);
  except
    Elements.Free;
    raise;
  end;
  Result := TGocciaArrayMatchPattern.Create(Elements, RestPattern,
    HasRestWildcard, SourceSpanAtPosition(ALine, AColumn));
end;

function TGocciaParser.ParseObjectMatchPattern(const ALine, AColumn: Integer): TGocciaObjectMatchPattern;
var
  Properties: TGocciaObjectMatchPropertyList;
  RestPattern: TGocciaMatchPattern;
  Key: string;
  KeyExpression: TGocciaExpression;
  Pattern: TGocciaMatchPattern;
  IsComputed: Boolean;
  CanUseShorthand: Boolean;
  NumericValue: Double;
begin
  Properties := TGocciaObjectMatchPropertyList.Create(True);
  RestPattern := nil;

  try
    while not Check(gttRightBrace) and not IsAtEnd do
    begin
      if Match(gttSpread) then
      begin
        RestPattern := ParseMatchPatternOr;
        Break;
      end;

      IsComputed := False;
      CanUseShorthand := False;
      Key := '';
      KeyExpression := nil;
      if Match(gttLeftBracket) then
      begin
        IsComputed := True;
        KeyExpression := Assignment;
        Consume(gttRightBracket, 'Expected "]" after computed pattern property',
          SSuggestCloseBracketComputedPropertyName);
      end
      else if Check(gttString) then
        Key := AdvanceStringLiteral.Lexeme
      else if Check(gttNumber) then
      begin
        NumericValue := ConvertNumberLiteral(Advance.Lexeme);
        Key := NumberToString(NumericValue);
      end
      else if Check(gttBigInt) then
        Key := ConvertBigIntLiteralName(Advance.Lexeme)
      else if IsIdentifierNameToken(AskedTokenType) then
      begin
        CanUseShorthand := Check(gttIdentifier);
        Key := Advance.Lexeme
      end
      else
        raise TGocciaSyntaxError.Create('Expected property name in object pattern',
          CursorLine, CursorColumn, FFileName, FSourceLines,
          SSuggestPropertyKeysFormat);

      if Match(gttColon) then
        Pattern := ParseMatchPatternOr
      else if IsComputed then
        raise TGocciaSyntaxError.Create('Computed pattern properties require a value pattern',
          CursorLine, CursorColumn, FFileName, FSourceLines,
          SSuggestComputedPropertyNeedsValue)
      else if not CanUseShorthand then
        raise TGocciaSyntaxError.Create('Object pattern shorthand requires an identifier property name',
          Previous.StartLine, Previous.Column, FFileName, FSourceLines,
          'Use a ":" value pattern for string, numeric, or keyword property names')
      else
        Pattern := TGocciaValueMatchPattern.Create(
          TGocciaIdentifierExpression.Create(Key, Previous.Span),
          Previous.Span);

      Properties.Add(TGocciaObjectMatchProperty.Create(Key, Pattern, IsComputed,
        KeyExpression));

      if not Match(gttComma) then
        Break;
    end;

    Consume(gttRightBrace, 'Expected "}" after object pattern',
      SSuggestCloseObject);
  except
    Properties.Free;
    raise;
  end;
  Result := TGocciaObjectMatchPattern.Create(Properties, RestPattern,
    SourceSpanAtPosition(ALine, AColumn));
end;

function TGocciaParser.ParsePatternValueExpression: TGocciaExpression;
var
  Token: TGocciaToken;
  PropertyName: string;
  KeyExpression: TGocciaExpression;
begin
  Result := Primary;
  while True do
  begin
    if Match(gttDot) then
    begin
      if Check(gttHash) then
      begin
        Token := Previous;
        Advance;
        Consume(gttIdentifier, 'Expected private field name after "#"',
          SSuggestPrivateFieldMustFollow);
        PropertyName := Previous.Lexeme;
        RecordPrivateNameReference(PropertyName, Previous.StartLine, Previous.Column);
        Result := TGocciaPrivateMemberExpression.Create(Result, PropertyName,
          Token.Span);
        CountChainLink;
        Continue;
      end;

      if IsIdentifierNameToken(AskedTokenType) then
        Token := Advance
      else
        raise TGocciaSyntaxError.Create('Expected property name after "."',
          CursorLine, CursorColumn, FFileName, FSourceLines,
          SSuggestPropertyNameIdentifier);
      PropertyName := Token.Lexeme;
      Result := TGocciaMemberExpression.Create(Result, PropertyName, False,
        Token.Span, False);
    end
    else if Match(gttLeftBracket) then
    begin
      Token := Previous;
      KeyExpression := Expression;
      Consume(gttRightBracket, 'Expected "]" after computed member expression',
        SSuggestCloseBracketComputedProperty);
      Result := TGocciaMemberExpression.Create(Result, KeyExpression,
        Token.Span);
    end
    else
      Break;
    CountChainLink;
  end;
end;

procedure TGocciaParser.CollectMatchPatternBindings(
  const APattern: TGocciaMatchPattern;
  const ANames: TOrderedStringMap<TGocciaDeclarationType>);
var
  I: Integer;
  BindingPattern: TGocciaBindingMatchPattern;
  AsPattern: TGocciaAsMatchPattern;
  OrPattern: TGocciaOrMatchPattern;
  First, Current: TOrderedStringMap<TGocciaDeclarationType>;
  Pair: TOrderedStringMap<TGocciaDeclarationType>.TKeyValuePair;
  CurrentKind: TGocciaDeclarationType;

  function FindBinding(const AMap: TOrderedStringMap<TGocciaDeclarationType>;
    const AName: string; out AKind: TGocciaDeclarationType): Boolean;
  var
    Probes: Integer;
  begin
    if Assigned(FCompileProfile) then
    begin
      Result := AMap.TryGetValueWithProbes(AName, AKind, Probes);
      FCompileProfile.CountLookup(ccBindingNameLookups, ccBindingNameProbes, Probes);
    end
    else
      Result := AMap.TryGetValue(AName, AKind);
  end;

  procedure AddBinding(const AName: string; const AKind: TGocciaDeclarationType;
    const ALine, AColumn: Integer);
  var
    ExistingKind: TGocciaDeclarationType;
  begin
    if FindBinding(ANames, AName, ExistingKind) then
      raise TGocciaSyntaxError.Create('Duplicate binding in pattern',
        ALine, AColumn, FFileName, FSourceLines,
        'Use a distinct binding name in this pattern');
    ANames.Add(AName, AKind);
  end;

  procedure MergeBindings(const ASource: TOrderedStringMap<TGocciaDeclarationType>;
    const ALine, AColumn: Integer);
  var
    Entry: TOrderedStringMap<TGocciaDeclarationType>.TKeyValuePair;
  begin
    for Entry in ASource do
      AddBinding(Entry.Key, Entry.Value, ALine, AColumn);
  end;

begin
  if not Assigned(APattern) then
    Exit;
  // A level takes more stack here than in the parse of a `not`, which has
  // already let the pattern through.
  if NativeStackPosition < NativeStackWalkLimit then
    RaiseNestingLimitExceeded;

  if APattern is TGocciaBindingMatchPattern then
  begin
    BindingPattern := TGocciaBindingMatchPattern(APattern);
    AddBinding(BindingPattern.Name, BindingPattern.DeclarationType,
      APattern.Line, APattern.Column);
  end
  else if APattern is TGocciaAsMatchPattern then
  begin
    AsPattern := TGocciaAsMatchPattern(APattern);
    CollectMatchPatternBindings(AsPattern.Pattern, ANames);
    AddBinding(AsPattern.Name, AsPattern.DeclarationType,
      APattern.Line, APattern.Column);
  end
  else if APattern is TGocciaArrayMatchPattern then
  begin
    for I := 0 to TGocciaArrayMatchPattern(APattern).Elements.Count - 1 do
      CollectMatchPatternBindings(TGocciaArrayMatchPattern(APattern).Elements[I], ANames);
    CollectMatchPatternBindings(TGocciaArrayMatchPattern(APattern).RestPattern, ANames);
  end
  else if APattern is TGocciaObjectMatchPattern then
  begin
    for I := 0 to TGocciaObjectMatchPattern(APattern).Properties.Count - 1 do
      CollectMatchPatternBindings(TGocciaObjectMatchPattern(APattern).Properties[I].Pattern, ANames);
    CollectMatchPatternBindings(TGocciaObjectMatchPattern(APattern).RestPattern, ANames);
  end
  else if APattern is TGocciaExtractorMatchPattern then
  begin
    for I := 0 to TGocciaExtractorMatchPattern(APattern).Arguments.Count - 1 do
      CollectMatchPatternBindings(TGocciaExtractorMatchPattern(APattern).Arguments[I], ANames);
    CollectMatchPatternBindings(TGocciaExtractorMatchPattern(APattern).RestPattern, ANames);
  end
  else if APattern is TGocciaAndMatchPattern then
  begin
    for I := 0 to TGocciaAndMatchPattern(APattern).Patterns.Count - 1 do
      CollectMatchPatternBindings(TGocciaAndMatchPattern(APattern).Patterns[I], ANames);
  end
  else if APattern is TGocciaOrMatchPattern then
  begin
    OrPattern := TGocciaOrMatchPattern(APattern);
    First := TOrderedStringMap<TGocciaDeclarationType>.Create;
    try
      if OrPattern.Patterns.Count > 0 then
        CollectMatchPatternBindings(OrPattern.Patterns[0], First);

      for I := 1 to OrPattern.Patterns.Count - 1 do
      begin
        Current := TOrderedStringMap<TGocciaDeclarationType>.Create;
        try
          CollectMatchPatternBindings(OrPattern.Patterns[I], Current);
          if Current.Count <> First.Count then
            raise TGocciaSyntaxError.Create('"or" pattern alternatives must bind the same names',
              APattern.Line, APattern.Column, FFileName, FSourceLines,
              'Bind the same names with the same declaration kind in every alternative');
          for Pair in First do
          begin
            if not FindBinding(Current, Pair.Key, CurrentKind) or
               (CurrentKind <> Pair.Value) then
              raise TGocciaSyntaxError.Create('"or" pattern alternatives must bind the same names',
                APattern.Line, APattern.Column, FFileName, FSourceLines,
                'Bind the same names with the same declaration kind in every alternative');
          end;
        finally
          Current.Free;
        end;
      end;

      MergeBindings(First, APattern.Line, APattern.Column);
    finally
      First.Free;
    end;
  end
  else if APattern is TGocciaNotMatchPattern then
  begin
    First := TOrderedStringMap<TGocciaDeclarationType>.Create;
    try
      CollectMatchPatternBindings(TGocciaNotMatchPattern(APattern).Pattern, First);
      if First.Count > 0 then
        raise TGocciaSyntaxError.Create('"not" patterns cannot contain bindings',
          APattern.Line, APattern.Column, FFileName, FSourceLines,
          'Move bindings outside the "not" pattern');
    finally
      First.Free;
    end;
  end;
end;

procedure TGocciaParser.ValidateMatchPatternEarlyErrors(
  const APattern: TGocciaMatchPattern);
var
  Names: TOrderedStringMap<TGocciaDeclarationType>;
begin
  Names := TOrderedStringMap<TGocciaDeclarationType>.Create;
  try
    CollectMatchPatternBindings(APattern, Names);
  finally
    Names.Free;
  end;
end;

function TGocciaParser.ArrayLiteral: TGocciaExpression;
var
  Elements: TObjectList<TGocciaExpression>;
  Line, Column: Integer;
  RestThenComma: Boolean;
  SpreadSpan: TGocciaSourceSpan;
begin
  RestThenComma := False;
  Line := Previous.StartLine;
  Column := Previous.Column;
  Elements := TObjectList<TGocciaExpression>.Create(True);
  try
    while not Check(gttRightBracket) and not IsAtEnd do
    begin
      // Check for holes (consecutive commas or leading comma)
      if Check(gttComma) then
      begin
        // This is a hole in the array
        Elements.Add(TGocciaHoleExpression.Create(Peek.Span));
      end
      else if Match(gttSpread) then
      begin
        // Spread expression: ...array. The span of the `...` is read before
        // the argument is parsed: Pascal does not fix the order a call's
        // arguments are evaluated, and after the parse Previous is the
        // argument's last token.
        SpreadSpan := Previous.Span;
        Elements.Add(TGocciaSpreadExpression.Create(AssignmentAllowIn,
          SpreadSpan));
        if Check(gttComma) then
          RestThenComma := True;
      end
      else
      begin
        // Regular expression
        Elements.Add(AssignmentAllowIn);
      end;

      if not Match(gttComma) then
        Break;
    end;

    Consume(gttRightBracket, 'Expected "]" after array elements',
      SSuggestCloseBracketArray);
  except
    Elements.Free;
    raise;
  end;
  Result := TGocciaArrayExpression.Create(Elements, SourceSpanAtPosition(Line, Column));
  TGocciaArrayExpression(Result).RestFollowedByComma := RestThenComma;
end;

// ES2026 §15.4 / §15.5 / §15.6 / §15.8 MethodDefinition:
// `async`, `*`, and `async *` begin a method, so a parameter list (or a
// TypeScript type parameter list on a class method) must follow its name.
procedure TGocciaParser.EnsureMethodParameterList(
  const AAllowTypeParameters: Boolean);
begin
  if CheckWithLexicalGoal(gttLeftParen, glgInputElementDiv) or
     (AAllowTypeParameters and
      CheckWithLexicalGoal(gttLess, glgInputElementDiv)) then
    Exit;
  raise TGocciaSyntaxError.Create('Expected "(" after a method name',
    CursorLine, CursorColumn, FFileName, FSourceLines,
    SSuggestOpenParenMethodParameterList);
end;

function TGocciaParser.ObjectLiteral: TGocciaExpression;
var
  Properties: TGocciaExpressionMap;
  PropertyOrder: TStringList;
  ComputedProperties: THashMap<TGocciaExpression, TGocciaExpression>;
  ComputedPropertiesInOrder: TArray<TPair<TGocciaExpression, TGocciaExpression>>;
  PropertySourceOrder: TArray<TGocciaPropertySourceOrder>;
  Getters: TGocciaGetterExpressionMap;
  Setters: TGocciaSetterExpressionMap;
  Key: string;
  KeyExpression: TGocciaExpression;
  Value: TGocciaExpression;
  Line, Column: Integer;
  NumericValue: Double;
  IsComputed: Boolean;
  IsGetter, IsSetter: Boolean;
  IsColonProperty: Boolean;
  IsAsync: Boolean;
  IsGenerator: Boolean;
  CanBeShorthand: Boolean;
  MethodFunction: TGocciaFunctionExpression;
  GetterExpression: TGocciaGetterExpression;
  SetterExpression: TGocciaSetterExpression;
  ComputedCount, SourceOrderCount: Integer;
  MemberStartLine, MemberStartColumn: Integer;
  MemberStartOffset: Integer;
  KeyIdentifier: TGocciaExpression;
  KeyRange: TGocciaASTPartRange;
  AssignSpan, SpreadSpan: TGocciaSourceSpan;
  RestThenComma: Boolean;
begin
  RestThenComma := False;
  Line := Previous.StartLine;
  Column := Previous.Column;
  Properties := TGocciaExpressionMap.Create;
  PropertyOrder := TStringList.Create;
  PropertyOrder.Duplicates := dupIgnore;
  ComputedProperties := THashMap<TGocciaExpression, TGocciaExpression>.Create;
  Getters := TGocciaGetterExpressionMap.Create;
  Setters := TGocciaSetterExpressionMap.Create;

  // Initialize source order tracking
  ComputedCount := 0;
  SourceOrderCount := 0;
  SetLength(ComputedPropertiesInOrder, 0);
  SetLength(PropertySourceOrder, 0);

  try
    while not Check(gttRightBrace) and not IsAtEnd do
    begin
      IsComputed := False;
      IsGetter := False;
      IsSetter := False;
      IsColonProperty := False;
      IsAsync := False;
      IsGenerator := False;
      CanBeShorthand := False;
      // No expression starts where a member does: a spread's starts after its
      // `...`. A `/` there is an operator (AsksAsOperator).
      EnsureToken(FCurrent, glgInputElementDiv);
      MemberStartLine := Peek.StartLine;
      MemberStartColumn := Peek.Column;
      MemberStartOffset := Peek.Span.StartOffset;
      KeyRange.StartOffset := 0;
      KeyRange.EndOffset := 0;

      // Check for async method syntax. ES2026 §15.8 / §15.6: AsyncMethod and
      // AsyncGeneratorMethod are `async [no LineTerminator here] ...`; after a
      // line break, or before `:`, `(`, `,`, `}`, or `=` (ES2026 §13.2.5
      // CoverInitializedName), `async` is a property name.
      // No expression starts after it either, so the token after it is read
      // under the Div goal and kept: a `/` there is the method name that is
      // missing, as a `+` is (#3438).
      if CheckUnescapedIdentifierKeyword(KEYWORD_ASYNC) and
         not CheckNextWithLexicalGoal(gttColon, glgInputElementDiv) and
         not CheckNextWithLexicalGoal(gttComma, glgInputElementDiv) and
         not CheckNextWithLexicalGoal(gttRightBrace, glgInputElementDiv) and
         not CheckNextWithLexicalGoal(gttLeftParen, glgInputElementDiv) and
         not CheckNextWithLexicalGoal(gttAssign, glgInputElementDiv) and
         (FCurrent + 1 < FTokens.Count) and
         not HasLineTerminatorBetween(Peek, FTokens[FCurrent + 1]) then
      begin
        Advance;
        IsAsync := True;
      end;

      // ES2026 §15.4 / §15.6 / §15.8: after `async`, the member is a method,
      // so `get` and `set` are property names rather than accessor prefixes.
      // Without `async`, `get` or `set` is itself the property name when the
      // next token is `:`, `(`, `,`, `}`, or `=` (ES2026 §13.2.5
      // CoverInitializedName); before any other token it starts an accessor.
      if not IsAsync and CheckUnescapedIdentifierKeyword(KEYWORD_GET) and not CheckNext(gttColon) and not CheckNext(gttLeftParen) and not CheckNext(gttComma) and not CheckNext(gttRightBrace) and not CheckNext(gttAssign) then
      begin
        Advance;
        IsGetter := True;
      end
      else if not IsAsync and CheckUnescapedIdentifierKeyword(KEYWORD_SET) and not CheckNext(gttColon) and not CheckNext(gttLeftParen) and not CheckNext(gttComma) and not CheckNext(gttRightBrace) and not CheckNext(gttAssign) then
      begin
        Advance;
        IsSetter := True;
      end;

      // Generator method syntax: *methodName() { ... } or async *methodName() { ... }
      if Check(gttStar) then
      begin
        if IsGetter or IsSetter then
          raise TGocciaSyntaxError.Create('Accessor methods cannot be generator methods',
            CursorLine, CursorColumn, FFileName, FSourceLines,
            'Remove the "*" from the getter or setter declaration');
        Advance;
        IsGenerator := True;
      end;

      // Handle spread syntax: ...obj
      // ES2026 §13.2.5, §15.4: `async`, `*`, `get` and `set` begin a
      // MethodDefinition, whose ClassElementName cannot be `...`.
      if not IsAsync and not IsGenerator and not IsGetter and not IsSetter and
         Match(gttSpread) then
      begin
        // Create a spread expression. Its span starts at the `...`, where
        // the member starts. The span ends at the last token read, so it is
        // taken before the argument is parsed.
        SpreadSpan := SourceSpanAtPosition(MemberStartLine, MemberStartColumn);
        KeyExpression := TGocciaSpreadExpression.Create(AssignmentAllowIn,
          SpreadSpan);
        ComputedProperties.Add(KeyExpression, nil); // nil value for spread

        // Track in source order
        Inc(ComputedCount);
        SetLength(ComputedPropertiesInOrder, ComputedCount);
        ComputedPropertiesInOrder[ComputedCount - 1].Key := KeyExpression;
        ComputedPropertiesInOrder[ComputedCount - 1].Value := nil;

        Inc(SourceOrderCount);
        SetLength(PropertySourceOrder, SourceOrderCount);
        PropertySourceOrder[SourceOrderCount - 1].PropertyType := pstComputed;
        PropertySourceOrder[SourceOrderCount - 1].ComputedIndex := ComputedCount - 1;
        PropertySourceOrder[SourceOrderCount - 1].StaticKey := '';
        PropertySourceOrder[SourceOrderCount - 1].Expression := nil;
        PropertySourceOrder[SourceOrderCount - 1].StartOffset :=
          MemberStartOffset;
        PropertySourceOrder[SourceOrderCount - 1].EndOffset :=
          Previous.Span.EndOffset;

        // For spread expressions, no further processing is needed
        if not Match(gttComma) then
          Break;
        RestThenComma := True;
        Continue;
      end
      else if Match(gttLeftBracket) then
      begin
        // Computed property name: [expr]: value
        IsComputed := True;
        KeyExpression := AssignmentAllowIn;
        Consume(gttRightBracket, 'Expected "]" after computed property name',
          SSuggestCloseBracketComputedPropertyName);
      end
      else if Check(gttString) then
        Key := AdvanceStringLiteral.Lexeme
      else if Check(gttIdentifier) then
      begin
        Key := Advance.Lexeme;
        CanBeShorthand := True;
      end
      else if Check(gttNumber) then
      begin
        // Convert numeric literals to their decimal string representation
        NumericValue := ConvertNumberLiteral(Advance.Lexeme);
        Key := NumberToString(NumericValue);
      end
      else if Check(gttBigInt) then
        Key := ConvertBigIntLiteralName(Advance.Lexeme)
      else if Match([gttIf, gttElse, gttConst, gttLet, gttClass, gttEnum, gttExtends, gttNew, gttThis, gttSuper, gttStatic,
                     gttReturn, gttFor, gttWhile, gttDo, gttSwitch, gttCase, gttDefault, gttBreak, gttContinue,
                     gttThrow, gttTry, gttCatch, gttFinally, gttImport, gttExport, gttFrom, gttAs,
                     gttTrue, gttFalse, gttNull, gttTypeof, gttVoid, gttInstanceof, gttIn, gttDelete, gttVar, gttWith,
                     gttFunction]) then
      begin
        Key := Previous.Lexeme;  // Reserved words are allowed as property names
        CanBeShorthand := (Previous.TokenType in [gttAs, gttFrom, gttStatic]) or
          ((Previous.TokenType = gttLet) and EffectiveNonStrictModeEnabled);
      end
      else
        RaiseSyntaxErrorAtCursor('Expected property name',
          SSuggestPropertyKeysFormat);

      // The key is the token just consumed; `get`, `async` and `*` before it
      // are not part of it.
      if not IsComputed then
        KeyRange := KeyRangeAtPrevious(False);

      // ES2026 §13.2.5 / §15.4: an `async` or `*` prefix makes a method: a
      // parameter list must follow the key.
      if IsAsync or IsGenerator then
        EnsureMethodParameterList(False);

      // Handle getter/setter syntax
      if IsGetter then
      begin
        GetterExpression := ParseGetterExpression;
        GetterExpression.SourceRange := ExtractSourceRangeLazy(MemberStartLine,
          MemberStartColumn);

        if IsComputed then
        begin
          ComputedProperties.Add(KeyExpression, GetterExpression);

          Inc(ComputedCount);
          SetLength(ComputedPropertiesInOrder, ComputedCount);
          ComputedPropertiesInOrder[ComputedCount - 1].Key := KeyExpression;
          ComputedPropertiesInOrder[ComputedCount - 1].Value := GetterExpression;

          Inc(SourceOrderCount);
          SetLength(PropertySourceOrder, SourceOrderCount);
          PropertySourceOrder[SourceOrderCount - 1].PropertyType := pstComputedGetter;
          PropertySourceOrder[SourceOrderCount - 1].ComputedIndex := ComputedCount - 1;
          PropertySourceOrder[SourceOrderCount - 1].StaticKey := '';
          PropertySourceOrder[SourceOrderCount - 1].Expression := nil;
        end
        else
        begin
          Getters.Add(Key, GetterExpression);

          // Track in source order
          Inc(SourceOrderCount);
          SetLength(PropertySourceOrder, SourceOrderCount);
          PropertySourceOrder[SourceOrderCount - 1].PropertyType := pstGetter;
          PropertySourceOrder[SourceOrderCount - 1].StaticKey := Key;
          PropertySourceOrder[SourceOrderCount - 1].ComputedIndex := -1;
          PropertySourceOrder[SourceOrderCount - 1].Expression := nil;
          PropertySourceOrder[SourceOrderCount - 1].Accessor := GetterExpression;
        end;
      end
      else if IsSetter then
      begin
        SetterExpression := ParseSetterExpression;
        SetterExpression.SourceRange := ExtractSourceRangeLazy(MemberStartLine,
          MemberStartColumn);

        if IsComputed then
        begin
          ComputedProperties.Add(KeyExpression, SetterExpression);

          Inc(ComputedCount);
          SetLength(ComputedPropertiesInOrder, ComputedCount);
          ComputedPropertiesInOrder[ComputedCount - 1].Key := KeyExpression;
          ComputedPropertiesInOrder[ComputedCount - 1].Value := SetterExpression;

          Inc(SourceOrderCount);
          SetLength(PropertySourceOrder, SourceOrderCount);
          PropertySourceOrder[SourceOrderCount - 1].PropertyType := pstComputedSetter;
          PropertySourceOrder[SourceOrderCount - 1].ComputedIndex := ComputedCount - 1;
          PropertySourceOrder[SourceOrderCount - 1].StaticKey := '';
          PropertySourceOrder[SourceOrderCount - 1].Expression := nil;
        end
        else
        begin
          Setters.Add(Key, SetterExpression);

          // Track in source order
          Inc(SourceOrderCount);
          SetLength(PropertySourceOrder, SourceOrderCount);
          PropertySourceOrder[SourceOrderCount - 1].PropertyType := pstSetter;
          PropertySourceOrder[SourceOrderCount - 1].StaticKey := Key;
          PropertySourceOrder[SourceOrderCount - 1].ComputedIndex := -1;
          PropertySourceOrder[SourceOrderCount - 1].Expression := nil;
          PropertySourceOrder[SourceOrderCount - 1].Accessor := SetterExpression;
        end;
      end
      // Check for method shorthand syntax: methodName() { ... } or [expr]() { ... }
      else if Check(gttLeftParen) then
      begin
        MethodFunction := TGocciaFunctionExpression(ParseFunctionBodyExpression(
          MemberStartLine, MemberStartColumn, IsAsync, IsGenerator, False, True));
        ValidateParameterEarlyErrors(MethodFunction.Parameters,
          MemberStartLine, MemberStartColumn, True, False, False);
        MethodFunction.SourceRange := ExtractSourceRangeLazy(
          MemberStartLine, MemberStartColumn);
        if IsAsync then
          MethodFunction.IsAsync := True;
        MethodFunction.IsGenerator := IsGenerator;
        MethodFunction.HasOwnPrototype := IsGenerator;
        Value := TGocciaObjectMethodDefinition.Create(
          MethodFunction, SourceSpanAtPosition(MemberStartLine, MemberStartColumn));
      end
      else
      begin
        // Check for shorthand property syntax: { name } means { name: name }
        if Check(gttColon) then
        begin
          // Regular property: key: value
          Consume(gttColon, 'Expected ":" after property key',
            SSuggestAddColonPropertyValue);
          IsColonProperty := True;
          Value := AssignmentAllowIn;
        end
              else
        begin
          // Shorthand property: { name } means { name: name }
          // Also handle default values in shorthand: { name = defaultValue }
          if IsComputed then
            RaiseSyntaxErrorAtCursor('Computed property names require a value',
              SSuggestComputedPropertyNeedsValue);
          if not CanBeShorthand then
            raise TGocciaSyntaxError.Create(
              'Object shorthand properties require an identifier',
              MemberStartLine, MemberStartColumn, FFileName, FSourceLines);
          // ES2026 13.2.5.1: the shorthand is an IdentifierReference, so an
          // escaped reserved word such as \u0064ebugger is a SyntaxError
          if Previous.TokenType = gttIdentifier then
            ValidateIdentifierReference(Previous);

          Value := TGocciaIdentifierExpression.Create(Key, Previous.Span);

          // Check for default value in shorthand property
          if Match(gttAssign) then
          begin
            // This creates an assignment expression for use in destructuring patterns
            KeyIdentifier := Value;
            // Read before the default is parsed: a call's arguments have no
            // fixed evaluation order (see ArrayLiteral).
            AssignSpan := Previous.Span;
            Value := TGocciaAssignmentExpression.Create(Key, AssignmentAllowIn,
              AssignSpan);
            TGocciaAssignmentExpression(Value).Target := KeyIdentifier;
          end;
        end;
      end;

          if not IsGetter and not IsSetter then
      begin
        if IsComputed then
        begin
          // Store computed properties separately - they'll be evaluated at runtime
          ComputedProperties.Add(KeyExpression, Value);

          // Track in source order
          Inc(ComputedCount);
          SetLength(ComputedPropertiesInOrder, ComputedCount);
          ComputedPropertiesInOrder[ComputedCount - 1].Key := KeyExpression;
          ComputedPropertiesInOrder[ComputedCount - 1].Value := Value;

          Inc(SourceOrderCount);
          SetLength(PropertySourceOrder, SourceOrderCount);
          PropertySourceOrder[SourceOrderCount - 1].PropertyType := pstComputed;
          PropertySourceOrder[SourceOrderCount - 1].ComputedIndex := ComputedCount - 1;
          PropertySourceOrder[SourceOrderCount - 1].StaticKey := '';
          PropertySourceOrder[SourceOrderCount - 1].Expression := nil;
        end
        else
        begin
          // JavaScript allows duplicate keys - last one wins
          if Properties.ContainsKey(Key) then
          begin
            Properties[Key] := Value;
          end
          else
          begin
            Properties.Add(Key, Value);
            PropertyOrder.Add(Key); // Track insertion order
          end;

          // Track in source order
          Inc(SourceOrderCount);
          SetLength(PropertySourceOrder, SourceOrderCount);
          PropertySourceOrder[SourceOrderCount - 1].PropertyType := pstStatic;
          PropertySourceOrder[SourceOrderCount - 1].StaticKey := Key;
          PropertySourceOrder[SourceOrderCount - 1].ComputedIndex := -1;
          PropertySourceOrder[SourceOrderCount - 1].Expression := Value;
          PropertySourceOrder[SourceOrderCount - 1].UsesColonSyntax :=
            IsColonProperty;
        end;
      end;

      PropertySourceOrder[SourceOrderCount - 1].StartOffset :=
        MemberStartOffset;
      PropertySourceOrder[SourceOrderCount - 1].EndOffset :=
        Previous.Span.EndOffset;
      if not IsComputed then
        PropertySourceOrder[SourceOrderCount - 1].Key := KeyRange;

      if not Match(gttComma) then
        Break;
    end;

    Consume(gttRightBrace, 'Expected "}" after object properties',
      SSuggestCloseObject);
    Result := TGocciaObjectExpression.Create(Properties, PropertyOrder, ComputedProperties, ComputedPropertiesInOrder, Getters, Setters, PropertySourceOrder, SourceSpanAtPosition(Line, Column));
    TGocciaObjectExpression(Result).RestFollowedByComma := RestThenComma;
  except
    { The members belong to the arena; the containers are this method's
      until the node takes them. }
    Properties.Free;
    PropertyOrder.Free;
    ComputedProperties.Free;
    Getters.Free;
    Setters.Free;
    raise;
  end;
  { The node copies the insertion order. }
  PropertyOrder.Free;
end;

function TGocciaParser.ParseParameterList: TGocciaParameterArray;
var
  ThisParameter: TGocciaTypeRangeArray;
begin
  Result := ParseParameterList(ThisParameter);
end;

function TGocciaParser.ParseParameterList(
  out AThisParameter: TGocciaTypeRangeArray): TGocciaParameterArray;
var
  ThisTypeRanges: TGocciaTypeRangeArray;
  ThisStart: Integer;
  ParamCount: Integer;
  ParamName: string;
  DefaultValue: TGocciaExpression;
  Pattern: TGocciaDestructuringPattern;
  SavedAllowInExpression: Boolean;
  SavedParameterListFunctionDepth: Integer;
begin
  SavedAllowInExpression := FAllowInExpression;
  FAllowInExpression := True;
  SavedParameterListFunctionDepth := FParameterListFunctionDepth;
  FParameterListFunctionDepth := FFunctionDepth;
  try
    ParamCount := 0;

    // A TypeScript `this` parameter, first in the list, only types `this`
    // inside the function; it is not a parameter at run time, so it is read
    // as type syntax. It is kept only as a type, a Parameter part holding
    // its annotation, for the expression view.
    AThisParameter := nil;
    if Check(gttThis) and CheckNext(gttColon) then
    begin
      ThisStart := Peek.Span.StartOffset;
      Advance;
      Advance;
      CollectTypeAnnotation([gttRightParen, gttComma], '', '', False, True,
        ThisTypeRanges);
      if Length(ThisTypeRanges) > 0 then
      begin
        SetLength(AThisParameter, 1);
        AThisParameter[0].Kind := apkParameter;
        AThisParameter[0].StartOffset := ThisStart;
        AThisParameter[0].EndOffset := Previous.Span.EndOffset;
        AThisParameter[0].Flags := [];
        AThisParameter[0].SubtreeEnd := 1 + Length(ThisTypeRanges);
        AppendTypeRanges(AThisParameter, ThisTypeRanges);
      end;
      Match(gttComma);
    end;

    if not Check(gttRightParen) then
    begin
      repeat
      SetLength(Result, ParamCount + 1);
      Result[ParamCount].IsRest := False;
      Result[ParamCount].IsOptional := False;
      Result[ParamCount].TypeAnnotation := '';
      // No expression starts where a parameter does. A `/` there is an
      // operator (AsksAsOperator).
      EnsureToken(FCurrent, glgInputElementDiv);
      Result[ParamCount].StartOffset := Peek.Span.StartOffset;
      Result[ParamCount].Line := Peek.StartLine;
      Result[ParamCount].Column := Peek.Column;

      if Match(gttSpread) then
      begin
        if Check(gttLeftBracket) or Check(gttLeftBrace) then
        begin
          Pattern := ParsePattern;
          Result[ParamCount].Name := '';
          Result[ParamCount].IsPattern := True;
          Result[ParamCount].Pattern := Pattern;
        end
        else
        begin
          ParamName := ConsumeVarBindingName('Expected parameter name after "..."',
            SSuggestProvideRestParameterName).Lexeme;
          Result[ParamCount].Name := ParamName;
          Result[ParamCount].IsPattern := False;
          Result[ParamCount].Pattern := nil;
        end;
        Result[ParamCount].DefaultValue := nil;
        Result[ParamCount].IsRest := True;
        if Check(gttColon) then
        begin
          Advance;
          Result[ParamCount].TypeAnnotation := CollectTypeAnnotation([gttRightParen, gttComma], '', '', False, True,
            Result[ParamCount].TypeRanges);
        end;
        Result[ParamCount].EndOffset := Previous.Span.EndOffset;
        Inc(ParamCount);
        Break;
      end
      else if Check(gttLeftBracket) or Check(gttLeftBrace) then
      begin
        Pattern := ParsePattern;
        Result[ParamCount].Pattern := Pattern;
        Result[ParamCount].IsPattern := True;
        Result[ParamCount].Name := '';

        if Check(gttColon) then
        begin
          Advance;
          Result[ParamCount].TypeAnnotation := CollectTypeAnnotation([gttAssign, gttRightParen, gttComma], '', '', False, True,
            Result[ParamCount].TypeRanges);
        end;

        if Match(gttAssign) then
          Result[ParamCount].DefaultValue := Assignment
        else
          Result[ParamCount].DefaultValue := nil;
      end
      else
      begin
        ParamName := ConsumeVarBindingName('Expected parameter name',
          SSuggestProvideParameterName).Lexeme;
        Result[ParamCount].Name := ParamName;
        Result[ParamCount].IsPattern := False;
        Result[ParamCount].Pattern := nil;

        if Check(gttQuestion) then
        begin
          Advance;
          Result[ParamCount].IsOptional := True;
        end;

        if Check(gttColon) then
        begin
          Advance;
          Result[ParamCount].TypeAnnotation := CollectTypeAnnotation([gttAssign, gttRightParen, gttComma], '', '', False, True,
            Result[ParamCount].TypeRanges);
        end;

        if Match(gttAssign) then
          Result[ParamCount].DefaultValue := Assignment
        else
          Result[ParamCount].DefaultValue := nil;
      end;

        Result[ParamCount].EndOffset := Previous.Span.EndOffset;
        Inc(ParamCount);
      until not Match(gttComma) or Check(gttRightParen);
    end;

    SetLength(Result, ParamCount);
  finally
    FAllowInExpression := SavedAllowInExpression;
    FParameterListFunctionDepth := SavedParameterListFunctionDepth;
  end;
end;

// ParseGetterExpression: a method's body allows super.x
// AAllowSignature: an abstract accessor, whose header may end with no body.
// It then returns nil, as ClassMethod does for an overload signature.
function TGocciaParser.ParseGetterExpression(
  const AAllowSignature: Boolean): TGocciaGetterExpression;
var
  SavedSuperPropertyAllowed: Boolean;
begin
  SavedSuperPropertyAllowed := FSuperPropertyAllowed;
  FSuperPropertyAllowed := True;
  try
    Result := ParseGetterExpressionImpl(AAllowSignature);
  finally
    FSuperPropertyAllowed := SavedSuperPropertyAllowed;
  end;
end;

// Whether a class member's header ends here without a body: a method's
// overload signature, or an abstract method or accessor. Consumes its ';'.
function TGocciaParser.ClassMemberSignatureEnds: Boolean;
begin
  Result := Check(gttSemicolon) or Check(gttRightBrace) or IsAtEnd or
    (FAutomaticSemicolonInsertion and HasLineTerminatorBeforePeek and
     not Check(gttLeftBrace));
  if Result then
    Match(gttSemicolon);
end;

function TGocciaParser.ParseGetterExpressionImpl(
  const AAllowSignature: Boolean): TGocciaGetterExpression;
var
  Line, Column: Integer;
  ReturnType: TGocciaTypeRangeArray;
  GetterReturnType: string;
  GetterSpan: TGocciaSourceSpan;
  SavedActiveLabels, SavedActiveIterationLabels: TUnicodeStringList;
  SavedDirectLabelStart: Integer;
  SavedInAsyncFunction, SavedInGeneratorFunction: Integer;
  OuterDirectEvalUsage: TGocciaDirectEvalUsage;
begin
  Line := Previous.StartLine;
  Column := Previous.Column;
  if not CheckWithLexicalGoal(gttLeftParen, glgInputElementDiv) then
    RaiseSyntaxErrorAtCursor('Expected "(" after getter name',
      SSuggestOpenParenGetterParameterList);
  Advance;
  Consume(gttRightParen, 'Getters cannot have parameters',
    SSuggestGetterNoParameters);
  GetterReturnType := '';
  ReturnType := nil;
  if Check(gttColon) then
  begin
    Advance;
    if AAllowSignature then
      GetterReturnType := CollectTypeAnnotation([gttLeftBrace, gttSemicolon,
        gttRightBrace], '', '', True, True, ReturnType)
    else
      GetterReturnType := CollectTypeAnnotation([gttLeftBrace], '', '', True,
        True, ReturnType);
  end;
  if AAllowSignature and ClassMemberSignatureEnds then
    Exit(nil);
  Consume(gttLeftBrace, 'Expected "{" before getter body',
    SSuggestOpenBraceGetterBody);
  SavedInAsyncFunction := FInAsyncFunction;
  SavedInGeneratorFunction := FInGeneratorFunction;
  Inc(FFunctionDepth);
  if Assigned(FCompileProfile) then
    BeginProfiledFunction(Line, Column);
  FInAsyncFunction := 0;
  FInGeneratorFunction := 0;
  EnterFunctionLabelScope(SavedActiveLabels, SavedActiveIterationLabels,
    SavedDirectLabelStart);
  OuterDirectEvalUsage := EnterDirectEvalScope;
  try
    // Taken before the body is parsed: the span ends at the last token read.
    GetterSpan := SourceSpanAtPosition(Line, Column);
    Result := TGocciaGetterExpression.Create(ParseFunctionBodyBlock,
      GetterSpan);
    Result.DirectEvalUsage := FDirectEvalUsage;
    Result.ReturnType := GetterReturnType;
    Result.AddTypeRanges(ReturnType);
  finally
    LeaveDirectEvalScope(OuterDirectEvalUsage);
    LeaveFunctionLabelScope(SavedActiveLabels, SavedActiveIterationLabels,
      SavedDirectLabelStart);
    FInGeneratorFunction := SavedInGeneratorFunction;
    FInAsyncFunction := SavedInAsyncFunction;
    Dec(FFunctionDepth);
    if Assigned(FCompileProfile) then
      EndProfiledFunction;
  end;
end;

// TC39 proposal-decorators, ClassFieldDefinitionEvaluation for
// `accessor ClassElementName Initializer?`: the value lives in "a new Private
// Name whose [[Description]] is" the name followed by " accessor storage". A
// space keeps the name out of reach of any source text, and the element index
// keeps two accessors of the same name apart. ':' and '$' delimit the parts of
// a bytecode private key, so a name containing either is left out.
function TGocciaParser.AutoAccessorStorageName(const AMemberName: string;
  const AIsComputed: Boolean; const AElementIndex: Integer): string;
begin
  if AIsComputed or (AMemberName = '') or (Pos(':', AMemberName) > 0) or
     (Pos('$', AMemberName) > 0) then
    Result := IntToStr(AElementIndex) + ' accessor storage'
  else
    Result := AMemberName + ' accessor storage ' + IntToStr(AElementIndex);
end;

// MakeAutoAccessorGetter: `get name() { return this.#storage; }`. PrivateGet
// throws TypeError on a receiver without the storage. The node has no source
// text, so Function.prototype.toString gives the built-in form the proposal's
// CreateBuiltinFunction calls for.
function TGocciaParser.BuildAutoAccessorGetter(const AStorageName: string;
  const ALine, AColumn: Integer): TGocciaGetterExpression;
var
  Span: TGocciaSourceSpan;
  Statements: TObjectList<TGocciaASTNode>;
begin
  Span := SourceSpanAtPosition(ALine, AColumn);
  Statements := TObjectList<TGocciaASTNode>.Create(True);
  Statements.Add(TGocciaReturnStatement.Create(
    TGocciaPrivateMemberExpression.Create(TGocciaThisExpression.Create(Span),
      AStorageName, Span), Span));
  Result := TGocciaGetterExpression.Create(
    TGocciaBlockStatement.Create(Statements, Span), Span);
end;

// MakeAutoAccessorSetter: `set name(value) { this.#storage = value; }`.
function TGocciaParser.BuildAutoAccessorSetter(const AStorageName: string;
  const ALine, AColumn: Integer): TGocciaSetterExpression;
var
  Span: TGocciaSourceSpan;
  Statements: TObjectList<TGocciaASTNode>;
begin
  Span := SourceSpanAtPosition(ALine, AColumn);
  Statements := TObjectList<TGocciaASTNode>.Create(True);
  Statements.Add(TGocciaExpressionStatement.Create(
    TGocciaPrivatePropertyAssignmentExpression.Create(
      TGocciaThisExpression.Create(Span), AStorageName,
      TGocciaIdentifierExpression.Create('value', Span), Span), Span));
  Result := TGocciaSetterExpression.Create('value',
    TGocciaBlockStatement.Create(Statements, Span), Span);
end;

// ParseSetterExpression: a method's body allows super.x
function TGocciaParser.ParseSetterExpression(
  const AAllowSignature: Boolean): TGocciaSetterExpression;
var
  SavedSuperPropertyAllowed: Boolean;
begin
  SavedSuperPropertyAllowed := FSuperPropertyAllowed;
  FSuperPropertyAllowed := True;
  try
    Result := ParseSetterExpressionImpl(AAllowSignature);
  finally
    FSuperPropertyAllowed := SavedSuperPropertyAllowed;
  end;
end;

function TGocciaParser.ParseSetterExpressionImpl(
  const AAllowSignature: Boolean): TGocciaSetterExpression;
var
  Params: TGocciaParameterArray;
  ReturnType: TGocciaTypeRangeArray;
  Body: TGocciaBlockStatement;
  SetterIsStrict: Boolean;
  Line, Column: Integer;
  SavedActiveLabels, SavedActiveIterationLabels: TUnicodeStringList;
  SavedDirectLabelStart: Integer;
  SavedInAsyncFunction, SavedInGeneratorFunction: Integer;
  OuterDirectEvalUsage: TGocciaDirectEvalUsage;
begin
  Line := Previous.StartLine;
  Column := Previous.Column;
  OuterDirectEvalUsage := EnterDirectEvalScope;
  // ES2026 §15.4 MethodDefinition: PropertySetParameterList takes neither
  // [Yield] nor [Await], so it is the setter's own code, as its body is
  SavedInAsyncFunction := FInAsyncFunction;
  SavedInGeneratorFunction := FInGeneratorFunction;
  Inc(FFunctionDepth);
  if Assigned(FCompileProfile) then
    BeginProfiledFunction(Line, Column);
  FInAsyncFunction := 0;
  FInGeneratorFunction := 0;
  try
    if not CheckWithLexicalGoal(gttLeftParen, glgInputElementDiv) then
      RaiseSyntaxErrorAtCursor('Expected "(" after setter name',
        SSuggestOpenParenSetterParameterList);
    Advance;
    if Check(gttRightParen) then
      raise TGocciaSyntaxError.Create('Setter must have exactly one parameter',
        CursorLine, CursorColumn, FFileName, FSourceLines,
        SSuggestSetterOneParameter);
    Params := ParseParameterList;
    if Length(Params) <> 1 then
      raise TGocciaSyntaxError.Create('Setter must have exactly one parameter',
        Previous.StartLine, Previous.Column, FFileName, FSourceLines,
        SSuggestSetterOneParameter);
    if Params[0].IsRest then
      raise TGocciaSyntaxError.Create('Setter parameter cannot be a rest parameter',
        Previous.StartLine, Previous.Column, FFileName, FSourceLines,
        SSuggestSetterOneParameter);
    Consume(gttRightParen, 'Expected ")" after setter parameter',
      SSuggestCloseParenSetterParameter);
    ReturnType := nil;
    if Check(gttColon) then
    begin
      Advance;
      if AAllowSignature then
        CollectTypeAnnotation([gttLeftBrace, gttSemicolon, gttRightBrace], '',
          '', True, True, ReturnType)
      else
        CollectTypeAnnotation([gttLeftBrace], '', '', True, True,
          ReturnType);
    end;
    if AAllowSignature and ClassMemberSignatureEnds then
      Exit(nil);
    Consume(gttLeftBrace, 'Expected "{" before setter body',
      SSuggestOpenBraceSetterBody);
    EnterFunctionLabelScope(SavedActiveLabels, SavedActiveIterationLabels,
      SavedDirectLabelStart);
    try
      Body := ParseFunctionBodyBlock(Params);
      SetterIsStrict := (not EffectiveNonStrictModeEnabled) or
        HasUseStrictDirective(Body);
      ValidateParameterEarlyErrors(Params, Line, Column, True, False, False,
        SetterIsStrict);
      Result := TGocciaSetterExpression.Create(Params, Body, SourceSpanAtPosition(Line, Column));
      Result.DirectEvalUsage := FDirectEvalUsage;
      Result.AddTypeRanges(ReturnType);
    finally
      LeaveFunctionLabelScope(SavedActiveLabels, SavedActiveIterationLabels,
        SavedDirectLabelStart);
    end;
  finally
    LeaveDirectEvalScope(OuterDirectEvalUsage);
    FInGeneratorFunction := SavedInGeneratorFunction;
    FInAsyncFunction := SavedInAsyncFunction;
    Dec(FFunctionDepth);
    if Assigned(FCompileProfile) then
      EndProfiledFunction;
  end;
end;

{ With AAllowSignature, a header that ends without a body — at a ';' or, under
  ASI, a line break — is a TypeScript overload signature, and the result is
  nil. Its parameters and return type are type syntax for the implementation
  that follows: they are left in FSignatureParameters and
  FSignatureTypeRanges for the expression view, and nothing runs them. }
// ParseFunctionBodyExpression: a function's body allows super.x only when it is a method (AIsMethod)
function TGocciaParser.ParseFunctionBodyExpression(const ALine, AColumn: Integer; const AIsAsync: Boolean; const AIsGenerator: Boolean; const AAllowSignature: Boolean; const AIsMethod: Boolean): TGocciaExpression;
var
  SavedSuperPropertyAllowed: Boolean;
begin
  SavedSuperPropertyAllowed := FSuperPropertyAllowed;
  FSuperPropertyAllowed := AIsMethod;
  try
    Result := ParseFunctionBodyExpressionImpl(ALine, AColumn, AIsAsync, AIsGenerator, AAllowSignature);
  finally
    FSuperPropertyAllowed := SavedSuperPropertyAllowed;
  end;
end;

function TGocciaParser.ParseFunctionBodyExpressionImpl(const ALine, AColumn: Integer; const AIsAsync: Boolean; const AIsGenerator: Boolean; const AAllowSignature: Boolean): TGocciaExpression;
var
  Parameters: TGocciaParameterArray;
  ThisParameter, ReturnType: TGocciaTypeRangeArray;
  FnReturnType: string;
  Body: TGocciaASTNode;
  FunctionIsStrict: Boolean;
  SavedActiveLabels, SavedActiveIterationLabels: TUnicodeStringList;
  SavedDirectLabelStart: Integer;
  SavedInAsyncFunction, SavedInGeneratorFunction: Integer;
  OuterDirectEvalUsage: TGocciaDirectEvalUsage;
begin
  // No expression starts after a function's name or type parameters, so a '/'
  // there is a punctuator refused at its position (#3136).
  if not CheckWithLexicalGoal(gttLeftParen, glgInputElementDiv) then
    RaiseSyntaxErrorAtCursor('Expected "(" before function parameters',
      SSuggestOpenParenMethodParameterList);
  Advance;

  SavedInAsyncFunction := FInAsyncFunction;
  SavedInGeneratorFunction := FInGeneratorFunction;
  Inc(FFunctionDepth);
  if Assigned(FCompileProfile) then
    BeginProfiledFunction(ALine, AColumn);
  FInAsyncFunction := Ord(AIsAsync);
  FInGeneratorFunction := Ord(AIsGenerator);
  OuterDirectEvalUsage := EnterDirectEvalScope;
  try
    Parameters := ParseParameterList(ThisParameter);
    Consume(gttRightParen, 'Expected ")" after parameters',
      SSuggestCloseParenParameterList);
    ValidateParameterEarlyErrors(Parameters, ALine, AColumn, False,
      AIsAsync, AIsGenerator);

    FnReturnType := '';
    ReturnType := nil;
    if Check(gttColon) then
    begin
      Advance;
      if AAllowSignature then
        FnReturnType := CollectTypeAnnotation([gttLeftBrace, gttSemicolon],
          '', '', True, True, ReturnType)
      else
        FnReturnType := CollectTypeAnnotation([gttLeftBrace], '', '', True,
          True, ReturnType);
    end;

    if AAllowSignature and (Check(gttSemicolon) or IsAtEnd or
       (FAutomaticSemicolonInsertion and HasLineTerminatorBeforePeek and
        not Check(gttLeftBrace))) then
    begin
      Match(gttSemicolon);
      FSignatureParameters := Parameters;
      FSignatureTypeRanges := ThisParameter;
      AppendTypeRanges(FSignatureTypeRanges, ReturnType);
      Exit(nil);
    end;

    Consume(gttLeftBrace, 'Expected "{" before function body',
      SSuggestOpenBraceMethodBody);

    EnterFunctionLabelScope(SavedActiveLabels, SavedActiveIterationLabels,
      SavedDirectLabelStart);
    try
      Body := ParseFunctionBodyBlock(Parameters);
      FunctionIsStrict := FStrictModeActive or HasUseStrictDirective(Body);
      ValidateParameterEarlyErrors(Parameters, ALine, AColumn,
        FunctionIsStrict, AIsAsync, AIsGenerator, FunctionIsStrict);
      Result := TGocciaFunctionExpression.Create(Parameters, Body, SourceSpanAtPosition(ALine, AColumn));
      Result.AddTypeRanges(ThisParameter);
      Result.AddTypeRanges(ReturnType);
      TGocciaFunctionExpression(Result).ReturnType := FnReturnType;
      TGocciaFunctionExpression(Result).IsAsync := AIsAsync;
      TGocciaFunctionExpression(Result).IsGenerator := AIsGenerator;
      TGocciaFunctionExpression(Result).ParsedInStrictMode := FunctionIsStrict;
      TGocciaFunctionExpression(Result).DirectEvalUsage := FDirectEvalUsage;
    finally
      LeaveFunctionLabelScope(SavedActiveLabels, SavedActiveIterationLabels,
        SavedDirectLabelStart);
    end;
  finally
    LeaveDirectEvalScope(OuterDirectEvalUsage);
    FInGeneratorFunction := SavedInGeneratorFunction;
    FInAsyncFunction := SavedInAsyncFunction;
    Dec(FFunctionDepth);
    if Assigned(FCompileProfile) then
      EndProfiledFunction;
  end;
end;

// Every caller has just consumed the opening brace, so Previous is it. Taking
// the span from there rather than from the function's own position is what
// makes a body block cover the braces and nothing else: a method's body used
// to start at its name, so slicing that range gave back the whole method
// definition rather than its body.
function TGocciaParser.ParseFunctionBodyBlock(
  const AParameters: TGocciaParameterArray): TGocciaBlockStatement;
var
  BraceLine, BraceColumn, I: Integer;
  ParameterNames: TUnicodeStringList;
  Statements: TObjectList<TGocciaASTNode>;
  Stmt: TGocciaStatement;
  SavedStrictModeActive: Boolean;
  SavedStrictModeSourceActive: Boolean;
  SavedAllowInExpression: Boolean;
  InDirectivePrologue: Boolean;
  IsUseStrict: Boolean;
  DirectiveHasForbiddenEscape: Boolean;
  PrologueHasForbiddenEscape: Boolean;
  CloseOffset, LazyId: Integer;
begin
  BraceLine := Previous.StartLine;
  BraceColumn := Previous.Column;
  if Assigned(FBodySkipper) and Assigned(FLexer) and
     FBodySkipper(FBodySkipperData, Previous.Span.StartOffset, CloseOffset, LazyId) then
  begin
    // the next token is the closing brace
    FLexer.SkipTo(CloseOffset, FCurrent);
    Consume(gttRightBrace, 'Expected "}" after function body',
      SSuggestCloseBlock);
    Exit(TGocciaLazyFunctionBody.Create(LazyId,
      SourceSpanAtPosition(BraceLine, BraceColumn)));
  end;
  SavedStrictModeActive := FStrictModeActive;
  SavedStrictModeSourceActive := FStrictModeSourceActive;
  SavedAllowInExpression := FAllowInExpression;
  FAllowInExpression := True;
  InDirectivePrologue := True;
  PrologueHasForbiddenEscape := False;
  Statements := TObjectList<TGocciaASTNode>.Create(True);
  try
    try
      while not Check(gttRightBrace) and not IsAtEnd do
      begin
        Stmt := Statement;
        Statements.Add(Stmt);
        if InDirectivePrologue then
        begin
          if StatementIsDirective(Stmt, IsUseStrict,
               DirectiveHasForbiddenEscape) then
          begin
            PrologueHasForbiddenEscape := PrologueHasForbiddenEscape or
              DirectiveHasForbiddenEscape;
            if IsUseStrict then
            begin
              // ES2026 §15.2.1 (also arrows, methods and async/generators).
              if not ParameterListIsSimple(AParameters) then
                raise TGocciaSyntaxError.Create(
                  'Use strict directive is not allowed with non-simple parameters',
                  Stmt.Line, Stmt.Column, FFileName, FSourceLines);
              if PrologueHasForbiddenEscape then
                raise TGocciaSyntaxError.Create(
                  'Strict mode directive prologues must not contain decimal escapes',
                  Stmt.Line, Stmt.Column, FFileName, FSourceLines);
              FStrictModeActive := True;
              FStrictModeSourceActive := True;
            end;
          end
          else
            InDirectivePrologue := False;
        end;
      end;

      Consume(gttRightBrace, 'Expected "}" after function body',
        SSuggestCloseBlock);
      if not FEarlyErrorsChecked then
      begin
        ParameterNames := TUnicodeStringList.Create;
        try
          for I := 0 to High(AParameters) do
            if AParameters[I].IsPattern then
              CollectPatternBindingNames(AParameters[I].Pattern, ParameterNames, True)
            else
              ParameterNames.Add(AParameters[I].Name);
          ValidateStatementListDeclarations(Statements.ToArray, True, False,
            ParameterNames, FFileName, GetSourceLinesLazily);
        finally
          ParameterNames.Free;
        end;
      end;
      Result := TGocciaBlockStatement.Create(Statements,
        SourceSpanAtPosition(BraceLine, BraceColumn));
    except
      Statements.Free;
      raise;
    end;
  finally
    FAllowInExpression := SavedAllowInExpression;
    FStrictModeActive := SavedStrictModeActive;
    FStrictModeSourceActive := SavedStrictModeSourceActive;
  end;
end;

function TGocciaParser.ArrowFunction(const AIsAsync: Boolean;
  const AStart: TGocciaToken): TGocciaExpression;
var
  SpanStart: TGocciaToken;
  Parameters: TGocciaParameterArray;
  ReturnType: TGocciaTypeRangeArray;
  Body: TGocciaASTNode;
  Line, Column: Integer;
  ArrowFn: TGocciaArrowFunctionExpression;
  FnReturnType: string;
  SavedActiveLabels, SavedActiveIterationLabels: TUnicodeStringList;
  SavedDirectLabelStart: Integer;
  SavedInAsyncFunction, SavedInGeneratorFunction: Integer;
  SavedPlainArrowParamFunctionDepth: Integer;
  SavedStaticBlockFunctionDepth: Integer;
  ParametersParsedInAwaitContext: Boolean;
  ParametersParsedInYieldContext: Boolean;
  OuterDirectEvalUsage, ArrowDirectEvalUsage: TGocciaDirectEvalUsage;
begin
  Line := Previous.StartLine;
  Column := Previous.Column;
  { An async arrow begins at `async` and a generic one at its type parameter
    list, both consumed by the caller before the `(` that Previous is. The
    diagnostics below keep reporting the `(`. }
  SpanStart := Previous;
  if Assigned(AStart) then
    SpanStart := AStart
  else if AIsAsync and (FCurrent >= 2) and
     (FTokens[FCurrent - 2].Lexeme = KEYWORD_ASYNC) then
    SpanStart := FTokens[FCurrent - 2];

  SavedInAsyncFunction := FInAsyncFunction;
  SavedInGeneratorFunction := FInGeneratorFunction;
  SavedPlainArrowParamFunctionDepth := FPlainArrowParamFunctionDepth;
  SavedStaticBlockFunctionDepth := FStaticBlockFunctionDepth;
  Inc(FFunctionDepth);
  if Assigned(FCompileProfile) then
    BeginProfiledFunction(Line, Column);
  if AIsAsync then
    FInAsyncFunction := 1
  else
  begin
    FPlainArrowParamFunctionDepth := FFunctionDepth;
    // ES2026 §15.3 ArrowParameters[?Yield, ?Await]: directly in a class
    // static block, the parameters are the block's code too
    if FStaticBlockFunctionDepth = FFunctionDepth - 1 then
      FStaticBlockFunctionDepth := FFunctionDepth;
  end;
  OuterDirectEvalUsage := EnterDirectEvalScope;
  try
    Parameters := ParseParameterList;
    Consume(gttRightParen, 'Expected ")" after parameters',
      SSuggestCloseParenParameterList);
    FPlainArrowParamFunctionDepth := SavedPlainArrowParamFunctionDepth;
    FStaticBlockFunctionDepth := SavedStaticBlockFunctionDepth;
    ParametersParsedInAwaitContext := FInAsyncFunction > 0;
    ParametersParsedInYieldContext := FInGeneratorFunction > 0;
    ValidateParameterEarlyErrors(Parameters, Line, Column, True,
      ParametersParsedInAwaitContext, ParametersParsedInYieldContext);

    FnReturnType := '';
    ReturnType := nil;
    if Check(gttColon) then
    begin
      Advance;
      FnReturnType := CollectTypeAnnotation([gttArrow], '', '', False, True,
        ReturnType);
    end;

    // ES2026 §15.3 ArrowParameters [no LineTerminator here] =>, and §15.9
    // CoverCallExpressionAndAsyncArrowHead [no LineTerminator here] =>
    if Check(gttArrow) and HasLineTerminatorBeforePeek then
      RaiseLineTerminatorBeforeArrow;

    Consume(gttArrow, 'Expected "=>" in arrow function',
      SSuggestArrowFunctionSyntax);

    FInAsyncFunction := Ord(AIsAsync);
    FInGeneratorFunction := 0;
    EnterFunctionLabelScope(SavedActiveLabels, SavedActiveIterationLabels,
      SavedDirectLabelStart);
    try
      if Match(gttLeftBrace) then
        Body := ParseFunctionBodyBlock(Parameters)
      else
        Body := AssignmentInheritingConsequentDepth;
      if HasUseStrictDirective(Body) then
        ValidateParameterEarlyErrors(Parameters, Line, Column, True,
          ParametersParsedInAwaitContext, ParametersParsedInYieldContext,
          True);
    finally
      LeaveFunctionLabelScope(SavedActiveLabels, SavedActiveIterationLabels,
        SavedDirectLabelStart);
    end;
  finally
    ArrowDirectEvalUsage := LeaveDirectEvalScope(OuterDirectEvalUsage);
    FPlainArrowParamFunctionDepth := SavedPlainArrowParamFunctionDepth;
    FStaticBlockFunctionDepth := SavedStaticBlockFunctionDepth;
    FInGeneratorFunction := SavedInGeneratorFunction;
    FInAsyncFunction := SavedInAsyncFunction;
    Dec(FFunctionDepth);
    if Assigned(FCompileProfile) then
      EndProfiledFunction;
  end;

  ArrowFn := TGocciaArrowFunctionExpression.Create(Parameters, Body,
    SourceSpanFromToken(SpanStart));
  ArrowFn.ReturnType := FnReturnType;
  ArrowFn.AddTypeRanges(ReturnType);
  ArrowFn.SourceRange := ExtractSourceRangeLazy(Line, Column);
  ArrowFn.DirectEvalUsage := ArrowDirectEvalUsage;
  Result := ArrowFn;
end;

// An AssignmentExpression reached from anywhere other than a conditional
// branch, an arrow's concise body or an assignment's right-hand side — an
// argument, an element, a parenthesized expression, an initializer — is not
// closed by any enclosing conditional's ':', so it parses with
// FConditionalConsequentDepth back at 0. The common case is already 0 and
// skips the save and restore.
function TGocciaParser.Assignment: TGocciaExpression;
var
  SavedConsequentDepth: Integer;
begin
  SavedConsequentDepth := FConditionalConsequentDepth;
  if SavedConsequentDepth = 0 then
    Exit(AssignmentInheritingConsequentDepth);
  FConditionalConsequentDepth := 0;
  try
    Result := AssignmentInheritingConsequentDepth;
  finally
    FConditionalConsequentDepth := SavedConsequentDepth;
  end;
end;

// Every AssignmentExpression, including a conditional's branches, an arrow's
// concise body and an assignment's right-hand side, is a level of nesting.
function TGocciaParser.AssignmentInheritingConsequentDepth: TGocciaExpression;
begin
  EnterNesting;
  Result := UnguardedAssignment;
  LeaveNesting;
end;

// Most assignment levels are a bare conditional. The arrow and assignment
// forms need a parameter array, a managed local that costs an exception frame
// on every call, so they sit in UnguardedAssignmentRest.
function TGocciaParser.UnguardedAssignment: TGocciaExpression;
var
  Left: TGocciaExpression;
  NextType: TGocciaTokenType;
begin
  // ES2026 §13.15 AssignmentExpression : [+Yield] YieldExpression
  if (FInGeneratorFunction > 0) and not Assigned(FSeededOperand) and
     CheckUnescapedIdentifierKeyword(KEYWORD_YIELD) then
    Exit(ParseYieldExpression);
  Left := Conditional;
  NextType := PeekWithLexicalGoal(glgInputElementDiv).TokenType;
  if (NextType = gttArrow) or (NextType in ASSIGNMENT_OPERATOR_TOKENS) then
    Exit(UnguardedAssignmentRest(Left));
  Result := Left;
end;

// ES2026 §15.5 YieldExpression :
//   yield
//   yield [no LineTerminator here] AssignmentExpression
//   yield [no LineTerminator here] * AssignmentExpression
function TGocciaParser.ParseYieldExpression: TGocciaExpression;
var
  Operator: TGocciaToken;
begin
  Operator := Advance; // consume 'yield'
  // ES2026 §15.5 yield [no LineTerminator here] * AssignmentExpression:
  // after a line break `yield` ends, and `*` cannot start what follows.
  if Check(gttStar) and HasLineTerminatorBetween(Operator, Peek) then
    raise TGocciaSyntaxError.Create(
      'Line break between "yield" and "*" is not allowed',
      CursorLine, CursorColumn, FFileName, FSourceLines,
      SSuggestYieldDelegateSameLine);
  if Match(gttStar) then
    Result := TGocciaYieldExpression.Create(Assignment, True, Operator.Span)
  else if CheckSemicolonOrASI or Check(gttRightParen) or
    Check(gttRightBracket) or Check(gttComma) or Check(gttColon) then
    Result := TGocciaYieldExpression.Create(nil, False, Operator.Span)
  else
    Result := TGocciaYieldExpression.Create(Assignment, False, Operator.Span);
end;

function TGocciaParser.UnguardedAssignmentRest(const ALeft: TGocciaExpression): TGocciaExpression;
var
  Left, Right: TGocciaExpression;
  Line, Column: Integer;
  Operator: TGocciaTokenType;
  Pattern: TGocciaDestructuringPattern;
  Parameters: TGocciaParameterArray;
  ArrowBody: TGocciaASTNode;
  ArrowFn: TGocciaArrowFunctionExpression;
  OperatorToken: TGocciaToken;
  SavedActiveLabels, SavedActiveIterationLabels: TUnicodeStringList;
  SavedDirectLabelStart: Integer;
  SavedInAsyncFunction, SavedInGeneratorFunction: Integer;
  OuterDirectEvalUsage, ArrowDirectEvalUsage: TGocciaDirectEvalUsage;
begin
  Left := ALeft;

  // Single-parameter unparenthesized arrow: ident [no LineTerminator here] => body
  // A value with type arguments, `(f<T>) => 1`, is no parameter.
  if (Left is TGocciaIdentifierExpression) and
     not IsInstantiationExpression(Left) then
  begin
    if CheckWithLexicalGoal(gttArrow, glgInputElementDiv) and
       not HasLineTerminatorBetween(Previous, FTokens[FCurrent]) then
    begin
      Line := TGocciaIdentifierExpression(Left).Line;
      Column := TGocciaIdentifierExpression(Left).Column;
      if not EffectiveNonStrictModeEnabled then
        RejectEvalOrArgumentsBinding(TGocciaIdentifierExpression(Left).Name,
          Line, Column);
      SetLength(Parameters, 1);
      Parameters[0].Name := TGocciaIdentifierExpression(Left).Name;
      Parameters[0].IsPattern := False;
      Parameters[0].IsRest := False;
      Parameters[0].IsOptional := False;
      Parameters[0].TypeAnnotation := '';
      Parameters[0].StartOffset := Left.Span.StartOffset;
      Parameters[0].EndOffset := Left.Span.EndOffset;
      Parameters[0].Line := Left.Line;
      Parameters[0].Column := Left.Column;
      Advance; // consume =>
      SavedInAsyncFunction := FInAsyncFunction;
      SavedInGeneratorFunction := FInGeneratorFunction;
      Inc(FFunctionDepth);
      if Assigned(FCompileProfile) then
        BeginProfiledFunction(Line, Column);
      FInAsyncFunction := 0;
      FInGeneratorFunction := 0;
      EnterFunctionLabelScope(SavedActiveLabels, SavedActiveIterationLabels,
        SavedDirectLabelStart);
      OuterDirectEvalUsage := EnterDirectEvalScope;
      try
        if Match(gttLeftBrace) then
          ArrowBody := ParseFunctionBodyBlock(Parameters)
        else
          ArrowBody := AssignmentInheritingConsequentDepth;
      finally
        ArrowDirectEvalUsage := LeaveDirectEvalScope(OuterDirectEvalUsage);
        LeaveFunctionLabelScope(SavedActiveLabels, SavedActiveIterationLabels,
          SavedDirectLabelStart);
        FInGeneratorFunction := SavedInGeneratorFunction;
        FInAsyncFunction := SavedInAsyncFunction;
        Dec(FFunctionDepth);
        if Assigned(FCompileProfile) then
          EndProfiledFunction;
      end;
      if HasUseStrictDirective(ArrowBody) then
        ValidateParameterEarlyErrors(Parameters, Line, Column, True,
          False, False, True);
      ArrowFn := TGocciaArrowFunctionExpression.Create(Parameters, ArrowBody, SourceSpanAtPosition(Line, Column));
      ArrowFn.SourceRange := ExtractSourceRangeLazy(Line, Column);
      ArrowFn.DirectEvalUsage := ArrowDirectEvalUsage;
      Result := ArrowFn;
      Exit;
    end;
  end;

  if PeekWithLexicalGoal(glgInputElementDiv).TokenType in ASSIGNMENT_OPERATOR_TOKENS then
  begin
    OperatorToken := Advance;
    Operator := OperatorToken.TokenType;
    Line := OperatorToken.StartLine;
    Column := OperatorToken.Column;
    Right := AssignmentInheritingConsequentDepth;

    if IsInstantiationExpression(Left) then
      raise TGocciaSyntaxError.Create('Invalid assignment target', Left.Line,
        Left.Column, FFileName, FSourceLines, SSuggestValidAssignmentTarget);
    // Check for destructuring assignment
    if (Operator = gttAssign) and IsAssignmentPattern(Left) then
    begin
      // Convert expression to pattern for destructuring
      Pattern := ConvertToPattern(Left);
      Result := TGocciaDestructuringAssignmentExpression.Create(Pattern, Right, SourceSpanAtPosition(Line, Column));
    end
    // Only allow assignment to identifier or member expression
    else if Left is TGocciaIdentifierExpression then
    begin
      CheckStrictAssignmentName(TGocciaIdentifierExpression(Left).Name, Left.Line, Left.Column);
      if Operator = gttAssign then
        Result := TGocciaAssignmentExpression.Create(
          TGocciaIdentifierExpression(Left).Name, Right, SourceSpanAtPosition(Line, Column),
          not TGocciaIdentifierExpression(Left).Parenthesized)
      else
        Result := TGocciaCompoundAssignmentExpression.Create(
          TGocciaIdentifierExpression(Left).Name, Operator, Right, SourceSpanAtPosition(Line, Column), not TGocciaIdentifierExpression(Left).Parenthesized);
    end
    else if ((Left is TGocciaMemberExpression) or (Left is TGocciaPrivateMemberExpression)) and IsInOptionalChain(Left) then
      raise TGocciaSyntaxError.Create('Invalid assignment target', Left.Line, Left.Column, FFileName, FSourceLines,
        SSuggestValidAssignmentTarget)
    else if Left is TGocciaMemberExpression then
    begin
      if TGocciaMemberExpression(Left).Computed then
      begin
        // Handle computed property assignment: obj[expr] = value
        if Operator = gttAssign then
          Result := TGocciaComputedPropertyAssignmentExpression.Create(
            TGocciaMemberExpression(Left).ObjectExpr,
            TGocciaMemberExpression(Left).PropertyExpression,
            Right,
            SourceSpanAtPosition(Line, Column)
          )
        else
          Result := TGocciaComputedPropertyCompoundAssignmentExpression.Create(
            TGocciaMemberExpression(Left).ObjectExpr,
            TGocciaMemberExpression(Left).PropertyExpression,
            Operator,
            Right,
            SourceSpanAtPosition(Line, Column)
          );
      end
      else
      begin
        // Handle static property assignment: obj.prop = value
        if Operator = gttAssign then
          Result := TGocciaPropertyAssignmentExpression.Create(
            TGocciaMemberExpression(Left).ObjectExpr,
            TGocciaMemberExpression(Left).PropertyName,
            Right,
            SourceSpanAtPosition(Line, Column)
          )
        else
          Result := TGocciaPropertyCompoundAssignmentExpression.Create(
            TGocciaMemberExpression(Left).ObjectExpr,
            TGocciaMemberExpression(Left).PropertyName,
            Operator,
            Right,
            SourceSpanAtPosition(Line, Column)
          );
      end;
    end
    else if Left is TGocciaPrivateMemberExpression then
    begin
      if Operator = gttAssign then
        Result := TGocciaPrivatePropertyAssignmentExpression.Create(
          TGocciaPrivateMemberExpression(Left).ObjectExpr,
          TGocciaPrivateMemberExpression(Left).PrivateName,
          Right,
          SourceSpanAtPosition(Line, Column)
        )
      else
        Result := TGocciaPrivatePropertyCompoundAssignmentExpression.Create(
          TGocciaPrivateMemberExpression(Left).ObjectExpr,
          TGocciaPrivateMemberExpression(Left).PrivateName,
          Operator,
          Right,
          SourceSpanAtPosition(Line, Column)
        );
    end
    else if IsWebCompatCallTarget(Left) and
            not (Operator in [gttLogicalAndAssign, gttLogicalOrAssign, gttNullishCoalescingAssign]) then
    begin
      // ES2026 B.3.9: the call runs, then a ReferenceError; the value is
      // never evaluated
      Right.Free;
      Result := TGocciaCallAssignmentTargetExpression.Create(Left, SourceSpanAtPosition(Line, Column));
    end
    else
      raise TGocciaSyntaxError.Create('Invalid assignment target', Left.Line, Left.Column, FFileName, FSourceLines,
        SSuggestValidAssignmentTarget);
    if Result is TGocciaTargetedAssignmentExpression then
      TGocciaTargetedAssignmentExpression(Result).Target := Left;
  end
  else
    Result := Left;
end;

// ES2026 §15.7 ClassExpression[Yield, Await] : class BindingIdentifier[?Yield, ?Await]_opt ClassTail[?Yield, ?Await]
{ AStart is the first decorator of a decorated class expression, which is
  where its span starts; the class's source text still starts at `class`. }
function TGocciaParser.ClassExpression(const AStart: TGocciaToken): TGocciaExpression;
var
  Name: string;
  ClassDef: TGocciaClassDefinition;
  Line, Column, NameOffset: Integer;
begin
  Line := Previous.StartLine;
  Column := Previous.Column;
  NameOffset := 0;

  // Class name is optional in class expressions; any identifier name other than
  // `extends` or an `implements` clause (`implements` followed by an identifier
  // token, `as`, `from` or `static`) goes through ConsumeClassBindingName so
  // contextual words (`from`, `as`) are accepted and reserved words fail with
  // the declaration diagnostic. No expression starts after `class`, so read
  // under the Div goal (#3136).
  if IsIdentifierNameToken(PeekWithLexicalGoal(glgInputElementDiv).TokenType) and
     not Check(gttExtends) and
     not (CheckUnescapedIdentifierKeyword(KEYWORD_IMPLEMENTS) and
       CheckNextIdentifierBindingWithLexicalGoal(glgInputElementDiv)) then
  begin
    Name := ConsumeClassBindingName('Expected class name',
      SSuggestProvideClassName).Lexeme;
    NameOffset := Previous.Span.StartOffset;
  end
  else
    Name := ''; // Anonymous class

  ClassDef := ParseClassBody(Name);
  ClassDef.NameOffset := NameOffset;
  ClassDef.SourceRange := ExtractSourceRangeLazy(Line, Column);
  if Assigned(AStart) then
    Result := TGocciaClassExpression.Create(ClassDef, SourceSpanFromToken(AStart))
  else
    Result := TGocciaClassExpression.Create(ClassDef, SourceSpanAtPosition(Line, Column));
end;

function TGocciaParser.Statement: TGocciaStatement;
begin
  EnterNesting;
  FSubStatement := FSubStatementNext;
  FSubStatementNext := False;
  FTopLevelStatement := FTopLevelStatementNext;
  FTopLevelStatementNext := False;
  Result := UnguardedStatement;
  if not FEarlyErrorsChecked then
    ValidateScopedStatementBindings(Result, FFileName, GetSourceLinesLazily);
  LeaveNesting;
end;

function TGocciaParser.UnguardedStatement: TGocciaStatement;
var
  AbstractStart: TGocciaToken;
  DebuggerSpan: TGocciaSourceSpan;
  ErasedFirstToken: Integer;
  Line, Column: Integer;
  TypeStart: Integer;
  DecoratorStart: TGocciaToken;
  Decorators: TGocciaDecoratorList;
  AtTopLevel: Boolean;
  DeclarationToken: TGocciaToken;
  DroppedGoalSensitiveAfterAwait: Boolean;

  // ES2026 §16.2: an ImportDeclaration or ExportDeclaration is a ModuleItem,
  // so one inside a block, a function body or another statement is a
  // SyntaxError in either goal. A type-only one, which the parse erases, is
  // refused the same way, as tsc refuses it (TS1232, TS1233, TS1184; ADR 0224).
  // AToken is the declaration's `import` or `export`.
  procedure RefuseNestedModuleDeclaration(const AToken: TGocciaToken);
  var
    What: string;
  begin
    if AtTopLevel then
      Exit;
    if AToken.TokenType = gttImport then
      What := 'An import'
    else
      What := 'An export';
    raise TGocciaSyntaxError.Create(
      What + ' declaration may only appear at the top level of a module',
      AToken.StartLine, AToken.Column, FFileName, FSourceLines,
      'Move it to the top level of the file; import() loads a module anywhere');
  end;

  function FindMatchingToken(const AStart: Integer; const AOpen,
    AClose: TGocciaTokenType): Integer;
  var
    Depth: Integer;
    I: Integer;
  begin
    Result := -1;
    Depth := 0;
    for I := AStart to FTokens.Count - 1 do
    begin
      if FTokens[I].TokenType = AOpen then
        Inc(Depth)
      else if FTokens[I].TokenType = AClose then
      begin
        Dec(Depth);
        if Depth = 0 then
          Exit(I);
      end;
    end;
  end;

  function IsPropertyNameStart(const AIndex: Integer): Boolean;
  begin
    if (AIndex < 0) or (AIndex >= FTokens.Count) then
      Exit(False);
    Result := FTokens[AIndex].TokenType in [
      gttIdentifier, gttString, gttNumber, gttBigInt, gttLeftBracket,
      gttIf, gttElse, gttConst, gttLet, gttClass, gttEnum, gttExtends,
      gttNew, gttThis, gttSuper, gttStatic, gttReturn, gttFor, gttWhile,
      gttDo, gttSwitch, gttCase, gttDefault, gttBreak, gttContinue,
      gttThrow, gttTry, gttCatch, gttFinally, gttImport, gttExport,
      gttFrom, gttAs, gttTrue, gttFalse, gttNull, gttTypeof, gttVoid,
      gttInstanceof, gttIn, gttDelete, gttVar, gttWith, gttFunction];
  end;

  function IsConciseMethodTail(const ANameIndex: Integer): Boolean;
  var
    NameEnd: Integer;
    ParamOpen: Integer;
    ParamClose: Integer;
  begin
    Result := False;
    if not IsPropertyNameStart(ANameIndex) then
      Exit;
    if FTokens[ANameIndex].TokenType = gttLeftBracket then
    begin
      NameEnd := FindMatchingToken(ANameIndex, gttLeftBracket, gttRightBracket);
      if NameEnd < 0 then
        Exit;
    end
    else
      NameEnd := ANameIndex;
    ParamOpen := NameEnd + 1;
    if (ParamOpen >= FTokens.Count) or
       (FTokens[ParamOpen].TokenType <> gttLeftParen) then
      Exit;
    ParamClose := FindMatchingToken(ParamOpen, gttLeftParen, gttRightParen);
    Result := (ParamClose >= 0) and (ParamClose + 1 < FTokens.Count) and
      (FTokens[ParamClose + 1].TokenType = gttLeftBrace);
  end;

  function IsInvalidConciseMethodStatementStart: Boolean;
  begin
    Result := IsConciseMethodTail(FCurrent);
    if Result then
      Exit;

    if Check(gttStar) then
      Exit(IsConciseMethodTail(FCurrent + 1));

    if CheckUnescapedIdentifierKeyword(KEYWORD_GET) or
       CheckUnescapedIdentifierKeyword(KEYWORD_SET) then
      Exit(IsPropertyNameStart(FCurrent + 1));

    if CheckUnescapedIdentifierKeyword(KEYWORD_ASYNC) then
    begin
      if (FCurrent + 1 < FTokens.Count) and
         (FTokens[FCurrent + 1].TokenType = gttStar) then
        Exit(IsConciseMethodTail(FCurrent + 2));
      Exit(IsConciseMethodTail(FCurrent + 1));
    end;
  end;
begin
  AtTopLevel := FTopLevelStatement;
  DroppedGoalSensitiveAfterAwait := False;
  { a block first: no other statement starts with "{", and the checks below cost a token lookup each }
  if Match(gttLeftBrace) then
    Exit(BlockStatement);
  if StartsTypeAliasStatement then
  begin
    Line := Peek.StartLine;
    Column := Peek.Column;
    TypeStart := FCurrent;
    Advance;
    SkipTypeAliasDeclaration;
    Result := TGocciaEmptyStatement.Create(SourceSpanAtPosition(Line, Column),
      etkTypeAlias);
    TGocciaEmptyStatement(Result).SetTypeRanges(
      TypeRangesBetween(tsTypeAlias, TypeStart, FCurrent));
  end
  else if StartsInterfaceStatement then
  begin
    Line := Peek.StartLine;
    Column := Peek.Column;
    TypeStart := FCurrent;
    Advance;
    SkipInterfaceDeclaration;
    Result := TGocciaEmptyStatement.Create(SourceSpanAtPosition(Line, Column),
      etkInterface);
    TGocciaEmptyStatement(Result).SetTypeRanges(
      TypeRangesBetween(tsInterface, TypeStart, FCurrent));
  end
  else if StartsNamespaceStatement then
    Result := NamespaceDeclaration
  else if IsAmbientDeclarationStart then
  begin
    Line := Peek.StartLine;
    Column := Peek.Column;
    ErasedFirstToken := FCurrent;
    SkipAmbientDeclaration;
    Result := TGocciaEmptyStatement.Create(SourceSpanAtPosition(Line, Column),
      etkAmbient);
    RecordAmbientModuleName(TGocciaEmptyStatement(Result), ErasedFirstToken);
  end
  else if IsLexicalDeclarationStart then
  begin
    Advance;
    Result := DeclarationStatement
  end
  else if Match(gttVar) then
    Result := VarStatement
  else if Check(gttAt) then
  begin
    DecoratorStart := Peek;
    Decorators := ParseDecorators;
    // proposal-decorators: `DecoratorList? export Declaration` and
    // `DecoratorList? export default ClassDeclaration` (ExportDeclaration)
    if Match(gttExport) then
    begin
      DeclarationToken := Previous;
      Result := ExportDeclaration(Decorators, DecoratorStart);
      RefuseNestedModuleDeclaration(DeclarationToken);
    end
    else
      Result := DecoratedClassDeclaration(Decorators, DecoratorStart);
  end
  else if Match(gttClass) then
    Result := ClassDeclaration
  else if CheckUnescapedIdentifierKeyword(KEYWORD_ABSTRACT) and
          MatchAbstractClassModifier then
  begin
    AbstractStart := Previous;
    Advance;
    Result := ClassDeclaration(AbstractStart);
  end
  else if Match(gttEnum) then
    Result := EnumDeclaration
  else if Check(gttImport) and CheckNext(gttDot) then
    Result := ExpressionStatement
  else if Check(gttImport) and CheckNext(gttLeftParen) then
    Result := ExpressionStatement
  else if Match(gttImport) then
  begin
    DeclarationToken := Previous;
    Result := ImportDeclaration;
    RefuseNestedModuleDeclaration(DeclarationToken);
  end
  else if Match(gttExport) then
  begin
    DeclarationToken := Previous;
    Result := ExportDeclaration(nil, nil);
    RefuseNestedModuleDeclaration(DeclarationToken);
  end
  else if Match(gttIf) then
    Result := IfStatement
  else if Match(gttFor) then
    Result := ForStatement
  else if Match(gttWhile) then
    Result := WhileStatement
  else if Match(gttDo) then
    Result := DoWhileStatement
  else if Match(gttWith) then
    Result := WithStatement
  else if Match(gttFunction) then
    Result := FunctionStatement(False,
      CheckWithLexicalGoal(gttStar, glgInputElementDiv))
  // `async:` is a LabelledStatement, handled by the label branch below.
  else if CheckUnescapedIdentifierKeyword(KEYWORD_ASYNC) and
          not CheckNextWithLexicalGoal(gttColon, glgInputElementDiv) then
  begin
    EnsureToken(FCurrent + 1, glgInputElementDiv);
    if (FCurrent + 1 >= FTokens.Count) or
       (FTokens[FCurrent + 1].TokenType <> gttFunction) then
    begin
      Result := ExpressionStatement;
      Exit;
    end;

    Line := Peek.StartLine;
    Column := Peek.Column;
    Advance; // consume 'async'
    case TryConsumeAsyncFunction(Line, Column) of
      afcNotMatched:
      begin
        // async and function on different lines — back up and parse as expression
        FCurrent := FCurrent - 1;
        Result := ExpressionStatement;
      end;
      afcDisabled:
        Result := TGocciaEmptyStatement.Create(SourceSpanAtPosition(Line, Column));
      afcReady:
      begin
        // Line/Column are the 'async' token, so FunctionStatement's
        // SourceText already includes the prefix.
        Result := FunctionStatement(True,
          CheckWithLexicalGoal(gttStar, glgInputElementDiv), Line, Column);
        if Result is TGocciaFunctionDeclaration then
          TGocciaFunctionDeclaration(Result).FunctionExpression.IsAsync := True;
      end;
    end;
  end
  else if CheckUnescapedIdentifierKeyword(KEYWORD_DEBUGGER) then
  begin
    // ES2026 14.16 DebuggerStatement: no debugger is attached, so it does nothing. The empty
    // statement it becomes spans the statement, so coverage can tell it from a lone semicolon.
    DebuggerSpan := Peek.Span;
    Advance;
    ConsumeSemicolonOrASI('Expected ";" after debugger', SSuggestAddSemicolon);
    Result := TGocciaEmptyStatement.Create(DebuggerSpan.Cover(Previous.Span));
  end
  else if Match(gttSwitch) then
    Result := SwitchStatement
  else if Match(gttBreak) then
    Result := BreakStatement
  else if Match(gttContinue) then
    Result := ContinueStatement
  else if Match(gttReturn) then
    Result := ReturnStatement
  else if Match(gttThrow) then
    Result := ThrowStatement
  else if Match(gttTry) then
    Result := TryStatement
  else if Match(gttLeftBrace) then
    Result := BlockStatement
  // TC39 Explicit Resource Management: using x = expr;
  // Disambiguate: 'using' followed by identifier is a declaration,
  // 'using(' or 'using.x' is an expression (function call / member access).
  else if CheckUnescapedIdentifierKeyword(KEYWORD_USING) and
          CheckNextIdentifierBindingWithLexicalGoal(glgInputElementDiv) and
          not HasLineTerminatorBetween(Peek, FTokens[FCurrent + 1]) then
    Result := UsingStatement
  // TC39 Explicit Resource Management: await using x = expr;
  // Detect only the declaration form here so script labels like `await:`
  // still reach LabelledStatement parsing.
  else if IsAwaitUsingDeclarationStart(DroppedGoalSensitiveAfterAwait) then
  begin
    CheckAwaitStatement('await using');
    RefuseAwaitUsingInSyncFunction;
    Result := UsingStatement;
  end
  // When IsAwaitUsingDeclarationStart dropped a goal-sensitive `/` or `/=`
  // after `await`, go straight to ExpressionStatement before the label check
  // below can scan it under the division goal.
  else if DroppedGoalSensitiveAfterAwait then
    Result := ExpressionStatement
  else if IsInvalidConciseMethodStatementStart then
    raise TGocciaSyntaxError.Create('Method definitions are only valid inside object literals or class bodies',
      CursorLine, CursorColumn, FFileName, FSourceLines,
      'Wrap the method in an object literal or declare a function instead')
  // ES2026 §13.1 LabelIdentifier[Yield, Await] excludes `yield` when [+Yield].
  // Scan the colon lookahead for `yield` in a generator under
  // InputElementRegExp so a following `/` stays a regular expression literal,
  // and reject `yield:` here in every mode rather than falling through to an
  // expression statement or warning-mode label stripping.
  else if (FInGeneratorFunction > 0) and
          CheckUnescapedIdentifierKeyword(KEYWORD_YIELD) then
  begin
    if CheckNextWithLexicalGoal(gttColon, glgInputElementRegExp) then
      RaiseReservedWordError(Peek, 'Unexpected reserved word ''', '''');
    Result := ExpressionStatement;
  end
  // ES2026 §14.13 LabelledStatement : LabelIdentifier : LabelledItem
  else if IsLabelIdentifierToken(Peek.TokenType) and
          CheckNextWithLexicalGoal(gttColon, glgInputElementDiv) then
  begin
    if FLabelStatementsEnabled then
      Result := LabeledStatement
    else
    begin
      Line := Peek.StartLine;
      Column := Peek.Column;
      AddUnsupportedFeatureWarning('Labeled statements are not supported in GocciaScript',
        'Enable --compat-label for JavaScript labeled break/continue compatibility',
        Line, Column);
      Advance;
      Advance;
      Result := Statement;
    end;
  end
  else if Match(gttSemicolon) then
  begin
    Result := TGocciaEmptyStatement.Create(Previous.Span);
  end
  else
    Result := ExpressionStatement;
end;

function TGocciaParser.StatementWithoutDirectLabels: TGocciaStatement;
var
  SavedDirectLabelStart: Integer;
begin
  SavedDirectLabelStart := FDirectLabelStart;
  FDirectLabelStart := -1;
  try
    FSubStatementNext := True;
    Result := Statement;
  finally
    FDirectLabelStart := SavedDirectLabelStart;
  end;
end;

function TGocciaParser.IterationBodyStatement: TGocciaStatement;
var
  SavedDirectLabelStart: Integer;
  SavedIterationLabelCount: Integer;
  I: Integer;
begin
  SavedDirectLabelStart := FDirectLabelStart;
  SavedIterationLabelCount := FActiveIterationLabels.Count;

  if FDirectLabelStart >= 0 then
    for I := FDirectLabelStart to FActiveLabels.Count - 1 do
      FActiveIterationLabels.Add(FActiveLabels[I]);

  FDirectLabelStart := -1;
  try
    FSubStatementNext := True;
    Result := Statement;
  finally
    while FActiveIterationLabels.Count > SavedIterationLabelCount do
      FActiveIterationLabels.Delete(FActiveIterationLabels.Count - 1);
    FDirectLabelStart := SavedDirectLabelStart;
  end;
end;

function TGocciaParser.IsLabelledFunctionDeclaration(
  const AStatement: TGocciaStatement): Boolean;
begin
  Result := Assigned(AStatement) and (AStatement.LabelCount > 0) and
    (AStatement is TGocciaFunctionDeclaration);
end;

procedure TGocciaParser.RejectLabelledFunctionStatementBody(
  const AStatement: TGocciaStatement; const ALine, AColumn: Integer);
begin
  if IsLabelledFunctionDeclaration(AStatement) then
    raise TGocciaSyntaxError.Create(
      'Invalid labelled function declaration',
      ALine, AColumn, FFileName, FSourceLines,
      'Wrap the labelled function in a block or move it out of this statement body');
end;

procedure TGocciaParser.RejectFunctionStatementBody(
  const AStatement: TGocciaStatement; const ALine, AColumn: Integer);
begin
  if AStatement is TGocciaFunctionDeclaration then
    raise TGocciaSyntaxError.Create(
      'Function declarations cannot be used as unbraced statement bodies',
      ALine, AColumn, FFileName, FSourceLines,
      'Wrap the function declaration in a block');
end;

// ES2026 §14.13 Labelled Statements
function TGocciaParser.LabeledStatement: TGocciaStatement;
var
  LabelToken: TGocciaToken;
  SavedDirectLabelStart: Integer;

  function IsInvalidLabeledDeclaration(const AStatement: TGocciaStatement): Boolean;
  begin
    Result := False;
    if AStatement is TGocciaVariableDeclaration then
      Exit(not TGocciaVariableDeclaration(AStatement).IsVar);
    if AStatement is TGocciaDestructuringDeclaration then
      Exit(not TGocciaDestructuringDeclaration(AStatement).IsVar);
    if AStatement is TGocciaFunctionDeclaration then
      Exit(FStrictModeActive);
    Result := (AStatement is TGocciaClassDeclaration) or
      (AStatement is TGocciaEnumDeclaration) or
      (AStatement is TGocciaImportDeclaration) or
      (AStatement is TGocciaExportDeclaration) or
      (AStatement is TGocciaExportDefaultDeclaration) or
      (AStatement is TGocciaExportVariableDeclaration) or
      (AStatement is TGocciaExportFunctionDeclaration) or
      (AStatement is TGocciaExportEnumDeclaration) or
      (AStatement is TGocciaReExportDeclaration) or
      (AStatement is TGocciaUsingDeclaration) or
      // a namespace that runs binds its name as let does
      ((AStatement is TGocciaNamespaceDeclaration) and
       TGocciaNamespaceDeclaration(AStatement).IsInstantiated);
  end;
begin
  LabelToken := Advance;
  // ES2026 §13.1.1 Static Semantics: Early Errors — an escaped label names
  // the decoded word, so an escaped reserved word (`en\u0075m`) is never a
  // label and an escaped `let` or `static` is not one in strict mode code.
  if LabelToken.ContainsEscape and
     IsReservedKeywordName(LabelToken.Lexeme) then
    raise TGocciaSyntaxError.Create(
      'Keyword must not contain escaped characters',
      LabelToken.StartLine, LabelToken.Column, FFileName, FSourceLines);
  if (not EffectiveNonStrictModeEnabled) and
     ((LabelToken.Lexeme = KEYWORD_LET) or
      (LabelToken.Lexeme = KEYWORD_STATIC)) then
    raise TGocciaSyntaxError.Create(
      'Strict mode code must not use reserved word ''' + LabelToken.Lexeme +
      ''' as a label',
      LabelToken.StartLine, LabelToken.Column, FFileName, FSourceLines);
  if FActiveLabels.IndexOf(LabelToken.Lexeme) >= 0 then
    raise TGocciaSyntaxError.Create('Duplicate statement label',
      LabelToken.StartLine, LabelToken.Column, FFileName, FSourceLines,
      'Use a unique label name for nested labeled statements');

  Consume(gttColon, 'Expected ":" after statement label',
    'Add ":" between the label and labeled statement');
  SavedDirectLabelStart := FDirectLabelStart;
  if FDirectLabelStart < 0 then
    FDirectLabelStart := FActiveLabels.Count;
  FActiveLabels.Add(LabelToken.Lexeme);
  try
    FSubStatementNext := True;
    Result := Statement;
    if IsInvalidLabeledDeclaration(Result) then
    begin
      Result.Free;
      raise TGocciaSyntaxError.Create('Invalid labeled declaration',
        LabelToken.StartLine, LabelToken.Column, FFileName, FSourceLines,
        'Labels can only target statements, not lexical declarations');
    end;
    Result.AddLabel(LabelToken.Lexeme, LabelToken.Span.StartOffset);
  finally
    FActiveLabels.Delete(FActiveLabels.Count - 1);
    FDirectLabelStart := SavedDirectLabelStart;
  end;
end;

// TypeScript definite assignment assertion: `let x!: number;` tells the type
// checker the binding is assigned elsewhere. It carries no runtime meaning, so
// it is consumed and discarded — but the surrounding TypeScript rules are
// enforced so accepted programs are the ones TypeScript accepts: the assertion
// requires a type annotation, forbids an initializer, and is not allowed on a
// const (which is always assigned at its declaration).
function TGocciaParser.ParseDefiniteAssignmentAssertion(
  const AIsConst: Boolean): Boolean;
begin
  // Restricted production: the '!' must sit on the same line as the binding
  // name. Without this, ASI code such as `let x` / newline / `!fn()` would have
  // its leading-'!' expression statement swallowed as an assertion instead of
  // starting a new statement. Mirrors the break/continue label restriction.
  Result := Check(gttNot) and not HasLineTerminatorBeforePeek;
  if not Result then
    Exit;

  if AIsConst then
    raise TGocciaSyntaxError.Create(
      'A definite assignment assertion is not permitted on a const declaration',
      CursorLine, CursorColumn, FFileName, FSourceLines,
      SSuggestDefiniteAssignmentNotOnConst);

  Advance;
end;

// The assertion is only meaningful attached to a type, and TypeScript rejects
// it without one. Both the missing-colon form (`let x!;`) and the empty-
// annotation form (`let x!:;`, where the collector consumes the colon and
// returns nothing) end up here so the two spellings report identically.
procedure TGocciaParser.RejectDefiniteAssignmentWithoutAnnotation;
begin
  raise TGocciaSyntaxError.Create(
    'Declarations with definite assignment assertions must also have type annotations',
    Previous.StartLine, Previous.Column, FFileName, FSourceLines,
    SSuggestDefiniteAssignmentNeedsAnnotation);
end;

function TGocciaParser.DeclarationStatement: TGocciaStatement;
var
  IsConst: Boolean;
  HasDefiniteAssignment: Boolean;
  Name: string;
  Line, Column: Integer;
  Variables: TArray<TGocciaVariableInfo>;
  VariableCount: Integer;
begin
  Line := Previous.StartLine;
  Column := Previous.Column;
  IsConst := Previous.TokenType = gttConst;
  VariableCount := 0;

  repeat
    SetLength(Variables, VariableCount + 1);

    if Check(gttLeftBracket) or Check(gttLeftBrace) then
    begin
      Variables[VariableCount].Pattern := ParsePattern;
      CheckPatternBindingNames(Variables[VariableCount].Pattern,
        RejectLetAsLexicalBinding);
      Variables[VariableCount].IsPattern := True;
      if Check(gttColon) then
      begin
        Advance;
        Variables[VariableCount].TypeAnnotation :=
          CollectTypeAnnotation([gttAssign, gttSemicolon, gttComma], '', '', False, True,
          Variables[VariableCount].TypeRanges);
      end;
      Consume(gttAssign, 'Destructuring declarations must have an initializer',
        SSuggestDestructuringRequiresInitializer);
      Variables[VariableCount].HasInitializer := True;
      Variables[VariableCount].Initializer := Assignment;
    end
    else
    begin
      Name := ConsumeLexicalBindingName('Expected variable name',
        SSuggestProvideVariableName).Lexeme;
      Variables[VariableCount].Name := Name;
      Variables[VariableCount].NameOffset := Previous.Span.StartOffset;

      HasDefiniteAssignment := ParseDefiniteAssignmentAssertion(IsConst);

      if Check(gttColon) then
      begin
        Advance;
        Variables[VariableCount].TypeAnnotation := CollectTypeAnnotation([gttAssign, gttSemicolon, gttComma], '', '', False, True,
          Variables[VariableCount].TypeRanges);
        if HasDefiniteAssignment and
           (Variables[VariableCount].TypeAnnotation = '') then
          RejectDefiniteAssignmentWithoutAnnotation;
      end
      else if HasDefiniteAssignment then
        RejectDefiniteAssignmentWithoutAnnotation;

      if HasDefiniteAssignment and Check(gttAssign) then
        raise TGocciaSyntaxError.Create(
          'Declarations with initializers cannot also have definite assignment assertions',
          CursorLine, CursorColumn, FFileName, FSourceLines,
          SSuggestDefiniteAssignmentNoInitializer);

      if Match(gttAssign) then
      begin
        Variables[VariableCount].HasInitializer := True;
        Variables[VariableCount].Initializer := Assignment
      end
      else if IsConst then
        raise TGocciaSyntaxError.Create('const declarations must have an initializer',
          Line, Column, FFileName, FSourceLines,
          SSuggestAddConstInitializer)
      else
      begin
        Variables[VariableCount].HasInitializer := False;
        Variables[VariableCount].Initializer := TGocciaLiteralExpression.CreateUndefined(SourceSpanAtPosition(Line, Column));
      end;
    end;

    Inc(VariableCount);
  until not Match(gttComma);

  ConsumeSemicolonOrASI('Expected ";" after variable declaration',
    SSuggestAddSemicolon);
  Result := TGocciaVariableDeclaration.Create(Variables, IsConst, SourceSpanAtPosition(Line, Column));
end;

// TC39 Explicit Resource Management: using / await using declarations
function TGocciaParser.UsingStatement: TGocciaStatement;
var
  IsAwait: Boolean;
  Name: string;
  Initializer: TGocciaExpression;
  Line, Column: Integer;
  Variables: TArray<TGocciaVariableInfo>;
  VariableCount: Integer;
begin
  Line := Peek.StartLine;
  Column := Peek.Column;
  IsAwait := False;
  VariableCount := 0;

  // Check for 'await using' — consume 'await' first
  if CheckUnescapedIdentifierKeyword(KEYWORD_AWAIT) then
  begin
    // the caller ran CheckAwaitStatement, which records top-level await
    IsAwait := True;
    Advance; // consume 'await'
  end;

  // Consume 'using' (contextual keyword, parsed as identifier)
  Advance; // consume 'using'

  // Parse one or more variable bindings: using x = expr, y = expr;
  repeat
    SetLength(Variables, VariableCount + 1);

    Name := ConsumeLexicalBindingName('Expected variable name after "using"',
      'Provide an identifier for the disposable resource').Lexeme;
    Variables[VariableCount].Name := Name;
    Variables[VariableCount].NameOffset := Previous.Span.StartOffset;

    // Optional type annotation: using x: Type = expr
    if Check(gttColon) then
    begin
      Advance;
      Variables[VariableCount].TypeAnnotation :=
        CollectTypeAnnotation([gttAssign, gttSemicolon, gttComma], '', '', False, True,
        Variables[VariableCount].TypeRanges);
    end;

    // using declarations must have an initializer
    Consume(gttAssign, '"using" declarations must have an initializer',
      'Add " = <expression>" after the variable name');
    Initializer := Assignment;
    Variables[VariableCount].Initializer := Initializer;
    Variables[VariableCount].HasInitializer := True;

    Inc(VariableCount);
  until not Match(gttComma);

  ConsumeSemicolonOrASI('Expected ";" after using declaration',
    SSuggestAddSemicolon);
  Result := TGocciaUsingDeclaration.Create(Variables, IsAwait, SourceSpanAtPosition(Line, Column));
end;

function TGocciaParser.ExpressionStatement: TGocciaStatement;
var
  Expr: TGocciaExpression;
  Line, Column: Integer;
begin
  { Where the statement starts, taken before the expression is parsed. An
    expression node's own position is where the parser built *that* node, so a
    call, a member access, an assignment and a postfix update all report the
    operator rather than the operand it was applied to — `use(next);` would
    start at the `(`. A statement starts at its first token, and this is the
    parser's only chance to see it. }
  Line := Peek.StartLine;
  Column := Peek.Column;

  Expr := Expression;

  if (Expr is TGocciaCallExpression) and Check(gttLeftBrace) and
     not HasLineTerminatorBeforePeek then
    raise TGocciaSyntaxError.Create('Method definitions are only valid inside object literals or class bodies',
      CursorLine, CursorColumn, FFileName, FSourceLines,
      'Wrap the method in an object literal or declare a function instead');
  if Check(gttNumber) and not HasLineTerminatorBeforePeek then
    raise TGocciaSyntaxError.Create('Unexpected numeric literal after expression',
      CursorLine, CursorColumn, FFileName, FSourceLines,
      'Insert an operator or separate the statements with a semicolon');
  if not Check(gttSemicolon) and not Check(gttRightBrace) and
     not Check(gttEOF) and not HasLineTerminatorBeforePeek then
  begin
    // ES2026 §13.1.1 Static Semantics: Early Errors
    // `implements`, `interface`, `package`, `private`, `protected` and
    // `public` are identifier tokens that strict code reserves, so each is an
    // error wherever the statement before it ends, unless it is `interface`
    // starting a declaration. So `declare interface;` is reported as
    // `interface;` alone is, and not as a missing ';' that would leave the
    // same error behind it. The clause's other three words are not reported
    // here and get the missing ';': `let` and `static` have token types of
    // their own, and `yield` is not in the list IsStrictModeReservedKeyword
    // asks. `static` written with an escape is an identifier token and is
    // reported.
    if Check(gttIdentifier) and not EffectiveNonStrictModeEnabled and
       IsStrictModeReservedKeyword(Peek.Lexeme) and
       not StartsInterfaceStatement then
      ValidateReservedIdentifierName(Peek, True);
    raise TGocciaSyntaxError.Create('Expected ";" between expressions',
      CursorLine, CursorColumn, FFileName, FSourceLines,
      'Insert a semicolon or place the next statement on a new line');
  end;

  // Only require semicolon if we're not in a class method
  if not Check(gttSemicolon) then
    Result := TGocciaExpressionStatement.Create(Expr, SourceSpanAtPosition(Line, Column))
  else
  begin
    Advance; // Consume the semicolon
    Result := TGocciaExpressionStatement.Create(Expr, SourceSpanAtPosition(Line, Column));
  end;
end;

function TGocciaParser.BlockStatement(
  const AFunctionsAreVar: Boolean): TGocciaBlockStatement;
var
  Nodes: TObjectList<TGocciaASTNode>;
  Line, Column: Integer;
begin
  Line := Previous.StartLine;
  Column := Previous.Column;
  Nodes := TObjectList<TGocciaASTNode>.Create(True);
  try
    while not Check(gttRightBrace) and not IsAtEnd do
      Nodes.Add(StatementWithoutDirectLabels);

    Consume(gttRightBrace, 'Expected "}" after block',
      SSuggestCloseBlock);
    if not FEarlyErrorsChecked and (Nodes.Count > 0) then
      ValidateStatementListDeclarations(Nodes.ToArray, AFunctionsAreVar,
        EffectiveNonStrictModeEnabled, nil, FFileName, GetSourceLinesLazily);
  except
    Nodes.Free;
    raise;
  end;
  Result := TGocciaBlockStatement.Create(Nodes, SourceSpanAtPosition(Line, Column));
end;

function TGocciaParser.IfStatement: TGocciaStatement;
var
  Condition: TGocciaExpression;
  Consequent, Alternate: TGocciaStatement;
  Line, Column: Integer;
begin
  Line := Previous.StartLine;
  Column := Previous.Column;

  Consume(gttLeftParen, 'Expected "(" after "if"',
    SSuggestOpenParenCondition);
  Condition := Expression;
  Consume(gttRightParen, 'Expected ")" after if condition',
    SSuggestCloseParenCondition);

  Consequent := StatementWithoutDirectLabels;
  RejectLabelledFunctionStatementBody(Consequent, Line, Column);
  if FStrictModeActive and
     (Consequent is TGocciaFunctionDeclaration) then
    raise TGocciaSyntaxError.Create(
      'Function declarations cannot be used as unbraced if-statement bodies in strict mode',
      Line, Column, FFileName, FSourceLines);

  if Match(gttElse) then
  begin
    Alternate := StatementWithoutDirectLabels;
    RejectLabelledFunctionStatementBody(Alternate, Line, Column);
    if FStrictModeActive and
       (Alternate is TGocciaFunctionDeclaration) then
      raise TGocciaSyntaxError.Create(
        'Function declarations cannot be used as unbraced if-statement bodies in strict mode',
        Line, Column, FFileName, FSourceLines);
  end
  else
    Alternate := nil;

  Result := TGocciaIfStatement.Create(Condition, Consequent, Alternate,
    SourceSpanAtPosition(Line, Column));
end;

// Skips a complete template literal whose leading token (gttTemplate or
// gttTemplateHead) is at the cursor, leaving the cursor just past the closing
// backtick.  The error-recovery skips below (SkipBlock, SkipBalancedParens,
// SkipUntilSemicolon) and the speculative parenthesized-group probes
// (IsArrowFunction's SkipArrowDefaultExpression / SkipDestructuringPattern,
// IsMatchExpressionAhead, and ForHeadHasOwnSemicolon) must route templates
// through here: the '}' that closes a '${ ... }' substitution is lexed as a
// plain gttRightBrace under any non-template goal, so naive brace/paren counting
// would miscount it as a structural brace, stop early, and then re-scan the
// trailing span as a fresh, unterminated template literal.  After consuming that
// '}', the continuation span must be re-lexed with the template-tail goal,
// exactly as ParseTemplateLiteral does.
//
// The substitution body is scanned operand-aware (RegExp goal where an operand
// is expected, Div otherwise) so a '/' inside the substitution is classified as
// a regex literal vs a division operator just as the real parse would — a
// mis-lexed '/' would otherwise run a regex literal past the substitution's '}'.
procedure TGocciaParser.SkipTemplateLiteral;
begin
  TrySkipTemplateLiteral;
end;

// Steps over the template literal at the cursor in a skipped statement. Each
// substitution is a group stepped over as SkipToGroupClose steps over the
// groups of a skipped block, up to the `}` that closes it, so a `/` there gets
// the goal it needs after the `}` of a block in a function, as in a template
// inside a skipped block (SkipToGroupClose's own SkipTemplate), and an `async`
// or a `*` there makes `await` or `yield` an operator, as in a block. The part
// after that `}` is read again as the template's continuation.
procedure TGocciaParser.SkipTemplateAsGroups;
var
  SavedStackTop: Integer;
begin
  if Check(gttTemplate) then
  begin
    Advance;
    Exit;
  end;
  Advance; // gttTemplateHead: `...${
  SavedStackTop := FScanBracketTop;
  // The groups a scan has open around a substitution are not recorded (see
  // PopScanBracket).
  FScanRecordableFrom := FScanBracketTop;
  try
    repeat
      EnterNesting;
      try
        SkipToGroupClose(gttLeftBrace, gttRightBrace, False, True);
      finally
        LeaveNesting;
      end;
      // An unterminated substitution leaves the cursor at the end
      if not Check(gttRightBrace) then
        Exit;
      Advance;
    until ConsumeTemplateContinuation.TokenType = gttTemplateTail;
  finally
    FScanBracketTop := SavedStackTop;
    if FScanRecordableFrom > FScanBracketTop then
      FScanRecordableFrom := FScanBracketTop;
  end;
end;

// SkipTemplateLiteral for a scan. The goal a substitution's `/` is scanned
// under is a guess by the token before it, and a wrong one moves the end this
// skip finds for the template, to the end of the source at worst. It skips the
// whole template and answers True, or answers False where a template nested
// in it could not be skipped.
function TGocciaParser.TrySkipTemplateLiteral: Boolean;
var
  Depth: Integer;
  ScanState: TScanLexicalState;
  CurrentType: TGocciaTokenType;
  SavedStackTop: Integer;
  NestedSkipped: Boolean;

  function SubstitutionGoal: TGocciaLexicalGoal;
  begin
    if ScanState.NeedsOperand then
      Result := glgInputElementRegExp
    else
      Result := glgInputElementDiv;
  end;

begin
  Result := True;
  // A template with no substitutions is a single token.
  if Check(gttTemplate) then
  begin
    Advance;
    Exit;
  end;

  Advance; // gttTemplateHead: `...${
  SavedStackTop := FScanBracketTop;
  // The groups a scan has open around a substitution are not recorded (see
  // PopScanBracket).
  FScanRecordableFrom := FScanBracketTop;
  try
    repeat
      // Skip the substitution expression up to the '}' that closes it, treating
      // nested templates as units and balancing any inner object/block braces.
      Depth := 0;
      InitScanLexicalState(ScanState);
      while True do
      begin
        // Peek under the operand-aware goal *before* testing for EOF: a plain
        // IsAtEnd/Peek would lex the next token under the default goal and a '/'
        // would become a runaway regex literal that swallows the closing '}'.
        CurrentType := PeekWithLexicalGoal(SubstitutionGoal).TokenType;
        if CurrentType = gttEOF then
          Exit; // unterminated substitution; leave the cursor at EOF
        case CurrentType of
          gttTemplateHead, gttTemplate:
            begin
              EnterNesting;
              NestedSkipped := TrySkipTemplateLiteral;
              LeaveNesting;
              if not NestedSkipped then
                Exit(False);
              FinishScanTemplate(ScanState);
            end;
          gttLeftBrace:
            begin
              Inc(Depth);
              AdvanceScanLexicalState(ScanState, CurrentType);
              Advance;
            end;
          gttRightBrace:
            begin
              if Depth = 0 then
                Break;
              Dec(Depth);
              AdvanceScanLexicalState(ScanState, CurrentType);
              Advance;
            end;
        else
          AdvanceScanLexicalState(ScanState, CurrentType);
          Advance;
        end;
      end;
      EndScanLexicalState(ScanState);
      Advance; // gttRightBrace closing the substitution
      // Re-lex the following span with the template-tail goal so it becomes a
      // TemplateMiddle/TemplateTail token instead of a stray template start.
    until ConsumeTemplateContinuation.TokenType = gttTemplateTail;
  finally
    FScanBracketTop := SavedStackTop;
    if FScanRecordableFrom > FScanBracketTop then
      FScanRecordableFrom := FScanBracketTop;
  end;
end;

// Steps over the tokens after the opening bracket of a group, up to the
// closing bracket of ACloseType that pairs with it, and leaves the cursor on
// that bracket, or at the end of the source when nothing closes the group.
// Only brackets of the group's own kind (AOpenType) are counted. Each token is
// scanned with the goal the parse would give it: a `/` where an operand is
// expected, or after a token that ends none (the `}` of a block, the `)` of a
// statement's head, a keyword such as `typeof`), starts a regular expression,
// and a `/` after an operand divides. Where the parse asks for a token by name
// and gives a `/` back (ADR 0332), after a declaration's binding, its type
// or a type alias's, `debugger` or the label of `break` or `continue`, a `/`
// starts a regular expression too, and after the `}` of a function expression
// a `/` divides. A template literal is stepped over whole, each substitution
// as a group of its own (SkipTemplate). ABlock says the group is a block, as
// a function's body is, whose `:` ends a label or a case clause.
//
// `await` and `yield` read as operators, so that a `/` after one starts a
// regular expression, except where the kind of the function around them makes
// them names: in a function declared with `function` whose head says it is not
// async (for `await`) or not a generator (for `yield`), up to an `async` (or a
// `*`) in its body, which may begin a method or arrow of that kind. A method or
// arrow has no kind of its own here: one of either kind has an `async` or a
// `*` before its body, and in one of neither kind inside an async function or
// a generator `await` and `yield` still read as operators. AKindFollowsAsync
// says an `async` or a `*` makes them operators outside a `function`'s body
// too, as in a block, which was read as regular expressions throughout; in a
// statement's head, which was read by the kind of the place it stands in, it
// does not.
procedure TGocciaParser.SkipToGroupClose(const AOpenType,
  ACloseType: TGocciaTokenType; const ABlock, AKindFollowsAsync: Boolean);
type
  // The body of a function declared with `function`: the bracket depth while
  // it is open (FScanBracketTop), whether the function is an expression, whose
  // `}` ends an operand, and the kind of the function around it.
  TSkipFunctionFrame = record
    Level: Integer;
    IsExpression: Boolean;
    SavedInAsyncFunction, SavedInGeneratorFunction: Integer;
  end;
  // Where a head that began with `function` is: after `function` or its `*`,
  // after the name, in the type parameters, after them, in the parameters,
  // after them, and in the return type.
  TSkipFunctionHead = (sfhNone, sfhKeyword, sfhName, sfhTypeParameters,
    sfhAfterTypeParameters, sfhParameters, sfhAfterParameters, sfhReturnType);
  // Where a declaration is, at one bracket depth: where a binding goes, after
  // one, in its type, or in its initializer; or where a type alias's name
  // goes, and after it, up to its `=`.
  TSkipDeclarationPlace = (sdpNone, sdpBinding, sdpAfterBinding, sdpType,
    sdpInitializer, sdpAliasName, sdpAfterAliasName);
  TSkipDeclaration = record
    Place: TSkipDeclarationPlace;
    TypeStart, AngleDepth: Integer;
  end;
  // Where a class that began with `class` is: after `class`, after its name or
  // its type parameters, in them, in its `extends` or `implements` clause, and
  // in its body.
  TSkipClassPlace = (scpKeyword, scpName, scpTypeParameters, scpHeritage,
    scpBody);
  // A class at the bracket depth Level, where its `class` stands, and whether
  // it is an expression, whose `}` ends an operand. BodyLevel is the depth
  // inside its body.
  TSkipClass = record
    Level, BodyLevel, AngleDepth: Integer;
    Place: TSkipClassPlace;
    IsExpression: Boolean;
  end;
var
  Depth: Integer;
  CurrentType: TGocciaTokenType;
  ScanState: TScanLexicalState;
  AfterTopLevelAwait: Boolean;
  Frames: array of TSkipFunctionFrame;
  FrameCount: Integer;
  SavedInAsyncFunction, SavedInGeneratorFunction: Integer;
  // The head that began with `function` at HeadLevel, and its kind.
  Head: TSkipFunctionHead;
  HeadLevel, HeadKeyword, HeadTypeStart, HeadAngleDepth: Integer;
  HeadAsync, HeadGenerator, HeadExpression: Boolean;
  // The `{` at the cursor opens the body of that head.
  BodyAfter: Boolean;
  // The declaration at each bracket depth.
  Declarations: array of TSkipDeclaration;
  // The classes open around the cursor, the innermost last: a class in
  // another's `extends` clause, or in its body, comes after it.
  Classes: array of TSkipClass;
  ClassCount: Integer;
  // The `{` at the cursor opens the body of the innermost class.
  ClassBodyAfter: Boolean;

  function TypeAt(const AIndex: Integer): TGocciaTokenType;
  begin
    if (AIndex < 0) or (AIndex >= FTokens.Count) then
      Exit(gttEOF);
    Result := FTokens[AIndex].TokenType;
  end;

  // Whether the token at AIndex is the unescaped identifier ALexeme.
  function IsWordAt(const AIndex: Integer; const ALexeme: string): Boolean;
  begin
    Result := (TypeAt(AIndex) = gttIdentifier) and
      (FTokens[AIndex].Lexeme = ALexeme) and
      not FTokens[AIndex].ContainsEscape;
  end;

  function LineBreakBeforeCurrent: Boolean;
  begin
    Result := (FCurrent > 0) and
      HasLineTerminatorBetween(FTokens[FCurrent - 1], FTokens[FCurrent]);
  end;

  procedure EnsureDeclaration(const ALevel: Integer);
  var
    Index: Integer;
  begin
    if ALevel < Length(Declarations) then
      Exit;
    Index := Length(Declarations);
    SetLength(Declarations, ALevel * 2 + 4);
    while Index < Length(Declarations) do
    begin
      Declarations[Index].Place := sdpNone;
      Inc(Index);
    end;
  end;

  function NextGoal: TGocciaLexicalGoal;
  begin
    if ScanState.NeedsOperand or not ScanState.PreviousWasCompleteOperand then
      Exit(glgInputElementRegExp);
    // The parse asks for `=`, `,` or `;` after a binding, and gives a `/`
    // back to start the next statement (ADR 0332): `let a`, then `/re/` on the
    // next line under ASI. No `/` goes on with a type either.
    if (FScanBracketTop < Length(Declarations)) and
       (Declarations[FScanBracketTop].Place in [sdpAfterBinding, sdpType]) then
      Exit(glgInputElementRegExp);
    // `debugger`, and the label of `break` or `continue`, end their statement
    if (IsWordAt(FCurrent - 1, KEYWORD_DEBUGGER) and
        not (TypeAt(FCurrent - 2) in [gttDot, gttOptionalChaining,
          gttHash])) or
       ((TypeAt(FCurrent - 1) = gttIdentifier) and
        (TypeAt(FCurrent - 2) in [gttBreak, gttContinue]) and
        not HasLineTerminatorBetween(FTokens[FCurrent - 2],
          FTokens[FCurrent - 1])) then
      Exit(glgInputElementRegExp);
    Result := glgInputElementDiv;
  end;

  procedure PushFrame(const ALevel: Integer; const AAsync, AGenerator,
    AExpression: Boolean);
  begin
    if FrameCount >= Length(Frames) then
      SetLength(Frames, FrameCount * 2 + 4);
    Frames[FrameCount].Level := ALevel;
    Frames[FrameCount].IsExpression := AExpression;
    Frames[FrameCount].SavedInAsyncFunction := FInAsyncFunction;
    Frames[FrameCount].SavedInGeneratorFunction := FInGeneratorFunction;
    Inc(FrameCount);
    Inc(FFunctionDepth);
    FInAsyncFunction := Ord(AAsync);
    FInGeneratorFunction := Ord(AGenerator);
  end;

  procedure PopFrame;
  begin
    Dec(FrameCount);
    Dec(FFunctionDepth);
    FInAsyncFunction := Frames[FrameCount].SavedInAsyncFunction;
    FInGeneratorFunction := Frames[FrameCount].SavedInGeneratorFunction;
  end;

  // Counts the `<` and `>` of a type, as `>>` closes two.
  procedure CountAngle(const AType: TGocciaTokenType; var ADepth: Integer);
  begin
    case AType of
      gttLess:
        Inc(ADepth);
      gttGreater:
        Dec(ADepth);
      gttRightShift:
        Dec(ADepth, 2);
      gttUnsignedRightShift:
        Dec(ADepth, 3);
    end;
    if ADepth < 0 then
      ADepth := 0;
  end;

  // Follows the head that began with `function` up to its body. A head that
  // goes another way is no function's, and its body none of this step's own.
  procedure FollowHead(const AType: TGocciaTokenType);
  begin
    case Head of
      sfhKeyword:
        if (AType = gttStar) and (FCurrent - 1 = HeadKeyword) then
          HeadGenerator := True
        else if IsIdentifierNameToken(AType) then
          Head := sfhName
        else if AType = gttLess then
        begin
          Head := sfhTypeParameters;
          HeadAngleDepth := 1;
        end
        else if AType = gttLeftParen then
          Head := sfhParameters
        else
          Head := sfhNone;
      sfhName, sfhAfterTypeParameters:
        if (Head = sfhName) and (AType = gttLess) then
        begin
          Head := sfhTypeParameters;
          HeadAngleDepth := 1;
        end
        else if AType = gttLeftParen then
          Head := sfhParameters
        else
          Head := sfhNone;
      sfhTypeParameters:
        begin
          CountAngle(AType, HeadAngleDepth);
          if HeadAngleDepth = 0 then
            Head := sfhAfterTypeParameters;
        end;
      sfhAfterParameters:
        if AType = gttLeftBrace then
          BodyAfter := True
        else if AType = gttColon then
        begin
          Head := sfhReturnType;
          HeadTypeStart := FCurrent + 1;
          HeadAngleDepth := 0;
        end
        else
          Head := sfhNone;
      sfhReturnType:
        if HeadAngleDepth > 0 then
          CountAngle(AType, HeadAngleDepth)
        else if (FCurrent > HeadTypeStart) and
                not TypeTokenExpectsOperand(FCurrent - 1, HeadTypeStart,
                  Peek) and
                ((AType = gttLeftBrace) or
                 (FAutomaticSemicolonInsertion and LineBreakBeforeCurrent and
                  not TypeContinuesAcrossLineBreak(FCurrent - 1,
                    HeadTypeStart, False, glgInputElementDiv))) then
        begin
          // The body, or under ASI the end of an overload signature, follows
          // a complete type, as SkipUnsupportedFunctionSignature reads it
          if AType = gttLeftBrace then
            BodyAfter := True
          else
            Head := sfhNone;
        end
        else if AType = gttSemicolon then
          Head := sfhNone
        else
          CountAngle(AType, HeadAngleDepth);
    end;
    if BodyAfter then
      Head := sfhNone;
  end;

  // Follows the declaration at the token's own depth.
  procedure FollowDeclaration(const AType: TGocciaTokenType);
  var
    Level: Integer;
  begin
    Level := FScanBracketTop;
    EnsureDeclaration(Level);
    if (AType in [gttLet, gttConst, gttVar]) and
       not (TypeAt(FCurrent - 1) in [gttDot, gttOptionalChaining]) then
    begin
      Declarations[Level].Place := sdpBinding;
      Exit;
    end;
    // `type T = ...` where a statement starts, whose type a line break ends
    // under ASI as a declaration's does
    if IsWordAt(FCurrent, KEYWORD_TYPE) and
       ((TypeAt(FCurrent - 1) in [gttEOF, gttSemicolon, gttLeftBrace,
          gttRightBrace, gttExport]) or
        IsWordAt(FCurrent - 1, KEYWORD_DECLARE) or
        (FAutomaticSemicolonInsertion and LineBreakBeforeCurrent)) then
    begin
      Declarations[Level].Place := sdpAliasName;
      Exit;
    end;
    case Declarations[Level].Place of
      sdpBinding:
        if IsIdentifierBindingToken(AType) then
          Declarations[Level].Place := sdpAfterBinding
        else if AType in [gttLeftBrace, gttLeftBracket] then
          // A pattern, whose initializer follows it
          Declarations[Level].Place := sdpInitializer
        else
          Declarations[Level].Place := sdpNone;
      sdpAfterBinding:
        case AType of
          gttColon:
            begin
              Declarations[Level].Place := sdpType;
              Declarations[Level].TypeStart := FCurrent + 1;
              Declarations[Level].AngleDepth := 0;
            end;
          gttAssign:
            Declarations[Level].Place := sdpInitializer;
          gttComma:
            Declarations[Level].Place := sdpBinding;
          gttNot:
            ; // `let a!: T`
        else
          Declarations[Level].Place := sdpNone;
        end;
      sdpType:
        if (Declarations[Level].AngleDepth = 0) and
           FAutomaticSemicolonInsertion and LineBreakBeforeCurrent and
           not TypeContinuesAcrossLineBreak(FCurrent - 1,
             Declarations[Level].TypeStart, False, glgInputElementDiv) then
          Declarations[Level].Place := sdpNone
        else if (Declarations[Level].AngleDepth = 0) and
                (AType = gttAssign) then
          Declarations[Level].Place := sdpInitializer
        else if (Declarations[Level].AngleDepth = 0) and
                (AType = gttComma) then
          Declarations[Level].Place := sdpBinding
        else if AType = gttSemicolon then
          Declarations[Level].Place := sdpNone
        else
          CountAngle(AType, Declarations[Level].AngleDepth);
      sdpInitializer:
        if AType = gttComma then
          Declarations[Level].Place := sdpBinding
        else if AType = gttSemicolon then
          Declarations[Level].Place := sdpNone;
      sdpAliasName:
        if IsIdentifierBindingToken(AType) and not LineBreakBeforeCurrent then
        begin
          Declarations[Level].Place := sdpAfterAliasName;
          Declarations[Level].AngleDepth := 0;
        end
        else
          Declarations[Level].Place := sdpNone;
      sdpAfterAliasName:
        if (Declarations[Level].AngleDepth = 0) and (AType = gttAssign) then
        begin
          Declarations[Level].Place := sdpType;
          Declarations[Level].TypeStart := FCurrent + 1;
        end
        else if (Declarations[Level].AngleDepth > 0) or (AType = gttLess) then
          CountAngle(AType, Declarations[Level].AngleDepth)
        else
          Declarations[Level].Place := sdpNone;
    end;
  end;

  // Whether the function whose head starts at AStart (its `async`, or its
  // `function`), or the class at AStart, is an expression: it comes after a
  // token that only an operand follows, so `x = function () {} / 2` and
  // `x = class {} / 2` divide after their `}`. A type's `>` or `void` may end a
  // statement before a declaration on the next line under ASI, and so do a
  // `return` or a `!` that ends its line, and a property named by a keyword:
  // a `>`, `>>`, `>>>` or `void` is one such token only on the line of the
  // `function` or `class`, as in `a > class {}` and `void class {}`. So is an
  // `await` or a `yield` that the scan took for an operator, which leaves the
  // operand to come (`await class {} / 2`), except a `yield` that ends its
  // line, which ends the statement. A `:` is one such token only where the
  // scan took it for a conditional's or a property's (ColonWasExpression), and
  // not a label's or a `case`'s.
  function FunctionIsOperand(const AStart: Integer): Boolean;
  var
    Before: Integer;
    SameLine: Boolean;
  begin
    Before := AStart - 1;
    // A property named by a keyword (`a.class`), but not the bracket of an
    // optional call or index (`f?.(class {} / 2)`).
    if (TypeAt(Before - 1) in [gttDot, gttOptionalChaining]) and
       not (TypeAt(Before) in [gttLeftParen, gttLeftBracket]) then
      Exit(False);
    SameLine := (Before >= 0) and
      not HasLineTerminatorBetween(FTokens[Before], FTokens[AStart]);
    if (TypeAt(Before) in [gttReturn, gttNot]) and not SameLine then
      Exit(False);
    if TypeAt(Before) = gttColon then
      Exit(ScanState.ColonWasExpression);
    if TypeAt(Before) in [gttGreater, gttRightShift, gttUnsignedRightShift,
       gttVoid] then
      Exit(SameLine);
    if (TypeAt(Before) = gttIdentifier) and
       (IsWordAt(Before, KEYWORD_AWAIT) or IsWordAt(Before, KEYWORD_YIELD)) then
      Exit(not ScanState.PreviousWasCompleteOperand and
        (SameLine or not IsWordAt(Before, KEYWORD_YIELD)));
    Result := TypeAt(Before) in [
      gttAssign, gttPlusAssign, gttMinusAssign, gttStarAssign, gttSlashAssign,
      gttPercentAssign, gttPowerAssign, gttNullishCoalescingAssign,
      gttLogicalAndAssign, gttLogicalOrAssign, gttBitwiseAndAssign,
      gttBitwiseOrAssign, gttBitwiseXorAssign, gttLeftShiftAssign,
      gttRightShiftAssign, gttUnsignedRightShiftAssign, gttLeftParen,
      gttLeftBracket, gttComma, gttQuestion, gttArrow, gttReturn, gttThrow,
      gttNot, gttAnd, gttOr, gttNullishCoalescing, gttPlus, gttMinus, gttStar,
      gttSlash, gttPercent, gttPower, gttEqual, gttNotEqual, gttLooseEqual,
      gttLooseNotEqual, gttLess, gttLessEqual, gttGreaterEqual, gttBitwiseAnd,
      gttBitwiseOr, gttBitwiseXor, gttBitwiseNot, gttLeftShift, gttTypeof,
      gttIn, gttInstanceof, gttNew, gttExtends, gttSpread, gttTemplateHead,
      gttTemplateMiddle, gttCase, gttDelete];
  end;

  procedure PushClass(const AExpression: Boolean);
  begin
    if ClassCount >= Length(Classes) then
      SetLength(Classes, ClassCount * 2 + 4);
    Classes[ClassCount].Level := FScanBracketTop;
    Classes[ClassCount].BodyLevel := -1;
    Classes[ClassCount].AngleDepth := 0;
    Classes[ClassCount].Place := scpKeyword;
    Classes[ClassCount].IsExpression := AExpression;
    Inc(ClassCount);
  end;

  // Follows the head of the innermost class up to its body, at the depth of
  // its `class`. A head that goes another way, as `{ class: 1 }` or a method
  // named `class` does, is no class's. The `extends` clause holds an
  // expression, which may hold any bracket and further classes, each a level
  // of its own (ES2026 §15.7 ClassHeritage); at the clause's own depth only a
  // `{` where its operand starts (an object literal, after `extends` or `new`),
  // the body of a function expression and one inside a type argument list
  // come before the body's.
  procedure FollowClassHead(const AType: TGocciaTokenType);
  var
    Top: Integer;
  begin
    Top := ClassCount - 1;
    case Classes[Top].Place of
      scpKeyword, scpName:
        if AType = gttLeftBrace then
          ClassBodyAfter := True
        else if AType = gttExtends then
          Classes[Top].Place := scpHeritage
        // `implements` is reserved in a class, which is strict mode code, so
        // it names no class: `class implements I {}` (TypeScript)
        else if IsWordAt(FCurrent, KEYWORD_IMPLEMENTS) then
          Classes[Top].Place := scpHeritage
        else if AType = gttLess then
        begin
          Classes[Top].Place := scpTypeParameters;
          Classes[Top].AngleDepth := 1;
        end
        else if (Classes[Top].Place = scpKeyword) and
                IsIdentifierNameToken(AType) then
          Classes[Top].Place := scpName
        else
          Dec(ClassCount);
      scpTypeParameters:
        begin
          CountAngle(AType, Classes[Top].AngleDepth);
          if Classes[Top].AngleDepth = 0 then
            Classes[Top].Place := scpName;
        end;
      scpHeritage:
        if Classes[Top].AngleDepth > 0 then
          CountAngle(AType, Classes[Top].AngleDepth)
        else if AType = gttLess then
          Classes[Top].AngleDepth := 1
        else if (AType = gttLeftBrace) and not BodyAfter and
                not (TypeAt(FCurrent - 1) in [gttExtends, gttNew]) and
                not IsWordAt(FCurrent - 1, KEYWORD_IMPLEMENTS) then
          ClassBodyAfter := True;
    end;
  end;

  // Before the scan state takes the token at the cursor.
  procedure BeforeToken(const AType: TGocciaTokenType);
  begin
    FollowDeclaration(AType);
    if (Head <> sfhNone) and (FScanBracketTop = HeadLevel) then
      FollowHead(AType);
    if (ClassCount > 0) and (Classes[ClassCount - 1].Place <> scpBody) and
       (FScanBracketTop = Classes[ClassCount - 1].Level) then
      FollowClassHead(AType);
    if (AType = gttClass) and
       not (TypeAt(FCurrent - 1) in [gttDot, gttOptionalChaining, gttHash]) then
      PushClass(FunctionIsOperand(FCurrent));
    if (AType = gttFunction) and
       not (TypeAt(FCurrent - 1) in [gttDot, gttOptionalChaining]) then
    begin
      Head := sfhKeyword;
      HeadLevel := FScanBracketTop;
      HeadKeyword := FCurrent;
      HeadAsync := IsWordAt(FCurrent - 1, KEYWORD_ASYNC) and
        not HasLineTerminatorBetween(FTokens[FCurrent - 1],
          FTokens[FCurrent]);
      HeadGenerator := False;
      HeadExpression := FunctionIsOperand(FCurrent - Ord(HeadAsync));
    end;
  end;

  // Steps over the template literal at the cursor. Each substitution is a
  // group of this step's own, read with the goals and the function kinds
  // around it, up to the `}` that closes it; the part after that `}` is read
  // again as the template's continuation, as ParseTemplateLiteral reads it.
  procedure SkipTemplate(const AType: TGocciaTokenType);
  var
    SavedStackTop: Integer;
  begin
    Advance;
    if AType = gttTemplate then
      Exit;
    SavedStackTop := FScanBracketTop;
    // The groups a scan has open around a substitution are not recorded (see
    // PopScanBracket).
    FScanRecordableFrom := FScanBracketTop;
    try
      repeat
        EnterNesting;
        try
          SkipToGroupClose(gttLeftBrace, gttRightBrace, False,
            AKindFollowsAsync or (FrameCount > 0));
        finally
          LeaveNesting;
        end;
        // An unterminated substitution leaves the cursor at the end
        if not Check(gttRightBrace) then
          Exit;
        Advance;
      until ConsumeTemplateContinuation.TokenType = gttTemplateTail;
    finally
      FScanBracketTop := SavedStackTop;
      if FScanRecordableFrom > FScanBracketTop then
        FScanRecordableFrom := FScanBracketTop;
    end;
  end;

  // After the scan state took the token at the cursor.
  procedure AfterToken(const AType: TGocciaTokenType);
  begin
    if AType in [gttLeftBrace, gttLeftParen, gttLeftBracket] then
    begin
      EnsureDeclaration(FScanBracketTop);
      Declarations[FScanBracketTop].Place := sdpNone;
    end;
    if BodyAfter and (AType = gttLeftBrace) then
      PushFrame(FScanBracketTop, HeadAsync, HeadGenerator, HeadExpression);
    BodyAfter := False;
    if ClassBodyAfter and (AType = gttLeftBrace) then
    begin
      Classes[ClassCount - 1].Place := scpBody;
      Classes[ClassCount - 1].BodyLevel := FScanBracketTop;
    end;
    ClassBodyAfter := False;
    // A class whose body closes, or whose head a closing bracket leaves. The
    // `}` of a class expression's body ends an operand: a `/` after it divides.
    while (ClassCount > 0) and
          (((Classes[ClassCount - 1].Place = scpBody) and
            (FScanBracketTop < Classes[ClassCount - 1].BodyLevel)) or
           ((Classes[ClassCount - 1].Place <> scpBody) and
            (FScanBracketTop < Classes[ClassCount - 1].Level))) do
    begin
      if (Classes[ClassCount - 1].Place = scpBody) and
         Classes[ClassCount - 1].IsExpression then
      begin
        ScanState.NeedsOperand := False;
        ScanState.PreviousWasCompleteOperand := True;
      end;
      Dec(ClassCount);
    end;
    if (Head = sfhParameters) and (AType = gttRightParen) and
       (FScanBracketTop = HeadLevel) then
      Head := sfhAfterParameters;
    if (Head <> sfhNone) and (FScanBracketTop < HeadLevel) then
      Head := sfhNone;
    while (FrameCount > 0) and
          (FScanBracketTop < Frames[FrameCount - 1].Level) do
    begin
      if Frames[FrameCount - 1].IsExpression then
      begin
        ScanState.NeedsOperand := False;
        ScanState.PreviousWasCompleteOperand := True;
      end;
      PopFrame;
    end;
    // An `async` or a `*` may begin a method or arrow of that kind, whose
    // `await` or `yield` is an operator
    if (AKindFollowsAsync or (FrameCount > 0)) and ((AType = gttStar) or
       ((AType = gttIdentifier) and IsWordAt(FCurrent, KEYWORD_ASYNC) and
        not (TypeAt(FCurrent - 1) in [gttDot, gttOptionalChaining,
          gttHash]))) then
      if AType = gttStar then
        FInGeneratorFunction := 1
      else
        FInAsyncFunction := 1;
  end;

begin
  Depth := 1;
  AfterTopLevelAwait := False;
  FrameCount := 0;
  Head := sfhNone;
  HeadLevel := -1;
  HeadKeyword := -1;
  HeadTypeStart := -1;
  HeadAngleDepth := 0;
  HeadAsync := False;
  HeadGenerator := False;
  HeadExpression := False;
  BodyAfter := False;
  ClassCount := 0;
  ClassBodyAfter := False;
  SavedInAsyncFunction := FInAsyncFunction;
  SavedInGeneratorFunction := FInGeneratorFunction;
  InitScanLexicalState(ScanState);
  if ABlock then
    PushScanBracket(sbkBlockBrace, -1);
  try
    while True do
    begin
      try
        CurrentType := PeekWithLexicalGoal(NextGoal).TokenType;
      except
        on TGocciaLexerError do
        begin
          if AfterTopLevelAwait then
            FAmbiguousTopLevelAwait := True;
          raise;
        end;
      end;
      if CurrentType = gttEOF then
        Break;
      if CurrentType = AOpenType then
        Inc(Depth)
      else if CurrentType = ACloseType then
      begin
        Dec(Depth);
        if Depth = 0 then
          Break;
      end;
      BeforeToken(CurrentType);
      if CurrentType in [gttTemplateHead, gttTemplate] then
      begin
        AfterTopLevelAwait := False;
        SkipTemplate(CurrentType);
        FinishScanTemplate(ScanState);
        AfterToken(CurrentType);
        Continue;
      end;
      AfterTopLevelAwait := False;
      AdvanceScanLexicalState(ScanState, CurrentType);
      AfterToken(CurrentType);
      if (CurrentType = gttIdentifier) and
         not (Previous.TokenType in [gttDot, gttOptionalChaining, gttHash]) then
      begin
        if CheckUnescapedIdentifierKeyword(KEYWORD_AWAIT) then
        begin
          if IsAwaitOperatorContext then
            AfterTopLevelAwait := FDetectModuleGoal and
              not FScriptAwaitFallback and (FFunctionDepth = 0) and
              (FStaticBlockFunctionDepth < 0)
          else
            ScanState.PreviousWasCompleteOperand := True;
        end
        else if CheckUnescapedIdentifierKeyword(KEYWORD_YIELD) and
                (FInGeneratorFunction = 0) then
          ScanState.PreviousWasCompleteOperand := True;
      end;
      Advance;
    end;
  finally
    while FrameCount > 0 do
      PopFrame;
    FInAsyncFunction := SavedInAsyncFunction;
    FInGeneratorFunction := SavedInGeneratorFunction;
    EndScanLexicalState(ScanState);
  end;
end;

procedure TGocciaParser.SkipBlock;
begin
  Consume(gttLeftBrace, 'Expected "{"',
    SSuggestOpenBraceBlock);
  SkipToGroupClose(gttLeftBrace, gttRightBrace, True, True);
  Consume(gttRightBrace, 'Expected "}"',
    SSuggestCloseBlock);
end;

// AKindFollowsAsync is SkipToGroupClose's: a loop or `with` head that is
// skipped where it stands is read by the kind of the function around it, and
// the head of a statement inside a skipped body as a block's groups are read.
procedure TGocciaParser.SkipBalancedParens(const AKindFollowsAsync: Boolean);
begin
  Consume(gttLeftParen, 'Expected "("',
    SSuggestOpenParenExpression);
  SkipToGroupClose(gttLeftParen, gttRightParen, False, AKindFollowsAsync);
  Consume(gttRightParen, 'Expected ")"',
    SSuggestCloseParenExpression);
end;

// Steps over the statement at the cursor, the body of a skipped loop or `with`
// statement. A statement that holds statements ends where its last one ends,
// as its parse ends it: an `if` after its `else` branch, a `do` after the `;`
// of its `while (...)`, a loop or `with` after its body, a `try` after its
// last block and a labelled statement after the statement it labels. A walk
// to the first `;` instead stopped inside them: `if (a) b(); else c();` left
// the `else` to be parsed, and `try {} finally {}` or a nested loop took the
// statement after it up to that statement's `;`. A statement that starts as an
// expression statement ends at a line break it cannot go on across, with or
// without ASI, as ExpressionStatement ends it; any other ends at its `;`, or
// where ASI ends it.
procedure TGocciaParser.SkipStatementOrBlock;
begin
  EnterNesting;
  try
    if Check(gttLeftBrace) then
      SkipBlock
    else if Match(gttIf) then
    begin
      SkipBalancedParens(True);
      SkipStatementOrBlock;
      if Match(gttElse) then
        SkipStatementOrBlock;
    end
    else if Match(gttDo) then
    begin
      SkipStatementOrBlock;
      Consume(gttWhile, 'Expected "while" after do body',
        SSuggestAddWhileAfterDo);
      SkipBalancedParens(True);
      ConsumeDoWhileSemicolonOrASI('Expected ";" after do-while statement',
        SSuggestAddSemicolon);
    end
    else if Match(gttFor) then
    begin
      if CheckUnescapedIdentifierKeyword(KEYWORD_AWAIT) then
        Advance;
      SkipBalancedParens(True);
      SkipStatementOrBlock;
    end
    else if Match(gttWhile) or Match(gttWith) then
    begin
      SkipBalancedParens(True);
      SkipStatementOrBlock;
    end
    else if Match(gttSwitch) then
    begin
      SkipBalancedParens(True);
      SkipBlock;
    end
    else if Match(gttTry) then
    begin
      SkipBlock;
      if Match(gttCatch) then
      begin
        if Check(gttLeftParen) then
          SkipBalancedParens(True);
        SkipBlock;
      end;
      if Match(gttFinally) then
        SkipBlock;
    end
    else if IsLabelIdentifierToken(Peek.TokenType) and
            CheckNextWithLexicalGoal(gttColon, glgInputElementDiv) then
    begin
      Advance;
      Advance;
      SkipStatementOrBlock;
    end
    // A function declaration as an if statement's body (ES2026 B.3.3, in
    // non-strict code) or as a labelled statement ends at its body's `}`, as
    // the declaration does.
    else if Match(gttFunction) then
      SkipUnsupportedFunctionSignature(False)
    else if CheckUnescapedIdentifierKeyword(KEYWORD_ASYNC) and
            CheckNextWithLexicalGoal(gttFunction, glgInputElementDiv) and
            not HasLineTerminatorBetween(Peek, FTokens[FCurrent + 1]) then
    begin
      Advance;
      Advance;
      SkipUnsupportedFunctionSignature(True);
    end
    else if (Peek.TokenType in [gttVar, gttLet, gttConst, gttClass,
              gttReturn, gttThrow, gttBreak, gttContinue,
              gttSemicolon]) or
            CheckUnescapedIdentifierKeyword(KEYWORD_DEBUGGER) then
      SkipUntilSemicolon(ssmStatement)
    else
      SkipUntilSemicolon(ssmExpressionStatement);
  finally
    LeaveNesting;
  end;
end;

// AIsAsync: the function is an async one, whose body reads `await` as the
// operator.
procedure TGocciaParser.SkipUnsupportedFunctionSignature(
  const AIsAsync: Boolean);
var
  StartIndex, SkippedStart: Integer;
  BracketStack: TTypeBracketStack;
  IsGenerator: Boolean;
  SavedInAsyncFunction, SavedInGeneratorFunction: Integer;
begin
  IsGenerator := Check(gttStar);
  if IsGenerator then
    Advance;
  if IsIdentifierBindingToken(PeekWithLexicalGoal(glgInputElementDiv).TokenType) or
     Check(gttLet) then
    Advance;

  if CheckWithLexicalGoal(gttLess, glgInputElementDiv) then
    CollectGenericParameters;

  // The head reads as a function's head that is not skipped does: no
  // expression starts after the name or the type parameters, and a token there
  // that is not the '(' is refused where it stands (ADR 0329, #3438). Skipped
  // past, it left the rest of the line to be parsed as an expression.
  if not CheckWithLexicalGoal(gttLeftParen, glgInputElementDiv) then
    RaiseSyntaxErrorAtCursor('Expected "(" before function parameters',
      SSuggestOpenParenMethodParameterList);

  BracketStack.Initialize;
  BracketStack.Open(tbkParenthesis, FCurrent);
  Advance;
  StartIndex := FCurrent;
  while not IsAtEnd and (BracketStack.Count > 0) do
  begin
    SplitGreaterInTypeSyntax(BracketStack.OpenAngleRun);
    if StepTypeScannerToken(BracketStack, StartIndex, True,
         tlsrGenericFunctionType, SkippedStart) = tssrToken then
      Advance;
  end;
  CheckUnclosedTypeBracket(BracketStack);

  if Check(gttColon) then
  begin
    Advance;

    BracketStack.Initialize;
    StartIndex := FCurrent;
    while not IsAtEnd do
    begin
      SplitGreaterInTypeSyntax(BracketStack.OpenAngleRun);
      if BracketStack.Count = 0 then
      begin
        if Check(gttSemicolon) then
          Break;
        if Check(gttLeftBrace) and (FCurrent > StartIndex) and
           not TypeTokenExpectsOperand(FCurrent - 1, StartIndex, Peek) then
          Break;
        // Under ASI a line break ends a complete return type, as it ends the
        // return type of a function that is read (CollectTypeAnnotation): an
        // overload signature, or a body on the next line.
        if FAutomaticSemicolonInsertion and (FCurrent > StartIndex) and
           HasLineTerminatorBeforePeek and
           not TypeContinuesAcrossLineBreak(FCurrent - 1, StartIndex, False,
             glgInputElementDiv) then
          Break;
      end;

      if StepTypeScannerToken(BracketStack, StartIndex, True,
           tlsrGenericFunctionType, SkippedStart) = tssrToken then
        Advance;
    end;
    CheckUnclosedTypeBracket(BracketStack);
  end;

  if Check(gttLeftBrace) then
  begin
    // The body is skipped as the function's own: `await` and `yield` there
    // are names or operators as the function's kind makes them, which decides
    // whether a `/` after one divides.
    SavedInAsyncFunction := FInAsyncFunction;
    SavedInGeneratorFunction := FInGeneratorFunction;
    Inc(FFunctionDepth);
    FInAsyncFunction := Ord(AIsAsync);
    FInGeneratorFunction := Ord(IsGenerator);
    try
      SkipBlock;
    finally
      Dec(FFunctionDepth);
      FInAsyncFunction := SavedInAsyncFunction;
      FInGeneratorFunction := SavedInGeneratorFunction;
    end;
  end
  else if Check(gttSemicolon) then
    Advance;
end;

function TGocciaParser.TryConsumeAsyncFunction(
  const AAsyncLine, AAsyncColumn: Integer): TAsyncFunctionCheck;
begin
  // 'async' and 'function' must be on the same line (no line terminator)
  if not Check(gttFunction) or HasLineTerminatorBeforePeek then
    Exit(afcNotMatched);

  Advance; // consume 'function'

  if not FFunctionDeclarationsEnabled then
  begin
    AddUnsupportedFeatureWarning('''async function'' is not supported in GocciaScript',
      'Use async arrow functions: const name = async (...) => { ... }; for this binding, use async method shorthand: ({ async m(...) {} }).m',
      AAsyncLine, AAsyncColumn);
    SkipUnsupportedFunctionSignature(True);
    Exit(afcDisabled);
  end;

  Result := afcReady;
end;

// Whether the `type` at the cursor is the type-only modifier of the import or export specifier it starts, as
// TypeScript's parseImportOrExportSpecifier reads it. `type` followed by a module export name (any IdentifierName,
// reserved words included, or a string) is the modifier: `{ type default as T }`. After `type as`, the modifier
// needs what follows to be a whole specifier: `{ type as }` and `{ type as as x }` are type-only (the name `as`),
// while `{ type as x }` and `{ type as as }` import or export the name `type`.
function TGocciaParser.IsTypeOnlySpecifierModifier: Boolean;

  // No expression starts after `type`, `type as` or `type as as` in a list of
  // specifiers: a `/` there is an operator (AsksAsOperator).
  function IsNameAt(const AOffset: Integer): Boolean;
  begin
    EnsureToken(FCurrent + AOffset, glgInputElementDiv);
    Result := (FCurrent + AOffset < FTokens.Count) and
      ((FTokens[FCurrent + AOffset].TokenType = gttString) or
       IsIdentifierNameToken(FTokens[FCurrent + AOffset].TokenType));
  end;

  function IsAsAt(const AOffset: Integer): Boolean;
  begin
    EnsureToken(FCurrent + AOffset, glgInputElementDiv);
    Result := (FCurrent + AOffset < FTokens.Count) and
      (FTokens[FCurrent + AOffset].TokenType = gttAs);
  end;

begin
  if not CheckUnescapedIdentifierKeyword(KEYWORD_TYPE) then
    Exit(False);
  if not IsAsAt(1) then
    Exit(IsNameAt(1));
  // `type as as <name>` is type-only; `type as as` names `type`
  if IsAsAt(2) then
    Exit(IsNameAt(3));
  // `type as <name>` names `type`; `type as` alone is type-only
  Result := not IsNameAt(2);
end;

function TGocciaParser.VarStatement: TGocciaStatement;
var
  Line, Column: Integer;
  Name: string;
  HasDefiniteAssignment: Boolean;
  Variables: TArray<TGocciaVariableInfo>;
  VariableCount: Integer;

  function ConsumeVarBindingName: TGocciaToken;
  begin
    if Check(gttLet) and EffectiveNonStrictModeEnabled then
      Exit(Advance);
    Result := ConsumeIdentifierBinding('Expected variable name',
      SSuggestProvideVariableName);
  end;
begin
  Line := Previous.StartLine;
  Column := Previous.Column;

  if not FVarDeclarationsEnabled then
  begin
    AddUnsupportedFeatureWarning(SVarDeclarationsDisabled, SSuggestLetOrConst,
      Line, Column);
    SkipUntilSemicolon(ssmVarDeclaration);
    Result := TGocciaEmptyStatement.Create(SourceSpanAtPosition(Line, Column));
    Exit;
  end;

  VariableCount := 0;

  repeat
    SetLength(Variables, VariableCount + 1);

    if Check(gttLeftBracket) or Check(gttLeftBrace) then
    begin
      Variables[VariableCount].Pattern := ParsePattern;
      Variables[VariableCount].IsPattern := True;
      if Check(gttColon) then
      begin
        Advance;
        Variables[VariableCount].TypeAnnotation :=
          CollectTypeAnnotation([gttAssign, gttSemicolon, gttComma], '', '', False, True,
          Variables[VariableCount].TypeRanges);
      end;
      Consume(gttAssign, 'Destructuring declarations must have an initializer',
        SSuggestDestructuringRequiresInitializer);
      Variables[VariableCount].HasInitializer := True;
      Variables[VariableCount].Initializer := Assignment;
    end
    else
    begin
      Name := ConsumeVarBindingName.Lexeme;
      Variables[VariableCount].Name := Name;
      Variables[VariableCount].NameOffset := Previous.Span.StartOffset;

      HasDefiniteAssignment := ParseDefiniteAssignmentAssertion(False);

      if Check(gttColon) then
      begin
        Advance;
        Variables[VariableCount].TypeAnnotation := CollectTypeAnnotation([gttAssign, gttSemicolon, gttComma], '', '', False, True,
          Variables[VariableCount].TypeRanges);
        if HasDefiniteAssignment and
           (Variables[VariableCount].TypeAnnotation = '') then
          RejectDefiniteAssignmentWithoutAnnotation;
      end
      else if HasDefiniteAssignment then
        RejectDefiniteAssignmentWithoutAnnotation;

      if HasDefiniteAssignment and Check(gttAssign) then
        raise TGocciaSyntaxError.Create(
          'Declarations with initializers cannot also have definite assignment assertions',
          CursorLine, CursorColumn, FFileName, FSourceLines,
          SSuggestDefiniteAssignmentNoInitializer);

      if Match(gttAssign) then
      begin
        Variables[VariableCount].HasInitializer := True;
        Variables[VariableCount].Initializer := Assignment
      end
      else
      begin
        Variables[VariableCount].HasInitializer := False;
        Variables[VariableCount].Initializer := TGocciaLiteralExpression.CreateUndefined(SourceSpanAtPosition(Line, Column));
      end;
    end;

    Inc(VariableCount);
  until not Match(gttComma);

  ConsumeSemicolonOrASI('Expected ";" after variable declaration',
    SSuggestAddSemicolon);
  Result := TGocciaVariableDeclaration.Create(Variables, False, SourceSpanAtPosition(Line, Column), True);
end;

// A for head is read once, by the parse itself, each token under the lexical
// goal its place in the grammar gives it, and the token after its first part
// says which loop it is (ES2026 §14.7.4, §14.7.5), as ECMA-262's cover
// grammars do. A head that starts with a declaration has its first binding
// read; one that starts with no declaration has its target read, a
// LeftHandSideExpression, unless it starts with a token that begins none.
// `of` or `in` after that part makes the head a for-of or a for-in head. Any
// other token makes it the head of a for(init; test; update) loop: the parse
// goes on from that token with the rest of the declaration or of the
// expression, whose first operand is the target already read, and the `;`
// after it settles that it is that loop. Nothing is read twice, so a head
// costs the same whatever its loops hold, and no `/` is read by a guess.
// See ADR 0365.
//
// A head that fits no loop is a SyntaxError, in every profile. Where the
// for(init; test; update) reading fails, the parse no longer knows which loop
// the head was meant to be, so the tokens after the point where a for-in or
// for-of head would have needed its `of` or `in` are searched for a `;` of
// the head's own (ForHeadHasOwnSemicolon). With one it is a malformed head of
// that loop: its error, or that loop's SyntaxError at `for` while the loop is
// off and warning recovery is not on. With none it is a malformed for-in or
// for-of head, refused at that point (RefuseMalformedForHead). That search
// tells a division from a regular expression by the token before the `/`, but
// it runs only on a head that is a SyntaxError either way, and it only picks
// which of the two errors is reported.
function TGocciaParser.ForStatement: TGocciaStatement;
var
  Line, Column: Integer;
  IsAwait: Boolean;
  IsConst: Boolean;
  IsVar: Boolean;
  BindingName: string;
  BindingNameOffset: Integer;
  BindingPattern: TGocciaDestructuringPattern;
  AssignmentTarget: TGocciaDestructuringPattern;
  MatchPattern: TGocciaMatchPattern;
  IterableExpr: TGocciaExpression;
  BodyStmt: TGocciaStatement;
  TargetExpr: TGocciaExpression;
  // The token after the target, before any assertion on it.
  TargetEnd: Integer;
  // The head's '('.
  HeadStart: Integer;
  AfterLeftParen: Integer;
  DroppedGoalSensitiveAfterAwait: Boolean;
  Token: TGocciaToken;
  // The warnings before the head, and where its `var` is, if it has one.
  WarningsBefore, VarLine, VarColumn: Integer;
  DeclLine, DeclColumn: Integer;
  // The token after the first binding of a declaration.
  AfterBinding: Integer;
  // The token after `as` or `satisfies` in `for (using as T ...`, read as an
  // assertion on the target `using`; -1 otherwise.
  UsingAssertionAfter: Integer;
begin
  Line := Previous.StartLine;
  Column := Previous.Column;
  WarningsBefore := FWarningCount;
  VarLine := 0;
  VarColumn := 0;
  DroppedGoalSensitiveAfterAwait := False;
  UsingAssertionAfter := -1;

  IsAwait := False;
  IsConst := False;
  IsVar := False;
  BindingNameOffset := 0;
  BindingPattern := nil;
  AssignmentTarget := nil;
  MatchPattern := nil;

  // for-await-of: 'await' appears between 'for' and '(' (async or top-level)
  if ((FInAsyncFunction > 0) or (FFunctionDepth = 0)) and CheckUnescapedIdentifierKeyword(KEYWORD_AWAIT) then
  begin
    CheckAwaitStatement('for await');
    IsAwait := True;
    Advance; // consume 'await'
  end
  // a synchronous function has no for await (ES2026 §14.7.5 [+Await])
  else if CheckUnescapedIdentifierKeyword(KEYWORD_AWAIT) then
  begin
    RefuseAwaitInClassStaticBlock;
    RaiseAwaitOutsideAsync('for await', SSuggestMakeFunctionAsync);
  end;

  // No '(': the loop's own error where its heads are read, and that loop's
  // SyntaxError at `for` where they are not.
  if not Check(gttLeftParen) then
  begin
    if ReadsTraditionalForHeads then
      Consume(gttLeftParen, 'Expected ''('' after ''for''',
        SSuggestOpenParenExpression);
    Exit(SkipUnsupportedLoop(STraditionalForLoopsDisabled,
      SSuggestTraditionalForLoops, Line, Column, FCurrent));
  end;

  HeadStart := FCurrent;
  Advance; // consume '('
  AfterLeftParen := FCurrent;

  // `for (await using x of iterable)` is a synchronous for-of loop whose
  // per-iteration binding uses the async-dispose hint, and
  // `for await (await using x of iterable)` an asynchronous one (ES2027
  // §14.7.5): the `await` before the opening paren picks the iteration,
  // the one after it the disposal. The head of a for(init; test; update)
  // loop may declare with `await using` too: its LexicalDeclaration is
  // [+Await] grammar (ES2027 §14.7.4).
  if IsAwaitUsingDeclarationStart(DroppedGoalSensitiveAfterAwait, True) then
  begin
    CheckAwaitStatement('for (await using ...)');
    RefuseAwaitUsingInSyncFunction;
    Advance; // consume 'await'
    Advance; // consume 'using'
    Token := ConsumeLexicalBindingName('Expected variable name',
      SSuggestProvideVariableName);
    BindingName := Token.Lexeme;
    BindingNameOffset := Token.Span.StartOffset;

    if Check(gttIn) then
      raise TGocciaSyntaxError.Create(
        '''await using'' declarations are not valid in for...in loop heads',
        Line, Column, FFileName, FSourceLines,
        'Use ''for (await using x of iterable)'' for per-iteration disposal');

    if CheckEscapedIdentifierKeyword(KEYWORD_OF) then
      raise TGocciaSyntaxError.Create(
        'Keyword must not contain escaped characters',
        CursorLine, CursorColumn, FFileName, FSourceLines);

    if CheckContextualKeyword(KEYWORD_OF) then
    begin
      Advance; // consume 'of'

      IterableExpr := Assignment;
      Consume(gttRightParen, 'Expected ")" after for...of expression',
        SSuggestCloseParenForOf);

      BodyStmt := IterationBodyStatement;
      RejectLabelledFunctionStatementBody(BodyStmt, Line, Column);
      RejectFunctionStatementBody(BodyStmt, Line, Column);
      if IsAwait then
        Result := TGocciaForAwaitOfStatement.Create(True, BindingName, nil,
          IterableExpr, BodyStmt, SourceSpanAtPosition(Line, Column), nil,
          nil, True, True)
      else
        Result := TGocciaForOfStatement.Create(True, BindingName, nil,
          IterableExpr, BodyStmt, SourceSpanAtPosition(Line, Column), nil,
          nil, True, True);
      TGocciaForOfStatement(Result).BindingNameOffset := BindingNameOffset;
      Exit;
    end;

    // Neither `in` nor `of` follows the name: the declaration of a
    // for(init; test; update) head, which UsingStatement reads again from
    // its `await`, three tokens back. No expression starts after the name,
    // so a `/` there divides (#3438).
    EnsureToken(FCurrent, glgInputElementDiv);
    AfterBinding := FCurrent;
    if IsAwait then
      RefuseForAwaitHead(AfterBinding, fhrOfOrIn, True, True, HeadStart);
    RewindTo(AfterLeftParen);
    Exit(ReadTraditionalForHead(Line, Column, WarningsBefore, HeadStart,
      nil, AfterBinding, fhrOfOrIn, True, True));
  end;

  // `for (using x of iterable)` is a loop-head using declaration, but
  // `for (using of iterable)` keeps `using` as the assignment target.
  // `for (using let of iterable)` is the declaration too, whatever follows
  // the `in`, `of` or `is` after its `let`: no expression has two names in a
  // row, and the Consume call below reports the `let` as the name it cannot
  // be (ES2027 §14.7.5.1). Before any other token that cannot be the
  // binding, `using` is read as a target, since `using.x` and `using[0]` are
  // targets; where that reading takes `using` alone, the token is reported as
  // the name it cannot be (RefuseMalformedForHead).
  if CheckUnescapedIdentifierKeyword(KEYWORD_USING) and
     ((CheckNextIdentifierBindingWithLexicalGoal(glgInputElementDiv) and
       (FTokens[FCurrent + 1].Lexeme <> KEYWORD_OF)) or
      (CheckNextWithLexicalGoal(gttLet, glgInputElementDiv) and
       ForInOfFollowsBindingAt(FCurrent + 2))) and
     not HasLineTerminatorBetween(Peek, FTokens[FCurrent + 1]) then
  begin
    Advance; // consume 'using'
    Token := ConsumeLexicalBindingName('Expected variable name',
      SSuggestProvideVariableName);
    BindingName := Token.Lexeme;
    BindingNameOffset := Token.Span.StartOffset;
    // No expression starts after the name, so a `/` there divides.
    EnsureToken(FCurrent, glgInputElementDiv);

    if Check(gttIn) then
      raise TGocciaSyntaxError.Create(
        '''using'' declarations are not valid in for...in loop heads',
        Line, Column, FFileName, FSourceLines,
        'Use ''for (using x of iterable)'' for per-iteration disposal');

    if CheckEscapedIdentifierKeyword(KEYWORD_OF) then
      raise TGocciaSyntaxError.Create(
        'Keyword must not contain escaped characters',
        CursorLine, CursorColumn, FFileName, FSourceLines);

    if CheckContextualKeyword(KEYWORD_OF) then
    begin
      Advance; // consume 'of'

      IterableExpr := Assignment;
      Consume(gttRightParen, 'Expected ")" after for...of expression',
        SSuggestCloseParenForOf);

      BodyStmt := IterationBodyStatement;
      RejectLabelledFunctionStatementBody(BodyStmt, Line, Column);
      RejectFunctionStatementBody(BodyStmt, Line, Column);
      if IsAwait then
        Result := TGocciaForAwaitOfStatement.Create(True, BindingName, nil,
          IterableExpr, BodyStmt, SourceSpanAtPosition(Line, Column), nil,
          nil, True, False)
      else
        Result := TGocciaForOfStatement.Create(True, BindingName, nil,
          IterableExpr, BodyStmt, SourceSpanAtPosition(Line, Column), nil,
          nil, True, False);
      TGocciaForOfStatement(Result).BindingNameOffset := BindingNameOffset;
      Exit;
    end;

    // Neither `in` nor `of` follows the name. `as` or `satisfies` there may
    // be an assertion on `using` as the target, `for (using as T of xs)`,
    // unless what follows it goes on with a declaration of that name; the
    // head is read again from `using`, one token back, as a target.
    // Otherwise it is the declaration of a for(init; test; update) head,
    // which UsingStatement reads again from `using`.
    AfterBinding := FCurrent;
    RewindTo(AfterLeftParen);
    if not (((Token.TokenType = gttAs) or
             ((Token.TokenType = gttIdentifier) and
              (Token.Lexeme = KEYWORD_SATISFIES) and not Token.ContainsEscape)) and
            not (FTokens[AfterBinding].TokenType in
                 [gttAssign, gttComma, gttSemicolon, gttColon])) then
    begin
      if IsAwait then
        RefuseForAwaitHead(AfterBinding, fhrOfOrIn, True, True, HeadStart);
      Exit(ReadTraditionalForHead(Line, Column, WarningsBefore, HeadStart,
        nil, AfterBinding, fhrOfOrIn, True, True));
    end;
    BindingName := '';
    BindingNameOffset := 0;
    UsingAssertionAfter := AfterBinding;
  end;

  // While `var` is off and warning recovery is not on, a `var` head is no
  // declaration. The for(init; test; update) loop reports its `var` as
  // needing the flag, and every other reading reports it as no expression.
  if Check(gttVar) and not ReadsVarForHeads and FTraditionalForLoopsEnabled and
     not IsAwait and ForHeadHasOwnSemicolon(FCurrent, False, False) then
    AddUnsupportedFeatureWarning('''var'' in for-init requires --compat-var',
      'Use ''let''/''const'' or enable --compat-var', CursorLine, CursorColumn);

  // Check for const/let/var binding. Warning recovery reads a `var` head
  // while `var` is off as well, and skips its loop (SkipLoopReadWhole).
  if IsForHeadLexicalDeclarationStart or
     (ReadsVarForHeads and Check(gttVar)) then
  begin
    DeclLine := Peek.StartLine;
    DeclColumn := Peek.Column;
    IsConst := Check(gttConst);
    IsVar := ReadsVarForHeads and Check(gttVar);
    if IsVar then
    begin
      VarLine := DeclLine;
      VarColumn := DeclColumn;
    end;
    Advance; // consume const/let/var
    // A binding follows, and no expression starts there: a `/` is an
    // operator (AsksAsOperator).
    EnsureToken(FCurrent, glgInputElementDiv);

    if Check(gttLeftBracket) or Check(gttLeftBrace) then
    begin
      BindingPattern := ParsePattern;
      if not IsVar then
        CheckPatternBindingNames(BindingPattern, RejectLetAsLexicalBinding)
      else
        CheckPatternBindingNames(BindingPattern, RejectStrictLetBinding);
      BindingName := '';
    end
    // ES2026 §14.7.5 ForDeclaration : LetOrConst ForBinding
    // ForBinding : BindingIdentifier, which includes `as`, `from` and
    // (outside strict mode code) `static`.
    // A token that cannot be the binding is still the binding of a for-in
    // or for-of head, and the Consume call below reports it as the name it
    // cannot be. It is one before `in`, `of` or `is`, whatever the rest of
    // the head holds: `for (let let of xs)` (ES2026 §14.7.5.1) and
    // `for (const class in obj)` (ES2026 §13.1: an Identifier is an
    // IdentifierName but not a ReservedWord). A private name
    // (`for (let #x of xs)`) is one token of the language and two of this
    // lexer's, `#` and its name, so there the follower is looked for one
    // token further on, and the `#` is reported.
    else if IsIdentifierBindingToken(Peek.TokenType) or
            (IsVar and Check(gttLet) and EffectiveNonStrictModeEnabled) or
            ForInOfFollowsBindingAt(FCurrent + 1) or
            (Check(gttHash) and ForInOfFollowsBindingAt(FCurrent + 2)) then
    begin
      if IsVar then
        Token := ConsumeLoopVarBindingName('Expected variable name',
          SSuggestProvideVariableName)
      else
        Token := ConsumeLexicalBindingName('Expected variable name',
          SSuggestProvideVariableName);
      BindingName := Token.Lexeme;
      BindingNameOffset := Token.Span.StartOffset;
    end
    else
    begin
      // No binding where the declaration's goes: the head is a SyntaxError.
      // With a `;` of its own it is a malformed head of a for(init; test;
      // update) loop, whose reading reports the token; without one it is a
      // malformed for-in or for-of head, and the token is reported as the
      // name it cannot be: `for (const -1 of xs)`.
      if IsAwait or not ForHeadHasOwnSemicolon(FCurrent, False, True) then
      begin
        if IsVar then
          ConsumeVarBindingName('Expected variable name',
            SSuggestProvideVariableName)
        else
          ConsumeLexicalBindingName('Expected variable name',
            SSuggestProvideVariableName);
      end;
      // A `let` there is that loop's error whether the loop is on or off, and
      // warning recovery does not skip it, as the same name written
      // `l\u0065t` is refused (#3087): no declaration binds it.
      if not ReadsTraditionalForHeads and not Check(gttLet) then
        Exit(SkipUnsupportedLoop(STraditionalForLoopsDisabled,
          SSuggestTraditionalForLoops, Line, Column, HeadStart));
      if IsVar then
        ConsumeVarBindingName('Expected variable name in for-init',
          SSuggestProvideVariableName)
      else
        ConsumeLexicalBindingName('Expected variable name in for-init',
          SSuggestProvideVariableName);
    end;

    if CheckEscapedIdentifierKeyword(KEYWORD_IS) then
      raise TGocciaSyntaxError.Create(
        'Keyword must not contain escaped characters',
        CursorLine, CursorColumn, FFileName, FSourceLines);

    if Assigned(BindingPattern) and CheckContextualKeyword(KEYWORD_IS) then
      raise TGocciaSyntaxError.Create('Pattern-filtered for...of requires an identifier binding before "is"',
        CursorLine, CursorColumn, FFileName, FSourceLines,
        'Use for (const item is Pattern of items), not a destructuring subject before "is"');

    if (BindingName <> '') and MatchContextualKeyword(KEYWORD_IS) then
      MatchPattern := ParseMatchPattern;

    // Check for 'of' keyword
    if Assigned(MatchPattern) and not CheckContextualKeyword(KEYWORD_OF) then
      raise TGocciaSyntaxError.Create('Expected "of" after pattern-filtered for loop pattern',
        CursorLine, CursorColumn, FFileName, FSourceLines,
        'Use for (const item is Pattern of iterable)');

    if CheckEscapedIdentifierKeyword(KEYWORD_IN) then
      raise TGocciaSyntaxError.Create(
        'Keyword must not contain escaped characters',
        CursorLine, CursorColumn, FFileName, FSourceLines);

    if CheckEscapedIdentifierKeyword(KEYWORD_OF) then
      raise TGocciaSyntaxError.Create(
        'Keyword must not contain escaped characters',
        CursorLine, CursorColumn, FFileName, FSourceLines);

    if Check(gttIn) then
    begin
      if IsAwait then
        raise TGocciaSyntaxError.Create(
          '''for await...in'' is not valid JavaScript syntax',
          Line, Column, FFileName, FSourceLines,
          'Use ''for await...of'' for async iteration or ''for...in'' for property enumeration');

      if not ReadsForInHeads then
        Exit(SkipUnsupportedLoop(SForInLoopsDisabled, SSuggestForInLoops,
          Line, Column, HeadStart));

      Advance; // consume 'in'
      IterableExpr := Expression;
      Consume(gttRightParen, 'Expected ")" after for...in expression',
        SSuggestCloseParenForOf);

      Result := SkipLoopReadWhole(FForInLoopsEnabled, SForInLoopsDisabled,
        SSuggestForInLoops, Line, Column, VarLine, VarColumn, WarningsBefore);
      if Assigned(Result) then
      begin
        BindingPattern.Free;
        IterableExpr.Free;
        Exit;
      end;

      BodyStmt := IterationBodyStatement;
      RejectLabelledFunctionStatementBody(BodyStmt, Line, Column);
      RejectFunctionStatementBody(BodyStmt, Line, Column);
      Result := TGocciaForInStatement.Create(IsConst, BindingName,
        BindingPattern, IterableExpr, BodyStmt, SourceSpanAtPosition(Line, Column));
      TGocciaForInStatement(Result).IsVar := IsVar;
      TGocciaForInStatement(Result).BindingNameOffset := BindingNameOffset;
      Exit;
    end;

    if CheckContextualKeyword(KEYWORD_OF) then
    begin
      Advance; // consume 'of'

      IterableExpr := Assignment;
      Consume(gttRightParen, 'Expected ")" after for...of expression',
        SSuggestCloseParenForOf);

      // for...of loops are always on: only a `var` head may be off
      Result := SkipLoopReadWhole(True, '', '', Line, Column, VarLine,
        VarColumn, WarningsBefore);
      if Assigned(Result) then
      begin
        BindingPattern.Free;
        MatchPattern.Free;
        IterableExpr.Free;
        Exit;
      end;

      BodyStmt := IterationBodyStatement;
      RejectLabelledFunctionStatementBody(BodyStmt, Line, Column);
      RejectFunctionStatementBody(BodyStmt, Line, Column);

      if IsAwait then
      begin
        Result := TGocciaForAwaitOfStatement.Create(IsConst, BindingName, BindingPattern, IterableExpr, BodyStmt, SourceSpanAtPosition(Line, Column), MatchPattern);
        TGocciaForAwaitOfStatement(Result).IsVar := IsVar;
        TGocciaForAwaitOfStatement(Result).BindingNameOffset := BindingNameOffset;
      end
      else
      begin
        Result := TGocciaForOfStatement.Create(IsConst, BindingName, BindingPattern, IterableExpr, BodyStmt, SourceSpanAtPosition(Line, Column), MatchPattern);
        TGocciaForOfStatement(Result).IsVar := IsVar;
        TGocciaForOfStatement(Result).BindingNameOffset := BindingNameOffset;
      end;
      Exit;
    end;

    // Neither `in` nor `of` follows the binding: the declaration of a
    // for(init; test; update) head goes on from it, or in non-strict code
    // the `for (var x = init in obj)` head of ES2026 B.3.5. No expression
    // starts after the binding, so a `/` there divides (#3438).
    EnsureToken(FCurrent, glgInputElementDiv);
    AfterBinding := FCurrent;
    if IsAwait then
      RefuseForAwaitHead(AfterBinding, fhrOfOrIn, True, True, HeadStart);
    Exit(ReadTraditionalDeclarationHead(Line, Column, WarningsBefore,
      HeadStart, DeclLine, DeclColumn, IsConst, IsVar, BindingName,
      BindingNameOffset, BindingPattern, AfterBinding, VarLine, VarColumn));
  end;

  // A head that starts with no declaration.
  if Check(gttSemicolon) then
  begin
    if IsAwait then
      RefuseForAwaitHead(FCurrent, fhrTarget, False, False, HeadStart);
    Advance; // consume ';'
    Exit(FinishTraditionalForHead(Line, Column, WarningsBefore, HeadStart,
      nil, 0, 0));
  end;

  // `for (using of = null; ; )` declares a binding named `of`: its `of` is no
  // for-of head's, since an initializer follows it. While for(init; test;
  // update) heads are not read, it is read as a target below, as a head that
  // starts with an operator is, and refused at its `=` (#3532).
  if ReadsTraditionalForHeads and
     CheckUnescapedIdentifierKeyword(KEYWORD_USING) and
     CheckNextIdentifierBindingWithLexicalGoal(glgInputElementDiv) and
     not HasLineTerminatorBetween(Peek, FTokens[FCurrent + 1]) and
     UsingOfIsDeclaredWithInitializer then
  begin
    if IsAwait then
      RefuseForAwaitHead(FCurrent + 2, fhrOfOrIn, True, False, HeadStart);
    Exit(ReadTraditionalForHead(Line, Column, WarningsBefore, HeadStart,
      nil, FCurrent + 2, fhrOfOrIn, True, False));
  end;

  // A head that starts with a token that begins no LeftHandSideExpression:
  // a prefix operator, `#x in obj`, an `await` operator or, in a generator,
  // `yield`. It is the first expression of a for(init; test; update) head, or
  // no head at all (#3532, #2782). When IsAwaitUsingDeclarationStart handed a
  // goal-sensitive `/` or `/=` back after `await`, `await / ...` is no
  // target either. While for(init; test; update) heads are not read, a head
  // that starts with a prefix operator or `#` is read as a target below and
  // refused at its first token (ReadsTraditionalForHeads); one that starts
  // with an `await` or `yield` operator is still read as that loop's head,
  // whose `;` reports the loop, since read as a target the word is a name
  // and the head would be left to the search for its `;`.
  if DroppedGoalSensitiveAfterAwait or
     ForHeadStartsWithAwaitOperator(Line, Column, HeadStart) or
     (CheckUnescapedIdentifierKeyword(KEYWORD_YIELD) and
      (FInGeneratorFunction > 0)) or
     (ReadsTraditionalForHeads and
      (Peek.TokenType in [gttNot, gttBitwiseNot, gttPlus, gttMinus,
        gttIncrement, gttDecrement, gttTypeof, gttVoid, gttDelete,
        gttHash])) then
  begin
    if IsAwait then
      RefuseForAwaitHead(AfterLeftParen, fhrNoTarget, False, False, HeadStart);
    Exit(ReadTraditionalForHead(Line, Column, WarningsBefore, HeadStart,
      nil, AfterLeftParen, fhrNoTarget, False, False));
  end;

  // `await using` and a token on its line that no binding is, in a head
  // without a `;` of its own: the declaration it would be with a name there,
  // refused at that token before `await` is read as a target, which module
  // code would report as a name (RefuseMalformedForHead). The third token is
  // looked at only after `await using`, whose `using` gives it its goal: one
  // after any other token is left to the parse.
  if CheckUnescapedIdentifierKeyword(KEYWORD_AWAIT) and
     (FCurrent + 1 < FTokens.Count) and
     (FTokens[FCurrent + 1].TokenType = gttIdentifier) and
     not FTokens[FCurrent + 1].ContainsEscape and
     (FTokens[FCurrent + 1].Lexeme = KEYWORD_USING) and
     ForHeadStartsWithAwaitUsingAndToken(FCurrent) and
     not IsIdentifierBindingToken(FTokens[FCurrent + 2].TokenType) and
     (FTokens[FCurrent + 2].TokenType <> gttLet) and
     not ForHeadHasOwnSemicolon(FCurrent, False, True) then
    RefuseMalformedForHead(FCurrent, fhrTarget, HeadStart);

  // `for (await f(); ; )` in a function that is not async: the `await` it
  // can only have meant as the operator, as Unary reports it.
  RefuseAwaitExpressionWithoutAwaitContext;
  TargetExpr := TargetForForHead;
  TargetEnd := FCurrent;
  // TypeScript: a for-in or for-of target may carry `as` and `satisfies`
  // assertions, `for (x as T of xs)`. They are erased as anywhere else,
  // and the loop assigns to the target under them.
  repeat
  until not TryParseTypeAssertion(TargetExpr, True);
  if Check(gttIn) then
  begin
    if IsAwait then
      raise TGocciaSyntaxError.Create(
        '''for await...in'' is not valid JavaScript syntax',
        Line, Column, FFileName, FSourceLines,
        'Use ''for await...of'' for async iteration or ''for...in'' for property enumeration');

    if not ReadsForInHeads then
      Exit(SkipUnsupportedLoop(SForInLoopsDisabled, SSuggestForInLoops,
        Line, Column, HeadStart));

    AssignmentTarget := ForHeadTargetPattern(TargetExpr);
    Advance; // consume 'in'
    IterableExpr := Expression;
    Consume(gttRightParen, 'Expected ")" after for...in expression',
      SSuggestCloseParenForOf);

    Result := SkipLoopReadWhole(FForInLoopsEnabled, SForInLoopsDisabled,
      SSuggestForInLoops, Line, Column, 0, 0, WarningsBefore);
    if Assigned(Result) then
    begin
      AssignmentTarget.Free;
      IterableExpr.Free;
      Exit;
    end;

    BodyStmt := IterationBodyStatement;
    RejectLabelledFunctionStatementBody(BodyStmt, Line, Column);
    RejectFunctionStatementBody(BodyStmt, Line, Column);
    Result := TGocciaForInStatement.Create(False, '', nil,
      IterableExpr, BodyStmt, SourceSpanAtPosition(Line, Column), AssignmentTarget);
    Exit;
  end;

  if CheckEscapedIdentifierKeyword(KEYWORD_OF) then
    raise TGocciaSyntaxError.Create(
      'Keyword must not contain escaped characters',
      CursorLine, CursorColumn, FFileName, FSourceLines);

  if CheckContextualKeyword(KEYWORD_OF) then
  begin
    // ES2026 §14.7.5: for ( [lookahead ∉ { let, async of }] LeftHandSideExpression of ...
    // and for await ( [lookahead ≠ let] LeftHandSideExpression of ...
    // The lookahead is the head's first token, so a target that only
    // starts with `let` (`let.x`, `let()`) is refused as `let` itself is.
    // The token is never an escaped `let`, which is an identifier.
    if (FTokens[AfterLeftParen].TokenType = gttLet) and
       (TargetEnd > AfterLeftParen + 1) then
      raise TGocciaSyntaxError.Create(
        'The left-hand side of a for-of loop may not start with ''let''',
        FTokens[AfterLeftParen].StartLine, FTokens[AfterLeftParen].Column,
        FFileName, FSourceLines);
    // `async of` is the target's own token and the `of`. After an
    // assertion the `of` no longer follows `async`: `for (async as T of xs)`.
    if (FTokens[AfterLeftParen].TokenType = gttLet) or
       ((TargetExpr is TGocciaIdentifierExpression) and (TargetEnd > 0) and
        not FTokens[TargetEnd - 1].ContainsEscape and
        (FTokens[TargetEnd - 1].Lexeme = TGocciaIdentifierExpression(TargetExpr).Name) and
        (TGocciaIdentifierExpression(TargetExpr).Name = KEYWORD_ASYNC) and
        not IsAwait and (TargetEnd = FCurrent)) then
      raise TGocciaSyntaxError.Create('The left-hand side of a for-of loop may not be ''let'' or ''async''',
        CursorLine, CursorColumn, FFileName, FSourceLines);
    AssignmentTarget := ForHeadTargetPattern(TargetExpr);
    Advance; // consume 'of'
    IterableExpr := Assignment;
    Consume(gttRightParen, 'Expected ")" after for...of expression',
      SSuggestCloseParenForOf);

    BodyStmt := IterationBodyStatement;
    RejectLabelledFunctionStatementBody(BodyStmt, Line, Column);
    RejectFunctionStatementBody(BodyStmt, Line, Column);
    if IsAwait then
      Result := TGocciaForAwaitOfStatement.Create(False, '', nil,
        IterableExpr, BodyStmt, SourceSpanAtPosition(Line, Column), nil, AssignmentTarget)
    else
      Result := TGocciaForOfStatement.Create(False, '', nil,
        IterableExpr, BodyStmt, SourceSpanAtPosition(Line, Column), nil, AssignmentTarget);
    Exit;
  end;

  // `for (using as T; ; )`: no `of` or `in` follows the assertion, so the
  // head is the using declaration of the name `as` or `satisfies` that it
  // starts as, as TypeScript reads it, read again from `using` and refused
  // where its initializer goes.
  if UsingAssertionAfter >= 0 then
  begin
    if IsAwait then
      RefuseForAwaitHead(UsingAssertionAfter, fhrOfOrIn, True, True, HeadStart);
    RewindTo(AfterLeftParen);
    Exit(ReadTraditionalForHead(Line, Column, WarningsBefore, HeadStart,
      nil, UsingAssertionAfter, fhrOfOrIn, True, True));
  end;

  // Neither `in` nor `of` follows the target: it is the first operand of the
  // first expression of a for(init; test; update) head, read on from here
  // (ReadTraditionalForHead), or no head at all.
  if IsAwait then
    RefuseForAwaitHead(FCurrent, fhrTarget, True, False, HeadStart);
  Result := ReadTraditionalForHead(Line, Column, WarningsBefore, HeadStart,
    TargetExpr, FCurrent, fhrTarget, True, False);
end;

// A using or await using declaration as a for(init; test; update) head's
// init, whose initializers take no `in` operator (LexicalDeclaration[~In],
// ES2026 §14.7.4, and the ES2027 draft's UsingDeclaration): an `in` there
// would make the head a for-in head with an initializer.
function TGocciaParser.UsingStatementNoIn: TGocciaStatement;
var
  SavedAllowInExpression: Boolean;
begin
  SavedAllowInExpression := FAllowInExpression;
  FAllowInExpression := False;
  try
    Result := UsingStatement;
  finally
    FAllowInExpression := SavedAllowInExpression;
  end;
end;

// LooksLikeForInInitializerHead on an error path, where the head is a
// SyntaxError whichever it is: a scan that cannot read on, such as one that
// meets the nesting limit, finds no such head.
function TGocciaParser.ScansAsForInInitializerHead: Boolean;
begin
  try
    Result := LooksLikeForInInitializerHead;
  except
    on TGocciaSyntaxError do
      Result := False;
  end;
end;

// At the first token of a for head: whether it is an `await` that is the
// operator. While detection reads the source as a module first, a top-level
// `await` is the operator only before an operand, as Unary reads it, and
// either answer marks top-level await ambiguous where Unary marks it, so that
// detection reads the source again as a script where the module reading
// fails: `for (await.x of xs)` and `for (await in o)` are a script's loops.
function TGocciaParser.ForHeadStartsWithAwaitOperator(const ALine, AColumn,
  AHeadStart: Integer): Boolean;
begin
  if not CheckUnescapedIdentifierKeyword(KEYWORD_AWAIT) or
     not IsAwaitOperatorContext then
    Exit(False);
  if not (FDetectModuleGoal and not FScriptAwaitFallback and
          (FFunctionDepth = 0) and (FStaticBlockFunctionDepth < 0) and
          not FInClassFieldInitializer) then
    Exit(True);
  try
    Result := IsAwaitOperandStart;
  except
    on TGocciaLexerError do
    begin
      // A token after it that does not scan as an operand is this loop's
      // SyntaxError while the loop is off and warning recovery is not on, as
      // ReadTraditionalForHead reports one, and itself otherwise.
      FAmbiguousTopLevelAwait := True;
      if not ReadsTraditionalForHeads then
        SkipUnsupportedLoop(STraditionalForLoopsDisabled,
          SSuggestTraditionalForLoops, ALine, AColumn, AHeadStart);
      raise;
    end;
  end;
  if Result then
    FAmbiguousTopLevelAwait := True;
end;

// The target of a for-in or for-of head, which is also the first operand of
// the first expression of a for(init; test; update) head: a
// LeftHandSideExpression, read as Unary reads the operand that starts with
// the same token, so that ReadTraditionalForHead can go on with it as the
// first operand of an ExpressionNoIn. Read as that expression is read, with
// `in` an operator only inside brackets (ES2026 §14.7.4 Expression[~In]).
function TGocciaParser.TargetForForHead: TGocciaExpression;
var
  SavedAllowInExpression: Boolean;
begin
  SavedAllowInExpression := FAllowInExpression;
  FAllowInExpression := False;
  try
    Result := Call;
  finally
    FAllowInExpression := SavedAllowInExpression;
  end;
end;

// At `using of` after `for (`: whether `=` follows the `of`, so that `of` is
// the name of a using declaration with an initializer and not the `of` of a
// for-of head whose target is `using`. Scans one token, never raises, and
// gives back what it scanned.
function TGocciaParser.UsingOfIsDeclaredWithInitializer: Boolean;
var
  SavedLexer: TGocciaLexerCheckpoint;
begin
  Result := False;
  if (FTokens[FCurrent + 1].TokenType <> gttIdentifier) or
     (FTokens[FCurrent + 1].Lexeme <> KEYWORD_OF) or
     FTokens[FCurrent + 1].ContainsEscape then
    Exit;
  if Assigned(FLexer) then
    SavedLexer := FLexer.CreateCheckpoint;
  try
    EnsureToken(FCurrent + 2, glgInputElementDiv);
    Result := (FCurrent + 2 < FTokens.Count) and
      (FTokens[FCurrent + 2].TokenType = gttAssign);
  except
    on TGocciaLexerError do
      Result := False;
  end;
  if Assigned(FLexer) and FLexer.HasGoalSensitiveTokenSince(SavedLexer.TokenCount) then
    FLexer.RestoreCheckpoint(SavedLexer);
end;

// A for loop of a kind that is turned off: its error, or under warning
// recovery its warning, after which the loop is skipped from its head's '(',
// the token at AHeadStart, and stands for nothing.
function TGocciaParser.SkipUnsupportedLoop(const AMessage, ASuggestion: string;
  const ALine, AColumn, AHeadStart: Integer): TGocciaStatement;
begin
  AddUnsupportedFeatureWarning(AMessage, ASuggestion, ALine, AColumn);
  RewindTo(AHeadStart);
  SkipBalancedParens;
  SkipStatementOrBlock;
  Result := TGocciaEmptyStatement.Create(SourceSpanAtPosition(ALine, AColumn));
end;

// Warning recovery reads every for head as the loop options and --compat-var
// would read it, so that the head's own grammar decides which loop it is and
// whether it is well formed, the same for a loop that is skipped and one that
// runs. Without it a head is read the same way up to where its kind is known,
// and one of a kind that is off is that kind's error at `for` there; but a
// head that starts with a token that begins no target is read as a target, as
// a for-in or for-of head, so `for (++i; ;)` is that reading's error at the
// `++`.
function TGocciaParser.ReadsTraditionalForHeads: Boolean;
begin
  Result := FTraditionalForLoopsEnabled or FWarningUnsupportedFeatures;
end;

function TGocciaParser.ReadsForInHeads: Boolean;
begin
  Result := FForInLoopsEnabled or FWarningUnsupportedFeatures;
end;

function TGocciaParser.ReadsVarForHeads: Boolean;
begin
  Result := FVarDeclarationsEnabled or FWarningUnsupportedFeatures;
end;

// A loop whose head has been read whole, up to its ')', and which runs: nil.
// One of a kind that is off (AKindEnabled False), or whose head declares with
// the `var` at AVarLine:AVarColumn while `var` is off (AVarLine is 0 for no
// `var`), is reached under warning recovery only. The warnings its head added
// since there were AWarningsBefore are dropped, so that the loop is reported
// once, as one skipped unread is; then come its kind's warning, at `for`, and
// the `var` warning. Its body is stepped over as SkipUnsupportedLoop steps over
// one, and an empty statement stands for the loop.
function TGocciaParser.SkipLoopReadWhole(const AKindEnabled: Boolean;
  const AKindMessage, AKindSuggestion: string;
  const ALine, AColumn, AVarLine, AVarColumn,
  AWarningsBefore: Integer): TGocciaStatement;
var
  VarOff: Boolean;
begin
  VarOff := (AVarLine > 0) and not FVarDeclarationsEnabled;
  if AKindEnabled and not VarOff then
    Exit(nil);
  FWarningCount := AWarningsBefore;
  SetLength(FWarnings, FWarningCount);
  if not AKindEnabled then
    AddUnsupportedFeatureWarning(AKindMessage, AKindSuggestion, ALine, AColumn);
  if VarOff then
    AddUnsupportedFeatureWarning(SVarDeclarationsDisabled, SSuggestLetOrConst,
      AVarLine, AVarColumn);
  SkipStatementOrBlock;
  Result := TGocciaEmptyStatement.Create(SourceSpanAtPosition(ALine, AColumn));
end;

// Whether a for head that is a SyntaxError has a `;` of its own, outside
// every bracket and template, from the token at AFrom: the head of a
// for(init; test; update) loop has two (ES2026 §14.7.4) and a for-in or
// for-of head has none (ES2026 §14.7.5). ForStatement reads every head with
// the parse, and asks here only where that reading has failed, to report the
// malformed head as the loop it was meant to be (RaiseForTraditionalHeadError).
//
// The scan runs from the token at AFrom, inside the head and at its depth, to
// the head's closing parenthesis. AFrom is the head's first token, or the
// token where a for-in or for-of head would have needed its `of` or `in`;
// AAfterOperand says that it follows a complete binding or target, where a
// `/` divides. An `of` after what may still be a for-of target ends the scan
// with no `;`, so nothing past it counts: `for (a b of xs; ; )` is a for-of
// head that is reported at `b`.
//
// The scan takes a `/` for a division or the start of a regular expression by
// the token before it. That is a guess, wrong for one after an `await` that
// is the operator, after the `>` that closes a type argument list and after
// the `)` of an `if`, among others; a wrong one can hide a `;` inside what it
// takes for a regular expression, or find one there. Past the token where the
// parse failed no goal is right, since the tokens fit no grammar, and the
// answer only picks which of two SyntaxErrors is reported. A head whose
// brackets do not pair up, or with a token that does not scan, has no `;` the
// scan can find, and is answered no.
//
// AFromDivides is for a caller whose token at AFrom follows a binding's name:
// no expression starts there, so a `/` or `/=` there is an operator and the
// scan reads on past it as past a `+` (#3438).
//
// It catches a lexer's error and leaves the parser where it was: a token whose
// reading depends on the lexical goal is given back. Only the error of a
// compile limit, which Advance checks, and of the nesting limit, which a
// template nested in a template's substitution counts toward, leave it.
function TGocciaParser.ForHeadHasOwnSemicolon(const AFrom: Integer;
  const AAfterOperand, AFromDivides: Boolean): Boolean;
var
  SavedCurrent: Integer;
  SavedLexer: TGocciaLexerCheckpoint;
  ParenCount, BracketCount, BraceCount: Integer;
  CurrentType: TGocciaTokenType;
  ScanState: TScanLexicalState;
  CanBeForOfTarget: Boolean;
  // The scan is past an `as` or `satisfies` on what may be a for-of target.
  AfterTargetAssertion: Boolean;
  // The scan is outside every bracket it has passed.
  AtHeadDepth: Boolean;
  // The token at FCurrent is an `await` or `yield` that is an operator, and
  // the one before it was such an operator: the scan takes either word for an
  // operand, and the operand after it may be named `of`.
  AtOperatorWord, AfterOperatorWord: Boolean;
  LexError: Boolean;
  SavedNestingDepth: Integer;

  function NextGoal: TGocciaLexicalGoal;
  begin
    if ScanState.NeedsOperand and
       not (AFromDivides and (FCurrent = AFrom)) then
      Exit(glgInputElementRegExp);
    Result := glgInputElementDiv;
  end;

  function AwaitRulesOutTarget: Boolean;
  var
    ProbeLexer: TGocciaLexerCheckpoint;
  begin
    if not IsAwaitOperatorContext or
       not CheckUnescapedIdentifierKeyword(KEYWORD_AWAIT) then
      Exit(False);

    if Assigned(FLexer) then
      ProbeLexer := FLexer.CreateCheckpoint;
    try
      Result := IsAwaitOperandStart;
    except
      on TGocciaLexerError do
      begin
        if Assigned(FLexer) then
          FLexer.RestoreCheckpoint(ProbeLexer);
        Exit(False);
      end;
    end;
    if not Result then
      Exit;

    // ES2027 §13.1: in a Script, await can be an IdentifierReference.
    // These tokens can continue that identifier as a member, call or tag.
    if (FInAsyncFunction = 0) and not FModuleSource and
       not FModuleSyntaxDetected and
       (FTokens[FCurrent + 1].TokenType in
        [gttLeftBracket, gttLeftParen, gttTemplate, gttTemplateHead]) then
      Result := False;
  end;

  // An initializer makes the `of` at FCurrent a binding name, as in
  // `using of =`. Otherwise the next token begins the iterable, so it is
  // asked for under the regexp goal; one that does not scan is no `=`.
  function InitializerFollowsOf: Boolean;
  begin
    try
      Result := CheckNextWithLexicalGoal(gttAssign, glgInputElementRegExp);
    except
      on TGocciaLexerError do
      begin
        LexError := True;
        Result := False;
      end;
    end;
  end;

begin
  Result := False;
  LexError := False;
  SavedCurrent := FCurrent;
  SavedNestingDepth := FNestingDepth;
  if Assigned(FLexer) then
    SavedLexer := FLexer.CreateCheckpoint;
  InitScanLexicalState(ScanState);
  if AAfterOperand then
  begin
    ScanState.NeedsOperand := False;
    ScanState.PreviousWasCompleteOperand := True;
  end;

  try
    try
      FCurrent := AFrom;
      ParenCount := 0;
      BracketCount := 0;
      BraceCount := 0;
      CanBeForOfTarget := True;
      AfterTargetAssertion := False;
      AfterOperatorWord := False;

      while True do
      begin
        CurrentType := PeekWithLexicalGoal(NextGoal).TokenType;
        AtHeadDepth := (ParenCount = 0) and (BracketCount = 0) and
          (BraceCount = 0);
        // The head's own `;` settles it. So does its end, the `)` that closes
        // it or the end of the source, at the head's own depth, and a closing
        // bracket with none to close.
        case CurrentType of
          gttSemicolon:
            if AtHeadDepth then
              Exit(True);
          gttEOF:
            Exit(False);
          gttRightParen:
            if AtHeadDepth or (ParenCount = 0) then
              Exit(False);
          gttRightBracket:
            if BracketCount = 0 then
              Exit(False);
          gttRightBrace:
            if BraceCount = 0 then
              Exit(False);
        end;

        AtOperatorWord := AtHeadDepth and ScanState.NeedsOperand and
          ((CheckUnescapedIdentifierKeyword(KEYWORD_AWAIT) and
            IsAwaitOperatorContext) or
           ((FInGeneratorFunction > 0) and
            CheckUnescapedIdentifierKeyword(KEYWORD_YIELD)));

        if AtHeadDepth then
        begin
          // TypeScript: an assertion on the target, `for (x as T of xs)`. This
          // scan cannot tell where its type ends, so from the assertion on,
          // the next `of` ends the scan.
          if CanBeForOfTarget and not ScanState.NeedsOperand and
             not (Previous.TokenType in [gttDot, gttOptionalChaining]) and
             not HasLineTerminatorBeforePeek and
             ((CurrentType = gttAs) or
              CheckContextualKeyword(KEYWORD_SATISFIES)) then
            AfterTargetAssertion := True;

          // ES2027 §14.7.5: contextual `of` after the assignment target ends
          // the scan, and so does one after any other operand, an
          // initializer's included: no expression has an `of` after an
          // operand, so it is the `of` of a for-of head meant as one,
          // `for (let x = 1 of /a;b/)`, and what follows it is that head's
          // iterable, whose `;` would be a guess. `of` can also be an operand
          // or a member name in a traditional head, the operand of an `await`
          // or `yield` among them. A keyword used as a member name still ends
          // an operand.
          if ((not ScanState.NeedsOperand and not AfterOperatorWord) or
              (CanBeForOfTarget and
               (AfterTargetAssertion or
                ((FCurrent >= 2) and
                 (FTokens[FCurrent - 2].TokenType in [gttDot, gttOptionalChaining]))))) and
             not (Previous.TokenType in [gttDot, gttOptionalChaining]) and
             CheckContextualKeyword(KEYWORD_OF) and
             not InitializerFollowsOf then
            Exit(False);

          // Once an operator rules out a LeftHandSideExpression, an `of` is
          // no longer the end of a target: an operand named `of` after a
          // prefix update, await or yield is not a separator.
          if CanBeForOfTarget and not AfterTargetAssertion and
             not (Previous.TokenType in [gttDot, gttOptionalChaining]) and
             (((CurrentType <> gttNew) and
               not ((CurrentType = gttNot) and
                    IsNonNullAssertionScanToken(ScanState)) and
               TokenRequiresFollowingOperand(CurrentType)) or
              (CurrentType in [gttIncrement, gttDecrement]) or
              (ScanState.NeedsOperand and
               (AwaitRulesOutTarget or
                ((FInGeneratorFunction > 0) and
                 CheckUnescapedIdentifierKeyword(KEYWORD_YIELD))))) then
            CanBeForOfTarget := False;
        end;

        if CurrentType in [gttTemplateHead, gttTemplate] then
        begin
          // The skip takes a `/` in a substitution by the same guess.
          if not TrySkipTemplateLiteral then
            Exit(False);
          FinishScanTemplate(ScanState);
          AfterOperatorWord := False;
          Continue;
        end;

        case CurrentType of
          gttLeftParen:
            Inc(ParenCount);
          gttRightParen:
            Dec(ParenCount);
          gttLeftBracket:
            Inc(BracketCount);
          gttRightBracket:
            Dec(BracketCount);
          gttLeftBrace:
            Inc(BraceCount);
          gttRightBrace:
            Dec(BraceCount);
        end;
        AdvanceScanLexicalState(ScanState, CurrentType);
        Advance;
        AfterOperatorWord := AtOperatorWord;
      end;
    except
      on TGocciaLexerError do
      begin
        LexError := True;
        Result := False;
      end;
      on E: TGocciaSyntaxError do
      begin
        // The scan reached the nesting limit where the parse did not: past a
        // `/` it guessed wrongly, it read on into the code after the head. It
        // cannot tell, so the for(;;) reading's error stands, as a head the
        // scan was not sure of had before the parse read heads.
        if E.Suggestion <> SSuggestNestingLimitExceeded then
          raise;
        FNestingDepth := SavedNestingDepth;
        LexError := True;
        Result := True;
      end;
    end;
  finally
    EndScanLexicalState(ScanState);
    RewindTo(SavedCurrent);
    if Assigned(FLexer) and
       (LexError or FLexer.HasGoalSensitiveTokenSince(SavedLexer.TokenCount)) then
      FLexer.RestoreCheckpoint(SavedLexer);
  end;
end;

// ES2026 B.3.5 Initializers in ForIn Statement Heads: from the head's '(',
// `var`, one binding identifier, `=` and an initializer (Initializer[~In])
// whose AssignmentExpression ends at `in`. The scan runs only on a head the
// parse could not read up to its `;`: a depth-0 `in` in a conditional's
// consequent (`a ? b in c : d`, [+In]) or after `.` (a member name) is not
// that `in`, and a depth-0 `,`, `;` or `)` ends the scan. The scan is a
// token-level guess at each `/`: one after a `)` closing an `if` condition or
// after `await` is read as division, and a lexer error means "not this head",
// so such a head is not taken for one.
function TGocciaParser.LooksLikeForInInitializerHead: Boolean;
var
  SavedCurrent: Integer;
  SavedLexer: TGocciaLexerCheckpoint;
  Depth, QuestionDepth: Integer;
  CurrentType: TGocciaTokenType;
  ScanState: TScanLexicalState;
  LexError: Boolean;
begin
  Result := False;
  LexError := False;
  SavedCurrent := FCurrent;
  if Assigned(FLexer) then
    SavedLexer := FLexer.CreateCheckpoint;
  InitScanLexicalState(ScanState);

  try
    try
      if not Check(gttLeftParen) then
        Exit;
      Advance;
      if not Check(gttVar) then
        Exit;
      Advance;
      // the binding names ConsumeVarBindingName takes, `let` in non-strict code
      if not (IsIdentifierBindingToken(AskedTokenType) or
              (Check(gttLet) and EffectiveNonStrictModeEnabled)) then
        Exit;
      Advance;
      if not Check(gttAssign) then
        Exit;
      Advance;
      Depth := 0;
      QuestionDepth := 0;

      while True do
      begin
        if ScanState.NeedsOperand then
          CurrentType := PeekWithLexicalGoal(glgInputElementRegExp).TokenType
        else
          CurrentType := PeekWithLexicalGoal(glgInputElementDiv).TokenType;
        if CurrentType = gttEOF then
          Exit;
        if Depth = 0 then
          case CurrentType of
            gttIn:
              if (QuestionDepth = 0) and
                 not (Previous.TokenType in [gttDot, gttOptionalChaining]) then
                Exit(not CheckEscapedIdentifierKeyword(KEYWORD_IN));
            gttComma, gttSemicolon, gttRightParen:
              Exit;
            gttQuestion:
              Inc(QuestionDepth);
            gttColon:
              begin
                if QuestionDepth = 0 then
                  Exit;
                Dec(QuestionDepth);
              end;
          end;

        if CurrentType in [gttTemplateHead, gttTemplate] then
        begin
          SkipTemplateLiteral;
          FinishScanTemplate(ScanState);
          Continue;
        end;

        case CurrentType of
          gttLeftParen, gttLeftBracket, gttLeftBrace:
            Inc(Depth);
          gttRightParen, gttRightBracket, gttRightBrace:
            Dec(Depth);
        end;
        AdvanceScanLexicalState(ScanState, CurrentType);
        Advance;
      end;
    except
      on E: TGocciaLexerError do
      begin
        LexError := True;
        Result := False;
      end;
    end;
  finally
    EndScanLexicalState(ScanState);
    RewindTo(SavedCurrent);
    if Assigned(FLexer) and
       (LexError or FLexer.HasGoalSensitiveTokenSince(SavedLexer.TokenCount)) then
      FLexer.RestoreCheckpoint(SavedLexer);
  end;
end;

// The reading of a for-in or for-of head stopped at AToken, which is neither
// `in` nor `of`, and the head has no `;` of its own, so it is no
// for(init; test; update) loop either (RefuseMalformedForHead). It is refused
// at that token in every profile: warning recovery skips what is
// unsupported, never what is malformed.
procedure TGocciaParser.RefuseForHead(const AToken: TGocciaToken);
begin
  raise TGocciaSyntaxError.Create(SForHeadNeedsOfOrIn, AToken.StartLine,
    AToken.Column, FFileName, FSourceLines, SSuggestForOfHead);
end;

// A `for await` head takes a for-of head only (ES2026 §14.7.5): it is never
// read as a for(init; test; update) head. Its reading stopped at the token at
// AAt, where its `of` goes. Without a `;` of its own after that token it is a
// malformed for-of head, refused as a for loop's is (RefuseMalformedForHead,
// whose arguments these are); with one it is a for(init; test; update) head,
// and that token is refused as the place of the `of` a for await head needs.
procedure TGocciaParser.RefuseForAwaitHead(const AAt: Integer;
  const ARefusal: TForHeadRefusal; const AAfterOperand,
  AFromDivides: Boolean; const AHeadStart: Integer);
begin
  if not ForHeadHasOwnSemicolon(AAt, AAfterOperand, AFromDivides) then
    RefuseMalformedForHead(AAt, ARefusal, AHeadStart);
  raise TGocciaSyntaxError.Create(SForAwaitHeadNeedsOf, FTokens[AAt].StartLine,
    FTokens[AAt].Column, FFileName, FSourceLines, SSuggestForOfHead);
end;

// A head that is no for(init; test; update) head and has no `;` of its own
// (ForHeadHasOwnSemicolon from AAt): a malformed for-in or for-of head,
// refused at the token at AAt, the first that fits no head. That token
// follows the binding of a declaration or the target (fhrOfOrIn, fhrTarget),
// and is reported where `of` or `in` goes. After a target that is only `let`
// in non-strict code or `using`, a token that cannot follow an operand stands
// where the binding of a declaration goes, and is reported as the name it
// cannot be (fhrTarget): `for (using class of xs)`, `for (let 1 in obj)`. A
// head that starts with a token that begins no target (fhrNoTarget, AAt the
// head's first token) has no left-hand side for a for-in or for-of loop, and
// that token is reported as the target it cannot begin. One
// that starts with `await using` and a token on its line is the declaration
// it would be with a name there, and that token is reported as the name it
// cannot be: `for (await using class of xs)`.
procedure TGocciaParser.RefuseMalformedForHead(const AAt: Integer;
  const ARefusal: TForHeadRefusal; const AHeadStart: Integer);
var
  First: TGocciaToken;
begin
  RewindTo(AAt);
  // `await using` and a token on its line, where the reading stopped at one
  // of these three tokens: the declaration it would be with a name there,
  // whose name the third token cannot be.
  if (ARefusal in [fhrTarget, fhrNoTarget]) and (AAt <= AHeadStart + 3) and
     ForHeadStartsWithAwaitUsingAndToken(AHeadStart + 1) then
  begin
    RewindTo(AHeadStart + 3);
    ConsumeLexicalBindingName('Expected variable name',
      SSuggestProvideVariableName);
  end;
  case ARefusal of
    fhrTarget:
      begin
        First := FTokens[AHeadStart + 1];
        if (AAt = AHeadStart + 2) and
           ((First.TokenType = gttLet) or
            ((First.TokenType = gttIdentifier) and
             not First.ContainsEscape and
             (First.Lexeme = KEYWORD_USING) and
             not HasLineTerminatorBetween(First, Peek))) and
           not TokenCanFollowOperand(Peek.TokenType) then
          ConsumeIdentifierBinding('Expected variable name',
            SSuggestProvideVariableName);
      end;
    fhrNoTarget:
      begin
        // The target that the head's first token cannot begin, read as one,
        // reports that token, `Expected expression` at `++`. An `await` or
        // `yield` operator is read as a name there; where `of` or `in`
        // follows that name, the head is the for-of or for-in head whose
        // target it cannot be, and it is reported as the reserved word it
        // is: `for (yield of xs)` in a generator.
        TargetForForHead;
        First := FTokens[AHeadStart + 1];
        if (Check(gttIn) or CheckContextualKeyword(KEYWORD_OF)) and
           (First.TokenType = gttIdentifier) and not First.ContainsEscape and
           ((First.Lexeme = KEYWORD_AWAIT) or
            (First.Lexeme = KEYWORD_YIELD)) then
          RaiseReservedWordError(First, 'Unexpected reserved word ''', '''');
      end;
  end;
  RefuseForHead(Peek);
end;

// Whether the tokens from AAt are `await`, `using` and a third token, all on
// one line. Error path only: a token that does not scan is no third token.
function TGocciaParser.ForHeadStartsWithAwaitUsingAndToken(
  const AAt: Integer): Boolean;
var
  AwaitToken, UsingToken, Third: TGocciaToken;
begin
  Result := False;
  try
    EnsureToken(AAt + 2, glgInputElementDiv);
  except
    on TGocciaLexerError do
      Exit;
  end;
  if AAt + 2 >= FTokens.Count then
    Exit;
  AwaitToken := FTokens[AAt];
  UsingToken := FTokens[AAt + 1];
  Third := FTokens[AAt + 2];
  Result := (AwaitToken.TokenType = gttIdentifier) and
    (AwaitToken.Lexeme = KEYWORD_AWAIT) and not AwaitToken.ContainsEscape and
    (UsingToken.TokenType = gttIdentifier) and
    (UsingToken.Lexeme = KEYWORD_USING) and not UsingToken.ContainsEscape and
    not HasLineTerminatorBetween(AwaitToken, UsingToken) and
    (Third.TokenType <> gttEOF) and
    not HasLineTerminatorBetween(UsingToken, Third);
end;

// The reading of the head of a for(init; test; update) loop raised an error,
// whose suggestion is AErrorSuggestion, before its init's `;`. The head is a
// SyntaxError either way; which one depends on whether it has a `;` of its
// own after the token at ARefuseAt, where a for-in or for-of head would have
// needed its `of` or `in`. Without one it is a malformed for-in or for-of
// head (RefuseMalformedForHead). With one it is a malformed head of that
// loop: that error, which the caller raises again, or that loop's
// SyntaxError at `for` while it is off and warning recovery is not on. An
// error of the nesting limit is left to the caller to raise as it is. The
// error of a feature that is off (AFeatureOff), such as a loop of a kind that
// is off in an arrow function in the head, is no error of the head's grammar:
// it is this loop's SyntaxError while this loop is off and warning recovery
// is not on, and is left to the caller otherwise, with no search.
procedure TGocciaParser.RaiseForTraditionalHeadError(
  const AErrorSuggestion: string; const ALine, AColumn, AHeadStart,
  ARefuseAt: Integer; const ARefusal: TForHeadRefusal;
  const AAfterOperand, AFromDivides: Boolean; const AFeatureOff: Boolean);
begin
  if AErrorSuggestion = SSuggestNestingLimitExceeded then
    Exit;
  // A feature that is off is no error of the head's grammar: it is this
  // loop's error while this loop is off and warning recovery is not on, and
  // its own otherwise, with no search, so that an error in a nest of heads
  // is not searched for again by every head around it.
  if AFeatureOff then
  begin
    if not ReadsTraditionalForHeads then
      SkipUnsupportedLoop(STraditionalForLoopsDisabled,
        SSuggestTraditionalForLoops, ALine, AColumn, AHeadStart);
    Exit;
  end;
  if not ForHeadHasOwnSemicolon(ARefuseAt, AAfterOperand, AFromDivides) then
  begin
    // `for (yield in o)` in a generator: an `await` or `yield` operator
    // directly before `in` is the target of a for-in head, which is not read
    // past its `in` while for-in loops are off and warning recovery is not on.
    if (ARefusal = fhrNoTarget) and not ReadsForInHeads and
       (AHeadStart + 2 < FTokens.Count) and
       (FTokens[AHeadStart + 2].TokenType = gttIn) and
       (FTokens[AHeadStart + 1].TokenType = gttIdentifier) and
       not FTokens[AHeadStart + 1].ContainsEscape and
       ((FTokens[AHeadStart + 1].Lexeme = KEYWORD_AWAIT) or
        (FTokens[AHeadStart + 1].Lexeme = KEYWORD_YIELD)) then
      SkipUnsupportedLoop(SForInLoopsDisabled, SSuggestForInLoops, ALine,
        AColumn, AHeadStart);
    RefuseMalformedForHead(ARefuseAt, ARefusal, AHeadStart);
  end;
  if not ReadsTraditionalForHeads then
    SkipUnsupportedLoop(STraditionalForLoopsDisabled,
      SSuggestTraditionalForLoops, ALine, AColumn, AHeadStart);
end;

// Reads the head of a for(init; test; update) loop on from its init, at the
// current token, and the loop. ASeed, when given, is the init's first
// operand, a target that ForStatement has read and that no `of` or `in`
// followed: the init is the expression that goes on from it. Otherwise the
// init starts at the current token: a using or await using declaration, read
// from its first token, or an expression. Where the init cannot be read up to
// its `;`, the head is the SyntaxError RaiseForTraditionalHeadError picks,
// from the token at ARefuseAt.
function TGocciaParser.ReadTraditionalForHead(const ALine, AColumn,
  AWarningsBefore, AHeadStart: Integer; const ASeed: TGocciaExpression;
  const ARefuseAt: Integer; const ARefusal: TForHeadRefusal;
  const AAfterOperand, AFromDivides: Boolean): TGocciaStatement;
var
  InitStmt: TGocciaStatement;
  InitExpr: TGocciaExpression;
  InitLine, InitColumn: Integer;
begin
  InitLine := FTokens[AHeadStart + 1].StartLine;
  InitColumn := FTokens[AHeadStart + 1].Column;
  try
    if Assigned(ASeed) then
    begin
      FSeededOperand := ASeed;
      try
        InitExpr := ExpressionNoIn;
      finally
        FSeededOperand := nil;
      end;
      Consume(gttSemicolon, 'Expected '';'' after for-init expression',
        SSuggestAddSemicolon);
      InitStmt := TGocciaExpressionStatement.Create(InitExpr,
        SourceSpanAtPosition(InitLine, InitColumn));
    end
    else if IsAwaitUsingDeclarationStart then
    begin
      // ForStatement ran CheckAwaitStatement and this refusal on this head
      // before it rewound here; the refusal stays so this path does not
      // depend on that for it
      RefuseAwaitUsingInSyncFunction;
      InitStmt := UsingStatementNoIn;
    end
    else if CheckUnescapedIdentifierKeyword(KEYWORD_USING) and
            CheckNextIdentifierBindingWithLexicalGoal(glgInputElementDiv) and
            not HasLineTerminatorBetween(Peek, FTokens[FCurrent + 1]) then
      InitStmt := UsingStatementNoIn
    else
    begin
      InitExpr := ExpressionNoIn;
      Consume(gttSemicolon, 'Expected '';'' after for-init expression',
        SSuggestAddSemicolon);
      InitStmt := TGocciaExpressionStatement.Create(InitExpr,
        SourceSpanAtPosition(InitLine, InitColumn));
    end;
  except
    on E: TGocciaSyntaxError do
    begin
      // A token that does not scan is reported as itself where this loop is
      // read, and is this loop's SyntaxError while it is off and warning
      // recovery is not on, as it was before the parse read heads.
      if not (E is TGocciaLexerError) then
        RaiseForTraditionalHeadError(E.Suggestion, ALine, AColumn, AHeadStart,
          ARefuseAt, ARefusal, AAfterOperand, AFromDivides,
          E is TGocciaUnsupportedFeatureError)
      else if not ReadsTraditionalForHeads then
        SkipUnsupportedLoop(STraditionalForLoopsDisabled,
          SSuggestTraditionalForLoops, ALine, AColumn, AHeadStart);
      raise;
    end;
  end;
  Result := FinishTraditionalForHead(ALine, AColumn, AWarningsBefore,
    AHeadStart, InitStmt, 0, 0);
end;

// Reads the declaration of a for(init; test; update) head on from its first
// binding, which ForStatement has read (AFirstName or AFirstPattern) and
// after which no `of` or `in` followed, and the loop. In non-strict code a
// `var` declaration of one name with an initializer before `in` is the
// for-in statement of ES2026 B.3.5, `for (var x = init in obj)`, which the
// head becomes `(x = init, obj)` of. Where the declaration cannot be read up
// to its `;`, the head is the SyntaxError RaiseForTraditionalHeadError picks,
// from the token after the first binding (AAfterFirstBinding), where `of` or
// `in` goes: a for-in or for-of head takes no initializer. While for-in loops
// are off, a malformed `var x =` head in which a scan finds an `in` after
// the initializer is that for-in statement, and is reported as that loop.
function TGocciaParser.ReadTraditionalDeclarationHead(const ALine, AColumn,
  AWarningsBefore, AHeadStart, ADeclLine, ADeclColumn: Integer;
  const AIsConst, AIsVar: Boolean; const AFirstName: string;
  const AFirstNameOffset: Integer;
  const AFirstPattern: TGocciaDestructuringPattern;
  const AAfterFirstBinding, AVarLine, AVarColumn: Integer): TGocciaStatement;
var
  Variables: TArray<TGocciaVariableInfo>;
  VarCount: Integer;
  I, J: Integer;
  BindingNames, VariableBindingNames: TUnicodeStringList;
  InExpr: TGocciaExpression;
  HeadExprs: TObjectList<TGocciaExpression>;
  BodyStmt: TGocciaStatement;
  IsForIn, CheckingName: Boolean;
  // The first declarator's initializer was read whole.
  FirstInitializerRead: Boolean;
begin
  IsForIn := False;
  CheckingName := False;
  FirstInitializerRead := False;
  VarCount := 0;
  try
    repeat
      SetLength(Variables, VarCount + 1);
      if VarCount = 0 then
      begin
        if Assigned(AFirstPattern) then
        begin
          Variables[0].Pattern := AFirstPattern;
          Variables[0].IsPattern := True;
        end
        else
        begin
          Variables[0].Name := AFirstName;
          Variables[0].NameOffset := AFirstNameOffset;
        end;
      end
      else if Check(gttLeftBracket) or Check(gttLeftBrace) then
      begin
        Variables[VarCount].Pattern := ParsePattern;
        CheckingName := True;
        if not AIsVar then
          CheckPatternBindingNames(Variables[VarCount].Pattern,
            RejectLetAsLexicalBinding)
        else
          CheckPatternBindingNames(Variables[VarCount].Pattern,
            RejectStrictLetBinding);
        CheckingName := False;
        Variables[VarCount].IsPattern := True;
      end
      else
      begin
        CheckingName := IsIdentifierBindingToken(Peek.TokenType);
        if AIsVar then
          Variables[VarCount].Name :=
            ConsumeLoopVarBindingName('Expected variable name in for-init',
              SSuggestProvideVariableName).Lexeme
        else
          Variables[VarCount].Name :=
            ConsumeLexicalBindingName('Expected variable name in for-init',
              SSuggestProvideVariableName).Lexeme;
        CheckingName := False;
        Variables[VarCount].NameOffset := Previous.Span.StartOffset;
      end;

      if Variables[VarCount].IsPattern then
      begin
        if Check(gttColon) then
        begin
          Advance;
          Variables[VarCount].TypeAnnotation :=
            CollectTypeAnnotation([gttAssign, gttSemicolon, gttComma], '', '', False, True,
            Variables[VarCount].TypeRanges);
        end;
        Consume(gttAssign, 'Destructuring declarations must have an initializer',
          SSuggestDestructuringRequiresInitializer);
        Variables[VarCount].HasInitializer := True;
        Variables[VarCount].Initializer := AssignmentNoIn;
      end
      else
      begin
        if Check(gttColon) then
        begin
          Advance;
          Variables[VarCount].TypeAnnotation :=
            CollectTypeAnnotation([gttAssign, gttSemicolon, gttComma], '', '', False, True,
            Variables[VarCount].TypeRanges);
        end;
        if Match(gttAssign) then
        begin
          Variables[VarCount].HasInitializer := True;
          Variables[VarCount].Initializer := AssignmentNoIn;
          if VarCount = 0 then
            FirstInitializerRead := True;
        end
        else if AIsConst then
          raise TGocciaSyntaxError.Create(
            '''const'' declaration in for-init must have an initializer',
            ADeclLine, ADeclColumn, FFileName, FSourceLines,
            SSuggestAddConstInitializer)
        else
        begin
          Variables[VarCount].HasInitializer := False;
          Variables[VarCount].Initializer := TGocciaLiteralExpression.CreateUndefined(SourceSpanAtPosition(ADeclLine, ADeclColumn));
        end;
      end;
      Inc(VarCount);
    until not Match(gttComma);

    if not AIsVar then
    begin
      BindingNames := TUnicodeStringList.Create;
      VariableBindingNames := TUnicodeStringList.Create;
      try
        for I := 0 to High(Variables) do
        begin
          VariableBindingNames.Clear;
          CollectVariableInfoBindingNames(Variables[I], VariableBindingNames);
          for J := 0 to VariableBindingNames.Count - 1 do
          begin
            if BindingNameSeen(BindingNames, VariableBindingNames[J], FCompileProfile) then
              raise TGocciaSyntaxError.Create(
                'Duplicate lexical binding in for-loop initializer',
                ADeclLine, ADeclColumn, FFileName, FSourceLines);
            BindingNames.Add(VariableBindingNames[J]);
          end;
        end;
      finally
        VariableBindingNames.Free;
        BindingNames.Free;
      end;
    end;

    // ES2026 B.3.5 Initializers in ForIn Statement Heads (non-strict code):
    // for (var x = init in obj) assigns init to x, then enumerates obj.
    IsForIn := AIsVar and (VarCount = 1) and not Variables[0].IsPattern and
      Variables[0].HasInitializer and Check(gttIn) and
      EffectiveNonStrictModeEnabled;
    if not IsForIn then
      Consume(gttSemicolon, 'Expected '';'' after for-init declaration',
        SSuggestAddSemicolon);
  except
    on E: TGocciaSyntaxError do
    begin
      // A name that a later declarator may not bind, as the first one is, is
      // reported as itself: it is no error of the head's grammar, and is the
      // same whether the loop is on or off (#3087). So is a token that does
      // not scan where this loop is read, or where a `var x = init in obj`
      // head of ES2026 B.3.5 may be read as a for-in loop; elsewhere it is
      // this loop's SyntaxError while it is off and warning recovery is not
      // on, as it was before the parse read heads.
      if CheckingName then
        raise;
      if E is TGocciaLexerError then
      begin
        if not ReadsTraditionalForHeads and
           not (AIsVar and (AFirstName <> '') and ReadsForInHeads and
                EffectiveNonStrictModeEnabled) then
          SkipUnsupportedLoop(STraditionalForLoopsDisabled,
            SSuggestTraditionalForLoops, ALine, AColumn, AHeadStart);
        raise;
      end;
      // A `var x = init in obj` head of ES2026 B.3.5 without a `;` of its
      // own, whose initializer could not be read: that loop while for-in
      // loops are off and warning recovery is not on, and the initializer's
      // own error where for-in heads are read. Where the initializer was
      // read and the error is after it, the head is malformed where its
      // `in` would go, as the rest of this routine's heads are. A loop that
      // is off in the initializer is searched past as well: the head is still
      // that for-in statement, as it was before the parse read heads (#3530),
      // so a nest of such heads is searched once by each head around it.
      if (E.Suggestion <> SSuggestNestingLimitExceeded) and AIsVar and
         (AFirstName <> '') and EffectiveNonStrictModeEnabled and
         not ForHeadHasOwnSemicolon(AAfterFirstBinding, True, True) then
      begin
        RewindTo(AHeadStart);
        if not ReadsForInHeads then
        begin
          if LooksLikeForInInitializerHead then
            SkipUnsupportedLoop(SForInLoopsDisabled, SSuggestForInLoops,
              ALine, AColumn, AHeadStart);
        end
        else if not FirstInitializerRead and ScansAsForInInitializerHead then
          raise;
      end;
      RaiseForTraditionalHeadError(E.Suggestion, ALine, AColumn, AHeadStart,
        AAfterFirstBinding, fhrOfOrIn, True, True,
        E is TGocciaUnsupportedFeatureError);
      raise;
    end;
  end;

  if IsForIn then
  begin
    // The head becomes the expression (x = init, obj).
    if not ReadsForInHeads then
    begin
      Variables[0].Initializer.Free;
      Exit(SkipUnsupportedLoop(SForInLoopsDisabled, SSuggestForInLoops,
        ALine, AColumn, AHeadStart));
    end;

    Advance; // consume 'in'
    InExpr := Expression;
    Consume(gttRightParen, 'Expected ")" after for...in expression',
      SSuggestCloseParenForOf);
    Result := SkipLoopReadWhole(FForInLoopsEnabled, SForInLoopsDisabled,
      SSuggestForInLoops, ALine, AColumn, AVarLine, AVarColumn,
      AWarningsBefore);
    if Assigned(Result) then
    begin
      Variables[0].Initializer.Free;
      InExpr.Free;
      Exit;
    end;
    HeadExprs := TObjectList<TGocciaExpression>.Create(True);
    HeadExprs.Add(TGocciaAssignmentExpression.Create(Variables[0].Name,
      Variables[0].Initializer, SourceSpanAtPosition(ADeclLine, ADeclColumn)));
    HeadExprs.Add(InExpr);
    BodyStmt := IterationBodyStatement;
    RejectLabelledFunctionStatementBody(BodyStmt, ALine, AColumn);
    RejectFunctionStatementBody(BodyStmt, ALine, AColumn);
    Result := TGocciaForInStatement.Create(False, Variables[0].Name, nil,
      TGocciaSequenceExpression.Create(HeadExprs,
        SourceSpanAtPosition(ADeclLine, ADeclColumn)),
      BodyStmt, SourceSpanAtPosition(ALine, AColumn));
    TGocciaForInStatement(Result).IsVar := True;
    TGocciaForInStatement(Result).BindingNameOffset := Variables[0].NameOffset;
    Exit;
  end;

  Result := FinishTraditionalForHead(ALine, AColumn, AWarningsBefore,
    AHeadStart, TGocciaVariableDeclaration.Create(Variables, AIsConst,
      SourceSpanAtPosition(ADeclLine, ADeclColumn), AIsVar),
    AVarLine, AVarColumn);
end;

// The head of a for(init; test; update) loop from after its init's `;`, the
// test and the update, then the loop: AInit, or nil for an empty init. While
// the loop is off and warning recovery is not on, its SyntaxError at `for`.
// Under warning recovery while it is off, or while the head declares with
// the `var` at AVarLine:AVarColumn and `var` is off, the loop is skipped once
// its head is read (SkipLoopReadWhole).
function TGocciaParser.FinishTraditionalForHead(const ALine, AColumn,
  AWarningsBefore, AHeadStart: Integer; const AInit: TGocciaStatement;
  const AVarLine, AVarColumn: Integer): TGocciaStatement;
var
  CondExpr, UpdateExpr: TGocciaExpression;
  BodyStmt: TGocciaStatement;
begin
  if not ReadsTraditionalForHeads then
  begin
    AInit.Free;
    Exit(SkipUnsupportedLoop(STraditionalForLoopsDisabled,
      SSuggestTraditionalForLoops, ALine, AColumn, AHeadStart));
  end;

  CondExpr := nil;
  UpdateExpr := nil;

  // ---- CONDITION ----
  if Match(gttSemicolon) then
    CondExpr := nil
  else
  begin
    CondExpr := Expression;
    Consume(gttSemicolon, 'Expected '';'' after for-condition',
      SSuggestAddSemicolon);
  end;

  // ---- UPDATE ----
  if Check(gttRightParen) then
    UpdateExpr := nil
  else
    UpdateExpr := Expression;
  Consume(gttRightParen, 'Expected '')'' after for-update',
    SSuggestCloseParenExpression);

  Result := SkipLoopReadWhole(FTraditionalForLoopsEnabled,
    STraditionalForLoopsDisabled, SSuggestTraditionalForLoops, ALine, AColumn,
    AVarLine, AVarColumn, AWarningsBefore);
  if Assigned(Result) then
  begin
    AInit.Free;
    CondExpr.Free;
    UpdateExpr.Free;
    Exit;
  end;

  // ---- BODY ----
  BodyStmt := IterationBodyStatement;
  RejectLabelledFunctionStatementBody(BodyStmt, ALine, AColumn);
  RejectFunctionStatementBody(BodyStmt, ALine, AColumn);

  Result := TGocciaForStatement.Create(AInit, CondExpr, UpdateExpr,
    BodyStmt, SourceSpanAtPosition(ALine, AColumn));
end;

function TGocciaParser.WhileStatement: TGocciaStatement;
var
  Line, Column: Integer;
  Condition: TGocciaExpression;
  BodyStmt: TGocciaStatement;
begin
  Line := Previous.StartLine;
  Column := Previous.Column;

  if not FWhileLoopsEnabled then
  begin
    AddUnsupportedFeatureWarning('''while'' loops are not supported by default in GocciaScript',
      'Use for...of/array methods, or enable --compat-while-loops',
      Line, Column);

    SkipBalancedParens;
    BodyStmt := StatementWithoutDirectLabels;
    BodyStmt.Free;

    Result := TGocciaEmptyStatement.Create(SourceSpanAtPosition(Line, Column));
    Exit;
  end;

  Consume(gttLeftParen, 'Expected "(" after "while"',
    SSuggestOpenParenCondition);
  Condition := Expression;
  Consume(gttRightParen, 'Expected ")" after while condition',
    SSuggestCloseParenCondition);

  BodyStmt := IterationBodyStatement;
  RejectLabelledFunctionStatementBody(BodyStmt, Line, Column);
  RejectFunctionStatementBody(BodyStmt, Line, Column);

  Result := TGocciaWhileStatement.Create(Condition, BodyStmt, SourceSpanAtPosition(Line, Column));
end;

function TGocciaParser.DoWhileStatement: TGocciaStatement;
var
  Line, Column: Integer;
  BodyStmt: TGocciaStatement;
  Condition: TGocciaExpression;
begin
  Line := Previous.StartLine;
  Column := Previous.Column;

  if not FWhileLoopsEnabled then
  begin
    AddUnsupportedFeatureWarning('''do...while'' loops are not supported by default in GocciaScript',
      'Use for...of/array methods, or enable --compat-while-loops',
      Line, Column);

    BodyStmt := StatementWithoutDirectLabels;
    try
      Consume(gttWhile, 'Expected "while" after do body',
        SSuggestAddWhileAfterDo);
      SkipBalancedParens;
      ConsumeDoWhileSemicolonOrASI('Expected ";" after do-while statement',
        SSuggestAddSemicolon);
    finally
      BodyStmt.Free;
    end;

    Result := TGocciaEmptyStatement.Create(SourceSpanAtPosition(Line, Column));
    Exit;
  end;

  BodyStmt := IterationBodyStatement;
  RejectLabelledFunctionStatementBody(BodyStmt, Line, Column);
  RejectFunctionStatementBody(BodyStmt, Line, Column);

  Consume(gttWhile, 'Expected "while" after do body',
    SSuggestAddWhileAfterDo);
  Consume(gttLeftParen, 'Expected "(" after "while"',
    SSuggestOpenParenCondition);
  Condition := Expression;
  Consume(gttRightParen, 'Expected ")" after do-while condition',
    SSuggestCloseParenCondition);
  ConsumeDoWhileSemicolonOrASI('Expected ";" after do-while statement',
    SSuggestAddSemicolon);

  Result := TGocciaDoWhileStatement.Create(BodyStmt, Condition, SourceSpanAtPosition(Line, Column));
end;

function TGocciaParser.WithStatement: TGocciaStatement;
var
  Line, Column: Integer;
  ObjectExpr: TGocciaExpression;
  BodyStmt: TGocciaStatement;
begin
  Line := Previous.StartLine;
  Column := Previous.Column;

  if FStrictModeSourceActive then
    raise TGocciaSyntaxError.Create(
      'Strict mode code must not include a with statement',
      Line, Column, FFileName, FSourceLines);

  if not FNonStrictModeEnabled then
  begin
    if FModuleSource then
      RaiseModuleWithStatementError(Line, Column);

    if FDetectModuleGoal and (FDeferredWithLine = 0) then
    begin
      FDeferredWithLine := Line;
      FDeferredWithColumn := Column;
    end;
    if not (FDetectModuleGoal and not FWarningUnsupportedFeatures) then
      AddUnsupportedFeatureWarning(SWithStatementNeedsNonStrictMode,
        SSuggestWithStatementNonStrictMode, Line, Column);
    SkipBalancedParens;
    SkipStatementOrBlock;
    Result := TGocciaEmptyStatement.Create(SourceSpanAtPosition(Line, Column));
    Exit;
  end;

  Consume(gttLeftParen, 'Expected ''('' after ''with''',
    SSuggestCloseParenExpression);
  ObjectExpr := Expression;
  Consume(gttRightParen, 'Expected '')'' after with object',
    SSuggestCloseParenExpression);

  BodyStmt := StatementWithoutDirectLabels;
  RejectLabelledFunctionStatementBody(BodyStmt, Line, Column);
  RejectFunctionStatementBody(BodyStmt, Line, Column);

  Result := TGocciaWithStatement.Create(ObjectExpr, BodyStmt, SourceSpanAtPosition(Line, Column));
end;

function TGocciaParser.FunctionStatement(const AIsAsync: Boolean;
  const AIsGenerator: Boolean; const AStartLine: Integer;
  const AStartColumn: Integer): TGocciaStatement;
var
  Line, Column: Integer;
  TypeParameters: TGocciaTypeRangeArray;
  NameToken: TGocciaToken;
  FunctionExpr: TGocciaFunctionExpression;
begin
  if AStartLine > 0 then
  begin
    Line := AStartLine;
    Column := AStartColumn;
  end
  else
  begin
    Line := Previous.StartLine;
    Column := Previous.Column;
  end;

  if not FFunctionDeclarationsEnabled then
  begin
    AddUnsupportedFeatureWarning('''function'' declarations are not supported in GocciaScript',
      'Use arrow functions: const name = (...) => { ... }; for this binding, use method shorthand: ({ name(...) {} }).name',
      Line, Column);
    SkipUnsupportedFunctionSignature;
    Result := TGocciaEmptyStatement.Create(SourceSpanAtPosition(Line, Column));
    Exit;
  end;

  if AIsGenerator then
    Consume(gttStar, 'Expected "*" after "function" in generator declaration');

  EnsureToken(FCurrent, glgInputElementDiv);
  NameToken := ConsumeVarBindingName('Expected function name',
    SSuggestProvideFunctionName);

  if CheckWithLexicalGoal(gttLess, glgInputElementDiv) then
    CollectGenericParameters(TypeParameters)
  else
    TypeParameters := nil;

  FunctionExpr := TGocciaFunctionExpression(ParseFunctionBodyExpression(Line,
    Column, AIsAsync, AIsGenerator, True));
  if not Assigned(FunctionExpr) then
  begin
    Result := TGocciaEmptyStatement.Create(SourceSpanAtPosition(Line, Column),
      etkOverload);
    AppendTypeRanges(TypeParameters, FSignatureTypeRanges);
    TGocciaEmptyStatement(Result).SetSignature(FSignatureParameters,
      TypeParameters);
    Exit;
  end;
  FunctionExpr.AddTypeRanges(TypeParameters);
  ValidateStrictFunctionBindingName(NameToken.Lexeme, FunctionExpr,
    NameToken.StartLine, NameToken.Column);
  FunctionExpr.SourceRange := ExtractSourceRangeLazy(Line, Column);
  FunctionExpr.IsAsync := AIsAsync;
  FunctionExpr.IsGenerator := AIsGenerator;
  // ES2026 §15.2 / §15.5 / §15.6: FunctionDeclaration, GeneratorDeclaration, and
  // AsyncGeneratorDeclaration get their own `prototype` data property
  // (MakeConstructor).  Plain `async function` declarations do not.
  FunctionExpr.HasOwnPrototype := AIsGenerator or (not AIsAsync);
  FunctionExpr.NameOffset := NameToken.Span.StartOffset;

  Result := TGocciaFunctionDeclaration.Create(
    NameToken.Lexeme, FunctionExpr, SourceSpanAtPosition(Line, Column));
end;

function TGocciaParser.ReturnStatement: TGocciaStatement;
var
  Value: TGocciaExpression;
  Line, Column: Integer;
begin
  Line := Previous.StartLine;
  Column := Previous.Column;
  // ES2026 15.1.1 / 15.7.1: return is only valid in a function body, not in global or module code or a class
  // static block
  // or a namespace body (TypeScript's TS1108)
  if (FFunctionDepth = 0) or (FStaticBlockFunctionDepth = FFunctionDepth) or
     (FNamespaceBodyFunctionDepth = FFunctionDepth) then
    raise TGocciaSyntaxError.Create('Illegal return statement', Line, Column, FFileName, FSourceLines, '');

  // ES2026 §12.10.1 restricted production: return [no LineTerminator here] Expression
  if CheckSemicolonOrASI then
  begin
    Value := nil;
    if Check(gttSemicolon) then
      Advance;
  end
  else
  begin
    Value := Expression;
    ConsumeSemicolonOrASI('Expected ";" after return value',
      SSuggestAddSemicolon);
  end;
  Result := TGocciaReturnStatement.Create(Value, SourceSpanAtPosition(Line, Column));
end;

function TGocciaParser.ThrowStatement: TGocciaStatement;
var
  Value: TGocciaExpression;
  Line, Column: Integer;
begin
  Line := Previous.StartLine;
  Column := Previous.Column;

  // ES2026 §12.10.1 restricted production: throw [no LineTerminator here] Expression
  if FAutomaticSemicolonInsertion and HasLineTerminatorBeforePeek then
    raise TGocciaSyntaxError.Create('Illegal newline after throw',
      Line, Column, FFileName, FSourceLines,
      'Move the throw expression to the same line as the throw keyword');

  Value := Expression;
  ConsumeSemicolonOrASI('Expected ";" after throw value',
    SSuggestAddSemicolon);
  Result := TGocciaThrowStatement.Create(Value, SourceSpanAtPosition(Line, Column));
end;

function TGocciaParser.TryStatement: TGocciaStatement;
var
  Block, CatchBlock, FinallyBlock: TGocciaBlockStatement;
  CatchParam: string;
  Line, Column, CatchLine, CatchColumn: Integer;
  ParamToken: TGocciaToken;
  TryStmt: TGocciaTryStatement;
  CatchType: string;
  CatchTypeRanges: TGocciaTypeRangeArray;
  CatchPattern: TGocciaMatchPattern;
  CatchBindingPattern: TGocciaDestructuringPattern;
begin
  Line := Previous.StartLine;
  Column := Previous.Column;

  Consume(gttLeftBrace, 'Expected "{" after "try"',
    SSuggestOpenBraceTryBlock);
  Block := BlockStatement;
  CatchParam := '';
  CatchLine := 0;
  CatchColumn := 0;
  CatchBlock := nil;
  FinallyBlock := nil;
  CatchType := '';
  CatchPattern := nil;
  CatchBindingPattern := nil;

  if Match(gttCatch) then
  begin
    if Check(gttLeftParen) then
    begin
      Consume(gttLeftParen, 'Expected "(" after "catch"',
        SSuggestOpenParenCatchClause);
      if Check(gttLeftBracket) or Check(gttLeftBrace) then
        CatchBindingPattern := ParsePattern
      else
      begin
        ParamToken := ConsumeVarBindingName('Expected catch parameter',
          SSuggestProvideCatchParameter);
        CatchParam := ParamToken.Lexeme;
        CatchLine := ParamToken.StartLine;
        CatchColumn := ParamToken.Column;
        if Check(gttColon) then
        begin
          Advance;
          { The collector reports the missing annotation itself now — and does
            it by whether anything was consumed, so a type that renders as ''
            (a template literal type) is no longer mistaken for an absent one. }
          CatchType := CollectTypeAnnotation([gttRightParen], '', '', False, True,
            CatchTypeRanges);
        end;
        if (CatchType = '') and MatchContextualKeyword(KEYWORD_IS) then
          CatchPattern := ParseMatchPattern;
      end;
      Consume(gttRightParen, 'Expected ")" after catch parameter',
        SSuggestCloseParenCatchClause);
    end
    else
      CatchParam := '';

    Consume(gttLeftBrace, 'Expected "{" after catch clause',
      SSuggestOpenBraceCatchBlock);
    CatchBlock := BlockStatement;
  end;

  if Match(gttFinally) then
  begin
    Consume(gttLeftBrace, 'Expected "{" after "finally"',
      SSuggestOpenBraceFinallyBlock);
    FinallyBlock := BlockStatement;
  end;

  if (CatchBlock = nil) and (FinallyBlock = nil) then
    raise TGocciaSyntaxError.Create('Missing catch or finally after try',
      Line, Column, FFileName, FSourceLines,
      SSuggestMissingCatchOrFinally);

  TryStmt := TGocciaTryStatement.Create(Block, CatchParam, CatchBlock,
    FinallyBlock, SourceSpanAtPosition(Line, Column), CatchPattern, CatchBindingPattern);
  TryStmt.CatchParamType := CatchType;
  TryStmt.CatchParamTypeRanges := CatchTypeRanges;
  TryStmt.CatchParamLine := CatchLine;
  TryStmt.CatchParamColumn := CatchColumn;
  Result := TryStmt;
end;

{ Nil for an overload signature: a header that ends without a body, at a
  semicolon, the end of the class body, or under ASI a line break. }
// ClassMethod: a method's body allows super.x
function TGocciaParser.ClassMethod(const AIsStatic: Boolean; const AIsAsync: Boolean; const AIsGenerator: Boolean): TGocciaClassMethod;
var
  SavedSuperPropertyAllowed: Boolean;
begin
  SavedSuperPropertyAllowed := FSuperPropertyAllowed;
  FSuperPropertyAllowed := True;
  try
    Result := ClassMethodImpl(AIsStatic, AIsAsync, AIsGenerator);
  finally
    FSuperPropertyAllowed := SavedSuperPropertyAllowed;
  end;
end;

function TGocciaParser.ClassMethodImpl(const AIsStatic: Boolean; const AIsAsync: Boolean; const AIsGenerator: Boolean): TGocciaClassMethod;
var
  Parameters: TGocciaParameterArray;
  Body: TGocciaASTNode;
  Name: string;
  Line, Column: Integer;
  MethodGenericParams, MethodReturnType: string;
  MethodTypeRanges, ReturnTypeRanges, ThisParameter: TGocciaTypeRangeArray;
  SavedActiveLabels, SavedActiveIterationLabels: TUnicodeStringList;
  SavedDirectLabelStart: Integer;
  SavedInAsyncFunction, SavedInGeneratorFunction: Integer;
  OuterDirectEvalUsage: TGocciaDirectEvalUsage;
begin
  Line := Previous.StartLine;
  Column := Previous.Column;

  MethodGenericParams := CollectGenericParameters(MethodTypeRanges);

  // No expression starts after a method's type parameters, so the token there
  // is read under the Div goal: a '/' is a punctuator refused at its position
  // (#3113).
  if not CheckWithLexicalGoal(gttLeftParen, glgInputElementDiv) then
    RaiseSyntaxErrorAtCursor('Expected "(" after a method name',
      SSuggestOpenParenMethodParameterList);
  Advance;

  SavedInAsyncFunction := FInAsyncFunction;
  SavedInGeneratorFunction := FInGeneratorFunction;
  Inc(FFunctionDepth);
  if Assigned(FCompileProfile) then
    BeginProfiledFunction(Line, Column);
  FInAsyncFunction := Ord(AIsAsync);
  FInGeneratorFunction := Ord(AIsGenerator);
  OuterDirectEvalUsage := EnterDirectEvalScope;
  try
    Parameters := ParseParameterList(ThisParameter);
    AppendTypeRanges(MethodTypeRanges, ThisParameter);
    Consume(gttRightParen, 'Expected ")" after parameters',
      SSuggestCloseParenParameterList);
    ValidateParameterEarlyErrors(Parameters, Line, Column, True,
      AIsAsync, AIsGenerator, True);

    MethodReturnType := '';
    if Check(gttColon) then
    begin
      Advance;
      // A signature's return type can end at the class's closing '}'.
      MethodReturnType := CollectTypeAnnotation([gttLeftBrace, gttSemicolon,
        gttRightBrace], '', '', True, True, ReturnTypeRanges);
      AppendTypeRanges(MethodTypeRanges, ReturnTypeRanges);
    end;

    // A method header with no body is a TypeScript overload signature: type
    // syntax for the implementation that follows, so nothing of it is kept.
    if ClassMemberSignatureEnds then
      Exit(nil);

    Consume(gttLeftBrace, 'Expected "{" before method body',
      SSuggestOpenBraceMethodBody);
    EnterFunctionLabelScope(SavedActiveLabels, SavedActiveIterationLabels,
      SavedDirectLabelStart);
    try
      Body := ParseFunctionBodyBlock(Parameters);
      Result := TGocciaClassMethod.Create(Name, Parameters, Body, AIsStatic, SourceSpanAtPosition(Line, Column));
      Result.IsAsync := AIsAsync;
      Result.IsGenerator := AIsGenerator;
      Result.GenericParams := MethodGenericParams;
      Result.ReturnType := MethodReturnType;
      Result.AddTypeRanges(MethodTypeRanges);
      Result.SourceRange := ExtractSourceRangeLazy(Line, Column);
      Result.DirectEvalUsage := FDirectEvalUsage;
    finally
      LeaveFunctionLabelScope(SavedActiveLabels, SavedActiveIterationLabels,
        SavedDirectLabelStart);
    end;
  finally
    LeaveDirectEvalScope(OuterDirectEvalUsage);
    FInGeneratorFunction := SavedInGeneratorFunction;
    FInAsyncFunction := SavedInAsyncFunction;
    Dec(FFunctionDepth);
    if Assigned(FCompileProfile) then
      EndProfiledFunction;
  end;
end;

// AStart, when given, is the token the statement starts at: the `abstract`
// before `class`. The class's own source text starts at `class` either way,
// as TypeScript emits it without the modifier.
function TGocciaParser.ClassDeclaration(
  const AStart: TGocciaToken): TGocciaStatement;
var
  Name: string;
  ClassDef: TGocciaClassDefinition;
  Line, Column, NameOffset: Integer;
begin
  Line := Previous.StartLine;
  Column := Previous.Column;

  EnsureToken(FCurrent, glgInputElementDiv);
  Name := ConsumeClassBindingName('Expected class name',
    SSuggestProvideClassName).Lexeme;
  NameOffset := Previous.Span.StartOffset;
  ClassDef := ParseClassBody(Name);
  ClassDef.NameOffset := NameOffset;
  ClassDef.SourceRange := ExtractSourceRangeLazy(Line, Column);
  if Assigned(AStart) then
    Result := TGocciaClassDeclaration.Create(ClassDef,
      SourceSpanFromToken(AStart))
  else
    Result := TGocciaClassDeclaration.Create(ClassDef,
      SourceSpanAtPosition(Line, Column));
end;

// TC39 Decorators §15.7 Decorator (tc39/ecma262#2417):
//   Decorator : @ DecoratorMemberExpression | @ DecoratorParenthesizedExpression
//     | @ DecoratorCallExpression
//   DecoratorMemberExpression : IdentifierReference
//     | DecoratorMemberExpression . IdentifierName
//     | DecoratorMemberExpression . PrivateIdentifier
//   DecoratorParenthesizedExpression : ( Expression[+In] )
//   DecoratorCallExpression : DecoratorMemberExpression Arguments
// A token after the `@` that starts none of these, and a token that would go
// on with an expression past the end of one (`.`, `?.`, `(`, a template, or a
// `[` outside a class body, where it starts no computed member name), is a
// SyntaxError where it stands (#3471). Any other expression goes in
// parentheses.
//
// In TypeScript source a decorator's call may take type arguments,
// `@d<string>()`, as a call elsewhere does; they are erased with it. Only a
// call takes them: `@d<string> class C {}` stays an error, as in TypeScript.
function TGocciaParser.ParseDecoratorExpression(
  const AInClassBody: Boolean): TGocciaExpression;
var
  Arguments: TObjectList<TGocciaExpression>;
  Arg: TGocciaExpression;
  PropertyName: string;
  Line, Column: Integer;
  CalleeEnd, Token: TGocciaToken;
  SpreadSpan: TGocciaSourceSpan;
  TypeArguments: TGocciaTypeRangeArray;
  Instantiation: Boolean;

  // `await` where it is the operator and `yield` in a generator are no
  // IdentifierReference (ES2026 §13.1). At the top level of a source whose
  // goal is still being detected, ValidateIdentifierReference holds `await`
  // back until the goal is known.
  function IsOperatorKeyword(const AToken: TGocciaToken): Boolean;
  begin
    if AToken.Lexeme = KEYWORD_YIELD then
      Exit(FInGeneratorFunction > 0);
    if AToken.Lexeme <> KEYWORD_AWAIT then
      Exit(False);
    Result := IsAwaitOperatorContext and
      not (FDetectModuleGoal and not FModuleSource and (FFunctionDepth = 0) and
           (FStaticBlockFunctionDepth < 0));
  end;

begin
  if Match(gttLeftParen) then
  begin
    Result := Expression;
    Consume(gttRightParen, 'Expected ")" after decorator expression',
      SSuggestCloseParenDecoratorExpression);
  end
  else
  begin
    if not (IsIdentifierBindingToken(Peek.TokenType) or
            (Check(gttLet) and EffectiveNonStrictModeEnabled)) then
      RaiseSyntaxErrorAtCursor(SDecoratorGrammar,
        SSuggestDecoratorParenthesized);
    if not Check(gttLet) then
      ValidateIdentifierReference(Peek);
    if IsOperatorKeyword(Peek) then
      RaiseSyntaxErrorAtCursor(SDecoratorGrammar,
        SSuggestDecoratorParenthesized);
    Token := Advance;
    Result := TGocciaIdentifierExpression.Create(Token.Lexeme, Token.Span);
    while Match(gttDot) do
    begin
      Line := Previous.StartLine;
      Column := Previous.Column;
      if Match(gttHash) then
      begin
        PropertyName := Consume(gttIdentifier,
          'Expected private field name after "#"',
          SSuggestPrivateFieldMustFollow).Lexeme;
        RecordPrivateNameReference(PropertyName, Previous.StartLine,
          Previous.Column);
        Result := TGocciaPrivateMemberExpression.Create(
          Result, PropertyName, SourceSpanAtPosition(Line, Column));
      end
      else
      begin
        if IsIdentifierNameToken(AskedTokenType) then
          PropertyName := Advance.Lexeme
        else
          RaiseSyntaxErrorAtCursor('Expected property name after "."',
            SSuggestPropertyNameIdentifier);
        Result := TGocciaMemberExpression.Create(
          Result, PropertyName, False, SourceSpanFromToken(Previous));
      end;
      // A link counts once it is parsed, as in Call.
      CountChainLink;
    end;

    TypeArguments := nil;
    if CheckWithLexicalGoal(gttLess, glgInputElementDiv) then
      TryCollectCallExpressionTypeArguments(TypeArguments, Instantiation, True);
    if Check(gttLeftParen) then
    begin
      { Read before Advance consumes the `(`, as in Call. }
      CalleeEnd := Previous;
      CalleeEnd := CallPositionToken(Result, CalleeEnd, Advance);
      Arguments := TObjectList<TGocciaExpression>.Create(True);
      try
        if not Check(gttRightParen) then
        begin
          repeat
            if Match(gttSpread) then
            begin
              // Read before the argument is parsed: a call's arguments have
              // no fixed evaluation order (see ArrayLiteral).
              SpreadSpan := Previous.Span;
              Arg := TGocciaSpreadExpression.Create(Assignment, SpreadSpan);
            end
            else
              Arg := Assignment;
            Arguments.Add(Arg);
          until not Match(gttComma) or Check(gttRightParen);
        end;
        Consume(gttRightParen, 'Expected ")" after arguments',
          SSuggestCloseParenArguments);
      except
        Arguments.Free;
        raise;
      end;
      Result := TGocciaCallExpression.Create(Result, Arguments,
        SourceSpanFromToken(CalleeEnd));
      Result.AddTypeRanges(TypeArguments);
      NoteDirectEvalCandidate(TGocciaCallExpression(Result));
      CountChainLink;
    end;
  end;

  if Check(gttDot) or Check(gttOptionalChaining) or Check(gttLeftParen) or
     Check(gttTemplate) or Check(gttTemplateHead) or
     (not AInClassBody and Check(gttLeftBracket)) then
    RaiseSyntaxErrorAtCursor(SDecoratorGrammar,
      SSuggestDecoratorParenthesized);
end;

function TGocciaParser.ParseDecorators(
  const AInClassBody: Boolean): TGocciaDecoratorList;
begin
  SetLength(Result, 0);
  while Check(gttAt) do
  begin
    Advance;
    SetLength(Result, Length(Result) + 1);
    // Each decorator is a tree of its own: its chain links must not add up
    // with those of the decorators beside it (see LeaveNesting).
    EnterNesting;
    Result[High(Result)] := ParseDecoratorExpression(AInClassBody);
    LeaveNesting;
  end;
end;

{ A decorated class statement starts at its first decorator, its first token
  (ADR 0118); the class's own source text still starts at `class`. }
function TGocciaParser.DecoratedClassDeclaration(
  const ADecorators: TGocciaDecoratorList;
  const AStart: TGocciaToken): TGocciaStatement;
var
  Name: string;
  ClassDef: TGocciaClassDefinition;
  Line, Column, NameOffset: Integer;
begin
  MatchAbstractClassModifier;
  Consume(gttClass, 'Decorators can only be applied to class declarations',
    SSuggestDecoratorsOnlyClasses);
  Line := Previous.StartLine;
  Column := Previous.Column;

  EnsureToken(FCurrent, glgInputElementDiv);
  Name := ConsumeClassBindingName('Expected class name',
    SSuggestProvideClassName).Lexeme;
  NameOffset := Previous.Span.StartOffset;
  ClassDef := ParseClassBody(Name);
  ClassDef.NameOffset := NameOffset;
  ClassDef.SourceRange := ExtractSourceRangeLazy(Line, Column);
  ClassDef.FDecorators := ADecorators;
  Result := TGocciaClassDeclaration.Create(ClassDef, SourceSpanFromToken(AStart));
end;

{ An enum member's initializer is a literal whose value is no Number: a
  string, a template, a BigInt, a boolean or null (parenthesized or not: the
  tree keeps no node for parentheses). A member after it cannot be
  auto-initialized (EnumDeclaration). }
function EnumInitializerIsNonNumberLiteral(
  const AInitializer: TGocciaExpression): Boolean;
begin
  if AInitializer is TGocciaLiteralExpression then
    Result := TGocciaLiteralExpression(AInitializer).Kind in
      [lkString, lkBigInt, lkBoolean, lkNull]
  else
    Result := (AInitializer is TGocciaTemplateLiteralExpression) or
      (AInitializer is TGocciaTemplateWithInterpolationExpression);
end;

// TC39 proposal-enum
function TGocciaParser.EnumDeclaration: TGocciaStatement;
var
  Name, MemberName: string;
  Members: TArray<TGocciaEnumMember>;
  MemberCount: Integer;
  Initializer: TGocciaExpression;
  Line, Column, NameOffset, MemberLine, MemberColumn, MemberNameOffset: Integer;
  IsBinding: Boolean;
  MemberNames: TOrderedStringMap<Boolean>;
begin
  Line := Previous.StartLine;
  Column := Previous.Column;

  Name := ConsumeIdentifierBinding('Expected enum name',
    SSuggestEnumName).Lexeme;
  NameOffset := Previous.Span.StartOffset;
  EnsureToken(FCurrent, glgInputElementDiv);
  Consume(gttLeftBrace, 'Expected "{" after enum name',
    SSuggestOpenBraceEnumBody);

  MemberCount := 0;
  SetLength(Members, 0);

  MemberNames := TOrderedStringMap<Boolean>.Create;
  try
    while not Check(gttRightBrace) and not IsAtEnd do
    begin
      // TC39 proposal-enum, Enum Member Names: an IdentifierName, a reserved
      // word or an escaped one included, or a StringLiteral.
      if not (Check(gttString) or IsIdentifierNameToken(AskedTokenType)) then
        RaiseSyntaxErrorAtCursor('Expected enum member name',
          SSuggestEnumMemberName);
      // "An IdentifierReference in an enum member initializer may refer to the
      // name of a prior declaration": a string that spells no identifier name
      // ("%this", "a b", "") names nothing a later initializer can refer to.
      // The lexer knows which identifier rules the source is read under; a
      // parser made from a token list has none to ask, and there no string
      // name binds.
      if Check(gttString) then
        IsBinding := Assigned(FLexer) and FLexer.IsIdentifierNameText(Peek.Lexeme)
      else
        IsBinding := True;
      MemberLine := Peek.StartLine;
      MemberColumn := Peek.Column;
      MemberNameOffset := Peek.Span.StartOffset;
      MemberName := ConsumeLiteralPropertyName('Expected enum member name',
        SSuggestEnumMemberName);

      // A member without an initializer is auto-initialized, as in
      // TypeScript (proposal-enum leaves auto-initializers to a future
      // proposal): 0 when it is the first member, the previous member's value
      // plus one when that is a Number. After a member whose initializer is a
      // literal that is no Number (a string, a template, a BigInt, a boolean
      // or null) the parser can tell it has no value to count from, so that
      // is a SyntaxError here, at the member, as TypeScript's "Enum member
      // must have initializer" is; any other previous value is checked when
      // the declaration runs (TCompiler.CompileEnum). A repeated name is the
      // duplicate-member error below instead.
      if Match(gttAssign) then
        Initializer := Assignment
      else
      begin
        Initializer := nil;
        if (MemberCount > 0) and not MemberNames.ContainsKey(MemberName) and
           EnumInitializerIsNonNumberLiteral(Members[MemberCount - 1].Initializer) then
          raise TGocciaSyntaxError.Create(
            Format(SErrorEnumMemberAutoNotNumber,
              [MemberName, Members[MemberCount - 1].Name]),
            MemberLine, MemberColumn, FFileName, FSourceLines,
            SSuggestEnumExplicitValues);
      end;

      // TC39 proposal-enum, Enum Member Names: "An enum may not have duplicate
      // member names." A name is its string value, the lexeme with its escapes
      // resolved, so A, "A", \u0041 and "\u0041" are one name, while names
      // that differ only in case or in Unicode normalization form are two.
      // The name is compared once the member has parsed, as an import
      // attribute's key is, so a member's own grammar error comes first; the
      // error is reported at the member's name.
      if MemberNames.ContainsKey(MemberName) then
        raise TGocciaSyntaxError.Create(
          Format('Duplicate enum member ''%s''', [MemberName]),
          MemberLine, MemberColumn, FFileName, FSourceLines,
          SSuggestEnumDistinctMemberNames);
      MemberNames.Add(MemberName, True);

      Inc(MemberCount);
      SetLength(Members, MemberCount);
      Members[MemberCount - 1].Name := MemberName;
      Members[MemberCount - 1].IsBinding := IsBinding;
      Members[MemberCount - 1].Initializer := Initializer;
      Members[MemberCount - 1].NameOffset := MemberNameOffset;

      if not Match(gttComma) then
        Break;
    end;
  finally
    MemberNames.Free;
  end;

  Consume(gttRightBrace, 'Expected "}" after enum members',
    SSuggestCloseEnum);

  Result := TGocciaEnumDeclaration.Create(Name, Members, SourceSpanAtPosition(Line, Column));
  TGocciaEnumDeclaration(Result).NameOffset := NameOffset;
end;

function TGocciaParser.ImportDeclaration: TGocciaStatement;
var
  Imports: TStringStringMap;
  AttributeType, DuplicateBinding, ImportedName, LocalName, ModulePath,
    NamespaceName: string;
  ImportedNameToken: TGocciaToken;
  Line, Column: Integer;
  IsTypeOnlyBinding: Boolean;
  SpecifierStart, ErasedFirstToken: Integer;

  { Imports keys on the local name, so a second binding of one name would
    replace the first unseen: note it for the Module early error. }
  procedure AddNamedImport(const ALocalName, AImportedName: string);
  begin
    if (DuplicateBinding = '') and Imports.ContainsKey(ALocalName) then
      DuplicateBinding := ALocalName;
    Imports.Add(ALocalName, AImportedName);
  end;

  function ParseImportAttributeTypeIfPresent: string;
  var
    AttributeKey: string;
    AttributeKeyColumn: Integer;
    AttributeKeyLine: Integer;
    AttributeKeyToken: TGocciaToken;
    AttributeValueToken: TGocciaToken;
    SeenTypeAttribute: Boolean;
  begin
    Result := '';
    SeenTypeAttribute := False;
    if not Match(gttWith) then
      Exit;

    Consume(gttLeftBrace, 'Expected "{" after import attributes "with"',
      SSuggestOpenBraceImportList);

    while not Check(gttRightBrace) and not IsAtEnd do
    begin
      AttributeKey := ConsumeLiteralPropertyName(
        'Expected import attribute key',
        'Use an identifier or string key in the import attribute bag');
      AttributeKeyToken := Previous;
      AttributeKeyLine := Previous.StartLine;
      AttributeKeyColumn := Previous.Column;
      Consume(gttColon, 'Expected ":" after import attribute key',
        'Add ":" between the attribute key and value');
      AttributeValueToken := ConsumeStringLiteral(
        'Expected string import attribute value',
        'Import attribute values must be string literals');
      RecordImportAttribute(AttributeKeyToken, AttributeValueToken);
      // ES2026 16.2.1.1: WithClauseToAttributes may not list a key twice
      if (AttributeKey = KEYWORD_TYPE) and SeenTypeAttribute then
        raise TGocciaSyntaxError.Create(
          Format('Duplicate import attribute "%s"', [AttributeKey]),
          AttributeKeyLine, AttributeKeyColumn, FFileName, FSourceLines);
      SeenTypeAttribute := SeenTypeAttribute or (AttributeKey = KEYWORD_TYPE);
      if AttributeKey <> KEYWORD_TYPE then
        raise TGocciaSyntaxError.Create(
          Format('Unsupported import attribute "%s"', [AttributeKey]),
          AttributeKeyLine, AttributeKeyColumn, FFileName, FSourceLines,
          'GocciaScript currently supports only the "type" import attribute.');
      Result := AttributeValueToken.Lexeme;
      if not Match(gttComma) then
        Break;
    end;

    Consume(gttRightBrace, 'Expected "}" after import attributes',
      SSuggestCloseImportList);
  end;

  { `type` is a legal ImportedDefaultBinding (ECMA-262 §16.2.2), so `import
    type` is type-only only when a binding, "{" or "*" follows. One token of
    lookahead after `type` tells them apart: "," or `from` before a module
    string means `type` is the default binding. `import type from from "m"`
    stays type-only, a default binding named `from`. }
  function IsTypeDefaultBindingStart: Boolean;
  begin
    // No expression starts after `type` here, nor after the token after it:
    // a `/` there is an operator (AsksAsOperator).
    EnsureToken(FCurrent + 2, glgInputElementDiv);
    if FCurrent + 1 >= FTokens.Count then
      Exit(False);
    Result := (FTokens[FCurrent + 1].TokenType = gttComma) or
      ((FTokens[FCurrent + 1].TokenType = gttFrom) and
       (FCurrent + 2 < FTokens.Count) and
       (FTokens[FCurrent + 2].TokenType = gttString));
  end;

  function IsSourcePhaseImportStart: Boolean;
  begin
    if not CheckUnescapedIdentifierKeyword(KEYWORD_SOURCE) then
      Exit(False);
    // No expression starts after `source` here, nor after the token after
    // it: a `/` there is an operator (AsksAsOperator). After a module
    // specifier, `import "m"`, the next statement may start with one.
    EnsureToken(FCurrent + 2, glgInputElementDiv);
    Result := (FCurrent + 2 < FTokens.Count) and
      IsIdentifierBindingToken(FTokens[FCurrent + 1].TokenType) and
      (FTokens[FCurrent + 2].TokenType = gttFrom);
  end;
begin
  DuplicateBinding := '';
  FSpecifiers := nil;
  FImportAttributes := nil;
  Line := Previous.StartLine;
  Column := Previous.Column;

  if CheckUnescapedIdentifierKeyword(KEYWORD_TYPE) and
     not IsTypeDefaultBindingStart then
  begin
    Advance;
    ErasedFirstToken := FCurrent;
    SkipUntilSemicolon;
    Result := TGocciaEmptyStatement.Create(SourceSpanAtPosition(Line, Column),
      etkImport);
    RecordErasedModuleParts(TGocciaEmptyStatement(Result), ErasedFirstToken);
    Exit;
  end;

  if IsSourcePhaseImportStart then
  begin
    Advance;
    Imports := TStringStringMap.Create;
    try
      LocalName := ConsumeImportBinding('Expected local name after "import source"',
        SSuggestProvideLocalName).Lexeme;
      AddSpecifierRange(apkImportDefaultSpecifier, Previous.Span.StartOffset,
        Previous.Span.EndOffset, False, LocalName, '',
        Previous.Span.StartOffset);
      Imports.Add(LocalName, KEYWORD_DEFAULT);
      Consume(gttFrom, 'Expected "from" after source import binding',
        SSuggestAddFromAfterImport);
      ModulePath := ConsumeModuleSpecifier('Expected module path');
      AttributeType := ParseImportAttributeTypeIfPresent;
      ConsumeSemicolonOrASI('Expected ";" after import declaration',
        SSuggestAddSemicolon);
    except
      Imports.Free;
      raise;
    end;
    Result := TGocciaImportDeclaration.Create(Imports, ModulePath, SourceSpanAtPosition(Line, Column), '', icpSource, AttributeType);
    RecordModuleSpecifier(Result);
    Exit;
  end;

  if Check(gttIdentifier) and (Peek.Lexeme = KEYWORD_DEFER) and
     CheckNext(gttStar) then
  begin
    Advance;
    SpecifierStart := Peek.Span.StartOffset;
    Advance;
    Consume(gttAs, 'Expected "as" after "*" in namespace import',
      SSuggestNamespaceImportAs);
    NamespaceName := ConsumeImportBinding(
      'Expected local name after "as"',
      SSuggestProvideLocalName).Lexeme;
    AddSpecifierRange(apkImportNamespaceSpecifier, SpecifierStart,
      Previous.Span.EndOffset, False, NamespaceName, '',
      Previous.Span.StartOffset);
    Consume(gttFrom, 'Expected "from" after namespace import',
      SSuggestAddFromAfterImport);
    ModulePath := ConsumeModuleSpecifier('Expected module path');
    AttributeType := ParseImportAttributeTypeIfPresent;
    ConsumeSemicolonOrASI('Expected ";" after import declaration',
      SSuggestAddSemicolon);
    Result := TGocciaImportDeclaration.Create(TStringStringMap.Create,
      ModulePath, SourceSpanAtPosition(Line, Column), NamespaceName, icpDefer, AttributeType);
    RecordModuleSpecifier(Result);
    Exit;
  end;

  if Check(gttStar) then
  begin
    SpecifierStart := Peek.Span.StartOffset;
    Advance;
    Consume(gttAs, 'Expected "as" after "*" in namespace import',
      SSuggestNamespaceImportAs);
    NamespaceName := ConsumeImportBinding(
      'Expected local name after "as"',
      SSuggestProvideLocalName).Lexeme;
    AddSpecifierRange(apkImportNamespaceSpecifier, SpecifierStart,
      Previous.Span.EndOffset, False, NamespaceName, '',
      Previous.Span.StartOffset);
    Consume(gttFrom, 'Expected "from" after namespace import',
      SSuggestAddFromAfterImport);
    ModulePath := ConsumeModuleSpecifier('Expected module path');
    AttributeType := ParseImportAttributeTypeIfPresent;
    ConsumeSemicolonOrASI('Expected ";" after import declaration',
      SSuggestAddSemicolon);
    Result := TGocciaImportDeclaration.Create(TStringStringMap.Create,
      ModulePath, SourceSpanAtPosition(Line, Column), NamespaceName, icpEvaluation, AttributeType);
    RecordModuleSpecifier(Result);
    Exit;
  end;

  if IsIdentifierBindingToken(AskedTokenType) then
  begin
    Imports := TStringStringMap.Create;
    try
      LocalName := ConsumeImportBinding('Expected import binding',
        SSuggestProvideLocalName).Lexeme;
      AddSpecifierRange(apkImportDefaultSpecifier, Previous.Span.StartOffset,
        Previous.Span.EndOffset, False, LocalName, '',
        Previous.Span.StartOffset);
      Imports.Add(LocalName, KEYWORD_DEFAULT);

      if Match(gttComma) then
      begin
        if Check(gttStar) then
        begin
          SpecifierStart := Peek.Span.StartOffset;
          Advance;
          Consume(gttAs, 'Expected "as" after "*" in namespace import',
            SSuggestNamespaceImportAs);
          NamespaceName := ConsumeImportBinding(
            'Expected local name after "as"',
            SSuggestProvideLocalName).Lexeme;
          AddSpecifierRange(apkImportNamespaceSpecifier, SpecifierStart,
            Previous.Span.EndOffset, False, NamespaceName, '',
            Previous.Span.StartOffset);
          Consume(gttFrom, 'Expected "from" after namespace import',
            SSuggestAddFromAfterImport);
          ModulePath := ConsumeModuleSpecifier('Expected module path');
          AttributeType := ParseImportAttributeTypeIfPresent;
          ConsumeSemicolonOrASI('Expected ";" after import declaration',
            SSuggestAddSemicolon);
          Result := TGocciaImportDeclaration.Create(Imports, ModulePath, SourceSpanAtPosition(Line, Column), NamespaceName, icpEvaluation, AttributeType);
          RecordModuleSpecifier(Result);
          Exit;
        end;

        Consume(gttLeftBrace, 'Expected "{" after "," in import declaration',
          SSuggestOpenBraceImportList);
        while not Check(gttRightBrace) and not IsAtEnd do
        begin
          // no expression starts in a list of specifiers (AsksAsOperator)
          EnsureToken(FCurrent, glgInputElementDiv);
          SpecifierStart := Peek.Span.StartOffset;
          IsTypeOnlyBinding := IsTypeOnlySpecifierModifier;
          if IsTypeOnlyBinding then
            Advance;

          ImportedNameToken := ConsumeModuleExportName('Expected import name',
            SSuggestProvideImportName);
          ImportedName := ImportedNameToken.Lexeme;

          if Match(gttAs) then
          begin
            // a name follows `as` (AsksAsOperator)
            EnsureToken(FCurrent, glgInputElementDiv);
            if IsErasedEvalOrArgumentsSpecifier(IsTypeOnlyBinding, Peek) then
              LocalName := Advance.Lexeme
            else
              LocalName := ConsumeImportBinding('Expected local name after "as"',
                SSuggestProvideLocalName).Lexeme;
          end
          else if ImportedNameToken.TokenType = gttString then
            raise TGocciaSyntaxError.Create(
              'String-literal import names require "as" and a local identifier',
              ImportedNameToken.StartLine, ImportedNameToken.Column, FFileName,
              FSourceLines,
              SSuggestStringImportAs)
          else
          begin
            if not IsErasedEvalOrArgumentsSpecifier(IsTypeOnlyBinding, ImportedNameToken) then
              ValidateShorthandImportBinding(ImportedNameToken);
            LocalName := ImportedName;
          end;

          AddSpecifierRange(apkImportSpecifier, SpecifierStart,
            Previous.Span.EndOffset, IsTypeOnlyBinding, LocalName, '',
            Previous.Span.StartOffset);
          if not IsTypeOnlyBinding then
            AddNamedImport(LocalName, ImportedName);

          if not Match(gttComma) then
            Break;
        end;

        Consume(gttRightBrace, 'Expected "}" after imports',
          SSuggestCloseImportList);
      end;

      Consume(gttFrom, 'Expected "from" after import binding',
        SSuggestAddFromAfterImport);
      ModulePath := ConsumeModuleSpecifier('Expected module path');
      AttributeType := ParseImportAttributeTypeIfPresent;
      ConsumeSemicolonOrASI('Expected ";" after import declaration',
        SSuggestAddSemicolon);
    except
      Imports.Free;
      raise;
    end;
    Result := TGocciaImportDeclaration.Create(Imports, ModulePath, SourceSpanAtPosition(Line, Column),
      '', icpEvaluation, AttributeType);
    RecordModuleSpecifier(Result);
    TGocciaImportDeclaration(Result).DuplicateBinding := DuplicateBinding;
    Exit;
  end;

  if Check(gttString) then
  begin
    Imports := TStringStringMap.Create;
    try
      ModulePath := AdvanceStringLiteral.Lexeme;
      FModuleSpecifierStart := Previous.Span.StartOffset;
      FModuleSpecifierEnd := Previous.Span.EndOffset;
      AttributeType := ParseImportAttributeTypeIfPresent;
      ConsumeSemicolonOrASI('Expected ";" after import declaration',
        SSuggestAddSemicolon);
    except
      Imports.Free;
      raise;
    end;
    Result := TGocciaImportDeclaration.Create(Imports, ModulePath, SourceSpanAtPosition(Line, Column), '', icpEvaluation, AttributeType);
    RecordModuleSpecifier(Result);
    Exit;
  end;

  Consume(gttLeftBrace, 'Expected "{" after "import"',
    SSuggestOpenBraceImportList);

  Imports := TStringStringMap.Create;
  try
    while not Check(gttRightBrace) and not IsAtEnd do
    begin
      // no expression starts in a list of specifiers (AsksAsOperator)
      EnsureToken(FCurrent, glgInputElementDiv);
      SpecifierStart := Peek.Span.StartOffset;
      IsTypeOnlyBinding := IsTypeOnlySpecifierModifier;
      if IsTypeOnlyBinding then
        Advance;

      ImportedNameToken := ConsumeModuleExportName('Expected import name',
        SSuggestProvideImportName);
      ImportedName := ImportedNameToken.Lexeme;

      if Match(gttAs) then
      begin
        // a name follows `as` (AsksAsOperator)
        EnsureToken(FCurrent, glgInputElementDiv);
        if IsErasedEvalOrArgumentsSpecifier(IsTypeOnlyBinding, Peek) then
          LocalName := Advance.Lexeme
        else
          LocalName := ConsumeImportBinding('Expected local name after "as"',
            SSuggestProvideLocalName).Lexeme;
      end
      else if ImportedNameToken.TokenType = gttString then
        raise TGocciaSyntaxError.Create(
          'String-literal import names require "as" and a local identifier',
          ImportedNameToken.StartLine, ImportedNameToken.Column, FFileName,
          FSourceLines,
          SSuggestStringImportAs)
      else
      begin
        if not IsErasedEvalOrArgumentsSpecifier(IsTypeOnlyBinding, ImportedNameToken) then
          ValidateShorthandImportBinding(ImportedNameToken);
        LocalName := ImportedName;
      end;

      AddSpecifierRange(apkImportSpecifier, SpecifierStart,
        Previous.Span.EndOffset, IsTypeOnlyBinding, LocalName, '',
        Previous.Span.StartOffset);
      if not IsTypeOnlyBinding then
        AddNamedImport(LocalName, ImportedName);

      if not Match(gttComma) then
        Break;
    end;

    Consume(gttRightBrace, 'Expected "}" after imports',
      SSuggestCloseImportList);
    Consume(gttFrom, 'Expected "from" after imports',
      SSuggestAddFromAfterImportList);
    ModulePath := ConsumeModuleSpecifier('Expected module path');
    AttributeType := ParseImportAttributeTypeIfPresent;
    ConsumeSemicolonOrASI('Expected ";" after import declaration',
      SSuggestAddSemicolon);

    Result := TGocciaImportDeclaration.Create(Imports, ModulePath, SourceSpanAtPosition(Line, Column),
      '', icpEvaluation, AttributeType);
    RecordModuleSpecifier(Result);
  except
    Imports.Free;
    raise;
  end;
  TGocciaImportDeclaration(Result).DuplicateBinding := DuplicateBinding;
end;

{ ALeadingDecorators are the decorators before `export` (ALeadingStart is the
  first of them), or nil. }
function TGocciaParser.ExportDeclaration(
  const ALeadingDecorators: TGocciaDecoratorList;
  const ALeadingStart: TGocciaToken): TGocciaStatement;
var
  AbstractStart: TGocciaToken;
  DecoratorStart: TGocciaToken;
  ErasedFirstToken: Integer;
  ExportsTable: TStringStringMap;
  LocalName, ExportedName, ModulePath, NamespaceName, AttributeType: string;
  Line, Column: Integer;
  InnerDecl: TGocciaStatement;
  VarDecl: TGocciaVariableDeclaration;
  DestructuringDecl: TGocciaDestructuringDeclaration;
  FunctionDecl: TGocciaFunctionDeclaration;
  ClassDecl: TGocciaClassDeclaration;
  DefaultValue: TGocciaExpression;
  DefaultLocalName: string;
  DirectDefaultDeclaration: Boolean;
  LocalNames: array of string;
  ExportedNames: array of string;
  LocalNameTokenTypes: array of TGocciaTokenType;
  LocalNameLines: array of Integer;
  LocalNameColumns: array of Integer;
  SpecifierCount: Integer;
  NameToken: TGocciaToken;
  IsReExport: Boolean;
  IsTypeOnlyBinding: Boolean;
  IsTypeOnlyExport: Boolean;
  ErasedListStart: Integer;
  SpecifierStart: Integer;
  NamespaceNameOffset: Integer;
  AsyncLine, AsyncColumn: Integer;
  I: Integer;

  // What a type-only export leaves, `export type { A }` or `export type *
  // from "m"`: a statement that binds and loads nothing. Its ranges are read
  // back from its tokens, as an erased `import type`'s are; what reading it
  // as a value export recorded for a declaration goes unused.
  function ErasedTypeOnlyExport(
    const AKind: TGocciaErasedTypeKind): TGocciaStatement;
  begin
    Result := TGocciaEmptyStatement.Create(SourceSpanAtPosition(Line, Column),
      AKind);
    RecordErasedModuleParts(TGocciaEmptyStatement(Result), ErasedListStart);
  end;

  // What an exported interface leaves, at its `interface` with its name after
  // it: `export interface I {}`, and `export default interface I {}`, which
  // exports no value either, so the module gets no default export from it.
  function ErasedInterfaceExport: TGocciaStatement;
  var
    InterfaceStart: Integer;
  begin
    InterfaceStart := FCurrent;
    Advance;
    SkipInterfaceDeclaration;
    Result := TGocciaEmptyStatement.Create(SourceSpanAtPosition(Line, Column),
      etkExportInterface);
    TGocciaEmptyStatement(Result).SetTypeRanges(TypeRangesBetween(tsInterface,
      InterfaceStart, FCurrent));
  end;

  function HasFromClauseAfterNamedExports: Boolean;
  var
    ScanIndex, Line, Column: Integer;
  begin
    // No expression starts in the list, so its tokens are scanned as
    // operators (AsksAsOperator). The token after its `}` is asked for by
    // name too: a `/` there is given back unscanned, so that under ASI it can
    // start the next statement, and on the same line it is refused where it
    // stands.
    ScanIndex := FCurrent;
    EnsureToken(ScanIndex, glgInputElementDiv);
    while (ScanIndex < FTokens.Count) and
      (FTokens[ScanIndex].TokenType <> gttRightBrace) do
    begin
      Inc(ScanIndex);
      EnsureToken(ScanIndex, glgInputElementDiv);
    end;
    if (ScanIndex < FTokens.Count) and AsksAsOperator(ScanIndex + 1) then
      Exit(ScanAsOperator(ScanIndex + 1, Line, Column) = gttFrom);
    EnsureToken(ScanIndex + 1, glgInputElementRegExp);
    Result := (ScanIndex + 1 < FTokens.Count) and
      (FTokens[ScanIndex + 1].TokenType = gttFrom);
  end;

  // The attributes after a re-export's module path. ATypeOnly marks those of
  // a type-only export, which loads nothing: they are read for their shape
  // alone, so a key the loader does not read is not refused, and neither is
  // a key written twice. TypeScript writes
  // `with { "resolution-mode": "import" }` there, and on the module path's
  // line it still reads `assert`, the word `with` replaced, before the same
  // braces. After `assert` a `/` divides, so the token after it is scanned
  // under the division goal, where it cannot raise an unterminated-regex
  // error.
  function ParseReExportAttributeTypeIfPresent(
    const ATypeOnly: Boolean): string;
  var
    AttributeKey: string;
    AttributeKeyColumn: Integer;
    AttributeKeyLine: Integer;
    AttributeKeyToken: TGocciaToken;
    AttributeValueToken: TGocciaToken;
    SeenTypeAttribute: Boolean;
  begin
    Result := '';
    SeenTypeAttribute := False;
    if ATypeOnly and CheckUnescapedIdentifierKeyword(KEYWORD_ASSERT) and
       not HasLineTerminatorBeforePeek and
       CheckNextWithLexicalGoal(gttLeftBrace, glgInputElementDiv) then
      Advance
    else if not Match(gttWith) then
      Exit;

    Consume(gttLeftBrace, 'Expected "{" after import attributes "with"',
      SSuggestOpenBraceImportList);
    while not Check(gttRightBrace) and not IsAtEnd do
    begin
      AttributeKey := ConsumeLiteralPropertyName('Expected import attribute key',
        'Use an identifier or string key in the import attribute bag');
      AttributeKeyToken := Previous;
      AttributeKeyLine := Previous.StartLine;
      AttributeKeyColumn := Previous.Column;
      Consume(gttColon, 'Expected ":" after import attribute key',
        'Add ":" between the attribute key and value');
      AttributeValueToken := ConsumeStringLiteral(
        'Expected string import attribute value',
        'Import attribute values must be string literals');
      RecordImportAttribute(AttributeKeyToken, AttributeValueToken);
      // ES2026 §16.2.2 AttributeKey: an IdentifierName or a string. A
      // type-only export's key of that shape is held neither to what the
      // loader reads nor to being written once (ES2026 §16.2.2.1): both
      // rules are about the attributes of a module request, and a type-only
      // export requests no module. So `with { type: "json", type: "json" }`
      // is accepted there, as TypeScript's parser accepts it; its checker
      // reports every type-only export whose attributes are not one
      // `resolution-mode` key. Any other key is refused as a value export's
      // is.
      if not (ATypeOnly and ((AttributeKeyToken.TokenType = gttString) or
         IsIdentifierNameToken(AttributeKeyToken.TokenType))) then
      begin
        // ES2026 §16.2.2.1: WithClauseToAttributes may not list a key twice
        if (AttributeKey = KEYWORD_TYPE) and SeenTypeAttribute then
          raise TGocciaSyntaxError.Create(
            Format('Duplicate import attribute "%s"', [AttributeKey]),
            AttributeKeyLine, AttributeKeyColumn, FFileName, FSourceLines);
        SeenTypeAttribute := SeenTypeAttribute or (AttributeKey = KEYWORD_TYPE);
        if AttributeKey <> KEYWORD_TYPE then
          raise TGocciaSyntaxError.Create(
            Format('Unsupported import attribute "%s"', [AttributeKey]),
            AttributeKeyLine, AttributeKeyColumn, FFileName, FSourceLines,
            'GocciaScript currently supports only the "type" import attribute.');
        Result := AttributeValueToken.Lexeme;
      end;
      if not Match(gttComma) then
        Break;
    end;
    Consume(gttRightBrace, 'Expected "}" after import attributes',
      SSuggestCloseImportList);
  end;
begin
  FSpecifiers := nil;
  FImportAttributes := nil;
  Line := Previous.StartLine;
  Column := Previous.Column;

  // proposal-decorators ExportDeclaration early errors: decorators before
  // `export` decorate the class after it, and a class cannot have decorators
  // both before and after `export` (or `export default`).
  if Assigned(ALeadingStart) then
  begin
    Line := ALeadingStart.StartLine;
    Column := ALeadingStart.Column;
    if Match(gttDefault) then
    begin
      if Check(gttAt) then
        RaiseDecoratorsBothSidesOfExport;
      MatchAbstractClassModifier;
      Consume(gttClass, 'Decorators before "export default" can only be applied to a class declaration',
        SSuggestDecoratorsOnlyClasses);
      DefaultValue := ClassExpression(ALeadingStart);
      TGocciaClassExpression(DefaultValue).ClassDefinition.FDecorators :=
        ALeadingDecorators;
      DefaultLocalName :=
        TGocciaClassExpression(DefaultValue).ClassDefinition.Name;
      if DefaultLocalName = '' then
        DefaultLocalName := GOCCIA_DEFAULT_EXPORT_BINDING;
      Result := TGocciaExportDefaultDeclaration.Create(DefaultValue,
        DefaultLocalName, True, SourceSpanAtPosition(Line, Column));
      Exit;
    end;
    if Check(gttAt) then
      RaiseDecoratorsBothSidesOfExport;
    ClassDecl := TGocciaClassDeclaration(
      DecoratedClassDeclaration(ALeadingDecorators, ALeadingStart));
    Result := TGocciaExportClassDeclaration.Create(ClassDecl,
      SourceSpanAtPosition(Line, Column));
    Exit;
  end;

  // `export type T = ...` is an alias where IsTypeDeclaration finds its name.
  // `export type;` has none, and under ASI neither has `export type` with a
  // name on the next line. A specifier list or a wildcard after `export type`
  // is read further down, with the value forms.
  if CheckUnescapedIdentifierKeyword(KEYWORD_TYPE) and
     IsTypeDeclaration(DECLARED_NAME_TOKENS, DECLARED_NAME_TOKENS, []) then
  begin
    Advance;
    ErasedListStart := FCurrent;
    SkipTypeAliasDeclaration;
    Result := TGocciaEmptyStatement.Create(SourceSpanAtPosition(Line, Column),
      etkExportTypeAlias);
    TGocciaEmptyStatement(Result).SetTypeRanges(TypeRangesBetween(
      tsTypeAlias, ErasedListStart - 1, FCurrent));
    Exit;
  end;

  if CheckUnescapedIdentifierKeyword(KEYWORD_INTERFACE) and
     IsTypeDeclaration(DECLARED_NAME_TOKENS, DECLARED_NAME_TOKENS,
       AFTER_INTERFACE_NAME_TOKENS) then
    Exit(ErasedInterfaceExport);

  if IsAmbientDeclarationStart then
  begin
    ErasedFirstToken := FCurrent;
    SkipAmbientDeclaration;
    Result := TGocciaEmptyStatement.Create(SourceSpanAtPosition(Line, Column),
      etkExportAmbient);
    RecordAmbientModuleName(TGocciaEmptyStatement(Result), ErasedFirstToken);
    Exit;
  end;

  if Check(gttDefault) then
  begin
    Advance;
    // TypeScript's `export default interface I {}` declares a type, as
    // `export interface I {}` does, and is read and erased as that is.
    if CheckUnescapedIdentifierKeyword(KEYWORD_INTERFACE) and
       IsTypeDeclaration(DECLARED_NAME_TOKENS, DECLARED_NAME_TOKENS,
         AFTER_INTERFACE_NAME_TOKENS, True) then
      Exit(ErasedInterfaceExport);
    MatchAbstractClassModifier;
    // `@` is in the lookahead exclusion of `export default
    // AssignmentExpression` (proposal-decorators): a decorated class after
    // `export default` is a ClassDeclaration.
    DirectDefaultDeclaration := Check(gttClass) or Check(gttAt) or
      Check(gttFunction);
    if not DirectDefaultDeclaration and
       CheckUnescapedIdentifierKeyword(KEYWORD_ASYNC) then
    begin
      EnsureToken(FCurrent + 1, glgInputElementDiv);
      DirectDefaultDeclaration := (FCurrent + 1 < FTokens.Count) and
        (FTokens[FCurrent + 1].TokenType = gttFunction) and
        not HasLineTerminatorBetween(Peek, FTokens[FCurrent + 1]);
    end;
    // ES2026 16.2.3: a HoistableDeclaration or ClassDeclaration ends with its
    // body (`export default function () {}()` does not call it), and any
    // other form is an AssignmentExpression, not a comma expression
    FDefaultAbstractClassAllowed := Check(gttAt);
    try
      if DirectDefaultDeclaration then
        DefaultValue := Primary
      else
        DefaultValue := AssignmentAllowIn;
    finally
      FDefaultAbstractClassAllowed := False;
    end;
    DefaultLocalName := GOCCIA_DEFAULT_EXPORT_BINDING;
    if DirectDefaultDeclaration then
    begin
      if (DefaultValue is TGocciaClassExpression) and
         (TGocciaClassExpression(DefaultValue).ClassDefinition.Name <> '') then
        DefaultLocalName :=
          TGocciaClassExpression(DefaultValue).ClassDefinition.Name
      else if (DefaultValue is TGocciaFunctionExpression) and
              (TGocciaFunctionExpression(DefaultValue).Name <> '') then
        DefaultLocalName := TGocciaFunctionExpression(DefaultValue).Name;
    end;
    if not DirectDefaultDeclaration then
      ConsumeSemicolonOrASI('Expected ";" after default export',
        SSuggestAddSemicolon);
    Result := TGocciaExportDefaultDeclaration.Create(DefaultValue,
      DefaultLocalName, DirectDefaultDeclaration, SourceSpanAtPosition(Line, Column));
    Exit;
  end;

  if Match(gttEnum) then
  begin
    InnerDecl := EnumDeclaration;
    Result := TGocciaExportEnumDeclaration.Create(TGocciaEnumDeclaration(InnerDecl), SourceSpanAtPosition(Line, Column));
    Exit;
  end;

  // `export namespace N { ... }` (#1551): the module exports the binding N
  if StartsNamespaceStatement then
  begin
    InnerDecl := NamespaceDeclaration;
    Result := TGocciaExportNamespaceDeclaration.Create(
      TGocciaNamespaceDeclaration(InnerDecl), SourceSpanAtPosition(Line, Column));
    Exit;
  end;

  if Check(gttAt) then
  begin
    DecoratorStart := Peek;
    ClassDecl := TGocciaClassDeclaration(
      DecoratedClassDeclaration(ParseDecorators, DecoratorStart));
    Result := TGocciaExportClassDeclaration.Create(ClassDecl,
      SourceSpanAtPosition(Line, Column));
    Exit;
  end;

  AbstractStart := nil;
  if MatchAbstractClassModifier then
    AbstractStart := Previous;
  if Match(gttClass) then
  begin
    InnerDecl := ClassDeclaration(AbstractStart);
    ClassDecl := TGocciaClassDeclaration(InnerDecl);
    Result := TGocciaExportClassDeclaration.Create(ClassDecl, SourceSpanAtPosition(Line, Column));
    Exit;
  end;

  if Match(gttVar) then
  begin
    InnerDecl := VarStatement;
    if not (InnerDecl is TGocciaVariableDeclaration) then
    begin
      if InnerDecl is TGocciaEmptyStatement then
      begin
        Result := InnerDecl;
        Exit;
      end;
      if InnerDecl is TGocciaDestructuringDeclaration then
      begin
        DestructuringDecl := TGocciaDestructuringDeclaration(InnerDecl);
        Result := TGocciaExportDestructuringDeclaration.Create(
          DestructuringDecl, SourceSpanAtPosition(Line, Column));
        Exit;
      end;
      raise TGocciaSyntaxError.Create(
        'Expected variable declaration after "export var"',
        Line, Column, FFileName, FSourceLines,
        SSuggestProvideVariableName);
    end;
    VarDecl := TGocciaVariableDeclaration(InnerDecl);
    Result := TGocciaExportVariableDeclaration.Create(VarDecl, SourceSpanAtPosition(Line, Column));
    Exit;
  end;

  if Match([gttConst, gttLet]) then
  begin
    InnerDecl := DeclarationStatement;
    if not (InnerDecl is TGocciaVariableDeclaration) then
    begin
      if InnerDecl is TGocciaDestructuringDeclaration then
      begin
        DestructuringDecl := TGocciaDestructuringDeclaration(InnerDecl);
        Result := TGocciaExportDestructuringDeclaration.Create(
          DestructuringDecl, SourceSpanAtPosition(Line, Column));
        Exit;
      end;
      raise TGocciaSyntaxError.Create(
        'Expected lexical declaration after export',
        Line, Column, FFileName, FSourceLines,
        SSuggestProvideVariableName);
    end;
    VarDecl := TGocciaVariableDeclaration(InnerDecl);
    Result := TGocciaExportVariableDeclaration.Create(VarDecl, SourceSpanAtPosition(Line, Column));
    Exit;
  end;

  // export async function name() { ... }
  if CheckUnescapedIdentifierKeyword(KEYWORD_ASYNC) then
    EnsureToken(FCurrent + 1, glgInputElementDiv);
  if CheckUnescapedIdentifierKeyword(KEYWORD_ASYNC) and
     (FCurrent + 1 < FTokens.Count) and
     (FTokens[FCurrent + 1].TokenType = gttFunction) then
  begin
    Advance; // consume 'async'
    AsyncLine := Previous.StartLine;
    AsyncColumn := Previous.Column;
    case TryConsumeAsyncFunction(AsyncLine, AsyncColumn) of
      afcNotMatched:
      begin
        // async and function on different lines — back up and fall through
        FCurrent := FCurrent - 1;
      end;
      afcDisabled:
      begin
        Result := TGocciaEmptyStatement.Create(SourceSpanAtPosition(Line, Column));
        Exit;
      end;
      afcReady:
      begin
        InnerDecl := FunctionStatement(True,
          CheckWithLexicalGoal(gttStar, glgInputElementDiv), AsyncLine,
          AsyncColumn);
        if InnerDecl is TGocciaFunctionDeclaration then
          TGocciaFunctionDeclaration(InnerDecl).FunctionExpression.IsAsync := True;
        if InnerDecl is TGocciaFunctionDeclaration then
        begin
          FunctionDecl := TGocciaFunctionDeclaration(InnerDecl);
          Result := TGocciaExportFunctionDeclaration.Create(FunctionDecl, SourceSpanAtPosition(Line, Column));
        end
        else
          Result := ExportedOverloadOr(InnerDecl, Line, Column);
        Exit;
      end;
    end;
  end;

  if Check(gttFunction) then
  begin
    if not FFunctionDeclarationsEnabled then
    begin
      AddUnsupportedFeatureWarning('''function'' declarations are not supported in GocciaScript',
        'Use arrow functions: const name = (...) => { ... }; for this binding, use method shorthand: ({ name(...) {} }).name',
        Line, Column);
      Advance;
      SkipUnsupportedFunctionSignature;
      Result := TGocciaEmptyStatement.Create(SourceSpanAtPosition(Line, Column));
      Exit;
    end;
    Advance; // consume 'function'
    InnerDecl := FunctionStatement(False,
      CheckWithLexicalGoal(gttStar, glgInputElementDiv));
    if InnerDecl is TGocciaFunctionDeclaration then
    begin
      FunctionDecl := TGocciaFunctionDeclaration(InnerDecl);
      Result := TGocciaExportFunctionDeclaration.Create(FunctionDecl, SourceSpanAtPosition(Line, Column));
    end
    else
      Result := ExportedOverloadOr(InnerDecl, Line, Column);
    Exit;
  end;

  // `export type` before a specifier list or a wildcard is a type-only
  // export, `export type { A }` or `export type * from "m"`. Its list, its
  // wildcard, its `from` clause and its end are read below as a value
  // export's are, so the list or the wildcard may start on the line after
  // `type` under ASI too, as in TypeScript, and code after the statement is
  // reported as it is after a value export. Only what comes of it differs: a
  // statement that binds and loads nothing (ErasedTypeOnlyExport).
  IsTypeOnlyExport := CheckUnescapedIdentifierKeyword(KEYWORD_TYPE) and
    (CheckNextWithLexicalGoal(gttLeftBrace, glgInputElementDiv) or
     CheckNextWithLexicalGoal(gttStar, glgInputElementDiv));
  if IsTypeOnlyExport then
  begin
    Advance;
    ErasedListStart := FCurrent;
  end;

  if Check(gttStar) then
  begin
    Advance;
    NamespaceName := '';
    NamespaceNameOffset := 0;
    if Match(gttAs) then
    begin
      NamespaceName := ConsumeModuleExportName(
        'Expected namespace export name after "as"',
        SSuggestProvideExportedName).Lexeme;
      NamespaceNameOffset := Previous.Span.StartOffset;
    end;
    Consume(gttFrom, 'Expected "from" after wildcard export',
      SSuggestAddFromAfterImportList);
    ModulePath := ConsumeModuleSpecifier('Expected module path after "from"');
    AttributeType := ParseReExportAttributeTypeIfPresent(IsTypeOnlyExport);
    ConsumeSemicolonOrASI('Expected ";" after re-export declaration',
      SSuggestAddSemicolon);
    if IsTypeOnlyExport then
      Exit(ErasedTypeOnlyExport(etkReExport));
    ExportsTable := TStringStringMap.Create;
    Result := TGocciaReExportDeclaration.Create(ExportsTable, ModulePath,
      SourceSpanAtPosition(Line, Column), True, NamespaceName, AttributeType);
    TGocciaReExportDeclaration(Result).NamespaceNameOffset :=
      NamespaceNameOffset;
    RecordModuleSpecifier(Result);
    Exit;
  end;

  Consume(gttLeftBrace, 'Expected "{", "const", "let", or "var" after "export"',
    SSuggestOpenBraceExportOrDeclaration);

  IsReExport := HasFromClauseAfterNamedExports;
  SpecifierCount := 0;

  while not Check(gttRightBrace) and not IsAtEnd do
  begin
    // no expression starts in a list of specifiers (AsksAsOperator)
    EnsureToken(FCurrent, glgInputElementDiv);
    SpecifierStart := Peek.Span.StartOffset;
    IsTypeOnlyBinding := IsTypeOnlySpecifierModifier;
    if IsTypeOnlyBinding then
      Advance;
    // Every name of a type-only export is a type, with or without a `type`
    // of its own, so none of them is a binding the module exports.
    IsTypeOnlyBinding := IsTypeOnlyBinding or IsTypeOnlyExport;

    NameToken := ConsumeModuleExportName('Expected export name',
      SSuggestProvideExportName);
    LocalName := NameToken.Lexeme;

    if Match(gttAs) then
      ExportedName := ConsumeModuleExportName(
        'Expected exported name after "as"',
        SSuggestProvideExportedName).Lexeme
    else
      ExportedName := LocalName;
    AddSpecifierRange(apkExportSpecifier, SpecifierStart,
      Previous.Span.EndOffset, IsTypeOnlyBinding, ExportedName, LocalName,
      SpecifierStart);

    if not IsTypeOnlyBinding then
    begin
      SetLength(LocalNames, SpecifierCount + 1);
      SetLength(ExportedNames, SpecifierCount + 1);
      SetLength(LocalNameTokenTypes, SpecifierCount + 1);
      SetLength(LocalNameLines, SpecifierCount + 1);
      SetLength(LocalNameColumns, SpecifierCount + 1);
      LocalNames[SpecifierCount] := LocalName;
      ExportedNames[SpecifierCount] := ExportedName;
      LocalNameTokenTypes[SpecifierCount] := NameToken.TokenType;
      LocalNameLines[SpecifierCount] := NameToken.StartLine;
      LocalNameColumns[SpecifierCount] := NameToken.Column;
      Inc(SpecifierCount);
    end;

    if not Match(gttComma) then
      Break;
  end;

  Consume(gttRightBrace, 'Expected "}" after exports',
    SSuggestCloseExportList);

  if not IsReExport then
    for I := 0 to SpecifierCount - 1 do
      if LocalNameTokenTypes[I] = gttString then
        raise TGocciaSyntaxError.Create(
          'String-literal local exports require an identifier before "as"',
          LocalNameLines[I], LocalNameColumns[I], FFileName, FSourceLines,
          SSuggestStringExportAs);

  ExportsTable := TStringStringMap.Create;
  try
    for I := 0 to SpecifierCount - 1 do
    begin
      // ES2026 16.2.1.1: ExportedNames of a module may not repeat
      if ExportsTable.ContainsKey(ExportedNames[I]) then
        raise TGocciaSyntaxError.Create(
          Format('Duplicate export of ''%s''', [ExportedNames[I]]),
          LocalNameLines[I], LocalNameColumns[I], FFileName, FSourceLines);
      ExportsTable.Add(ExportedNames[I], LocalNames[I]);
    end;

    if Match(gttFrom) then
    begin
      ModulePath := ConsumeModuleSpecifier('Expected module path after "from"');
      AttributeType := ParseReExportAttributeTypeIfPresent(IsTypeOnlyExport);
      ConsumeSemicolonOrASI('Expected ";" after re-export declaration',
        SSuggestAddSemicolon);
      if IsTypeOnlyExport then
        Result := ErasedTypeOnlyExport(etkReExport)
      else
      begin
        Result := TGocciaReExportDeclaration.Create(ExportsTable, ModulePath,
          SourceSpanAtPosition(Line, Column), False, '', AttributeType);
        RecordModuleSpecifier(Result);
      end;
    end
    else
    begin
      ConsumeSemicolonOrASI('Expected ";" after export declaration',
        SSuggestAddSemicolon);
      if IsTypeOnlyExport then
        Result := ErasedTypeOnlyExport(etkExport)
      else
      begin
        Result := TGocciaExportDeclaration.Create(ExportsTable, SourceSpanAtPosition(Line, Column));
        RecordSpecifierRanges(Result);
      end;
    end;
  except
    ExportsTable.Free;
    raise;
  end;
  // The erased statement of a type-only export takes no table: it has no
  // names to export.
  if IsTypeOnlyExport then
    ExportsTable.Free;
end;

{ Gives the members added since the marks the range from AStart to the last
  token consumed, and moves the marks past them. A member is closed when the
  next one begins, because a member ends in more ways than it begins. }
procedure CloseClassMemberRanges(var AElements: TGocciaClassElementArray;
  var AFieldOrder: TGocciaFieldOrderEntryArray;
  var AElementMark, AFieldMark: Integer;
  const AStart, AEnd: Integer; const AKey: TGocciaASTPartRange;
  const AFieldTypeRanges: TGocciaTypeRangeArray);
var
  I: Integer;
begin
  if AStart >= 0 then
  begin
    for I := AElementMark to High(AElements) do
    begin
      AElements[I].StartOffset := AStart;
      AElements[I].EndOffset := AEnd;
      AElements[I].Key := AKey;
      AElements[I].TypeRanges := AFieldTypeRanges;
    end;
    for I := AFieldMark to High(AFieldOrder) do
    begin
      AFieldOrder[I].StartOffset := AStart;
      AFieldOrder[I].EndOffset := AEnd;
      AFieldOrder[I].Key := AKey;
      AFieldOrder[I].TypeRanges := AFieldTypeRanges;
    end;
  end;
  AElementMark := Length(AElements);
  AFieldMark := Length(AFieldOrder);
end;

// Reads a class's `implements` clause after the `implements` keyword: one or
// more type references (an identifier or qualified name, with optional type
// arguments) separated by commas, followed by the class body's `{`. Type
// arguments are read by the shared CollectGenericParameters scanner and
// validated by ValidateTypeSyntaxTokens so every type form accepted elsewhere
// in type syntax (including computed keys and defaults containing `/` or
// `for (;;)`) is read identically. Raises a SyntaxError at the first token
// that does not fit so code after `implements` is never silently erased.
// SkipHeritageNameList reads an interface's `extends` list and an ambient
// class's `implements` list with the same grammar and messages worded alike
// ("extended interface" for "implemented interface"), but steps over their
// type arguments unchecked and takes the names an ambient declaration takes.
// See the comment at SkipInterfaceDeclaration before changing the grammar of
// one of them.
function TGocciaParser.CollectImplementsClause: string;
var
  Buffer: TStringBuffer;
  Token: TGocciaToken;
  AfterComma: Boolean;
  TypeReferenceStart, TypeArgumentsStart: Integer;
  TypeArgumentsText: string;

  // Rejects empty type argument lists (`I<>`, `I<Array<>>`, TypeScript TS1099)
  // and a trailing comma at the end of the clause's own type argument list
  // (`I<string,>`, TypeScript TS1009) over the already-scanned token slice.
  procedure CheckImplementsTypeArguments(const AStartIndex, AEndIndex: Integer);
  var
    I: Integer;
  begin
    for I := AStartIndex to AEndIndex - 2 do
      if (FTokens[I].TokenType = gttLess) and
         (FTokens[I + 1].TokenType in [gttGreater, gttRightShift,
           gttUnsignedRightShift]) then
        raise TGocciaSyntaxError.Create('Type argument list cannot be empty',
          FTokens[I + 1].StartLine, FTokens[I + 1].Column, FFileName, FSourceLines,
          SSuggestImplementsTypeArgument);

    if (AEndIndex - AStartIndex >= 3) and
       (FTokens[AEndIndex - 2].TokenType = gttComma) and
       (FTokens[AEndIndex - 1].TokenType = gttGreater) then
      raise TGocciaSyntaxError.Create('Expected a type after ","',
        FTokens[AEndIndex - 1].StartLine, FTokens[AEndIndex - 1].Column,
        FFileName, FSourceLines, SSuggestImplementsTypeArgument);
  end;

  procedure ValidateImplementsTypeName(const AToken: TGocciaToken);
  begin
    // ES2026 §11.2.2 Strict Mode Code: class definitions are always strict mode,
    // so `debugger`, escaped reserved words, and strict-mode future reserved
    // words are rejected here (TypeScript TS1213; `implements` itself is
    // TS1097/TS1175), as are `yield` and `let` (ES2026 §13.1.1 Static Semantics:
    // Early Errors).
    ValidateReservedIdentifierName(AToken, True);
    if (AToken.Lexeme = KEYWORD_YIELD) or (AToken.Lexeme = KEYWORD_LET) then
      RaiseReservedWordError(AToken,
        'Strict mode code must not use reserved word ''',
        ''' as an identifier');

    // `implements` is TypeScript syntax (ECMA-262 ClassHeritage has no
    // `implements` clause). TypeScript's parser rejects `await` as the
    // implemented interface's name wherever its await context is active: inside
    // an async function, method, or arrow (including its parameter list;
    // ES2026 §15.8 / §15.9), inside a class static block (ES2026 §15.7
    // ClassStaticBlockStatementList sets `[+Await]`), and at the top level of a
    // module (ES2026 §16.2 Module). TypeScript clears its await context inside
    // non-async functions, methods, plain arrow parameter lists and bodies
    // (unlike ES2026 §15.3 ArrowParameters, which inherits `[?Await]` for
    // JavaScript `await`), and class field initializers (TypeScript and engine
    // behaviour; ES2026 §15.7 FieldDefinition inherits `[?Await]` — see
    // ParseClassFieldInitializer). In those non-await contexts `await` is
    // accepted as an erased interface name even in module code (unlike an
    // ES2026 §13.1.1 Module IdentifierReference).
    if AToken.Lexeme = KEYWORD_AWAIT then
    begin
      if (FPlainArrowParamFunctionDepth <> FFunctionDepth) and
         ((FInAsyncFunction > 0) or
          ((not FInClassFieldInitializer) and
           (FStaticBlockFunctionDepth = FFunctionDepth))) then
        RaiseReservedWordError(AToken, 'Unexpected reserved word ''', '''')
      else if (not FInClassFieldInitializer) and (FFunctionDepth = 0) then
        ValidateAwaitIdentifier(AToken);
    end;
  end;

begin
  Buffer := TStringBuffer.Create;
  AfterComma := False;

  while True do
  begin
    Token := PeekWithLexicalGoal(glgInputElementDiv);
    if not (IsIdentifierBindingToken(Token.TokenType) or
            (Token.TokenType = gttLet)) then
    begin
      if AfterComma then
        raise TGocciaSyntaxError.Create('Expected interface name after ","',
          Token.StartLine, Token.Column, FFileName, FSourceLines,
          SSuggestProvideImplementsName)
      else
        raise TGocciaSyntaxError.Create(
          'Expected interface name after "implements"',
          Token.StartLine, Token.Column, FFileName, FSourceLines,
          SSuggestProvideImplementsName);
    end;

    TypeReferenceStart := FCurrent;
    Token := Advance;
    ValidateImplementsTypeName(Token);
    if Buffer.Length > 0 then
      Buffer.AppendChar(' ');
    Buffer.Append(Token.Lexeme);

    while PeekWithLexicalGoal(glgInputElementDiv).TokenType = gttDot do
    begin
      Buffer.Append(' . ');
      Advance;
      Token := PeekWithLexicalGoal(glgInputElementDiv);
      if not IsIdentifierNameToken(Token.TokenType) then
        raise TGocciaSyntaxError.Create('Expected interface name after "."',
          Token.StartLine, Token.Column, FFileName, FSourceLines,
          SSuggestQualifiedTypeNameIdentifier);
      Buffer.Append(Advance.Lexeme);
    end;

    if PeekWithLexicalGoal(glgInputElementDiv).TokenType = gttLess then
    begin
      TypeArgumentsStart := FCurrent;
      TypeArgumentsText := CollectGenericParameters(True);
      ValidateTypeSyntaxTokens(TypeReferenceStart, FCurrent);
      CheckImplementsTypeArguments(TypeArgumentsStart, FCurrent);
      CheckTypeGrammar(TypeReferenceStart, FCurrent, tgcHeritage);
      Buffer.AppendChar(' ');
      Buffer.Append(TypeArgumentsText);
    end;

    Token := PeekWithLexicalGoal(glgInputElementDiv);
    if Token.TokenType = gttComma then
    begin
      Buffer.Append(' ,');
      Advance;
      AfterComma := True;
      Continue;
    end;

    if Token.TokenType <> gttLeftBrace then
    begin
      if Token.TokenType = gttExtends then
        raise TGocciaSyntaxError.Create(
          'Expected "," or "{" after implemented interface',
          Token.StartLine, Token.Column, FFileName, FSourceLines,
          SSuggestExtendsBeforeImplements)
      else
        raise TGocciaSyntaxError.Create(
          'Expected "," or "{" after implemented interface',
          Token.StartLine, Token.Column, FFileName, FSourceLines,
          SSuggestOpenBraceClassBody);
    end;

    Break;
  end;

  Result := Buffer.ToString;
end;

// ParseClassBody: a method's body allows super.x
// A class body takes the `in` operator wherever it holds an expression, also
// in a class in a for head, whose own expressions take none outside brackets
// (ES2026 §15.7: ClassElementName and ClassStaticBlockStatementList are
// [+In]).
function TGocciaParser.ParseClassBody(const AClassName: string): TGocciaClassDefinition;
var
  SavedSuperPropertyAllowed: Boolean;
  SavedAllowInExpression: Boolean;
begin
  SavedSuperPropertyAllowed := FSuperPropertyAllowed;
  SavedAllowInExpression := FAllowInExpression;
  FSuperPropertyAllowed := True;
  FAllowInExpression := True;
  try
    Result := ParseClassBodyImpl(AClassName);
  finally
    FSuperPropertyAllowed := SavedSuperPropertyAllowed;
    FAllowInExpression := SavedAllowInExpression;
  end;
end;

function TGocciaParser.ParseClassBodyImpl(const AClassName: string): TGocciaClassDefinition;
var
  MemberRangeStart, ElementMark, FieldMark: Integer;
  MemberKey: TGocciaASTPartRange;
  SuperClass: string;
  SuperClassExpression: TGocciaExpression;
  Methods: TGocciaClassMethodMap;
  StaticMethods: TGocciaClassMethodMap;
  Getters: TGocciaGetterExpressionMap;
  Setters: TGocciaSetterExpressionMap;
  StaticProperties: TGocciaExpressionMap;
  InstanceProperties: TGocciaExpressionMap;
  PrivateInstanceProperties: TGocciaExpressionMap;
  PrivateStaticProperties: TGocciaExpressionMap;
  PrivateMethods: TGocciaClassMethodMap;
  MemberName: string;
  Method: TGocciaClassMethod;
  Getter: TGocciaGetterExpression;
  Setter: TGocciaSetterExpression;
  PropertyValue: TGocciaExpression;
  IsStatic: Boolean;
  IsPrivate: Boolean;
  IsGetter: Boolean;
  IsSetter: Boolean;
  IsComputed: Boolean;
  ComputedKeyExpression: TGocciaExpression;
  StaticGetters: TGocciaGetterExpressionMap;
  StaticSetters: TGocciaSetterExpressionMap;
  ComputedStaticGetters: TGocciaComputedGetterEntryArray;
  ComputedStaticSetters: TGocciaComputedSetterEntryArray;
  ComputedInstanceGetters: TGocciaComputedGetterEntryArray;
  ComputedInstanceSetters: TGocciaComputedSetterEntryArray;
  ClassGenericParams, ClassImplementsClause, FieldType: string;
  ClassTypeRanges, FieldTypeRanges: TGocciaTypeRangeArray;
  TypeStart: Integer;
  LastAssertion: TGocciaTypeAssertion;
  InstancePropertyTypes: TStringStringMap;
  MemberDecorators: TGocciaDecoratorList;
  Elements: TGocciaClassElementArray;
  FieldOrder: TGocciaFieldOrderEntryArray;
  IsAbstract, IsAccessor, IsDeclare: Boolean;
  IsAsync: Boolean;
  IsGenerator: Boolean;
  HasDefiniteAssignment, HasFieldType: Boolean;
  MemberStartLine, MemberStartColumn: Integer;
  DecoratorLine, DecoratorColumn, DeclareLine, DeclareColumn: Integer;
  ComputedLine, ComputedColumn, DefiniteLine, DefiniteColumn: Integer;
  KeyLine, KeyColumn: Integer;
  MemberSourceLine, MemberSourceColumn: Integer;
  TypePair: TStringStringMap.TKeyValuePair;
  SavedStrictModeActive: Boolean;
  SavedStrictModeSourceActive: Boolean;
  BodyParsed: Boolean;

  // Whether the token after the current word can only follow a class
  // member's name, making the word itself the member's name rather than a
  // modifier: `=` and `;` (ES2026 §15.7), `(` (ES2026 §15.4 MethodDefinition),
  // `}` (semicolon always inserted before it, ES2026 §12.10.1), and `<`, `:`,
  // `?`, `!` (TypeScript type parameters, annotations, optional members and
  // definite assignment assertions).
  function NextTokenFollowsClassMemberName: Boolean;
  begin
    EnsureToken(FCurrent, glgInputElementDiv);
    EnsureToken(FCurrent + 1, glgInputElementDiv);
    if FCurrent + 1 >= FTokens.Count then
      Exit(False);
    Result := FTokens[FCurrent + 1].TokenType in [
      gttLeftParen, gttLess, gttAssign, gttSemicolon,
      gttColon, gttQuestion, gttNot, gttRightBrace
    ];
  end;

  function LineBreakAfterCurrent: Boolean;
  begin
    EnsureToken(FCurrent, glgInputElementDiv);
    EnsureToken(FCurrent + 1, glgInputElementDiv);
    Result := (FCurrent + 1 < FTokens.Count) and
      HasLineTerminatorBetween(Peek, FTokens[FCurrent + 1]);
  end;

  // Whether the current word, one that can be a modifier, is one here rather
  // than the member's own name. TypeScript 5.9.3 reads a modifier only where
  // the rest of a member can follow it (parseModifiers,
  // nextTokenCanFollowModifier), and the ECMAScript grammar reads `static`,
  // `async`, `accessor`, `get` and `set` the same way:
  // - before a token that can only follow a name, the word is the name;
  // - a word restricted to its line (`async` and `accessor`, ES2026 §15.8 and
  //   TC39 Decorators §15.7, and TypeScript's erased modifiers, which
  //   TypeScript reads only on the line of what follows) is the name before a
  //   line break: ASI may end the member there, and without ASI a line break
  //   ends no member, so that is a missing semicolon;
  // - `static`, `get` and `set` reach across a line break, but under ASI they
  //   are the name before a decorator on the next line: a decorator comes
  //   before an element's modifiers, never after them (TC39 Decorators §15.7
  //   ClassElement : DecoratorList(opt) `static` ...), so it starts the next
  //   member.
  function CurrentWordIsModifier(const ARestrictedToItsLine: Boolean): Boolean;
  begin
    if NextTokenFollowsClassMemberName then
      Exit(False);
    if not LineBreakAfterCurrent then
      Exit(True);
    if ARestrictedToItsLine then
      Exit(False);
    Result := not (FAutomaticSemicolonInsertion and
      (FTokens[FCurrent + 1].TokenType = gttAt));
  end;

  function IsStaticModifierStart: Boolean;
  begin
    Result := Check(gttStatic) and CurrentWordIsModifier(False);
  end;

  // TypeScript's member modifiers, erased: `public`, `protected`, `private`,
  // `readonly`, `override`, `abstract` and `declare`.
  function IsErasedModifierStart: Boolean;
  begin
    Result := Check(gttIdentifier) and not Peek.ContainsEscape and
      ((Peek.Lexeme = KEYWORD_PUBLIC) or (Peek.Lexeme = KEYWORD_PROTECTED) or
       (Peek.Lexeme = KEYWORD_PRIVATE) or (Peek.Lexeme = KEYWORD_READONLY) or
       (Peek.Lexeme = KEYWORD_OVERRIDE) or (Peek.Lexeme = KEYWORD_ABSTRACT) or
       (Peek.Lexeme = KEYWORD_DECLARE)) and
      CurrentWordIsModifier(True);
  end;

  // The name of a `declare` field is never evaluated, as TypeScript emits
  // nothing for the field: a computed name is accepted only when evaluating
  // it would do nothing either, which is what TypeScript's checker asks of
  // it (a literal or `unique symbol` type, TS1166): a literal, a template
  // with no substitution, a negated literal, or a dotted name
  // (`[Symbol.iterator]`, `[s?.k]`).
  function IsInertComputedName(const AExpression: TGocciaExpression): Boolean;
  begin
    if (AExpression is TGocciaLiteralExpression) or
       (AExpression is TGocciaTemplateLiteralExpression) or
       (AExpression is TGocciaIdentifierExpression) then
      Exit(True);
    if AExpression is TGocciaUnaryExpression then
      Exit((TGocciaUnaryExpression(AExpression).Operator = gttMinus) and
        (TGocciaUnaryExpression(AExpression).Operand is
         TGocciaLiteralExpression));
    Result := (AExpression is TGocciaMemberExpression) and
      not TGocciaMemberExpression(AExpression).Computed and
      IsInertComputedName(TGocciaMemberExpression(AExpression).ObjectExpr);
  end;
begin
  SetLength(Elements, 0);
  SetLength(FieldOrder, 0);
  if CheckWithLexicalGoal(gttLess, glgInputElementDiv) then
    ClassGenericParams := CollectGenericParameters(ClassTypeRanges)
  else
  begin
    ClassGenericParams := '';
    ClassTypeRanges := nil;
  end;
  SuperClassExpression := nil;
  SavedStrictModeActive := FStrictModeActive;
  SavedStrictModeSourceActive := FStrictModeSourceActive;
  FStrictModeActive := True;
  FStrictModeSourceActive := True;
  try
    // No expression starts after the type parameters or after the type
    // arguments of the `extends` clause, so the token there is read under the
    // Div goal: a '/' is a punctuator that the head refuses at its position
    // (#3113).
    if MatchWithLexicalGoal(gttExtends, glgInputElementDiv) then
    begin
      // `class extends class extends ...` nests through the heritage.
      EnterNesting;
      SuperClassExpression := Call;
      LeaveNesting;
      if not Assigned(SuperClassExpression) then
        raise TGocciaSyntaxError.Create('Expected superclass expression',
          Previous.StartLine, Previous.Column, FFileName, FSourceLines,
          SSuggestProvideSuperclassName);
      // `class A extends B<T>` with the `{` or `implements` on the next line
      // reads `B<T>` as a value with type arguments; the list is the clause's,
      // as on one line, and TypeScript gives both the same tree.
      if IsInstantiationExpression(SuperClassExpression) then
      begin
        LastAssertion := SuperClassExpression.TypeAssertions[
          SuperClassExpression.TypeAssertionCount - 1];
        if (LastAssertion.Kind = takInstantiation) and
           not (SuperClassExpression.HasParenRange and
                (SuperClassExpression.ParenEndOffset >
                 LastAssertion.EndOffset)) then
        begin
          AppendTypeRanges(ClassTypeRanges, LastAssertion.TypeRanges);
          SuperClassExpression.DropLastTypeAssertion;
        end;
      end;
      if SuperClassExpression is TGocciaIdentifierExpression then
        SuperClass := TGocciaIdentifierExpression(SuperClassExpression).Name
      else
        SuperClass := '';
      if CheckWithLexicalGoal(gttLess, glgInputElementDiv) then
      begin
        TypeStart := FCurrent;
        CollectGenericParameters;
        AppendTypeRanges(ClassTypeRanges, TypeRangesBetween(tsTypeArguments,
          TypeStart, FCurrent));
      end;
    end
    else
      SuperClass := '';

    ClassImplementsClause := '';
    if CheckUnescapedIdentifierKeywordWithLexicalGoal(KEYWORD_IMPLEMENTS,
       glgInputElementDiv) then
    begin
      Advance;
      TypeStart := FCurrent;
      ClassImplementsClause := CollectImplementsClause;
      AppendTypeRanges(ClassTypeRanges, TypeRangesBetween(tsImplements,
        TypeStart, FCurrent));
    end;
  finally
    FStrictModeActive := SavedStrictModeActive;
    FStrictModeSourceActive := SavedStrictModeSourceActive;
  end;

  Consume(gttLeftBrace, 'Expected "{" before class body',
    SSuggestOpenBraceClassBody);
  PushPrivateClassContext;

  Methods := TGocciaClassMethodMap.Create;
  StaticMethods := TGocciaClassMethodMap.Create;
  Getters := TGocciaGetterExpressionMap.Create;
  Setters := TGocciaSetterExpressionMap.Create;
  StaticProperties := TGocciaExpressionMap.Create;
  InstanceProperties := TGocciaExpressionMap.Create;
  PrivateInstanceProperties := TGocciaExpressionMap.Create;
  PrivateStaticProperties := TGocciaExpressionMap.Create;
  PrivateMethods := TGocciaClassMethodMap.Create;
  InstancePropertyTypes := TStringStringMap.Create;
  StaticGetters := TGocciaGetterExpressionMap.Create;
  StaticSetters := TGocciaSetterExpressionMap.Create;
  SetLength(ComputedStaticGetters, 0);
  SetLength(ComputedStaticSetters, 0);
  SetLength(ComputedInstanceGetters, 0);
  SetLength(ComputedInstanceSetters, 0);

  SavedStrictModeActive := FStrictModeActive;
  SavedStrictModeSourceActive := FStrictModeSourceActive;
  FStrictModeActive := True;
  FStrictModeSourceActive := True;
  BodyParsed := False;
  MemberRangeStart := -1;
  MemberKey.StartOffset := 0;
  MemberKey.EndOffset := 0;
  ElementMark := 0;
  FieldMark := 0;
  try
    while not CheckWithLexicalGoal(gttRightBrace, glgInputElementDiv) and not IsAtEnd do
    begin
      CloseClassMemberRanges(Elements, FieldOrder, ElementMark, FieldMark,
        MemberRangeStart, Previous.Span.EndOffset, MemberKey, FieldTypeRanges);
      FieldTypeRanges := nil;
      MemberRangeStart := -1;
      MemberKey.StartOffset := 0;
      MemberKey.EndOffset := 0;
      if Check(gttSemicolon) then
      begin
        Advance;
        Continue;
      end;

      // No expression starts a member, after its decorators either, so a `/`
      // there is an operator (AsksAsOperator), refused as a `+` is (#3438).
      // A member's range starts at its first decorator.
      EnsureToken(FCurrent, glgInputElementDiv);
      MemberRangeStart := Peek.Span.StartOffset;
      DecoratorLine := Peek.StartLine;
      DecoratorColumn := Peek.Column;
      MemberDecorators := ParseDecorators(True);
      EnsureToken(FCurrent, glgInputElementDiv);
      IsAccessor := False;
      MemberStartLine := Peek.StartLine;
      MemberStartColumn := Peek.Column;
      MemberSourceLine := MemberStartLine;
      MemberSourceColumn := MemberStartColumn;

      IsStatic := False;
      if IsStaticModifierStart then
      begin
        Advance;
        IsStatic := True;

        // ES2026 §15.7 ClassStaticBlock : static { ClassStaticBlockBody }
        if Check(gttLeftBrace) then
        begin
          if Length(MemberDecorators) > 0 then
            raise TGocciaSyntaxError.Create(
              'Decorators cannot be applied to static blocks',
              CursorLine, CursorColumn, FFileName, FSourceLines,
              SSuggestStaticBlockNoDecorators);
          Consume(gttLeftBrace, 'Expected "{" after "static"',
            SSuggestOpenBraceClassBody);
          SetLength(Elements, Length(Elements) + 1);
          Elements[High(Elements)].Kind := cekStaticBlock;
          Elements[High(Elements)].Name := '';
          Elements[High(Elements)].IsStatic := True;
          Elements[High(Elements)].IsPrivate := False;
          Elements[High(Elements)].IsComputed := False;
          Elements[High(Elements)].ComputedKeyExpression := nil;
          Elements[High(Elements)].Decorators := nil;
          Elements[High(Elements)].StaticBlockBody := ParseClassStaticBlockBody;
          Continue;
        end;
      end;

      // TypeScript's member modifiers, erased, and `static`, in any order
      // and before `accessor`, `async`, `*`, `get` or `set`, which belong
      // next to the name. TypeScript's parser takes them in any order and
      // repeated, and its checker reports an order other than its own (an
      // accessibility modifier, `static`, `override`, `readonly`) or a
      // repeat; their meaning does not depend on either, so both are taken.
      // A second `static` is the member's name, as in TypeScript.
      IsAbstract := False;
      IsDeclare := False;
      DeclareLine := 0;
      DeclareColumn := 0;
      while True do
      begin
        if not IsStatic and IsStaticModifierStart then
          IsStatic := True
        else if IsErasedModifierStart then
        begin
          if Peek.Lexeme = KEYWORD_ABSTRACT then
            IsAbstract := True
          else if (Peek.Lexeme = KEYWORD_DECLARE) and not IsDeclare then
          begin
            IsDeclare := True;
            DeclareLine := Peek.StartLine;
            DeclareColumn := Peek.Column;
          end;
        end
        else
          Break;
        Advance;
      end;

      MemberSourceLine := Peek.StartLine;
      MemberSourceColumn := Peek.Column;

      // TC39 Decorators §15.7 FieldDefinition :
      //   `accessor` [no LineTerminator here] ClassElementName Initializer(opt)
      // `accessor` is the modifier unless the next token can only follow a
      // member's name or comes after a line break.
      if CheckUnescapedIdentifierKeyword(KEYWORD_ACCESSOR) and
         CurrentWordIsModifier(True) then
      begin
        Advance;
        IsAccessor := True;
        // TypeScript's parser reads `static` after `accessor` as a modifier,
        // across a line break too, and `get` or `set` as an accessor's
        // keyword, where JavaScript reads the word as the field's name
        // (`accessor static` and then `x = 1` on the next line). Its checker
        // refuses both (TS1029, TS1275), so a TypeScript file refuses them
        // rather than read them another way. Before a `*` the word stays the
        // field's name, as TypeScript's canFollowGetOrSetKeyword leaves it.
        if FAllowsTypeScriptOnlySyntax then
        begin
          if not IsStatic and IsStaticModifierStart then
            raise TGocciaSyntaxError.Create(
              '"static" must come before "accessor"', Peek.StartLine,
              Peek.Column, FFileName, FSourceLines,
              SSuggestStaticBeforeAccessor);
          if (CheckUnescapedIdentifierKeyword(KEYWORD_GET) or
              CheckUnescapedIdentifierKeyword(KEYWORD_SET)) and
             not CheckNextWithLexicalGoal(gttComma, glgInputElementDiv) and
             not CheckNextWithLexicalGoal(gttStar, glgInputElementDiv) and
             CurrentWordIsModifier(False) then
            raise TGocciaSyntaxError.Create(
              '"accessor" can only be used on a field', Peek.StartLine,
              Peek.Column, FFileName, FSourceLines,
              SSuggestAccessorOnlyOnField);
        end;
      end;

      IsAsync := False;
      IsGenerator := False;
      // ES2026 §15.8 / §15.6: AsyncMethod and AsyncGeneratorMethod are
      // `async [no LineTerminator here] ...`; after a line break `async` is
      // the element's name; a following parameter list still continues a method.
      // A `,` after `async`, `get` or `set` makes the word a name too, as in
      // an object literal's shorthand (`{ get, set }`), so the error names the
      // comma.
      if not IsAccessor and CheckUnescapedIdentifierKeyword(KEYWORD_ASYNC) and
         not CheckNextWithLexicalGoal(gttComma, glgInputElementDiv) and
         CurrentWordIsModifier(True) then
      begin
        Advance;
        IsAsync := True;
      end;

      // Generator method syntax: *methodName() { ... } or async *methodName() { ... }
      if CheckWithLexicalGoal(gttStar, glgInputElementDiv) then
      begin
        Advance;
        IsGenerator := True;
      end;

      IsPrivate := MatchWithLexicalGoal(gttHash, glgInputElementDiv);
      ComputedLine := 0;
      ComputedColumn := 0;
      IsGetter := False;
      IsSetter := False;
      IsComputed := False;
      ComputedKeyExpression := nil;

      // ES2026 §12.7: the `#` and its name are one token, so the name is the
      // member's, `get` and `set` included.
      if IsPrivate then
        MemberName := Consume(gttIdentifier, 'Expected property name after "#"',
          SSuggestPrivateFieldMustFollow).Lexeme
      else if not IsAccessor and CheckUnescapedIdentifierKeyword(KEYWORD_GET) and
        CheckNextWithLexicalGoal(gttStar, glgInputElementDiv) and
        (FCurrent + 1 < FTokens.Count) and
        HasLineTerminatorBetween(Peek, FTokens[FCurrent + 1]) then
      begin
        MemberName := Advance.Lexeme;
      end
      else if not IsAccessor and CheckUnescapedIdentifierKeyword(KEYWORD_SET) and
        CheckNextWithLexicalGoal(gttStar, glgInputElementDiv) and
        (FCurrent + 1 < FTokens.Count) and
        HasLineTerminatorBetween(Peek, FTokens[FCurrent + 1]) then
      begin
        MemberName := Advance.Lexeme;
      end
      // ES2026 §15.4 / §15.5 / §15.6 / §15.8: after `async` or `*`, the member
      // is a method, so `get` and `set` are property names rather than
      // accessor prefixes.
      else if not IsAccessor and not IsAsync and not IsGenerator and
        CheckUnescapedIdentifierKeyword(KEYWORD_GET) and
        not CheckNextWithLexicalGoal(gttComma, glgInputElementDiv) and
        CurrentWordIsModifier(False) then
      begin
        Advance;
        IsGetter := True;

        if CheckWithLexicalGoal(gttLeftBracket, glgInputElementDiv) then
        begin
          Advance;
          ComputedKeyExpression := AssignmentAllowIn;
          Consume(gttRightBracket, 'Expected "]" after computed property name',
            SSuggestCloseBracketComputedPropertyName);
          IsComputed := True;
          MemberName := '';
        end
        else if Check(gttHash) then
        begin
          Advance;
          IsPrivate := True;
          MemberName := Consume(gttIdentifier, 'Expected property name after "#"',
            SSuggestPrivateFieldMustFollow).Lexeme;
        end
        else
          MemberName := ConsumeLiteralPropertyName(
            'Expected property name after "get"',
            SSuggestProvideGetterPropertyName);
      end
      else if not IsAccessor and not IsAsync and not IsGenerator and
        CheckUnescapedIdentifierKeyword(KEYWORD_SET) and
        not CheckNextWithLexicalGoal(gttComma, glgInputElementDiv) and
        CurrentWordIsModifier(False) then
      begin
        Advance;
        IsSetter := True;

        if CheckWithLexicalGoal(gttLeftBracket, glgInputElementDiv) then
        begin
          Advance;
          ComputedKeyExpression := AssignmentAllowIn;
          Consume(gttRightBracket, 'Expected "]" after computed property name',
            SSuggestCloseBracketComputedPropertyName);
          IsComputed := True;
          MemberName := '';
        end
        else if Check(gttHash) then
        begin
          Advance;
          IsPrivate := True;
          MemberName := Consume(gttIdentifier, 'Expected property name after "#"',
            SSuggestPrivateFieldMustFollow).Lexeme;
        end
        else
          MemberName := ConsumeLiteralPropertyName(
            'Expected property name after "set"',
            SSuggestProvideSetterPropertyName);
      end
      else if Check(gttLeftBracket) then
      begin
        ComputedLine := Peek.StartLine;
        ComputedColumn := Peek.Column;
        Advance;
        ComputedKeyExpression := AssignmentAllowIn;
        Consume(gttRightBracket, 'Expected "]" after computed property name',
          SSuggestCloseBracketComputedPropertyName);
        IsComputed := True;
        MemberName := '';
      end
      else
      begin
        MemberName := ConsumeLiteralPropertyName(
          'Expected method or property name', SSuggestClassMemberSyntax);
      end;

      // The key is the token just consumed, with the `#` of a private name;
      // `static`, `async`, `get` and `*` before it are not part of it.
      if not IsComputed then
      begin
        MemberKey := KeyRangeAtPrevious(IsPrivate);
        KeyLine := Previous.StartLine;
        KeyColumn := Previous.Column;
      end;

      FieldType := '';
      HasDefiniteAssignment := False;
      HasFieldType := False;
      DefiniteLine := 0;
      DefiniteColumn := 0;
      // No expression starts after a class member's name, so the token there
      // is read under the Div goal (#3136).
      if CheckWithLexicalGoal(gttQuestion, glgInputElementDiv) and
         ((not IsAsync and not IsGenerator) or
          CheckNextWithLexicalGoal(gttLeftParen, glgInputElementDiv) or
          CheckNextWithLexicalGoal(gttLess, glgInputElementDiv)) then
        Advance
      // TypeScript's definite assignment assertion on a field (`x!: number`),
      // erased with the type it needs. As on a `let`, the `!` is on the
      // name's line (parsePropertyDeclaration reads it only there), and no
      // `?` comes before it. A method takes none: before a parameter list or
      // a type parameter list the `!` is left to the error it is (`m!() {}`).
      else if not IsGetter and not IsSetter and not IsAsync and
        not IsGenerator and CheckWithLexicalGoal(gttNot, glgInputElementDiv) and
        not HasLineTerminatorBeforePeek and
        not CheckNextWithLexicalGoal(gttLeftParen, glgInputElementDiv) and
        not CheckNextWithLexicalGoal(gttLess, glgInputElementDiv) then
      begin
        HasDefiniteAssignment := True;
        DefiniteLine := Peek.StartLine;
        DefiniteColumn := Peek.Column;
        Advance;
      end;

      // TypeScript emits nothing for a `declare` field (TS1031 refuses the
      // modifier on any other member, TS18019 on a private name): the
      // member must be a field with a name of its own.
      if IsDeclare and
         (IsGetter or IsSetter or IsAccessor or IsAsync or IsGenerator or
          IsPrivate or CheckWithLexicalGoal(gttLeftParen, glgInputElementDiv) or
          CheckWithLexicalGoal(gttLess, glgInputElementDiv)) then
        raise TGocciaSyntaxError.Create(
          '"declare" can only be used on a field without a private name',
          DeclareLine, DeclareColumn, FFileName, FSourceLines,
          SSuggestDeclareFieldOnly);

      if IsAsync or IsGenerator then
        EnsureMethodParameterList(True);
      if CheckWithLexicalGoal(gttColon, glgInputElementDiv) and
         not IsGetter and not IsSetter then
      begin
        Advance;
        HasFieldType := True;
        // In a TypeScript file the class body's `}` ends the type, as `;`
        // and `=` do; one that closes something opened in the type belongs
        // to it. A JavaScript file keeps a type before `}` a SyntaxError, as
        // test262 requires of a script (staging/sm/syntax/class-error.js:
        // `class X { x: 1 }`).
        if FAllowsTypeScriptOnlySyntax then
          FieldType := CollectTypeAnnotation([gttAssign, gttSemicolon,
            gttRightBrace], '', '', False, True, FieldTypeRanges)
        else
          FieldType := CollectTypeAnnotation([gttAssign, gttSemicolon], '',
            '', False, True, FieldTypeRanges);
        // Under ASI the type ends at a line break, and a '(' on the next line
        // would open a bodiless method signature of the same name that erases
        // its parameters' defaults: `p: Foo` / `(n = 5);`. A field's type
        // takes no call, as TypeScript reports (ADR 0344).
        if Check(gttLeftParen) then
          RaiseCallAfterFieldType;
      end;

      // TypeScript's checker (checkGrammarProperty) refuses the `!` without
      // a type (TS1264), with an initializer (TS1263), and on a field that
      // is static, abstract or declare (TS1255), the rules a `let` keeps:
      // a field that takes it is one a constructor or a method assigns.
      if HasDefiniteAssignment then
      begin
        if CheckWithLexicalGoal(gttAssign, glgInputElementDiv) then
          raise TGocciaSyntaxError.Create(
            'Declarations with initializers cannot also have definite assignment assertions',
            CursorLine, CursorColumn, FFileName, FSourceLines,
            SSuggestDefiniteAssignmentNoInitializer);
        if not HasFieldType then
          raise TGocciaSyntaxError.Create(
            'Declarations with definite assignment assertions must also have type annotations',
            DefiniteLine, DefiniteColumn, FFileName, FSourceLines,
            SSuggestDefiniteAssignmentNeedsAnnotation);
        if IsStatic or IsAbstract or IsDeclare then
          raise TGocciaSyntaxError.Create(
            'A definite assignment assertion is not permitted on a static, abstract or "declare" field',
            DefiniteLine, DefiniteColumn, FFileName, FSourceLines,
            SSuggestDefiniteAssignmentInstanceField);
      end;

      // A `declare` field states a property's type and defines nothing, on
      // an instance or on the class: TypeScript emits nothing for it. What
      // the emitted program would lose is refused instead (TS1039, TS1206,
      // TS1166): an initializer, decorators, and a computed name whose
      // evaluation could do anything. A `declare readonly` field's literal
      // initializer, which TypeScript's checker allows and its output drops,
      // is refused too, as its value would never be set.
      if IsDeclare then
      begin
        if CheckWithLexicalGoal(gttAssign, glgInputElementDiv) then
          raise TGocciaSyntaxError.Create(
            'A "declare" field cannot have an initializer',
            CursorLine, CursorColumn, FFileName, FSourceLines,
            SSuggestDeclareFieldNoInitializer);
        if Length(MemberDecorators) > 0 then
          raise TGocciaSyntaxError.Create(
            'Decorators cannot be applied to a "declare" field',
            DecoratorLine, DecoratorColumn, FFileName, FSourceLines,
            SSuggestDeclareFieldNoDecorators);
        if IsComputed and not IsInertComputedName(ComputedKeyExpression) then
          raise TGocciaSyntaxError.Create(
            'The computed name of a "declare" field must be a literal or a dotted name',
            ComputedLine, ComputedColumn, FFileName, FSourceLines,
            SSuggestDeclareFieldComputedName);
        // The field defines nothing, but its name keeps a field's early
        // errors (ES2026 §15.7.1), as TypeScript's checker keeps them.
        if not IsComputed and (MemberName = PROP_CONSTRUCTOR) then
          raise TGocciaSyntaxError.Create(
            'Classes may not have a field named ''constructor''', KeyLine,
            KeyColumn, FFileName, FSourceLines);
        if not IsComputed and IsStatic and (MemberName = PROP_PROTOTYPE) then
          raise TGocciaSyntaxError.Create(
            'Classes may not have a static property named ''prototype''',
            KeyLine, KeyColumn, FFileName, FSourceLines);
        ConsumeSemicolonOrASI('Expected ";" after a "declare" field',
          SSuggestAddSemicolon);
        Continue;
      end;

      // An abstract member without a body or an initializer is a
      // declaration for subclasses to implement: like an interface member it
      // has no run-time presence, so nothing of it is kept.
      if IsAbstract and not IsGetter and not IsSetter and
         not CheckWithLexicalGoal(gttAssign, glgInputElementDiv) and
         (HasFieldType or (not Check(gttLeftParen) and not Check(gttLess))) and
         CheckSemicolonOrASI then
      begin
        Match(gttSemicolon);
        Continue;
      end;

      if IsAccessor then
      begin
        if IsPrivate and not IsComputed and (MemberName <> '') then
          DeclarePrivateName(MemberName, pndField, IsStatic);

        if CheckWithLexicalGoal(gttAssign, glgInputElementDiv) then
        begin
          Advance;
          PropertyValue := ParseClassFieldInitializer;
        end
        else
          PropertyValue := nil;
        ConsumeSemicolonOrASI('Expected ";" after accessor declaration',
          SSuggestAddSemicolon);

        SetLength(Elements, Length(Elements) + 1);
        Elements[High(Elements)].Kind := cekAccessor;
        Elements[High(Elements)].Name := MemberName;
        Elements[High(Elements)].IsStatic := IsStatic;
        Elements[High(Elements)].IsPrivate := IsPrivate;
        Elements[High(Elements)].IsComputed := IsComputed;
        Elements[High(Elements)].ComputedKeyExpression := ComputedKeyExpression;
        Elements[High(Elements)].Decorators := MemberDecorators;
        Elements[High(Elements)].FieldInitializer := PropertyValue;
        Elements[High(Elements)].TypeAnnotation := FieldType;
        { The proposal README's desugaring: a public `accessor x = v` is a
          private field holding v plus a getter and setter that read and write
          it. A private auto-accessor keeps its value under its own name. }
        if IsPrivate then
          Elements[High(Elements)].AccessorStorageName := MemberName
        else
        begin
          Elements[High(Elements)].AccessorStorageName :=
            AutoAccessorStorageName(MemberName, IsComputed, High(Elements));
          Elements[High(Elements)].GetterNode := BuildAutoAccessorGetter(
            Elements[High(Elements)].AccessorStorageName, MemberStartLine,
            MemberStartColumn);
          Elements[High(Elements)].SetterNode := BuildAutoAccessorSetter(
            Elements[High(Elements)].AccessorStorageName, MemberStartLine,
            MemberStartColumn);
        end;

        { InitializeInstanceElements initializes fields and auto-accessors
          together, in source order, so the instance storage joins the field
          order as a private field. Static storage is initialized with the
          other static elements. }
        if not IsStatic then
        begin
          PrivateInstanceProperties.Add(
            Elements[High(Elements)].AccessorStorageName, PropertyValue);
          SetLength(FieldOrder, Length(FieldOrder) + 1);
          FieldOrder[High(FieldOrder)].Name :=
            Elements[High(Elements)].AccessorStorageName;
          FieldOrder[High(FieldOrder)].IsPrivate := True;
          FieldOrder[High(FieldOrder)].IsComputed := False;
          FieldOrder[High(FieldOrder)].ElementIndex := High(Elements);
          FieldOrder[High(FieldOrder)].ComputedKeyExpression := nil;
          FieldOrder[High(FieldOrder)].FieldInitializer := PropertyValue;
          FieldOrder[High(FieldOrder)].IsAutoAccessorStorage := True;
        end;
      end
      else if (not IsGetter) and (not IsSetter) and Check(gttAssign) then
      begin
        if IsPrivate and not IsComputed and (MemberName <> '') then
          DeclarePrivateName(MemberName, pndField, IsStatic);

        Consume(gttAssign, 'Expected "=" in property',
          SSuggestAddPropertyInitializer);
        PropertyValue := ParseClassFieldInitializer;
        ConsumeSemicolonOrASI('Expected ";" after property',
          SSuggestAddSemicolon);

        if (Length(MemberDecorators) > 0) or IsStatic or IsComputed then
        begin
          SetLength(Elements, Length(Elements) + 1);
          Elements[High(Elements)].Kind := cekField;
          Elements[High(Elements)].Name := MemberName;
          Elements[High(Elements)].IsStatic := IsStatic;
          Elements[High(Elements)].IsPrivate := IsPrivate;
          Elements[High(Elements)].IsComputed := IsComputed;
          Elements[High(Elements)].ComputedKeyExpression := ComputedKeyExpression;
          Elements[High(Elements)].Decorators := MemberDecorators;
          Elements[High(Elements)].FieldInitializer := PropertyValue;
          Elements[High(Elements)].TypeAnnotation := FieldType;
        end;

        if IsComputed then
        begin
          if not IsStatic then
          begin
            SetLength(FieldOrder, Length(FieldOrder) + 1);
            FieldOrder[High(FieldOrder)].Name := '';
            FieldOrder[High(FieldOrder)].IsPrivate := False;
            FieldOrder[High(FieldOrder)].IsComputed := True;
            FieldOrder[High(FieldOrder)].ElementIndex := High(Elements);
            FieldOrder[High(FieldOrder)].ComputedKeyExpression := ComputedKeyExpression;
            FieldOrder[High(FieldOrder)].FieldInitializer := PropertyValue;
          end;
        end
        else if IsPrivate and IsStatic then
          PrivateStaticProperties.Add(MemberName, PropertyValue)
        else if IsPrivate then
        begin
          PrivateInstanceProperties.Add(MemberName, PropertyValue);
          SetLength(FieldOrder, Length(FieldOrder) + 1);
          FieldOrder[High(FieldOrder)].Name := MemberName;
          FieldOrder[High(FieldOrder)].IsPrivate := True;
          FieldOrder[High(FieldOrder)].IsComputed := False;
          FieldOrder[High(FieldOrder)].ElementIndex := -1;
          FieldOrder[High(FieldOrder)].ComputedKeyExpression := nil;
          FieldOrder[High(FieldOrder)].FieldInitializer := PropertyValue;
        end
        else if IsStatic then
          StaticProperties.Add(MemberName, PropertyValue)
        else
        begin
          InstanceProperties.Add(MemberName, PropertyValue);
          SetLength(FieldOrder, Length(FieldOrder) + 1);
          FieldOrder[High(FieldOrder)].Name := MemberName;
          FieldOrder[High(FieldOrder)].IsPrivate := False;
          FieldOrder[High(FieldOrder)].IsComputed := False;
          FieldOrder[High(FieldOrder)].ElementIndex := -1;
          FieldOrder[High(FieldOrder)].ComputedKeyExpression := nil;
          FieldOrder[High(FieldOrder)].FieldInitializer := PropertyValue;
          if FieldType <> '' then
            InstancePropertyTypes.Add(MemberName, FieldType);
        end;
      end
      // ES2026 §12.10.1: ASI cannot interrupt a valid method parameter list,
      // nor, in TypeScript, the type parameter list before one: nothing ends
      // before a `<` there (`foo` and `<T>() {}` on the next line are a
      // generic method). After a field's type a line break ends the field
      // before either, as in TypeScript, and the line after it is the next
      // member: `x: number` and then `<T>(a: T) {}` is no method.
      else if (not IsGetter) and (not IsSetter) and
        (HasFieldType or (not Check(gttLeftParen) and not Check(gttLess))) and
        CheckSemicolonOrASI then
      begin
        if IsPrivate and not IsComputed and (MemberName <> '') then
          DeclarePrivateName(MemberName, pndField, IsStatic);

        if Check(gttSemicolon) then
          Advance;
        // The next member starts here, where no expression starts
        // (AsksAsOperator).
        EnsureToken(FCurrent, glgInputElementDiv);
        PropertyValue := TGocciaLiteralExpression.CreateUndefined(Peek.Span);

        if (Length(MemberDecorators) > 0) or IsStatic or IsComputed then
        begin
          SetLength(Elements, Length(Elements) + 1);
          Elements[High(Elements)].Kind := cekField;
          Elements[High(Elements)].Name := MemberName;
          Elements[High(Elements)].IsStatic := IsStatic;
          Elements[High(Elements)].IsPrivate := IsPrivate;
          Elements[High(Elements)].IsComputed := IsComputed;
          Elements[High(Elements)].ComputedKeyExpression := ComputedKeyExpression;
          Elements[High(Elements)].Decorators := MemberDecorators;
          Elements[High(Elements)].FieldInitializer := PropertyValue;
          Elements[High(Elements)].TypeAnnotation := FieldType;
        end;

        if IsComputed then
        begin
          if not IsStatic then
          begin
            SetLength(FieldOrder, Length(FieldOrder) + 1);
            FieldOrder[High(FieldOrder)].Name := '';
            FieldOrder[High(FieldOrder)].IsPrivate := False;
            FieldOrder[High(FieldOrder)].IsComputed := True;
            FieldOrder[High(FieldOrder)].ElementIndex := High(Elements);
            FieldOrder[High(FieldOrder)].ComputedKeyExpression := ComputedKeyExpression;
            FieldOrder[High(FieldOrder)].FieldInitializer := PropertyValue;
          end;
        end
        else if IsPrivate and IsStatic then
          PrivateStaticProperties.Add(MemberName, PropertyValue)
        else if IsPrivate then
        begin
          PrivateInstanceProperties.Add(MemberName, PropertyValue);
          SetLength(FieldOrder, Length(FieldOrder) + 1);
          FieldOrder[High(FieldOrder)].Name := MemberName;
          FieldOrder[High(FieldOrder)].IsPrivate := True;
          FieldOrder[High(FieldOrder)].IsComputed := False;
          FieldOrder[High(FieldOrder)].ElementIndex := -1;
          FieldOrder[High(FieldOrder)].ComputedKeyExpression := nil;
          FieldOrder[High(FieldOrder)].FieldInitializer := PropertyValue;
        end
        else if IsStatic then
          StaticProperties.Add(MemberName, PropertyValue)
        else
        begin
          InstanceProperties.Add(MemberName, PropertyValue);
          SetLength(FieldOrder, Length(FieldOrder) + 1);
          FieldOrder[High(FieldOrder)].Name := MemberName;
          FieldOrder[High(FieldOrder)].IsPrivate := False;
          FieldOrder[High(FieldOrder)].IsComputed := False;
          FieldOrder[High(FieldOrder)].ElementIndex := -1;
          FieldOrder[High(FieldOrder)].ComputedKeyExpression := nil;
          FieldOrder[High(FieldOrder)].FieldInitializer := PropertyValue;
          if FieldType <> '' then
            InstancePropertyTypes.Add(MemberName, FieldType);
        end;
      end
      else if IsGetter then
      begin
        if IsPrivate and not IsComputed and (MemberName <> '') then
          DeclarePrivateName(MemberName, pndGetter, IsStatic);

        Getter := ParseGetterExpression(IsAbstract);
        if not Assigned(Getter) then
          Continue;
        Getter.SourceRange := ExtractSourceRangeLazy(MemberSourceLine, MemberSourceColumn);

        SetLength(Elements, Length(Elements) + 1);
        Elements[High(Elements)].Kind := cekGetter;
        Elements[High(Elements)].Name := MemberName;
        Elements[High(Elements)].IsStatic := IsStatic;
        Elements[High(Elements)].IsPrivate := IsPrivate;
        Elements[High(Elements)].IsComputed := IsComputed;
        Elements[High(Elements)].ComputedKeyExpression := ComputedKeyExpression;
        Elements[High(Elements)].Decorators := MemberDecorators;
        Elements[High(Elements)].GetterNode := Getter;

        if IsStatic then
        begin
          if IsComputed then
          begin
            SetLength(ComputedStaticGetters, Length(ComputedStaticGetters) + 1);
            ComputedStaticGetters[High(ComputedStaticGetters)].KeyExpression := ComputedKeyExpression;
            ComputedStaticGetters[High(ComputedStaticGetters)].GetterExpression := Getter;
          end
          else if IsPrivate then
            StaticGetters.Add('#' + MemberName, Getter)
          else
            StaticGetters.Add(MemberName, Getter);
        end
        else if IsComputed then
        begin
          SetLength(ComputedInstanceGetters, Length(ComputedInstanceGetters) + 1);
          ComputedInstanceGetters[High(ComputedInstanceGetters)].KeyExpression := ComputedKeyExpression;
          ComputedInstanceGetters[High(ComputedInstanceGetters)].GetterExpression := Getter;
        end
        else if IsPrivate then
          Getters.Add('#' + MemberName, Getter)
        else
          Getters.Add(MemberName, Getter);
      end
      else if IsSetter then
      begin
        if IsPrivate and not IsComputed and (MemberName <> '') then
          DeclarePrivateName(MemberName, pndSetter, IsStatic);

        Setter := ParseSetterExpression(IsAbstract);
        if not Assigned(Setter) then
          Continue;
        Setter.SourceRange := ExtractSourceRangeLazy(MemberSourceLine, MemberSourceColumn);

        SetLength(Elements, Length(Elements) + 1);
        Elements[High(Elements)].Kind := cekSetter;
        Elements[High(Elements)].Name := MemberName;
        Elements[High(Elements)].IsStatic := IsStatic;
        Elements[High(Elements)].IsPrivate := IsPrivate;
        Elements[High(Elements)].IsComputed := IsComputed;
        Elements[High(Elements)].ComputedKeyExpression := ComputedKeyExpression;
        Elements[High(Elements)].Decorators := MemberDecorators;
        Elements[High(Elements)].SetterNode := Setter;

        if IsStatic then
        begin
          if IsComputed then
          begin
            SetLength(ComputedStaticSetters, Length(ComputedStaticSetters) + 1);
            ComputedStaticSetters[High(ComputedStaticSetters)].KeyExpression := ComputedKeyExpression;
            ComputedStaticSetters[High(ComputedStaticSetters)].SetterExpression := Setter;
          end
          else if IsPrivate then
            StaticSetters.Add('#' + MemberName, Setter)
          else
            StaticSetters.Add(MemberName, Setter);
        end
        else if IsComputed then
        begin
          SetLength(ComputedInstanceSetters, Length(ComputedInstanceSetters) + 1);
          ComputedInstanceSetters[High(ComputedInstanceSetters)].KeyExpression := ComputedKeyExpression;
          ComputedInstanceSetters[High(ComputedInstanceSetters)].SetterExpression := Setter;
        end
        else if IsPrivate then
          Setters.Add('#' + MemberName, Setter)
        else
          Setters.Add(MemberName, Setter);
      end
      else if Check(gttLeftParen) or Check(gttLess) then
      begin
        Method := ClassMethod(IsStatic, IsAsync, IsGenerator);
        // An overload signature: the implementation is the member to keep,
        // and the only one to claim a private name.
        if not Assigned(Method) then
          Continue;
        if IsPrivate and not IsComputed and (MemberName <> '') then
          DeclarePrivateName(MemberName, pndMethod, IsStatic);
        Method.Name := MemberName;
        Method.IsAsync := IsAsync;
        Method.IsGenerator := IsGenerator;
        Method.SourceRange := ExtractSourceRangeLazy(MemberSourceLine, MemberSourceColumn);

        SetLength(Elements, Length(Elements) + 1);
        Elements[High(Elements)].Kind := cekMethod;
        Elements[High(Elements)].Name := MemberName;
        Elements[High(Elements)].IsStatic := IsStatic;
        Elements[High(Elements)].IsPrivate := IsPrivate;
        Elements[High(Elements)].IsComputed := IsComputed;
        Elements[High(Elements)].ComputedKeyExpression := ComputedKeyExpression;
        Elements[High(Elements)].Decorators := MemberDecorators;
        Elements[High(Elements)].MethodNode := Method;
        Elements[High(Elements)].IsAsync := IsAsync;
        Elements[High(Elements)].IsGenerator := IsGenerator;

        if IsComputed then
        begin
          // Computed methods are stored in Elements; evaluated at runtime
        end
        else if IsPrivate then
          PrivateMethods.Add(MemberName, Method)
        else if IsStatic then
          StaticMethods.Add(MemberName, Method)
        else
          Methods.Add(MemberName, Method);
      end
      else
        raise TGocciaSyntaxError.Create('Expected "(" for method, "=" for property assignment, or ";" for property declaration',
          CursorLine, CursorColumn, FFileName, FSourceLines,
          SSuggestClassMemberExpectedSyntax);
    end;
    CloseClassMemberRanges(Elements, FieldOrder, ElementMark, FieldMark,
      MemberRangeStart, Previous.Span.EndOffset, MemberKey, FieldTypeRanges);

    Consume(gttRightBrace, 'Expected "}" after class body',
      SSuggestCloseClassBody);
    ValidateCurrentPrivateClassContext;
    BodyParsed := True;
  finally
    FStrictModeActive := SavedStrictModeActive;
    FStrictModeSourceActive := SavedStrictModeSourceActive;
    PopPrivateClassContext;
    if not BodyParsed then
    begin
      { A syntax error interrupted the body. The members belong to the
        arena; the maps are this method's until the definition takes them. }
      Methods.Free;
      StaticMethods.Free;
      Getters.Free;
      Setters.Free;
      StaticProperties.Free;
      InstanceProperties.Free;
      PrivateInstanceProperties.Free;
      PrivateStaticProperties.Free;
      PrivateMethods.Free;
      InstancePropertyTypes.Free;
      StaticGetters.Free;
      StaticSetters.Free;
    end;
  end;

  Result := TGocciaClassDefinition.Create(AClassName, SuperClass, Methods, StaticMethods, Getters, Setters, StaticProperties, InstanceProperties, PrivateInstanceProperties, PrivateMethods, PrivateStaticProperties, SuperClassExpression);
  Result.GenericParams := ClassGenericParams;
  Result.ImplementsClause := ClassImplementsClause;
  Result.TypeRanges := ClassTypeRanges;
  for TypePair in InstancePropertyTypes do
    Result.FInstancePropertyTypes.Add(TypePair.Key, TypePair.Value);

  Result.FStaticGetters.Free;
  Result.FStaticGetters := StaticGetters;
  Result.FStaticSetters.Free;
  Result.FStaticSetters := StaticSetters;
  Result.FComputedStaticGetters := ComputedStaticGetters;
  Result.FComputedStaticSetters := ComputedStaticSetters;
  Result.FComputedInstanceGetters := ComputedInstanceGetters;
  Result.FComputedInstanceSetters := ComputedInstanceSetters;
  Result.FElements := Elements;
  Result.FFieldOrder := FieldOrder;

  InstancePropertyTypes.Free;
end;

{ The statement at the current token is an ImportDeclaration or an
  ExportDeclaration (ES2026 §16.2 ModuleItem), the dispatch Statement makes:
  `import(` and `import.` begin an expression statement instead. }
function TGocciaParser.IsModuleDeclarationStart: Boolean;
begin
  if Check(gttExport) then
    Exit(True);
  Result := Check(gttImport) and not CheckNext(gttDot) and
    not CheckNext(gttLeftParen);
end;

procedure TGocciaParser.RaiseImportMetaOutsideModuleError(const ALine,
  AColumn: Integer);
begin
  raise TGocciaSyntaxError.Create(
    'import.meta is only allowed in module code',
    ALine, AColumn, FFileName, FSourceLines, SSuggestImportMetaSyntax);
end;

{ proposal-decorators, ExportDeclaration early errors: a class with
  decorators before `export` cannot have decorators after it too. Called with
  the second list's `@` current. }
procedure TGocciaParser.RaiseDecoratorsBothSidesOfExport;
begin
  raise TGocciaSyntaxError.Create(
    'Decorators cannot appear both before and after "export"',
    CursorLine, CursorColumn, FFileName, FSourceLines,
    SSuggestDecoratorsOneSideOfExport);
end;

{ ES2026 §14.7.5: `for await` is a ForInOfStatement[+Await] production, and
  so is ES2027's `for (await using … of …)`; an AwaitUsingDeclaration is a
  LexicalDeclaration only with [+Await] (ES2027 §14.3.1); a ScriptBody is
  [~Await]. Outside functions in explicit Script code, a top-level block's
  included, all three are SyntaxErrors; directly in a class static block
  RefuseAwaitInClassStaticBlock refuses them first. Detection settles them
  itself (SettleDetectedModuleGoal). }
function TGocciaParser.ScriptRefusesTopLevelAwait: Boolean;
begin
  Result := (FFunctionDepth = 0) and (FInAsyncFunction = 0) and
    (FStaticBlockFunctionDepth < 0) and not FModuleSource and
    not FDetectModuleGoal;
end;

{ At a for await head, a for (await using …) head or an await using
  declaration (AConstruct names it): a class static block refuses it
  (ES2026 §15.7.1), explicit Script code refuses it outside functions
  (ScriptRefusesTopLevelAwait), and outside functions it is top-level await,
  which TopLevelAwaitStatement records for detection (ADR 0230), and
  HasTopLevelAwait for the program: a top-level await using awaits its
  disposal when the body completes, so the module evaluates asynchronously. }
procedure TGocciaParser.CheckAwaitStatement(const AConstruct: string);
begin
  RefuseAwaitInClassStaticBlock;
  if ScriptRefusesTopLevelAwait then
    RaiseScriptTopLevelAwait(AConstruct, CursorLine, CursorColumn);
  // the static block check above leaves only depth 0 outside static blocks
  if FFunctionDepth = 0 then
  begin
    FHasTopLevelAwait := True;
    FTopLevelAwaitStatement := True;
  end;
end;

{ ES2026 §15.8: an AwaitExpression needs [+Await]. Where the code around it has
  none, the parse would read `await` as a name and refuse the operand after it
  for whatever is missing between the two, such as a `;` or a `)`. Report the
  `await` instead when it can only have been meant as the operator. }
procedure TGocciaParser.RefuseAwaitExpressionWithoutAwaitContext;
begin
  if not CheckUnescapedIdentifierKeyword(KEYWORD_AWAIT) or
     IsAwaitOperatorContext or not IsAwaitOperandWithoutAwaitContext then
    Exit;
  // these two have no await in a module or an async function either
  if FClassFieldInitializerFunctionDepth = FFunctionDepth then
    raise TGocciaSyntaxError.Create(
      'await is not allowed in a class field initializer',
      CursorLine, CursorColumn, FFileName, FSourceLines,
      SSuggestAwaitInAsyncBody);
  if FParameterListFunctionDepth = FFunctionDepth then
    raise TGocciaSyntaxError.Create(SAwaitInFunctionParameters,
      CursorLine, CursorColumn, FFileName, FSourceLines,
      SSuggestAwaitInAsyncBody);
  if ScriptRefusesTopLevelAwait then
    RaiseScriptTopLevelAwait(KEYWORD_AWAIT, CursorLine, CursorColumn);
  RaiseAwaitOutsideAsync(KEYWORD_AWAIT, SSuggestMakeFunctionAsync);
end;

{ At an await using declaration or for head: a synchronous function body has
  no await (ES2027 §14.3.1 [+Await]) }
procedure TGocciaParser.RefuseAwaitUsingInSyncFunction;
begin
  if (FInAsyncFunction = 0) and (FFunctionDepth > 0) then
    RaiseAwaitOutsideAsync('await using',
      'Wrap in an async function or use ''using'' for synchronous disposal');
end;

procedure TGocciaParser.RaiseAwaitOutsideAsync(const AConstruct,
  ASuggestion: string);
begin
  raise TGocciaSyntaxError.Create(
    '''' + AConstruct + ''' is only valid in async functions and at the top level of modules',
    CursorLine, CursorColumn, FFileName, FSourceLines, ASuggestion);
end;

{ ES2026 §15.7.1: it is a SyntaxError if a ClassStaticBlockStatementList
  Contains await. Called at the `await` of an await expression, a for await or
  for (await using … of …) head or an await using declaration }
procedure TGocciaParser.RefuseAwaitInClassStaticBlock;
begin
  if FStaticBlockFunctionDepth = FFunctionDepth then
    raise TGocciaSyntaxError.Create(
      'await is not allowed in a class static block',
      CursorLine, CursorColumn, FFileName, FSourceLines);
end;

procedure TGocciaParser.RaiseScriptTopLevelAwait(const AConstruct: string;
  const ALine, AColumn: Integer);
begin
  raise TGocciaSyntaxError.Create(
    '''' + AConstruct + ''' is only valid in async functions and modules',
    ALine, AColumn, FFileName, FSourceLines,
    'Wrap it in an async function, or run the file as a module');
end;

procedure TGocciaParser.RaiseModuleWithStatementError(const ALine,
  AColumn: Integer);
begin
  raise TGocciaSyntaxError.Create(
    '''with'' statements are not allowed in strict mode',
    ALine, AColumn, FFileName, FSourceLines,
    'Use explicit property access; modules are always strict');
end;

{ ADR 0140: a source parsed with DetectModuleGoal is a Module when a
  top-level statement is an import or export declaration, and a Script
  otherwise. The errors that depend on the goal were held while parsing;
  raise the one the settled goal makes an error. }
procedure TGocciaParser.SettleDetectedModuleGoal;
begin
  if FScriptAwaitFallback and (FModuleSyntaxDetected or
     FTopLevelAwaitStatement) then
    raise TGocciaSyntaxError.Create('Module declarations prevent Script fallback',
      CursorLine, CursorColumn, FFileName, FSourceLines);
  // a top-level for await is top-level await too (ES2026 §14.7.5: only with
  // [+Await], which a ScriptBody lacks), and so is a top-level await using
  // declaration or for (await using …) head (ES2027 §14.3.1, §14.7.5;
  // ADR 0230): each selects Module
  if FAmbiguousTopLevelAwait or FTopLevelAwaitStatement then
    FModuleSyntaxDetected := True;
  if FModuleSyntaxDetected then
  begin
    if Assigned(FDeferredAwaitIdentifier) then
      raise TGocciaSyntaxError.Create('Module code must not use await as an identifier',
        FDeferredAwaitIdentifier.StartLine, FDeferredAwaitIdentifier.Column,
        FFileName, FSourceLines);
    if FDeferredWithLine > 0 then
      RaiseModuleWithStatementError(FDeferredWithLine, FDeferredWithColumn);
    // A held `let` name is the strict reading's to report, as the reserved word.
    Exit;
  end;
  // A Script reports the first error it held; a `let` name is held only while no import.meta is.
  if FDeferredLetNameLine > 0 then
    RaiseLetAsLexicalBinding(FDeferredLetNameLine, FDeferredLetNameColumn);
  if FDeferredImportMetaLine > 0 then
    RaiseImportMetaOutsideModuleError(FDeferredImportMetaLine,
      FDeferredImportMetaColumn);
  // With --warning-unsupported-features the warning was recorded in place.
  if (FDeferredWithLine > 0) and not FWarningUnsupportedFeatures then
    AddUnsupportedFeatureWarning(SWithStatementNeedsNonStrictMode,
      SSuggestWithStatementNonStrictMode, FDeferredWithLine,
      FDeferredWithColumn);
end;

function TGocciaParser.Parse: TGocciaProgram;
begin
  if not Assigned(FCompileProfile) then
    Exit(ParseInArena);
  if Assigned(FLexer) then
    FLexer.MeasureScanTime := True;
  // The top level of the file is line 0, column 0 of the compile profile.
  BeginProfiledFunction(0, 0);
  try
    Result := ParseInArena;
  finally
    EndProfiledFunction;
  end;
end;

procedure TGocciaParser.BeginProfiledFunction(const ALine, AColumn: Integer);
var
  LexNanoseconds: Int64;
begin
  if Assigned(FLexer) then
    LexNanoseconds := FLexer.ScanTimeNanoseconds
  else
    LexNanoseconds := 0;
  FCompileProfile.BeginParse(FFileName, ALine, AColumn, FTokens,
    LexNanoseconds, FTokens.Count);
end;

procedure TGocciaParser.EndProfiledFunction;
var
  LexNanoseconds: Int64;
begin
  if Assigned(FLexer) then
    LexNanoseconds := FLexer.ScanTimeNanoseconds
  else
    LexNanoseconds := 0;
  FCompileProfile.EndParse(LexNanoseconds, FTokens.Count);
end;

function TGocciaParser.ParseInArena: TGocciaProgram;
var
  Arena, PreviousArena: TGocciaASTArena;
begin
  { Every AST object this parse creates joins its arena, which the program
    takes over: freeing the program frees the tree, and a parse that raises
    frees what it had built (ADR 0143). A parse started while another one is
    running on this thread adds to that one's arena instead. }
  if Assigned(ActiveASTArena) then
    Exit(ParseProgram);
  Arena := TGocciaASTArena.Create;
  try
    PreviousArena := ActivateASTArena(Arena);
    try
      Result := ParseProgram;
    finally
      RestoreASTArena(PreviousArena);
    end;
  except
    Arena.Free;
    raise;
  end;
  Result.AdoptArena(Arena);
end;

function TGocciaParser.ParseProgram: TGocciaProgram;
var
  Statements: TObjectList<TGocciaStatement>;
  DeclarationNodes: array of TGocciaASTNode;
  DeclarationCount, I, Steps: Integer;
  IsModuleGoal: Boolean;
  Stmt: TGocciaStatement;
  SavedStrictModeActive: Boolean;
  SavedStrictModeSourceActive: Boolean;
  InDirectivePrologue: Boolean;
  IsUseStrict: Boolean;
  DirectiveHasForbiddenEscape: Boolean;
  PrologueHasForbiddenEscape: Boolean;
  OuterDirectEvalUsage: TGocciaDirectEvalUsage;
begin
  // A parse that raised leaves its nesting open; this one starts at zero.
  ResetNesting;
  SavedStrictModeActive := FStrictModeActive;
  SavedStrictModeSourceActive := FStrictModeSourceActive;
  OuterDirectEvalUsage := EnterDirectEvalScope;
  FStrictModeActive := FInheritedStrictMode or not FNonStrictModeEnabled;
  FStrictModeSourceActive := FInheritedStrictMode;
  FHasTopLevelAwait := False;
  FTopLevelAwaitExpression := False;
  FTopLevelAwaitStatement := False;
  FModuleSyntaxDetected := False;
  FModuleDeclarationStart := Default(TGocciaModuleDeclarationStart);
  FAmbiguousTopLevelAwait := False;
  FDeferredAwaitIdentifier := nil;
  FDeferredImportMetaLine := 0;
  FDeferredImportMetaColumn := 0;
  FDeferredWithLine := 0;
  FDeferredWithColumn := 0;
  FDeferredLetNameLine := 0;
  FDeferredLetNameColumn := 0;
  InDirectivePrologue := True;
  PrologueHasForbiddenEscape := False;
  Statements := TObjectList<TGocciaStatement>.Create(False);
  try
    try
      while not IsAtEnd do
      begin
        if not FModuleDeclarationStart.Found and IsModuleDeclarationStart then
        begin
          FModuleDeclarationStart.Found := True;
          FModuleDeclarationStart.IsImport := Check(gttImport);
          FModuleDeclarationStart.Line := Peek.StartLine;
          FModuleDeclarationStart.Column := Peek.Column;
          FModuleDeclarationStart.StartOffset := Peek.Span.StartOffset;
          FModuleDeclarationStart.EndOffset := Peek.Span.EndOffset;
        end;
        if FDetectModuleGoal and not FModuleSyntaxDetected and
           IsModuleDeclarationStart then
          FModuleSyntaxDetected := True;
        FTopLevelStatementNext := True;
        Stmt := Statement;
        Statements.Add(Stmt);
        // `@dec export class C {}` starts with its decorators, which
        // IsModuleDeclarationStart does not look past.
        if not FModuleDeclarationStart.Found and
           ((Stmt is TGocciaExportClassDeclaration) or
            (Stmt is TGocciaExportDefaultDeclaration)) then
        begin
          FModuleDeclarationStart.Found := True;
          FModuleDeclarationStart.IsImport := False;
          FModuleDeclarationStart.Line := Stmt.Line;
          FModuleDeclarationStart.Column := Stmt.Column;
          FModuleDeclarationStart.StartOffset := Stmt.Span.StartOffset;
          FModuleDeclarationStart.EndOffset := Stmt.Span.StartOffset + 1;
        end;
        if FDetectModuleGoal and not FModuleSyntaxDetected and
           ((Stmt is TGocciaExportClassDeclaration) or
            (Stmt is TGocciaExportDefaultDeclaration)) then
          FModuleSyntaxDetected := True;
        if InDirectivePrologue then
        begin
          if StatementIsDirective(Stmt, IsUseStrict,
               DirectiveHasForbiddenEscape) then
          begin
            PrologueHasForbiddenEscape := PrologueHasForbiddenEscape or
              DirectiveHasForbiddenEscape;
            if IsUseStrict then
            begin
              if PrologueHasForbiddenEscape then
                raise TGocciaSyntaxError.Create(
                  'Strict mode directive prologues must not contain decimal escapes',
                  Stmt.Line, Stmt.Column, FFileName, FSourceLines);
              FStrictModeActive := True;
              FStrictModeSourceActive := True;
            end;
          end
          else
            InDirectivePrologue := False;
        end;
      end;

      if FDetectModuleGoal then
        SettleDetectedModuleGoal;
      // ES2026 §16.1.1 / §16.2.1.1: ScriptBody / ModuleBody declarations.
      // Only a Module binds its imports as lexical names; in a Script they
      // meet the other declarations at run time (ADR 0140).
      IsModuleGoal := FModuleSource or FModuleSyntaxDetected;
      DeclarationCount := 0;
      SetLength(DeclarationNodes, Statements.Count);
      Steps := COMPILE_LIMIT_STEPS;
      for I := 0 to Statements.Count - 1 do
      begin
        Dec(Steps);
        if Steps <= 0 then
          CheckCompileLimits(Steps);
        if IsModuleGoal or not (Statements[I] is TGocciaImportDeclaration) then
        begin
          DeclarationNodes[DeclarationCount] := Statements[I];
          Inc(DeclarationCount);
        end;
      end;
      SetLength(DeclarationNodes, DeclarationCount);
      if not FEarlyErrorsChecked then
        ValidateStatementListDeclarations(DeclarationNodes, not IsModuleGoal,
          False, nil, FFileName, GetSourceLinesLazily);
      Result := TGocciaProgram.Create(Statements);
      Result.HasTopLevelAwait := FHasTopLevelAwait;
      Result.DirectEvalUsage := FDirectEvalUsage;
    except
      { The statements belong to the arena; only the list is this method's. }
      on TGocciaSyntaxError do
      begin
        Statements.Free;
        // A `let` name held before this error came first, so that is the error to report, unless the source
        // already reads as a Module (as SettleDetectedModuleGoal judges it): there the name is the strict
        // reading's to report, and this reading's error stands as it did before the name was checked.
        if (FDeferredLetNameLine > 0) and not (FModuleSyntaxDetected or
           FAmbiguousTopLevelAwait or FTopLevelAwaitStatement) then
          RaiseLetAsLexicalBinding(FDeferredLetNameLine,
            FDeferredLetNameColumn);
        raise;
      end;
      else
      begin
        Statements.Free;
        raise;
      end;
    end;
  finally
    LeaveDirectEvalScope(OuterDirectEvalUsage);
    FStrictModeActive := SavedStrictModeActive;
    FStrictModeSourceActive := SavedStrictModeSourceActive;
  end;
end;

// SkipToRecordedGroupClose and CountArrowProbeToken stand here, above the
// arrow probe and its skips, because the compiler inlines a call only where
// the body was compiled before it.

// Called by a scan that records groups right after it passed an opening
// bracket (at FCurrent - 1). When the token list has recorded the group it
// opens, the cursor moves to the bracket that closes it, which the scan then
// passes as usual. The tokens between were scanned already and are paired up
// inside the group, so passing them one by one would change none of the
// scan's counts, its bracket stack below the group, or the tokens; only the
// scan's own stop tests could, and each caller steps over a group only where
// none of its stop tests can hold inside one, for the reason it gives at its
// call.
procedure TGocciaParser.SkipToRecordedGroupClose;
var
  CloseIndex: Integer;
begin
  CloseIndex := FTokens.GroupClose(FCurrent - 1);
  if CloseIndex > FCurrent then
    FCurrent := CloseIndex;
end;

procedure TGocciaParser.CountArrowProbeToken;
begin
  if Assigned(FCompileProfile) then
    FCompileProfile.Count(ccArrowProbeTokens);
end;

function TGocciaParser.IsArrowFunction: Boolean;
var
  SavedCurrent: Integer;
  SavedLexer: TGocciaLexerCheckpoint;
  ParenCount: Integer;
  CurrentType: TGocciaTokenType;
  LexError: Boolean;
  HasReturnType: Boolean;
  TypeStart, TypeEnd: Integer;
  ParameterStarts, HasTypeSyntax: Boolean;
begin
  // Probe the parenthesized group for an arrow, then rewind the parser cursor.
  // The tokens scanned here are kept for the real parse to reuse instead of
  // being re-lexed — unless the probe scanned a goal-sensitive token ('/' or a
  // template-tail '}'), in which case they are dropped and re-lexed under the
  // real goal (issue #808). Lexer errors inside the speculative probe only mean
  // "not an arrow" here; the real parse will re-run and report genuine errors.
  SavedCurrent := FCurrent;
  if Assigned(FLexer) then
    SavedLexer := FLexer.CreateCheckpoint;
  Result := False;
  LexError := False;
  HasReturnType := False;
  TypeStart := 0;
  TypeEnd := 0;

  try
    try
      // Look for pattern: () => or (id) => or (id, id) =>
      // We're already past the opening (
      ParenCount := 1;

      if Check(gttRightParen) then
      begin
        Advance;
        if CheckWithLexicalGoal(gttColon, glgInputElementDiv) then
        begin
          Advance;
          TypeStart := FCurrent;
          CollectTypeAnnotation(ARROW_RETURN_TYPE_TERMINATORS);
          TypeEnd := FCurrent;
          HasReturnType := True;
        end;
        Result := CheckWithLexicalGoal(gttArrow, glgInputElementDiv);
        if Result and HasReturnType and (FConditionalConsequentDepth > 0) then
          Result := ReturnTypedArrowClosesConsequents(TypeStart, TypeEnd);
        Exit;
      end;

      // Look for parameter list patterns. Check the depth before peeking so a
      // failed arrow probe does not lex the following expression token.
      // After `(a: T` or `(a? =`, which start no expression, a default that
      // cannot be skipped is still read as one, so that its own error is
      // reported where it stands.
      ParameterStarts := True;
      HasTypeSyntax := False;
      while ParenCount > 0 do
      begin
        CurrentType := PeekWithLexicalGoal(glgInputElementDiv).TokenType;
        if CurrentType = gttEOF then
          Break;
        CountArrowProbeToken;

        case CurrentType of
          gttLeftParen:
            Exit;
          gttRightParen:
            begin
              Dec(ParenCount);
              Advance;
            end;
          gttLeftBracket, gttLeftBrace:
            begin
              Advance;
              SkipDestructuringPattern;
              if CheckWithLexicalGoal(gttColon, glgInputElementDiv) then
              begin
                Advance;
                HasTypeSyntax := HasTypeSyntax or ParameterStarts;
                CollectTypeAnnotation([gttAssign, gttRightParen, gttComma]);
              end;
              if CheckWithLexicalGoal(gttAssign, glgInputElementDiv) then
              begin
                Advance;
                if not SkipArrowDefaultExpression then
                  Exit(HasTypeSyntax);
              end;
              ParameterStarts := CheckWithLexicalGoal(gttComma, glgInputElementDiv);
              if ParameterStarts then
                Advance;
            end;
          gttSpread:
            begin
              Advance;
              if IsIdentifierBindingToken(
                PeekWithLexicalGoal(glgInputElementDiv).TokenType) or
                 ((PeekWithLexicalGoal(glgInputElementDiv).TokenType = gttLet) and
                  EffectiveNonStrictModeEnabled) then
                Advance;
              if CheckWithLexicalGoal(gttColon, glgInputElementDiv) then
              begin
                Advance;
                CollectTypeAnnotation([gttRightParen, gttComma]);
              end;
            end;
          gttIdentifier, gttAs, gttFrom, gttStatic:
            begin
              Advance;
              if CheckWithLexicalGoal(gttQuestion, glgInputElementDiv) then
              begin
                Advance;
                HasTypeSyntax := HasTypeSyntax or (ParameterStarts and
                  CheckWithLexicalGoal(gttAssign, glgInputElementDiv));
              end;
              if CheckWithLexicalGoal(gttColon, glgInputElementDiv) then
              begin
                Advance;
                HasTypeSyntax := HasTypeSyntax or ParameterStarts;
                CollectTypeAnnotation([gttAssign, gttRightParen, gttComma]);
              end;
              if CheckWithLexicalGoal(gttAssign, glgInputElementDiv) then
              begin
                Advance;
                if not SkipArrowDefaultExpression then
                  Exit(HasTypeSyntax);
              end;
              ParameterStarts := CheckWithLexicalGoal(gttComma, glgInputElementDiv);
              if ParameterStarts then
                Advance;
            end;
          gttComma:
            Advance;
        else
          // If we hit anything else, it's probably not an arrow function
          Exit;
        end;
      end;

      if CheckWithLexicalGoal(gttColon, glgInputElementDiv) then
      begin
        Advance;
        TypeStart := FCurrent;
        CollectTypeAnnotation(ARROW_RETURN_TYPE_TERMINATORS);
        TypeEnd := FCurrent;
        HasReturnType := True;
      end;

      Result := CheckWithLexicalGoal(gttArrow, glgInputElementDiv);
      if Result and HasReturnType and (FConditionalConsequentDepth > 0) then
        Result := ReturnTypedArrowClosesConsequents(TypeStart, TypeEnd);
    except
      on E: TGocciaLexerError do
      begin
        LexError := True;
        Result := False;
      end;
    end;
  finally
    RewindTo(SavedCurrent);
    // Keep the probe's look-ahead tokens cached unless one of them is
    // goal-sensitive (a '/' or template-tail scanned under the probe's Div
    // goal), in which case drop them so the real parse re-lexes under the
    // correct goal (issue #808).
    if Assigned(FLexer) and
      (LexError or FLexer.HasGoalSensitiveTokenSince(SavedLexer.TokenCount)) then
      FLexer.RestoreCheckpoint(SavedLexer);
  end;
end;

// Inside a conditional's consequent, `(x) : y => z` reads two ways: an arrow
// with return type `y`, or the parenthesized consequent `(x)` followed by the
// conditional's own ':' and an alternate arrow `y => z`. ECMAScript has no
// return types, so `c ? (l) => ({ a: 1 }) : (l) => 2` (issue #1533) must take
// the second reading for the group `({ a: 1 })`.
//
// TypeScript's parser settles it in parseParenthesizedArrowFunctionExpression:
// with allowReturnTypeInArrowFunction false — set for a conditional's
// consequent and carried through its alternate, arrow bodies and assignment
// right-hand sides — it parses the return-typed arrow and its body, and keeps
// it only if a ':' follows. This mirrors that rule, scanning tokens instead of
// parsing, and extends it to nested consequents: the arrow reading needs one
// ':' for every consequent it sits in, the parenthesized reading one fewer. So
// with the cursor on the candidate's '=>', the arrow wins only if its body is
// followed by FConditionalConsequentDepth ':'-led branches. That keeps
// `a ? b ? c => ({ k: 1 }) : d => e : f` valid JavaScript, which TypeScript
// itself rejects.
//
// TypeScript also parses the return type exactly, while the probe collects it
// loosely up to the first '=>'. In `a ? (x) => ({}) : b ? (y) => 1 : 2` that
// "type" is `b ? (y)`: the alternate's own conditional. A '?' or ':' outside
// any bracket of a real type only comes from a conditional type, which pairs
// them, so a type whose top-level '?' and ':' do not pair up is the
// conditional's alternate and the arrow reading is rejected.
function TGocciaParser.ReturnTypedArrowClosesConsequents(
  const ATypeStart, ATypeEnd: Integer): Boolean;
var
  I, Depth, Questions, Colons: Integer;
begin
  Depth := 0;
  Questions := 0;
  Colons := 0;
  for I := ATypeStart to ATypeEnd - 1 do
    case FTokens[I].TokenType of
      gttLeftParen, gttLeftBracket, gttLeftBrace:
        Inc(Depth);
      gttRightParen, gttRightBracket, gttRightBrace:
        Dec(Depth);
      gttQuestion:
        if Depth = 0 then
          Inc(Questions);
      gttColon:
        if Depth = 0 then
          Inc(Colons);
    end;
  if Questions <> Colons then
    Exit(False);

  Advance; // '=>'
  SkipAssignmentExpressionForProbe; // the arrow's body
  for I := 1 to FConditionalConsequentDepth do
  begin
    if not CheckWithLexicalGoal(gttColon, glgInputElementDiv) then
      Exit(False);
    if I < FConditionalConsequentDepth then
    begin
      Advance; // ':'
      SkipAssignmentExpressionForProbe; // that conditional's alternate
    end;
  end;
  Result := True;
end;

// Skips one AssignmentExpression for a speculative probe, stopping before the
// first depth-0 token that ends it: ',' ';' an unbalanced closer, a ':' with no
// '?' of its own, or — after a complete operand — a token on a new line that
// cannot continue the expression (the automatic semicolon insertion boundary).
// A block arrow body is a brace group, so `=> { ... }` skips whole too.
//
// Type syntax outside every bracket is stepped over as the parse reads it, so
// that its ',', '?' and ':' end nothing: a call's, a value's or a `new`
// expression's type arguments, through the readers the parse uses; the type
// of an `as` or `satisfies` assertion, through the parse's own collector; and
// a generic arrow function's type parameters (#3475). `f<string, number>(x)`,
// `x as Map<string, number>` and `<A, B>(y: A) => y` are one operand each. The
// readers share one record of what each '<' opens, so a line of comparisons
// `a < b < c ...` is read once.
procedure TGocciaParser.SkipAssignmentExpressionForProbe;
var
  Depth, QuestionDepth: Integer;
  ScanState: TScanLexicalState;
  Token: TGocciaToken;
  CurrentType: TGocciaTokenType;
  // Whether the tokens since a `new` outside every bracket can still be its
  // callee, whose type arguments are a constructor's.
  InNewCallee: Boolean;
  // Whether the operand just stepped over is an asserted type, after which a
  // '<' is a comparison: no call follows an assertion.
  AfterAssertion: Boolean;
  Starts: TGocciaTypeArgumentStarts;

  // Whether a token on a new line can follow a complete operand within the
  // same expression: a binary, assignment or conditional operator, a call,
  // member access or tagged template. `is`, `as` and `satisfies` cannot:
  // ComparisonTail takes them only on the line of their left operand.
  function ContinuesExpression(const AToken: TGocciaToken): Boolean;
  begin
    case AToken.TokenType of
      gttNot, gttBitwiseNot, gttTypeof, gttVoid, gttDelete, gttNew, gttSpread:
        Result := False;
      gttLeftParen, gttLeftBracket, gttDot, gttOptionalChaining,
      gttTemplate, gttTemplateHead:
        Result := True;
    else
      Result := TokenRequiresFollowingOperand(AToken.TokenType);
    end;
  end;

  // The type arguments at the cursor, if the parse reads its '<' as theirs.
  function SkipTypeArguments: Boolean;
  var
    TypeArguments: TGocciaTypeRangeArray;
    Instantiation: Boolean;
  begin
    if not Assigned(Starts) then
      Starts := TGocciaTypeArgumentStarts.Create;
    if InNewCallee then
      Result := TryCollectNewExpressionTypeArguments(TypeArguments, Starts)
    else
      Result := TryCollectCallExpressionTypeArguments(TypeArguments,
        Instantiation, False, Starts);
  end;

  // The type parameters of a generic arrow function at the cursor, where an
  // operand starts, as Primary reads them (SkipToGenericArrowParameters), up
  // to the '(' of its parameters.
  function SkipTypeParameters: Boolean;
  var
    SavedCurrent: Integer;
    SavedLexer: TGocciaLexerCheckpoint;
  begin
    SavedCurrent := FCurrent;
    if Assigned(FLexer) then
      SavedLexer := FLexer.CreateCheckpoint;
    Result := (CollectGenericParameters(False) <> '') and
      CheckWithLexicalGoal(gttLeftParen, glgInputElementDiv);
    if not Result then
    begin
      RewindTo(SavedCurrent);
      if Assigned(FLexer) then
        FLexer.RestoreCheckpoint(SavedLexer);
    end;
  end;

  // From the `as` or `satisfies` at the cursor over the type it asserts, as
  // TryParseTypeAssertion reads it. False where the type collector reports
  // an error; a lexer error goes on to the probe, which restores the lexer.
  function SkipAssertedType: Boolean;
  var
    IsAs: Boolean;
  begin
    IsAs := Peek.TokenType = gttAs;
    Advance;
    if IsAs and Check(gttConst) then
    begin
      Advance;
      Exit(True);
    end;
    try
      Result := CollectTypeAnnotationTokens(ASSERTED_TYPE_TERMINATORS,
        KEYWORD_IS, KEYWORD_SATISFIES, False, True, '', False) <> '';
    except
      on E: TGocciaLexerError do
        raise;
      on E: TGocciaSyntaxError do
        Result := False;
    end;
  end;

begin
  Depth := 0;
  QuestionDepth := 0;
  InNewCallee := False;
  AfterAssertion := False;
  Starts := nil;
  InitScanLexicalState(ScanState);
  ScanState.RecordsGroups := True;
  try
    while True do
    begin
      if ScanState.NeedsOperand then
        Token := PeekWithLexicalGoal(glgInputElementRegExp)
      else
        Token := PeekWithLexicalGoal(glgInputElementDiv);
      CurrentType := Token.TokenType;
      if CurrentType = gttEOF then
        Exit;
      CountArrowProbeToken;

      if Depth = 0 then
      begin
        case CurrentType of
          gttComma, gttSemicolon, gttRightParen, gttRightBracket, gttRightBrace:
            Exit;
          gttQuestion:
            Inc(QuestionDepth);
          gttColon:
            begin
              if QuestionDepth = 0 then
                Exit;
              Dec(QuestionDepth);
            end;
        end;
        if not ScanState.NeedsOperand and HasLineTerminatorBetween(Previous, Token) and
           not ContinuesExpression(Token) then
          Exit;

        if ScanState.NeedsOperand and (CurrentType = gttLess) and
           SkipTypeParameters then
        begin
          InNewCallee := False;
          Continue;
        end;
        if not ScanState.NeedsOperand then
        begin
          // After an asserted type or a postfix `++` or `--` a '<' stays a
          // comparison here, as it did before this scan read type arguments:
          // `x as any < b, c > (d)` and `x++ < b, c > (d)` end at the ','.
          if (CurrentType = gttLess) and not AfterAssertion and
             not (Previous.TokenType in [gttIncrement, gttDecrement]) and
             SkipTypeArguments then
          begin
            // A template after a constructor's type arguments is still its
            // callee's, `new A<B>`t`()`.
            InNewCallee := InNewCallee and
              (PeekWithLexicalGoal(glgInputElementDiv).TokenType in
               [gttTemplate, gttTemplateHead]);
            ScanState.NeedsOperand := False;
            ScanState.PreviousWasCompleteOperand := True;
            Continue;
          end;
          if ((CurrentType = gttAs) or
              ((CurrentType = gttIdentifier) and
               (Token.Lexeme = KEYWORD_SATISFIES))) and
             not HasLineTerminatorBetween(Previous, Token) then
          begin
            if not SkipAssertedType then
              Exit;
            InNewCallee := False;
            AfterAssertion := True;
            ScanState.NeedsOperand := False;
            ScanState.PreviousWasCompleteOperand := True;
            Continue;
          end;
        end;
        AfterAssertion := False;

        // `new`, then the name or the group it constructs, members and
        // templates, until its arguments or anything else. A '.' right after
        // `new` is `new.target`, which constructs nothing.
        case CurrentType of
          gttNew:
            InNewCallee := True;
          gttDot:
            InNewCallee := InNewCallee and (Previous.TokenType <> gttNew);
          gttHash, gttLeftBracket, gttTemplate, gttTemplateHead:
            ;
          gttLeftParen:
            InNewCallee := InNewCallee and (Previous.TokenType = gttNew);
        else
          InNewCallee := InNewCallee and
            (IsIdentifierNameToken(CurrentType) or
             (CurrentType in [gttThis, gttSuper])) and
            (Previous.TokenType in [gttNew, gttDot, gttHash]);
        end;
      end;

      if CurrentType in [gttTemplateHead, gttTemplate] then
      begin
        SkipTemplateLiteral;
        FinishScanTemplate(ScanState);
        Continue;
      end;

      case CurrentType of
        gttLeftParen, gttLeftBracket, gttLeftBrace:
          Inc(Depth);
        gttRightParen, gttRightBracket, gttRightBrace:
          Dec(Depth);
      end;
      AdvanceScanLexicalState(ScanState, CurrentType);
      Advance;
      // Every test that ends the skip is made at depth 0, and a group whose
      // brackets pair up inside it stays above that.
      if CurrentType in [gttLeftParen, gttLeftBracket, gttLeftBrace] then
        SkipToRecordedGroupClose;
    end;
  finally
    EndScanLexicalState(ScanState);
    Starts.Free;
  end;
end;

{ Type annotation helpers (Types as Comments) }

// Whether a token can stand on its own as a type operand — a type name, or a
// literal type. Two of these in a row with nothing between them is not a type.
// `from` lexes as a keyword and still names a type: `let x: from`.
function IsTypeOperandToken(const AToken: TGocciaToken): Boolean;
begin
  Result := AToken.TokenType in [gttIdentifier, gttFrom, gttString, gttNumber,
    gttBigInt, gttTrue, gttFalse, gttNull, gttThis];
end;

function TypeOperatorContinuesType(const AToken: TGocciaToken): Boolean;
  forward;

// Keywords that begin a statement or a prefix expression operand rather than
// continuing a preceding operand or complete type. Shared by
// SkipTypeExpression and ValidateTypeSyntaxTokens.
function IsStatementKeywordToken(const ATokenType: TGocciaTokenType): Boolean;
begin
  case ATokenType of
    gttConst, gttLet, gttVar, gttClass, gttEnum, gttFunction, gttReturn,
    gttIf, gttElse, gttFor, gttWhile, gttDo, gttSwitch, gttCase, gttDefault,
    gttBreak, gttContinue, gttThrow, gttTry, gttCatch, gttFinally,
    gttImport, gttExport, gttWith, gttDelete, gttSuper, gttTypeof, gttVoid,
    gttNew:
      Result := True;
  else
    Result := False;
  end;
end;

// Whether a preceding token in a type can take a '<...>' type argument list
// (as opposed to starting a relational '<' comparison).
function TokenTakesTypeArguments(const AToken: TGocciaToken;
  const AOpenerFollowsImport: Boolean): Boolean;
begin
  case AToken.TokenType of
    gttRightBracket, gttRightBrace, gttGreater, gttRightShift,
    gttUnsignedRightShift, gttNumber, gttBigInt, gttString, gttTemplate,
    gttTemplateTail, gttTrue, gttFalse, gttNull, gttVoid, gttThis:
      Result := False;
    // An import type takes type arguments after its ')': `import("m")<T>`.
    gttRightParen:
      Result := AOpenerFollowsImport;
    // `intrinsic` is a keyword only as the whole body of a type alias; as a
    // type name it takes type arguments like any other.
    gttIdentifier:
      Result := (AToken.Lexeme = KEYWORD_INTRINSIC) or
        not IsPrimitiveTypeName(AToken.Lexeme);
  else
    Result := True;
  end;
end;

// Whether an identifier token is one of the four prefix type operators that
// always take a type operand (`keyof`, `readonly`, `infer`, `unique`) unless
// it acts as a member name, queried entity or type predicate target.
function IsPrefixTypeOperatorWord(const AToken: TGocciaToken): Boolean;
begin
  Result := (AToken.TokenType = gttIdentifier) and
    ((AToken.Lexeme = KEYWORD_KEYOF) or
     (AToken.Lexeme = KEYWORD_READONLY) or
     (AToken.Lexeme = KEYWORD_INFER) or
     (AToken.Lexeme = KEYWORD_UNIQUE));
end;

// Whether AToken is one of the three type parameter modifiers (`in`, `const`,
// `out`).
function IsTypeParameterModifierToken(const AToken: TGocciaToken): Boolean;
begin
  Result := (AToken.TokenType in [gttIn, gttConst]) or
    ((AToken.TokenType = gttIdentifier) and (AToken.Lexeme = KEYWORD_OUT));
end;

// Whether AToken can be the target of a type predicate (`x is T`, `this is T`,
// `asserts x`, `asserts this`).
function TGocciaParser.IsPredicateTargetToken(
  const AToken: TGocciaToken): Boolean;
begin
  Result := IsIdentifierBindingToken(AToken.TokenType) or
    (AToken.TokenType in [gttThis, gttLet]);
end;

// Whether FTokens[ATokenIndex] is a member name after '.' (`ns.keyof`,
// `Shapes.default`) or the queried entity name after `typeof` (`typeof is`,
// `typeof this`, other than `typeof import(...)`), so it acts as a name
// whatever it spells.
function TGocciaParser.IsTypeEntityOrMemberName(const ATokenIndex,
  ATypeStartIndex: Integer): Boolean;
var
  BeforeIndex: Integer;
  BeforeToken, Token: TGocciaToken;
begin
  if ATokenIndex <= ATypeStartIndex then
    Exit(False);
  BeforeIndex := ATokenIndex - 1;
  BeforeToken := FTokens[BeforeIndex];
  Token := FTokens[ATokenIndex];
  Result := ((BeforeToken.TokenType = gttDot) or
             ((BeforeToken.TokenType = gttTypeof) and
              (Token.TokenType <> gttImport) and
              not ((BeforeIndex > ATypeStartIndex) and
                   (FTokens[BeforeIndex - 1].TokenType = gttDot)))) and
    IsIdentifierNameToken(Token.TokenType);
end;

// Whether FTokens[ATokenIndex] sits at the start of a return type: after '=>'
// of a function or constructor type, or after '):' of a function, method,
// arrow, call or construct signature (not the ':' of a conditional type whose
// true branch ends in ')', such as `T extends U ? (A) : keyof is`).
// When the caller's bracket stack already matched CloseParenIndex to its '(',
// pass ACloseParenIndex and AOpenParenIndex to avoid scanning back.
function TGocciaParser.IsReturnTypeStart(const ATokenIndex,
  ATypeStartIndex: Integer; const ACloseParenIndex,
  AOpenParenIndex: Integer): Boolean;
var
  ColonIndex, CloseParenIndex, OpenParenIndex, ParenDepth: Integer;
  BeforeParenIndex, MemberNameIndex, BeforeMemberIndex: Integer;
  BeforeParen, MemberToken, PrecedingToken: TGocciaToken;
begin
  if ATokenIndex <= 0 then
    Exit(False);
  ColonIndex := ATokenIndex - 1;
  if FTokens[ColonIndex].TokenType = gttArrow then
    Exit(True);
  CloseParenIndex := ColonIndex - 1;
  if (CloseParenIndex < 0) or
     (FTokens[ColonIndex].TokenType <> gttColon) or
     (FTokens[CloseParenIndex].TokenType <> gttRightParen) then
    Exit(False);
  // Immediately after the '):' that opened this collected return type.
  if ATokenIndex = ATypeStartIndex then
    Exit(True);

  // Inside a collected type or skipped declaration, match the ')' back to its
  // '(' to tell a signature's '):' apart from a conditional type's
  // `T extends U ? (A) : B`.
  if (CloseParenIndex = ACloseParenIndex) and
     (AOpenParenIndex >= ATypeStartIndex) then
  begin
    OpenParenIndex := AOpenParenIndex;
    ParenDepth := 0;
  end
  else
  begin
    ParenDepth := 1;
    OpenParenIndex := CloseParenIndex - 1;
    while (OpenParenIndex >= ATypeStartIndex) and (ParenDepth > 0) do
    begin
      case FTokens[OpenParenIndex].TokenType of
        gttRightParen: Inc(ParenDepth);
        gttLeftParen: Dec(ParenDepth);
      end;
      if ParenDepth > 0 then
        Dec(OpenParenIndex);
    end;
  end;
  if (ParenDepth <> 0) or (OpenParenIndex <= ATypeStartIndex) then
    Exit(False);

  BeforeParenIndex := OpenParenIndex - 1;
  BeforeParen := FTokens[BeforeParenIndex];
  if BeforeParen.TokenType in [gttBitwiseOr, gttBitwiseAnd, gttArrow,
     gttExtends, gttColon, gttAssign, gttLeftParen, gttLeftBracket] then
    Exit(False);

  // `T extends U ? (A) : B` vs an optional method signature `m?(x): B`.
  if BeforeParen.TokenType = gttQuestion then
  begin
    MemberNameIndex := BeforeParenIndex - 1;
    BeforeMemberIndex := MemberNameIndex - 1;
    if BeforeMemberIndex < ATypeStartIndex then
      Exit(False);
    MemberToken := FTokens[MemberNameIndex];
    if not (IsIdentifierNameToken(MemberToken.TokenType) or
            (MemberToken.TokenType in [gttString, gttNumber,
              gttRightBracket])) then
      Exit(False);
    PrecedingToken := FTokens[BeforeMemberIndex];
    Exit((PrecedingToken.TokenType in [gttLeftBrace, gttSemicolon,
            gttComma]) or
         (HasLineTerminatorBetween(PrecedingToken, MemberToken) and
          (PrecedingToken.TokenType <> gttExtends)));
  end;

  // `T extends U ? import("m") : B` or `T extends U ? keyof (A) : B` vs a
  // signature named `import` or `keyof`.
  if (BeforeParen.TokenType in [gttImport, gttTypeof]) or
     IsPrefixTypeOperatorWord(BeforeParen) then
  begin
    BeforeMemberIndex := BeforeParenIndex - 1;
    if BeforeMemberIndex < ATypeStartIndex then
      Exit(False);
    PrecedingToken := FTokens[BeforeMemberIndex];
    Exit(not (PrecedingToken.TokenType in [gttQuestion, gttBitwiseOr,
      gttBitwiseAnd, gttArrow, gttExtends, gttColon, gttAssign, gttLeftParen,
      gttLeftBracket]));
  end;

  Result := True;
end;

// Whether FTokens[ATokenIndex] is the target of an `asserts` predicate on the
// same line (`asserts unique`, `asserts keyof is string`, `asserts asserts`),
// so it acts as a parameter name rather than an operator. `asserts is` is
// excluded because TypeScript parses it as the predicate `asserts` + `is`.
function TGocciaParser.IsAssertsTarget(const ATokenIndex,
  ATypeStartIndex: Integer): Boolean;
var
  AssertsIndex: Integer;
  AssertsToken, TargetToken: TGocciaToken;
begin
  AssertsIndex := ATokenIndex - 1;
  if AssertsIndex < ATypeStartIndex then
    Exit(False);
  AssertsToken := FTokens[AssertsIndex];
  TargetToken := FTokens[ATokenIndex];
  if (AssertsToken.TokenType <> gttIdentifier) or
     (AssertsToken.Lexeme <> KEYWORD_ASSERTS) then
    Exit(False);
  if HasLineTerminatorBetween(AssertsToken, TargetToken) then
    Exit(False);
  if not IsPredicateTargetToken(TargetToken) then
    Exit(False);
  if (TargetToken.TokenType = gttIdentifier) and
     (TargetToken.Lexeme = KEYWORD_IS) then
    Exit(False);
  if IsTypeEntityOrMemberName(AssertsIndex, ATypeStartIndex) then
    Exit(False);
  // In `asserts asserts`, the second `asserts` is the target of the first, not
  // a second `asserts` keyword.
  if (AssertsIndex > ATypeStartIndex) and
     (FTokens[AssertsIndex - 1].TokenType = gttIdentifier) and
     (FTokens[AssertsIndex - 1].Lexeme = KEYWORD_ASSERTS) and
     not HasLineTerminatorBetween(FTokens[AssertsIndex - 1], AssertsToken) and
     not IsTypeEntityOrMemberName(AssertsIndex - 1, ATypeStartIndex) then
    Exit(False);
  Result := True;
end;

// Whether FTokens[ATokenIndex] is the target of a `<name> is <type>` predicate
// at the start of a return type (`(keyof: unknown) => keyof is string`,
// `m(readonly: unknown): readonly is string`, `m(asserts: unknown): asserts is T`).
function TGocciaParser.IsReturnTypePredicateTarget(const ATokenIndex,
  ATypeStartIndex: Integer; const ANext: TGocciaToken;
  const ACloseParenIndex, AOpenParenIndex: Integer): Boolean;
var
  Token: TGocciaToken;
begin
  if not Assigned(ANext) or (ATokenIndex < ATypeStartIndex) then
    Exit(False);
  Token := FTokens[ATokenIndex];
  Result := (ANext.TokenType = gttIdentifier) and
    (ANext.Lexeme = KEYWORD_IS) and
    not HasLineTerminatorBetween(Token, ANext) and
    IsPredicateTargetToken(Token) and
    IsReturnTypeStart(ATokenIndex, ATypeStartIndex, ACloseParenIndex,
      AOpenParenIndex);
end;

// Whether FTokens[ATokenIndex] (`in`) is the `in` of a mapped type's key
// (`[K in T]`).
function TGocciaParser.IsMappedTypeIn(const ATokenIndex,
  ATypeStartIndex: Integer): Boolean;
var
  KeyIndex, BracketIndex: Integer;
begin
  KeyIndex := ATokenIndex - 1;
  BracketIndex := KeyIndex - 1;
  Result := (BracketIndex >= ATypeStartIndex) and
    (FTokens[ATokenIndex].TokenType = gttIn) and
    (FTokens[BracketIndex].TokenType = gttLeftBracket) and
    IsIdentifierNameToken(FTokens[KeyIndex].TokenType);
end;

// Whether FTokens[ATokenIndex] (`in`, `const`, `out`) acts as a type parameter
// modifier before ANext on the same line inside a type parameter list.
function TGocciaParser.IsTypeParameterModifier(const ATokenIndex,
  ATypeStartIndex: Integer; const ANext: TGocciaToken;
  const AInTypeParameters: Boolean): Boolean;
var
  BeforeToken, Token: TGocciaToken;
begin
  if not AInTypeParameters or (ATokenIndex <= ATypeStartIndex) or
     not Assigned(ANext) then
    Exit(False);
  Token := FTokens[ATokenIndex];
  if not IsTypeParameterModifierToken(Token) then
    Exit(False);
  if HasLineTerminatorBetween(Token, ANext) then
    Exit(False);
  if not (IsTypeParameterModifierToken(ANext) or
          IsIdentifierBindingToken(ANext.TokenType)) then
    Exit(False);
  BeforeToken := FTokens[ATokenIndex - 1];
  // The list starts at its '<', or at the '<<' that opens it with the type
  // arguments it is in: `Array<<const T>(x: T) => T>`.
  Result := (BeforeToken.TokenType in [gttLess, gttLeftShift, gttComma]) or
    (IsTypeParameterModifierToken(BeforeToken) and
     not HasLineTerminatorBetween(BeforeToken, Token));
end;

// Whether `abstract` at ATokenIndex sits where a whole type starts (or begins
// an object type's same-line `abstract new()` construct signature), so a
// following `new` forms an abstract constructor type rather than a separate
// `new` expression or class member after a type named `abstract`
// (`keyof abstract` / `new Number(1)`).
function TGocciaParser.CanStartAbstractConstructorType(const ATokenIndex,
  ATypeStartIndex: Integer; const ANext: TGocciaToken;
  const ACloseParenIndex, AOpenParenIndex: Integer): Boolean;
var
  BeforeIndex: Integer;
  BeforeToken, AbstractToken: TGocciaToken;
begin
  if ATokenIndex = ATypeStartIndex then
    Exit(True);
  BeforeIndex := ATokenIndex - 1;
  BeforeToken := FTokens[BeforeIndex];
  case BeforeToken.TokenType of
    gttLeftParen, gttLeftBracket, gttLess, gttComma, gttColon, gttAssign,
    gttArrow, gttExtends, gttQuestion, gttTemplateHead, gttTemplateMiddle:
      Result := True;
    gttIn:
      Result := IsMappedTypeIn(BeforeIndex, ATypeStartIndex);
    gttAs:
      Result := TypeTokenExpectsOperand(BeforeIndex, ATypeStartIndex,
        FTokens[ATokenIndex], False, ACloseParenIndex, AOpenParenIndex);
    gttLeftBrace, gttSemicolon:
      Result := not HasLineTerminatorBetween(FTokens[ATokenIndex], ANext);
    gttIdentifier:
      begin
        AbstractToken := FTokens[ATokenIndex];
        if BeforeToken.Lexeme = KEYWORD_IS then
          Result := TypeTokenExpectsOperand(BeforeIndex, ATypeStartIndex,
            AbstractToken, False, ACloseParenIndex, AOpenParenIndex)
        else
          Result := not IsPrefixTypeOperatorWord(BeforeToken) and
            HasLineTerminatorBetween(BeforeToken, AbstractToken) and
            not HasLineTerminatorBetween(AbstractToken, ANext);
      end;
  else
    AbstractToken := FTokens[ATokenIndex];
    Result := not (BeforeToken.TokenType in [gttDot, gttTypeof, gttNew,
        gttImport, gttBitwiseOr, gttBitwiseAnd]) and
      HasLineTerminatorBetween(BeforeToken, AbstractToken) and
      not HasLineTerminatorBetween(AbstractToken, ANext);
  end;
end;

// Shared core of TypeTokenExpectsOperand and TypeTokenEndsType once the caller
// has ruled out entity/member names and `asserts` targets.
function TGocciaParser.TypeTokenExpectsOperandCore(const ATokenIndex,
  ATypeStartIndex: Integer; const ANext: TGocciaToken;
  const AInTypeParameters: Boolean;
  const ACloseParenIndex, AOpenParenIndex: Integer): Boolean;
var
  BeforeIndex: Integer;
  BeforeToken, PreviousToken: TGocciaToken;
begin
  if IsReturnTypePredicateTarget(ATokenIndex, ATypeStartIndex, ANext,
       ACloseParenIndex, AOpenParenIndex) then
    Exit(False);

  PreviousToken := FTokens[ATokenIndex];
  case PreviousToken.TokenType of
    gttBitwiseOr, gttBitwiseAnd, gttArrow, gttExtends, gttQuestion, gttColon,
    gttTypeof, gttNew, gttImport:
      Result := True;
    gttIn:
      Result := IsMappedTypeIn(ATokenIndex, ATypeStartIndex) or
        IsTypeParameterModifier(ATokenIndex, ATypeStartIndex, ANext,
          AInTypeParameters);
    gttConst:
      Result := IsTypeParameterModifier(ATokenIndex, ATypeStartIndex, ANext,
        AInTypeParameters);
    gttDot:
      Result := Assigned(ANext) and IsIdentifierNameToken(ANext.TokenType);
    gttAs:
      begin
        BeforeIndex := ATokenIndex - 1;
        if BeforeIndex < ATypeStartIndex then
          Result := False
        else if FTokens[BeforeIndex].TokenType = gttAs then
          Result := IsTypeEntityOrMemberName(BeforeIndex, ATypeStartIndex)
        else
          Result := TypeTokenEndsType(BeforeIndex, ATypeStartIndex,
            PreviousToken, True, False, ACloseParenIndex, AOpenParenIndex);
      end;
    gttIdentifier:
      if IsPrefixTypeOperatorWord(PreviousToken) then
        Result := True
      else if PreviousToken.Lexeme = KEYWORD_ABSTRACT then
        Result := Assigned(ANext) and (ANext.TokenType = gttNew) and
          CanStartAbstractConstructorType(ATokenIndex, ATypeStartIndex, ANext,
            ACloseParenIndex, AOpenParenIndex)
      else if PreviousToken.Lexeme = KEYWORD_OUT then
        Result := IsTypeParameterModifier(ATokenIndex, ATypeStartIndex, ANext,
          AInTypeParameters)
      else if PreviousToken.Lexeme = KEYWORD_IS then
      begin
        BeforeIndex := ATokenIndex - 1;
        if BeforeIndex < ATypeStartIndex then
          Result := False
        else
        begin
          BeforeToken := FTokens[BeforeIndex];
          Result := IsPredicateTargetToken(BeforeToken) and
            not IsTypeEntityOrMemberName(BeforeIndex, ATypeStartIndex) and
            (IsAssertsTarget(BeforeIndex, ATypeStartIndex) or
             (not HasLineTerminatorBetween(BeforeToken, PreviousToken) and
              (IsReturnTypeStart(BeforeIndex, ATypeStartIndex,
                 ACloseParenIndex, AOpenParenIndex) or
               (BeforeToken.TokenType <> gttIdentifier) or
               (not IsPrefixTypeOperatorWord(BeforeToken) and
                (BeforeToken.Lexeme <> KEYWORD_ASSERTS)))));
        end;
      end
      else if PreviousToken.Lexeme = KEYWORD_ASSERTS then
        Result := Assigned(ANext) and
          not HasLineTerminatorBetween(PreviousToken, ANext) and
          IsPredicateTargetToken(ANext)
      else
        Result := False;
  else
    Result := False;
  end;
end;

// Whether FTokens[ATokenIndex] still expects a following type operand before
// ANext, so the type is not yet complete. TypeScript's contextual type words
// act as names or operators depending on position, so the type collectors,
// ValidateTypeSyntaxTokens and SkipUntilSemicolon share this single rule to
// agree on where a type ends.
function TGocciaParser.TypeTokenExpectsOperand(const ATokenIndex,
  ATypeStartIndex: Integer; const ANext: TGocciaToken;
  const AInTypeParameters: Boolean;
  const ACloseParenIndex, AOpenParenIndex: Integer): Boolean;
begin
  if (ATokenIndex < ATypeStartIndex) or
     IsTypeEntityOrMemberName(ATokenIndex, ATypeStartIndex) or
     IsAssertsTarget(ATokenIndex, ATypeStartIndex) then
    Exit(False);
  Result := TypeTokenExpectsOperandCore(ATokenIndex, ATypeStartIndex, ANext,
    AInTypeParameters, ACloseParenIndex, AOpenParenIndex);
end;

// Whether FTokens[ATokenIndex] ends a complete type before ANext.
// AClosedTypeArguments tells a closing '>' of type arguments (`Array<T>`) apart
// from type parameters (`<T>(x: T) => T`).
function TGocciaParser.TypeTokenEndsType(const ATokenIndex,
  ATypeStartIndex: Integer; const ANext: TGocciaToken;
  const AClosedTypeArguments, AInTypeParameters: Boolean;
  const ACloseParenIndex, AOpenParenIndex: Integer): Boolean;
var
  PreviousToken: TGocciaToken;
begin
  if ATokenIndex < ATypeStartIndex then
    Exit(False);
  if IsTypeEntityOrMemberName(ATokenIndex, ATypeStartIndex) or
     IsAssertsTarget(ATokenIndex, ATypeStartIndex) then
    Exit(True);
  if TypeTokenExpectsOperandCore(ATokenIndex, ATypeStartIndex, ANext,
       AInTypeParameters, ACloseParenIndex, AOpenParenIndex) then
    Exit(False);
  PreviousToken := FTokens[ATokenIndex];
  Result := IsTypeOperandToken(PreviousToken) or
    (PreviousToken.TokenType in [gttVoid, gttAs, gttIn, gttConst,
      gttRightParen, gttRightBracket, gttRightBrace, gttTemplate,
      gttTemplateTail]) or
    ((PreviousToken.TokenType in [gttGreater, gttRightShift,
       gttUnsignedRightShift]) and AClosedTypeArguments);
end;

// Whether a trailing '.' continues across a line break to the word on the next
// line under ASI (false when no word follows or the next line starts its own
// statement, such as `typeof shapes.` / `let unit = 2`).
function TGocciaParser.DotContinuesAcrossLineBreak(
  const ALexicalGoal: TGocciaLexicalGoal): Boolean;
begin
  Result := IsIdentifierNameToken(Peek.TokenType) and
    not NextLineStartsStatementAfterDot(ALexicalGoal);
end;

// Whether FTokens[ATokenIndex] is a name whose constraint's `extends` may
// start the next line: the name after `infer`, as TypeScript's
// tryParseConstraintOfInferType reads it, or a type parameter's, after the
// '<' or ',' of its list or a modifier (`in`, `out`, `const`), as
// parseTypeParameter reads it. Neither tests for a line break.
function TGocciaParser.TakesConstraintAcrossLineBreak(const ATokenIndex,
  ATypeStartIndex: Integer): Boolean;
var
  Before: TGocciaToken;
begin
  if ATokenIndex < 1 then
    Exit(False);
  Before := FTokens[ATokenIndex - 1];
  Result := (Before.TokenType in [gttLess, gttLeftShift, gttComma, gttIn,
      gttConst]) or
    ((Before.TokenType = gttIdentifier) and
     ((Before.Lexeme = KEYWORD_INFER) or (Before.Lexeme = KEYWORD_OUT)));
end;

// Whether FTokens[ATokenIndex] is the '>' that closes a generic function or
// constructor type's type parameters, `<T>` where a type starts: its
// parameter list follows on the next line too, as TypeScript's
// parseFunctionOrConstructorType requires the '(' whatever comes between.
// Scans back only when a line break follows such a '>' before a '('.
function TGocciaParser.ClosesLeadingTypeParameters(const ATokenIndex,
  ATypeStartIndex: Integer): Boolean;
var
  Angles, Groups, I: Integer;
begin
  Result := False;
  if FTokens[ATokenIndex].TokenType <> gttGreater then
    Exit;
  Angles := 0;
  Groups := 0;
  for I := ATokenIndex downto ATypeStartIndex do
    case FTokens[I].TokenType of
      gttRightParen, gttRightBracket, gttRightBrace:
        Inc(Groups);
      gttLeftParen, gttLeftBracket, gttLeftBrace:
        if Groups = 0 then
          Exit
        else
          Dec(Groups);
      gttGreater:
        if Groups = 0 then
          Inc(Angles);
      gttLess:
        if Groups = 0 then
        begin
          Dec(Angles);
          if Angles = 0 then
            Exit((I = ATypeStartIndex) or
              (FTokens[I - 1].TokenType in [gttBitwiseOr, gttBitwiseAnd,
                gttArrow, gttColon, gttQuestion, gttNew, gttExtends,
                gttLess, gttComma, gttAs]));
        end;
    end;
end;

// Whether a type continues across a line break between FTokens[ATokenIndex] and
// Peek under ASI. Both CollectTypeAnnotationTokens and SkipUntilSemicolon ask
// this single rule:
// - no token of the type has been read yet (ATokenIndex < ATypeStartIndex), so
//   the line break sits right after the token that opened the type position
//   (`:`, `as`, `satisfies`, `=`, `<`);
// - FTokens[ATokenIndex] still expects Peek as its operand
//   (TypeTokenExpectsOperand), except a trailing '.' whose next line starts a
//   statement of its own (`typeof shapes.` / `let unit = 2`);
// - Peek is an infix type operator (`|`, `&`, `=>`, `?`, `:`), or
//   `is` continuing an `asserts` predicate target across the line break;
//   `extends` continues only the name of an `infer` or a type parameter
//   (TakesConstraintAcrossLineBreak): TypeScript starts no conditional type
//   at an `extends` after a line break, so under ASI `p: number` and then
//   `extends = 1` are two class members;
// - Peek is a leading '.' that qualifies FTokens[ATokenIndex]: a name or
//   keyword (other than `true`, `false`, `null`, `void` and `this` when
//   standing as whole types rather than entity or member names), or the ')' of
//   an import type (`import("m")`), which AClosesImportType marks.
function TGocciaParser.TypeContinuesAcrossLineBreak(const ATokenIndex,
  ATypeStartIndex: Integer; const AClosesImportType: Boolean;
  const ALexicalGoal: TGocciaLexicalGoal): Boolean;
var
  PreviousToken: TGocciaToken;
begin
  if ATokenIndex < ATypeStartIndex then
    Exit(True);
  PreviousToken := FTokens[ATokenIndex];
  if PreviousToken.TokenType = gttDot then
    Exit(DotContinuesAcrossLineBreak(ALexicalGoal));
  Result := TypeTokenExpectsOperand(ATokenIndex, ATypeStartIndex, Peek) or
    // The sign of a negative literal type takes its number on the next line,
    // as nextTokenIsNumericOrBigIntLiteral reads it with no line break test.
    ((PreviousToken.TokenType = gttMinus) and
     (Peek.TokenType in [gttNumber, gttBigInt])) or
    ((Peek.TokenType = gttLeftParen) and
     ClosesLeadingTypeParameters(ATokenIndex, ATypeStartIndex)) or
    (TypeOperatorContinuesType(Peek) and
     ((Peek.TokenType <> gttExtends) or
      TakesConstraintAcrossLineBreak(ATokenIndex, ATypeStartIndex))) or
    ((Peek.TokenType = gttIdentifier) and (Peek.Lexeme = KEYWORD_IS) and
     IsAssertsTarget(ATokenIndex, ATypeStartIndex)) or
    ((Peek.TokenType = gttDot) and
     ((IsIdentifierNameToken(PreviousToken.TokenType) and
       (IsTypeEntityOrMemberName(ATokenIndex, ATypeStartIndex) or
        not (PreviousToken.TokenType in [gttTrue, gttFalse, gttNull, gttVoid,
          gttThis]))) or
      ((PreviousToken.TokenType = gttRightParen) and AClosesImportType)));
end;

// Whether the `[` at ABracketIndex opens an index signature (`[key: T]`) or a
// mapped type (`[K in T]`) rather than a computed property key. Shared by
// TryGetTypeExpressionStopTokens and IsFunctionTypeParameterList so every
// scanner classifies `[name :` and `[name in` the same way. Never raises.
function TGocciaParser.IsIndexOrMappedMemberStart(const ABracketIndex,
  ALastIndex: Integer): Boolean;
begin
  Result := (ABracketIndex >= 0) and
    (ABracketIndex + 2 <= ALastIndex) and
    (ABracketIndex + 2 < FTokens.Count) and
    (FTokens[ABracketIndex].TokenType = gttLeftBracket) and
    IsIdentifierNameToken(FTokens[ABracketIndex + 1].TokenType) and
    (FTokens[ABracketIndex + 2].TokenType in [gttColon, gttIn]);
end;

function TypeAngleOpenCount(const ATokenType: TGocciaTokenType): Integer;
begin
  case ATokenType of
    gttLess:
      Result := 1;
    gttLeftShift:
      Result := LEFT_SHIFT_ANGLE_COUNT;
  else
    Result := 0;
  end;
end;

function TypeAngleCloseCount(const ATokenType: TGocciaTokenType): Integer;
begin
  case ATokenType of
    gttGreater, gttGreaterEqual:
      Result := 1;
    gttRightShift, gttRightShiftAssign:
      Result := RIGHT_SHIFT_ANGLE_COUNT;
    gttUnsignedRightShift, gttUnsignedRightShiftAssign:
      Result := UNSIGNED_RIGHT_SHIFT_ANGLE_COUNT;
  else
    Result := 0;
  end;
end;

procedure TGocciaParser.TTypeBracketStack.Initialize;
begin
  Items := nil;
  Count := 0;
  AngleDepth := 0;
  LastClosedParenOpenIndex := -1;
  LastClosedParenCloseIndex := -1;
  LastClosedTypeArguments := False;
end;

procedure TGocciaParser.TTypeBracketStack.Open(const ABracket: TTypeBracketKind;
  const ATokenIndex: Integer);
const
  INITIAL_TYPE_BRACKET_STACK_CAPACITY = 16;
var
  NewCapacity: Integer;
begin
  if Count = Length(Items) then
  begin
    if Count = 0 then
      NewCapacity := INITIAL_TYPE_BRACKET_STACK_CAPACITY
    else
      NewCapacity := Count + Count;
    SetLength(Items, NewCapacity);
  end;
  Items[Count].Kind := ABracket;
  Items[Count].TokenIndex := ATokenIndex;
  if ABracket in [tbkTypeArguments, tbkTypeParameters] then
  begin
    if Count > 0 then
      Items[Count].AngleRun := Items[Count - 1].AngleRun + 1
    else
      Items[Count].AngleRun := 1;
    Inc(AngleDepth);
  end
  else
    Items[Count].AngleRun := 0;
  Inc(Count);
end;

procedure TGocciaParser.TTypeBracketStack.OpenAngles(
  const ATokenType: TGocciaTokenType; const ATokenIndex: Integer;
  const AFirstAsArguments: Boolean);
var
  I, OpenCount: Integer;
begin
  OpenCount := TypeAngleOpenCount(ATokenType);
  for I := 1 to OpenCount do
  begin
    if (I = 1) and AFirstAsArguments then
      Open(tbkTypeArguments, ATokenIndex)
    else
      Open(tbkTypeParameters, ATokenIndex);
  end;
end;

// Closes the top open bracket only when it belongs to ABrackets; returns False
// on an empty stack or a closer of the wrong kind. Callers must not ignore
// False: leaving Count > 0 on a stray or mismatched closer prevents top-level
// terminators from firing and would silently swallow the rest of the file.
function TGocciaParser.TTypeBracketStack.Close(
  const ABrackets: TTypeBracketKinds; const ATokenIndex: Integer): Boolean;
begin
  if (Count = 0) or not (Items[Count - 1].Kind in ABrackets) then
    Exit(False);
  Dec(Count);
  if (Items[Count].Kind = tbkParenthesis) and (ATokenIndex >= 0) then
  begin
    LastClosedParenOpenIndex := Items[Count].TokenIndex;
    LastClosedParenCloseIndex := ATokenIndex;
  end;
  Result := True;
end;

// Closes exactly ACount consecutive angle brackets at the top of the stack,
// as a '>', '>>' or '>>>' does, and reports whether the last closed list was
// a type argument list. Returns False if fewer than ACount angle brackets sit
// on top of the stack; never pops a non-angle bracket.
function TGocciaParser.TTypeBracketStack.CloseAngles(
  const ACount: Integer; out AClosedTypeArguments: Boolean): Boolean;
var
  I: Integer;
begin
  AClosedTypeArguments := False;
  if OpenAngleRun < ACount then
    Exit(False);
  for I := 1 to ACount do
  begin
    Dec(Count);
    AClosedTypeArguments := Items[Count].Kind = tbkTypeArguments;
    Dec(AngleDepth);
  end;
  Result := True;
end;

// Applies one type-syntax token to the bracket stack. Returns False when a
// closing bracket does not match the top open bracket (or when more '>'
// closers appear than open angle brackets at the top of the stack).
// Committed callers raise on False and on EOF with Count > 0, and speculative
// probes stop without raising so an unbalanced closer can never leave Count
// stuck above 0 and silently swallow the rest of the file.
function TGocciaParser.TTypeBracketStack.StepToken(
  const ATokenType: TGocciaTokenType; const ATokenIndex: Integer;
  const AAllowLeftShiftOpen, AOpenAnglesAsArguments: Boolean): Boolean;
begin
  Result := True;
  LastClosedTypeArguments := False;
  case ATokenType of
    gttLeftParen:
      Open(tbkParenthesis, ATokenIndex);
    gttRightParen:
      Result := Close([tbkParenthesis], ATokenIndex);
    gttLeftBracket:
      Open(tbkBracket, ATokenIndex);
    gttRightBracket:
      Result := Close([tbkBracket], ATokenIndex);
    gttLeftBrace:
      Open(tbkBraceKey, ATokenIndex);
    gttTemplateHead, gttTemplateMiddle:
      Open(tbkSubstitution, ATokenIndex);
    gttRightBrace:
      Result := Close([tbkBraceKey, tbkBraceType, tbkSubstitution], ATokenIndex);
    gttLess:
      OpenAngles(ATokenType, ATokenIndex, AOpenAnglesAsArguments);
    gttLeftShift:
      if AAllowLeftShiftOpen then
        OpenAngles(ATokenType, ATokenIndex, AOpenAnglesAsArguments);
    gttGreater, gttRightShift, gttUnsignedRightShift:
      Result := CloseAngles(TypeAngleCloseCount(ATokenType),
        LastClosedTypeArguments);
    gttColon:
      if InObjectType then
        SetMemberTypeOpen(True);
    gttSemicolon, gttComma:
      if InObjectType then
        SetMemberTypeOpen(False);
  end;
end;

function TGocciaParser.TTypeBracketStack.OpenAngleRun: Integer;
begin
  if Count = 0 then
    Result := 0
  else
    Result := Items[Count - 1].AngleRun;
end;

function TGocciaParser.TTypeBracketStack.HasTop: Boolean;
begin
  Result := Count > 0;
end;

function TGocciaParser.TTypeBracketStack.Top: TTypeBracketKind;
begin
  Result := Items[Count - 1].Kind;
end;

function TGocciaParser.TTypeBracketStack.TopTokenIndex: Integer;
begin
  Result := Items[Count - 1].TokenIndex;
end;

function TGocciaParser.TTypeBracketStack.InObjectType: Boolean;
begin
  Result := (Count > 0) and
    (Items[Count - 1].Kind in [tbkBraceKey, tbkBraceType]);
end;

function TGocciaParser.TTypeBracketStack.InMemberType: Boolean;
begin
  Result := (Count > 0) and (Items[Count - 1].Kind = tbkBraceType);
end;

procedure TGocciaParser.TTypeBracketStack.SetMemberTypeOpen(
  const AOpen: Boolean);
begin
  if InObjectType then
  begin
    if AOpen then
      Items[Count - 1].Kind := tbkBraceType
    else
      Items[Count - 1].Kind := tbkBraceKey;
  end;
end;

// The `/`, `/=` or regular expression at the cursor, in a type. One not
// scanned yet (SlashGivenBack) is read as an operator.
procedure TGocciaParser.RaiseSlashNotTypeSyntax;
var
  Line, Column: Integer;
  TokenType: TGocciaTokenType;
  Lexeme: string;
begin
  if AsksAsOperator(FCurrent) then
    TokenType := ScanAsOperator(FCurrent, Line, Column)
  else
  begin
    TokenType := Peek.TokenType;
    Line := Peek.StartLine;
    Column := Peek.Column;
  end;
  if TokenType = gttSlashAssign then
    Lexeme := '/='
  else
    Lexeme := '/';
  raise TGocciaSyntaxError.Create(
    Format('"%s" is not valid type syntax', [Lexeme]),
    Line, Column, FFileName, FSourceLines, SSuggestTypeSyntaxOperator);
end;

// The operator at the cursor after the complete type that runs from
// AStartIndex to APreviousIndex. A type that is one word, such as `number`, is
// named; any other is not, since its last token is not the whole type
// (`A | B`, `Math.PI`, `keyof T`).
procedure TGocciaParser.RaiseOperatorAfterType(const AStartIndex,
  APreviousIndex: Integer);
var
  Previous: TGocciaToken;
begin
  Previous := FTokens[APreviousIndex];
  if (APreviousIndex = AStartIndex) and
     IsIdentifierNameToken(Previous.TokenType) then
    raise TGocciaSyntaxError.Create(
      Format('Unexpected "%s" after the type "%s"',
        [Peek.Lexeme, Previous.Lexeme]),
      CursorLine, CursorColumn, FFileName, FSourceLines,
      SSuggestOperatorAfterType);
  raise TGocciaSyntaxError.Create(
    Format('Unexpected "%s" after a type', [Peek.Lexeme]),
    CursorLine, CursorColumn, FFileName, FSourceLines,
    SSuggestOperatorAfterType);
end;

procedure TGocciaParser.RaiseUnexpectedTypeBracket(const AToken: TGocciaToken);
begin
  raise TGocciaSyntaxError.Create(
    Format('Unexpected "%s" in type syntax', [AToken.Lexeme]),
    AToken.StartLine, AToken.Column, FFileName, FSourceLines,
    SSuggestMatchTypeBrackets);
end;

// A '<<' in a type that opens no generic function type. When the look at it
// stopped at the limit on nesting, ReadsGenericFunctionTypeHead has recorded
// that, and the error names the limit instead of the shift operator.
procedure TGocciaParser.RaiseLeftShiftNotTypeSyntax(const AToken: TGocciaToken;
  const ATokenIndex: Integer);
begin
  if FGenericFunctionTypeHeadLimitFor = ATokenIndex then
    raise TGocciaSyntaxError.Create(
      Format('"<<" nests at most %d deep at the start of a type argument list',
        [MAX_GENERIC_FUNCTION_TYPE_HEAD_NESTING]),
      AToken.StartLine, AToken.Column, FFileName, FSourceLines,
      SSuggestGenericFunctionTypeNesting);
  raise TGocciaSyntaxError.Create(
    Format('"%s" is not valid type syntax', [AToken.Lexeme]),
    AToken.StartLine, AToken.Column, FFileName, FSourceLines,
    SSuggestTypeSyntaxOperator);
end;

procedure TGocciaParser.RaiseUnclosedTypeBracket(const AToken: TGocciaToken);
begin
  raise TGocciaSyntaxError.Create(
    Format('Unclosed "%s" in type syntax', [AToken.Lexeme]),
    AToken.StartLine, AToken.Column, FFileName, FSourceLines,
    SSuggestMatchTypeBrackets);
end;

procedure TGocciaParser.CheckUnclosedTypeBracket(
  const AStack: TTypeBracketStack);
var
  OpenIndex: Integer;
begin
  if AStack.Count = 0 then
    Exit;
  OpenIndex := AStack.TopTokenIndex;
  Assert((OpenIndex >= 0) and (OpenIndex < FTokens.Count));
  RaiseUnclosedTypeBracket(FTokens[OpenIndex]);
end;

// Resets an object type member back to key position after a line break that
// follows a complete member type, unless the next token continues that type.
// Shared by every lexing type scanner and ValidateTypeSyntaxTokens.
procedure TGocciaParser.UpdateTypeObjectMemberBoundary(
  var AStack: TTypeBracketStack; const APreviousIndex,
  ATypeStartIndex: Integer; const ACurrent: TGocciaToken);
begin
  if not AStack.InMemberType or (APreviousIndex < ATypeStartIndex) then
    Exit;
  if not HasLineTerminatorBetween(FTokens[APreviousIndex], ACurrent) then
    Exit;
  if not TypeTokenEndsType(APreviousIndex, ATypeStartIndex, ACurrent,
       AStack.LastClosedTypeArguments, False,
       AStack.LastClosedParenCloseIndex,
       AStack.LastClosedParenOpenIndex) then
    Exit;
  if TypeOperatorContinuesType(ACurrent) or (ACurrent.TokenType = gttDot) or
     ((ACurrent.TokenType = gttIdentifier) and
      (ACurrent.Lexeme = KEYWORD_IS) and
      IsAssertsTarget(APreviousIndex, ATypeStartIndex)) then
    Exit;
  AStack.SetMemberTypeOpen(False);
end;

// Recognises the two places inside type syntax that hold an expression rather
// than a type: a computed property key (`[expr]` at member-key position inside
// an object type or object binding pattern, excluding index signatures, mapped
// types and empty `[]`) and a parameter or destructuring default (`= expr`
// directly inside `(...)`, `[...]` or `{...}`, never `<T = DefaultType>` or a
// top-level `=`). Returns the tokens that end the expression at depth 0.
// Never raises.
function TGocciaParser.TryGetTypeExpressionStopTokens(
  const AStack: TTypeBracketStack; const AIndex, ALastIndex: Integer;
  const AUseLexer: Boolean; out AStopTokens: TTypeTokenSet): Boolean;
var
  TokenType: TGocciaTokenType;
  NextGoal: TGocciaLexicalGoal;
begin
  Result := False;
  AStopTokens := [];
  if (AIndex < 0) or (AIndex >= FTokens.Count) then
    Exit;
  if (not AUseLexer) and (AIndex > ALastIndex) then
    Exit;

  TokenType := FTokens[AIndex].TokenType;
  if (TokenType = gttLeftBracket) and AStack.InObjectType and
     not AStack.InMemberType then
  begin
    if AUseLexer then
    begin
      EnsureToken(AIndex + 1, glgInputElementRegExp);
      if (AIndex + 1 >= FTokens.Count) or
         (FTokens[AIndex + 1].TokenType = gttRightBracket) then
        Exit;
      if IsIdentifierNameToken(FTokens[AIndex + 1].TokenType) then
      begin
        if TokenExpectsFollowingOperand(gttLeftBracket,
             FTokens[AIndex + 1].TokenType) then
          NextGoal := glgInputElementRegExp
        else
          NextGoal := glgInputElementDiv;
        EnsureToken(AIndex + 2, NextGoal);
        if IsIndexOrMappedMemberStart(AIndex, FTokens.Count - 1) then
          Exit;
      end;
    end
    else
    begin
      if (AIndex + 1 > ALastIndex) or (AIndex + 1 >= FTokens.Count) or
         (FTokens[AIndex + 1].TokenType = gttRightBracket) then
        Exit;
      if IsIndexOrMappedMemberStart(AIndex, ALastIndex) then
        Exit;
    end;
    AStopTokens := [gttRightBracket];
    Exit(True);
  end;

  if (TokenType = gttAssign) and AStack.HasTop then
  begin
    case AStack.Top of
      tbkParenthesis:
        begin
          AStopTokens := [gttComma, gttRightParen];
          Exit(True);
        end;
      tbkBracket:
        begin
          AStopTokens := [gttComma, gttRightBracket];
          Exit(True);
        end;
      tbkBraceKey, tbkBraceType:
        begin
          AStopTokens := [gttComma, gttRightBrace];
          Exit(True);
        end;
    end;
  end;
end;

// Probes whether '<' at AIndex opens call-site, instantiation or constructor
// type arguments (`id<A, B>(x)`, `id<A, B>`, `new Map<K, V>()`) inside an
// expression stepped over by SkipTypeExpression, delegating to the parser's
// own type-argument probes. Never raises.
function TGocciaParser.TrySkipTypeExpressionCallTypeArguments(
  var AIndex: Integer; const ALastIndex: Integer;
  const AUseLexer, AAfterNew: Boolean;
  const AStarts: TGocciaTypeArgumentStarts): Boolean;
var
  SavedCurrent: Integer;
  SavedLexer: TGocciaLexerCheckpoint;
  DummyRanges: TGocciaTypeRangeArray;
  Matched, Instantiation: Boolean;
begin
  Result := False;
  if (AIndex < 0) or (AIndex >= FTokens.Count) or
     (FTokens[AIndex].TokenType <> gttLess) then
    Exit;
  if (not AUseLexer) and (AIndex > ALastIndex) then
    Exit;

  SavedCurrent := FCurrent;
  if (not AUseLexer) and Assigned(FLexer) then
    SavedLexer := FLexer.CreateCheckpoint;
  FCurrent := AIndex;
  try
    if AAfterNew then
      Matched := TryCollectNewExpressionTypeArguments(DummyRanges,
        AStarts)
    else
      Matched := TryCollectCallExpressionTypeArguments(DummyRanges,
        Instantiation, False, AStarts);
    if Matched and (AUseLexer or (FCurrent <= ALastIndex + 1)) then
    begin
      AIndex := FCurrent;
      Result := True;
    end;
  finally
    if not AUseLexer then
    begin
      FCurrent := SavedCurrent;
      if (not Result) and Assigned(FLexer) then
        FLexer.RestoreCheckpoint(SavedLexer);
    end
    else if not Result then
      FCurrent := AIndex;
  end;
end;

// Steps AIndex over an expression inside type syntax (a computed key after '['
// or a parameter/destructuring default after '=') until a token in AStopTokens
// at expression bracket depth 0, leaving AIndex on that stop token (or EOF /
// past ALastIndex). When AUseLexer is True, tokens are lexed operand-aware so
// '/' divides or starts a regular expression as JavaScript does and template
// literals are skipped whole. Relational and shift operators are not counted
// as type brackets; type argument/parameter lists of `as`/`satisfies`, arrow
// return types, generic arrows, and call/`new` type arguments are balanced on
// LocalStack so their ',' does not end a default.
//
// ACheckMode selects expression-level checking:
// - tecmSkip: step only (no expression errors; raises only on bracket errors
//   when ARaiseOnBracketError is True).
// - tecmValidate: committed validation (raises on unmatched/unclosed brackets,
//   adjacent operands, unparenthesized arrows after binary/unary operators,
//   assignments after unparenthesized assertions, and stray top-level ':').
// - tecmProbeKey: speculative computed-key check for IsFunctionTypeParameterList
//   (returns False on any of those conditions; never raises).
// Stages of a top-level function or constructor type header inside
// CollectTypeAnnotationTokens and SkipTypeExpression, used to distinguish a
// function or constructor type's own `=>` from an enclosing arrow function's
// `=>`.
type
  TGocciaFunctionTypeStage = (
    ftsNone,
    ftsExpectType,
    ftsAfterAbstract,
    ftsAfterAsserts,
    ftsAfterAssertsTarget,
    ftsAfterPredicateTarget,
    ftsAfterNew,
    ftsInTypeParameters,
    ftsAfterTypeParameters,
    ftsInFunctionParameters,
    ftsInParenthesizedOrFunctionParameters,
    ftsExpectArrow,
    ftsMaybeExpectArrow
  );

procedure StepFunctionTypeStage(var AStage: TGocciaFunctionTypeStage;
  var AParenthesizedGroupStart, AParenthesizedGroupEnd: Integer;
  const AToken: TGocciaToken; const ATokenIndex: Integer;
  const AWasAtTopLevel, ANowAtTopLevel, AIsMemberName,
  AHasLineTerminatorBefore, AOpenedConditionalQuestion,
  AClosedConditionalColon: Boolean);
var
  TokenType: TGocciaTokenType;
begin
  TokenType := AToken.TokenType;
  if AWasAtTopLevel then
  begin
    if AIsMemberName then
      AStage := ftsNone
    else
      case TokenType of
        gttLeftParen:
          if AStage = ftsExpectType then
          begin
            AParenthesizedGroupStart := ATokenIndex;
            AStage := ftsInParenthesizedOrFunctionParameters;
          end
          else if AStage in [ftsAfterNew, ftsAfterTypeParameters] then
            AStage := ftsInFunctionParameters
          else
            AStage := ftsNone;
        gttLess:
          if AStage in [ftsExpectType, ftsAfterNew] then
            AStage := ftsInTypeParameters
          else
            AStage := ftsNone;
        gttArrow, gttExtends:
          AStage := ftsExpectType;
        gttQuestion:
          if AOpenedConditionalQuestion then
            AStage := ftsExpectType
          else
            AStage := ftsNone;
        gttColon:
          if AClosedConditionalColon then
            AStage := ftsExpectType
          else
            AStage := ftsNone;
        gttNew:
          if AStage in [ftsExpectType, ftsAfterAbstract] then
            AStage := ftsAfterNew
          else
            AStage := ftsNone;
        gttThis:
          if AStage = ftsExpectType then
            AStage := ftsAfterPredicateTarget
          else if (AStage = ftsAfterAsserts) and
                  not AHasLineTerminatorBefore then
            AStage := ftsAfterAssertsTarget
          else
            AStage := ftsNone;
        gttIdentifier:
          // TypeScript allows a line break before `is` after `asserts x`,
          // while a plain `x is T` predicate requires `is` on `x`'s line.
          if (AStage = ftsAfterAssertsTarget) and
             (AToken.Lexeme = KEYWORD_IS) then
            AStage := ftsExpectType
          else if (AStage in [ftsAfterPredicateTarget, ftsAfterAbstract,
              ftsAfterAsserts]) and
             (AToken.Lexeme = KEYWORD_IS) and
             not AHasLineTerminatorBefore then
            AStage := ftsExpectType
          else if (AStage = ftsExpectType) and
                  (AToken.Lexeme = KEYWORD_ABSTRACT) then
            AStage := ftsAfterAbstract
          else if (AStage = ftsExpectType) and
                  (AToken.Lexeme = KEYWORD_ASSERTS) then
            AStage := ftsAfterAsserts
          else if AStage = ftsExpectType then
            AStage := ftsAfterPredicateTarget
          else if (AStage = ftsAfterAsserts) and
                  not AHasLineTerminatorBefore then
            AStage := ftsAfterAssertsTarget
          else
            AStage := ftsNone;
        gttAs, gttFrom, gttStatic, gttLet:
          if AStage = ftsExpectType then
            AStage := ftsAfterPredicateTarget
          else if (AStage = ftsAfterAsserts) and
                  not AHasLineTerminatorBefore then
            AStage := ftsAfterAssertsTarget
          else
            AStage := ftsNone;
      else
        AStage := ftsNone;
      end;
  end
  else if ANowAtTopLevel then
  begin
    case AStage of
      ftsInTypeParameters:
        if TokenType in [gttGreater, gttRightShift, gttUnsignedRightShift] then
          AStage := ftsAfterTypeParameters
        else
          AStage := ftsNone;
      ftsInFunctionParameters:
        if TokenType = gttRightParen then
          AStage := ftsExpectArrow
        else
          AStage := ftsNone;
      ftsInParenthesizedOrFunctionParameters:
        if TokenType = gttRightParen then
        begin
          AParenthesizedGroupEnd := ATokenIndex;
          AStage := ftsMaybeExpectArrow;
        end
        else
          AStage := ftsNone;
    else
      AStage := ftsNone;
    end;
  end;
end;

function TGocciaParser.SkipTypeExpression(var AIndex: Integer;
  const ALastIndex: Integer; const AStopTokens: TTypeTokenSet;
  const AUseLexer: Boolean; const ACheckMode: TTypeExpressionCheckMode;
  const ARaiseOnBracketError: Boolean; const AArrowProbe: Boolean): Boolean;
type
  TConditionalScanUnitKind = (
    csukOtherTypeToken,
    csukIdentifier,
    csukAsyncIdentifier,
    csukParenthesizedGroup,
    csukBracketOrBraceGroup,
    csukLess,
    csukGreater,
    csukExtends,
    csukAllowedInAnglesOnly,
    csukArrow,
    csukQuestion,
    csukColon,
    csukDisallowedInType
  );
  TConditionalScanUnit = record
    Kind: TConditionalScanUnitKind;
    StartOffset: Integer;
    TokenIndex: Integer;
    // Of a group: where the first bracket opened in it closes, or -1.
    FirstInnerClose: Integer;
    // Of an arrow: see ArrowBelongsToFunctionType.
    BelongsToFunctionType: Boolean;
    AngleCount: Integer;
    PreviousWasCloseParenthesis: Boolean;
  end;
const
  INITIAL_CONDITIONAL_UNIT_CAPACITY = 32;
var
  LocalStack: TTypeBracketStack;
  QuestionDepth, FailedAsyncGenericUntil, CloseIndex: Integer;
  AssertionPendingExtends, AssertionOpenConditionals: Integer;
  ReturnPendingExtends, ReturnOpenConditionals: Integer;
  ReturnParenStart, ReturnParenEnd: Integer;
  NeedsOperand, WasNeedsOperand, InAssertionType, InReturnType: Boolean;
  WasInReturnType, WasAtTopLevel: Boolean;
  OpenedReturnConditionalQuestion, ClosedReturnConditionalColon: Boolean;
  ContinuesReturnFunctionType: Boolean;
  InClassHeader, InFunctionHeader, InNewCallee: Boolean;
  CanStartArrowExpression, ClosedAngleTypeArguments: Boolean;
  JustClosedParenthesisAtTop, PreviousWasDot: Boolean;
  TopParenFollowedImport, JustClosedImportParen: Boolean;
  ReturnTypeStage: TGocciaFunctionTypeStage;
  ReturnTypeTableBuilt: Boolean;
  ReturnTypeArrowColons: THashMap<Integer, Integer>;
  LocalTypeArgumentStarts: TGocciaTypeArgumentStarts;
  ActiveTypeArgumentStarts: TGocciaTypeArgumentStarts;
  Token, PreviousToken, BeforePreviousToken: TGocciaToken;
  TokenType: TGocciaTokenType;
  Goal: TGocciaLexicalGoal;
  ScanState: TScanLexicalState;

  function FailExpression(const AMessage, ASuggestion: string;
    const AToken: TGocciaToken): Boolean;
  begin
    if ACheckMode = tecmValidate then
      raise TGocciaSyntaxError.Create(AMessage, AToken.StartLine, AToken.Column,
        FFileName, FSourceLines, ASuggestion);
    Result := ACheckMode <> tecmProbeKey;
  end;

  function CanOpenTypeAnglesAfterPrevious: Boolean;
  begin
    if not Assigned(PreviousToken) then
      Exit(True);
    if HasLineTerminatorBetween(PreviousToken, Token) then
      Exit(InReturnType and (PreviousToken.TokenType in [gttColon, gttBitwiseOr,
        gttBitwiseAnd]));
    if Assigned(BeforePreviousToken) and
       (BeforePreviousToken.TokenType = gttDot) then
      Exit(True);
    Result := TokenTakesTypeArguments(PreviousToken, JustClosedImportParen);
  end;

  function EndsAssertionType: Boolean;
  begin
    if TokenType in ASSIGNMENT_OPERATOR_TOKENS then
      Exit(True);
    case TokenType of
      gttPlus, gttStar, gttSlash, gttPercent, gttPower,
      gttLessEqual, gttGreater, gttGreaterEqual,
      gttLeftShift, gttRightShift, gttUnsignedRightShift,
      gttEqual, gttNotEqual, gttLooseEqual, gttLooseNotEqual,
      gttAnd, gttOr, gttNullishCoalescing, gttBitwiseXor,
      gttInstanceof, gttIn, gttArrow:
        Result := True;
      gttMinus:
        Result := Assigned(PreviousToken) and
          not (PreviousToken.TokenType in [gttAs, gttBitwiseOr, gttBitwiseAnd,
            gttQuestion, gttColon, gttExtends]) and
          not ((PreviousToken.TokenType = gttIdentifier) and
               (PreviousToken.Lexeme = KEYWORD_SATISFIES));
    else
      Result := False;
    end;
  end;

  function PreviousIsContextualPrefixOperator: Boolean;
  var
    PreviousWasMember: Boolean;
  begin
    if not Assigned(PreviousToken) or
       (PreviousToken.TokenType <> gttIdentifier) then
      Exit(False);
    PreviousWasMember := Assigned(BeforePreviousToken) and
      (BeforePreviousToken.TokenType in [gttDot, gttOptionalChaining, gttHash]);
    if PreviousWasMember then
      Exit(False);
    if (PreviousToken.Lexeme = KEYWORD_ASYNC) and
       not HasLineTerminatorBetween(PreviousToken, Token) and
       (TokenType in [gttIdentifier, gttFunction, gttLeftParen, gttLess]) then
      Exit(True);
    if PreviousToken.Lexeme = KEYWORD_AWAIT then
      Exit(True);
    if (PreviousToken.Lexeme = KEYWORD_YIELD) and
       not HasLineTerminatorBetween(PreviousToken, Token) then
      Exit(True);
    Result := False;
  end;

  function StartsNewExpressionOperand: Boolean;
  begin
    Result := IsTypeOperandToken(Token) or
      (TokenType in [gttRegex, gttLeftBrace]) or
      IsStatementKeywordToken(TokenType);
  end;

  function IsInfixContextualKeyword: Boolean;
  begin
    Result := (TokenType = gttIdentifier) and
      not HasLineTerminatorBetween(PreviousToken, Token) and
      ((Token.Lexeme = KEYWORD_IS) or (Token.Lexeme = KEYWORD_SATISFIES));
  end;

  // Probes whether '<' immediately after `async` opens a generic arrow type
  // parameter list (`async <T = number>(y: T) => y`) rather than a relational
  // comparison (`async < b`). Never raises; FailedAsyncGenericUntil bounds
  // repeated failing probes over a run of `async <` to O(N) total work.
  function AsyncLessOpensTypeParameters(const ALessIndex: Integer): Boolean;
  var
    ScanIndex, AngleDepth, BracketDepth, SavedCurrent: Integer;
    SavedLexer: TGocciaLexerCheckpoint;
    ProbeToken: TGocciaToken;
    ProbeType: TGocciaTokenType;
    ProbeGoal: TGocciaLexicalGoal;
    ProbeState: TScanLexicalState;
    LexError: Boolean;
  begin
    Result := False;
    if ALessIndex <= FailedAsyncGenericUntil then
      Exit;
    SavedCurrent := FCurrent;
    if AUseLexer and Assigned(FLexer) then
      SavedLexer := FLexer.CreateCheckpoint;
    LexError := False;
    ScanIndex := ALessIndex + 1;
    AngleDepth := 1;
    BracketDepth := 0;
    if AUseLexer then
      InitScanLexicalState(ProbeState);
    try
      try
        while AngleDepth > 0 do
        begin
          if AUseLexer then
          begin
            FCurrent := ScanIndex;
            if ProbeState.NeedsOperand then
              ProbeGoal := glgInputElementRegExp
            else
              ProbeGoal := glgInputElementDiv;
            ProbeToken := PeekWithLexicalGoal(ProbeGoal);
            if ProbeToken.TokenType = gttEOF then
              Break;
          end
          else
          begin
            if (ScanIndex > ALastIndex) or (ScanIndex >= FTokens.Count) then
              Break;
            ProbeToken := FTokens[ScanIndex];
          end;
          ProbeType := ProbeToken.TokenType;
          if AUseLexer and (ProbeType in [gttTemplate, gttTemplateHead]) then
          begin
            FCurrent := ScanIndex;
            SkipTemplateLiteral;
            ScanIndex := FCurrent;
            FinishScanTemplate(ProbeState);
            Continue;
          end;
          if (not AUseLexer) and
             (ProbeType in [gttTemplateHead, gttTemplateMiddle]) then
          begin
            Inc(BracketDepth);
            Inc(ScanIndex);
            Continue;
          end;
          case ProbeType of
            gttLeftParen, gttLeftBracket, gttLeftBrace:
              Inc(BracketDepth);
            gttRightParen, gttRightBracket, gttRightBrace:
              begin
                Dec(BracketDepth);
                if BracketDepth < 0 then
                  Break;
              end;
            gttLess:
              if BracketDepth = 0 then
                Inc(AngleDepth, TypeAngleOpenCount(ProbeType));
            gttGreater, gttRightShift, gttUnsignedRightShift:
              if BracketDepth = 0 then
                Dec(AngleDepth, TypeAngleCloseCount(ProbeType));
            gttSemicolon:
              if BracketDepth = 0 then
                Break;
          end;
          if AUseLexer then
            AdvanceScanLexicalState(ProbeState, ProbeType);
          Inc(ScanIndex);
        end;
        if (AngleDepth = 0) and (BracketDepth = 0) then
        begin
          if AUseLexer then
          begin
            FCurrent := ScanIndex;
            Result := PeekWithLexicalGoal(glgInputElementDiv).TokenType =
              gttLeftParen;
          end
          else
            Result := (ScanIndex <= ALastIndex) and
              (ScanIndex < FTokens.Count) and
              (FTokens[ScanIndex].TokenType = gttLeftParen);
        end
        else if AngleDepth > 0 then
          FailedAsyncGenericUntil := ScanIndex;
      except
        on E: TGocciaLexerError do
        begin
          LexError := True;
          Result := False;
        end;
      end;
    finally
      if AUseLexer then
        EndScanLexicalState(ProbeState);
      FCurrent := SavedCurrent;
      if AUseLexer and Assigned(FLexer) and
         (LexError or FLexer.HasGoalSensitiveTokenSince(SavedLexer.TokenCount)) then
        FLexer.RestoreCheckpoint(SavedLexer);
    end;
  end;

  // Computes, in one linear forward scan plus one backward pass over the
  // remaining top-level units of this expression, how many unmatched
  // conditional colons follow each candidate `): <return type> =>` colon.
  // Called lazily at most once per SkipTypeExpression invocation so nested or
  // repeated conditionals stay O(N) overall. Never raises.
  procedure BuildConditionalReturnTypeTable(const AStartIndex: Integer);
  var
    Units: array of TConditionalScanUnit;
    UnitCount, ScanIndex, Depth, OpenReturnAngles, SavedCurrent: Integer;
    OpenAssertionAngles, ProbeAssertionPendingExtends,
      ProbeAssertionOpenConditionals: Integer;
    PendingReturnExtends, OpenReturnConditionals: Integer;
    UnmatchedColons, ClosestArrow, ArrowColons: Integer;
    TypeConditionalColons, TypeConditionalQuestions, TypeCloseAngles: Integer;
    OpeningAngles, ClosingAngles: Integer;
    UnitIndex: Integer;
    SavedLexer: TGocciaLexerCheckpoint;
    ProbeToken, NextProbeToken, PreviousProbeToken: TGocciaToken;
    ProbeType, PreviousProbeType: TGocciaTokenType;
    PreviousProbeWasInfer, ProbeInAssertion, ProbeInNewCallee: Boolean;
    ProbeNeedsOperand: Boolean;
    ProbeTypeArgumentStarts: TGocciaTypeArgumentStarts;
    ProbeGoal: TGocciaLexicalGoal;
    ProbeState: TScanLexicalState;
    PreviousWasCloseParenthesis, InPotentialReturnType, LexError: Boolean;
    TypeArrowFollows: Boolean;
    UnitKind: TConditionalScanUnitKind;

    // Whether an arrow after the last unit belongs to a function type, so that
    // the arrow function's own '=>' would have to follow that type's result. As
    // in TypeScript the first tokens of the group before it decide, so a group
    // costs the same however long it is. Asked while the scan stands on the
    // arrow: the tokens it reads are gone once the lexer is put back.
    function ArrowBelongsToFunctionType: Boolean;
    var
      First, Next: Integer;
    begin
      if (UnitCount = 0) or
         (Units[UnitCount - 1].Kind <> csukParenthesizedGroup) then
        Exit(False);
      First := Units[UnitCount - 1].TokenIndex + 1;
      case FTokens[First].TokenType of
        gttRightParen, gttSpread:
          Exit(True);
        gttLeftBracket, gttLeftBrace:
          begin
            Next := FTokens.GroupClose(First);
            if Next < 0 then
              Next := Units[UnitCount - 1].FirstInnerClose;
            if Next < 0 then
              Exit(False);
          end;
      else
        if not (IsIdentifierBindingToken(FTokens[First].TokenType) or
           (FTokens[First].TokenType in [gttLet, gttThis])) then
          Exit(False);
        Next := First;
      end;
      Result := FTokens[Next + 1].TokenType in [gttRightParen, gttColon,
        gttComma, gttQuestion, gttAssign];
    end;

    procedure AppendUnit(const AKind: TConditionalScanUnitKind;
      const AStartOffset: Integer; const AAngleCount: Integer = 0;
      const APreviousWasCloseParenthesis: Boolean = False);
    var
      NewCapacity: Integer;
    begin
      if UnitCount = Length(Units) then
      begin
        if UnitCount = 0 then
          NewCapacity := INITIAL_CONDITIONAL_UNIT_CAPACITY
        else
          NewCapacity := UnitCount + UnitCount;
        SetLength(Units, NewCapacity);
      end;
      Units[UnitCount].Kind := AKind;
      Units[UnitCount].StartOffset := AStartOffset;
      Units[UnitCount].TokenIndex := ScanIndex;
      Units[UnitCount].FirstInnerClose := -1;
      Units[UnitCount].BelongsToFunctionType := (AKind = csukArrow) and
        ArrowBelongsToFunctionType;
      Units[UnitCount].AngleCount := AAngleCount;
      Units[UnitCount].PreviousWasCloseParenthesis := APreviousWasCloseParenthesis;
      Inc(UnitCount);
    end;

    // Called right after the scan passed an opening bracket. Nothing between
    // the brackets of a recorded group adds a unit or ends the scan, so the
    // bracket that closes it comes next.
    procedure StepToRecordedClose;
    var
      CloseIndex: Integer;
    begin
      if not AUseLexer then
        Exit;
      CloseIndex := FTokens.GroupClose(ScanIndex - 1);
      if CloseIndex > ScanIndex then
        ScanIndex := CloseIndex;
    end;

    function CanBeArrowParameterRange(const AFirstUnit,
      ALastUnit: Integer): Boolean;
    const
      MINIMUM_GENERIC_ARROW_UNIT_COUNT = 3;
    var
      GenericStart: Integer;
    begin
      if AFirstUnit > ALastUnit then
        Exit(False);
      if AFirstUnit = ALastUnit then
        Exit(Units[AFirstUnit].Kind in [csukIdentifier, csukAsyncIdentifier,
          csukParenthesizedGroup]);
      if ALastUnit = AFirstUnit + 1 then
        Exit((Units[AFirstUnit].Kind = csukAsyncIdentifier) and
          (Units[ALastUnit].Kind in [csukIdentifier, csukAsyncIdentifier,
            csukParenthesizedGroup]));
      GenericStart := AFirstUnit;
      if Units[GenericStart].Kind = csukAsyncIdentifier then
        Inc(GenericStart);
      Result := (ALastUnit - GenericStart + 1 >= MINIMUM_GENERIC_ARROW_UNIT_COUNT) and
        (Units[GenericStart].Kind = csukLess) and
        (Units[ALastUnit - 1].Kind = csukGreater) and
        (Units[ALastUnit].Kind = csukParenthesizedGroup);
    end;

  begin
    ReturnTypeTableBuilt := True;
    Units := nil;
    UnitCount := 0;
    SavedCurrent := FCurrent;
    if AUseLexer and Assigned(FLexer) then
      SavedLexer := FLexer.CreateCheckpoint;
    LexError := False;
    ScanIndex := AStartIndex;
    Depth := 0;
    OpenReturnAngles := 0;
    OpenAssertionAngles := 0;
    ProbeAssertionPendingExtends := 0;
    ProbeAssertionOpenConditionals := 0;
    PendingReturnExtends := 0;
    OpenReturnConditionals := 0;
    InPotentialReturnType := False;
    ProbeInAssertion := False;
    ProbeInNewCallee := False;
    ProbeNeedsOperand := False;
    PreviousWasCloseParenthesis := True;
    PreviousProbeToken := nil;
    PreviousProbeType := gttRightParen;
    PreviousProbeWasInfer := False;
    if AUseLexer then
      InitScanLexicalState(ProbeState);
    try
      try
        while True do
        begin
          if AUseLexer then
          begin
            FCurrent := ScanIndex;
            if ProbeState.NeedsOperand then
              ProbeGoal := glgInputElementRegExp
            else
              ProbeGoal := glgInputElementDiv;
            ProbeToken := PeekWithLexicalGoal(ProbeGoal);
            if ProbeToken.TokenType = gttEOF then
              Break;
          end
          else
          begin
            if (ScanIndex > ALastIndex) or (ScanIndex >= FTokens.Count) then
              Break;
            ProbeToken := FTokens[ScanIndex];
          end;
          ProbeType := ProbeToken.TokenType;
          if AArrowProbe then
            CountArrowProbeToken;

          if Depth = 0 then
          begin
            if ProbeType in AStopTokens then
            begin
              if (ProbeType <> gttComma) or
                 ((OpenReturnAngles = 0) and (OpenAssertionAngles = 0)) then
                Break;
            end;
            if ProbeType in [gttRightParen, gttRightBracket, gttRightBrace] then
              Break;
          end;

          if AUseLexer and (ProbeType in [gttTemplate, gttTemplateHead]) then
          begin
            FCurrent := ScanIndex;
            SkipTemplateLiteral;
            ScanIndex := FCurrent;
            FinishScanTemplate(ProbeState);
            if Depth = 0 then
            begin
              AppendUnit(csukOtherTypeToken, ProbeToken.Span.StartOffset);
              PreviousWasCloseParenthesis := False;
              ProbeInNewCallee := False;
              ProbeNeedsOperand := False;
              if ScanIndex > 0 then
                PreviousProbeToken := FTokens[ScanIndex - 1]
              else
                PreviousProbeToken := nil;
              PreviousProbeType := gttTemplate;
            end;
            Continue;
          end;
          if (not AUseLexer) and
             (ProbeType in [gttTemplateHead, gttTemplateMiddle]) then
          begin
            if Depth = 0 then
            begin
              AppendUnit(csukOtherTypeToken, ProbeToken.Span.StartOffset);
              PreviousWasCloseParenthesis := False;
              ProbeInNewCallee := False;
              ProbeNeedsOperand := True;
              PreviousProbeToken := ProbeToken;
              PreviousProbeType := ProbeType;
            end;
            Inc(Depth);
            Inc(ScanIndex);
            Continue;
          end;

          if Depth > 0 then
          begin
            case ProbeType of
              gttLeftParen, gttLeftBracket, gttLeftBrace:
                Inc(Depth);
              gttRightParen, gttRightBracket, gttRightBrace:
                begin
                  Dec(Depth);
                  if Depth = 0 then
                    PreviousWasCloseParenthesis := ProbeType = gttRightParen
                  else if (Depth = 1) and
                          (Units[UnitCount - 1].FirstInnerClose < 0) then
                    Units[UnitCount - 1].FirstInnerClose := ScanIndex;
                end;
            end;
            if AUseLexer then
              AdvanceScanLexicalState(ProbeState, ProbeType);
            if Depth = 0 then
              ProbeNeedsOperand := False;
            PreviousProbeToken := ProbeToken;
            PreviousProbeType := ProbeType;
            Inc(ScanIndex);
            if ProbeType in [gttLeftParen, gttLeftBracket, gttLeftBrace] then
              StepToRecordedClose;
            Continue;
          end;

          // Inside the body of a candidate return-typed arrow, step over
          // call/`new` type argument lists so their ',' does not end this scan
          // before the enclosing conditional's ':'.
          if (not InPotentialReturnType) and (not ProbeInAssertion) and
             (ProbeType = gttLess) and (not ProbeNeedsOperand) then
          begin
            ProbeTypeArgumentStarts := nil;
            if (not AUseLexer) or (ScanIndex < FTokens.Count - 1) then
            begin
              if not Assigned(LocalTypeArgumentStarts) then
                LocalTypeArgumentStarts := TGocciaTypeArgumentStarts.Create;
              ProbeTypeArgumentStarts := LocalTypeArgumentStarts;
            end;
            if TrySkipTypeExpressionCallTypeArguments(ScanIndex, ALastIndex,
                 AUseLexer, ProbeInNewCallee, ProbeTypeArgumentStarts) then
            begin
              AppendUnit(csukOtherTypeToken, ProbeToken.Span.StartOffset);
              PreviousWasCloseParenthesis := False;
              ProbeInNewCallee := False;
              ProbeNeedsOperand := False;
              if ScanIndex > 0 then
              begin
                PreviousProbeToken := FTokens[ScanIndex - 1];
                PreviousProbeType := PreviousProbeToken.TokenType;
              end
              else
              begin
                PreviousProbeToken := nil;
                PreviousProbeType := gttGreater;
              end;
              PreviousProbeWasInfer := False;
              if AUseLexer then
              begin
                ProbeState.NeedsOperand := False;
                ProbeState.PreviousWasCompleteOperand := True;
              end;
              Continue;
            end;
          end;

          // Track `as`/`satisfies` angle brackets in expression position so a
          // ',' inside `b as Map<string, number>` after '=>' does not stop the
          // scan before the conditional's ':'.
          if (not InPotentialReturnType) and (not ProbeInAssertion) and
             (not ProbeNeedsOperand) and Assigned(PreviousProbeToken) and
             not (PreviousProbeType in [gttDot, gttOptionalChaining, gttHash]) and
             not HasLineTerminatorBetween(PreviousProbeToken, ProbeToken) and
             ((ProbeType = gttAs) or
              ((ProbeType = gttIdentifier) and
               (ProbeToken.Lexeme = KEYWORD_SATISFIES))) then
          begin
            ProbeInAssertion := True;
            OpenAssertionAngles := 0;
            ProbeAssertionPendingExtends := 0;
            ProbeAssertionOpenConditionals := 0;
            ProbeInNewCallee := False;
          end
          else if ProbeInAssertion and (OpenAssertionAngles = 0) then
          begin
            if (ProbeType = gttExtends) and (PreviousProbeType <> gttDot) then
              Inc(ProbeAssertionPendingExtends)
            else if ProbeType = gttQuestion then
            begin
              if ProbeAssertionPendingExtends > 0 then
              begin
                Dec(ProbeAssertionPendingExtends);
                Inc(ProbeAssertionOpenConditionals);
              end
              else
                ProbeInAssertion := False;
            end
            else if ProbeType = gttColon then
            begin
              if ProbeAssertionOpenConditionals > 0 then
                Dec(ProbeAssertionOpenConditionals)
              else
                ProbeInAssertion := False;
            end
            else if ProbeType in [gttComma, gttArrow,
                      gttPlus, gttStar, gttSlash, gttPercent, gttPower,
                      gttLessEqual, gttGreater, gttGreaterEqual,
                      gttRightShift, gttUnsignedRightShift,
                      gttEqual, gttNotEqual, gttLooseEqual, gttLooseNotEqual,
                      gttAnd, gttOr, gttNullishCoalescing, gttBitwiseXor,
                      gttInstanceof, gttIn] + ASSIGNMENT_OPERATOR_TOKENS then
            begin
              ProbeInAssertion := False;
              ProbeAssertionPendingExtends := 0;
              ProbeAssertionOpenConditionals := 0;
            end;
          end;

          // Depth = 0: classify this top-level token or start of group.
          case ProbeType of
            gttLeftParen:
              begin
                AppendUnit(csukParenthesizedGroup, ProbeToken.Span.StartOffset);
                Depth := 1;
                PreviousWasCloseParenthesis := False;
              end;
            gttLeftBracket, gttLeftBrace:
              begin
                AppendUnit(csukBracketOrBraceGroup, ProbeToken.Span.StartOffset);
                Depth := 1;
                PreviousWasCloseParenthesis := False;
              end;
            gttColon:
              begin
                AppendUnit(csukColon, ProbeToken.Span.StartOffset, 0,
                  PreviousWasCloseParenthesis);
                if PreviousWasCloseParenthesis then
                begin
                  InPotentialReturnType := True;
                  ProbeInAssertion := False;
                  OpenAssertionAngles := 0;
                  OpenReturnAngles := 0;
                  PendingReturnExtends := 0;
                  OpenReturnConditionals := 0;
                end
                else if InPotentialReturnType and (OpenReturnAngles = 0) and
                        (OpenReturnConditionals > 0) then
                  Dec(OpenReturnConditionals);
                PreviousWasCloseParenthesis := False;
              end;
            gttExtends:
              begin
                AppendUnit(csukExtends, ProbeToken.Span.StartOffset);
                if InPotentialReturnType and (OpenReturnAngles = 0) and
                   (PreviousProbeType <> gttDot) and
                   not ((PendingReturnExtends > 0) and PreviousProbeWasInfer) then
                  Inc(PendingReturnExtends);
                PreviousWasCloseParenthesis := False;
              end;
            gttQuestion:
              begin
                AppendUnit(csukQuestion, ProbeToken.Span.StartOffset);
                if InPotentialReturnType and (OpenReturnAngles = 0) and
                   (PendingReturnExtends > 0) then
                begin
                  Dec(PendingReturnExtends);
                  Inc(OpenReturnConditionals);
                end;
                PreviousWasCloseParenthesis := False;
              end;
            gttArrow:
              begin
                if InPotentialReturnType and
                   ((OpenReturnAngles > 0) or (OpenReturnConditionals > 0)) then
                  AppendUnit(csukOtherTypeToken, ProbeToken.Span.StartOffset)
                else
                begin
                  AppendUnit(csukArrow, ProbeToken.Span.StartOffset);
                  InPotentialReturnType := False;
                  OpenReturnAngles := 0;
                  PendingReturnExtends := 0;
                  OpenReturnConditionals := 0;
                end;
                PreviousWasCloseParenthesis := False;
              end;
            gttLess, gttLeftShift:
              begin
                OpeningAngles := TypeAngleOpenCount(ProbeType);
                AppendUnit(csukLess, ProbeToken.Span.StartOffset, OpeningAngles);
                if InPotentialReturnType then
                  Inc(OpenReturnAngles, OpeningAngles)
                else if ProbeInAssertion then
                  Inc(OpenAssertionAngles, OpeningAngles);
                PreviousWasCloseParenthesis := False;
              end;
            gttGreater, gttRightShift, gttUnsignedRightShift:
              begin
                ClosingAngles := TypeAngleCloseCount(ProbeType);
                AppendUnit(csukGreater, ProbeToken.Span.StartOffset,
                  ClosingAngles);
                if OpenReturnAngles >= ClosingAngles then
                  Dec(OpenReturnAngles, ClosingAngles)
                else
                  OpenReturnAngles := 0;
                if OpenAssertionAngles >= ClosingAngles then
                  Dec(OpenAssertionAngles, ClosingAngles)
                else
                  OpenAssertionAngles := 0;
                PreviousWasCloseParenthesis := False;
              end;
            gttGreaterEqual, gttRightShiftAssign, gttUnsignedRightShiftAssign:
              begin
                // Recognize `Array<number>=>` (lexed as `>=` + `>` before the
                // main loop splits it) without mutating FTokens during the probe.
                ClosingAngles := TypeAngleCloseCount(ProbeType);
                NextProbeToken := nil;
                if AUseLexer and InPotentialReturnType and
                   (OpenReturnAngles = ClosingAngles) then
                begin
                  EnsureToken(ScanIndex + 1, glgInputElementDiv);
                  if ScanIndex + 1 < FTokens.Count then
                    NextProbeToken := FTokens[ScanIndex + 1];
                end;
                if Assigned(NextProbeToken) and
                   (NextProbeToken.TokenType = gttGreater) and
                   (NextProbeToken.Span.StartOffset = ProbeToken.Span.EndOffset) then
                begin
                  AppendUnit(csukGreater, ProbeToken.Span.StartOffset,
                    ClosingAngles);
                  if OpenReturnConditionals > 0 then
                  begin
                    AppendUnit(csukOtherTypeToken, NextProbeToken.Span.StartOffset);
                    OpenReturnAngles := 0;
                  end
                  else
                  begin
                    AppendUnit(csukArrow, NextProbeToken.Span.StartOffset);
                    InPotentialReturnType := False;
                    OpenReturnAngles := 0;
                    PendingReturnExtends := 0;
                    OpenReturnConditionals := 0;
                  end;
                  PreviousWasCloseParenthesis := False;
                  if AUseLexer then
                  begin
                    AdvanceScanLexicalState(ProbeState, ProbeType);
                    FCurrent := ScanIndex + 1;
                    AdvanceScanLexicalState(ProbeState, gttGreater);
                  end;
                  PreviousProbeToken := NextProbeToken;
                  PreviousProbeType := gttArrow;
                  PreviousProbeWasInfer := False;
                  ProbeNeedsOperand := True;
                  Inc(ScanIndex);
                  Inc(ScanIndex);
                  Continue;
                end;
                AppendUnit(csukDisallowedInType, ProbeToken.Span.StartOffset);
                InPotentialReturnType := False;
                OpenReturnAngles := 0;
                PendingReturnExtends := 0;
                OpenReturnConditionals := 0;
                PreviousWasCloseParenthesis := False;
              end;
            gttComma, gttAssign, gttIn, gttConst:
              begin
                AppendUnit(csukAllowedInAnglesOnly, ProbeToken.Span.StartOffset);
                if OpenReturnAngles = 0 then
                begin
                  InPotentialReturnType := False;
                  PendingReturnExtends := 0;
                  OpenReturnConditionals := 0;
                end;
                PreviousWasCloseParenthesis := False;
              end;
            gttIdentifier:
              begin
                if (ProbeToken.Lexeme = KEYWORD_ASYNC) and
                   not ProbeToken.ContainsEscape then
                  UnitKind := csukAsyncIdentifier
                else
                  UnitKind := csukIdentifier;
                AppendUnit(UnitKind, ProbeToken.Span.StartOffset);
                PreviousWasCloseParenthesis := False;
              end;
            gttAs, gttFrom, gttStatic, gttLet:
              begin
                AppendUnit(csukIdentifier, ProbeToken.Span.StartOffset);
                PreviousWasCloseParenthesis := False;
              end;
            gttMinus:
              begin
                if PreviousProbeType in [gttColon, gttBitwiseOr, gttBitwiseAnd,
                    gttQuestion, gttLess, gttComma, gttExtends] then
                  AppendUnit(csukOtherTypeToken, ProbeToken.Span.StartOffset)
                else
                begin
                  AppendUnit(csukDisallowedInType, ProbeToken.Span.StartOffset);
                  InPotentialReturnType := False;
                  OpenReturnAngles := 0;
                  PendingReturnExtends := 0;
                  OpenReturnConditionals := 0;
                end;
                PreviousWasCloseParenthesis := False;
              end;
            gttPlus, gttStar, gttSlash, gttPercent, gttPower, gttLessEqual,
            gttEqual, gttNotEqual, gttLooseEqual, gttLooseNotEqual,
            gttAnd, gttOr, gttNullishCoalescing, gttBitwiseXor, gttBitwiseNot,
            gttNot, gttIncrement, gttDecrement, gttInstanceof, gttSemicolon,
            gttRegex, gttPlusAssign, gttMinusAssign, gttStarAssign,
            gttSlashAssign, gttPercentAssign, gttPowerAssign,
            gttNullishCoalescingAssign, gttLogicalAndAssign, gttLogicalOrAssign,
            gttBitwiseAndAssign, gttBitwiseOrAssign, gttBitwiseXorAssign,
            gttLeftShiftAssign, gttReturn, gttIf, gttElse, gttFor, gttWhile,
            gttDo, gttSwitch, gttCase, gttDefault, gttBreak, gttContinue,
            gttThrow, gttTry, gttCatch, gttFinally, gttWith, gttDelete,
            gttClass, gttFunction, gttVar, gttEnum, gttExport, gttSuper:
              begin
                AppendUnit(csukDisallowedInType, ProbeToken.Span.StartOffset);
                InPotentialReturnType := False;
                OpenReturnAngles := 0;
                PendingReturnExtends := 0;
                OpenReturnConditionals := 0;
                PreviousWasCloseParenthesis := False;
              end;
          else
            AppendUnit(csukOtherTypeToken, ProbeToken.Span.StartOffset);
            PreviousWasCloseParenthesis := False;
          end;

          if AUseLexer then
            AdvanceScanLexicalState(ProbeState, ProbeType);
          if (ProbeType = gttNew) and
             not (PreviousProbeType in [gttDot, gttOptionalChaining, gttHash]) then
            ProbeInNewCallee := True
          else if ProbeInNewCallee and
                  not ((ProbeType = gttLeftParen) and
                       (PreviousProbeType = gttNew)) and
                  not (ProbeType in [gttDot, gttOptionalChaining, gttHash,
                    gttLeftBracket, gttRightBracket]) and
                  not IsIdentifierNameToken(ProbeType) then
            ProbeInNewCallee := False;
          if (ProbeType in [gttLeftParen, gttLeftBracket, gttLeftBrace]) or
             ((ProbeType in [gttClass, gttFunction]) and
              not (PreviousProbeType in [gttDot, gttOptionalChaining, gttHash])) then
            ProbeNeedsOperand := True
          else if ProbeType in [gttRightParen, gttRightBracket, gttRightBrace] then
            ProbeNeedsOperand := False
          else
            ProbeNeedsOperand := TokenExpectsFollowingOperand(PreviousProbeType,
              ProbeType);
          PreviousProbeWasInfer := (PreviousProbeType = gttIdentifier) and
            (ScanIndex > AStartIndex) and
            (FTokens[ScanIndex - 1].TokenType = gttIdentifier) and
            (FTokens[ScanIndex - 1].Lexeme = KEYWORD_INFER) and
            (ProbeType = gttIdentifier);
          PreviousProbeToken := ProbeToken;
          PreviousProbeType := ProbeType;
          Inc(ScanIndex);
          if ProbeType in [gttLeftParen, gttLeftBracket, gttLeftBrace] then
            StepToRecordedClose;
        end;
      except
        on E: TGocciaLexerError do
          LexError := True;
      end;
    finally
      if AUseLexer then
        EndScanLexicalState(ProbeState);
      FCurrent := SavedCurrent;
      if AUseLexer and Assigned(FLexer) and
         (LexError or FLexer.HasGoalSensitiveTokenSince(SavedLexer.TokenCount)) then
        FLexer.RestoreCheckpoint(SavedLexer);
    end;

    // Backward pass: compute unmatched conditional colons to the right of
    // every candidate `): <return type> =>` colon. A conditional's '?' and ':'
    // are part of such a type only after an `extends`: in
    // `f(1) : c ? (p): R => ...` the first ':' starts no type.
    UnmatchedColons := 0;
    ClosestArrow := -1;
    ArrowColons := 0;
    TypeConditionalColons := 0;
    TypeConditionalQuestions := 0;
    TypeCloseAngles := 0;
    TypeArrowFollows := False;
    for UnitIndex := UnitCount - 1 downto 0 do
    begin
      case Units[UnitIndex].Kind of
        csukArrow:
          begin
            TypeArrowFollows := (ClosestArrow >= 0) and
              (TypeConditionalColons = 0) and (TypeConditionalQuestions = 0) and
              (TypeCloseAngles = 0);
            ClosestArrow := UnitIndex;
            ArrowColons := UnmatchedColons;
            TypeConditionalColons := 0;
            TypeConditionalQuestions := 0;
            TypeCloseAngles := 0;
          end;
        csukExtends:
          if TypeConditionalQuestions > 0 then
            Dec(TypeConditionalQuestions);
        csukColon:
          begin
            if Units[UnitIndex].PreviousWasCloseParenthesis and (ClosestArrow >= 0) and
               (TypeConditionalColons = 0) and (TypeConditionalQuestions = 0) and
               (TypeCloseAngles = 0) and
               (TypeArrowFollows or
                not Units[ClosestArrow].BelongsToFunctionType) then
            begin
              if not Assigned(ReturnTypeArrowColons) then
                ReturnTypeArrowColons := THashMap<Integer, Integer>.Create;
              ReturnTypeArrowColons.AddOrSetValue(Units[UnitIndex].StartOffset,
                ArrowColons);
              if (ArrowColons = 0) and
                 not CanBeArrowParameterRange(UnitIndex + 1, ClosestArrow - 1) then
              begin
                ClosestArrow := -1;
                TypeConditionalColons := 0;
                TypeCloseAngles := 0;
              end
              else
              begin
                Inc(UnmatchedColons);
                Inc(TypeConditionalColons);
              end;
            end
            else
            begin
              Inc(UnmatchedColons);
              if ClosestArrow >= 0 then
                Inc(TypeConditionalColons);
            end;
          end;
        csukQuestion:
          begin
            if UnmatchedColons > 0 then
              Dec(UnmatchedColons);
            if ClosestArrow >= 0 then
            begin
              if TypeConditionalColons > 0 then
              begin
                Dec(TypeConditionalColons);
                Inc(TypeConditionalQuestions);
              end
              else
              begin
                ClosestArrow := -1;
                TypeCloseAngles := 0;
              end;
            end;
          end;
        csukGreater:
          if ClosestArrow >= 0 then
            Inc(TypeCloseAngles, Units[UnitIndex].AngleCount);
        csukLess:
          if ClosestArrow >= 0 then
          begin
            if TypeCloseAngles >= Units[UnitIndex].AngleCount then
              Dec(TypeCloseAngles, Units[UnitIndex].AngleCount)
            else
            begin
              ClosestArrow := -1;
              TypeConditionalColons := 0;
              TypeCloseAngles := 0;
            end;
          end;
        csukAllowedInAnglesOnly:
          if (ClosestArrow >= 0) and (TypeCloseAngles = 0) then
          begin
            ClosestArrow := -1;
            TypeConditionalColons := 0;
          end;
        csukDisallowedInType:
          begin
            ClosestArrow := -1;
            TypeConditionalColons := 0;
            TypeCloseAngles := 0;
          end;
      end;
    end;
  end;

  function ColonStartsConditionalArrowReturnType(
    const AColonIndex: Integer): Boolean;
  var
    ColonsAfterArrow: Integer;
  begin
    if not ReturnTypeTableBuilt then
      BuildConditionalReturnTypeTable(AColonIndex);
    Result := Assigned(ReturnTypeArrowColons) and
      ReturnTypeArrowColons.TryGetValue(FTokens[AColonIndex].Span.StartOffset,
        ColonsAfterArrow) and
      (ColonsAfterArrow >= QuestionDepth);
  end;

begin
  Result := True;
  LocalStack.Initialize;
  QuestionDepth := 0;
  FailedAsyncGenericUntil := -1;
  AssertionPendingExtends := 0;
  AssertionOpenConditionals := 0;
  ReturnPendingExtends := 0;
  ReturnOpenConditionals := 0;
  ReturnParenStart := 0;
  ReturnParenEnd := 0;
  ReturnTypeStage := ftsNone;
  NeedsOperand := True;
  InAssertionType := False;
  InReturnType := False;
  InClassHeader := False;
  InFunctionHeader := False;
  InNewCallee := False;
  CanStartArrowExpression := True;
  JustClosedParenthesisAtTop := False;
  TopParenFollowedImport := False;
  JustClosedImportParen := False;
  ReturnTypeTableBuilt := False;
  ReturnTypeArrowColons := nil;
  LocalTypeArgumentStarts := nil;
  PreviousToken := nil;
  BeforePreviousToken := nil;
  if AUseLexer then
  begin
    InitScanLexicalState(ScanState);
    if AArrowProbe then
      ScanState.RecordsGroups := True;
  end;
  try
    while True do
    begin
      if AUseLexer then
      begin
        FCurrent := AIndex;
        if ScanState.NeedsOperand then
          Goal := glgInputElementRegExp
        else
          Goal := glgInputElementDiv;
        Token := PeekWithLexicalGoal(Goal);
        if (LocalStack.OpenAngleRun > 0) and
           SplitGreaterInTypeSyntax(LocalStack.OpenAngleRun, InAssertionType) then
          Token := Peek;
        if Token.TokenType = gttEOF then
          Break;
      end
      else
      begin
        if (AIndex > ALastIndex) or (AIndex >= FTokens.Count) then
          Break;
        Token := FTokens[AIndex];
      end;

      if AArrowProbe then
        CountArrowProbeToken;

      TokenType := Token.TokenType;
      if LocalStack.Count = 0 then
      begin
        if TokenType in AStopTokens then
          Break;
        if TokenType in [gttRightParen, gttRightBracket, gttRightBrace] then
          Break;
      end;

      if AUseLexer and (TokenType in [gttTemplate, gttTemplateHead]) then
      begin
        if InReturnType and (LocalStack.Count = 0) then
          ReturnTypeStage := ftsNone;
        FCurrent := AIndex;
        SkipTemplateLiteral;
        AIndex := FCurrent;
        if AIndex > 0 then
          PreviousToken := FTokens[AIndex - 1]
        else
          PreviousToken := nil;
        BeforePreviousToken := nil;
        FinishScanTemplate(ScanState);
        NeedsOperand := False;
        JustClosedParenthesisAtTop := False;
        Continue;
      end;
      if (not AUseLexer) and (TokenType in [gttTemplateHead, gttTemplateMiddle]) then
      begin
        if InReturnType and (LocalStack.Count = 0) then
          ReturnTypeStage := ftsNone;
        LocalStack.Open(tbkSubstitution, AIndex);
        NeedsOperand := True;
        JustClosedParenthesisAtTop := False;
        BeforePreviousToken := PreviousToken;
        PreviousToken := Token;
        Inc(AIndex);
        Continue;
      end;

      WasNeedsOperand := NeedsOperand;
      WasInReturnType := InReturnType;
      WasAtTopLevel := LocalStack.Count = 0;
      OpenedReturnConditionalQuestion := False;
      ClosedReturnConditionalColon := False;
      PreviousWasDot := Assigned(PreviousToken) and
        (PreviousToken.TokenType in [gttDot, gttOptionalChaining, gttHash]);
      ClosedAngleTypeArguments := False;
      if LocalStack.OpenAngleRun > 0 then
      begin
        case TokenType of
          gttLess, gttLeftShift:
            LocalStack.OpenAngles(TokenType, AIndex, True);
          gttGreater, gttRightShift, gttUnsignedRightShift:
            if not LocalStack.CloseAngles(TypeAngleCloseCount(TokenType),
                ClosedAngleTypeArguments) then
            begin
              if ARaiseOnBracketError then
                RaiseUnexpectedTypeBracket(Token);
              Exit(False);
            end;
        end;
      end
      else if LocalStack.Count = 0 then
      begin
        if InAssertionType then
        begin
          if (TokenType in [gttLess, gttLeftShift]) and
             CanOpenTypeAnglesAfterPrevious then
            LocalStack.OpenAngles(TokenType, AIndex, True)
          else if (TokenType = gttExtends) and not PreviousWasDot then
            Inc(AssertionPendingExtends)
          else if TokenType = gttQuestion then
          begin
            if AssertionPendingExtends > 0 then
            begin
              Dec(AssertionPendingExtends);
              Inc(AssertionOpenConditionals);
            end
            else
            begin
              InAssertionType := False;
              Inc(QuestionDepth);
              CanStartArrowExpression := True;
            end;
          end
          else if TokenType = gttColon then
          begin
            if AssertionOpenConditionals > 0 then
              Dec(AssertionOpenConditionals)
            else if QuestionDepth > 0 then
            begin
              InAssertionType := False;
              Dec(QuestionDepth);
              CanStartArrowExpression := True;
            end
            else if not FailExpression(
                Format('Unexpected "%s" in expression', [Token.Lexeme]),
                SSuggestTypeSyntaxOperator, Token) then
              Exit(False);
          end
          else if TokenType = gttComma then
          begin
            InAssertionType := False;
            AssertionPendingExtends := 0;
            AssertionOpenConditionals := 0;
            CanStartArrowExpression := True;
          end
          else if TokenType in ASSIGNMENT_OPERATOR_TOKENS then
          begin
            if not FailExpression(
                Format('Unexpected "%s" after asserted type', [Token.Lexeme]),
                SSuggestTypeSyntaxOperator, Token) then
              Exit(False);
            InAssertionType := False;
            AssertionPendingExtends := 0;
            AssertionOpenConditionals := 0;
            CanStartArrowExpression := True;
          end
          else if (TokenType = gttArrow) and JustClosedParenthesisAtTop then
          begin
            // Function type inside `as`/`satisfies`: `a as (x: number) => number`.
          end
          else if (TokenType = gttLess) or EndsAssertionType then
          begin
            InAssertionType := False;
            AssertionPendingExtends := 0;
            AssertionOpenConditionals := 0;
            if TokenType = gttArrow then
            begin
              if not FailExpression('Unexpected "=>" in expression',
                  SSuggestTypeSyntaxOperator, Token) then
                Exit(False);
              CanStartArrowExpression := True;
            end
            else
              CanStartArrowExpression := False;
          end;
        end
        else if InReturnType then
        begin
          if (TokenType = gttExtends) and not PreviousWasDot then
          begin
            if not ((ReturnPendingExtends > 0) and Assigned(PreviousToken) and
                    (PreviousToken.TokenType = gttIdentifier) and
                    Assigned(BeforePreviousToken) and
                    (BeforePreviousToken.TokenType = gttIdentifier) and
                    (BeforePreviousToken.Lexeme = KEYWORD_INFER)) then
              Inc(ReturnPendingExtends);
          end
          else if (TokenType = gttQuestion) and (ReturnPendingExtends > 0) then
          begin
            Dec(ReturnPendingExtends);
            Inc(ReturnOpenConditionals);
            OpenedReturnConditionalQuestion := True;
          end
          else if (TokenType = gttColon) and (ReturnOpenConditionals > 0) then
          begin
            Dec(ReturnOpenConditionals);
            ClosedReturnConditionalColon := True;
          end;

          if (TokenType = gttLess) and
             (ReturnTypeStage in [ftsExpectType, ftsAfterNew]) then
            LocalStack.Open(tbkTypeParameters, AIndex)
          else if (TokenType in [gttLess, gttLeftShift]) and
                  CanOpenTypeAnglesAfterPrevious then
            LocalStack.OpenAngles(TokenType, AIndex, True)
          else if TokenType = gttArrow then
          begin
            if not InFunctionHeader then
            begin
              case ReturnTypeStage of
                ftsExpectArrow:
                  ContinuesReturnFunctionType := True;
                ftsMaybeExpectArrow:
                  ContinuesReturnFunctionType := IsFunctionTypeParameterList(
                    ReturnParenStart + 1, ReturnParenEnd - 1);
              else
                ContinuesReturnFunctionType := False;
              end;
              if not ContinuesReturnFunctionType then
              begin
                if (not CanStartArrowExpression) and
                   not FailExpression('Unexpected "=>" in expression',
                     SSuggestTypeSyntaxOperator, Token) then
                  Exit(False);
                InReturnType := False;
                ReturnTypeStage := ftsNone;
                ReturnPendingExtends := 0;
                ReturnOpenConditionals := 0;
                CanStartArrowExpression := True;
              end;
            end;
          end
          else if (TokenType = gttLeftBrace) and InFunctionHeader and
                  (not WasNeedsOperand) then
          begin
            InReturnType := False;
            ReturnTypeStage := ftsNone;
            ReturnPendingExtends := 0;
            ReturnOpenConditionals := 0;
            InFunctionHeader := False;
          end;
        end
        else
        begin
          if (TokenType = gttLess) and (not NeedsOperand) then
          begin
            ActiveTypeArgumentStarts := nil;
            if (not AUseLexer) or (AIndex < FTokens.Count - 1) then
            begin
              if not Assigned(LocalTypeArgumentStarts) then
                LocalTypeArgumentStarts := TGocciaTypeArgumentStarts.Create;
              ActiveTypeArgumentStarts := LocalTypeArgumentStarts;
            end;
            if TrySkipTypeExpressionCallTypeArguments(AIndex, ALastIndex,
                 AUseLexer, InNewCallee, ActiveTypeArgumentStarts) then
            begin
              if AIndex > 0 then
                PreviousToken := FTokens[AIndex - 1]
              else
                PreviousToken := nil;
              BeforePreviousToken := nil;
              NeedsOperand := False;
              if InNewCallee then
              begin
                if AUseLexer then
                  EnsureToken(AIndex, glgInputElementDiv);
                InNewCallee := (AIndex < FTokens.Count) and
                  (AUseLexer or (AIndex <= ALastIndex)) and
                  (FTokens[AIndex].TokenType in [gttTemplate, gttTemplateHead]);
              end;
              JustClosedParenthesisAtTop := False;
              if AUseLexer then
              begin
                ScanState.NeedsOperand := False;
                ScanState.PreviousWasCompleteOperand := True;
              end;
              Continue;
            end;
          end;

          if (TokenType = gttLess) and
             (NeedsOperand or InFunctionHeader or InClassHeader or
              (Assigned(PreviousToken) and
               (PreviousToken.TokenType = gttIdentifier) and
               (PreviousToken.Lexeme = KEYWORD_ASYNC) and
               not HasLineTerminatorBetween(PreviousToken, Token) and
               not (Assigned(BeforePreviousToken) and
                    (BeforePreviousToken.TokenType in [gttDot,
                      gttOptionalChaining, gttHash])) and
               AsyncLessOpensTypeParameters(AIndex))) then
            LocalStack.Open(tbkTypeParameters, AIndex)
          else if (not NeedsOperand) and Assigned(PreviousToken) and
                  (not PreviousWasDot) and
                  not HasLineTerminatorBetween(PreviousToken, Token) and
                  ((TokenType = gttAs) or
                   ((TokenType = gttIdentifier) and
                    (Token.Lexeme = KEYWORD_SATISFIES))) then
          begin
            InAssertionType := True;
            InClassHeader := False;
            InNewCallee := False;
            AssertionPendingExtends := 0;
            AssertionOpenConditionals := 0;
          end
          else if JustClosedParenthesisAtTop and (TokenType = gttColon) and
                  ((QuestionDepth = 0) or InFunctionHeader or
                   ColonStartsConditionalArrowReturnType(AIndex)) then
          begin
            InReturnType := True;
            ReturnTypeStage := ftsExpectType;
            ReturnPendingExtends := 0;
            ReturnOpenConditionals := 0;
            ReturnParenStart := 0;
            ReturnParenEnd := 0;
          end
          else if TokenType = gttQuestion then
          begin
            Inc(QuestionDepth);
            CanStartArrowExpression := True;
          end
          else if TokenType = gttColon then
          begin
            if QuestionDepth > 0 then
            begin
              Dec(QuestionDepth);
              CanStartArrowExpression := True;
            end
            else if not FailExpression(
                Format('Unexpected "%s" in expression', [Token.Lexeme]),
                SSuggestTypeSyntaxOperator, Token) then
              Exit(False);
          end
          else if TokenType = gttArrow then
          begin
            if (not CanStartArrowExpression) and
               not FailExpression('Unexpected "=>" in expression',
                 SSuggestTypeSyntaxOperator, Token) then
              Exit(False);
            CanStartArrowExpression := True;
            InClassHeader := False;
            InFunctionHeader := False;
          end
          else
          begin
            if (not NeedsOperand) and (not PreviousWasDot) and
               Assigned(PreviousToken) and
               StartsNewExpressionOperand and
               not IsInfixContextualKeyword and
               not PreviousIsContextualPrefixOperator and
               not (InClassHeader and (TokenType = gttLeftBrace)) and
               not (InFunctionHeader and (TokenType = gttLeftBrace)) then
            begin
              if not FailExpression(
                  Format('Unexpected "%s" in expression', [Token.Lexeme]),
                  SSuggestTypeSyntaxOperator, Token) then
                Exit(False);
            end;

            if (TokenType = gttClass) and not PreviousWasDot then
              InClassHeader := True
            else if (TokenType = gttFunction) and not PreviousWasDot then
              InFunctionHeader := True
            else if TokenType = gttLeftBrace then
            begin
              InClassHeader := False;
              InFunctionHeader := False;
            end
            else if TokenType = gttComma then
            begin
              InClassHeader := False;
              InFunctionHeader := False;
              CanStartArrowExpression := True;
            end;

            if (TokenType in ASSIGNMENT_OPERATOR_TOKENS) or
               ((TokenType = gttIdentifier) and not PreviousWasDot and
                (Token.Lexeme = KEYWORD_YIELD)) then
              CanStartArrowExpression := True
            else if ((TokenType = gttNot) and WasNeedsOperand) or
                    ((TokenType = gttIdentifier) and not PreviousWasDot and
                     (Token.Lexeme = KEYWORD_AWAIT)) or
                    ((TokenType <> gttNot) and
                     TokenRequiresFollowingOperand(TokenType) and
                     not (TokenType in [gttQuestion, gttColon, gttComma,
                       gttArrow, gttSpread])) then
              CanStartArrowExpression := False;
          end;

          if (TokenType = gttNew) and not PreviousWasDot then
            InNewCallee := True
          else if InNewCallee and
                  ((TokenType = gttIdentifier) and
                   (Token.Lexeme = KEYWORD_TARGET) and
                   Assigned(PreviousToken) and
                   (PreviousToken.TokenType = gttDot) and
                   Assigned(BeforePreviousToken) and
                   (BeforePreviousToken.TokenType = gttNew)) then
            InNewCallee := False
          else if InNewCallee and
                  not ((TokenType = gttLeftParen) and
                       Assigned(PreviousToken) and
                       (PreviousToken.TokenType = gttNew)) and
                  not (TokenType in [gttDot, gttOptionalChaining, gttHash,
                    gttLeftBracket, gttRightBracket, gttTemplate,
                    gttTemplateTail]) and
                  not IsIdentifierNameToken(TokenType) then
            InNewCallee := False;
        end;
      end;

      JustClosedParenthesisAtTop := False;
      JustClosedImportParen := False;
      case TokenType of
        gttLeftParen:
          begin
            if LocalStack.Count = 0 then
              TopParenFollowedImport := Assigned(PreviousToken) and
                (PreviousToken.TokenType = gttImport) and not PreviousWasDot;
            LocalStack.Open(tbkParenthesis, AIndex);
          end;
        gttLeftBracket:
          LocalStack.Open(tbkBracket, AIndex);
        gttLeftBrace:
          LocalStack.Open(tbkBraceKey, AIndex);
        gttRightParen:
          if not LocalStack.Close([tbkParenthesis], AIndex) then
          begin
            if ARaiseOnBracketError then
              RaiseUnexpectedTypeBracket(Token);
            Exit(False);
          end
          else if LocalStack.Count = 0 then
          begin
            JustClosedParenthesisAtTop := True;
            JustClosedImportParen := TopParenFollowedImport;
            TopParenFollowedImport := False;
          end;
        gttRightBracket:
          if not LocalStack.Close([tbkBracket], AIndex) then
          begin
            if ARaiseOnBracketError then
              RaiseUnexpectedTypeBracket(Token);
            Exit(False);
          end;
        gttRightBrace:
          if not LocalStack.Close([tbkBraceKey, tbkSubstitution], AIndex) then
          begin
            if ARaiseOnBracketError then
              RaiseUnexpectedTypeBracket(Token);
            Exit(False);
          end;
      end;

      if WasInReturnType and InReturnType then
        StepFunctionTypeStage(ReturnTypeStage, ReturnParenStart, ReturnParenEnd,
          Token, AIndex, WasAtTopLevel, LocalStack.Count = 0, PreviousWasDot,
          Assigned(PreviousToken) and
            HasLineTerminatorBetween(PreviousToken, Token),
          OpenedReturnConditionalQuestion, ClosedReturnConditionalColon);

      if ClosedAngleTypeArguments then
      begin
        NeedsOperand := False;
        if AUseLexer then
        begin
          ScanState.NeedsOperand := False;
          ScanState.PreviousWasCompleteOperand := True;
        end;
      end
      else
      begin
        if AUseLexer then
          AdvanceScanLexicalState(ScanState, TokenType);

        // Every stop test and type-state transition runs at LocalStack.Count = 0
        // (or OpenAngleRun > 0), and a recorded group's brackets pair up inside
        // it, so stepping straight to its closer leaves both stacks and all
        // outer state unchanged (ADR 0333).
        if AUseLexer and AArrowProbe and
           (TokenType in [gttLeftParen, gttLeftBracket, gttLeftBrace]) then
        begin
          CloseIndex := FTokens.GroupClose(AIndex);
          if CloseIndex > AIndex + 1 then
          begin
            BeforePreviousToken := nil;
            PreviousToken := FTokens[CloseIndex - 1];
            NeedsOperand := False;
            AIndex := CloseIndex;
            Continue;
          end;
        end;

        case TokenType of
          gttLeftParen, gttLeftBracket, gttLeftBrace:
            NeedsOperand := True;
          gttClass, gttFunction:
            NeedsOperand := not PreviousWasDot;
          gttRightParen, gttRightBracket, gttRightBrace:
            NeedsOperand := False;
          gttNot:
            NeedsOperand := WasNeedsOperand or (not Assigned(PreviousToken)) or
              HasLineTerminatorBetween(PreviousToken, Token);
          gttIncrement, gttDecrement:
            NeedsOperand := WasNeedsOperand or (not Assigned(PreviousToken)) or
              HasLineTerminatorBetween(PreviousToken, Token);
        else
          if Assigned(PreviousToken) then
            NeedsOperand := TokenExpectsFollowingOperand(PreviousToken.TokenType,
              TokenType)
          else
            NeedsOperand := TokenExpectsFollowingOperand(gttAssign, TokenType);
        end;
      end;

      BeforePreviousToken := PreviousToken;
      PreviousToken := Token;
      Inc(AIndex);
    end;
  finally
    if AUseLexer then
      EndScanLexicalState(ScanState);
    ReturnTypeArrowColons.Free;
    LocalTypeArgumentStarts.Free;
  end;

  if AUseLexer then
    FCurrent := AIndex;

  if LocalStack.Count > 0 then
  begin
    if ARaiseOnBracketError then
      CheckUnclosedTypeBracket(LocalStack);
    Exit(False);
  end;
  if InReturnType and (ACheckMode in [tecmValidate, tecmProbeKey]) then
  begin
    if ACheckMode = tecmValidate then
      raise TGocciaSyntaxError.Create('Expected "=>" after return type',
        PreviousToken.StartLine, PreviousToken.Column, FFileName, FSourceLines,
        SSuggestArrowFunctionSyntax);
    Exit(False);
  end;
end;

// Shared post-expression boundary check for StepTypeScannerToken and
// TryStepTypeTokenRangeExpression: a computed key (`[`) must close with `]`,
// and a default (`=`) must stop at EOF or one of AStopTokens.
function TGocciaParser.FinishSkippedTypeExpression(
  const AOpenToken: TGocciaToken; const AStopTokens: TTypeTokenSet;
  var AIndex: Integer; const ALastIndex: Integer;
  const AUseLexer, ARaiseOnBracketError: Boolean): TTypeScannerStepResult;
var
  AtEnd: Boolean;
  StopToken: TGocciaToken;
begin
  Result := tssrSkipped;
  if AUseLexer then
  begin
    AtEnd := IsAtEnd;
    if not AtEnd then
      StopToken := Peek
    else
      StopToken := nil;
  end
  else
  begin
    AtEnd := AIndex > ALastIndex;
    if not AtEnd then
      StopToken := FTokens[AIndex]
    else
      StopToken := nil;
  end;

  if AOpenToken.TokenType = gttLeftBracket then
  begin
    if (not AtEnd) and (StopToken.TokenType = gttRightBracket) then
    begin
      if AUseLexer then
        Advance
      else
        Inc(AIndex);
    end
    else if ARaiseOnBracketError then
    begin
      if AtEnd then
        RaiseUnclosedTypeBracket(AOpenToken)
      else
        RaiseUnexpectedTypeBracket(StopToken);
    end
    else
      Result := tssrBracketError;
  end
  else if (not AtEnd) and (not (StopToken.TokenType in AStopTokens)) then
  begin
    if ARaiseOnBracketError then
      RaiseUnexpectedTypeBracket(StopToken)
    else
      Result := tssrBracketError;
  end;
end;

// Whether the '<<' at ATokenIndex was read as the two lists it opens: the
// type arguments of the type name before it and the type parameters of a
// generic function type. ReadsGenericFunctionTypeHead records that in the
// token list when it has read the head, and the passes over tokens a scanner
// already took (ValidateTypeSyntaxTokens, IsFunctionTypeParameterList) read
// the record, so they count the '<<' as the scanner did. A backtrack that
// scans the tokens again drops the record with them.
function TGocciaParser.IsGenericFunctionTypeLeftShift(
  const ATokenIndex: Integer): Boolean;
begin
  Result := (FTokens[ATokenIndex].TokenType = gttLeftShift) and
    (FTokens.GroupClose(ATokenIndex) >= 0);
end;

// Whether the token before the '<<' at FCurrent is a type name that takes its
// type arguments from it. In a type, TypeScript scans the first '<' of a '<<'
// on its own only for the type arguments of a type reference or of an import
// type, and only on the line of the name (parseTypeArgumentsOfTypeReference).
// So the name is a word a declaration can bind that is no predefined type,
// the last name of a qualified name, or the ')' of `import("m")`. A type
// query takes its type arguments from a '<' alone, as it does in the type of
// an assertion (CollectTypeAnnotationTokens); a word that still needs its
// operand, such as `keyof`, names no type; and where an object type expects a
// member's name nothing is a type yet.
function TGocciaParser.LeftShiftFollowsTypeName(
  const AStack: TTypeBracketStack; const ATypeStartIndex: Integer): Boolean;
var
  NameIndex, HeadIndex: Integer;
  Name: TGocciaToken;
begin
  NameIndex := FCurrent - 1;
  if HasLineTerminatorBeforePeek or
     (AStack.InObjectType and not AStack.InMemberType) then
    Exit(False);
  Name := FTokens[NameIndex];
  if Name.TokenType = gttRightParen then
    Exit((AStack.LastClosedParenCloseIndex = NameIndex) and
      (AStack.LastClosedParenOpenIndex > ATypeStartIndex) and
      (FTokens[AStack.LastClosedParenOpenIndex - 1].TokenType = gttImport));
  if IsTypeEntityOrMemberName(NameIndex, ATypeStartIndex) then
  begin
    // `typeof a.b.c`: the query starts at the first name
    HeadIndex := NameIndex;
    while (HeadIndex - 2 >= ATypeStartIndex) and
          (FTokens[HeadIndex - 1].TokenType = gttDot) and
          IsIdentifierNameToken(FTokens[HeadIndex - 2].TokenType) do
      Dec(HeadIndex, 2);
    Exit((HeadIndex = ATypeStartIndex) or
      (FTokens[HeadIndex - 1].TokenType <> gttTypeof));
  end;
  Result := IsIdentifierBindingToken(Name.TokenType) and
    TokenTakesTypeArguments(Name, False) and
    TypeTokenEndsType(NameIndex, ATypeStartIndex, Peek, False,
      AStack.HasTop and (AStack.Top = tbkTypeParameters),
      AStack.LastClosedParenCloseIndex, AStack.LastClosedParenOpenIndex);
end;

// At a '<<' after a type name: whether the head of a generic function type
// starts with its second '<', which is the type parameters, a '(' right after
// the '>' that closes them, the parameters, and an '=>' right after their ')':
// `Array<<T>(x: T) => T>`. The type scanners also run in probes over source
// that turns out to be an expression, where a '<<' shifts,
// `c ? (a) : d << e > (f)`, and no expression goes on with an '=>' there: an
// arrow function is no operand of a '>'. So the head is what tells the two
// apart, and a '<<' without one is left to the caller, which reports it where
// it has committed to a type.
//
// The type parameters are read as far as their form is fixed: each starts
// with its name, after the modifiers it may have, and then comes a ',', the
// closing '>', or the `extends` or '=' of a constraint or default, which is a
// type and is stepped as the scanners step one. The look ends at the first
// token that fits none of this, and at the latest at the ')' of the
// parameters. A '<<' inside the head has to open a head of its own, which is
// read the same way before this look steps over it, and those nest to a fixed
// depth: without that limit a run of them, none of which opens one, is read
// again from each. A look refused at the limit says no and remembers the '<<'
// that started the outermost look, so that the error reported at it names the
// limit (RaiseLeftShiftNotTypeSyntax).
//
// On a yes the '<<' and the '>' that closes the type parameters are recorded
// as a pair (IsGenericFunctionTypeLeftShift), each '>' this look split off a
// longer token stays split for the scanner that asked, and the cursor is back
// on the '<<'. On a no everything is as it was before the look: RewindTo puts
// the split tokens back, and tokens that depend on the lexical goal are
// dropped for the next reading to scan, as IsArrowFunction does. A bracket
// that does not match is a no, and so is a token that cannot be scanned (a
// TGocciaLexerError): the reading that follows reports it. Any other error
// goes on to the caller, as it does from every scanner: the run's limits, and
// the limit on nesting that a template in a parameter's default can pass.
// (ReadsTemplateTypeSubstitutions takes any syntax error that reaches it for a
// no and leaves the limit to be raised where the template is skipped.)
function TGocciaParser.ReadsGenericFunctionTypeHead: Boolean;
type
  // Where the look is in the type parameters: before a parameter's name,
  // after it, or in the type of its constraint or default.
  TTypeParameterPart = (tppName, tppAfterName, tppBound);
const
  // How many brackets are open with the type name's argument list alone, and
  // with the function type's type parameters in it.
  ARGUMENTS_OPEN = 1;
  TYPE_PARAMETERS_OPEN = ARGUMENTS_OPEN + 1;
var
  Stack: TTypeBracketStack;
  ShiftIndex, StartIndex, ListCloseIndex, SkippedStart: Integer;
  SavedLexer: TGocciaLexerCheckpoint;
  LexError: Boolean;
  Part: TTypeParameterPart;
  TokenType: TGocciaTokenType;

  // Reads the next token, a '>' split off a longer one where a list is open
  // (SplitGreaterInTypeSyntax); False at the end of the file.
  function ReadToken: Boolean;
  begin
    SplitGreaterInTypeSyntax(Stack.OpenAngleRun);
    TokenType := Peek.TokenType;
    Result := TokenType <> gttEOF;
  end;

  // Steps over that token as the scanners do; False where a bracket does not
  // match and at a '<<' that opens no head of its own.
  function StepOverToken: Boolean;
  begin
    case StepTypeScannerToken(Stack, StartIndex, False,
           tlsrGenericFunctionType, SkippedStart) of
      tssrBracketError:
        Result := False;
      tssrSkipped:
        Result := True;
    else
      Result := (TokenType <> gttLeftShift) or
        IsGenericFunctionTypeLeftShift(FCurrent);
      Advance;
    end;
  end;

begin
  Result := False;
  if FGenericFunctionTypeHeadDepth >= MAX_GENERIC_FUNCTION_TYPE_HEAD_NESTING then
  begin
    // the look that started the outermost one is the '<<' to report
    FGenericFunctionTypeHeadLimitFor := FGenericFunctionTypeHeadOuter;
    Exit;
  end;
  ShiftIndex := FCurrent;
  if FGenericFunctionTypeHeadDepth = 0 then
    FGenericFunctionTypeHeadOuter := ShiftIndex;
  ListCloseIndex := -1;
  LexError := False;
  if Assigned(FLexer) then
    SavedLexer := FLexer.CreateCheckpoint;
  Inc(FGenericFunctionTypeHeadDepth);
  try
    try
      Stack.Initialize;
      Stack.OpenAngles(gttLeftShift, ShiftIndex, True);
      Advance;
      StartIndex := FCurrent;

      Part := tppName;
      while Stack.Count >= TYPE_PARAMETERS_OPEN do
      begin
        if not ReadToken then
          Exit;
        if Stack.Count = TYPE_PARAMETERS_OPEN then
          case Part of
            tppName:
              if IsIdentifierNameToken(TokenType) then
                Part := tppAfterName
              else if TokenType <> gttGreater then
                Exit;
            tppAfterName:
              if TokenType = gttComma then
                Part := tppName
              else if TokenType in [gttExtends, gttAssign] then
                Part := tppBound
              // `in`, `out` and `const` stand before the name
              else if (TokenType <> gttGreater) and
                      not IsIdentifierNameToken(TokenType) then
                Exit;
            tppBound:
              if TokenType = gttComma then
                Part := tppName;
          end;
        if not StepOverToken then
          Exit;
      end;
      // A '>>' that closes the type name's argument list with the type
      // parameters leaves no '(' to follow them.
      if (Stack.Count <> ARGUMENTS_OPEN) or
         (Peek.TokenType <> gttLeftParen) then
        Exit;
      ListCloseIndex := FCurrent - 1;

      // the parameters, from their '(' to the ')' that closes it
      repeat
        if not (ReadToken and StepOverToken) then
          Exit;
      until Stack.Count = ARGUMENTS_OPEN;
      Result := Peek.TokenType = gttArrow;
    except
      on E: TGocciaLexerError do
      begin
        LexError := True;
        Result := False;
      end;
    end;
  finally
    Dec(FGenericFunctionTypeHeadDepth);
    if Result then
    begin
      FTokens.RecordGroup(ShiftIndex, ListCloseIndex);
      FCurrent := ShiftIndex;
    end
    else
    begin
      RewindTo(ShiftIndex);
      if Assigned(FLexer) and (LexError or
           FLexer.HasGoalSensitiveTokenSince(SavedLexer.TokenCount)) then
        FLexer.RestoreCheckpoint(SavedLexer);
    end;
  end;
end;

// Whether the '<<' at FCurrent opens the type arguments of the type name
// before it and the type parameters of a generic function type, as it does in
// TypeScript: `let fns: Array<<T>(x: T) => T>`. AStack and ATypeStartIndex are
// those of the scanner that asks. A head read once is not read again.
function TGocciaParser.LeftShiftOpensGenericFunctionType(
  const AStack: TTypeBracketStack; const ATypeStartIndex: Integer): Boolean;
begin
  Result := LeftShiftFollowsTypeName(AStack, ATypeStartIndex) and
    (IsGenericFunctionTypeLeftShift(FCurrent) or
     ReadsGenericFunctionTypeHead);
end;

// Steps through the template literal type at FCurrent, reading each
// substitution as a type, so that a '<<' in one is read by the rule that holds
// anywhere else in a type (LeftShiftOpensGenericFunctionType) and its answer is
// recorded on the tokens: ``${Array<<T>(x: T) => T>}``. The scanners otherwise
// skip a template whole (SkipTemplateLiteral), which reads no head.
//
// On a yes the cursor is just past the closing backtick, as SkipTemplateLiteral
// leaves it. On a no everything is as it was before the look and the caller
// skips the template itself, which is what every template got before: a
// bracket that does not match, the end of the file, a template that does not
// continue, and a '/', which reads as a regular expression or a division by
// the goal the substitution is scanned under (SkipTemplateLiteral scans it
// operand-aware; this look has no operand state to do that by).
//
// Only a scanner outside a look for a head asks (StepTypeScannerToken): such a
// look skips a template in the head whole and leaves its substitutions to the
// scanner that asked for the head, so that each template is read here once. A
// head in a substitution is still looked for from here, and that look skips
// the templates inside the head, so a nest of templates, each in the head of
// the one around it, costs work that grows with the square of its depth, which
// the limit on nesting bounds.
//
// Every TGocciaSyntaxError the read raises is a no, whatever its cause: the
// causes above, and the limit on nesting too. The limit is not lost by that:
// the caller skips the template itself, and SkipTemplateLiteral raises it again
// where it reaches the same depth.
function TGocciaParser.ReadsTemplateTypeSubstitutions: Boolean;
var
  TemplateIndex: Integer;
  SavedLexer: TGocciaLexerCheckpoint;

  // Steps through the template whose head is at the cursor to its tail.
  function ReadTemplate: Boolean;
  var
    SubstitutionStack: TTypeBracketStack;
    SubstitutionStart, SkippedStart: Integer;
    TokenType: TGocciaTokenType;
  begin
    Result := False;
    Advance; // gttTemplateHead
    repeat
      SubstitutionStack.Initialize;
      SubstitutionStart := FCurrent;
      while True do
      begin
        SplitGreaterInTypeSyntax(SubstitutionStack.OpenAngleRun);
        TokenType := Peek.TokenType;
        if TokenType in [gttEOF, gttRegex, gttSlash, gttSlashAssign] then
          Exit;
        if (TokenType = gttRightBrace) and (SubstitutionStack.Count = 0) then
          Break;
        case TokenType of
          gttTemplate:
            begin
              Advance;
              SubstitutionStack.LastClosedTypeArguments := False;
            end;
          gttTemplateHead:
            begin
              EnterNesting;
              try
                if not ReadTemplate then
                  Exit;
              finally
                LeaveNesting;
              end;
              SubstitutionStack.LastClosedTypeArguments := False;
            end;
        else
          case StepTypeScannerToken(SubstitutionStack, SubstitutionStart,
                 False, tlsrGenericFunctionType, SkippedStart) of
            tssrBracketError:
              Exit;
            tssrToken:
              Advance;
          end;
        end;
      end;
      Advance; // the '}' that closes the substitution
    until ConsumeTemplateContinuation.TokenType = gttTemplateTail;
    Result := True;
  end;

begin
  TemplateIndex := FCurrent;
  if Assigned(FLexer) then
    SavedLexer := FLexer.CreateCheckpoint;
  try
    Result := ReadTemplate;
  except
    on TGocciaSyntaxError do
      Result := False;
  end;
  if not Result then
  begin
    RewindTo(TemplateIndex);
    if Assigned(FLexer) then
      FLexer.RestoreCheckpoint(SavedLexer);
  end;
end;

// Shared per-token step for every lexing type scanner
// (CollectTypeAnnotationTokens, CollectGenericParameters,
// SkipDeclarationTypeList,
// SkipUnsupportedFunctionSignature). Skips template literals whole, updates
// object-type member boundaries, steps over computed property keys and
// parameter/destructuring defaults as expressions, and updates the bracket
// stack (raising on mismatched closers when ARaiseOnBracketError is True, or
// returning tssrBracketError in a speculative probe). ALeftShift says how a
// '<<' is read.
function TGocciaParser.StepTypeScannerToken(var AStack: TTypeBracketStack;
  const AStartIndex: Integer; const ARaiseOnBracketError: Boolean;
  const ALeftShift: TTypeLeftShiftReading;
  out ASkippedStart: Integer): TTypeScannerStepResult;
var
  ExpressionStopTokens: TTypeTokenSet;
  CurrentToken: TGocciaToken;
  TokenType: TGocciaTokenType;
  LeftShiftOpensLists: Boolean;
begin
  ASkippedStart := FCurrent;
  // A type holds no `/`, and an expression in it starts after a `[` or a `=`,
  // which a step skips with the expression. So the token is read as an
  // operator (AsksAsOperator), and a `/` or `/=` is refused where it stands,
  // as a token that is not type syntax (#3438).
  if SlashGivenBack or (Peek.TokenType in SLASH_TOKENS) then
  begin
    if ARaiseOnBracketError then
      RaiseSlashNotTypeSyntax;
    Exit(tssrBracketError);
  end;
  CurrentToken := Peek;
  TokenType := CurrentToken.TokenType;

  if TokenType in [gttTemplate, gttTemplateHead] then
  begin
    // A head look skips a template whole: it only needs the head's own end,
    // and the scanner that asked steps the template itself afterwards. Were
    // the look to read it too, each failed head in a nest of templates would
    // read the templates inside it twice, doubling the work at every level.
    if not ((ALeftShift = tlsrGenericFunctionType) and
            (TokenType = gttTemplateHead) and
            (FGenericFunctionTypeHeadDepth = 0) and
            ReadsTemplateTypeSubstitutions) then
      SkipTemplateLiteral;
    AStack.LastClosedTypeArguments := False;
    Exit(tssrSkipped);
  end;

  UpdateTypeObjectMemberBoundary(AStack, FCurrent - 1, AStartIndex,
    CurrentToken);
  if TryGetTypeExpressionStopTokens(AStack, FCurrent, -1, True,
       ExpressionStopTokens) then
  begin
    Advance;
    if not SkipTypeExpression(FCurrent, -1, ExpressionStopTokens, True,
         tecmSkip, ARaiseOnBracketError) then
      Exit(tssrBracketError);
    Result := FinishSkippedTypeExpression(CurrentToken, ExpressionStopTokens,
      FCurrent, -1, True, ARaiseOnBracketError);
    if Result = tssrSkipped then
      AStack.LastClosedTypeArguments := False;
    Exit;
  end;

  LeftShiftOpensLists := (TokenType = gttLeftShift) and
    ((ALeftShift = tlsrLists) or
     ((ALeftShift = tlsrGenericFunctionType) and
      LeftShiftOpensGenericFunctionType(AStack, AStartIndex)));
  if not AStack.StepToken(TokenType, FCurrent, LeftShiftOpensLists, True) then
  begin
    if ARaiseOnBracketError then
      RaiseUnexpectedTypeBracket(CurrentToken);
    Exit(tssrBracketError);
  end;

  Result := tssrToken;
end;

// Shared expression-skipping step for non-lexing type-token scanners
// (ValidateTypeSyntaxTokens and IsFunctionTypeParameterList.SkipParameterType).
// Updates the object-type member boundary and, when FTokens[AIndex] opens a
// computed key or default, steps over it with SkipTypeExpression.
function TGocciaParser.TryStepTypeTokenRangeExpression(
  var AStack: TTypeBracketStack; var AIndex: Integer;
  const AStartIndex, ALastIndex: Integer;
  const ACheckMode: TTypeExpressionCheckMode;
  const ARaiseOnBracketError: Boolean;
  out AOutcome: TTypeScannerStepResult): Boolean;
var
  ExpressionStopTokens: TTypeTokenSet;
  OpenToken: TGocciaToken;
begin
  Result := False;
  AOutcome := tssrToken;
  OpenToken := FTokens[AIndex];
  UpdateTypeObjectMemberBoundary(AStack, AIndex - 1, AStartIndex, OpenToken);
  if not TryGetTypeExpressionStopTokens(AStack, AIndex, ALastIndex, False,
       ExpressionStopTokens) then
    Exit;

  Result := True;
  AStack.LastClosedTypeArguments := False;
  Inc(AIndex);
  if not SkipTypeExpression(AIndex, ALastIndex, ExpressionStopTokens, False,
       ACheckMode, ARaiseOnBracketError) then
  begin
    AOutcome := tssrBracketError;
    Exit;
  end;
  AOutcome := FinishSkippedTypeExpression(OpenToken, ExpressionStopTokens,
    AIndex, ALastIndex, False, ARaiseOnBracketError);
end;

{ Rejects the type-syntax shapes the erasing collectors would otherwise consume
  in silence.

  Types are runtime-inert, so nothing misbehaves when a malformed annotation is
  skipped — which is exactly the problem: `const x: string number = "a"` ran to
  completion, and a typo in an annotation had no way of being noticed.
  --strict-types can only enforce what was parsed, so the same silence limits it
  too. What follows a complete type is worse than inert: in `x as Foo(f())` and
  in `const v = x as Foo` with the next statement on the line below and no
  semicolon, the text erased with the type is code that never runs.

  This is a validation pass over the tokens a collector consumed, not a type
  parser: it names the defects that are unambiguous at the token level and
  leaves everything else to be erased as before. Rejecting more than that would
  need the real type grammar, and a false rejection here fails a program that
  runs correctly.

  AInExpression marks the type of an `as` or `satisfies` assertion, whose
  collector counts every '<<' as the two lists it opens. }
procedure TGocciaParser.ValidateTypeSyntaxTokens(const AStartIndex,
  AEndIndex: Integer; const AInExpression: Boolean);
var
  I: Integer;
  PreviousMeaningful: TGocciaToken;
  Token: TGocciaToken;
  BracketStack: TTypeBracketStack;
  StepOutcome: TTypeScannerStepResult;
  // The last '>', '>>' or '>>>' closed a type argument list.
  ClosedTypeArguments: Boolean;
  InTypeParameters, PreviousEndsType, OpenAnglesAsArguments: Boolean;
  LeftShiftOpensLists: Boolean;
  Steps, ExpressionStart: Integer;

  // Two names side by side in an object type are two members when a line
  // break separates them, as in TypeScript, and an accessor when the first is
  // `get` or `set` where a member starts: `{ get size(): number }`.
  function StartsNextMember: Boolean;
  begin
    Result := BracketStack.InObjectType and
      (HasLineTerminatorBetween(PreviousMeaningful, Token) or
       (not BracketStack.InMemberType and
        (PreviousMeaningful.TokenType = gttIdentifier) and
        ((PreviousMeaningful.Lexeme = KEYWORD_GET) or
         (PreviousMeaningful.Lexeme = KEYWORD_SET))));
  end;

  // Contextual identifier keyword that may follow a complete operand: `is` in
  // a type predicate (`x is T`).
  function IsInfixOperandKeyword(const AToken: TGocciaToken): Boolean;
  begin
    Result := (AToken.TokenType = gttIdentifier) and
      (AToken.Lexeme = KEYWORD_IS);
  end;

  procedure RaiseUnexpectedAfterType(const ASuggestion: string);
  var
    Unexpected: string;
  begin
    // A template's token holds its first chunk, which may be empty.
    if Token.TokenType in [gttTemplate, gttTemplateHead] then
      Unexpected := 'template literal'
    else
      Unexpected := '"' + Token.Lexeme + '"';
    if IsTypeOperandToken(PreviousMeaningful) or
       IsIdentifierNameToken(PreviousMeaningful.TokenType) then
      raise TGocciaSyntaxError.Create(
        Format('Unexpected %s after the type "%s"',
          [Unexpected, PreviousMeaningful.Lexeme]),
        Token.StartLine, Token.Column, FFileName, FSourceLines, ASuggestion);
    raise TGocciaSyntaxError.Create(
      Format('Unexpected %s after a type', [Unexpected]),
      Token.StartLine, Token.Column, FFileName, FSourceLines, ASuggestion);
  end;

begin
  PreviousMeaningful := nil;
  BracketStack.Initialize;
  ClosedTypeArguments := False;
  FTypeDefaultCount := 0;

  I := AStartIndex;
  // a pass over tokens the parse already took: it looks at the run's limits
  // as the parse does
  Steps := COMPILE_LIMIT_STEPS;
  while I < AEndIndex do
  begin
    Dec(Steps);
    if Steps <= 0 then
      CheckCompileLimits(Steps);
    Token := FTokens[I];

    // Computed property keys and parameter/destructuring defaults hold
    // expressions, so validate them with SkipTypeExpression and skip type
    // checks across their tokens. UpdateTypeObjectMemberBoundary runs inside
    // TryStepTypeTokenRangeExpression so the member-boundary rule lives once.
    ExpressionStart := I;
    if TryStepTypeTokenRangeExpression(BracketStack, I, AStartIndex,
         AEndIndex - 1, tecmValidate, True, StepOutcome) then
    begin
      // The type grammar steps over a default as this did (ADR 0344).
      if Token.TokenType = gttAssign then
        RecordTypeDefault(ExpressionStart, I);
      ClosedTypeArguments := False;
      if Token.TokenType = gttLeftBracket then
        PreviousMeaningful := FTokens[I - 1]
      else
        PreviousMeaningful := Token;
      Continue;
    end;

    // Whether the type so far is complete at PreviousMeaningful; see
    // TypeTokenEndsType and TypeTokenExpectsOperand.
    InTypeParameters := BracketStack.HasTop and
      (BracketStack.Top = tbkTypeParameters);
    PreviousEndsType := TypeTokenEndsType(I - 1, AStartIndex, Token,
      ClosedTypeArguments, InTypeParameters,
      BracketStack.LastClosedParenCloseIndex,
      BracketStack.LastClosedParenOpenIndex);

    // A '<<' is type syntax where it opens two lists. An asserted type's
    // collector counts every one as two, `x as Array<<T>() => T>`; the other
    // collectors count the one that starts a generic function type after a
    // type name, `let fns: Array<<T>() => T>`, and anything else is the
    // shift operator.
    LeftShiftOpensLists := AInExpression or
      IsGenericFunctionTypeLeftShift(I);
    if (Token.TokenType = gttLeftShift) and not LeftShiftOpensLists then
      RaiseLeftShiftNotTypeSyntax(Token, I);
    if Token.TokenType in [gttLeftShiftAssign, gttRightShiftAssign,
        gttUnsignedRightShiftAssign] then
      raise TGocciaSyntaxError.Create(
        Format('"%s" is not valid type syntax', [Token.Lexeme]),
        Token.StartLine, Token.Column, FFileName, FSourceLines,
        SSuggestTypeSyntaxOperator);
    // A type takes no call. Erasing the '(' with the type erases a call
    // with it, `x as Foo(f())`, or the whole next statement when the
    // semicolon is missing: `let v: Foo` and then `(() => run())();`.
    if (Token.TokenType = gttLeftParen) and PreviousEndsType and
       (not BracketStack.InObjectType or BracketStack.InMemberType) then
      RaiseUnexpectedAfterType(SSuggestCallAfterType);

    // Before a member's ':' inside an object type (`m<out T>(): T`), '<'
    // opens the signature's type parameter list rather than type arguments.
    OpenAnglesAsArguments := PreviousEndsType and
      not (BracketStack.InObjectType and not BracketStack.InMemberType);
    if not BracketStack.StepToken(Token.TokenType, I, LeftShiftOpensLists,
         OpenAnglesAsArguments) then
      RaiseUnexpectedTypeBracket(Token);
    ClosedTypeArguments := BracketStack.LastClosedTypeArguments;

    // An empty slot in a type argument or type parameter list. A trailing
    // comma before '>' is legal — `<T,>` is the .tsx spelling of a single type
    // parameter — so only a comma that opens the list or follows another comma
    // is a missing type.
    if (Token.TokenType = gttComma) and (BracketStack.AngleDepth > 0) and
      Assigned(PreviousMeaningful) and
      (PreviousMeaningful.TokenType in [gttLess, gttComma]) then
      raise TGocciaSyntaxError.Create('Expected a type before ","',
        Token.StartLine, Token.Column, FFileName, FSourceLines,
        SSuggestTypeExpected);

    // A ':' inside type syntax always introduces a type — an object member, a
    // named tuple element, an index signature, the false branch of a
    // conditional type — so a closer right after one is a missing type:
    // `{ a: ; }`.
    if Assigned(PreviousMeaningful) and
      (PreviousMeaningful.TokenType = gttColon) and
      (Token.TokenType in [gttSemicolon, gttComma, gttRightBrace,
        gttRightBracket, gttRightParen, gttGreater]) then
      raise TGocciaSyntaxError.Create('Expected a type after ":"',
        Token.StartLine, Token.Column, FFileName, FSourceLines, SSuggestTypeExpected);

    // Outside an object type ({ ... }), a semicolon cannot appear in type
    // syntax (computed property keys and parameter/destructuring defaults were
    // stepped over above). Rejecting it here stops statements inside type
    // arguments, tuples, parameter lists, or annotations without ';' as a
    // terminator from being silently erased: `Array<B; n++;>`.
    if (Token.TokenType = gttSemicolon) and not BracketStack.InObjectType then
      raise TGocciaSyntaxError.Create('Unexpected ";" in type syntax',
        Token.StartLine, Token.Column, FFileName, FSourceLines,
        SSuggestTypeSemicolon);

    // A name or a literal after a complete type is a second type with nothing
    // joining the two, `string number`, or the next statement when the
    // semicolon is missing: `const v = x as Foo[]` and then `n++;`. A
    // statement keyword there is the next statement too.
    // On the next line the name starts what follows the type, so the hint
    // is the missing ';' rather than a missing type operator.
    if Assigned(PreviousMeaningful) and PreviousEndsType and
       IsTypeOperandToken(Token) and
       not IsInfixOperandKeyword(Token) and not StartsNextMember then
    begin
      if HasLineTerminatorBetween(PreviousMeaningful, Token) then
        RaiseUnexpectedAfterType(SSuggestMemberAfterType);
      RaiseUnexpectedAfterType(SSuggestTypeSyntaxOperator);
    end;

    // A private name can end a type query, `typeof this.#a`, but only after
    // the dot: `this as C #a` reads no member.
    if (Token.TokenType = gttHash) and PreviousEndsType then
      RaiseUnexpectedAfterType(SSuggestTypeSyntaxOperator);

    // A template literal is a literal too, and erasing one erases the code
    // in its substitutions: `let a: Foo` and then a template with `${x++}`.
    if (Token.TokenType in [gttTemplate, gttTemplateHead]) and
       PreviousEndsType then
      RaiseUnexpectedAfterType(SSuggestTypeSyntaxOperator);
    if PreviousEndsType and IsStatementKeywordToken(Token.TokenType) and
       not StartsNextMember then
      RaiseUnexpectedAfterType(SSuggestStatementAfterType);

    PreviousMeaningful := Token;
    Inc(I);
  end;
  CheckUnclosedTypeBracket(BracketStack);
end;

{ Tokens that can only continue a type from the left: a union or intersection
  member, a function type's result, a conditional type's branches. None of them
  can begin a statement or a type, so a line break before one is not a place a
  semicolon could go — and TypeScript's own formatting puts the operator at the
  head of its line:

    export type GroupId =
      | 'names'
      | 'functions';

  The mirror of TypeTokenExpectsOperand above, which answers the same
  question about the token *before* the break. }
function TypeOperatorContinuesType(const AToken: TGocciaToken): Boolean;
begin
  Result := AToken.TokenType in [gttBitwiseOr, gttBitwiseAnd, gttArrow,
    gttExtends, gttQuestion, gttColon];
end;

{ Collects an annotation and then checks what it collected. The scan itself is
  unchanged — erasing is what types-as-comments is — but a collected span is now
  rejected when it is not type syntax at all; see ValidateTypeSyntaxTokens.

  ARequireType marks a COMMITTED annotation: the call site has consumed a ':'
  and the parser is no longer guessing. It does two things. An empty collection
  is then a missing annotation rather than a failed guess — `const a: = 1` used
  to run. And it is the gate for validation, because only a committed span is
  known to be type syntax at all.

  That gate is load-bearing. The speculative probes run this collector over
  source they have not decided the shape of yet, and expect to back out of it:
  the arrow-return-type probe reaches `c ? (a, b) : d << 2` — an ordinary
  ternary — collects `d << 2` as a would-be return type, and backtracks.
  Validating there turned that valid JavaScript into a hard SyntaxError, which
  is how a minified bundle in the Web Tooling suite stopped parsing. }
function TGocciaParser.CollectTypeAnnotation(
  const ATerminators: array of TGocciaTokenType;
  const AContextualTerminator: string;
  const ASecondaryContextualTerminator: string;
  const AAllowInitialObjectType: Boolean;
  const ARequireType: Boolean): string;
var
  StartIndex: Integer;
begin
  StartIndex := FCurrent;
  if not ARequireType then
    Exit(CollectTypeAnnotationTokens(ATerminators, AContextualTerminator,
      ASecondaryContextualTerminator, AAllowInitialObjectType, False, '',
      False));

  // No default of an earlier type stands for this one when the collector
  // refuses it before ValidateTypeSyntaxTokens records any.
  FTypeDefaultCount := 0;
  try
    Result := CollectTypeAnnotationTokens(ATerminators, AContextualTerminator,
      ASecondaryContextualTerminator, AAllowInitialObjectType, False, '',
      True);

    { Whether anything was consumed, not whether the collected text is empty:
      a token the lexer did not make can still render as ''. }
    if FCurrent = StartIndex then
      raise TGocciaSyntaxError.Create('Expected a type annotation',
        CursorLine, CursorColumn, FFileName, FSourceLines,
        SSuggestTypeExpected);

    ValidateTypeSyntaxTokens(StartIndex, FCurrent);
  except
    on E: TGocciaSyntaxError do
    begin
      RaiseEarlierTypeGrammarFault(StartIndex, FCurrent, tgcAnnotation,
        E.Line, E.Column);
      raise;
    end;
  end;
  CheckTypeGrammar(StartIndex, FCurrent, tgcAnnotation);
end;

{ Holds a committed type to the type grammar (ADR 0344), once
  ValidateTypeSyntaxTokens has refused what it names at the token level:
  what is not part of the type is a SyntaxError where it stands, not code
  erased with the type. }
// The collector or ValidateTypeSyntaxTokens refused a committed type with an
// error at ALine and AColumn. When the tokens up to where it stopped stop
// being a type at an earlier token, that token is the error's place: in a
// class field `x: Foo` with a static block on the next line and no semicolon,
// the `static`, not the class body's closing brace the collector reached.
procedure TGocciaParser.RaiseEarlierTypeGrammarFault(const AStartIndex,
  AEndIndex: Integer; const AContext: TGocciaTypeGrammarContext;
  const ALine, AColumn: Integer);
var
  Error: TGocciaTypeGrammarError;
  Token: TGocciaToken;
begin
  if ReadTypeGrammar(FTokens, AContext, AStartIndex, AEndIndex,
       FTypeDefaults, FTypeDefaultCount, FTypeGrammarScratch, Error) or
     (Error.TokenIndex >= AEndIndex) then
    Exit;
  Token := FTokens[Error.TokenIndex];
  // A default the check refused inside was never recorded, so the grammar
  // stops at its '='; the check's error stands where the expression fails.
  if Token.TokenType = gttAssign then
    Exit;
  if (Token.StartLine > ALine) or
     ((Token.StartLine = ALine) and (Token.Column >= AColumn)) then
    Exit;
  raise TGocciaSyntaxError.Create(Error.Message, Token.StartLine,
    Token.Column, FFileName, FSourceLines, Error.Suggestion);
end;

// The '(' after a class field's type: see where ParseClassBody calls it.
procedure TGocciaParser.RaiseCallAfterFieldType;
var
  LastTypeToken: TGocciaToken;
begin
  LastTypeToken := FTokens[FCurrent - 1];
  if IsTypeOperandToken(LastTypeToken) or
     IsIdentifierNameToken(LastTypeToken.TokenType) then
    raise TGocciaSyntaxError.Create(
      Format('Unexpected "(" after the type "%s"', [LastTypeToken.Lexeme]),
      Peek.StartLine, Peek.Column, FFileName, FSourceLines,
      SSuggestCallAfterType);
  raise TGocciaSyntaxError.Create('Unexpected "(" after a type',
    Peek.StartLine, Peek.Column, FFileName, FSourceLines,
    SSuggestCallAfterType);
end;

procedure TGocciaParser.RecordTypeDefault(const AStartIndex,
  AEndIndex: Integer);
begin
  if FTypeDefaultCount >= Length(FTypeDefaults) then
    SetLength(FTypeDefaults, FTypeDefaultCount * 2 + 8);
  FTypeDefaults[FTypeDefaultCount].StartIndex := AStartIndex;
  FTypeDefaults[FTypeDefaultCount].EndIndex := AEndIndex;
  Inc(FTypeDefaultCount);
end;

// Every committed type passes here, so the run that reads as one takes no
// managed local: the error and its strings are RaiseTypeGrammarFault's.
procedure TGocciaParser.CheckTypeGrammar(const AStartIndex, AEndIndex: Integer;
  const AContext: TGocciaTypeGrammarContext);
begin
  if not TypeGrammarAccepts(FTokens, AContext, AStartIndex, AEndIndex,
       FTypeDefaults, FTypeDefaultCount, FTypeGrammarScratch) then
    RaiseTypeGrammarFault(AStartIndex, AEndIndex, AContext);
end;

procedure TGocciaParser.RaiseTypeGrammarFault(const AStartIndex,
  AEndIndex: Integer; const AContext: TGocciaTypeGrammarContext);
var
  Error: TGocciaTypeGrammarError;
  Index: Integer;
  Token: TGocciaToken;
begin
  if ReadTypeGrammar(FTokens, AContext, AStartIndex, AEndIndex,
       FTypeDefaults, FTypeDefaultCount, FTypeGrammarScratch, Error) then
    Exit;
  Index := Error.TokenIndex;
  if Index >= FTokens.Count then
    Index := FTokens.Count - 1;
  Token := FTokens[Index];
  raise TGocciaSyntaxError.Create(Error.Message, Token.StartLine,
    Token.Column, FFileName, FSourceLines, Error.Suggestion);
end;

// Whether the tokens between `(` and `)` at AStartIndex..AEndIndex form a
// function-type parameter list rather than a parenthesized type such as
// `((x: number) => number)`, `(number | string)` or `({ a: number; b: string })`.
// Never raises because CollectTypeAnnotationTokens runs inside speculative
// probes.
function TGocciaParser.IsFunctionTypeParameterList(const AStartIndex,
  AEndIndex: Integer): Boolean;
type
  TBindingPatternKind = (bpkArray, bpkObject);
  TBindingPatternFrame = record
    Kind: TBindingPatternKind;
    IsRest: Boolean;
  end;
const
  INITIAL_PATTERN_STACK_CAPACITY = 16;
var
  I: Integer;
  HasModifier, HasSpread, IsThisParameter: Boolean;

  function IsParameterModifier(const AToken: TGocciaToken): Boolean;
  begin
    case AToken.TokenType of
      gttStatic, gttIn, gttExport:
        Result := True;
      gttIdentifier:
        Result := (AToken.Lexeme = KEYWORD_PUBLIC) or
          (AToken.Lexeme = KEYWORD_PRIVATE) or
          (AToken.Lexeme = KEYWORD_PROTECTED) or
          (AToken.Lexeme = KEYWORD_READONLY) or
          (AToken.Lexeme = KEYWORD_OVERRIDE) or
          (AToken.Lexeme = KEYWORD_ABSTRACT) or
          (AToken.Lexeme = KEYWORD_DECLARE) or
          (AToken.Lexeme = KEYWORD_ASYNC) or
          (AToken.Lexeme = KEYWORD_ACCESSOR) or
          (AToken.Lexeme = KEYWORD_OUT);
    else
      Result := False;
    end;
  end;

  function IsBindingIdentifier(const ATokenType: TGocciaTokenType): Boolean;
  begin
    Result := IsIdentifierBindingToken(ATokenType) or (ATokenType = gttLet);
  end;

  function CanStartParameter(const AIndex: Integer): Boolean;
  var
    Token: TGocciaToken;
  begin
    if AIndex > AEndIndex then
      Exit(False);
    Token := FTokens[AIndex];
    // Exclude `this` after a modifier so `(readonly this: T)` stays a
    // parenthesized type, matching main (TypeScript reads it as a function
    // type and rejects it).
    Result := (Token.TokenType in [gttSpread, gttLeftBrace, gttLeftBracket]) or
      IsBindingIdentifier(Token.TokenType) or IsParameterModifier(Token);
  end;

  // Advances AIndex over a parameter's type annotation up to ',' or '=' at
  // bracket depth 0, reusing the shared non-lexing expression and bracket
  // helpers. Never raises; returns False on an unbalanced closer or unclosed
  // opener so the enclosing group stays a parenthesized type.
  function SkipParameterType(var AIndex: Integer): Boolean;
  var
    BracketStack: TTypeBracketStack;
    StartIndex: Integer;
    Token: TGocciaToken;
    StepOutcome: TTypeScannerStepResult;
  begin
    BracketStack.Initialize;
    StartIndex := AIndex;
    while AIndex <= AEndIndex do
    begin
      Token := FTokens[AIndex];
      if (BracketStack.Count = 0) and
         (Token.TokenType in [gttComma, gttAssign]) then
        Exit(True);

      if TryStepTypeTokenRangeExpression(BracketStack, AIndex, StartIndex,
           AEndIndex, tecmSkip, False, StepOutcome) then
      begin
        if StepOutcome = tssrBracketError then
          Exit(False);
        Continue;
      end;

      if not BracketStack.StepToken(Token.TokenType, AIndex,
           IsGenericFunctionTypeLeftShift(AIndex)) then
        Exit(False);
      Inc(AIndex);
    end;
    Result := BracketStack.Count = 0;
  end;

  // Skips a computed property name `[ expr ]` inside an object binding pattern.
  // Rejects index signatures (`[k: string]`) and mapped types (`[K in T]`)
  // through IsIndexOrMappedMemberStart and validates the key expression with
  // SkipTypeExpression (tecmProbeKey) so parenthesized object/mapped types
  // stay parenthesized types rather than function parameter lists.
  function SkipComputedPropertyName(var AIndex: Integer): Boolean;
  begin
    if (AIndex > AEndIndex) or (FTokens[AIndex].TokenType <> gttLeftBracket) then
      Exit(False);
    if IsIndexOrMappedMemberStart(AIndex, AEndIndex) then
      Exit(False);
    Inc(AIndex);
    if (AIndex > AEndIndex) or (FTokens[AIndex].TokenType = gttRightBracket) then
      Exit(False);
    if not SkipTypeExpression(AIndex, AEndIndex, [gttRightBracket], False,
         tecmProbeKey, False) then
      Exit(False);
    if (AIndex > AEndIndex) or (FTokens[AIndex].TokenType <> gttRightBracket) then
      Exit(False);
    Inc(AIndex);
    Result := True;
  end;

  // Iteratively validates an array or object binding pattern using an explicit
  // frame stack, so arbitrarily deep patterns parse in linear time with no
  // recursion and no depth cutoff that could alter a program's meaning.
  function SkipBindingPattern(var AIndex: Integer): Boolean;
  var
    Frames: array of TBindingPatternFrame;
    StackTop: Integer;
    AfterTarget: Boolean;
    TokenType: TGocciaTokenType;

    procedure PushFrame(const AKind: TBindingPatternKind);
    begin
      if StackTop = Length(Frames) then
      begin
        if StackTop = 0 then
          SetLength(Frames, INITIAL_PATTERN_STACK_CAPACITY)
        else
          SetLength(Frames, StackTop + StackTop);
      end;
      Frames[StackTop].Kind := AKind;
      Frames[StackTop].IsRest := False;
      Inc(StackTop);
    end;

    function BeginTarget: Boolean;
    begin
      if AIndex > AEndIndex then
        Exit(False);
      case FTokens[AIndex].TokenType of
        gttLeftBracket:
          begin
            PushFrame(bpkArray);
            Inc(AIndex);
            AfterTarget := False;
            Result := True;
          end;
        gttLeftBrace:
          begin
            PushFrame(bpkObject);
            Inc(AIndex);
            AfterTarget := False;
            Result := True;
          end;
      else
        if IsBindingIdentifier(FTokens[AIndex].TokenType) then
        begin
          Inc(AIndex);
          AfterTarget := True;
          Result := True;
        end
        else
          Result := False;
      end;
    end;

  begin
    if AIndex > AEndIndex then
      Exit(False);
    Frames := nil;
    StackTop := 0;
    if FTokens[AIndex].TokenType = gttLeftBracket then
      PushFrame(bpkArray)
    else if FTokens[AIndex].TokenType = gttLeftBrace then
      PushFrame(bpkObject)
    else
      Exit(False);
    Inc(AIndex);
    AfterTarget := False;

    while StackTop > 0 do
    begin
      if Frames[StackTop - 1].Kind = bpkArray then
      begin
        if not AfterTarget then
        begin
          if AIndex > AEndIndex then
            Exit(False);
          if FTokens[AIndex].TokenType = gttRightBracket then
          begin
            Inc(AIndex);
            Dec(StackTop);
            AfterTarget := True;
            Continue;
          end;
          if FTokens[AIndex].TokenType = gttComma then
          begin
            Inc(AIndex);
            Continue;
          end;
          Frames[StackTop - 1].IsRest := FTokens[AIndex].TokenType = gttSpread;
          if Frames[StackTop - 1].IsRest then
            Inc(AIndex);
          if not BeginTarget then
            Exit(False);
        end
        else
        begin
          if (not Frames[StackTop - 1].IsRest) and (AIndex <= AEndIndex) and
             (FTokens[AIndex].TokenType = gttAssign) then
          begin
            Inc(AIndex);
            if not SkipTypeExpression(AIndex, AEndIndex,
                 [gttComma, gttRightBracket], False, tecmSkip, False) then
              Exit(False);
          end;
          if AIndex > AEndIndex then
            Exit(False);
          if FTokens[AIndex].TokenType = gttComma then
          begin
            if Frames[StackTop - 1].IsRest then
              Exit(False);
            Inc(AIndex);
            AfterTarget := False;
          end
          else if FTokens[AIndex].TokenType = gttRightBracket then
          begin
            Inc(AIndex);
            Dec(StackTop);
          end
          else
            Exit(False);
        end;
      end
      else
      begin
        if not AfterTarget then
        begin
          if AIndex > AEndIndex then
            Exit(False);
          if FTokens[AIndex].TokenType = gttRightBrace then
          begin
            Inc(AIndex);
            Dec(StackTop);
            AfterTarget := True;
            Continue;
          end;
          if FTokens[AIndex].TokenType = gttSpread then
          begin
            Frames[StackTop - 1].IsRest := True;
            Inc(AIndex);
            if not BeginTarget then
              Exit(False);
            Continue;
          end;
          Frames[StackTop - 1].IsRest := False;
          TokenType := FTokens[AIndex].TokenType;
          if TokenType = gttLeftBracket then
          begin
            if not SkipComputedPropertyName(AIndex) then
              Exit(False);
            if (AIndex > AEndIndex) or (FTokens[AIndex].TokenType <> gttColon) then
              Exit(False);
            Inc(AIndex);
            if not BeginTarget then
              Exit(False);
          end
          else if TokenType in [gttString, gttNumber, gttBigInt] then
          begin
            Inc(AIndex);
            if (AIndex > AEndIndex) or (FTokens[AIndex].TokenType <> gttColon) then
              Exit(False);
            Inc(AIndex);
            if not BeginTarget then
              Exit(False);
          end
          else if IsIdentifierNameToken(TokenType) then
          begin
            Inc(AIndex);
            if (AIndex <= AEndIndex) and (FTokens[AIndex].TokenType = gttColon) then
            begin
              Inc(AIndex);
              if not BeginTarget then
                Exit(False);
            end
            else if IsBindingIdentifier(TokenType) then
              AfterTarget := True
            else
              Exit(False);
          end
          else
            Exit(False);
        end
        else
        begin
          if Frames[StackTop - 1].IsRest then
          begin
            if (AIndex <= AEndIndex) and (FTokens[AIndex].TokenType = gttComma) then
              Inc(AIndex);
            if (AIndex > AEndIndex) or (FTokens[AIndex].TokenType <> gttRightBrace) then
              Exit(False);
            Inc(AIndex);
            Dec(StackTop);
          end
          else
          begin
            if (AIndex <= AEndIndex) and (FTokens[AIndex].TokenType = gttAssign) then
            begin
              Inc(AIndex);
              if not SkipTypeExpression(AIndex, AEndIndex,
                   [gttComma, gttRightBrace], False, tecmSkip, False) then
                Exit(False);
            end;
            if AIndex > AEndIndex then
              Exit(False);
            if FTokens[AIndex].TokenType = gttComma then
            begin
              Inc(AIndex);
              AfterTarget := False;
            end
            else if FTokens[AIndex].TokenType = gttRightBrace then
            begin
              Inc(AIndex);
              Dec(StackTop);
            end
            else
              Exit(False);
          end;
        end;
      end;
    end;
    Result := True;
  end;

  function SkipBindingTarget(var AIndex: Integer): Boolean;
  begin
    if AIndex > AEndIndex then
      Exit(False);
    if FTokens[AIndex].TokenType in [gttLeftBrace, gttLeftBracket] then
      Result := SkipBindingPattern(AIndex)
    else if IsBindingIdentifier(FTokens[AIndex].TokenType) then
    begin
      Inc(AIndex);
      Result := True;
    end
    else
      Result := False;
  end;

begin
  if AStartIndex > AEndIndex then
    Exit(True);
  if (AStartIndex < 0) or (AEndIndex >= FTokens.Count) then
    Exit(False);

  I := AStartIndex;
  while I <= AEndIndex do
  begin
    // Optional parameter modifiers (only when another parameter token follows,
    // so `(readonly: number)` or `(public?: string)` keeps the name itself).
    HasModifier := False;
    while (I <= AEndIndex) and IsParameterModifier(FTokens[I]) and
          CanStartParameter(I + 1) do
    begin
      HasModifier := True;
      Inc(I);
    end;

    if I > AEndIndex then
      Exit(False);

    HasSpread := FTokens[I].TokenType = gttSpread;
    if HasSpread then
      Inc(I);

    if I > AEndIndex then
      Exit(False);

    // TypeScript reads `(...this)`, `(readonly this: T)`, `(this?: T)` and
    // `(this = 1)` as function types and rejects them; GocciaScript reads them
    // as parenthesized types, matching main, and accepts `this` as a parameter
    // only without modifiers, `...`, `?` or a default initializer.
    IsThisParameter := (not HasSpread) and (not HasModifier) and
      (FTokens[I].TokenType = gttThis);
    if IsThisParameter then
      Inc(I)
    else if not SkipBindingTarget(I) then
      Exit(False);

    if (not IsThisParameter) and (I <= AEndIndex) and
       (FTokens[I].TokenType = gttQuestion) then
      Inc(I);

    if (I <= AEndIndex) and (FTokens[I].TokenType = gttColon) then
    begin
      Inc(I);
      if not SkipParameterType(I) then
        Exit(False);
    end;

    if (not IsThisParameter) and (I <= AEndIndex) and
       (FTokens[I].TokenType = gttAssign) then
    begin
      Inc(I);
      if not SkipTypeExpression(I, AEndIndex, [gttComma, gttRightParen], False,
           tecmSkip, False) then
        Exit(False);
    end;

    if I > AEndIndex then
      Break;

    if FTokens[I].TokenType <> gttComma then
      Exit(False);
    Inc(I);
  end;
  Result := True;
end;

{ AInExpression marks the type of an `as` or `satisfies` assertion, which an
  operator of the expression around it can follow. The token after such a type
  is read as the expression reads it: a '/' divides. And because a caller that
  ends the type at a shift operator needs the bracket depth to be exact, '<<'
  counts there as the two lists it opens: `Array<<T>(x: T) => T>`. In every
  other type a '<<' opens two lists only where it starts a generic function
  type after a type name (LeftShiftOpensGenericFunctionType).

  ACompleteTypeTerminator is a word that ends the type only once the type is
  complete. Where the type still needs an operand, the word is that operand:
  in `for (x as typeof of of xs)` the first `of` names what is queried. }
function TGocciaParser.CollectTypeAnnotationTokens(
  const ATerminators: array of TGocciaTokenType;
  const AContextualTerminator: string;
  const ASecondaryContextualTerminator: string;
  const AAllowInitialObjectType: Boolean;
  const AInExpression: Boolean;
  const ACompleteTypeTerminator: string;
  const ARaiseOnBracketError: Boolean): string;
var
  BracketStack: TTypeBracketStack;
  StartIndex, PreviousIndex, SkippedStart, I: Integer;
  TokenType: TGocciaTokenType;
  IsTerminator: Boolean;
  ContinuesType: Boolean;
  // Previous token belongs to a type query: its `typeof`, or the entity name
  // after it, `typeof a.b`.
  InTypeQuery: Boolean;
  // The current token names a member: a word after a '.'.
  IsMemberName: Boolean;
  LookAheadGoal: TGocciaLexicalGoal;
  // Conditional types at the top level of the type: an `extends` whose '?'
  // has not come yet, and a '?' whose ':' has not.
  PendingExtends, OpenConditionals: Integer;
  // Whether the current top-level '?' or ':' belongs to a conditional type.
  OpenedConditionalQuestion, ClosedConditionalColon: Boolean;
  // Top-level function/constructor type header tracking, plus the span of a
  // top-level `(...)` group that may be a function type's parameter list.
  FunctionTypeStage: TGocciaFunctionTypeStage;
  ParenthesizedGroupStart, ParenthesizedGroupEnd: Integer;
  WasAtTopLevel: Boolean;
  // The bracket that took the type from its top level, for the error when
  // the file ends inside it, and whether it is the '(' of an import type.
  Opener: TGocciaToken;
  OpenerFollowsImport: Boolean;
  LeftShiftReading: TTypeLeftShiftReading;

  procedure AppendLexeme(const ALexeme: string);
  begin
    if Result <> '' then
      Result := Result + ' ';
    Result := Result + ALexeme;
  end;

  { The source text from AFirst to ALast. A token the lexer did not make has
    no source; its lexeme is quoted, which still reads as a literal. }
  function LiteralTypeText(const AFirst, ALast: TGocciaToken): string;
  begin
    Result := AFirst.Span.Cover(ALast.Span).Text;
    if Result = '' then
      Result := '"' + StringReplace(StringReplace(AFirst.Lexeme, '\', '\\',
        [rfReplaceAll]), '"', '\"', [rfReplaceAll]) + '"';
  end;

  procedure AppendSkippedExpressionTokens(const AStart, AEnd: Integer);
  var
    J: Integer;
    SkippedToken: TGocciaToken;
  begin
    for J := AStart to AEnd - 1 do
    begin
      SkippedToken := FTokens[J];
      if SkippedToken.TokenType = gttString then
        AppendLexeme(LiteralTypeText(SkippedToken, SkippedToken))
      else if SkippedToken.TokenType in [gttTemplate, gttTemplateHead,
          gttTemplateMiddle, gttTemplateTail] then
        AppendLexeme('`' + StringReplace(StringReplace(
          LiteralTypeText(SkippedToken, SkippedToken),
          '\', '\\', [rfReplaceAll]), '`', '\`', [rfReplaceAll]) + '`')
      else
        AppendLexeme(SkippedToken.Lexeme);
    end;
  end;
  { Whether a '<' or '<<' after the type collected so far opens type arguments
    or a generic function type. As in TypeScript, a predefined type such as
    `number`, a literal and a closing bracket take no type arguments, so after
    one of them the token is the expression's operator: `v as number < 5`. So
    is one on the line after a type name. After anything else the type goes
    on. }
  function OpensAngle: Boolean;
  var
    OnNameLine: Boolean;
    PreviousToken: TGocciaToken;
  begin
    Result := True;
    if PreviousIndex < StartIndex then
      Exit;
    // Type arguments start on the line of the name they follow, as in
    // TypeScript: a '<' on the next line is the operator.
    OnNameLine := not HasLineTerminatorBeforePeek;
    if IsTypeEntityOrMemberName(PreviousIndex, StartIndex) then
    begin
      // A type query takes its type arguments from a '<' alone, as in
      // TypeScript, so a '<<' after one is the shift: `v as typeof x << 2`.
      Result := OnNameLine and
        not (InTypeQuery and (TokenType = gttLeftShift));
      Exit;
    end;
    PreviousToken := FTokens[PreviousIndex];
    Result := TokenTakesTypeArguments(PreviousToken, OpenerFollowsImport);
    if Result then
    begin
      if PreviousToken.TokenType = gttRightParen then
        Result := OnNameLine
      else if PreviousToken.TokenType = gttIdentifier then
        Result := OnNameLine or
          TypeTokenExpectsOperand(PreviousIndex, StartIndex, Peek);
    end;
  end;

  { Whether the '-' at the current token is the sign of a negative literal
    type. As in TypeScript it is one only before a number, and only where the
    type still needs an operand: `x as -1`, `A | -1`, `T extends U ? -1 : 0`.
    After a complete type it subtracts: `x as number - 1`. }
  function SignsLiteralType: Boolean;
  begin
    Result := ((PreviousIndex < StartIndex) or
      TypeTokenExpectsOperand(PreviousIndex, StartIndex, Peek)) and
      (CheckNext(gttNumber) or CheckNext(gttBigInt));
  end;

  { Whether the `extends` at the current token starts a conditional type's
    extends clause. Inside an extends clause an `infer` takes a constraint of
    its own, as in TypeScript: `T extends infer U extends number ? U : never`
    is one conditional type. }
  function OpensConditionalType: Boolean;
  var
    BeforePreviousIndex: Integer;
  begin
    BeforePreviousIndex := PreviousIndex - 1;
    Result := not ((PendingExtends > 0) and
      (BeforePreviousIndex >= StartIndex) and
      (FTokens[BeforePreviousIndex].TokenType = gttIdentifier) and
      (FTokens[BeforePreviousIndex].Lexeme = KEYWORD_INFER) and
      (FTokens[PreviousIndex].TokenType = gttIdentifier));
  end;

  { Whether the `=>` at the current token belongs to a function or constructor
    type inside this annotation rather than ending an arrow function's return
    type. }
  function ContinuesFunctionType: Boolean;
  begin
    case FunctionTypeStage of
      ftsExpectArrow:
        Result := True;
      ftsMaybeExpectArrow:
        Result := IsFunctionTypeParameterList(ParenthesizedGroupStart + 1,
          ParenthesizedGroupEnd - 1);
    else
      Result := False;
    end;
  end;

begin
  Result := '';
  StartIndex := FCurrent;
  BracketStack.Initialize;
  InTypeQuery := False;
  PendingExtends := 0;
  OpenConditionals := 0;
  FunctionTypeStage := ftsExpectType;
  ParenthesizedGroupStart := 0;
  ParenthesizedGroupEnd := 0;
  Opener := nil;
  OpenerFollowsImport := False;
  if AInExpression then
    LeftShiftReading := tlsrLists
  else
    LeftShiftReading := tlsrGenericFunctionType;

  while True do
  begin
    // In a type a `/` is no type syntax (StepTypeScannerToken). Read as an
    // operator, one where a line break ends the type under ASI is left
    // unscanned for the next statement, whose first token it is, and may start
    // a regular expression there.
    if not AInExpression and SlashGivenBack then
    begin
      // Only once the type is complete: after `number |` it goes on across
      // the line break, as for any other token, and the `/` is refused in it.
      if (BracketStack.Count = 0) and FAutomaticSemicolonInsertion and
         HasLineTerminatorBeforePeek and (FCurrent - 1 >= StartIndex) and
         not TypeTokenExpectsOperand(FCurrent - 1, StartIndex, nil) then
        Exit;
      // A committed annotation reads it as the operator it is, and refuses it
      // below.
      EnsureToken(FCurrent, glgInputElementDiv);
      if not ARaiseOnBracketError then
      begin
        // A guess, such as the arrow function probe (IsArrowFunction), steps
        // over one after a complete type as it steps over a `+` there, so
        // that `(a: number / 2) => a` is taken for the arrow it looks like and
        // its committed parse refuses the `/` as it refuses a `+`. The probe
        // drops the tokens it scanned once it has scanned a `/`
        // (HasGoalSensitiveTokenSince).
        if (BracketStack.Count = 0) and (FCurrent - 1 >= StartIndex) and
           not TypeTokenExpectsOperand(FCurrent - 1, StartIndex, Peek) then
        begin
          Advance;
          Continue;
        end;
        Exit;
      end;
    end;
    if AInExpression then
      TokenType := PeekWithLexicalGoal(glgInputElementDiv).TokenType
    else
      TokenType := Peek.TokenType;
    if SplitGreaterInTypeSyntax(BracketStack.OpenAngleRun, AInExpression) then
      TokenType := Peek.TokenType;
    if TokenType = gttEOF then
    begin
      // `v as Foo < 5` opens type arguments that nothing closes. An assertion
      // is a committed parse, so this is reported instead of taking the rest
      // of the file into the type.
      if BracketStack.Count > 0 then
      begin
        if AInExpression then
          raise TGocciaSyntaxError.Create(
            Format('"%s" in the type of this assertion is never closed',
              [Opener.Lexeme]),
            Opener.StartLine, Opener.Column, FFileName, FSourceLines,
            SSuggestCloseAssertedType);
        if ARaiseOnBracketError then
          CheckUnclosedTypeBracket(BracketStack);
      end;
      Break;
    end;

    PreviousIndex := FCurrent - 1;
    if AInExpression then
      LookAheadGoal := glgInputElementDiv
    else
      LookAheadGoal := DefaultLexicalGoal;
    // A word after a '.' names a member, whatever it spells, so it ends
    // nothing and starts nothing: `ns.extends`, `obj.is`, `obj.in`. Under ASI
    // a '.' that ends a line names no member when the next line starts a
    // statement of its own (`let v: typeof shapes.` / `let unit = 2`), so it
    // falls through to TypeContinuesAcrossLineBreak below.
    IsMemberName := (PreviousIndex >= StartIndex) and
      (FTokens[PreviousIndex].TokenType = gttDot) and
      IsIdentifierNameToken(TokenType) and
      not ((BracketStack.Count = 0) and
           NextLineStartsStatementAfterDot(LookAheadGoal));
    OpenedConditionalQuestion := False;
    ClosedConditionalColon := False;

    if (BracketStack.Count = 0) and not IsMemberName then
    begin
      if (TokenType = gttIdentifier) and (PreviousIndex >= StartIndex) and
         not TypeTokenExpectsOperand(PreviousIndex, StartIndex, Peek) then
      begin
        if (AContextualTerminator <> '') and
           (Peek.Lexeme = AContextualTerminator) then
          Exit;
        if (ASecondaryContextualTerminator <> '') and
           (Peek.Lexeme = ASecondaryContextualTerminator) then
          Exit;
        if (ACompleteTypeTerminator <> '') and
           (Peek.Lexeme = ACompleteTypeTerminator) then
          Exit;
      end;

      // Under ASI a line break ends the annotation once the collected type is
      // complete. See TypeContinuesAcrossLineBreak for the shared continuation
      // rule (operators expecting an operand, leading infix operators, and the
      // '.' of a qualified name on either side of the break). After `asserts x`
      // or `asserts this`, TypeScript also allows `is` on the next line.
      if FAutomaticSemicolonInsertion and
         HasLineTerminatorBeforePeek and
         not ((FunctionTypeStage = ftsAfterAssertsTarget) and
              (TokenType = gttIdentifier) and
              (Peek.Lexeme = KEYWORD_IS)) and
         not TypeContinuesAcrossLineBreak(PreviousIndex, StartIndex,
           OpenerFollowsImport, LookAheadGoal) then
        Exit;

      IsTerminator := False;
      for I := 0 to High(ATerminators) do
        if TokenType = ATerminators[I] then
        begin
          IsTerminator := True;
          Break;
        end;
      // A '{' terminator opens the function body only once the type collected
      // so far is complete — at the start of the annotation, and after a type
      // operator such as '|', '&' or '=>', it is a structured type instead.
      ContinuesType := AAllowInitialObjectType and (TokenType = gttLeftBrace) and
        ((PreviousIndex < StartIndex) or
         TypeTokenExpectsOperand(PreviousIndex, StartIndex, Peek));
      // A caller that ends the type at these operators still has to let the
      // type's own use of them through: type arguments, the '?' and ':' of a
      // conditional type, `T extends U ? X : Y`, the sign of a negative
      // literal type, `as` when it names the type itself or follows a type
      // operator (`typeof as`, `T | as`), and the '=>' of a function or
      // constructor type.
      if IsTerminator and not ContinuesType then
        case TokenType of
          gttLess, gttLeftShift:
            ContinuesType := OpensAngle;
          gttQuestion:
            ContinuesType := PendingExtends > 0;
          gttColon:
            ContinuesType := OpenConditionals > 0;
          gttMinus:
            ContinuesType := SignsLiteralType;
          gttAs:
            ContinuesType := (PreviousIndex < StartIndex) or
              TypeTokenExpectsOperand(PreviousIndex, StartIndex, Peek);
          gttArrow:
            ContinuesType := ContinuesFunctionType;
        end;
      if IsTerminator and not ContinuesType then
        Exit;

      // Only a type operator or the end of the type can follow a complete
      // type. An operator of an expression there is refused where it stands
      // (#3438): in `class C { x: number + 2 }` the type went on to the class's
      // `}`, and with a `;` after it the `+ 2` was erased with the type. The
      // tokens before it are checked first, as they would have been once the
      // type was collected, so that an earlier defect is the one reported:
      // the `;` in `(x: number; n++) => x`.
      if ARaiseOnBracketError and not AInExpression and
         (TokenType in OPERATORS_AFTER_NO_TYPE) and
         (PreviousIndex >= StartIndex) and
         not TypeTokenExpectsOperand(PreviousIndex, StartIndex, Peek) then
      begin
        ValidateTypeSyntaxTokens(StartIndex, FCurrent);
        RaiseOperatorAfterType(StartIndex, PreviousIndex);
      end;

      case TokenType of
        gttExtends:
          if OpensConditionalType then
            Inc(PendingExtends);
        gttQuestion:
          if PendingExtends > 0 then
          begin
            Dec(PendingExtends);
            Inc(OpenConditionals);
            OpenedConditionalQuestion := True;
          end;
        gttColon:
          if OpenConditionals > 0 then
          begin
            Dec(OpenConditionals);
            ClosedConditionalColon := True;
          end;
      end;
    end;

    WasAtTopLevel := BracketStack.Count = 0;
    if WasAtTopLevel then
    begin
      Opener := Peek;
      OpenerFollowsImport := (PreviousIndex >= StartIndex) and
        (FTokens[PreviousIndex].TokenType = gttImport);
    end;

    // Template literal types (`id-${number}`) are consumed whole by
    // StepTypeScannerToken, keeping literal text intact for
    // Goccia.Types.Enforcement as one backtick-quoted token with backslashes
    // and backticks escaped. Computed keys and parameter/destructuring defaults
    // are stepped over as expressions by the same shared helper.
    case StepTypeScannerToken(BracketStack, StartIndex, ARaiseOnBracketError,
           LeftShiftReading, SkippedStart) of
      tssrSkipped:
        begin
          if FTokens[SkippedStart].TokenType in [gttTemplate,
              gttTemplateHead] then
          begin
            if WasAtTopLevel then
              FunctionTypeStage := ftsNone;
            if FCurrent > SkippedStart then
              AppendLexeme('`' + StringReplace(StringReplace(
                LiteralTypeText(FTokens[SkippedStart], FTokens[FCurrent - 1]),
                '\', '\\', [rfReplaceAll]), '`', '\`', [rfReplaceAll]) + '`');
          end
          else
            AppendSkippedExpressionTokens(SkippedStart, FCurrent);
          InTypeQuery := False;
          Continue;
        end;
      tssrBracketError:
        Break;
      tssrToken:
        if ARaiseOnBracketError and (TokenType = gttLeftShift) and
           not AInExpression and
           not IsGenericFunctionTypeLeftShift(FCurrent) then
          RaiseLeftShiftNotTypeSyntax(Peek, FCurrent)
        else if ARaiseOnBracketError and
           (TokenType in [gttLeftShiftAssign, gttRightShiftAssign,
              gttUnsignedRightShiftAssign]) then
          raise TGocciaSyntaxError.Create(
            Format('"%s" is not valid type syntax', [Peek.Lexeme]),
            CursorLine, CursorColumn, FFileName, FSourceLines,
            SSuggestTypeSyntaxOperator);
    end;

    StepFunctionTypeStage(FunctionTypeStage, ParenthesizedGroupStart,
      ParenthesizedGroupEnd, Peek, FCurrent, WasAtTopLevel,
      BracketStack.Count = 0, IsMemberName, HasLineTerminatorBeforePeek,
      OpenedConditionalQuestion, ClosedConditionalColon);

    if InTypeQuery then
      InTypeQuery := (TokenType = gttDot) or
        ((PreviousIndex >= StartIndex) and
         (FTokens[PreviousIndex].TokenType in [gttTypeof, gttDot]))
    else
      InTypeQuery := (TokenType = gttTypeof) and not IsMemberName;
    if TokenType = gttString then
      AppendLexeme(LiteralTypeText(Peek, Peek))
    else
      AppendLexeme(Peek.Lexeme);
    Advance;
  end;
end;

function TGocciaParser.TypeRangesBetween(const ASyntax: TGocciaTypeSyntax;
  const AStartIndex, AEndIndex: Integer): TGocciaTypeRangeArray;
begin
  if FRecordTypeRanges then
    Result := ReadTypeRanges(FTokens, ASyntax, AStartIndex, AEndIndex)
  else
    Result := nil;
end;

function TGocciaParser.CollectTypeAnnotation(
  const ATerminators: array of TGocciaTokenType;
  const AContextualTerminator, ASecondaryContextualTerminator: string;
  const AAllowInitialObjectType, ARequireType: Boolean;
  out ATypeRanges: TGocciaTypeRangeArray): string;
var
  StartIndex: Integer;
begin
  StartIndex := FCurrent;
  Result := CollectTypeAnnotation(ATerminators, AContextualTerminator,
    ASecondaryContextualTerminator, AAllowInitialObjectType, ARequireType);
  ATypeRanges := TypeRangesBetween(tsAnnotation, StartIndex, FCurrent);
end;

function TGocciaParser.CollectGenericParameters(
  out ATypeRanges: TGocciaTypeRangeArray): string;
var
  StartIndex: Integer;
begin
  StartIndex := FCurrent;
  Result := CollectGenericParameters;
  ATypeRanges := TypeRangesBetween(tsTypeParameters, StartIndex, FCurrent);
end;

{ The type of an `as` or `satisfies` assertion. It ends at every operator the
  expression can go on with. The relational and shift operators are among
  them: a '>', '>=', '<=', '>>' or '>>>' outside brackets closes nothing, and
  the collector lets a '<' or '<<' through where it opens type arguments. '|'
  and '&' are not: after a type they make a union or an intersection. Every
  assignment operator is in the list, the sixteen assignment operators
  UnguardedAssignment takes: one left out is collected into the type and its
  statement is lost.

  AForTarget marks an assertion on a for-in or for-of target. Its type ends
  at the loop's `of` too, once it is complete: `for (x as T of xs)`. }
function TGocciaParser.CollectExpressionTypeAnnotation(
  const AForTarget: Boolean): string;
var
  LoopSeparator: string;
  StartIndex: Integer;
begin
  if AForTarget then
    LoopSeparator := KEYWORD_OF
  else
    LoopSeparator := '';
  StartIndex := FCurrent;
  // No default of an earlier type stands for this one when the collector
  // refuses it before ValidateTypeSyntaxTokens records any.
  FTypeDefaultCount := 0;
  try
    Result := CollectTypeAnnotationTokens(ASSERTED_TYPE_TERMINATORS,
    KEYWORD_IS, KEYWORD_SATISFIES, False, True, LoopSeparator, True);
    // An assertion is a committed parse, so its type is held to type syntax
    // as an annotation's is.
    ValidateTypeSyntaxTokens(StartIndex, FCurrent, True);
  except
    on E: TGocciaSyntaxError do
    begin
      RaiseEarlierTypeGrammarFault(StartIndex, FCurrent, tgcType, E.Line,
        E.Column);
      raise;
    end;
  end;
  CheckTypeGrammar(StartIndex, FCurrent, tgcType);
end;

{ No validation here when ARaiseOnBracketError is False:
  TryParseGenericArrowFunction calls this before it knows whether it is looking
  at a generic arrow, and must be able to back out. The probe validates the
  span itself once it has committed. }
function TGocciaParser.CollectGenericParameters(
  const ARaiseOnBracketError: Boolean): string;
var
  BracketStack: TTypeBracketStack;
  Buffer: TStringBuffer;
  StartIndex, SkippedStart: Integer;

  procedure AppendTokenRange(const AStart, AEnd: Integer);
  var
    J: Integer;
  begin
    for J := AStart to AEnd - 1 do
    begin
      Buffer.AppendChar(' ');
      Buffer.Append(FTokens[J].Lexeme);
    end;
  end;

begin
  Result := '';
  if not Check(gttLess) then
    Exit;

  BracketStack.Initialize;
  BracketStack.Open(tbkTypeParameters, FCurrent);
  Buffer := TStringBuffer.Create;
  Buffer.Append(Peek.Lexeme);
  Advance;
  StartIndex := FCurrent;

  // The list's own count is asked first, so the token after the '>' that
  // closes it is not read here: the caller reads it under the goal its place
  // takes. A head that no expression can go on from reads it under the Div
  // goal, so a '/' there is a punctuator, not the start of a regular
  // expression that may have no end (#3113).
  while (BracketStack.Count > 0) and not IsAtEnd do
  begin
    // `type Pair<T>=[T, T]`, `<T extends Array<number>=Array<number>>`, and
    // excess `>` in `class C<T>>= 2 {}` or `class C<T>> {}` (#3137).
    SplitGreaterInTypeSyntax(BracketStack.OpenAngleRun, True);
    case StepTypeScannerToken(BracketStack, StartIndex, ARaiseOnBracketError,
           tlsrGenericFunctionType, SkippedStart) of
      tssrSkipped:
        AppendTokenRange(SkippedStart, FCurrent);
      tssrBracketError:
        Exit('');
      tssrToken:
        begin
          Buffer.AppendChar(' ');
          Buffer.Append(Peek.Lexeme);
          Advance;
        end;
    end;
  end;

  if ARaiseOnBracketError then
    CheckUnclosedTypeBracket(BracketStack)
  else if BracketStack.Count > 0 then
    Exit('');

  Result := Trim(Buffer.ToString);
end;

// The type argument list of a call or a `new` expression, read as types.
//
// `a < b > (c)` is a call with type arguments or two comparisons, and what
// tells them apart is whether everything between the angle brackets is a type:
// the list is erased, so an expression in it would be erased too. This steps
// over the list from its '<' as TypeScript's parser does (parser.ts,
// parseTypeArgumentsInExpression) and answers what it can belong to, a call, a
// constructor, a value that no call follows, or several of them, by the token
// after it; at anything that is no type it answers none, which keeps the
// comparison reading.
//
// The types are names and qualified names with type arguments, literals,
// template literal types, `keyof`, `typeof`, `readonly`, `unique` and `infer`,
// indexed access, arrays, tuples, unions, intersections, conditional types,
// mapped types, object types, function and constructor types and import types.
// Where TypeScript's parser goes on after an error, or reads a form that its
// checker then refuses, such as a parameter's default, the list is refused.
// So is a template literal type with substitutions in a JavaScript file, where
// ``new C < `${b}` > (c)`` is a comparison.
//
// AStarts remembers what each '<' that opened a list can belong to, so that a
// probe from a '<' that opens none need not read on: in `a < b < c < ...` the
// first probe answers for all of them. A list has nothing until it closes, so
// one that this gives up in, or that the lexer raises in, is left with nothing.
// That holds for a list too deep to read as well: the lists inside it are not
// tried on their own.
//
// It lexes under the probes' goal and raises nothing but a lexer error.
function TGocciaParser.SkipTypeArgumentList(
  const AStarts: TGocciaTypeArgumentStarts): TGocciaTypeArgumentUses;
const
  CLOSING_WITH_ASSIGN: TGocciaTokenTypeSet = [gttGreaterEqual,
    gttRightShiftAssign, gttUnsignedRightShiftAssign];
var
  // A '>>' or '>>>' that closed a type argument list owes the lists around
  // it a '>' each, and a '>=' owes the '=' of a type parameter's default.
  OwedGreater: Integer;
  OwedAssign: Boolean;

  function PeekType: TGocciaTokenType;
  begin
    if OwedGreater > 0 then
      Result := gttGreater
    else if OwedAssign then
      Result := gttAssign
    else
      Result := PeekWithLexicalGoal(glgInputElementDiv).TokenType;
  end;

  function PeekIsContextualKeyword(const AKeyword: string): Boolean;
  begin
    Result := (PeekType = gttIdentifier) and
      (PeekWithLexicalGoal(glgInputElementDiv).Lexeme = AKeyword);
  end;

  function PeekIsName: Boolean;
  begin
    // `as`, `from`, `static` and `let` are names too, though they lex apart.
    Result := PeekType in DECLARED_NAME_TOKENS;
  end;

  // A member's name written as a word, a string or a number.
  function PeekIsPropertyName: Boolean;
  begin
    Result := IsIdentifierNameToken(PeekType) or
      (PeekType in [gttString, gttNumber, gttBigInt]);
  end;

  procedure AdvanceType;
  begin
    if OwedGreater > 0 then
      Dec(OwedGreater)
    else if OwedAssign then
      OwedAssign := False
    else
    begin
      if Assigned(FCompileProfile) then
        FCompileProfile.Count(ccTypeArgumentProbeTokens);
      PeekWithLexicalGoal(glgInputElementDiv);
      Advance;
    end;
  end;

  // Steps over the next token if it is AType.
  function SkipToken(const AType: TGocciaTokenType): Boolean;
  begin
    Result := PeekType = AType;
    if Result then
      AdvanceType;
  end;

  // The members of a qualified name, `.default.Key`. One after '.' may be
  // named with a keyword.
  function SkipMembers: Boolean;
  begin
    Result := False;
    while SkipToken(gttDot) do
    begin
      if not IsIdentifierNameToken(PeekType) then
        Exit;
      AdvanceType;
    end;
    Result := True;
  end;

  function PeekClosesAngle: Boolean;
  begin
    Result := PeekType in [gttGreater, gttRightShift, gttUnsignedRightShift] +
      CLOSING_WITH_ASSIGN;
  end;

  function CloseAngle: Boolean;
  var
    Closing: TGocciaTokenType;
  begin
    Result := PeekClosesAngle;
    if not Result then
      Exit;
    Closing := PeekType;
    AdvanceType;
    if Closing in [gttRightShift, gttRightShiftAssign] then
      OwedGreater := 1
    else if Closing in [gttUnsignedRightShift, gttUnsignedRightShiftAssign] then
      OwedGreater := 2;
    if Closing in CLOSING_WITH_ASSIGN then
      OwedAssign := True;
  end;

  function SkipType(const ADepth: Integer;
    const AAllowConditional: Boolean): Boolean; forward;

  // A type argument list from its '<', each argument ADepth deep.
  function SkipList(const ADepth: Integer;
    out AUses: TGocciaTypeArgumentUses): Boolean;
  var
    StartOffset: Integer;
    Follower: TGocciaToken;
  begin
    Result := False;
    AUses := [];
    StartOffset := Peek.Span.StartOffset;
    if Assigned(AStarts) then
      AStarts.AddOrSetValue(StartOffset, []);
    AdvanceType;
    repeat
      if not SkipType(ADepth, True) then
        Exit;
      if not SkipToken(gttComma) then
        Break;
      // A trailing comma, `Wrap<T,>`.
    until PeekClosesAngle;
    if not CloseAngle then
      Exit;
    Result := True;
    // A '>>' that closes the list around this one too, or a '>=', is an operator
    // when this one is read on its own.
    if (OwedGreater > 0) or OwedAssign then
      Exit;
    Follower := PeekWithLexicalGoal(glgInputElementDiv);
    if Follower.TokenType in CALL_TYPE_ARGUMENT_FOLLOWERS then
      Include(AUses, tauCall);
    if CanFollowConstructorTypeArguments(Previous, Follower) then
      Include(AUses, tauConstructor);
    if CanFollowInstantiationTypeArguments(Previous, Follower) then
      Include(AUses, tauInstantiation);
    if Assigned(AStarts) and (AUses <> []) then
      AStarts.AddOrSetValue(StartOffset, AUses);
  end;

  function SkipType(const ADepth: Integer;
    const AAllowConditional: Boolean): Boolean;
  var
    IsFunctionType, IsMappedType, HasExtends: Boolean;
    NameLexeme: string;
    SavedCurrent: Integer;
    SavedLexer: TGocciaLexerCheckpoint;

    // Type arguments after a name, `Map<K, V>`, if any. As in TypeScript,
    // a '<' after a line break or after a primitive type such as `string`
    // opens none, so `x` then `< y >> (0)` on the next line is a comparison.
    function SkipTypeArgumentsSuffix(const AName: string): Boolean;
    var
      ListUses: TGocciaTypeArgumentUses;
    begin
      Result := (PeekType <> gttLess) or HasLineTerminatorBeforePeek or
        IsPrimitiveTypeName(AName) or SkipList(ADepth + 1, ListUses);
    end;

    // A type parameter list, `<T extends U = V, W>`, from its '<'.
    function SkipTypeParameters: Boolean;
    var
      BeforeOut: Integer;
      BeforeOutLexer: TGocciaLexerCheckpoint;
    begin
      Result := False;
      AdvanceType;
      repeat
        // Modifiers before the name: `const T`, `in T`, `out T`, `in out T`.
        while PeekType in [gttConst, gttIn] do
          AdvanceType;
        // `out` is a modifier when a name follows, else the name.
        if PeekIsContextualKeyword(KEYWORD_OUT) then
        begin
          BeforeOut := FCurrent;
          if Assigned(FLexer) then
            BeforeOutLexer := FLexer.CreateCheckpoint;
          AdvanceType;
          if not PeekIsName then
          begin
            FCurrent := BeforeOut;
            if Assigned(FLexer) then
              FLexer.RestoreCheckpoint(BeforeOutLexer);
          end;
        end;
        if not PeekIsName then
          Exit;
        AdvanceType;
        if SkipToken(gttExtends) and not SkipType(ADepth + 1, True) then
          Exit;
        if SkipToken(gttAssign) and not SkipType(ADepth + 1, True) then
          Exit;
        if not SkipToken(gttComma) then
          Break;
      until PeekType = gttGreater;
      Result := CloseAngle and (OwedGreater = 0);
    end;

    // The attributes of an import type, `{ with: { "resolution-mode":
    // "import" } }`, from their '{'.
    function SkipImportAttributes: Boolean;
    begin
      Result := False;
      if not SkipToken(gttLeftBrace) or not IsIdentifierNameToken(PeekType) then
        Exit;
      if (Peek.Lexeme <> KEYWORD_WITH) and (Peek.Lexeme <> KEYWORD_ASSERT) then
        Exit;
      AdvanceType;
      if not SkipToken(gttColon) or not SkipToken(gttLeftBrace) then
        Exit;
      while PeekType <> gttRightBrace do
      begin
        if not PeekIsPropertyName then
          Exit;
        AdvanceType;
        if not SkipToken(gttColon) or not SkipToken(gttString) then
          Exit;
        if not SkipToken(gttComma) then
          Break;
      end;
      if not SkipToken(gttRightBrace) then
        Exit;
      SkipToken(gttComma);
      Result := SkipToken(gttRightBrace);
    end;

    // An import type from its `import`: `import("./types").Key<T>`.
    function SkipImportType: Boolean;
    begin
      Result := False;
      AdvanceType;
      if not SkipToken(gttLeftParen) or not SkipToken(gttString) then
        Exit;
      if SkipToken(gttComma) and not SkipImportAttributes then
        Exit;
      Result := SkipToken(gttRightParen) and SkipMembers and
        SkipTypeArgumentsSuffix('');
    end;

    // The key of a member in square brackets, from its '[': the parameter of
    // an index signature, `[key: string]`, or a computed name,
    // `[Symbol.iterator]`, which is read as a type is, so `[f()]` is none.
    function SkipBracketedKey: Boolean;
    var
      BeforeName: Integer;
      BeforeNameLexer: TGocciaLexerCheckpoint;
    begin
      AdvanceType;
      if PeekIsName then
      begin
        BeforeName := FCurrent;
        if Assigned(FLexer) then
          BeforeNameLexer := FLexer.CreateCheckpoint;
        AdvanceType;
        if not SkipToken(gttColon) then
        begin
          FCurrent := BeforeName;
          if Assigned(FLexer) then
            FLexer.RestoreCheckpoint(BeforeNameLexer);
        end;
      end;
      Result := SkipType(ADepth + 1, True) and SkipToken(gttRightBracket);
    end;

    // The key of a property in a destructuring pattern. A computed one is a
    // literal or a name, `[Symbol.iterator]`: the pattern is read again as a
    // type when it opens no parameter, so nothing that nests is read here.
    function SkipPatternKey: Boolean;
    begin
      if not SkipToken(gttLeftBracket) then
      begin
        Result := PeekIsPropertyName;
        if Result then
          AdvanceType;
        Exit;
      end;
      if SkipToken(gttMinus) then
        Result := PeekType in [gttNumber, gttBigInt]
      else
        Result := PeekIsName or
          (PeekType in [gttString, gttNumber, gttBigInt, gttTemplate]);
      if not Result then
        Exit;
      AdvanceType;
      Result := SkipMembers and SkipToken(gttRightBracket);
    end;

    // A parameter's name: an identifier, `this` or a destructuring pattern
    // without defaults, `{ a, b: [c] }`.
    function SkipParameterName(const ANameDepth: Integer): Boolean;
    var
      IsShorthand: Boolean;
    begin
      Result := False;
      if NestingDepthExceeded(FNestingDepth + ANameDepth) then
        Exit;
      case PeekType of
        gttLeftBracket:
          begin
            AdvanceType;
            while PeekType <> gttRightBracket do
            begin
              // An elision, `[, b]`.
              if SkipToken(gttComma) then
                Continue;
              SkipToken(gttSpread);
              if not SkipParameterName(ANameDepth + 1) or
                 not (PeekType in [gttComma, gttRightBracket]) then
                Exit;
              SkipToken(gttComma);
            end;
          end;
        gttLeftBrace:
          begin
            AdvanceType;
            while PeekType <> gttRightBrace do
            begin
              SkipToken(gttSpread);
              IsShorthand := PeekIsName;
              if not SkipPatternKey then
                Exit;
              if SkipToken(gttColon) then
              begin
                if not SkipParameterName(ANameDepth + 1) then
                  Exit;
              end
              else if not IsShorthand then
                Exit;
              if not SkipToken(gttComma) and (PeekType <> gttRightBrace) then
                Exit;
            end;
          end;
      else
        if not PeekIsName and (PeekType <> gttThis) then
          Exit;
      end;
      AdvanceType;
      Result := True;
    end;

    // A parameter list, `(name: T, ...rest: U[])`, from its '('.
    function SkipParameters: Boolean;
    begin
      Result := False;
      AdvanceType;
      while PeekType <> gttRightParen do
      begin
        SkipToken(gttSpread);
        if not SkipParameterName(ADepth + 1) then
          Exit;
        SkipToken(gttQuestion);
        if SkipToken(gttColon) and not SkipType(ADepth + 1, True) then
          Exit;
        if not SkipToken(gttComma) and (PeekType <> gttRightParen) then
          Exit;
      end;
      AdvanceType;
      Result := True;
    end;

    // A tuple member, a type or a named one, `key: T` or `key?: T`.
    function SkipTupleMember: Boolean;
    var
      BeforeName: Integer;
      BeforeNameLexer: TGocciaLexerCheckpoint;
    begin
      if IsIdentifierNameToken(PeekType) then
      begin
        BeforeName := FCurrent;
        if Assigned(FLexer) then
          BeforeNameLexer := FLexer.CreateCheckpoint;
        AdvanceType;
        SkipToken(gttQuestion);
        if not SkipToken(gttColon) then
        begin
          FCurrent := BeforeName;
          if Assigned(FLexer) then
            FLexer.RestoreCheckpoint(BeforeNameLexer);
        end;
      end;
      Result := SkipType(ADepth + 1, True);
    end;

    // A return type: a type, or a type predicate, `x is T`, `asserts x` or
    // `asserts x is T`. It can be a conditional type even in the `extends` of
    // another, `A extends () => B extends C ? D : E ? F : G`. After a line
    // break, `is` or the name after `asserts` is an object type's next member.
    function SkipReturnType: Boolean;

      function SkipIs: Boolean;
      begin
        Result := PeekIsContextualKeyword(KEYWORD_IS) and
          not HasLineTerminatorBeforePeek;
        if Result then
          AdvanceType;
      end;

    var
      BeforeTarget: Integer;
      BeforeTargetLexer: TGocciaLexerCheckpoint;
      IsAsserts: Boolean;
    begin
      if PeekIsName or (PeekType = gttThis) then
      begin
        BeforeTarget := FCurrent;
        if Assigned(FLexer) then
          BeforeTargetLexer := FLexer.CreateCheckpoint;
        IsAsserts := PeekIsContextualKeyword(KEYWORD_ASSERTS);
        AdvanceType;
        // First, since `asserts is T` is about a parameter named `asserts`.
        if SkipIs then
          Exit(SkipType(ADepth + 1, True));
        if IsAsserts and (PeekIsName or (PeekType = gttThis)) and
           not HasLineTerminatorBeforePeek then
        begin
          AdvanceType;
          Exit(not SkipIs or SkipType(ADepth + 1, True));
        end;
        FCurrent := BeforeTarget;
        if Assigned(FLexer) then
          FLexer.RestoreCheckpoint(BeforeTargetLexer);
      end;
      Result := SkipType(ADepth + 1, True);
    end;

    // A function type, `(name: T, ...rest: U[]) => R`, from its '('. When
    // the parentheses do not hold a parameter list followed by '=>',
    // AIsFunctionType is False and the cursor is back at the '(', which then
    // opens a parenthesized type.
    function SkipFunctionType(out AIsFunctionType: Boolean): Boolean;
    var
      BeforeParen: Integer;
      BeforeParenLexer: TGocciaLexerCheckpoint;
    begin
      BeforeParen := FCurrent;
      if Assigned(FLexer) then
        BeforeParenLexer := FLexer.CreateCheckpoint;
      AIsFunctionType := SkipParameters and SkipToken(gttArrow);
      if AIsFunctionType then
        Exit(SkipReturnType);
      FCurrent := BeforeParen;
      if Assigned(FLexer) then
        FLexer.RestoreCheckpoint(BeforeParenLexer);
      // A '(' is only peeked with nothing owed, so nothing was owed here.
      OwedGreater := 0;
      OwedAssign := False;
      Result := False;
    end;

    // The `readonly` before a mapped type's key or the `?` after it, if any.
    // A sign may come first, `-?` or `+readonly`, and then one has to follow.
    function SkipMappedTypeModifier(const AReadonly: Boolean): Boolean;
    var
      HasModifier: Boolean;
    begin
      Result := not (PeekType in [gttPlus, gttMinus]);
      if not Result then
        AdvanceType;
      if AReadonly then
        HasModifier := PeekIsContextualKeyword(KEYWORD_READONLY)
      else
        HasModifier := PeekType = gttQuestion;
      if not HasModifier then
        Exit;
      AdvanceType;
      Result := True;
    end;

    // A mapped type, `{ -readonly [K in T as U]-?: V; }`, from after its '{'
    // up to its '}'. When no `[K in` starts there, AIsMappedType is False and
    // the cursor is back after the '{', where an object type's members start.
    function SkipMappedType(out AIsMappedType: Boolean): Boolean;
    var
      BeforeKey: Integer;
      BeforeKeyLexer: TGocciaLexerCheckpoint;
    begin
      Result := False;
      AIsMappedType := False;
      BeforeKey := FCurrent;
      if Assigned(FLexer) then
        BeforeKeyLexer := FLexer.CreateCheckpoint;
      if SkipMappedTypeModifier(True) and SkipToken(gttLeftBracket) and
         PeekIsName then
      begin
        AdvanceType;
        AIsMappedType := SkipToken(gttIn);
      end;
      if not AIsMappedType then
      begin
        FCurrent := BeforeKey;
        if Assigned(FLexer) then
          FLexer.RestoreCheckpoint(BeforeKeyLexer);
        Exit;
      end;
      if not SkipType(ADepth + 1, True) then
        Exit;
      // The `as` clause, which renames the key.
      if SkipToken(gttAs) and not SkipType(ADepth + 1, True) then
        Exit;
      if not SkipToken(gttRightBracket) or not SkipMappedTypeModifier(False) then
        Exit;
      // Without a value type the values are `any`.
      if SkipToken(gttColon) and not SkipType(ADepth + 1, True) then
        Exit;
      SkipToken(gttSemicolon);
      Result := PeekType = gttRightBrace;
    end;

    // A member of an object type: a property, a method, an accessor or an
    // index signature, or a call or construct signature, `(x: T): U` or
    // `new (x: T): U`, whose `new` is stepped over as a method's name is.
    function SkipObjectTypeMember: Boolean;

      function SkipKey: Boolean;
      begin
        if PeekType = gttLeftBracket then
          Exit(SkipBracketedKey);
        Result := PeekIsPropertyName;
        if Result then
          AdvanceType;
      end;

    var
      IsModifier: Boolean;
    begin
      Result := False;
      if not (PeekType in [gttLeftParen, gttLess]) then
      begin
        // A modifier before the key, unless the word is the member's name.
        IsModifier := PeekIsContextualKeyword(KEYWORD_READONLY) or
          PeekIsContextualKeyword(KEYWORD_GET) or
          PeekIsContextualKeyword(KEYWORD_SET);
        if not SkipKey then
          Exit;
        if IsModifier and (PeekIsPropertyName or (PeekType = gttLeftBracket)) and
           not SkipKey then
          Exit;
        SkipToken(gttQuestion);
      end;
      if (PeekType = gttLess) and
         (not SkipTypeParameters or (PeekType <> gttLeftParen)) then
        Exit;
      if PeekType = gttLeftParen then
        Result := SkipParameters and
          (not SkipToken(gttColon) or SkipReturnType)
      else
        // A property without a type is `any`.
        Result := not SkipToken(gttColon) or SkipType(ADepth + 1, True);
    end;

    // A template literal type with substitutions, `id-${number}`.
    function SkipTemplateType: Boolean;
    var
      Span: TGocciaTokenType;
    begin
      Result := False;
      AdvanceType;
      repeat
        if not SkipType(ADepth + 1, True) or (OwedGreater > 0) or
           not SkipToken(gttRightBrace) then
          Exit;
        // The substitution's '}' ends it; what follows is the template's next
        // span, which only the template-tail goal lexes as such.
        Span := AdvanceWithLexicalGoal(glgInputElementTemplateTail).TokenType;
        if not (Span in [gttTemplateMiddle, gttTemplateTail]) then
          Exit;
      until Span = gttTemplateTail;
      Result := True;
    end;

  begin
    Result := False;
    if NestingDepthExceeded(FNestingDepth + ADepth) then
      Exit;
    HasExtends := False;
    if PeekType in [gttBitwiseOr, gttBitwiseAnd] then
      AdvanceType;
    repeat
      while PeekIsContextualKeyword(KEYWORD_KEYOF) or
            PeekIsContextualKeyword(KEYWORD_READONLY) or
            PeekIsContextualKeyword(KEYWORD_UNIQUE) do
        AdvanceType;
      // `abstract new (...) => T`, an abstract constructor type.
      if PeekIsContextualKeyword(KEYWORD_ABSTRACT) then
      begin
        SavedCurrent := FCurrent;
        if Assigned(FLexer) then
          SavedLexer := FLexer.CreateCheckpoint;
        AdvanceType;
        if PeekType <> gttNew then
        begin
          FCurrent := SavedCurrent;
          if Assigned(FLexer) then
            FLexer.RestoreCheckpoint(SavedLexer);
        end;
      end;
      if PeekIsContextualKeyword(KEYWORD_INFER) then
      begin
        // `infer` declares a type parameter, so a name follows; `infer`
        // before anything else, as in `infer`2``, is a tag.
        AdvanceType;
        if not PeekIsName then
          Exit;
        AdvanceType;
        if SkipToken(gttExtends) then
        begin
          // Its constraint, `infer U extends T`, or, where a '?' comes next
          // and a conditional type can stand, that type's `extends`.
          if not SkipType(ADepth + 1, False) then
            Exit;
          HasExtends := AAllowConditional and (PeekType = gttQuestion);
          if HasExtends then
            Break;
        end;
      end
      else
      begin
        case PeekType of
          gttTypeof:
            begin
              AdvanceType;
              if PeekType = gttImport then
              begin
                if not SkipImportType then
                  Exit;
              end
              else
              begin
                // `typeof this.key`, in a class body.
                if not PeekIsName and (PeekType <> gttThis) then
                  Exit;
                AdvanceType;
                if not SkipMembers or not SkipTypeArgumentsSuffix('') then
                  Exit;
              end;
            end;
          gttIdentifier, gttAs, gttFrom, gttStatic, gttLet:
            begin
              NameLexeme := Peek.Lexeme;
              AdvanceType;
              // Only an unqualified name can be a primitive: `string.Name<T>`
              // takes type arguments.
              if PeekType = gttDot then
                NameLexeme := '';
              if not SkipMembers or not SkipTypeArgumentsSuffix(NameLexeme) then
                Exit;
            end;
          gttString, gttNumber, gttBigInt, gttTrue, gttFalse, gttNull, gttVoid,
          gttThis, gttTemplate:
            AdvanceType;
          // A generic function type, `<T extends U = V>(x: T) => R`, or a
          // constructor type, `new (x: T) => R`.
          gttLess, gttNew:
            begin
              SkipToken(gttNew);
              if (PeekType = gttLess) and not SkipTypeParameters then
                Exit;
              if (PeekType <> gttLeftParen) or
                 not SkipFunctionType(IsFunctionType) then
                Exit;
            end;
          gttImport:
            if not SkipImportType then
              Exit;
          // A negative number, `-1`.
          gttMinus:
            begin
              AdvanceType;
              if not (PeekType in [gttNumber, gttBigInt]) then
                Exit;
              AdvanceType;
            end;
          gttTemplateHead:
            if not FAllowsTypeScriptOnlySyntax or not SkipTemplateType then
              Exit;
          gttLeftParen:
            if not SkipFunctionType(IsFunctionType) then
            begin
              if IsFunctionType then
                Exit;
              AdvanceType;
              if not SkipType(ADepth + 1, True) or
                 not SkipToken(gttRightParen) then
                Exit;
            end;
          // A tuple type, `[A, B]`, whose members may be named, `[key: A]`.
          gttLeftBracket:
            begin
              AdvanceType;
              while PeekType <> gttRightBracket do
              begin
                SkipToken(gttSpread);
                if not SkipTupleMember then
                  Exit;
                SkipToken(gttQuestion);
                if not SkipToken(gttComma) and
                   (PeekType <> gttRightBracket) then
                  Exit;
              end;
              AdvanceType;
            end;
          // A mapped type or an object type, `{ k: "v" }`. A value such as
          // `{ k: f() }` is neither.
          gttLeftBrace:
            begin
              AdvanceType;
              if not SkipMappedType(IsMappedType) and IsMappedType then
                Exit;
              while not IsMappedType and (PeekType <> gttRightBrace) do
              begin
                if not SkipObjectTypeMember then
                  Exit;
                // Members end at ';', ',' or a line break.
                if not SkipToken(gttSemicolon) and not SkipToken(gttComma) and
                   (PeekType <> gttRightBrace) and
                   ((OwedGreater > 0) or not HasLineTerminatorBeforePeek) then
                  Exit;
              end;
              AdvanceType;
            end;
        else
          Exit;
        end;
        // An array type, `T[]`, or an indexed access, `T[K]`. As in
        // TypeScript, a '[' after a line break starts no postfix.
        while (PeekType = gttLeftBracket) and not HasLineTerminatorBeforePeek do
        begin
          AdvanceType;
          if SkipToken(gttRightBracket) then
            Continue;
          if not SkipType(ADepth + 1, True) or
             not SkipToken(gttRightBracket) then
            Exit;
        end;
      end;
    until not (SkipToken(gttBitwiseOr) or SkipToken(gttBitwiseAnd));
    if AAllowConditional and not HasExtends and SkipToken(gttExtends) then
    begin
      if not SkipType(ADepth + 1, False) then
        Exit;
      HasExtends := True;
    end;
    Result := not HasExtends or
      (SkipToken(gttQuestion) and SkipType(ADepth + 1, True) and
       SkipToken(gttColon) and SkipType(ADepth + 1, True));
  end;

begin
  OwedGreater := 0;
  OwedAssign := False;
  SkipList(0, Result);
end;

// Whether AFollower, the token after AGreater, lets the list that AGreater
// closes be a constructor's type arguments. A JavaScript file takes only what
// ends a `new` expression or opens its arguments, since `new a < b > /c/d`
// compares there.
//
// TypeScript source takes what TypeScript's own parser does
// (parser.ts, canFollowTypeArgumentsInExpression): any token after a line
// break, a binary operator, a template literal (a typed tag inside `new`), and
// a token that cannot start an expression, but never '<', '+', '-' or a token
// that starts with '>'. Of the binary operators only '/' starts an expression
// too. TypeScript also closes the list before '.' and '?.', where it then
// reports the member access, and before '[' on the next line; this parser reads
// none of those.
//
// TYPESCRIPT_EXPRESSION_STARTS is TypeScript's isStartOfExpression without the
// tokens the other two sets hold. IsAwaitOperandStart lists what starts an operand too; it
// takes `as`, an operator here, and not '/=', which TypeScript counts as the
// start of a regular expression.
function TGocciaParser.CanFollowConstructorTypeArguments(const AGreater,
  AFollower: TGocciaToken): Boolean;
const
  ENDS_OR_OPENS_ARGUMENTS: TGocciaTokenTypeSet = [gttLeftParen, gttSemicolon,
    gttComma, gttRightParen, gttRightBracket, gttRightBrace, gttEOF];
  NEVER_FOLLOWS: TGocciaTokenTypeSet = [gttLess, gttPlus, gttMinus,
    gttGreater, gttGreaterEqual, gttRightShift, gttRightShiftAssign,
    gttUnsignedRightShift, gttUnsignedRightShiftAssign, gttDot,
    gttOptionalChaining, gttLeftBracket];
begin
  if AFollower.TokenType in ENDS_OR_OPENS_ARGUMENTS then
    Exit(True);
  if not FAllowsTypeScriptOnlySyntax or
     (AFollower.TokenType in NEVER_FOLLOWS) then
    Exit(False);
  Result := not (AFollower.TokenType in TYPESCRIPT_EXPRESSION_STARTS) or
    HasLineTerminatorBetween(AGreater, AFollower) or
    ((AFollower.TokenType = gttIdentifier) and
     (AFollower.Lexeme = KEYWORD_SATISFIES));
end;

// Whether AFollower, the token after AGreater and the one at the cursor, lets
// the list that AGreater closes be the type arguments of a value that no call
// follows: TypeScript's instantiation expression, `const g = f<string>;`,
// erased to `const g = f;`. Only TypeScript source has one.
//
// TypeScript reads one where it reads a constructor's
// (CanFollowConstructorTypeArguments), and before a '[' on the next line,
// which then indexes the value. It reads one before '.' and '?.' too, and
// reports a member access after it (TS1477, "An instantiation expression
// cannot be followed by a property access"); so here a '.' keeps the
// comparison, as after `new`, and a '?.' takes the list only when a call or an
// index follows it, `f<string>?.(x)`. A '(' or a template makes the list a
// call's (tauCall).
//
// Unlike after `new`, a '/' on the same line keeps the comparison (below).
//
// A `.tsx` file reads the list only before a token that no operand starts
// with, so that no comparison that runs there changes (#3443): not after a
// line break, and not before '[', '/', `as`, `satisfies` or a name, where
// `a < b > c` compares.
function TGocciaParser.CanFollowInstantiationTypeArguments(const AGreater,
  AFollower: TGocciaToken): Boolean;
const
  STARTS_OPERAND = TYPESCRIPT_EXPRESSION_STARTS + [gttLeftBracket, gttSlash,
    gttAs];
var
  SavedCurrent: Integer;
  SavedLexer: TGocciaLexerCheckpoint;
begin
  if not FAllowsTypeScriptOnlySyntax or
     (AFollower.TokenType in CALL_TYPE_ARGUMENT_FOLLOWERS) or
     (FIsTSXFile and (AFollower.TokenType in STARTS_OPERAND)) then
    Exit(False);
  case AFollower.TokenType of
    // A '/' on the list's line keeps the comparison with the regular
    // expression it starts, `a < b > /x/.test(s)`, which runs as that; it
    // divides in TypeScript, which then refuses the rest.
    gttLeftBracket, gttSlash:
      Result := HasLineTerminatorBetween(AGreater, AFollower);
    gttOptionalChaining:
      begin
        SavedCurrent := FCurrent;
        if Assigned(FLexer) then
          SavedLexer := FLexer.CreateCheckpoint;
        Advance;
        Result := PeekWithLexicalGoal(glgInputElementDiv).TokenType in
          [gttLeftParen, gttLeftBracket];
        FCurrent := SavedCurrent;
        if Assigned(FLexer) then
          FLexer.RestoreCheckpoint(SavedLexer);
      end;
  else
    Result := CanFollowConstructorTypeArguments(AGreater, AFollower);
  end;
end;

// Whether the '<' at the cursor opens type arguments for one of AUses, and if
// so steps over them (SkipTypeArgumentList) and gives that use in AUse; the
// first of AUses that the list can belong to, in the order of the type.
// Otherwise the cursor and the lexer are back where they were, and the '<' is
// left to the relational operator.
//
// AStarts is a caller's own memo, for a scan over tokens that were lexed
// before: they are fixed, so what a list reads as there may not be what it
// reads as once the tokens are lexed again. Without one the parser's memo
// serves, for a '<' that has no token after it yet.
function TGocciaParser.TryReadTypeArgumentList(
  const AUses: TGocciaTypeArgumentUses;
  const AStarts: TGocciaTypeArgumentStarts;
  out ATypeArguments: TGocciaTypeRangeArray;
  out AUse: TGocciaTypeArgumentUse): Boolean;
var
  SavedCurrent: Integer;
  SavedLexer: TGocciaLexerCheckpoint;
  Starts: TGocciaTypeArgumentStarts;
  Known, Found: TGocciaTypeArgumentUses;
  Use: TGocciaTypeArgumentUse;
begin
  Result := False;
  ATypeArguments := nil;
  AUse := Low(TGocciaTypeArgumentUse);
  SavedCurrent := FCurrent;
  if Assigned(FLexer) then
    SavedLexer := FLexer.CreateCheckpoint;
  try
    if CheckWithLexicalGoal(gttLess, glgInputElementDiv) then
    begin
      Starts := AStarts;
      if not Assigned(Starts) and
         (not Assigned(FLexer) or (FCurrent = FTokens.Count - 1)) then
      begin
        if not Assigned(FTypeArgumentStarts) then
          FTypeArgumentStarts := TGocciaTypeArgumentStarts.Create;
        Starts := FTypeArgumentStarts;
      end;
      if not (Assigned(Starts) and
          Starts.TryGetValue(FTokens[FCurrent].Span.StartOffset, Known) and
          (Known * AUses = [])) then
      begin
        Found := SkipTypeArgumentList(Starts) * AUses;
        for Use := Low(TGocciaTypeArgumentUse) to High(TGocciaTypeArgumentUse) do
          if Use in Found then
          begin
            AUse := Use;
            Result := True;
            Break;
          end;
      end;
    end;
  except
    on E: TGocciaLexerError do
      Result := False;
  end;
  if Result then
    ATypeArguments := TypeRangesBetween(tsTypeArguments, SavedCurrent, FCurrent)
  else
  begin
    FCurrent := SavedCurrent;
    if Assigned(FLexer) then
      FLexer.RestoreCheckpoint(SavedLexer);
  end;
end;

// The type arguments of a `new` expression, in JavaScript files too, where
// GocciaScript erases them as it does annotations.
function TGocciaParser.TryCollectNewExpressionTypeArguments(
  out ATypeArguments: TGocciaTypeRangeArray;
  const AStarts: TGocciaTypeArgumentStarts): Boolean;
var
  Use: TGocciaTypeArgumentUse;
begin
  Result := TryReadTypeArgumentList([tauConstructor], AStarts, ATypeArguments,
    Use);
end;

// FTypeArgumentStarts holds source offsets, so what one call finds out about
// the '<' tokens after AOffset serves the later ones, and a chain such as
// `new a < (new a < (new a < (b)))` is not read again from each.
function TGocciaParser.NewTypeArgumentsEnd(const AOffset: Integer): Integer;
var
  TypeRanges: TGocciaTypeRangeArray;
begin
  FLexer.Restart(AOffset, MaxInt);
  FCurrent := 0;
  // The probe consults and adds to the offsets only once the '<' is a token.
  PeekWithLexicalGoal(glgInputElementDiv);
  if TryCollectNewExpressionTypeArguments(TypeRanges) then
    Result := Previous.Span.EndOffset
  else
    Result := -1;
end;

// Call-site type arguments (`fn<T>(x)`, `obj.fn<T>(x)`, `tag<T>`...``), and
// those of a value that no call follows (`const g = fn<string>;`, TypeScript's
// instantiation expression), which AInstantiation tells apart.
//
// They are read for TypeScript source (FAllowsTypeScriptOnlySyntax), and in
// any source for a JSX element (below). GocciaScript erases type syntax in
// JavaScript files too, but call-site type arguments are the one construct
// that collides with a valid JavaScript reading: `a < b > (c)` is a comparison
// chain in a `.js` file and a generic call in a `.ts` file. tsc, esbuild and
// bun all draw the line at the file extension, and so does the Type
// Annotations proposal, which leaves generic call syntax out for this exact
// reason.
//
// A call's list is followed by a '(' or a template
// (CALL_TYPE_ARGUMENT_FOLLOWERS); a value's by what
// CanFollowInstantiationTypeArguments takes, which is TypeScript's rule
// (canFollowTypeArgumentsInExpression). AArgumentsOnly takes the '(' alone:
// after `new X` with no argument list, and in a decorator.
//
// A JSX element's type arguments (`<Foo<string> />`) reach the parser as the
// type arguments of the call the JSX transformer writes for the element:
// `createElement<string>(Foo, null)`. Nothing the file wrote can put a '<'
// after that callee, so in any file the '<' opens type arguments, and the
// transformer has already matched its '>'. They are stepped over whatever they
// hold (TrySkipElementTypeArguments).
function TGocciaParser.TryCollectCallExpressionTypeArguments(
  out ATypeArguments: TGocciaTypeRangeArray;
  out AInstantiation: Boolean;
  const AArgumentsOnly: Boolean;
  const AStarts: TGocciaTypeArgumentStarts): Boolean;
var
  SavedCurrent: Integer;
  SavedLexer: TGocciaLexerCheckpoint;
  Use: TGocciaTypeArgumentUse;
begin
  ATypeArguments := nil;
  AInstantiation := False;
  if FollowsPreprocessorText then
    Exit(TrySkipElementTypeArguments(ATypeArguments));
  if not FAllowsTypeScriptOnlySyntax then
    Exit(False);

  SavedCurrent := FCurrent;
  if Assigned(FLexer) then
    SavedLexer := FLexer.CreateCheckpoint;
  if AArgumentsOnly then
    Result := TryReadTypeArgumentList([tauCall], AStarts, ATypeArguments, Use)
  else
    Result := TryReadTypeArgumentList([tauCall, tauInstantiation], AStarts,
      ATypeArguments, Use);
  AInstantiation := Result and (Use = tauInstantiation);
  if Result and AArgumentsOnly and
     (PeekWithLexicalGoal(glgInputElementDiv).TokenType <> gttLeftParen) then
  begin
    Result := False;
    ATypeArguments := nil;
    FCurrent := SavedCurrent;
    if Assigned(FLexer) then
      FLexer.RestoreCheckpoint(SavedLexer);
  end;
end;

// Steps over the type arguments the JSX transformer copied for an element,
// from their '<' to the '>' it matched, unless there are none, `<Foo<> />`.
// They are followed by the '(' it wrote.
function TGocciaParser.TrySkipElementTypeArguments(
  out ATypeArguments: TGocciaTypeRangeArray): Boolean;
var
  BracketDepth, Depth, SavedCurrent: Integer;
  SavedLexer: TGocciaLexerCheckpoint;
  HasTypeArgument: Boolean;
begin
  Result := False;
  ATypeArguments := nil;
  SavedCurrent := FCurrent;
  if Assigned(FLexer) then
    SavedLexer := FLexer.CreateCheckpoint;
  try
    if CheckWithLexicalGoal(gttLess, glgInputElementDiv) then
    begin
      BracketDepth := 0;
      Depth := 0;
      HasTypeArgument := False;
      repeat
        if Assigned(FCompileProfile) then
          FCompileProfile.Count(ccTypeArgumentProbeTokens);
        case PeekWithLexicalGoal(glgInputElementDiv).TokenType of
          gttLess: Inc(Depth);
          gttGreater: Dec(Depth);
          gttRightShift: Dec(Depth, 2);
          gttUnsignedRightShift: Dec(Depth, 3);
          gttComma:;
          gttLeftParen, gttLeftBracket, gttLeftBrace:
            begin
              HasTypeArgument := True;
              Inc(BracketDepth);
            end;
          gttRightParen, gttRightBracket, gttRightBrace:
            Dec(BracketDepth);
          gttTemplateHead:
            begin
              HasTypeArgument := True;
              SkipTemplateLiteral;
              Continue;
            end;
        else
          HasTypeArgument := True;
        end;
        Advance;
      until (Depth <= 0) or IsAtEnd;
      Result := HasTypeArgument and (Depth = 0) and (BracketDepth = 0) and
        (PeekWithLexicalGoal(glgInputElementDiv).TokenType = gttLeftParen);
    end;
  except
    on E: TGocciaLexerError do
      Result := False;
  end;
  if Result then
    ATypeArguments := TypeRangesBetween(tsTypeArguments, SavedCurrent, FCurrent)
  else
  begin
    FCurrent := SavedCurrent;
    if Assigned(FLexer) then
      FLexer.RestoreCheckpoint(SavedLexer);
  end;
end;

// Whether the token before the current one ends in text a preprocessor
// wrote: the JSX transformer's factory callee, before the type arguments it
// copies, whatever the factory is (`h`, `React.createElement`, `lib.default`).
// The transformer anchors both edges of every construct it rewrites whole,
// so the `)` that closes an element ends exactly where the element does, and
// `<A /> < b > (c)` is still a comparison. The factory callee is the one
// written text that ends with no anchor and runs into copied text.
function TGocciaParser.FollowsPreprocessorText: Boolean;
var
  OriginalEnd: Integer;
begin
  if not Assigned(FPreprocessorOriginMap) or (FCurrent <= 0) or
     (FCurrent > FTokens.Count) then
    Exit(False);
  Result := not FPreprocessorOriginMap.Map(
    FTokens[FCurrent - 1].Span.EndOffset, obEnd, OriginalEnd);
end;

procedure TGocciaParser.SkipUntilSemicolon(const AMode: TSkipSemicolonMode);
type
  TSkipTypeKind = (
    stkNone,
    stkAnnotation,
    stkTypeParameters,
    stkArrowReturnType,
    stkAssertion
  );
var
  StartIndex, TypeAngleDepth, TypeStartIndex, TernaryDepth: Integer;
  AssertionExtends, ClosingAngles, LastTopParenStart: Integer;
  // The `}` of the last arrow function's block body at the statement's own
  // depth, or -1: no call, index or operator goes on from it.
  ArrowBodyClose: Integer;
  // The `(` and `)` of the last parenthesised group stepped over at the
  // statement's own depth, or -1, and where an arrow's `async` stands.
  GroupOpen, GroupClose, AsyncIndex: Integer;
  ArrowIsAsync: Boolean;
  SavedInAsyncFunction: Integer;
  TypeKind: TSkipTypeKind;
  OpenerFollowsImport, InInitializer, IsAssertionKeyword: Boolean;
  ClosedTypeArguments, StepsGroups, OpensArrowBody: Boolean;
  ScanState: TScanLexicalState;
  CurrentType: TGocciaTokenType;
  // The angle brackets of a skipped alias's type, walked as far as a line
  // break after a '>=' needs them (IsAutomaticSemicolonPoint).
  AliasWalk: TTypeAliasAngleWalk;

  // Enters a tracked top-level type position starting at the next token.
  procedure EnterTypePosition(const AKind: TSkipTypeKind;
    const AAngleDepth: Integer = 0);
  begin
    TypeKind := AKind;
    TypeAngleDepth := AAngleDepth;
    AssertionExtends := 0;
    LastTopParenStart := -1;
    TypeStartIndex := FCurrent + 1;
  end;

  // Whether the `=>` at Peek belongs to a function or constructor type inside
  // an arrow function's return type rather than opening the arrow body.
  function ArrowContinuesFunctionReturnType: Boolean;
  var
    BeforeParen: TGocciaToken;
  begin
    if (FCurrent <= TypeStartIndex) or
       (FTokens[FCurrent - 1].TokenType <> gttRightParen) or
       (LastTopParenStart < TypeStartIndex) or
       OpenerFollowsImport then
      Exit(False);
    if LastTopParenStart > TypeStartIndex then
    begin
      BeforeParen := FTokens[LastTopParenStart - 1];
      if not ((BeforeParen.TokenType in [gttArrow, gttNew, gttGreater,
               gttRightShift, gttUnsignedRightShift, gttExtends, gttQuestion,
               gttColon]) or
              ((BeforeParen.TokenType = gttIdentifier) and
               (BeforeParen.Lexeme = KEYWORD_IS))) then
        Exit(False);
    end;
    Result := IsFunctionTypeParameterList(LastTopParenStart + 1, FCurrent - 2);
  end;

  // Whether ATokenType on a new line continues a preceding expression as a
  // binary, assignment, conditional or comma operator (not unary prefix
  // operators, `=>`, or postfix call/member/template openers).
  function TokenContinuesBinaryExpression(
    const ATokenType: TGocciaTokenType): Boolean;
  begin
    case ATokenType of
      gttNot, gttBitwiseNot, gttTypeof, gttVoid, gttDelete, gttNew,
      gttSpread, gttArrow:
        Result := False;
    else
      Result := TokenRequiresFollowingOperand(ATokenType);
    end;
  end;

  // Token-level line-break continuation for skipped statements and a skipped
  // `var` outside real type positions: continues after an operator expecting
  // an operand (via ScanState, excluding restricted-production keywords and
  // adding optional chaining), across a member '.', or (inside an
  // initializer/expression) before a binary/assignment/conditional operator,
  // '.', '?.', '(', '[' or a template literal. TypeScript operator words
  // (`keyof`, `readonly`, `infer`, `unique`, `abstract`, `asserts`, `is`) are
  // treated as ordinary identifiers.
  function StatementContinuesAcrossLineBreak(
    const AInExpression: Boolean): Boolean;
  var
    PreviousToken: TGocciaToken;
  begin
    if FCurrent < 1 then
      Exit(False);
    PreviousToken := FTokens[FCurrent - 1];
    if PreviousToken.TokenType = gttDot then
      Exit(DotContinuesAcrossLineBreak(DefaultLexicalGoal));
    if not AInExpression then
      Exit((PreviousToken.TokenType = gttVar) or
        (Peek.TokenType in [gttAssign, gttColon]));
    if (PreviousToken.TokenType = gttOptionalChaining) or
       ((FCurrent > StartIndex) and ScanState.NeedsOperand and
        not (PreviousToken.TokenType in [gttReturn, gttThrow, gttBreak,
          gttContinue])) then
      Exit(True);
    Result := (Peek.TokenType in [gttLeftParen, gttLeftBracket, gttDot,
      gttOptionalChaining, gttTemplate, gttTemplateHead]) or
      TokenContinuesBinaryExpression(Peek.TokenType);
  end;

  function IsUnescapedTypeKeywordAt(const AIndex: Integer): Boolean;
  var
    Token: TGocciaToken;
  begin
    Token := FTokens[AIndex];
    Result := (Token.TokenType = gttIdentifier) and
      (Token.Lexeme = KEYWORD_TYPE) and not Token.ContainsEscape;
  end;

  // Whether the '=' at Peek, the first token of its line, is the one the name
  // of an `import type` is waiting for, directly after the name:
  //
  //   import type Shapes
  //     = require("./shapes.js")
  //
  // TypeScript's declaration takes its '=' there on any line, so the '=' is
  // not a token the grammar refuses, and rule 1 of ES2026 §12.10.1 Rules of
  // Automatic Semicolon Insertion inserts a semicolon at a line break only
  // before one that is. The skip starts at the name, after the `type`
  // (ssmTypeDeclaration). A type alias reads its head, and an '=' on a later
  // line, before its skip (SkipTypeAliasDeclaration).
  function AssignContinuesImportTypeName: Boolean;
  begin
    Result := (AMode = ssmTypeDeclaration) and
      (Peek.TokenType = gttAssign) and (StartIndex >= 1) and
      (FCurrent - 1 = StartIndex) and
      IsUnescapedTypeKeywordAt(StartIndex - 1) and
      IsIdentifierNameToken(FTokens[StartIndex].TokenType);
  end;

  // A line break ends the skipped statement under ASI — except where a
  // semicolon could not legally be inserted anyway. Since '<' and '>' are not
  // depth-counted below, that carve-out is what keeps a type argument list
  // broken across lines together:
  //
  //   type Handler = Map<
  //     string,
  //     number
  //   >;
  //
  // The line breaks there follow a '<' or a ',' (neither can end a statement)
  // or precede a '>' (which cannot start one), so none of them is an ASI point.
  // A relational expression like `var x = 1 < 2` followed by a new statement
  // still breaks at the newline, because its break sits after a complete
  // operand.
  //
  // The same reasoning covers the rest of a type body. A break after the '='
  // of a type alias, or after a type operator that is still waiting for its
  // operand, leaves an incomplete type; a break before an infix type operator
  // is a break before a token that can start neither a statement nor a type.
  // TypeScript's own formatting puts the operator at the head of its line, so
  // both halves are needed for the ordinary multi-line union:
  //
  //   export type GroupId =
  //     | 'names'
  //     | 'functions';
  //
  // Without the '=' carve-out the skip ended after the '=' and the type body
  // was left behind as runtime code; without the leading-operator carve-out it
  // ended again at each '|', and the erased declaration's members were parsed
  // as statements starting with '|'.
  //
  // An alias's '=' may start a line as well as end one: `type GroupId` /
  // newline / `= 'names'` is one alias. SkipTypeAliasDeclaration reads that
  // '=' before the skip of the type starts, and AssignContinuesImportTypeName
  // the one of an `import type`.
  //
  // The '.' of a qualified name is the same on both sides: `typeof shapes.` /
  // newline / `unit` and `typeof shapes` / newline / `.unit` are one type,
  // since no statement starts with a '.', and a word after one is the member
  // it names. A '.' that ends a line names nothing when no word starts the
  // next line, or when that line is a statement of its own
  // (NextLineStartsStatementAfterDot): the skip ends there, as the annotation
  // collector's type does (CollectTypeAnnotationTokens).
  function IsAutomaticSemicolonPoint: Boolean;
  var
    PreviousToken: TGocciaToken;
  begin
    if not (FAutomaticSemicolonInsertion or
            (AMode = ssmExpressionStatement)) or
       not HasLineTerminatorBeforePeek or (FCurrent < 1) then
      Exit(False);
    // A statement starts at its first token: a line break before it, as
    // after the `)` of a loop's head, ends nothing.
    if (AMode in [ssmStatement, ssmExpressionStatement]) and
       (FCurrent = StartIndex) then
      Exit(False);
    PreviousToken := FTokens[FCurrent - 1];
    if (PreviousToken.TokenType in [gttLess, gttComma, gttAssign]) or
       (Peek.TokenType in [gttGreater, gttRightShift,
         gttUnsignedRightShift]) then
      Exit(False);
    if AMode in [ssmTypeAlias, ssmTypeDeclaration] then
    begin
      // A '>=', '>>=' or '>>>=' holds an '=' after the angle brackets it
      // closes. In an alias's type a break after one leaves the alias waiting
      // for a type, as a break after '=' does, where that '=' is a type
      // parameter's default, inside a '<' opened at the type's top level that
      // is still open (`type F = <T extends Array<number>=` and then
      // `number[]>() => T`). Anywhere else it leaves nothing waiting, and the
      // rule below decides: `type T = Array<number>=` ends at its line break.
      // One that closes the alias's own type parameter list was split before
      // the skip, so its '=' is the alias's (`type Box<T>=` and then `T[]`).
      if (AMode = ssmTypeAlias) and
         (PreviousToken.TokenType in [gttGreaterEqual, gttRightShiftAssign,
           gttUnsignedRightShiftAssign]) then
      begin
        WalkTypeAliasAngles(AliasWalk, FCurrent - 1);
        if (AliasWalk.FaultIndex < 0) and (AliasWalk.TopAngleDepth > 0) then
          Exit(False);
      end;
      Exit(not AssignContinuesImportTypeName and
        ((FCurrent = StartIndex) or
         not TypeContinuesAcrossLineBreak(FCurrent - 1, TypeStartIndex,
           OpenerFollowsImport, DefaultLexicalGoal)));
    end;
    if AMode = ssmAmbientDeclaration then
    begin
      if TypeKind <> stkNone then
        Result := not ((TypeKind = stkAnnotation) and
            (Peek.TokenType = gttAssign)) and
          not TypeContinuesAcrossLineBreak(FCurrent - 1, TypeStartIndex,
            OpenerFollowsImport, DefaultLexicalGoal)
      else
        // The name of an ambient declaration may follow the keyword, or a
        // generator's `*`, on a later line (RequireAmbientDeclarationName).
        Result := not ((PreviousToken.TokenType in [gttLet, gttConst, gttVar,
            gttFunction]) or
          ((PreviousToken.TokenType = gttStar) and (FCurrent >= 2) and
           (FTokens[FCurrent - 2].TokenType = gttFunction)) or
          (Peek.TokenType in [gttAssign, gttColon]));
      Exit;
    end;
    if TypeKind <> stkNone then
    begin
      if (TypeKind = stkAnnotation) and (Peek.TokenType = gttAssign) then
        Exit(False);
      if TypeContinuesAcrossLineBreak(FCurrent - 1, TypeStartIndex,
           OpenerFollowsImport, glgInputElementDiv) then
        Exit(False);
      if (TypeKind = stkAssertion) and
         TokenContinuesBinaryExpression(Peek.TokenType) then
      begin
        TypeKind := stkNone;
        Exit(False);
      end;
      Exit(True);
    end;
    // An arrow function is an AssignmentExpression (ES2026 §15.3), no operand
    // of a call, an index or an operator, so after its block body only a `,`
    // or a conditional's `:` goes on (`x = () => {}` and then a line that
    // starts with `[` or `(`).
    if (ArrowBodyClose >= 0) and (FCurrent - 1 = ArrowBodyClose) then
      Exit(not (Peek.TokenType in [gttComma, gttColon]));
    Result := not StatementContinuesAcrossLineBreak(
      (AMode in [ssmStatement, ssmExpressionStatement]) or InInitializer);
  end;

begin
  StartIndex := FCurrent;
  AliasWalk := StartTypeAliasAngleWalk(StartIndex);
  TypeAngleDepth := 0;
  TypeStartIndex := FCurrent;
  TernaryDepth := 0;
  AssertionExtends := 0;
  LastTopParenStart := -1;
  ArrowBodyClose := -1;
  GroupOpen := -1;
  GroupClose := -1;
  TypeKind := stkNone;
  OpenerFollowsImport := False;
  InInitializer := False;
  InitScanLexicalState(ScanState);
  try
    while True do
    begin
      // Choose the lexical goal from ScanState so '/' divides after a complete
      // operand (including a same-line non-null '!') inside skipped expressions
      // and brackets, while keeping the default RegExp goal at top level
      // outside initializers/statements so an ASI exit never turns a leading
      // regex on the next statement into division.
      if ScanState.NeedsOperand or
         ((FScanBracketTop = ScanState.StackBase) and
          not (((AMode in [ssmStatement, ssmExpressionStatement]) or
                ((AMode in [ssmAmbientDeclaration, ssmVarDeclaration]) and
                 InInitializer)) and
               (TypeKind in [stkNone, stkAssertion]))) then
        CurrentType := PeekWithLexicalGoal(glgInputElementRegExp).TokenType
      else
        CurrentType := PeekWithLexicalGoal(glgInputElementDiv).TokenType;
      if CurrentType = gttEOF then
        Break;

      if FScanBracketTop = ScanState.StackBase then
      begin
        if (CurrentType = gttRightBrace) or IsAutomaticSemicolonPoint then
          Exit;
        if CurrentType = gttSemicolon then
        begin
          Advance;
          Exit;
        end;
      end;

      // A bracket of a skipped statement, or of a skipped `var` declaration's
      // initializer outside a type, is stepped over as the brackets of a
      // skipped block are (SkipToGroupClose, as SkipBlock calls it), with the
      // goal each token there needs, and an `async` or a `*` there makes
      // `await` or `yield` an operator, as in a block: this scan's own goal
      // takes a `/` inside a bracket after the `}` of a block for a
      // division, as in `() => { if (a) {} /re/.test(s); }`. The
      // bracket and its closer are this scan's, so after the group, which
      // ends an operand at the statement's own level, a `/` divides. A
      // template there is stepped over the same way (SkipTemplateAsGroups).
      StepsGroups := (FScanBracketTop = ScanState.StackBase) and
        (TypeKind = stkNone) and
        ((AMode in [ssmStatement, ssmExpressionStatement]) or
         ((AMode = ssmVarDeclaration) and InInitializer));
      if StepsGroups and (CurrentType in [gttTemplateHead, gttTemplate]) then
      begin
        SkipTemplateAsGroups;
        FinishScanTemplate(ScanState);
        Continue;
      end;
      if StepsGroups and
         (CurrentType in [gttLeftParen, gttLeftBracket, gttLeftBrace]) then
      begin
        OpensArrowBody := (CurrentType = gttLeftBrace) and (FCurrent > 0) and
          (FTokens[FCurrent - 1].TokenType = gttArrow);
        // The body of an `async` arrow, `async (a) => {` or `async a => {`,
        // is skipped as an async function's: `await` there is the operator.
        AsyncIndex := -1;
        if OpensArrowBody and (FCurrent >= 3) then
          if (FTokens[FCurrent - 2].TokenType = gttRightParen) and
             (FCurrent - 2 = GroupClose) then
            AsyncIndex := GroupOpen - 1
          else if FTokens[FCurrent - 2].TokenType = gttIdentifier then
            AsyncIndex := FCurrent - 3;
        ArrowIsAsync := (AsyncIndex >= 0) and
          (FTokens[AsyncIndex].TokenType = gttIdentifier) and
          (FTokens[AsyncIndex].Lexeme = KEYWORD_ASYNC) and
          not FTokens[AsyncIndex].ContainsEscape and
          not HasLineTerminatorBetween(FTokens[AsyncIndex],
            FTokens[AsyncIndex + 1]) and
          ((AsyncIndex = 0) or
           not (FTokens[AsyncIndex - 1].TokenType in [gttDot,
             gttOptionalChaining, gttHash]));
        if CurrentType = gttLeftParen then
          GroupOpen := FCurrent;
        AdvanceScanLexicalState(ScanState, CurrentType);
        Advance;
        SavedInAsyncFunction := FInAsyncFunction;
        if ArrowIsAsync then
          FInAsyncFunction := 1;
        try
          case CurrentType of
            gttLeftParen:
              SkipToGroupClose(gttLeftParen, gttRightParen, False, True);
            gttLeftBracket:
              SkipToGroupClose(gttLeftBracket, gttRightBracket, False, True);
          else
            SkipToGroupClose(gttLeftBrace, gttRightBrace,
              FScanBracketStack[FScanBracketTop - 1].Kind = sbkBlockBrace,
              True);
          end;
        finally
          FInAsyncFunction := SavedInAsyncFunction;
        end;
        if CurrentType = gttLeftParen then
          GroupClose := FCurrent;
        if OpensArrowBody and Check(gttRightBrace) then
          ArrowBodyClose := FCurrent;
        Continue;
      end;

      // Skip template literals whole so a substitution's closing '}' is not
      // miscounted as a structural brace (see SkipTemplateLiteral).
      if CurrentType in [gttTemplateHead, gttTemplate] then
      begin
        SkipTemplateLiteral;
        FinishScanTemplate(ScanState);
        Continue;
      end;

      // Track real type positions at top level inside skipped ambient
      // declarations (`declare let/const/var/function`) and skipped `var`
      // statements so binding names and initializers do not use the type rule
      // while annotations, type parameters, `as`/`satisfies` types and arrow
      // return types still do.
      ClosedTypeArguments := False;
      if (FScanBracketTop = ScanState.StackBase) and
         (AMode in [ssmAmbientDeclaration, ssmVarDeclaration, ssmStatement,
           ssmExpressionStatement]) then
      begin
        if TypeKind <> stkNone then
        begin
          case CurrentType of
            gttLess:
              if (TypeKind = stkAssertion) and (TypeAngleDepth = 0) and
                 (FCurrent > TypeStartIndex) and
                 (HasLineTerminatorBeforePeek or
                  not TokenTakesTypeArguments(FTokens[FCurrent - 1],
                    OpenerFollowsImport)) then
                TypeKind := stkNone
              else
                Inc(TypeAngleDepth);
            gttGreater, gttRightShift, gttUnsignedRightShift,
            gttGreaterEqual, gttRightShiftAssign, gttUnsignedRightShiftAssign:
              begin
                case CurrentType of
                  gttGreater, gttGreaterEqual: ClosingAngles := 1;
                  gttRightShift, gttRightShiftAssign: ClosingAngles := 2;
                else
                  ClosingAngles := 3;
                end;
                if TypeAngleDepth = 0 then
                begin
                  if TypeKind = stkAssertion then
                    TypeKind := stkNone;
                end
                else
                begin
                  ClosedTypeArguments := (TypeKind = stkAssertion) and
                    (TypeAngleDepth = ClosingAngles) and
                    (CurrentType in [gttGreater, gttRightShift,
                      gttUnsignedRightShift]);
                  Dec(TypeAngleDepth, ClosingAngles);
                  if TypeAngleDepth <= 0 then
                  begin
                    TypeAngleDepth := 0;
                    if CurrentType in [gttGreaterEqual, gttRightShiftAssign,
                       gttUnsignedRightShiftAssign] then
                    begin
                      TypeKind := stkNone;
                      InInitializer := True;
                    end
                    else if TypeKind = stkTypeParameters then
                      TypeKind := stkNone;
                  end;
                end;
              end;
            gttAssign, gttComma:
              if TypeAngleDepth = 0 then
              begin
                TypeKind := stkNone;
                InInitializer := CurrentType = gttAssign;
                TernaryDepth := 0;
              end;
            gttArrow:
              if (TypeKind = stkArrowReturnType) and (TypeAngleDepth = 0) and
                 not ArrowContinuesFunctionReturnType then
                TypeKind := stkNone;
            gttExtends:
              if (TypeKind = stkAssertion) and (TypeAngleDepth = 0) then
                Inc(AssertionExtends);
            gttQuestion:
              if (TypeKind = stkAssertion) and (TypeAngleDepth = 0) then
              begin
                if AssertionExtends > 0 then
                  Dec(AssertionExtends)
                else
                begin
                  TypeKind := stkNone;
                  Inc(TernaryDepth);
                end;
              end;
            gttColon:
              if (TypeKind = stkAssertion) and (TypeAngleDepth = 0) and
                 (TernaryDepth > 0) then
              begin
                TypeKind := stkNone;
                Dec(TernaryDepth);
              end;
          else
            if (TypeKind = stkAssertion) and (TypeAngleDepth = 0) and
               (FCurrent > TypeStartIndex) and
               not TypeTokenExpectsOperand(FCurrent - 1, TypeStartIndex,
                 Peek) then
            begin
              IsAssertionKeyword := (CurrentType = gttAs) or
                CheckUnescapedIdentifierKeyword(KEYWORD_SATISFIES);
              if IsAssertionKeyword then
                EnterTypePosition(stkAssertion)
              else if not (CurrentType in [gttBitwiseOr, gttBitwiseAnd]) and
                      TokenContinuesBinaryExpression(CurrentType) then
                TypeKind := stkNone;
            end;
          end;
        end
        else if AMode in [ssmStatement, ssmExpressionStatement] then
        begin
          // A statement's own `as` or `satisfies` assertion: its type ends
          // where a type does, at a line break too, and not at the `>` of a
          // type argument list (`x = y as Array<string>`).
          if ((CurrentType = gttAs) or
              CheckUnescapedIdentifierKeyword(KEYWORD_SATISFIES)) and
             (FCurrent > 0) and
             not (FTokens[FCurrent - 1].TokenType in [gttDot,
               gttOptionalChaining]) and
             not HasLineTerminatorBeforePeek and
             not ScanState.NeedsOperand then
            EnterTypePosition(stkAssertion)
          // A conditional's `?` and `:`, so that the `:` ends an assertion
          // in its first branch (`c ? a as number : b`).
          else if CurrentType = gttQuestion then
            Inc(TernaryDepth)
          else if (CurrentType = gttColon) and (TernaryDepth > 0) then
            Dec(TernaryDepth);
        end
        else if AMode = ssmAmbientDeclaration then
        begin
          if not InInitializer then
          begin
            if CurrentType = gttColon then
              EnterTypePosition(stkAnnotation)
            else if CurrentType = gttLess then
              EnterTypePosition(stkTypeParameters, 1)
            else if CurrentType = gttAssign then
              InInitializer := True;
          end
          else if CurrentType = gttComma then
            InInitializer := False;
        end
        else
        begin
          IsAssertionKeyword := (CurrentType = gttAs) or
            CheckUnescapedIdentifierKeyword(KEYWORD_SATISFIES);
          if IsAssertionKeyword and InInitializer and (FCurrent > 0) and
             not (FTokens[FCurrent - 1].TokenType in [gttDot,
               gttOptionalChaining]) and
             not HasLineTerminatorBeforePeek and
             not ScanState.NeedsOperand then
            EnterTypePosition(stkAssertion)
          else
            case CurrentType of
              gttColon:
                if not InInitializer then
                  EnterTypePosition(stkAnnotation)
                else if TernaryDepth > 0 then
                  Dec(TernaryDepth)
                else if (FCurrent > 0) and
                        (FTokens[FCurrent - 1].TokenType = gttRightParen) then
                  EnterTypePosition(stkArrowReturnType);
              gttQuestion:
                if InInitializer then
                  Inc(TernaryDepth);
              gttAssign:
                InInitializer := True;
              gttComma:
                begin
                  InInitializer := False;
                  TernaryDepth := 0;
                end;
            end;
        end;
      end;

      // The '(' of an import type, `import("m")`, whose ')' a member's '.'
      // may follow on the next line, and the top-level '(' whose matching ')'
      // may precede a function type's '=>' inside an arrow return type.
      if FScanBracketTop = ScanState.StackBase then
      begin
        if CurrentType in [gttLeftParen, gttLeftBracket, gttLeftBrace] then
          OpenerFollowsImport := (CurrentType = gttLeftParen) and
            (FCurrent > TypeStartIndex) and
            (FTokens[FCurrent - 1].TokenType = gttImport);
        if CurrentType = gttLeftParen then
          LastTopParenStart := FCurrent
        else
          LastTopParenStart := -1;
      end;
      AdvanceScanLexicalState(ScanState, CurrentType);
      if ClosedTypeArguments then
      begin
        ScanState.NeedsOperand := False;
        ScanState.PreviousWasCompleteOperand := True;
      end;
      Advance;
    end;
  finally
    EndScanLexicalState(ScanState);
  end;
end;

// How the head of an interface or of an ambient class reads a '<<'. Outside
// every bracket it follows the declaration's name or a name of its `extends`
// or `implements` list, and those take their type arguments from a '<' alone,
// so there it opens nothing. TypeScript reads a '<<' after such a name by its
// rule for the type arguments of a call, which is where a ',' or a line break
// follows the list and not before the '{' of the body. Inside a list of the
// head it is read as in any type:
// `interface I extends J<Array<<T>(x: T) => T>>`.
function TGocciaParser.DeclarationHeadLeftShiftReading(
  const AStack: TTypeBracketStack): TTypeLeftShiftReading;
begin
  if AStack.Count = 0 then
    Result := tlsrToken
  else
    Result := tlsrGenericFunctionType;
end;

// Skips an interface from its name: the name, its type parameters, its
// `extends` list and its body, each asked for where it belongs. The name binds
// nothing at run time, so, as an ambient declaration's name
// (RequireAmbientDeclarationName), it may be a word that only strict code
// reserves, and `debugger` and a reserved word written with an escape are a
// SyntaxError at it, before anything after it is read. After the name
// and its type parameters comes `extends` or the '{' of the body. An entry of
// the `extends` list is a name or a qualified name, whose parts after a '.'
// may be reserved words (`extends A.class`), with or without type arguments,
// and after an entry comes a ',' or the '{'. Any other token is a SyntaxError
// at that token. A walk to the next '{' instead would erase the statements it
// passed and take the next block for the body: `interface D`, a line break
// and `run();` ran nothing. A line break changes none of this, with or
// without ASI: the body or `extends` may start on a later line.
//
// TypeScript's parser reads an entry as an expression, and its checker
// refuses every entry that is no such name (TS2499), an empty list (TS1097),
// a ',' before the body (TS1009), a second `extends` (TS1172) and an
// `implements` clause (TS1176), so these rules refuse no source it accepts.
// A '<<' after a name is refused as it was before them, since it opens no
// list there (see DeclarationHeadLeftShiftReading).
//
// A type parameter list or a type argument list is stepped as the type
// scanners step one, from its '<' to the '>' that closes it, and what it holds
// is not checked. An object type in a type parameter's default or constraint,
// `interface Box<T = {}>`, or in a type argument,
// `interface Box extends Base<{ id: string }>`, is therefore not taken for the
// body. Template literal types are skipped whole: the '}' that closes a
// substitution would otherwise count as a brace (see SkipTemplateLiteral).
// The head is read in one pass, so the skip takes time in proportion to the
// declaration's length.
//
// No expression starts where the head reads a token, after the name, an entry
// or a list, so each read takes the Div goal: a '/' there is a punctuator and
// the error is at it, not a regular expression the lexer refuses where it has
// no end (docs/architecture.md).
//
// Two other readers walk a heritage list. CollectImplementsClause reads a
// class's `implements` list with the same grammar and messages, but keeps the
// clause's text, checks its type arguments (`implements A<>` is refused there
// and erased here, #2828) and checks each first name as strict code's binding,
// since a class is strict code; an interface's name binds nothing, so only
// `debugger` and escaped reserved words are refused here, as in an ambient
// declaration's name. An ambient class's `implements` list
// (SkipAmbientClass) is read by the same code as an interface's `extends`
// list, SkipHeritageNameList, with its own messages. Keep the readers in step
// where they mean the same.
procedure TGocciaParser.SkipInterfaceDeclaration;
var
  BracketStack: TTypeBracketStack;
  StartIndex: Integer;
begin
  // IsTypeDeclaration has found a name here. `debugger`, and a reserved word
  // written with an escape, reach here as identifiers and name nothing.
  ValidateReservedIdentifierName(Peek, False);
  Advance;
  BracketStack.Initialize;
  StartIndex := FCurrent;

  if CheckWithLexicalGoal(gttLess, glgInputElementDiv) then
    SkipDeclarationTypeList(BracketStack, StartIndex);

  if MatchWithLexicalGoal(gttExtends, glgInputElementDiv) then
    SkipHeritageNameList(BracketStack, StartIndex,
      'Expected interface name after "extends"', SSuggestProvideExtendsName,
      'Expected "," or "{" after extended interface',
      SSuggestInterfaceExtendsList, SSuggestInterfaceExtendsList)
  else if not CheckWithLexicalGoal(gttLeftBrace, glgInputElementDiv) then
    RaiseSyntaxErrorAtCursor('Expected "{" before interface body',
      SSuggestOpenBraceInterfaceBody);

  SkipBracedBody;
end;

// The token at the cursor is none the declaration being read can go on with.
// For a place where no expression starts: a token not yet scanned there is
// read as an operator (AsksAsOperator).
procedure TGocciaParser.RaiseSyntaxErrorAtCursor(const AMessage,
  ASuggestion: string);
var
  Token: TGocciaToken;
  Line, Column: Integer;
begin
  if AsksAsOperator(FCurrent) then
    ScanAsOperator(FCurrent, Line, Column)
  else
  begin
    Token := Peek;
    Line := Token.StartLine;
    Column := Token.Column;
  end;
  raise TGocciaSyntaxError.Create(AMessage, Line, Column,
    FFileName, FSourceLines, ASuggestion);
end;

// Steps over the type parameter or type argument list whose '<' is at the
// cursor, to the token after the '>' that closes it, without checking what it
// holds (#2828). ABracketStack and AStartIndex are the head's, as
// StepTypeScannerToken takes them.
procedure TGocciaParser.SkipDeclarationTypeList(
  var ABracketStack: TTypeBracketStack; const AStartIndex: Integer);
var
  SkippedStart: Integer;
begin
  repeat
    // Excess `>` in `interface I<T>>= 2 {}` or `interface I<T>> {}` closes
    // the list so the head reports the leftover token (#3137).
    SplitGreaterInTypeSyntax(ABracketStack.OpenAngleRun, True);
    if IsAtEnd then
      Break;
    if StepTypeScannerToken(ABracketStack, AStartIndex, True,
         DeclarationHeadLeftShiftReading(ABracketStack),
         SkippedStart) = tssrToken then
      Advance;
  until ABracketStack.Count = 0;
  CheckUnclosedTypeBracket(ABracketStack);
end;

// Reads a heritage list that is erased, from the token after its keyword to
// the body's '{', and stops there: an interface's `extends` list and an
// ambient class's `implements` list. An entry is a name or a qualified name,
// whose parts after a '.' may be reserved words, with or without type
// arguments, and after an entry comes a ',' or the '{'. The first name of an
// entry is one an ambient declaration's name may be, so `debugger` and an
// escaped reserved word are refused and the words reserved only in strict
// code are not. Any other token is a SyntaxError at that token: with no name
// where one belongs, AAfterKeywordMessage after the keyword and
// 'Expected interface name after ","' or '"."' after those; after an entry,
// AEndMessage, with AExtendsSuggestion when the token is `extends`. A line
// break ends none of it.
procedure TGocciaParser.SkipHeritageNameList(
  var ABracketStack: TTypeBracketStack; const AStartIndex: Integer;
  const AAfterKeywordMessage, ANameSuggestion, AEndMessage, AEndSuggestion,
  AExtendsSuggestion: string);
var
  AfterComma: Boolean;
begin
  AfterComma := False;
  repeat
    if not (PeekWithLexicalGoal(glgInputElementDiv).TokenType in
       DECLARED_NAME_TOKENS) then
    begin
      if AfterComma then
        RaiseSyntaxErrorAtCursor('Expected interface name after ","',
          ANameSuggestion);
      RaiseSyntaxErrorAtCursor(AAfterKeywordMessage, ANameSuggestion);
    end;
    // `debugger`, and a reserved word written with an escape, reach here as
    // identifiers and name nothing; TypeScript's parser refuses both there.
    ValidateReservedIdentifierName(Peek, False);
    Advance;
    while MatchWithLexicalGoal(gttDot, glgInputElementDiv) do
    begin
      if not IsIdentifierNameToken(
         PeekWithLexicalGoal(glgInputElementDiv).TokenType) then
        RaiseSyntaxErrorAtCursor('Expected interface name after "."',
          SSuggestQualifiedTypeNameIdentifier);
      Advance;
    end;
    if CheckWithLexicalGoal(gttLess, glgInputElementDiv) then
      SkipDeclarationTypeList(ABracketStack, AStartIndex);
    AfterComma := MatchWithLexicalGoal(gttComma, glgInputElementDiv);
  until not AfterComma;
  if Check(gttExtends) then
    RaiseSyntaxErrorAtCursor(AEndMessage, AExtendsSuggestion);
  if not CheckWithLexicalGoal(gttLeftBrace, glgInputElementDiv) then
    RaiseSyntaxErrorAtCursor(AEndMessage, AEndSuggestion);
end;

// Skips a '{ ... }' body from its '{', with every brace inside it; nothing
// when the current token is not a '{'. Template literals are skipped whole,
// and '/' is scanned operand-aware through the shared scan lexical state so
// divisions inside computed keys or parameter defaults are not mis-lexed as
// unterminated regular expressions. Raises when EOF is reached before the
// body closes so an unclosed body cannot swallow the rest of the file.
procedure TGocciaParser.SkipBracedBody;
var
  Depth: Integer;
  OpenBraceToken: TGocciaToken;
  CurrentType: TGocciaTokenType;
  ScanState: TScanLexicalState;
begin
  if not Check(gttLeftBrace) then
    Exit;
  OpenBraceToken := Peek;
  Advance;
  Depth := 1;
  InitScanLexicalState(ScanState);
  try
    while Depth > 0 do
    begin
      if ScanState.NeedsOperand then
        CurrentType := PeekWithLexicalGoal(glgInputElementRegExp).TokenType
      else
        CurrentType := PeekWithLexicalGoal(glgInputElementDiv).TokenType;
      if CurrentType = gttEOF then
        Break;
      if CurrentType in [gttTemplateHead, gttTemplate] then
      begin
        SkipTemplateLiteral;
        FinishScanTemplate(ScanState);
        Continue;
      end;
      case CurrentType of
        gttLeftBrace: Inc(Depth);
        gttRightBrace: Dec(Depth);
      end;
      AdvanceScanLexicalState(ScanState, CurrentType);
      Advance;
    end;
  finally
    EndScanLexicalState(ScanState);
  end;
  if Depth > 0 then
    RaiseUnclosedTypeBracket(OpenBraceToken);
end;

{ The name of `declare module "m"`, from its consumed tokens, as the module
  path an import reports. A module named by an identifier, and every other
  ambient declaration, records nothing. }
procedure TGocciaParser.RecordAmbientModuleName(
  const AStatement: TGocciaEmptyStatement; const AFirstToken: Integer);
var
  Parts: TGocciaASTPartRangeArray;
  Keyword: TGocciaToken;
begin
  if AFirstToken + 2 >= FCurrent then
    Exit;
  Keyword := FTokens[AFirstToken + 1];
  if (Keyword.TokenType <> gttIdentifier) or (Keyword.Lexeme <> KEYWORD_MODULE) or
     Keyword.ContainsEscape or
     (FTokens[AFirstToken + 2].TokenType <> gttString) then
    Exit;
  Parts := nil;
  AppendPartRange(Parts, apkModuleSpecifier,
    FTokens[AFirstToken + 2].Span.StartOffset,
    FTokens[AFirstToken + 2].Span.EndOffset, []);
  AStatement.SetModuleParts(Parts);
end;

// TypeScript's `abstract` before `class`, on the same line: a class whose
// instances only its subclasses make. That is a compile-time check, so the
// modifier is erased and the class runs as written ([Type Annotations]).
// Consumes the `abstract` when it is one; anywhere else `abstract` is an
// identifier, and a line break after it ends the statement it is in.
function TGocciaParser.MatchAbstractClassModifier: Boolean;
var
  Next: TGocciaToken;
begin
  Result := False;
  if not CheckUnescapedIdentifierKeyword(KEYWORD_ABSTRACT) then
    Exit;
  // After an identifier a `/` divides, as for `declare`.
  EnsureToken(FCurrent + 1, glgInputElementDiv);
  if FCurrent + 1 >= FTokens.Count then
    Exit;
  Next := FTokens[FCurrent + 1];
  if (Next.TokenType <> gttClass) or HasLineTerminatorBetween(Peek, Next) then
    Exit;
  Advance;
  Result := True;
end;

// `declare` begins an ambient declaration only when a declaration keyword
// follows it on the same line. Anywhere else it is an identifier: `declare(x)`,
// `declare = 1`, and `declare` with `const x = 1` on the next line under ASI,
// which is two statements.
// `type`, `interface`, `module`, `namespace` and `abstract` are words a
// program can use as names, so each is a declaration keyword only where
// IsTypeDeclaration finds what it declares after it: a name, or `class` after
// `abstract`. `declare interface;` names nothing, and under ASI neither does
// `declare type` before a line break: each is `declare` and a second word on
// one line, a SyntaxError that erases nothing. `global` has no name to ask
// for: it is a declaration keyword wherever it follows `declare` on its line.
// `enum`, `class` and `function` are reserved words, so each is a declaration
// keyword wherever it follows `declare` on its line too, and the skip that
// follows asks for the name it declares (RequireAmbientDeclarationName).
function TGocciaParser.IsAmbientDeclarationStart: Boolean;
var
  Next: TGocciaToken;

  function IsKeyword(const AKeyword: string): Boolean;
  begin
    Result := (Next.TokenType = gttIdentifier) and (Next.Lexeme = AKeyword) and
      not Next.ContainsEscape;
  end;

  // Asks IsTypeDeclaration at the word after `declare`.
  function KeywordStartsDeclaration(const ANextTokens: TTypeTokenSet): Boolean;
  var
    DeclareIndex: Integer;
  begin
    DeclareIndex := FCurrent;
    try
      Advance;
      Result := IsTypeDeclaration(ANextTokens, ANextTokens, []);
    finally
      RewindTo(DeclareIndex);
    end;
  end;

begin
  if not CheckUnescapedIdentifierKeyword(KEYWORD_DECLARE) then
    Exit(False);
  // After an identifier a `/` divides, so the token after `declare` is read
  // under the division goal: `declare / 2` and `declare /= 2` stay
  // expressions, and the token is the one the expression parser would read.
  EnsureToken(FCurrent + 1, glgInputElementDiv);
  if FCurrent + 1 >= FTokens.Count then
    Exit(False);
  Next := FTokens[FCurrent + 1];
  if (Next.TokenType = gttEOF) or HasLineTerminatorBetween(Peek, Next) then
    Exit(False);
  if IsKeyword(KEYWORD_TYPE) or IsKeyword(KEYWORD_INTERFACE) then
    Exit(KeywordStartsDeclaration(DECLARED_NAME_TOKENS));
  // A module is named by a string as well: `declare module "m"`. A string
  // after `namespace` begins the declaration too, so that its skip refuses
  // the string where the name belongs.
  if IsKeyword(KEYWORD_MODULE) or IsKeyword(KEYWORD_NAMESPACE) then
    Exit(KeywordStartsDeclaration(DECLARED_NAME_TOKENS + [gttString]));
  if IsKeyword(KEYWORD_ABSTRACT) then
    Exit(KeywordStartsDeclaration([gttClass]));
  Result := (Next.TokenType in [gttConst, gttLet, gttVar, gttFunction,
    gttClass, gttEnum]) or IsKeyword(KEYWORD_GLOBAL);
end;

// An ambient `enum`, `class` or `function` declares a name: the token at
// ANameIndex, a word TypeScript takes as an identifier there. The keyword is
// a reserved word (ES2026 §12.7.2), which ends no statement, so the name may
// be on its line or on a later one, with or without ASI. Any other token
// there is a SyntaxError at that token, with the message that a plain `enum`
// or `class` declaration with no name gives (a plain `function` declaration
// gives it only under --compat-function). Without it, a `function`'s skip,
// which does not ask what it skips, would run on to the next '{' or ';' and
// erase what it passed, a block statement included, and the head of an enum or
// a class would take the token for its name. An ambient name binds
// nothing at run time, so the words strict code reserves are allowed as it,
// as in TypeScript; `debugger` and an escaped reserved word are not. The
// name of an interface, a type alias, a namespace and a module is checked the
// same way (ValidateReservedIdentifierName without strict mode).
// ANameIndex follows a token that is not the end of the source, so there is a
// token at it.
procedure TGocciaParser.RequireAmbientDeclarationName(
  const ANameIndex: Integer; const AMessage, ASuggestion: string);
var
  NameToken: TGocciaToken;
begin
  // No expression starts where the name belongs, so a `/` there is a
  // punctuator and not the start of a regular expression, which may have no
  // end. A word scans the same under either goal.
  EnsureToken(ANameIndex, glgInputElementDiv);
  NameToken := FTokens[ANameIndex];
  if not (NameToken.TokenType in DECLARED_NAME_TOKENS) then
    raise TGocciaSyntaxError.Create(AMessage, NameToken.StartLine,
      NameToken.Column, FFileName, FSourceLines, ASuggestion);
  // `debugger`, and a reserved word written with an escape, reach here as
  // identifiers and name nothing either.
  ValidateReservedIdentifierName(NameToken, False);
end;

// Steps over the LeftHandSideExpression (plus optional heritage or call-site
// type arguments) after `extends` in a `declare [abstract] class` or a class
// expression inside it. Relational and shift operators inside parenthesized,
// bracketed or braced parts of the expression are scanned by SkipTypeExpression
// rather than counted as type brackets, while `<...>` at expression depth 0
// remains type arguments and keeps its bracket checks. Such type arguments end
// the expression unless a call's '(' or a template follows them, as for a
// class that is not ambient: `extends A<B>.C` stops at the `.` (#3115).
procedure TGocciaParser.SkipAmbientClassExtendsExpression;
var
  HasPrimary: Boolean;
  CurrentType: TGocciaTokenType;
  OpenToken: TGocciaToken;

  procedure SkipBracketedExpression(const ACloseType: TGocciaTokenType);
  begin
    OpenToken := Peek;
    Advance;
    SkipTypeExpression(FCurrent, -1, [ACloseType], True, tecmSkip, True);
    if IsAtEnd then
      RaiseUnclosedTypeBracket(OpenToken);
    if Peek.TokenType <> ACloseType then
      RaiseUnexpectedTypeBracket(Peek);
    Advance;
  end;

  function IsAsyncFunctionStart: Boolean;
  var
    NextToken: TGocciaToken;
  begin
    if not CheckUnescapedIdentifierKeyword(KEYWORD_ASYNC) then
      Exit(False);
    EnsureToken(FCurrent + 1, glgInputElementDiv);
    if FCurrent + 1 >= FTokens.Count then
      Exit(False);
    NextToken := FTokens[FCurrent + 1];
    Result := (NextToken.TokenType = gttFunction) and
      not HasLineTerminatorBetween(Peek, NextToken);
  end;

  // The name after a '.' or a '?.', or a private name. Without one the
  // expression has no end: a '{' on the next line would be taken for the body
  // and the block erased, so the error is at the token, as for a class that
  // is not ambient.
  procedure SkipPropertyName;
  begin
    if CheckWithLexicalGoal(gttHash, glgInputElementDiv) then
      Advance;
    if not IsIdentifierNameToken(
       PeekWithLexicalGoal(glgInputElementDiv).TokenType) then
      RaiseSyntaxErrorAtCursor('Expected property name after "."',
        SSuggestPropertyNameIdentifier);
    Advance;
  end;

begin
  EnterNesting;
  try
    HasPrimary := False;
    while Check(gttNew) do
    begin
      Advance;
      if Check(gttDot) then
      begin
        Advance;
        SkipPropertyName;
        HasPrimary := True;
        Break;
      end;
    end;

    if not HasPrimary then
    begin
      CurrentType := PeekWithLexicalGoal(glgInputElementRegExp).TokenType;
      case CurrentType of
        gttLeftParen:
          SkipBracketedExpression(gttRightParen);
        gttLeftBracket:
          SkipBracketedExpression(gttRightBracket);
        gttLeftBrace:
          SkipBracedBody;
        gttTemplate, gttTemplateHead:
          SkipTemplateLiteral;
        gttClass:
          SkipAmbientClass(True);
        gttFunction:
          begin
            Advance;
            SkipUnsupportedFunctionSignature;
          end;
        // At the end of the source the head reports the missing body, as
        // TypeScript does.
        gttEOF:
          ;
        gttSemicolon, gttRightParen, gttRightBracket, gttRightBrace:
          RaiseSyntaxErrorAtCursor('Expected expression',
            SSuggestExpressionExpected);
      else
        if IsAsyncFunctionStart then
        begin
          Advance;
          Advance;
          SkipUnsupportedFunctionSignature(True);
        end
        else if IsIdentifierNameToken(CurrentType) or (CurrentType in
          [gttNumber, gttBigInt, gttString, gttRegex]) then
          Advance
        else
          // An operator starts no LeftHandSideExpression. Skipped as one, it
          // would leave the next block to be taken for the body.
          RaiseSyntaxErrorAtCursor('Expected expression',
            SSuggestExpressionExpected);
      end;
    end;

    // The token after each part, type arguments included, is read under the
    // Div goal before anything else reads it, so a '/' after the expression is
    // a punctuator that the class head refuses at its position. The end of the
    // source ends the loop as any token that goes on with no expression does.
    while True do
    begin
      CurrentType := PeekWithLexicalGoal(glgInputElementDiv).TokenType;
      case CurrentType of
        gttDot:
          begin
            Advance;
            SkipPropertyName;
          end;
        gttOptionalChaining:
          begin
            Advance;
            if not (PeekWithLexicalGoal(glgInputElementDiv).TokenType in
               [gttLeftParen, gttLeftBracket, gttLess]) then
              SkipPropertyName;
          end;
        gttLeftParen:
          SkipBracketedExpression(gttRightParen);
        gttLeftBracket:
          SkipBracketedExpression(gttRightBracket);
        gttTemplate, gttTemplateHead:
          SkipTemplateLiteral;
        gttLess:
          begin
            CollectGenericParameters;
            // Type arguments end the expression unless a call or a tagged
            // template follows them, which is where a class that is not
            // ambient reads them as part of its `extends` expression
            // (TryCollectCallExpressionTypeArguments): a member, an element
            // access, a non-null `!` or a second list after them is refused
            // at that token by the class head, as there.
            if not (PeekWithLexicalGoal(glgInputElementDiv).TokenType in
               CALL_TYPE_ARGUMENT_FOLLOWERS) then
              Break;
          end;
        gttNot:
          if not HasLineTerminatorBeforePeek then
            Advance
          else
            Break;
      else
        Break;
      end;
    end;
  finally
    LeaveNesting;
  end;
end;

// Skips an ambient `class` (or nested `class` expression inside an ambient
// `extends` clause) from its `class` keyword through its closing `}`. Only
// the class expression may go without a name.
//
// The head is read part by part, as a class that is not ambient is: the name,
// type parameters if it has them, an `extends` expression if it has one
// (SkipAmbientClassExtendsExpression), an `implements` list if it has one,
// and then the body's '{', on the head's line or a later one. The
// `implements` list is read as an interface's `extends` list is
// (SkipHeritageNameList). Any other token where the head goes on is a
// SyntaxError at that token, with and without ASI: `Expected "{" before
// class body`, or `Expected "," or "{" after implemented interface` after an
// entry of the list. A walk to the next '{' or ';' instead would erase the
// statements it passed and take the next block for the body (#3108). As for a
// class that is not ambient, a ',' after the `extends` expression is refused,
// though TypeScript's parser reads one there and leaves it to its checker
// (TS1174).
//
// No expression starts where the head is read, so the tokens the head reads
// itself are read under the Div goal, the one after type parameters included:
// a '/' there is a punctuator and the error is at it, not a regular expression
// the lexer refuses where it has no end.
procedure TGocciaParser.SkipAmbientClass(const AAllowAnonymous: Boolean);
var
  BracketStack: TTypeBracketStack;
  ConsumeName: Boolean;
  NextToken: TGocciaToken;
begin
  EnterNesting;
  try
    Advance; // consume `class`
    if not AAllowAnonymous then
    begin
      RequireAmbientDeclarationName(FCurrent, 'Expected class name',
        SSuggestProvideClassName);
      // `implements` is the name only where no word follows it: before an
      // identifier or a keyword it begins the `implements` clause of a class
      // with no name, as TypeScript reads it.
      if CheckUnescapedIdentifierKeyword(KEYWORD_IMPLEMENTS) then
      begin
        EnsureToken(FCurrent + 1, glgInputElementDiv);
        if (FCurrent + 1 < FTokens.Count) and
           IsIdentifierNameToken(FTokens[FCurrent + 1].TokenType) then
          raise TGocciaSyntaxError.Create('Expected class name',
            CursorLine, CursorColumn, FFileName, FSourceLines,
            SSuggestProvideClassName);
      end;
    end;
    // A class expression's name is optional: a word that may be a name is
    // one, except an `implements` that begins the clause.
    ConsumeName := PeekWithLexicalGoal(glgInputElementDiv).TokenType in
      DECLARED_NAME_TOKENS;
    if ConsumeName and AAllowAnonymous and
       CheckUnescapedIdentifierKeyword(KEYWORD_IMPLEMENTS) then
    begin
      EnsureToken(FCurrent + 1, glgInputElementDiv);
      if FCurrent + 1 < FTokens.Count then
      begin
        NextToken := FTokens[FCurrent + 1];
        ConsumeName := (NextToken.TokenType in [gttLess, gttExtends,
          gttLeftBrace]) or
          ((NextToken.TokenType = gttIdentifier) and
           (NextToken.Lexeme = KEYWORD_IMPLEMENTS) and
           not NextToken.ContainsEscape);
      end
      else
        ConsumeName := False;
    end;
    if ConsumeName then
      Advance;

    if CheckWithLexicalGoal(gttLess, glgInputElementDiv) then
      CollectGenericParameters;

    if MatchWithLexicalGoal(gttExtends, glgInputElementDiv) then
      SkipAmbientClassExtendsExpression;

    if CheckUnescapedIdentifierKeyword(KEYWORD_IMPLEMENTS) then
    begin
      Advance;
      BracketStack.Initialize;
      SkipHeritageNameList(BracketStack, FCurrent,
        'Expected interface name after "implements"',
        SSuggestProvideImplementsName,
        'Expected "," or "{" after implemented interface',
        SSuggestOpenBraceClassBody, SSuggestExtendsBeforeImplements);
    end
    else if not CheckWithLexicalGoal(gttLeftBrace, glgInputElementDiv) then
      RaiseSyntaxErrorAtCursor('Expected "{" before class body',
        SSuggestOpenBraceClassBody);
    SkipBracedBody;
  finally
    LeaveNesting;
  end;
end;

// Skips an ambient declaration from its `declare`. It has no run-time
// effect, so it is erased whole like `type` and `interface`. A declaration
// with a body (`class`, `enum`, `const enum`, `module`, `global`,
// `namespace`) ends at the body's closing '}'. `declare global` and
// `declare module "m"` with no body end where a statement ends. Every other
// form ends where a `type` alias would. An `enum`, a `class` and a `function`
// are skipped only where their name follows the keyword
// (RequireAmbientDeclarationName); `declare const;`, `declare let;` and
// `declare var;` name nothing and are skipped as TypeScript's parser takes
// them.
//
// Where a body belongs, after an enum's name, a namespace's or a module's
// name, or a class's head (SkipAmbientClass), any token but its '{' is a
// SyntaxError at that token, with and without ASI. The body may start on a
// later line. A walk to the next '{' or ';' instead would erase the
// statements it passed and take the next block for the body (#3075, #3108).
// No expression starts there, so the token is read under the Div goal. After
// a module's string, under ASI, the next line may start a statement, so that
// token is read as a statement's first token is and a regular expression there
// stays one, as after `global`; without ASI only a '{', a ';', a '}' or the end
// may follow, and a '/' is refused at its position.
procedure TGocciaParser.SkipAmbientDeclaration;
var
  NameIndex: Integer;
  Keyword, QualifiedNameSuggestion, BodySuggestion: string;
  Goal: TGocciaLexicalGoal;
begin
  Advance;
  if CheckUnescapedIdentifierKeyword(KEYWORD_INTERFACE) then
  begin
    Advance;
    SkipInterfaceDeclaration;
    Exit;
  end;
  if Check(gttClass) then
  begin
    SkipAmbientClass(False);
    Exit;
  end;
  if CheckUnescapedIdentifierKeyword(KEYWORD_ABSTRACT) then
  begin
    EnsureToken(FCurrent + 1, glgInputElementDiv);
    if (FCurrent + 1 < FTokens.Count) and
       (FTokens[FCurrent + 1].TokenType = gttClass) then
    begin
      Advance;
      SkipAmbientClass(False);
      Exit;
    end;
  end;
  // `global` has no head: its body is the '{' after it, on its line or a later
  // one. With no body the declaration ends where a statement ends: at a ';',
  // at a '}' or the end of the source, or under ASI at a line break (ES2026
  // §12.10.1), so the lines after it are statements of their own. Any other
  // token there is a SyntaxError at that token and nothing is skipped, so the
  // statements after it are not erased.
  if CheckUnescapedIdentifierKeyword(KEYWORD_GLOBAL) then
  begin
    Advance;
    if Check(gttLeftBrace) then
      SkipBracedBody
    else
      ConsumeSemicolonOrASI('Expected "{" or ";" after "declare global"',
        SSuggestAddBodyOrSemicolon);
    Exit;
  end;
  // A module named by a string has a body or ends where a statement ends, as
  // `declare global` does. A namespace, or a module named by an identifier,
  // has a name, whose parts after a '.' may be reserved words
  // (`declare namespace A.B.C`), and then its body. IsAmbientDeclarationStart
  // has seen the name or the string after the keyword. Only a module is named
  // by a string: a string after `namespace` is a SyntaxError at it, as in
  // TypeScript. The first name is one an ambient enum's or class's name may be
  // (RequireAmbientDeclarationName): `debugger` and a reserved word written
  // with an escape name nothing.
  if CheckUnescapedIdentifierKeyword(KEYWORD_MODULE) or
     CheckUnescapedIdentifierKeyword(KEYWORD_NAMESPACE) then
  begin
    Keyword := Advance.Lexeme;
    if Check(gttString) then
    begin
      if Keyword = KEYWORD_NAMESPACE then
        RaiseSyntaxErrorAtCursor('Expected namespace name',
          SSuggestNamespaceName);
      Advance;
      if FAutomaticSemicolonInsertion then
        Goal := glgInputElementRegExp
      else
        Goal := glgInputElementDiv;
      if CheckWithLexicalGoal(gttLeftBrace, Goal) then
        SkipBracedBody
      else
        ConsumeSemicolonOrASI('Expected "{" or ";" after ' + Keyword + ' name',
          SSuggestAddBodyOrSemicolon);
      Exit;
    end;
    // The suggestions' examples use the keyword the source wrote.
    if Keyword = KEYWORD_MODULE then
    begin
      QualifiedNameSuggestion := SSuggestQualifiedModuleName;
      BodySuggestion := SSuggestOpenBraceModuleBody;
    end
    else
    begin
      QualifiedNameSuggestion := SSuggestQualifiedNamespaceName;
      BodySuggestion := SSuggestOpenBraceNamespaceBody;
    end;
    ValidateReservedIdentifierName(Peek, False);
    Advance;
    while MatchWithLexicalGoal(gttDot, glgInputElementDiv) do
    begin
      if not IsIdentifierNameToken(
         PeekWithLexicalGoal(glgInputElementDiv).TokenType) then
        RaiseSyntaxErrorAtCursor('Expected ' + Keyword + ' name after "."',
          QualifiedNameSuggestion);
      Advance;
    end;
    if not CheckWithLexicalGoal(gttLeftBrace, glgInputElementDiv) then
      RaiseSyntaxErrorAtCursor('Expected "{" after ' + Keyword + ' name',
        BodySuggestion);
    SkipBracedBody;
    Exit;
  end;
  if Check(gttConst) then
  begin
    Advance;
    if not Check(gttEnum) then
    begin
      SkipUntilSemicolon(ssmAmbientDeclaration);
      Exit;
    end;
  end;
  if not Check(gttEnum) then
  begin
    if Check(gttFunction) then
    begin
      // A generator's `*` stands between `function` and the name.
      NameIndex := FCurrent + 1;
      if CheckNextWithLexicalGoal(gttStar, glgInputElementDiv) then
        Inc(NameIndex);
      RequireAmbientDeclarationName(NameIndex, 'Expected function name',
        SSuggestProvideFunctionName);
      // The head reads as the head of a function that is not ambient does
      // (ADR 0329): the type parameters close at their own '>', and the token
      // after them or after the name is read as an operator. Anything there but
      // the '(' is refused where it stands (#3438). The skip below asked
      // nothing of it and took `declare function f + 2 (): void;`.
      while FCurrent <= NameIndex do
        Advance;
      if CheckWithLexicalGoal(gttLess, glgInputElementDiv) then
        CollectGenericParameters;
      if not CheckWithLexicalGoal(gttLeftParen, glgInputElementDiv) then
        RaiseSyntaxErrorAtCursor('Expected "(" before function parameters',
          SSuggestOpenParenMethodParameterList);
      SkipUntilSemicolon(ssmAmbientDeclaration);
      Exit;
    end;
    if Check(gttLet) or Check(gttVar) then
      SkipUntilSemicolon(ssmAmbientDeclaration)
    else
    begin
      // `declare type`: the alias is asked for its '=' and its type as a
      // plain one is, from its name.
      Advance;
      SkipTypeAliasDeclaration;
    end;
    Exit;
  end;

  // An enum: its name, then its body.
  RequireAmbientDeclarationName(FCurrent + 1, 'Expected enum name',
    SSuggestEnumName);
  Advance;
  Advance;
  if not CheckWithLexicalGoal(gttLeftBrace, glgInputElementDiv) then
    RaiseSyntaxErrorAtCursor('Expected "{" after enum name',
      SSuggestOpenBraceEnumBody);
  SkipBracedBody;
end;

{ An exported overload signature is erased as one, from its `export`. }
function TGocciaParser.ExportedOverloadOr(const AStatement: TGocciaStatement;
  const ALine, AColumn: Integer): TGocciaStatement;
begin
  if (AStatement is TGocciaEmptyStatement) and
     (TGocciaEmptyStatement(AStatement).ErasedTypeKind = etkOverload) then
  begin
    Result := TGocciaEmptyStatement.Create(SourceSpanAtPosition(ALine, AColumn),
      etkExportOverload);
    TGocciaEmptyStatement(Result).SetSignature(
      TGocciaEmptyStatement(AStatement).SignatureParameters,
      TGocciaEmptyStatement(AStatement).SignatureTypeRanges);
  end
  else
    Result := AStatement;
end;

// At `type` or `interface`: whether the word starts a declaration, which it
// does when a name follows. Under ASI the name has to be on the keyword's
// line, as TypeScript requires: before a line break the word is an identifier
// and the statement ends there (ES2026 §12.10.1), so `interface` and then
// `I = 7` on the next line are two statements. A comment that holds a line
// break counts as one. Without ASI the name may be on a later line.
// The other words that are a keyword only before what they declare ask here
// too: `type` after `export`, and after `declare` also `module` and
// `namespace` before their name and `abstract` before `class`.
// ANextTokens holds the tokens that can follow the word on its line, and
// ALaterLineTokens those that can follow it from a later line without ASI.
// After `declare` or `export` the two are the same. Where the word starts a
// statement, only an identifier names the declaration from a later line:
// `as`, `from`, `let` and `static` start a statement of their own there, so
// `type` and then `let v = 2` stay a read of `type` and a declaration.
// AAfterWordNameTokens, where it is not empty, holds the tokens one of which
// has to follow a name that is `as`, `from`, `let` or `static`, after the
// name's type parameters when it has them. Such a word after `type` or
// `interface` is more often the rest of an expression or an error than a
// name: `type as string;` asserts the type of a variable named `type`,
// `type as <T>(a: T) => T` asserts a generic function type, and
// `interface as number;` declares nothing. The skips that follow a yes do not
// ask what they skip, so without this those lines would be erased, and after
// `interface` the next block with them.
// AAfterExportDefault marks an `interface` after `export default`, where the
// word is never an expression to export: a module is strict mode code (ES2026
// §11.2.2), in which it is a reserved word (§12.7.2) that is no identifier
// (§13.1.1), and no other code has a default export. So a name on a later
// line makes it a declaration under ASI too, as it does for TypeScript. What
// follows the name is asked as after `export interface`, so
// SkipInterfaceDeclaration refuses the same heads. A script that keeps its
// exports (ADR 0140) is read the same way.
function TGocciaParser.IsTypeDeclaration(const ANextTokens, ALaterLineTokens,
  AAfterWordNameTokens: TTypeTokenSet;
  const AAfterExportDefault: Boolean): Boolean;
var
  SavedCurrent: Integer;
  NextTokenType: TGocciaTokenType;

  // At the `<` after such a name: whether it opens the declaration's type
  // parameters. It does when the list starts with a parameter, its name or
  // the `const` or `in` before one, closes, is type syntax, and one of
  // AAfterWordNameTokens follows it. Anything else is no: `<T>(a: T) => T`
  // after `type as` is the type a variable is asserted to have. The list is
  // read as TryParseGenericArrowFunction reads one, and on a no the lexer is
  // put back as it does, so the line is then read as it is without this look.
  function TypeParametersThenDeclaration: Boolean;
  var
    ListStart: Integer;
    SavedLexer: TGocciaLexerCheckpoint;
  begin
    Result := False;
    ListStart := FCurrent;
    if Assigned(FLexer) then
      SavedLexer := FLexer.CreateCheckpoint;
    try
      try
        if (CollectGenericParameters(False) <> '') and
           ((FTokens[ListStart + 1].TokenType in [gttConst, gttIn]) or
            IsIdentifierBindingToken(FTokens[ListStart + 1].TokenType)) and
           (PeekWithLexicalGoal(glgInputElementDiv).TokenType in
             AAfterWordNameTokens) then
        begin
          ValidateTypeSyntaxTokens(ListStart, FCurrent);
          Result := True;
        end;
      except
        // Not a type parameter list: a token that cannot be scanned, a
        // TGocciaLexerError, is a TGocciaSyntaxError too. What the line is,
        // an error of its own included, is for the reading that follows.
        on E: TGocciaSyntaxError do
          Result := False;
      end;
    finally
      if not Result then
      begin
        RewindTo(ListStart);
        if Assigned(FLexer) then
          FLexer.RestoreCheckpoint(SavedLexer);
      end;
    end;
  end;

begin
  SavedCurrent := FCurrent;
  try
    Advance;
    NextTokenType := PeekWithLexicalGoal(glgInputElementDiv).TokenType;
    if not HasLineTerminatorBeforePeek then
      Result := NextTokenType in ANextTokens
    else
      Result := (AAfterExportDefault or not FAutomaticSemicolonInsertion) and
        (NextTokenType in ALaterLineTokens);
    if Result and (NextTokenType <> gttIdentifier) and
       (NextTokenType in DECLARED_NAME_TOKENS) and
       (AAfterWordNameTokens <> []) then
    begin
      Advance;
      if PeekWithLexicalGoal(glgInputElementDiv).TokenType = gttLess then
        Result := TypeParametersThenDeclaration
      else
        Result := PeekWithLexicalGoal(glgInputElementDiv).TokenType in
          AAfterWordNameTokens;
    end;
  finally
    RewindTo(SavedCurrent);
  end;
end;

// At the start of a statement: whether a type alias starts here.
function TGocciaParser.StartsTypeAliasStatement: Boolean;
begin
  Result := CheckUnescapedIdentifierKeyword(KEYWORD_TYPE) and
    IsTypeDeclaration(DECLARED_NAME_TOKENS, [gttIdentifier],
      AFTER_ALIAS_NAME_TOKENS);
end;

// Skips a type alias from its name to its end, asking it for what every alias
// has:
//
//   type Name<Parameters> = Type
//
// After the name comes its type parameter list where it has one, then an '='
// and a type. Each is read where it belongs, so a line break ends none of
// them, under ASI too: no statement starts with an '=', and after a name that
// ends a line a '<' opens the list, since `type T` alone is no statement.
// TypeScript reads the alias the same way (#3051, #3109).
//
// The list is read as a class's is (CollectGenericParameters), from the '<'
// to the '>' that closes it, whatever lines it spans. A list that never
// closes, closes more than it opened, or holds a ')' or ']' that closes
// nothing is reported as a class's is. A '>=', '>>=' or '>>>=' that closes it
// is split there, so its '=' is the alias's: `type Box<T>= T[]`.
//
// Then the list is held to type syntax (ValidateTypeSyntaxTokens), as a
// generic arrow function's is and as the list of an alias named `as`, `from`,
// `let` or `static` already was (IsTypeDeclaration). With no line break to end
// it, a list that a slip leaves open would otherwise take the statements
// after it up to the next '>' before an '=', `>=` among them, and erase them
// with the alias: `type T<A;` and then `const limit = 3;` and
// `let big = 5 >= limit;`. A ';' or a statement's first token in it is a
// SyntaxError at that token instead.
//
// The type is skipped from the token after the '=' (SkipUntilSemicolon), and
// only its presence is asked for: what it holds is not read (#2693).
//
// A part that is missing is a SyntaxError at the token that stands where it
// belongs: `Expected "=" after type alias name` (after a list, `... or its
// type parameters`) at the token after the name or the list, and
// `Expected a type after "="` at the token the skip of the type stopped at
// (a ';', a '}', the end of the source, or under ASI the first token of the
// next line). Without them `type T;`, `type T = ;` and `type T { a: 1 };` were
// erased as `type T = number;` is (#3071).
//
// No expression starts after the name or the list, so each token there is
// read under the Div goal: a '/' there is the missing '=', not the start of a
// regular expression that may have no end (#3136).
//
// The name is one an ambient declaration's name may be, as an interface's is
// (SkipInterfaceDeclaration): `debugger` and a reserved word written with an
// escape are a SyntaxError at it, before anything after it is read.
procedure TGocciaParser.SkipTypeAliasDeclaration;
var
  HasList: Boolean;
  ListIndex, TypeIndex: Integer;

  procedure RaiseAt(const AToken: TGocciaToken; const AMessage: string);
  begin
    raise TGocciaSyntaxError.Create(AMessage, AToken.StartLine, AToken.Column,
      FFileName, FSourceLines, SSuggestTypeAliasSyntax);
  end;

begin
  ValidateReservedIdentifierName(Peek, False);
  Advance;
  HasList := CheckWithLexicalGoal(gttLess, glgInputElementDiv);
  if HasList then
  begin
    ListIndex := FCurrent;
    CollectGenericParameters(True);
    ValidateTypeSyntaxTokens(ListIndex, FCurrent);
  end;
  if not CheckWithLexicalGoal(gttAssign, glgInputElementDiv) then
  begin
    if HasList then
      RaiseAt(Peek,
        'Expected "=" after type alias name or its type parameters');
    RaiseAt(Peek, 'Expected "=" after type alias name');
  end;
  Advance;

  TypeIndex := FCurrent;
  SkipUntilSemicolon(ssmTypeAlias);
  // A ';' directly after the '=' is the one that ended the skip.
  if FCurrent = TypeIndex then
    RaiseAt(Peek, 'Expected a type after "="');
  if FTokens[TypeIndex].TokenType = gttSemicolon then
    RaiseAt(FTokens[TypeIndex], 'Expected a type after "="');
end;

// Starts a walk over the angle brackets of a type alias's type, whose first
// token is at AFirstIndex.
function TGocciaParser.StartTypeAliasAngleWalk(
  const AFirstIndex: Integer): TTypeAliasAngleWalk;
begin
  Result.NextIndex := AFirstIndex;
  Result.AngleDepth := 0;
  Result.TopAngleDepth := 0;
  Result.BracketDepth := 0;
  Result.BraceDepth := 0;
  Result.FaultIndex := -1;
end;

// Walks the tokens of a type alias's type on to ALastIndex, which have been
// lexed, from where AWalk stands, for the '<' a '>=' at the end of a line
// leaves open (SkipUntilSemicolon). The brackets pair up as TypeAngleOpenCount
// and TypeAngleCloseCount count them: `>>` and `>>>` close two and three, a
// '>=', '>>=' or '>>>=' closes as many before its '=', and `<<` opens two, as
// it does where a type argument list starts with a generic function type
// (`X<<U>() => U>`). Inside a parenthesis or a square bracket they are not
// counted: a computed key and a function type's parameter default hold
// expressions, where `a > b` compares. The walk stops at a ')' or ']' that
// closes nothing and at a token that closes more '<' than are open.
//
// TopAngleDepth leaves out the angle brackets inside a brace as well. The
// line break that asks for it stands outside every bracket, so only a '<'
// opened there can still wait for its type; a '<' left open inside an object
// type's braces, `{ a: Array< }`, ends with them, and a '>' outside them that
// closes it takes TopAngleDepth below 0, where nothing waits.
procedure TGocciaParser.WalkTypeAliasAngles(var AWalk: TTypeAliasAngleWalk;
  const ALastIndex: Integer);
var
  TokenType: TGocciaTokenType;
  OpeningAngles, ClosingAngles: Integer;
begin
  while (AWalk.FaultIndex < 0) and (AWalk.NextIndex <= ALastIndex) do
  begin
    TokenType := FTokens[AWalk.NextIndex].TokenType;
    case TokenType of
      gttLeftParen, gttLeftBracket:
        Inc(AWalk.BracketDepth);
      gttRightParen, gttRightBracket:
        if AWalk.BracketDepth = 0 then
          AWalk.FaultIndex := AWalk.NextIndex
        else
          Dec(AWalk.BracketDepth);
      gttLeftBrace:
        Inc(AWalk.BraceDepth);
      gttRightBrace:
        if AWalk.BraceDepth > 0 then
          Dec(AWalk.BraceDepth);
    else
      if AWalk.BracketDepth = 0 then
      begin
        OpeningAngles := TypeAngleOpenCount(TokenType);
        ClosingAngles := TypeAngleCloseCount(TokenType);
        Inc(AWalk.AngleDepth, OpeningAngles);
        if ClosingAngles > AWalk.AngleDepth then
          AWalk.FaultIndex := AWalk.NextIndex
        else
        begin
          Dec(AWalk.AngleDepth, ClosingAngles);
          if AWalk.BraceDepth = 0 then
            Inc(AWalk.TopAngleDepth, OpeningAngles - ClosingAngles);
        end;
      end;
    end;
    if AWalk.FaultIndex < 0 then
      Inc(AWalk.NextIndex);
  end;
end;

// At the start of a statement, or where one should have ended: whether an
// interface declaration starts here.
function TGocciaParser.StartsInterfaceStatement: Boolean;
begin
  Result := CheckUnescapedIdentifierKeyword(KEYWORD_INTERFACE) and
    IsTypeDeclaration(DECLARED_NAME_TOKENS, [gttIdentifier],
      AFTER_INTERFACE_NAME_TOKENS);
end;

// At the start of a statement: whether a namespace declaration starts here,
// as `interface` starts one: `namespace` and a name, on its line under ASI,
// and after a name that is `as`, `from`, `let` or `static`, the '{' of the
// body or the '.' of a dotted name.
function TGocciaParser.StartsNamespaceStatement: Boolean;
begin
  Result := CheckUnescapedIdentifierKeyword(KEYWORD_NAMESPACE) and
    IsTypeDeclaration(DECLARED_NAME_TOKENS, [gttIdentifier],
      [gttLeftBrace, gttDot]);
end;

// `namespace N { ... }` or `namespace A.B.C { ... }` from its `namespace`
// (#1551, ADR 0305). The body is parsed as a function's is, since it runs as
// one: its var and function declarations are its own, and `return` at its
// top level, `yield` and `await` as operators, `super` and the labels around
// it are refused there. A dotted name is a namespace of each part, each
// later part exported from the one before (TypeScript's emit nests them so).
function TGocciaParser.NamespaceDeclaration: TGocciaNamespaceDeclaration;
var
  Line, Column, I: Integer;
  Names: array of string;
  Offsets: array of Integer;
  DisplayName: string;
  Written, Body, OuterBody: TObjectList<TGocciaASTNode>;
  Instantiated: Boolean;
  Fn: TGocciaFunctionExpression;
  Inner: TGocciaNamespaceDeclaration;
  Span: TGocciaSourceSpan;
  SavedActiveLabels, SavedActiveIterationLabels: TUnicodeStringList;
  SavedDirectLabelStart, SavedNamespaceBodyFunctionDepth: Integer;
  SavedInAsyncFunction, SavedInGeneratorFunction: Integer;
  SavedSuperPropertyAllowed, SavedInClassFieldInitializer: Boolean;
  OuterDirectEvalUsage, BodyDirectEvalUsage: TGocciaDirectEvalUsage;
  Node: TGocciaASTNode;
begin
  Line := Peek.StartLine;
  Column := Peek.Column;
  Advance; // `namespace`
  SetLength(Names, 1);
  SetLength(Offsets, 1);
  Names[0] := ConsumeIdentifierBinding('Expected namespace name',
    SSuggestNamespaceName).Lexeme;
  Offsets[0] := Previous.Span.StartOffset;
  DisplayName := Names[0];
  while MatchWithLexicalGoal(gttDot, glgInputElementDiv) do
  begin
    if not IsIdentifierNameToken(
       PeekWithLexicalGoal(glgInputElementDiv).TokenType) then
      RaiseSyntaxErrorAtCursor('Expected namespace name after "."',
        SSuggestQualifiedNamespaceName);
    SetLength(Names, Length(Names) + 1);
    SetLength(Offsets, Length(Offsets) + 1);
    Names[High(Names)] := ConsumeIdentifierBinding(
      'Expected namespace name after "."', SSuggestQualifiedNamespaceName).Lexeme;
    Offsets[High(Offsets)] := Previous.Span.StartOffset;
    DisplayName := DisplayName + '.' + Names[High(Names)];
  end;
  if not CheckWithLexicalGoal(gttLeftBrace, glgInputElementDiv) then
    RaiseSyntaxErrorAtCursor('Expected "{" after namespace name',
      SSuggestOpenBraceNamespaceBody);
  Advance;

  Written := TObjectList<TGocciaASTNode>.Create(False);
  Body := TObjectList<TGocciaASTNode>.Create(False);
  OuterBody := nil;
  try
    SavedInAsyncFunction := FInAsyncFunction;
    SavedInGeneratorFunction := FInGeneratorFunction;
    SavedSuperPropertyAllowed := FSuperPropertyAllowed;
    SavedInClassFieldInitializer := FInClassFieldInitializer;
    SavedNamespaceBodyFunctionDepth := FNamespaceBodyFunctionDepth;
    Inc(FFunctionDepth);
    FInAsyncFunction := 0;
    FInGeneratorFunction := 0;
    FSuperPropertyAllowed := False;
    FInClassFieldInitializer := False;
    FNamespaceBodyFunctionDepth := FFunctionDepth;
    OuterDirectEvalUsage := EnterDirectEvalScope;
    try
      EnterFunctionLabelScope(SavedActiveLabels, SavedActiveIterationLabels,
        SavedDirectLabelStart);
      try
        while not Check(gttRightBrace) and not IsAtEnd do
          NamespaceBodyStatement(Written, Body);
        Consume(gttRightBrace, 'Expected "}" after namespace body',
          SSuggestCloseBlock);
        if not FEarlyErrorsChecked and (Written.Count > 0) then
          ValidateStatementListDeclarations(Written.ToArray, True,
            EffectiveNonStrictModeEnabled, nil, FFileName,
            GetSourceLinesLazily);
      finally
        LeaveFunctionLabelScope(SavedActiveLabels, SavedActiveIterationLabels,
          SavedDirectLabelStart);
      end;
      BodyDirectEvalUsage := FDirectEvalUsage;
    finally
      LeaveDirectEvalScope(OuterDirectEvalUsage);
      FNamespaceBodyFunctionDepth := SavedNamespaceBodyFunctionDepth;
      FInClassFieldInitializer := SavedInClassFieldInitializer;
      FSuperPropertyAllowed := SavedSuperPropertyAllowed;
      FInGeneratorFunction := SavedInGeneratorFunction;
      FInAsyncFunction := SavedInAsyncFunction;
      Dec(FFunctionDepth);
    end;
  except
    Written.Free;
    Body.Free;
    raise;
  end;

  // from `namespace` to the body's '}'
  Span := SourceSpanAtPosition(Line, Column);

  // TypeScript's getModuleInstanceState: a body of interfaces, type aliases
  // and namespaces that are not instantiated, or no body at all, makes
  // nothing at run time. Any other statement, `;` and `declare` included,
  // instantiates the namespace.
  Instantiated := False;
  for I := 0 to Body.Count - 1 do
  begin
    Node := Body[I];
    if Node is TGocciaNamespaceDeclaration then
    begin
      if TGocciaNamespaceDeclaration(Node).IsInstantiated then
        Instantiated := True;
    end
    else if not ((Node is TGocciaEmptyStatement) and
       (TGocciaEmptyStatement(Node).ErasedTypeKind in [etkTypeAlias,
         etkInterface, etkExportTypeAlias, etkExportInterface])) then
      Instantiated := True;
    if Instantiated then
      Break;
  end;

  // The innermost part holds the body; each part before it holds the next,
  // exported.
  Inner := nil;
  for I := High(Names) downto 0 do
  begin
    if I < High(Names) then
    begin
      OuterBody := TObjectList<TGocciaASTNode>.Create(False);
      OuterBody.Add(Inner);
      Body := OuterBody;
    end;
    Fn := TGocciaFunctionExpression.Create(nil,
      TGocciaBlockStatement.Create(Body, Span), Span);
    Fn.ParsedInStrictMode := FStrictModeActive;
    Fn.DirectEvalUsage := BodyDirectEvalUsage;
    if I = 0 then
      Result := TGocciaNamespaceDeclaration.Create(Names[I], Fn, Written, Span)
    else
      Result := TGocciaNamespaceDeclaration.Create(Names[I], Fn,
        TObjectList<TGocciaASTNode>.Create(False), Span);
    Result.NameOffset := Offsets[I];
    Result.IsInstantiated := Instantiated;
    Result.IsExported := I > 0;
    Inner := Result;
  end;
  Result.DisplayName := DisplayName;
end;

// One statement of a namespace body: AWritten gets it as written, ABody what
// runs. `export` before a declaration makes what it declares a property of
// the namespace's object, as TypeScript's emit does: an exported variable is
// written to the property (TGocciaNamespaceExportVariables), and an exported
// function, class or enum is copied to it where its declaration stands
// (TGocciaNamespaceExportBinding). Export lists, defaults, re-exports and
// `export =` are module syntax, refused as TypeScript refuses them (TS1194,
// TS1063).
procedure TGocciaParser.NamespaceBodyStatement(const AWritten,
  ABody: TObjectList<TGocciaASTNode>);
var
  ExportToken, DecoratorStart: TGocciaToken;
  Decorators: TGocciaDecoratorList;
  S: TGocciaStatement;
  Nested: TGocciaNamespaceDeclaration;
  Span: TGocciaSourceSpan;
  HasDecorators: Boolean;
  AmbientStart, I, Depth: Integer;
  AmbientConst, AtName: Boolean;
  Token: TGocciaToken;
  Binding: TGocciaNamespaceExportBinding;
begin
  HasDecorators := False;
  Decorators := nil;
  DecoratorStart := nil;
  if Check(gttAt) then
  begin
    // proposal-decorators: `DecoratorList? export ClassDeclaration`
    DecoratorStart := Peek;
    Decorators := ParseDecorators;
    if not Check(gttExport) then
    begin
      S := DecoratedClassDeclaration(Decorators, DecoratorStart);
      AWritten.Add(S);
      ABody.Add(S);
      Exit;
    end;
    HasDecorators := True;
  end;
  if not Check(gttExport) then
  begin
    S := StatementWithoutDirectLabels;
    AWritten.Add(S);
    ABody.Add(S);
    Exit;
  end;
  ExportToken := Advance;
  if Check(gttDefault) or Check(gttLeftBrace) or Check(gttStar) or
     Check(gttAssign) or Check(gttImport) or
     (CheckUnescapedIdentifierKeyword(KEYWORD_TYPE) and
      (CheckNext(gttLeftBrace) or CheckNext(gttStar))) then
    raise TGocciaSyntaxError.Create(SErrorNamespaceExportForm,
      ExportToken.StartLine, ExportToken.Column, FFileName, FSourceLines,
      SSuggestNamespaceExportForm);
  if not HasDecorators and StartsNamespaceStatement then
  begin
    Nested := NamespaceDeclaration;
    Nested.IsExported := True;
    Span := SourceSpanAtPosition(ExportToken.StartLine, ExportToken.Column);
    AWritten.Add(TGocciaExportNamespaceDeclaration.Create(Nested, Span));
    ABody.Add(Nested);
    Exit;
  end;
  // `export declare let x: T, y: U;`: the names, read back from the tokens
  // the erased declaration covered
  AmbientStart := -1;
  AmbientConst := False;
  if not HasDecorators and CheckUnescapedIdentifierKeyword(KEYWORD_DECLARE) and
     (CheckNext(gttLet) or CheckNext(gttConst) or CheckNext(gttVar)) then
  begin
    AmbientStart := FCurrent + 2;
    AmbientConst := CheckNext(gttConst);
  end;
  S := ExportDeclaration(Decorators, DecoratorStart);
  AWritten.Add(S);
  if (AmbientStart >= 0) and (S is TGocciaEmptyStatement) then
  begin
    ABody.Add(S);
    // A name is the first word at bracket depth 0 and each word after a ','
    // there; a type's brackets, generic arguments included, nest.
    Depth := 0;
    AtName := True;
    for I := AmbientStart to FCurrent - 1 do
    begin
      Token := FTokens.At(I);
      case Token.TokenType of
        gttLeftParen, gttLeftBracket, gttLeftBrace, gttLess:
          Inc(Depth);
        gttRightParen, gttRightBracket, gttRightBrace, gttGreater:
          Dec(Depth);
        gttRightShift:
          Dec(Depth, 2);
        gttUnsignedRightShift:
          Dec(Depth, 3);
        gttComma:
          if Depth = 0 then
          begin
            AtName := True;
            Continue;
          end;
      end;
      if AtName and (Depth = 0) and (Token.TokenType <> gttComma) then
      begin
        Binding := TGocciaNamespaceExportBinding.Create(Token.Lexeme, S.Span);
        Binding.Ambient := True;
        Binding.IsConst := AmbientConst;
        ABody.Add(Binding);
      end;
      AtName := False;
    end;
    Exit;
  end;
  if S is TGocciaExportVariableDeclaration then
    ABody.Add(TGocciaNamespaceExportVariables.Create(
      TGocciaExportVariableDeclaration(S).Declaration, S.Span))
  else if S is TGocciaExportDestructuringDeclaration then
    ABody.Add(TGocciaNamespaceExportVariables.Create(
      TGocciaExportDestructuringDeclaration(S).Declaration, S.Span))
  else if S is TGocciaExportFunctionDeclaration then
  begin
    ABody.Add(TGocciaExportFunctionDeclaration(S).Declaration);
    ABody.Add(TGocciaNamespaceExportBinding.Create(
      TGocciaExportFunctionDeclaration(S).Declaration.Name, S.Span));
  end
  else if S is TGocciaExportClassDeclaration then
  begin
    ABody.Add(TGocciaExportClassDeclaration(S).Declaration);
    ABody.Add(TGocciaNamespaceExportBinding.Create(
      TGocciaExportClassDeclaration(S).Declaration.ClassDefinition.Name, S.Span));
  end
  else if S is TGocciaExportEnumDeclaration then
  begin
    ABody.Add(TGocciaExportEnumDeclaration(S).Declaration);
    ABody.Add(TGocciaNamespaceExportBinding.Create(
      TGocciaExportEnumDeclaration(S).Declaration.Name, S.Span));
  end
  else
    // an erased type, ambient declaration or overload signature
    ABody.Add(S);
end;

function TGocciaParser.BitwiseOr: TGocciaExpression;
var
  Op: TGocciaToken;
begin
  Result := BitwiseXor;
  while PeekWithLexicalGoal(glgInputElementDiv).TokenType = gttBitwiseOr do
  begin
    Op := Advance;
    Result := MakeBinary(Result, Op.TokenType,
      BitwiseXor, Op.Span);
    CountChainLink;
  end;
end;

function TGocciaParser.BitwiseXor: TGocciaExpression;
var
  Op: TGocciaToken;
begin
  Result := BitwiseAnd;
  while PeekWithLexicalGoal(glgInputElementDiv).TokenType = gttBitwiseXor do
  begin
    Op := Advance;
    Result := MakeBinary(Result, Op.TokenType,
      BitwiseAnd, Op.Span);
    CountChainLink;
  end;
end;

function TGocciaParser.BitwiseAnd: TGocciaExpression;
var
  Op: TGocciaToken;
begin
  Result := Equality;
  while PeekWithLexicalGoal(glgInputElementDiv).TokenType = gttBitwiseAnd do
  begin
    Op := Advance;
    Result := MakeBinary(Result, Op.TokenType,
      Equality, Op.Span);
    CountChainLink;
  end;
end;

function TGocciaParser.Shift: TGocciaExpression;
var
  Op: TGocciaToken;
begin
  Result := Addition;
  while PeekWithLexicalGoal(glgInputElementDiv).TokenType in [gttLeftShift, gttRightShift, gttUnsignedRightShift] do
  begin
    Op := Advance;
    Result := MakeBinary(Result, Op.TokenType,
      Addition, Op.Span);
    CountChainLink;
  end;
end;

function TGocciaParser.ConvertNumberLiteral(const ALexeme: string): Double;
var
  Value: Double;
  NormalizedLexeme: string;
  I, Steps: Integer;
  IsLegacyOctal: Boolean;
begin
  NormalizedLexeme := ALexeme;
  if (Length(NormalizedLexeme) > 0) and (NormalizedLexeme[1] = '.') then
    NormalizedLexeme := '0' + NormalizedLexeme;

  // Handle special number formats
  if Length(NormalizedLexeme) >= 3 then
  begin
    if (NormalizedLexeme[1] = '0') and
       (NormalizedLexeme[2] in ['b', 'B', 'o', 'O', 'x', 'X']) then
      // a long numeral's conversion looks at the run's limits as it goes
      Exit(NonDecimalIntegerTextToNumber(NormalizedLexeme,
        @CheckCompileLimitsNow));
  end;

  // ES2026 §12.9.3 LegacyOctalIntegerLiteral
  if (Length(NormalizedLexeme) >= 2) and
     (NormalizedLexeme[1] = '0') and
     (NormalizedLexeme[2] in ['0'..'7']) then
  begin
    IsLegacyOctal := True;
    // a pass as long as the numeral: it looks at the run's limits as it goes
    Steps := COMPILE_LIMIT_STEPS;
    for I := 2 to Length(NormalizedLexeme) do
    begin
      Dec(Steps);
      if Steps <= 0 then
        CheckCompileLimits(Steps);
      if not (NormalizedLexeme[I] in ['0'..'7']) then
      begin
        IsLegacyOctal := False;
        Break;
      end;
    end;

    if IsLegacyOctal then
    begin
      if FStrictModeActive then
        raise TGocciaSyntaxError.Create(
          'Legacy octal integer literals are not allowed in strict mode',
          CursorLine, CursorColumn, FFileName, FSourceLines,
          SSuggestNumberFormatValid);

      Exit(TBigInteger.FromOctalString(NormalizedLexeme,
        @CheckCompileLimitsNow).ToDouble);
    end;
  end;

  // ES2026 §12.9.3.1: a NonOctalDecimalIntegerLiteral (a leading 0, then a digit) is not allowed in strict mode
  if FStrictModeActive and (Length(NormalizedLexeme) >= 2) and (NormalizedLexeme[1] = '0') and
     (NormalizedLexeme[2] in ['0'..'9']) then
    raise TGocciaSyntaxError.Create(
      'Decimals with leading zeros are not allowed in strict mode',
      CursorLine, CursorColumn, FFileName, FSourceLines,
      SSuggestNumberFormatValid);

  // NumericLiteral grammar is owned by the lexer/parser; Goccia.NumericText owns the
  // exact decimal MV -> binary64 rounding shared with runtime coercion. The
  // exact conversion's time grows with the square of the digit count: it
  // looks at the run's limits as it goes.
  Value := DecimalTextToNumber(NormalizedLexeme, @CheckCompileLimitsNow);
  if not IsNan(Value) then
    Exit(Value);

  raise TGocciaSyntaxError.Create('Invalid number format: ' + ALexeme, CursorLine, CursorColumn,
    FFileName, FSourceLines,
    SSuggestNumberFormatValid);
end;

// ES2026 §12.9.3 BigIntLiteral
function TGocciaParser.ConvertBigIntLiteralName(const ALexeme: string): string;
var
  DigitStr: string;
begin
  if Length(ALexeme) >= 3 then
  begin
    if (ALexeme[1] = '0') and ((ALexeme[2] = 'x') or (ALexeme[2] = 'X')) then
    begin
      DigitStr := Copy(ALexeme, 3, Length(ALexeme) - 2);
      Exit(TBigInteger.FromHexString(DigitStr, @CheckCompileLimitsNow).ToString);
    end
    else if (ALexeme[1] = '0') and ((ALexeme[2] = 'b') or (ALexeme[2] = 'B')) then
    begin
      DigitStr := Copy(ALexeme, 3, Length(ALexeme) - 2);
      Exit(TBigInteger.FromBinaryString(DigitStr, @CheckCompileLimitsNow).ToString);
    end
    else if (ALexeme[1] = '0') and ((ALexeme[2] = 'o') or (ALexeme[2] = 'O')) then
    begin
      DigitStr := Copy(ALexeme, 3, Length(ALexeme) - 2);
      Exit(TBigInteger.FromOctalString(DigitStr, @CheckCompileLimitsNow).ToString);
    end;
  end;

  { the conversion's time grows with the square of the digit count: it looks at the run's limits as it goes }
  Result := TBigInteger.FromDecimalString(ALexeme, @CheckCompileLimitsNow).ToString;
end;

function TGocciaParser.ConvertBigIntLiteral(const ALexeme: string): TBigInteger;
var
  DigitStr: string;
begin
  if Length(ALexeme) >= 3 then
  begin
    if (ALexeme[1] = '0') and ((ALexeme[2] = 'x') or (ALexeme[2] = 'X')) then
    begin
      DigitStr := Copy(ALexeme, 3, Length(ALexeme) - 2);
      Exit(TBigInteger.FromHexString(DigitStr, @CheckCompileLimitsNow));
    end
    else if (ALexeme[1] = '0') and ((ALexeme[2] = 'b') or (ALexeme[2] = 'B')) then
    begin
      DigitStr := Copy(ALexeme, 3, Length(ALexeme) - 2);
      Exit(TBigInteger.FromBinaryString(DigitStr, @CheckCompileLimitsNow));
    end
    else if (ALexeme[1] = '0') and ((ALexeme[2] = 'o') or (ALexeme[2] = 'O')) then
    begin
      DigitStr := Copy(ALexeme, 3, Length(ALexeme) - 2);
      Exit(TBigInteger.FromOctalString(DigitStr, @CheckCompileLimitsNow));
    end;
  end;

  { the conversion's time grows with the square of the digit count: it looks at the run's limits as it goes }
  Result := TBigInteger.FromDecimalString(ALexeme, @CheckCompileLimitsNow);
end;

function TGocciaParser.IsAssignmentPattern(const AExpr: TGocciaExpression): Boolean;
begin
  // Check if an expression could be a destructuring pattern
  // Only arrays and objects are destructuring patterns for assignments
  // Simple identifiers should be regular assignments, not destructuring
  Result := (AExpr is TGocciaArrayExpression) or (AExpr is TGocciaObjectExpression);
end;

// Every nested binding pattern is parsed from here.
function TGocciaParser.ParsePattern: TGocciaDestructuringPattern;
begin
  EnterNesting;
  Result := UnguardedPattern;
  LeaveNesting;
end;

function TGocciaParser.UnguardedPattern: TGocciaDestructuringPattern;
var
  BindingToken: TGocciaToken;
begin
  if Check(gttLeftBracket) then
  begin
    Advance; // consume '['
    Result := ParseArrayPattern;
  end
  else if Check(gttLeftBrace) then
  begin
    Advance; // consume '{'
    Result := ParseObjectPattern;
  end
  // ES2026 §14.3.3 BindingElement : SingleNameBinding
  // ES2026 §13.1 BindingIdentifier : Identifier
  // Contextual words with their own token types (`as`, `from`, `static`)
  // are Identifiers too; ValidateIdentifierBinding rejects the ones that
  // are reserved in strict mode code.
  else if IsIdentifierBindingToken(AskedTokenType) then
  begin
    BindingToken := Advance;
    ValidateIdentifierBinding(BindingToken);
    Result := TGocciaIdentifierDestructuringPattern.Create(
      BindingToken.Lexeme, BindingToken.Span);
  end
  else
    RaiseSyntaxErrorAtCursor('Expected destructuring pattern',
      SSuggestDestructuringArrayOrObject);
end;

function TGocciaParser.ParseArrayPattern: TGocciaArrayDestructuringPattern;
var
  Elements: TObjectList<TGocciaDestructuringPattern>;
  Pattern: TGocciaDestructuringPattern;
  RestSpan: TGocciaSourceSpan;
  Line, Column: Integer;
begin
  Line := Previous.StartLine;
  Column := Previous.Column;
  Elements := TObjectList<TGocciaDestructuringPattern>.Create(True);

  try
    while not Check(gttRightBracket) and not IsAtEnd do
    begin
      if Check(gttComma) then
      begin
        // Hole in array pattern
        Elements.Add(nil);
      end
      else if Match(gttSpread) then
      begin
        // Rest pattern: ...rest. The span of the `...` is read before the
        // pattern is parsed: after the parse Previous is its last token.
        RestSpan := Previous.Span;
        Pattern := ParsePattern;
        Elements.Add(TGocciaRestDestructuringPattern.Create(Pattern, RestSpan));
        // ES2026 §14.3.3: BindingRestElement ends ArrayBindingPattern with no
        // trailing comma or further elements.
        if Check(gttComma) then
          raise TGocciaSyntaxError.Create('Rest element must be the last element',
            RestSpan.StartLine, RestSpan.StartColumn, FFileName, FSourceLines,
            SSuggestDestructuringRestLast);
        Break;
      end
      else
      begin
        Pattern := ParsePattern;

        // Check for default value
        if Match(gttAssign) then
        begin
          Pattern := TGocciaAssignmentDestructuringPattern.Create(Pattern,
            AssignmentAllowIn, Pattern.Span);
        end;

        Elements.Add(Pattern);
      end;

      if not Match(gttComma) then
        Break;
    end;

    Consume(gttRightBracket, 'Expected "]" after array pattern',
      SSuggestCloseBracketDestructuringPattern);
  except
    Elements.Free;
    raise;
  end;
  Result := TGocciaArrayDestructuringPattern.Create(Elements, SourceSpanAtPosition(Line, Column));
end;

function TGocciaParser.ParseObjectPattern: TGocciaObjectDestructuringPattern;
var
  Properties: TObjectList<TGocciaDestructuringProperty>;
  Key: string;
  Pattern: TGocciaDestructuringPattern;
  Prop: TGocciaDestructuringProperty;
  Line, Column: Integer;
  IsComputed: Boolean;
  CanUseShorthand: Boolean;
  NumericValue: Double;
  KeyExpression: TGocciaExpression;
  KeyToken: TGocciaToken;
  RestSpan: TGocciaSourceSpan;
begin
  Line := Previous.StartLine;
  Column := Previous.Column;
  Properties := TObjectList<TGocciaDestructuringProperty>.Create(True);

  try
    while not Check(gttRightBrace) and not IsAtEnd do
    begin
      IsComputed := False;
      CanUseShorthand := False;
      KeyExpression := nil;

      if Match(gttSpread) then
      begin
        // Rest pattern in object: ...rest. The span of the `...` is read
        // before the pattern is parsed: after the parse Previous is its last
        // token.
        RestSpan := Previous.Span;
        Pattern := ParsePattern;
        Prop := TGocciaDestructuringProperty.Create('', TGocciaRestDestructuringPattern.Create(Pattern, RestSpan));
        Properties.Add(Prop);
        // ES2026 §14.3.3: BindingRestProperty ends ObjectBindingPattern with
        // no trailing comma or further properties.
        if Check(gttComma) then
          raise TGocciaSyntaxError.Create('Rest property must be the last property',
            RestSpan.StartLine, RestSpan.StartColumn, FFileName, FSourceLines,
            SSuggestDestructuringRestLast);
        Break;
      end
      else
      begin
        // Parse property key
        if Match(gttLeftBracket) then
        begin
          // Computed property: [expr]: pattern
          IsComputed := True;
          KeyExpression := AssignmentAllowIn;
          Key := ''; // Will be computed at runtime
          Consume(gttRightBracket, 'Expected "]" after computed property key',
            SSuggestCloseBracketComputedPropertyKey);
        end
        else if IsIdentifierNameToken(AskedTokenType) then
        begin
          KeyToken := Advance;
          CanUseShorthand := True;
          Key := KeyToken.Lexeme;
        end
        else if Check(gttString) then
        begin
          Key := AdvanceStringLiteral.Lexeme;
        end
        else if Check(gttNumber) then
        begin
          NumericValue := ConvertNumberLiteral(Advance.Lexeme);
          Key := NumberToString(NumericValue);
        end
        else if Check(gttBigInt) then
        begin
          Key := ConvertBigIntLiteralName(Advance.Lexeme);
        end
        else
          RaiseSyntaxErrorAtCursor('Expected property name in object pattern',
            SSuggestObjectPatternPropertyName);

        // Check for shorthand or full syntax
        if Match(gttColon) then
        begin
          // Full syntax: key: pattern
          Pattern := ParsePattern;

          // Check for default value
          if Match(gttAssign) then
          begin
            Pattern := TGocciaAssignmentDestructuringPattern.Create(Pattern,
              AssignmentAllowIn, Pattern.Span);
          end;
        end
        else
        begin
          if not CanUseShorthand then
            raise TGocciaSyntaxError.Create(
              'Object pattern shorthand requires an identifier property name',
              Previous.StartLine, Previous.Column, FFileName, FSourceLines,
              'Use "key: binding" for string, numeric, or computed keys');
          if not IsIdentifierBindingToken(KeyToken.TokenType) then
            raise TGocciaSyntaxError.Create(
              'Object pattern shorthand requires an identifier binding',
              KeyToken.StartLine, KeyToken.Column, FFileName, FSourceLines,
              'Use "key: binding" when the property name is a keyword');
          ValidateIdentifierBinding(KeyToken);
          // Shorthand syntax: {name} means {name: name}
          Pattern := TGocciaIdentifierDestructuringPattern.Create(Key,
            KeyToken.Span);

          // Check for default value in shorthand
          if Match(gttAssign) then
          begin
            Pattern := TGocciaAssignmentDestructuringPattern.Create(Pattern,
              AssignmentAllowIn, Pattern.Span);
          end;
        end;

        Prop := TGocciaDestructuringProperty.Create(Key, Pattern, IsComputed, KeyExpression);
        Properties.Add(Prop);
      end;

      if not Match(gttComma) then
        Break;
    end;

    Consume(gttRightBrace, 'Expected "}" after object pattern',
      SSuggestCloseDestructuringPattern);
  except
    Properties.Free;
    raise;
  end;
  Result := TGocciaObjectDestructuringPattern.Create(Properties, SourceSpanAtPosition(Line, Column));
end;

function ExpressionContainsCoverInitializedName(
  const AExpr: TGocciaExpression): Boolean;
var
  MemberExpr: TGocciaMemberExpression;
  ObjectExpr: TGocciaObjectExpression;
  SourceEntry: TGocciaPropertySourceOrder;
begin
  if not Assigned(AExpr) then
    Exit(False);

  if AExpr is TGocciaObjectExpression then
  begin
    ObjectExpr := TGocciaObjectExpression(AExpr);
    for SourceEntry in ObjectExpr.PropertySourceOrder do
      if (SourceEntry.PropertyType = pstStatic) and
         not SourceEntry.UsesColonSyntax and
         (SourceEntry.Expression is TGocciaAssignmentExpression) then
        Exit(True);
    Exit(False);
  end;

  if AExpr is TGocciaMemberExpression then
  begin
    MemberExpr := TGocciaMemberExpression(AExpr);
    Exit(ExpressionContainsCoverInitializedName(MemberExpr.ObjectExpr));
  end;

  if AExpr is TGocciaSpreadExpression then
    Exit(ExpressionContainsCoverInitializedName(
      TGocciaSpreadExpression(AExpr).Argument));

  Result := False;
end;

// A member or call that is, or is reached through, an optional link (`a?.b`, `a?.b.c`): never an assignment
// target. Parentheses end the chain: `(a?.b).c` is a target.
function IsInOptionalChain(AExpr: TGocciaExpression): Boolean;
begin
  while Assigned(AExpr) do
  begin
    if AExpr is TGocciaMemberExpression then
    begin
      if TGocciaMemberExpression(AExpr).Optional then
        Exit(True);
      AExpr := TGocciaMemberExpression(AExpr).ObjectExpr;
    end
    else if AExpr is TGocciaPrivateMemberExpression then
    begin
      if TGocciaPrivateMemberExpression(AExpr).Optional then
        Exit(True);
      AExpr := TGocciaPrivateMemberExpression(AExpr).ObjectExpr;
    end
    else if AExpr is TGocciaCallExpression then
    begin
      if TGocciaCallExpression(AExpr).Optional then
        Exit(True);
      AExpr := TGocciaCallExpression(AExpr).Callee;
    end
    else
      Exit(False);
    if Assigned(AExpr) and AExpr.Parenthesized then
      Exit(False);
  end;
  Result := False;
end;

// ES2026 §13.15.1: in strict code `eval` and `arguments` are not simple assignment targets
procedure TGocciaParser.CheckStrictAssignmentName(const AName: string; const ALine, AColumn: Integer);
begin
  if FStrictModeActive and ((AName = IDENTIFIER_EVAL) or (AName = IDENTIFIER_ARGUMENTS)) then
    raise TGocciaSyntaxError.Create(SUnexpectedEvalOrArgumentsInStrictMode, ALine, AColumn, FFileName,
      FSourceLines, SSuggestValidAssignmentTarget);
end;

function TGocciaParser.ForHeadTargetPattern(const AExpr: TGocciaExpression): TGocciaDestructuringPattern;
var Member: TGocciaMemberExpression;
begin
  if not IsWebCompatCallTarget(AExpr) then
    Exit(ConvertToPattern(AExpr));
  Member := TGocciaMemberExpression.Create(
    TGocciaCallAssignmentTargetExpression.Create(AExpr, AExpr.Span),
    'value', False, AExpr.Span);
  Result := TGocciaMemberExpressionDestructuringPattern.Create(Member, AExpr.Span);
end;

function TGocciaParser.ConvertToPattern(const AExpr: TGocciaExpression): TGocciaDestructuringPattern;
var
  ArrayExpr: TGocciaArrayExpression;
  ObjectExpr: TGocciaObjectExpression;
  IdentifierExpr: TGocciaIdentifierExpression;
  AssignmentExpr: TGocciaAssignmentExpression;
  DestructuringAssignmentExpr: TGocciaDestructuringAssignmentExpression;
  PrivateMemberExpr: TGocciaPrivateMemberExpression;
  Elements: TObjectList<TGocciaDestructuringPattern>;
  Properties: TObjectList<TGocciaDestructuringProperty>;
  I: Integer;
  ComputedPair: TPair<TGocciaExpression, TGocciaExpression>;
  PropPair: TGocciaExpressionMap.TKeyValuePair;
  Prop: TGocciaDestructuringProperty;
  SourceEntry: TGocciaPropertySourceOrder;
  ValueExpr: TGocciaExpression;
  TargetSpan: TGocciaSourceSpan;
  Target: TGocciaExpression;
  TargetPattern: TGocciaIdentifierDestructuringPattern;
  Steps: Integer;
begin
  // a list of elements or properties is as long as its source: its conversion
  // looks at the run's limits as it goes
  Steps := COMPILE_LIMIT_STEPS;
  if Assigned(AExpr) and AExpr.Parenthesized and
     ((AExpr is TGocciaArrayExpression) or
      (AExpr is TGocciaObjectExpression) or
      (AExpr is TGocciaAssignmentExpression) or
      (AExpr is TGocciaDestructuringAssignmentExpression) or
      (AExpr is TGocciaPropertyAssignmentExpression) or
      (AExpr is TGocciaComputedPropertyAssignmentExpression) or
      (AExpr is TGocciaPrivatePropertyAssignmentExpression)) then
    raise TGocciaSyntaxError.Create('Parenthesized destructuring target',
      AExpr.Line, AExpr.Column, FFileName, FSourceLines,
      SSuggestDestructuringInvalidTarget);
  if IsInstantiationExpression(AExpr) then
    raise TGocciaSyntaxError.Create('Invalid destructuring target',
      AExpr.Line, AExpr.Column, FFileName, FSourceLines,
      SSuggestDestructuringInvalidTarget);

  if AExpr is TGocciaIdentifierExpression then
  begin
    IdentifierExpr := TGocciaIdentifierExpression(AExpr);
    CheckStrictAssignmentName(IdentifierExpr.Name, AExpr.Line, AExpr.Column);
    Result := TGocciaIdentifierDestructuringPattern.Create(IdentifierExpr.Name, AExpr.Span);
    Result.CopyWrappersFrom(AExpr);
  end
  else if AExpr is TGocciaAssignmentExpression then
  begin
    // Handle assignment expressions (for default values)
    AssignmentExpr := TGocciaAssignmentExpression(AExpr);
    CheckStrictAssignmentName(AssignmentExpr.Name, AExpr.Line, AExpr.Column);
    { The target's own span when the parser kept the target, so the
      pattern's name is located at the name rather than at the `=`. }
    if Assigned(AssignmentExpr.Target) then
      TargetSpan := AssignmentExpr.Target.Span
    else
      TargetSpan := AExpr.Span;
    TargetPattern := TGocciaIdentifierDestructuringPattern.Create(AssignmentExpr.Name, TargetSpan);
    TargetPattern.CopyWrappersFrom(AssignmentExpr.Target);
    Result := TGocciaAssignmentDestructuringPattern.Create(
      TargetPattern,
      AssignmentExpr.Value,
      AExpr.Span
    );
  end
  else if AExpr is TGocciaDestructuringAssignmentExpression then
  begin
    DestructuringAssignmentExpr := TGocciaDestructuringAssignmentExpression(AExpr);
    Result := TGocciaAssignmentDestructuringPattern.Create(
      DestructuringAssignmentExpr.Left,
      DestructuringAssignmentExpr.Right,
      AExpr.Span
    );
  end
  else if AExpr is TGocciaArrayExpression then
  begin
    ArrayExpr := TGocciaArrayExpression(AExpr);
    Elements := TObjectList<TGocciaDestructuringPattern>.Create(True);

    try
      for I := 0 to ArrayExpr.Elements.Count - 1 do
      begin
        Dec(Steps);
        if Steps <= 0 then
          CheckCompileLimits(Steps);
        if (ArrayExpr.Elements[I] = nil) or
          (ArrayExpr.Elements[I] is TGocciaHoleExpression) then
          Elements.Add(nil)  // Hole
        else if ArrayExpr.Elements[I] is TGocciaSpreadExpression then
        begin
          // AssignmentRestElement ends the list, without a comma after it or an initializer
          if (I <> ArrayExpr.Elements.Count - 1) or ArrayExpr.RestFollowedByComma then
            raise TGocciaSyntaxError.Create('Rest element must be the last element',
              ArrayExpr.Elements[I].Line, ArrayExpr.Elements[I].Column, FFileName, FSourceLines,
              SSuggestDestructuringRestLast);
          if (TGocciaSpreadExpression(ArrayExpr.Elements[I]).Argument is TGocciaAssignmentExpression) or
             (TGocciaSpreadExpression(ArrayExpr.Elements[I]).Argument is TGocciaDestructuringAssignmentExpression) then
            raise TGocciaSyntaxError.Create('Rest element must be the last element',
              ArrayExpr.Elements[I].Line, ArrayExpr.Elements[I].Column, FFileName, FSourceLines,
              SSuggestDestructuringInvalidTarget);
          Elements.Add(TGocciaRestDestructuringPattern.Create(
            ConvertToPattern(TGocciaSpreadExpression(ArrayExpr.Elements[I]).Argument),
            ArrayExpr.Elements[I].Span));
        end
        else
          Elements.Add(ConvertToPattern(ArrayExpr.Elements[I]));
      end;
    except
      Elements.Free;
      raise;
    end;

    Result := TGocciaArrayDestructuringPattern.Create(Elements, AExpr.Span);
    Result.CopyWrappersFrom(AExpr);
  end
  else if AExpr is TGocciaObjectExpression then
  begin
    ObjectExpr := TGocciaObjectExpression(AExpr);
    Properties := TObjectList<TGocciaDestructuringProperty>.Create(True);

    try
      if Length(ObjectExpr.PropertySourceOrder) > 0 then
      begin
        for I := 0 to High(ObjectExpr.PropertySourceOrder) do
        begin
          Dec(Steps);
          if Steps <= 0 then
            CheckCompileLimits(Steps);
          SourceEntry := ObjectExpr.PropertySourceOrder[I];
          case SourceEntry.PropertyType of
            pstStatic:
            begin
              ValueExpr := SourceEntry.Expression;
              if not Assigned(ValueExpr) then
                ObjectExpr.Properties.TryGetValue(SourceEntry.StaticKey, ValueExpr);
              if Assigned(ValueExpr) then
              begin
                Prop := TGocciaDestructuringProperty.Create(
                  SourceEntry.StaticKey, ConvertToPattern(ValueExpr));
                Properties.Add(Prop);
              end;
            end;
            pstComputed:
            begin
              ComputedPair := ObjectExpr.ComputedPropertiesInOrder[
                SourceEntry.ComputedIndex];
              if ComputedPair.Key is TGocciaSpreadExpression then
              begin
                // AssignmentRestProperty ends the list, without a comma after it; its target is not a pattern
                if (I <> High(ObjectExpr.PropertySourceOrder)) or ObjectExpr.RestFollowedByComma then
                  raise TGocciaSyntaxError.Create('Rest property must be the last property',
                    ComputedPair.Key.Line, ComputedPair.Key.Column, FFileName, FSourceLines,
                    SSuggestDestructuringRestLast);
                if (TGocciaSpreadExpression(ComputedPair.Key).Argument is TGocciaArrayExpression) or
                   (TGocciaSpreadExpression(ComputedPair.Key).Argument is TGocciaObjectExpression) then
                  raise TGocciaSyntaxError.Create('Rest property must be the last property',
                    ComputedPair.Key.Line, ComputedPair.Key.Column, FFileName, FSourceLines,
                    SSuggestDestructuringInvalidTarget);
                Prop := TGocciaDestructuringProperty.Create('',
                  TGocciaRestDestructuringPattern.Create(
                    ConvertToPattern(
                      TGocciaSpreadExpression(ComputedPair.Key).Argument),
                    ComputedPair.Key.Span));
                Properties.Add(Prop);
              end
              else
              begin
                Prop := TGocciaDestructuringProperty.Create('',
                  ConvertToPattern(ComputedPair.Value), True,
                  ComputedPair.Key);
                Properties.Add(Prop);
              end;
            end;
            pstGetter, pstSetter, pstComputedGetter, pstComputedSetter:
              raise TGocciaSyntaxError.Create('Invalid destructuring target',
                AExpr.Line, AExpr.Column, FFileName, FSourceLines,
                SSuggestDestructuringInvalidTarget);
          end;
        end;
      end
      else
      begin
        for PropPair in ObjectExpr.Properties do
        begin
          Dec(Steps);
          if Steps <= 0 then
            CheckCompileLimits(Steps);
          Prop := TGocciaDestructuringProperty.Create(
            PropPair.Key, ConvertToPattern(PropPair.Value));
          Properties.Add(Prop);
        end;

        if Assigned(ObjectExpr.ComputedPropertiesInOrder) then
        begin
          for I := 0 to Length(ObjectExpr.ComputedPropertiesInOrder) - 1 do
          begin
            ComputedPair := ObjectExpr.ComputedPropertiesInOrder[I];
            if ComputedPair.Key is TGocciaSpreadExpression then
            begin
              Prop := TGocciaDestructuringProperty.Create('',
                TGocciaRestDestructuringPattern.Create(
                  ConvertToPattern(
                    TGocciaSpreadExpression(ComputedPair.Key).Argument),
                  ComputedPair.Key.Span));
              Properties.Add(Prop);
            end;
          end;
        end;
      end;
    except
      Properties.Free;
      raise;
    end;

    Result := TGocciaObjectDestructuringPattern.Create(Properties, AExpr.Span);
    Result.CopyWrappersFrom(AExpr);
  end
  else if AExpr is TGocciaMemberExpression then
  begin
    if IsInOptionalChain(AExpr) then
      raise TGocciaSyntaxError.Create('Invalid destructuring target', AExpr.Line, AExpr.Column, FFileName,
        FSourceLines, SSuggestDestructuringInvalidTarget);
    if ExpressionContainsCoverInitializedName(
       TGocciaMemberExpression(AExpr).ObjectExpr) then
      raise TGocciaSyntaxError.Create(
        'Cover initialized names are only valid in destructuring patterns',
        AExpr.Line, AExpr.Column, FFileName, FSourceLines,
        SSuggestDestructuringInvalidTarget);
    Result := TGocciaMemberExpressionDestructuringPattern.Create(
      TGocciaMemberExpression(AExpr), AExpr.Span);
  end
  else if AExpr is TGocciaPrivateMemberExpression then
  begin
    if IsInOptionalChain(AExpr) then
      raise TGocciaSyntaxError.Create('Invalid destructuring target', AExpr.Line, AExpr.Column, FFileName,
        FSourceLines, SSuggestDestructuringInvalidTarget);
    PrivateMemberExpr := TGocciaPrivateMemberExpression(AExpr);
    Result := TGocciaPrivateMemberExpressionDestructuringPattern.Create(
      PrivateMemberExpr, AExpr.Span);
  end
  else if AExpr is TGocciaPropertyAssignmentExpression then
  begin
    // obj.prop = default  ->  member expression pattern with default value.
    // The member the parser built for the left-hand side is that pattern.
    Target := TGocciaPropertyAssignmentExpression(AExpr).Target;
    if not (Target is TGocciaMemberExpression) then
      Target := TGocciaMemberExpression.Create(
        TGocciaPropertyAssignmentExpression(AExpr).ObjectExpr,
        TGocciaPropertyAssignmentExpression(AExpr).PropertyName,
        False, AExpr.Span);
    Result := TGocciaAssignmentDestructuringPattern.Create(
      TGocciaMemberExpressionDestructuringPattern.Create(
        TGocciaMemberExpression(Target), Target.Span),
      TGocciaPropertyAssignmentExpression(AExpr).Value,
      AExpr.Span);
  end
  else if AExpr is TGocciaComputedPropertyAssignmentExpression then
  begin
    // obj[key] = default  ->  computed member expression pattern with default
    // value. The member the parser built for the left-hand side is that
    // pattern.
    Target := TGocciaComputedPropertyAssignmentExpression(AExpr).Target;
    if not (Target is TGocciaMemberExpression) then
      Target := TGocciaMemberExpression.Create(
        TGocciaComputedPropertyAssignmentExpression(AExpr).ObjectExpr,
        TGocciaComputedPropertyAssignmentExpression(AExpr).PropertyExpression,
        AExpr.Span);
    Result := TGocciaAssignmentDestructuringPattern.Create(
      TGocciaMemberExpressionDestructuringPattern.Create(
        TGocciaMemberExpression(Target), Target.Span),
      TGocciaComputedPropertyAssignmentExpression(AExpr).Value,
      AExpr.Span);
  end
  else if AExpr is TGocciaPrivatePropertyAssignmentExpression then
  begin
    // ES2026 §13.15.5 AssignmentElement : DestructuringAssignmentTarget Initializer
    // obj.#prop = default  ->  private member expression pattern with default
    // value. The private member the parser built for the left-hand side is
    // that pattern, preserving its span, parentheses, and type assertions.
    Target := TGocciaPrivatePropertyAssignmentExpression(AExpr).Target;
    if not (Target is TGocciaPrivateMemberExpression) then
      Target := TGocciaPrivateMemberExpression.Create(
        TGocciaPrivatePropertyAssignmentExpression(AExpr).ObjectExpr,
        TGocciaPrivatePropertyAssignmentExpression(AExpr).PrivateName,
        AExpr.Span);
    Result := TGocciaAssignmentDestructuringPattern.Create(
      TGocciaPrivateMemberExpressionDestructuringPattern.Create(
        TGocciaPrivateMemberExpression(Target), Target.Span),
      TGocciaPrivatePropertyAssignmentExpression(AExpr).Value,
      AExpr.Span);
  end
  else
    raise TGocciaSyntaxError.Create('Invalid destructuring target', AExpr.Line, AExpr.Column, FFileName, FSourceLines,
      SSuggestDestructuringInvalidTarget);
end;

function TGocciaParser.SwitchStatement: TGocciaStatement;
var
  Discriminant: TGocciaExpression;
  DeclarationNodes: TList<TGocciaASTNode>;
  I, J: Integer;
  Cases: TObjectList<TGocciaCaseClause>;
  CaseClause: TGocciaCaseClause;
  TestExpression: TGocciaExpression;
  Statements: TObjectList<TGocciaStatement>;
  Line, Column, CaseLine, CaseColumn: Integer;
begin
  Line := Previous.StartLine;
  Column := Previous.Column;

  // Parse discriminant: switch (expression)
  Consume(gttLeftParen, 'Expected "(" after "switch"',
    SSuggestOpenParenSwitchExpression);
  Discriminant := Expression;
  Consume(gttRightParen, 'Expected ")" after switch discriminant',
    SSuggestCloseParenSwitchExpression);

  // Parse switch body
  Consume(gttLeftBrace, 'Expected "{" before switch body',
    SSuggestOpenBraceSwitchBody);

  Cases := TObjectList<TGocciaCaseClause>.Create(True);

  try
    while not Check(gttRightBrace) and not IsAtEnd do
    begin
      { A clause is one of the switch's statement lists, so it has to say where
        it begins: the whole switch is not an answer a rule can slice. }
      if Match(gttCase) then
      begin
        CaseLine := Previous.StartLine;
        CaseColumn := Previous.Column;
        // Parse case value
        TestExpression := Expression;
        Consume(gttColon, 'Expected ":" after case value',
          SSuggestAddColonAfterCase);
      end
      else if Match(gttDefault) then
      begin
        CaseLine := Previous.StartLine;
        CaseColumn := Previous.Column;
        // Default case
        TestExpression := nil;
        Consume(gttColon, 'Expected ":" after default',
          SSuggestAddColonAfterDefault);
      end
      else
      begin
        raise TGocciaSyntaxError.Create('Expected "case" or "default" in switch body',
          CursorLine, CursorColumn, FFileName, FSourceLines,
          SSuggestSwitchCaseOrDefault);
      end;

      // Parse statements until next case/default or end of switch
      Statements := TObjectList<TGocciaStatement>.Create(True);
      try
        while not Check(gttCase) and not Check(gttDefault) and not Check(gttRightBrace) and not IsAtEnd do
        begin
          Statements.Add(StatementWithoutDirectLabels);
        end;
      except
        Statements.Free;
        raise;
      end;

      CaseClause := TGocciaCaseClause.Create(TestExpression, Statements,
        SourceSpanAtPosition(CaseLine, CaseColumn));
      Cases.Add(CaseClause);
    end;

    Consume(gttRightBrace, 'Expected "}" after switch body',
      SSuggestCloseSwitchBody);
    DeclarationNodes := TList<TGocciaASTNode>.Create;
    try
      for I := 0 to Cases.Count - 1 do
        for J := 0 to Cases[I].Consequent.Count - 1 do
          DeclarationNodes.Add(Cases[I].Consequent[J]);
      if not FEarlyErrorsChecked then
        ValidateStatementListDeclarations(DeclarationNodes.ToArray, False,
          EffectiveNonStrictModeEnabled, nil, FFileName, GetSourceLinesLazily);
    finally
      DeclarationNodes.Free;
    end;
  except
    Cases.Free;
    raise;
  end;
  Result := TGocciaSwitchStatement.Create(Discriminant, Cases, SourceSpanAtPosition(Line, Column));
end;

function TGocciaParser.BreakStatement: TGocciaStatement;
var
  Line, Column: Integer;
  TargetLabel: string;
begin
  Line := Previous.StartLine;
  Column := Previous.Column;
  TargetLabel := '';

  // ES2026 §14.9 BreakStatement : break [no LineTerminator here] LabelIdentifier ;
  if FLabelStatementsEnabled and IsLabelIdentifierToken(AskedTokenType) and
     not HasLineTerminatorBeforePeek then
  begin
    TargetLabel := Advance.Lexeme;
    if FActiveLabels.IndexOf(TargetLabel) < 0 then
      raise TGocciaSyntaxError.Create('Undefined break target',
        Previous.StartLine, Previous.Column, FFileName, FSourceLines,
        'Use the name of an enclosing statement label');
  end;

  ConsumeSemicolonOrASI('Expected ";" after break statement',
    SSuggestAddSemicolon);
  Result := TGocciaBreakStatement.Create(SourceSpanAtPosition(Line, Column), TargetLabel);
end;

function TGocciaParser.ContinueStatement: TGocciaStatement;
var
  Line, Column: Integer;
  TargetLabel: string;
begin
  Line := Previous.StartLine;
  Column := Previous.Column;
  TargetLabel := '';

  // ES2026 §14.8 ContinueStatement : continue [no LineTerminator here] LabelIdentifier ;
  if FLabelStatementsEnabled and IsLabelIdentifierToken(AskedTokenType) and
     not HasLineTerminatorBeforePeek then
  begin
    TargetLabel := Advance.Lexeme;
    if FActiveLabels.IndexOf(TargetLabel) < 0 then
      raise TGocciaSyntaxError.Create('Undefined continue target',
        Previous.StartLine, Previous.Column, FFileName, FSourceLines,
        'Use the name of an enclosing iteration label');
    if FActiveIterationLabels.IndexOf(TargetLabel) < 0 then
      raise TGocciaSyntaxError.Create('Invalid continue target',
        Previous.StartLine, Previous.Column, FFileName, FSourceLines,
        'Use the name of an enclosing iteration label');
  end;

  ConsumeSemicolonOrASI('Expected ";" after continue statement',
    SSuggestAddSemicolon);
  Result := TGocciaContinueStatement.Create(SourceSpanAtPosition(Line, Column), TargetLabel);
end;

// Whether an operator or punctuator requires an expression operand immediately
// after it. Shared by TokenExpectsFollowingOperand, ForHeadHasOwnSemicolon and
// SkipTypeExpression.
function TGocciaParser.TokenRequiresFollowingOperand(
  const ATokenType: TGocciaTokenType): Boolean;
begin
  if ATokenType in ASSIGNMENT_OPERATOR_TOKENS then
    Exit(True);
  case ATokenType of
    gttQuestion, gttColon, gttComma,
    gttOr, gttAnd, gttNullishCoalescing,
    gttBitwiseOr, gttBitwiseXor, gttBitwiseAnd,
    gttEqual, gttNotEqual, gttLooseEqual, gttLooseNotEqual,
    gttGreater, gttGreaterEqual, gttLess, gttLessEqual,
    gttInstanceof, gttIn,
    gttLeftShift, gttRightShift, gttUnsignedRightShift,
    gttPlus, gttMinus, gttStar, gttSlash, gttPercent, gttPower,
    gttNot, gttBitwiseNot, gttTypeof, gttVoid, gttDelete,
    gttNew, gttArrow, gttSpread:
      Exit(True);
  end;
  Result := False;
end;

// Whether a token can come directly after a complete operand: one that goes on
// with the expression (a binary, assignment or conditional operator, a comma,
// an arrow, a postfix update, a member access, a call or a tagged template),
// or one that ends it (a closing bracket, a `;`, the end of the source). Any
// other token begins something new.
function TGocciaParser.TokenCanFollowOperand(
  const ATokenType: TGocciaTokenType): Boolean;
begin
  if ATokenType in ASSIGNMENT_OPERATOR_TOKENS then
    Exit(True);
  Result := ATokenType in [
    gttQuestion, gttColon, gttComma,
    gttOr, gttAnd, gttNullishCoalescing,
    gttBitwiseOr, gttBitwiseXor, gttBitwiseAnd,
    gttEqual, gttNotEqual, gttLooseEqual, gttLooseNotEqual,
    gttGreater, gttGreaterEqual, gttLess, gttLessEqual,
    gttInstanceof, gttIn,
    gttLeftShift, gttRightShift, gttUnsignedRightShift,
    gttPlus, gttMinus, gttStar, gttSlash, gttPercent, gttPower,
    gttArrow, gttIncrement, gttDecrement,
    gttDot, gttOptionalChaining, gttLeftParen, gttLeftBracket,
    gttTemplate, gttTemplateHead,
    gttRightParen, gttRightBracket, gttRightBrace, gttSemicolon, gttEOF];
end;

// Whether a '/' immediately following ACurrentType (after APreviousType) begins
// a regular expression literal rather than a division operator. A name after
// '.', '?.' or '#' is a property or private name (a complete operand), since
// the lexer emits a private name as gttHash followed by its name token;
// otherwise an operator or punctuator requiring an operand and the listed
// statement and clause starters expect a regular expression.
function TGocciaParser.TokenExpectsFollowingOperand(
  const APreviousType, ACurrentType: TGocciaTokenType): Boolean;
begin
  if APreviousType in [gttDot, gttOptionalChaining, gttHash] then
    Exit(False);
  if TokenRequiresFollowingOperand(ACurrentType) then
    Exit(True);
  Result := ACurrentType in [
    gttReturn, gttThrow, gttCase, gttSemicolon, gttElse, gttDo,
    gttExtends, gttBreak, gttContinue];
end;

procedure TGocciaParser.InitScanLexicalState(out AState: TScanLexicalState);
begin
  AState.NeedsOperand := True;
  AState.PreviousWasCompleteOperand := False;
  AState.ColonWasExpression := True;
  AState.PendingHead := sphNone;
  AState.StackBase := FScanBracketTop;
  AState.RecordsGroups := False;
end;

procedure TGocciaParser.EndScanLexicalState(const AState: TScanLexicalState);
begin
  FScanBracketTop := AState.StackBase;
  if FScanRecordableFrom > FScanBracketTop then
    FScanRecordableFrom := FScanBracketTop;
end;

procedure TGocciaParser.PushScanBracket(const AKind: TScanBracketKind;
  const AOpenIndex: Integer);
var
  NewCapacity: Integer;
begin
  if FScanBracketTop >= Length(FScanBracketStack) then
  begin
    NewCapacity := Length(FScanBracketStack) * 2;
    if NewCapacity < INITIAL_SCAN_BRACKET_CAPACITY then
      NewCapacity := INITIAL_SCAN_BRACKET_CAPACITY;
    SetLength(FScanBracketStack, NewCapacity);
  end;
  FScanBracketStack[FScanBracketTop].Kind := AKind;
  FScanBracketStack[FScanBracketTop].QuestionDepth := 0;
  FScanBracketStack[FScanBracketTop].ForHeadPhase := fhpStart;
  FScanBracketStack[FScanBracketTop].OpenIndex := AOpenIndex;
  Inc(FScanBracketTop);
end;

procedure TGocciaParser.AdvanceForHeadOnOperand(
  const AState: TScanLexicalState);
begin
  if (FScanBracketTop <= AState.StackBase) or
     (FScanBracketStack[FScanBracketTop - 1].Kind <> sbkForHeadParen) then
    Exit;
  case FScanBracketStack[FScanBracketTop - 1].ForHeadPhase of
    fhpStart, fhpDeclKeyword:
      FScanBracketStack[FScanBracketTop - 1].ForHeadPhase := fhpTarget;
    fhpTargetAssertionStart:
      FScanBracketStack[FScanBracketTop - 1].ForHeadPhase := fhpTargetAssertion;
  end;
end;

// Pops the group that the closing bracket of ACloseType at FCurrent ends. A
// scan that records groups (RecordsGroups) records it in the token list when
// it closes with its own kind of bracket and every bracket inside it paired
// up with no template literal with substitutions among them: any scan that
// passes those tokens again pairs them the same way, so it can step from the
// opening bracket to the closing one (SkipToRecordedGroupClose). A template
// substitution is passed by SkipTemplateLiteral, which counts only braces and
// enters a level of nesting for a template inside it, so a group holding one
// is not recorded. A closing bracket of another kind leaves every group still
// open unrecordable.
function TGocciaParser.PopScanBracket(const AState: TScanLexicalState;
  const AFallback: TScanBracketKind;
  const ACloseType: TGocciaTokenType): TScanBracketKind;
var
  OwnCloseType: TGocciaTokenType;
begin
  if FScanBracketTop <= AState.StackBase then
    Exit(AFallback);
  Dec(FScanBracketTop);
  Result := FScanBracketStack[FScanBracketTop].Kind;
  case Result of
    sbkExpressionParen, sbkStatementHeadParen, sbkForHeadParen:
      OwnCloseType := gttRightParen;
    sbkBracket:
      OwnCloseType := gttRightBracket;
  else
    OwnCloseType := gttRightBrace;
  end;
  if OwnCloseType <> ACloseType then
  begin
    FScanRecordableFrom := FScanBracketTop;
    Exit;
  end;
  if AState.RecordsGroups and (FScanBracketTop >= FScanRecordableFrom) and
     (FScanBracketStack[FScanBracketTop].OpenIndex >= 0) and
     (FCurrent < FTokens.Count) and
     (FTokens.At(FCurrent).TokenType = ACloseType) then
    FTokens.RecordGroup(FScanBracketStack[FScanBracketTop].OpenIndex, FCurrent);
  if FScanRecordableFrom > FScanBracketTop then
    FScanRecordableFrom := FScanBracketTop;
end;

// Whether the current '!' token is a postfix non-null assertion rather than a
// prefix logical '!'. Mirrors CallTail's restricted production (same line as a
// complete operand), which runs in every file.
function TGocciaParser.IsNonNullAssertionScanToken(
  const AState: TScanLexicalState): Boolean;
begin
  Result := AState.PreviousWasCompleteOperand and
    not HasLineTerminatorBeforePeek;
end;

// Whether a '{' token certainly opens an object literal (whose closing '}'
// completes an expression operand that a non-null '!' can follow) rather than
// a block, binding pattern, type literal, switch body, class body or function
// body. Uses a positive allowlist of preceding tokens: anything not listed
// (including '>', '>>', '>>>' and 'void' before generic or typed heads, and
// 'const', 'let', 'var' before binding patterns) is pushed as a block brace
// so a following '!' stays logical.
function TGocciaParser.IsObjectLiteralBrace(
  const AState: TScanLexicalState): Boolean;
begin
  if not AState.NeedsOperand then
    Exit(False);
  if Previous.TokenType in ASSIGNMENT_OPERATOR_TOKENS then
    Exit(True);
  case Previous.TokenType of
    gttLeftParen, gttLeftBracket, gttComma, gttQuestion, gttSpread,
    gttTemplateHead, gttTemplateMiddle,
    gttOr, gttAnd, gttNullishCoalescing,
    gttBitwiseOr, gttBitwiseXor, gttBitwiseAnd,
    gttEqual, gttNotEqual, gttLooseEqual, gttLooseNotEqual,
    gttLess, gttLessEqual, gttGreaterEqual, gttLeftShift,
    gttPlus, gttMinus, gttStar, gttSlash, gttPercent, gttPower,
    gttInstanceof, gttIn,
    gttNot, gttBitwiseNot, gttTypeof, gttDelete,
    gttCase:
      Exit(True);
    gttReturn, gttThrow:
      Exit(not HasLineTerminatorBeforePeek);
    gttColon:
      Exit(AState.ColonWasExpression);
  end;
  Result := False;
end;

procedure TGocciaParser.UpdateScanStateForNonBracketToken(
  var AState: TScanLexicalState;
  const APreviousType, ACurrentType: TGocciaTokenType);
var
  Token: TGocciaToken;
  InBlockBrace, InForHead, IsForOfOperator: Boolean;
  ForPhase: TScanForHeadPhase;
begin
  // A token right after '.', '?.' or '#' is a property or private name: it
  // completes an operand and never opens a statement head.
  if APreviousType in [gttDot, gttOptionalChaining, gttHash] then
  begin
    AState.PreviousWasCompleteOperand := True;
    AState.ColonWasExpression := False;
    AState.PendingHead := sphNone;
    Exit;
  end;

  InBlockBrace := (FScanBracketTop > AState.StackBase) and
    (FScanBracketStack[FScanBracketTop - 1].Kind = sbkBlockBrace);
  InForHead := (FScanBracketTop > AState.StackBase) and
    (FScanBracketStack[FScanBracketTop - 1].Kind = sbkForHeadParen);

  // Track '?' and ':' inside block braces so a ternary's ':' (`c ? 1 : {}`)
  // is told apart from a switch clause or label (`case 1: {}`). A ';' ends
  // any statement inside a block, so an unpaired '?' (such as an optional
  // class or interface member) cannot leak across statements.
  AState.ColonWasExpression := False;
  if ACurrentType = gttQuestion then
  begin
    if InBlockBrace then
      Inc(FScanBracketStack[FScanBracketTop - 1].QuestionDepth);
  end
  else if ACurrentType = gttColon then
  begin
    if not InBlockBrace then
      AState.ColonWasExpression := True
    else if FScanBracketStack[FScanBracketTop - 1].QuestionDepth > 0 then
    begin
      Dec(FScanBracketStack[FScanBracketTop - 1].QuestionDepth);
      AState.ColonWasExpression := True;
    end;
  end
  else if (ACurrentType = gttSemicolon) and InBlockBrace then
    FScanBracketStack[FScanBracketTop - 1].QuestionDepth := 0;

  // Statement-head keywords whose following '(' ends a statement head rather
  // than a call or grouped expression (`if (c) !/x/`, `while (c) !/x/`,
  // `with (o) !/x/`, `for (...) !/x/`, and `for await (...) !/x/`).
  Token := Peek;
  if ACurrentType = gttFor then
    AState.PendingHead := sphForHead
  else if ACurrentType in [gttIf, gttWhile, gttWith] then
    AState.PendingHead := sphStatementHead
  else if not ((AState.PendingHead = sphForHead) and
               (ACurrentType = gttIdentifier) and
               not Token.ContainsEscape and
               (Token.Lexeme = KEYWORD_AWAIT)) then
    AState.PendingHead := sphNone;

  // Advance the `for (...)` head phase at depth 0 and decide whether an
  // unescaped `of` is the `for...of` operator (after a binding, pattern,
  // target expression, type assertion or pattern filter) rather than a name.
  IsForOfOperator := False;
  if InForHead then
  begin
    ForPhase := FScanBracketStack[FScanBracketTop - 1].ForHeadPhase;
    case ForPhase of
      fhpStart:
        if ACurrentType in [gttConst, gttLet, gttVar, gttNew] then
          ForPhase := fhpDeclKeyword
        else if ACurrentType in [gttIdentifier, gttFrom, gttAs, gttStatic,
                 gttThis, gttSuper] then
          ForPhase := fhpTarget
        else
          ForPhase := fhpBody;
      fhpDeclKeyword:
        if ACurrentType in [gttIdentifier, gttLet, gttStatic, gttFrom,
            gttAs, gttThis] then
          ForPhase := fhpTarget
        else
          ForPhase := fhpBody;
      fhpTarget:
        if (ACurrentType = gttIdentifier) and not Token.ContainsEscape and
           (Token.Lexeme = KEYWORD_OF) then
        begin
          IsForOfOperator := True;
          ForPhase := fhpBody;
        end
        else if (ACurrentType = gttAs) or
                ((ACurrentType = gttIdentifier) and not Token.ContainsEscape and
                 ((Token.Lexeme = KEYWORD_SATISFIES) or
                  (Token.Lexeme = KEYWORD_IS))) then
          ForPhase := fhpTargetAssertionStart
        else if not (ACurrentType in [gttDot, gttOptionalChaining, gttHash,
                 gttIdentifier]) then
          ForPhase := fhpBody;
      fhpTargetAssertionStart:
        if ACurrentType in [gttSemicolon, gttIn] then
          ForPhase := fhpBody
        else if (ACurrentType <> gttTypeof) and
                not ((ACurrentType = gttIdentifier) and not Token.ContainsEscape and
                     (Token.Lexeme = KEYWORD_NOT)) then
          ForPhase := fhpTargetAssertion;
      fhpTargetAssertion:
        if ACurrentType in [gttSemicolon, gttIn] then
          ForPhase := fhpBody
        else if (ACurrentType = gttAs) or
                ((ACurrentType = gttIdentifier) and not Token.ContainsEscape and
                 ((Token.Lexeme = KEYWORD_SATISFIES) or
                  (Token.Lexeme = KEYWORD_OR) or
                  (Token.Lexeme = KEYWORD_AND) or
                  (Token.Lexeme = KEYWORD_NOT))) then
          ForPhase := fhpTargetAssertionStart
        else if (ACurrentType = gttIdentifier) and not Token.ContainsEscape and
                (Token.Lexeme = KEYWORD_OF) and
                not (APreviousType in ASSIGNMENT_OPERATOR_TOKENS) and
                not (APreviousType in [gttTypeof, gttLess, gttComma,
                     gttBitwiseOr, gttBitwiseAnd, gttColon, gttQuestion,
                     gttArrow, gttExtends]) then
        begin
          IsForOfOperator := True;
          ForPhase := fhpBody;
        end;
    end;
    FScanBracketStack[FScanBracketTop - 1].ForHeadPhase := ForPhase;
  end;

  // Whether ACurrentType completes an operand that a same-line non-null '!'
  // can follow.
  case ACurrentType of
    gttNumber, gttBigInt, gttString, gttRegex,
    gttTrue, gttFalse, gttNull, gttThis,
    gttLet, gttStatic, gttFrom, gttAs:
      AState.PreviousWasCompleteOperand := True;
    gttIncrement, gttDecrement:
      AState.PreviousWasCompleteOperand := AState.PreviousWasCompleteOperand and
        not HasLineTerminatorBeforePeek;
    gttIdentifier:
      begin
        if IsForOfOperator or
           (not Token.ContainsEscape and
            ((Token.Lexeme = KEYWORD_AWAIT) or
             (Token.Lexeme = KEYWORD_YIELD))) then
          AState.PreviousWasCompleteOperand := False
        else
          AState.PreviousWasCompleteOperand := True;
      end;
  else
    AState.PreviousWasCompleteOperand := False;
  end;
end;

procedure TGocciaParser.AdvanceScanLexicalState(var AState: TScanLexicalState;
  const ACurrentType: TGocciaTokenType);
var
  PreviousType: TGocciaTokenType;
  OpenIndex: Integer;
begin
  if AState.RecordsGroups then
    OpenIndex := FCurrent
  else
    OpenIndex := -1;
  case ACurrentType of
    gttLeftParen:
      begin
        AdvanceForHeadOnOperand(AState);
        case AState.PendingHead of
          sphStatementHead:
            PushScanBracket(sbkStatementHeadParen, OpenIndex);
          sphForHead:
            PushScanBracket(sbkForHeadParen, OpenIndex);
        else
          PushScanBracket(sbkExpressionParen, OpenIndex);
        end;
        AState.NeedsOperand := True;
        AState.PreviousWasCompleteOperand := False;
        AState.ColonWasExpression := False;
        AState.PendingHead := sphNone;
      end;
    gttRightParen:
      begin
        AState.NeedsOperand := False;
        AState.PreviousWasCompleteOperand :=
          PopScanBracket(AState, sbkStatementHeadParen,
            gttRightParen) = sbkExpressionParen;
        AState.ColonWasExpression := False;
        AState.PendingHead := sphNone;
      end;
    gttLeftBracket:
      begin
        AdvanceForHeadOnOperand(AState);
        PushScanBracket(sbkBracket, OpenIndex);
        AState.NeedsOperand := True;
        AState.PreviousWasCompleteOperand := False;
        AState.ColonWasExpression := False;
        AState.PendingHead := sphNone;
      end;
    gttRightBracket:
      begin
        AState.NeedsOperand := False;
        AState.PreviousWasCompleteOperand :=
          PopScanBracket(AState, sbkBlockBrace,
            gttRightBracket) = sbkBracket;
        AState.ColonWasExpression := False;
        AState.PendingHead := sphNone;
      end;
    gttLeftBrace:
      begin
        AdvanceForHeadOnOperand(AState);
        if IsObjectLiteralBrace(AState) then
          PushScanBracket(sbkObjectBrace, OpenIndex)
        else
          PushScanBracket(sbkBlockBrace, OpenIndex);
        AState.NeedsOperand := True;
        AState.PreviousWasCompleteOperand := False;
        AState.ColonWasExpression := False;
        AState.PendingHead := sphNone;
      end;
    gttRightBrace:
      begin
        AState.NeedsOperand := False;
        AState.PreviousWasCompleteOperand :=
          PopScanBracket(AState, sbkBlockBrace,
            gttRightBrace) = sbkObjectBrace;
        AState.ColonWasExpression := False;
        AState.PendingHead := sphNone;
      end;
  else
    if ACurrentType = gttNot then
    begin
      if IsNonNullAssertionScanToken(AState) then
      begin
        AState.NeedsOperand := False;
        AState.PreviousWasCompleteOperand := True;
      end
      else
      begin
        if (FScanBracketTop > AState.StackBase) and
           (FScanBracketStack[FScanBracketTop - 1].Kind = sbkForHeadParen) and
           (FScanBracketStack[FScanBracketTop - 1].ForHeadPhase in
            [fhpStart, fhpDeclKeyword, fhpTarget]) then
          FScanBracketStack[FScanBracketTop - 1].ForHeadPhase := fhpBody;
        AState.NeedsOperand := True;
        AState.PreviousWasCompleteOperand := False;
      end;
      AState.ColonWasExpression := False;
      AState.PendingHead := sphNone;
    end
    else
    begin
      PreviousType := Previous.TokenType;
      AState.NeedsOperand := TokenExpectsFollowingOperand(PreviousType,
        ACurrentType);
      UpdateScanStateForNonBracketToken(AState, PreviousType, ACurrentType);
    end;
  end;
end;

procedure TGocciaParser.FinishScanTemplate(var AState: TScanLexicalState);
begin
  AdvanceForHeadOnOperand(AState);
  AState.NeedsOperand := False;
  AState.PreviousWasCompleteOperand := True;
  AState.ColonWasExpression := False;
  AState.PendingHead := sphNone;
end;

procedure TGocciaParser.SkipDestructuringPattern;
var
  BracketCount, BraceCount: Integer;
  CurrentType: TGocciaTokenType;
  ScanState: TScanLexicalState;

  function NextGoal: TGocciaLexicalGoal;
  begin
    if ScanState.NeedsOperand then
      Exit(glgInputElementRegExp);
    Result := glgInputElementDiv;
  end;

begin
  BracketCount := 0;
  BraceCount := 0;
  InitScanLexicalState(ScanState);
  ScanState.RecordsGroups := True;

  // The opening bracket/brace was already consumed by the caller, count it
  if Previous.TokenType = gttLeftBracket then
    BracketCount := 1
  else if Previous.TokenType = gttLeftBrace then
    BraceCount := 1;
  // An enclosing arrow probe that skipped this pattern as part of a default
  // recorded where it closes.
  SkipToRecordedGroupClose;

  try
    // Skip tokens until we've closed all brackets/braces.  Check balance before
    // peeking so speculative arrow-parameter lookahead does not scan the next
    // expression-continuation token with the wrong lexical goal.
    while (BracketCount > 0) or (BraceCount > 0) do
    begin
      CurrentType := PeekWithLexicalGoal(NextGoal).TokenType;
      if CurrentType = gttEOF then
        Break;
      CountArrowProbeToken;

      // Skip a template literal whole: its '${ ... }' substitution closer is a
      // gttRightBrace under this goal and would otherwise be miscounted as a
      // destructuring brace (see SkipTemplateLiteral).
      if CurrentType in [gttTemplateHead, gttTemplate] then
      begin
        SkipTemplateLiteral;
        FinishScanTemplate(ScanState);
        Continue;
      end;

      case CurrentType of
        gttLeftBracket:
          Inc(BracketCount);
        gttRightBracket:
          Dec(BracketCount);
        gttLeftBrace:
          Inc(BraceCount);
        gttRightBrace:
          Dec(BraceCount);
      end;
      AdvanceScanLexicalState(ScanState, CurrentType);
      Advance;
      // The loop runs while one of its counts is above zero, and that count
      // stays at least what it was all through a group whose brackets pair
      // up inside it, so the loop cannot end in the group.
      if CurrentType in [gttLeftParen, gttLeftBracket, gttLeftBrace] then
        SkipToRecordedGroupClose;
    end;
  finally
    EndScanLexicalState(ScanState);
  end;
end;

// Skips a parameter's default for the arrow probe, stopping at the ',' or the
// closing bracket after it. False when the scan cannot read the default.
function TGocciaParser.SkipArrowDefaultExpression: Boolean;
begin
  Result := SkipTypeExpression(FCurrent, -1, [gttComma, gttRightParen], True,
    tecmSkip, False, True);
end;

initialization
  {$I Goccia.Parser.ThreadState.inc}

end.
