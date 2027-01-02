unit Goccia.Parser.TypeGrammar;

{$I Goccia.inc}

// Reads a run of tokens the parser has collected as a type by the type grammar
// of TypeScript's own parser, and says where the run stops being a type
// (ADR 0344).
//
// It reads the runs of a declaration that is erased whole too (ADR 0356): a
// type alias's type, a type parameter or type argument list, an interface's
// body, and what an ambient variable, function or class declares, each from
// the context that says what may start it. Nothing in an ambient declaration
// runs, so its initializer is a literal or an enum member, an ambient class's
// members have no bodies, decorators or static blocks, a parameter's default is
// refused and a computed property name is a literal or a name and its
// members, as TypeScript's checker requires (TS1039, TS1183, TS2371, TS1169).
//
// The collectors take every token up to a stop token, so a run can hold what
// no type holds: an expression inside a type's brackets, `(n = 5)` or
// `Array<typeof n++>`, an operator between two types, `Foo + Bar`, a statement
// in the braces after `=>`, or the code after a type that has no semicolon.
// All of it would be erased with the type and never run. This reads the run as
// one type, in the shape TypeScript 5.9.3's parser reads it (parseType and the
// functions it calls, `src/compiler/parser.ts`), and fails at the first token
// that is not part of it.
//
// It follows that parser's grammar, its lookaheads included (where a `(` opens
// a function type, a `{` a mapped type, a `[` an index signature), and its
// line break rules: no postfix `[`, `!`, type argument list or conditional
// `extends` after a line break, and a line break ends an object type's member.
// It is stricter in seven places, each one where TypeScript's parser takes
// text that holds code, JSDoc syntax or nothing at all. In the first six its
// checker then reports the text, unless a `// @ts-nocheck` or `// @ts-ignore`
// comment silences it:
//
// - a type parameter's constraint that starts with `class`, `delete`, `in`,
// `instanceof` or `super`, `<T extends super.a>`, which the parser reads as an
// expression (TS1110);
// - a property's initializer in an object type, `{ a: T = 1 }`: code that
// would be erased (TS1247);
// - an accessor's body in an object type, `{ get a(): T { ... } }` (TS1183);
// - a decorator on a parameter of a function type after the first (TS1206);
// TypeScript's parser refuses one on the first;
// - JSDoc types: `*`, `?`, a prefix `!`, a postfix `?` outside a tuple's
// element, `function(...)` and `Foo.<T>` (TS8020, TS17019, TS17020). A
// postfix `!` stays, as the parser took it before this reader;
// - an empty type argument or type parameter list, `Foo<>` (TS1099, TS1098);
// - an import type's attribute value other than a string, which TypeScript's
// parser reads as an expression, `import("m", { with: { a: n++ } })`.
//
// It is more lenient in two, neither of which erases code: a function or
// constructor type as a member of a union or an intersection without
// parentheses (TS1385, TS1386), and a type predicate `x is T` at the top of
// any annotation rather than only a return type's.
//
// A computed property name and a parameter's default, `(x = a / b) => T`, hold
// an expression in TypeScript too. No other check reads it: this reads it as
// TypeScript's parser does (ReadExpressionInType), so an unfinished one,
// `{ [a.]: T }` or `(x = a +) => T`, is refused, with the types inside it, at
// every depth. A body of a function or a class in it holds statements and is
// stepped over. A ';' in it outside such a body and outside an object type is
// refused, as TypeScript's parser refuses it: it would end one statement and
// erase the next, `(x = 1; n++) => void`.
//
// The tokens are already lexed and the reader lexes nothing. It reads a '>>'
// or '>>>' that closes type argument lists as that many '>', and a '<<' where a
// list opens as two '<'. It recurses once for each level a type nests; past
// READER_NESTING_DEPTH levels, or when the native stack runs low, it stops and
// reports no more than a bracket that does not pair (HasUnpairedBracket), so
// code in a type nested deeper than that is erased unread. Types nest deeper
// than expressions may (test-cli-parser.ts parses predicates 20,000 levels
// deep), so this is no SyntaxError. The deepest nesting in real code is far
// below that limit (Goccia.NestingLimit).

interface

uses
  Goccia.HashMap,
  Goccia.Token;

type
  // Whether each computed key that a run of TypeKeyExpressionAccepts read
  // whole holds one whole expression, by the source offset of its '['. A
  // key's expression reads alike wherever it stands, so the parser keeps the
  // answers across runs, and no key is read twice.
  TGocciaKeyVerdicts = THashMap<Integer, Boolean>;

  // Whether a key is an expression, or nests too deep to be read even on its own.
  TGocciaKeyReading = (krHolds, krFails, krTooDeep);

  // The same for a key in a type that a look reads, whose '/' can read otherwise
  // than in code: the verdict is for the tokens before EndIndex as they were at
  // Stamp (TGocciaTokenList.KeptSince).
  TGocciaLookKeyVerdict = record
    Reading: TGocciaKeyReading;
    EndIndex: Integer;
    Stamp: Integer;
  end;
  TGocciaLookKeyVerdicts = THashMap<Integer, TGocciaLookKeyVerdict>;

  // Where the run stands, which decides what may start it.
  TGocciaTypeGrammarContext = (
    // `: T`, an annotation, where a return type's predicate `x is T` may stand
    tgcAnnotation,
    // `T`, as after `as` or `satisfies`
    tgcType,
    // A name and its type arguments in an `implements` clause, where the
    // arguments may follow a line break (parseExpressionWithTypeArguments)
    tgcHeritage,
    // A type parameter list from its '<', `<const T extends U = V>`: a
    // class's, a function's or a generic arrow's (parseTypeParameters)
    tgcTypeParameters,
    // An interface's or a type alias's type parameter list, which may be
    // empty, `interface I<> {}`: TypeScript's checker refuses an empty list
    // (TS1098) only on a class, a function or a signature
    tgcDeclarationTypeParameters,
    // A type argument list from its '<', `<A, B>`: after the expression of a
    // class's `extends` or a name in an interface's `extends` list
    tgcTypeArguments,
    // An interface's body from its '{' (parseObjectTypeMembers)
    tgcInterfaceBody,
    // An index signature in a class body without its type, from its first
    // modifier or its '[' up to and past its ']': `static [key: string]`
    // (parseIndexSignatureDeclaration). Its type is read as an annotation.
    tgcClassIndexSignature,
    // An ambient class's body from its '{': the members of parseClassElement,
    // none of them with a body (ADR 0356)
    tgcAmbientClassBody,
    // What follows `declare let`, `declare const` or `declare var`: its
    // declarations, `x: T = 1, { a }: U` (parseVariableDeclarationList in an
    // ambient context)
    tgcAmbientVariables,
    // What follows an ambient function's name: its type parameters,
    // parameters and return type, from the '<' or the '(', with no body
    tgcAmbientFunction
  );

  // A parameter's or a binding element's default that the reader has read:
  // from its '=' up to, not including, the token after it.
  TGocciaTypeExpressionSpan = record
    StartIndex: Integer;
    EndIndex: Integer;
  end;
  TGocciaTypeExpressionSpans = array of TGocciaTypeExpressionSpan;

  // What the reader found where it read one piece of an expression, a group
  // or a default, whole (TTypeGrammarReader.ReadOnce): where the piece ends,
  // or the failure it ends in, to be raised again.
  TGocciaTypeGrammarFinding = record
    // Which piece, and in which await and yield contexts it was read.
    What: Byte;
    Failed: Boolean;
    EndOwedAssign: Boolean;
    EndIndex: Integer;
    EndOwedGreater: Integer;
    EndOwedLess: Integer;
    // The '#' of the first private name in a type argument list, or -1.
    PrivateNameAt: Integer;
    // The finding made before it from the same token, or 0; one more than an
    // index in Findings.
    Earlier: Integer;
    FaultIndex: Integer;
    FaultText: string;
    FaultSuggestion: string;
  end;

  // Storage a run of the reader reuses from the run before it, so that a run
  // allocates nothing: the parser keeps one.
  TGocciaTypeGrammarScratch = record
    GroupEnds: array of Integer;
    Stack: array of Integer;
    // What a look ahead in an expression has found at each token of the run,
    // from FStart (FOUND_*), so no token is looked ahead from twice.
    Found: array of Byte;
    // The '<' of each type argument list being read inside an expression,
    // innermost last (ReadTypeArguments).
    ArgumentStarts: array of Integer;
    // The verdicts a run of TypeKeyExpressionAccepts reads and adds to, owned
    // by the parser; nil for every other run. A look's run has its own.
    Verdicts: TGocciaKeyVerdicts;
    LookVerdicts: TGocciaLookKeyVerdicts;
    // By the index from FStart of the token a piece of an expression starts
    // at, one more than the index in Findings of the last finding made there;
    // 0 for none.
    FindingAt: array of Integer;
    Findings: array of TGocciaTypeGrammarFinding;
    // The defaults the last run read that stand in no other expression, in
    // order of their '=': where each ends is this reader's to say, and the
    // parser's token-level check steps over them.
    Defaults: TGocciaTypeExpressionSpans;
    DefaultCount: Integer;
  end;

  TGocciaTypeGrammarError = record
    // The token the run stops being a type at; AEndIndex when the run ends
    // before its type does.
    TokenIndex: Integer;
    Message: string;
    Suggestion: string;
  end;

  // How TypeScript reads a word that the lexer gives an identifier token,
  // where a type starts. TypeScript's scanner reads a keyword written with an
  // escape as the keyword itself, and its parser refuses a keyword written so
  // wherever it takes it as one (TS1260). The type grammar and the parser's
  // scan of an expression's type arguments (SkipTypeArgumentList) read a
  // type's first word by this one table, so that they take the same lists.
  TGocciaTypeStartWord = (
    // A name, or a keyword written with an escape that TypeScript reads as a
    // name there: a type reference
    tswName,
    // A predefined type written with an escape, `\u0061ny`: refused, but
    // before a '.', where it is a qualified name's first part
    // (parseKeywordAndNoDot)
    tswEscapedPredefinedType,
    // A reserved word that starts a type (`this`, `void`, `typeof`,
    // `import`, `null`, `true`, `false`) or a type operator (`keyof`,
    // `unique`, `readonly`, `infer`), written with an escape: refused
    tswEscapedTypeKeyword,
    // `new` written with an escape: refused where a constructor type may
    // start, a type's start or a union's or an intersection's member, and a
    // name in a type operator's operand, where TypeScript looks for no
    // constructor type
    tswEscapedNew,
    // `function` written with an escape: a bare name, as `function` written
    // plainly is, which takes no '.' and no type arguments
    // (parseJSDocFunctionType)
    tswEscapedFunction,
    // `debugger`, however written, or another reserved word written with an
    // escape: no type starts at it (isStartOfType), so neither a tuple's
    // element nor a type argument is one, where an annotation reads it as a
    // name
    tswNoTypeStart
  );

// How a type that starts at AToken reads its first word.
function ClassifyTypeStartWord(const AToken: TGocciaToken): TGocciaTypeStartWord;

// Whether a word may start a tuple's element or a type argument
// (isStartOfType): a name, or a reserved word that starts a type. A token
// that is no word is left to the reader and answers True.
function WordStartsType(const AToken: TGocciaToken): Boolean;

// Whether a type parameter's constraint that starts at AToken is read by
// TypeScript as an expression, which it then refuses as a type
// (parseTypeParameter): `class`, `delete`, `in`, `instanceof` and `super`,
// however written, start an expression and no type.
function StartsExpressionConstraint(const AToken: TGocciaToken): Boolean;

// Whether a token is a modifier word, as TypeScript's isModifierKind reads
// it, however written: `const`, `default`, `export`, `in` and `static`, and
// the contextual words such as `readonly`, `public` and `out`.
function IsTypeModifierToken(const AToken: TGocciaToken): Boolean;

// The token type a modifier word has to TypeScript's scanner: that of the
// keyword for `const`, `default`, `export`, `in` and `static` written with an
// escape, which lex as identifiers here; else the token's own.
function TypeModifierKind(const AToken: TGocciaToken): TGocciaTokenType;

// nextTokenCanFollowModifier: whether ANext, the token after a modifier word
// of type AModifier (TypeModifierKind), lets that word act as a modifier.
// ABreakBefore says a line break comes between them; APermitConst, as in a
// type parameter list, takes `const` on the terms every other modifier is.
// AAfterNext and AThird, the two tokens after ANext or nil, are read after
// `export` and `default` only: `export default`, `export type` and
// `default abstract class` are read as TypeScript reads them.
function TokenCanFollowModifier(const AModifier: TGocciaTokenType;
  const ANext: TGocciaToken; const ABreakBefore, APermitConst: Boolean;
  const AAfterNext: TGocciaToken = nil;
  const AThird: TGocciaToken = nil): Boolean;

// Whether ATokens[AStartIndex] up to, not including, ATokens[AEndIndex] read
// as one type. AScratch.Defaults then holds where the defaults in the run end;
// after a run that is no type, those before the token it stops at.
function TypeGrammarAccepts(const ATokens: TGocciaTokenList;
  const AContext: TGocciaTypeGrammarContext;
  const AStartIndex, AEndIndex: Integer;
  var AScratch: TGocciaTypeGrammarScratch): Boolean;

// TypeGrammarAccepts, and when the run is not a type, AError says where and
// why.
function ReadTypeGrammar(const ATokens: TGocciaTokenList;
  const AContext: TGocciaTypeGrammarContext;
  const AStartIndex, AEndIndex: Integer;
  var AScratch: TGocciaTypeGrammarScratch;
  out AError: TGocciaTypeGrammarError): Boolean;

// Whether ATokens[AStartIndex] up to, not including, ATokens[AEndIndex] read
// as the expression a computed property name holds, as TypeScript's parser
// reads it (parseExpression): the scan of an expression's type arguments
// (SkipTypeArgumentList) asks it of a computed key, which the list's own
// steps read as no more than an expression's extent. ATooDeep says that the
// key nests too deeply to be read, which is no answer to the question, and
// AStackIsLow that the native stack that is left was the limit.
function TypeKeyExpressionAccepts(const ATokens: TGocciaTokenList;
  const AStartIndex, AEndIndex: Integer;
  var AScratch: TGocciaTypeGrammarScratch;
  out ATooDeep, AStackIsLow: Boolean): Boolean;

// The first ';' from ATokens[AFrom] up to, not including, ATokens[ATo] that
// would end a statement, in a default or a computed property name, which hold
// one expression; -1 when there is none. ADepth is how many brackets of the
// expression are open around it.
function FindStatementEnd(const ATokens: TGocciaTokenList;
  const AFrom, ATo: Integer; out ADepth: Integer): Integer;

implementation

uses
  Math,
  SysUtils,

  Goccia.Error.Messages,
  Goccia.Error.Suggestions,
  Goccia.Keywords.Contextual,
  Goccia.Keywords.Reserved,
  Goccia.NestingLimit,
  Goccia.SourceSpan;

const
  // Tokens whose first character closes a type argument list. A '>=',
  // '>>=' or '>>>=' leaves its '=' behind (FOwedAssign), which starts a
  // default, `(a: A<B>=c)`, or, with a '>' after it, an arrow's '=>',
  // `(a): A<B>=>c`. A declaration erased whole and an expression in a type
  // are read with them unsplit.
  CLOSING_ANGLE_TOKENS = [gttGreater, gttRightShift, gttUnsignedRightShift,
    gttGreaterEqual, gttRightShiftAssign, gttUnsignedRightShiftAssign];

  // Tokens that read as a name in a type: an identifier, and every reserved
  // word, since TypeScript reads a type reference's name with
  // parseIdentifierName.
  WORD_TOKENS = [gttTrue, gttFalse, gttNull, gttIdentifier,
    gttConst..gttFunction, gttTypeof, gttVoid, gttInstanceof, gttIn,
    gttDelete];

  // What a look ahead from a token in an expression has found there
  // (TGocciaTypeGrammarScratch.Found).
  FOUND_NO_TYPE_ARGUMENTS = 1;
  FOUND_NO_ARROW = 2;

  // How many levels the reader's own recursion may nest. A level of source
  // that the parser counts once, such as a computed key, takes up to four of
  // the reader's, so it stops at more of them than the parser does and the
  // parser's limit is the one a source meets. The native stack is checked
  // apart from this count, but for a host whose stack the program cannot see.
  {$IFDEF GOCCIA_HIDDEN_CALL_STACK}
  READER_NESTING_DEPTH = MAX_NESTING_DEPTH * 2;
  {$ELSE}
  READER_NESTING_DEPTH = MAX_NESTING_DEPTH * 8;
  {$ENDIF}

  // The runs of an ambient declaration, which runs nothing.
  AMBIENT_CONTEXTS = [tgcAmbientClassBody, tgcAmbientFunction,
    tgcAmbientVariables];

  // What ArrowState answers.
  ARROW_NO = 0;
  ARROW_YES = 1;
  ARROW_MAYBE = 2;

  EXPRESSION_ASSIGNMENT_TOKENS = [gttAssign, gttPlusAssign, gttMinusAssign,
    gttStarAssign, gttSlashAssign, gttPercentAssign, gttPowerAssign,
    gttNullishCoalescingAssign, gttLogicalAndAssign, gttLogicalOrAssign,
    gttBitwiseAndAssign, gttBitwiseOrAssign, gttBitwiseXorAssign,
    gttLeftShiftAssign, gttRightShiftAssign, gttUnsignedRightShiftAssign];

  // The binary operators but `as` and `satisfies`, which take a type.
  EXPRESSION_BINARY_TOKENS = [gttPlus, gttMinus, gttStar, gttSlash,
    gttPercent, gttPower, gttEqual, gttNotEqual, gttLooseEqual,
    gttLooseNotEqual, gttLess, gttGreater, gttLessEqual, gttGreaterEqual,
    gttAnd, gttOr, gttNullishCoalescing, gttInstanceof, gttIn,
    gttBitwiseAnd, gttBitwiseOr, gttBitwiseXor, gttLeftShift, gttRightShift,
    gttUnsignedRightShift];

  // Tokens that read as a binding identifier: what TypeScript's isIdentifier
  // takes, every word that is not a reserved word. Contextual keywords lex as
  // gttIdentifier.
  BINDING_TOKENS = [gttIdentifier, gttAs, gttFrom, gttStatic, gttLet];

  // Tokens that end a type that a single name or literal makes, `T,` or
  // `T>`: the closers and separators of the constructs around a type, and
  // the run's end.
  TYPE_CLOSING_TOKENS = [gttEOF, gttComma, gttRightParen, gttRightBracket,
    gttRightBrace, gttGreater, gttRightShift, gttUnsignedRightShift,
    gttSemicolon, gttAssign];

  // Tokens before which a type was expected and none came: the run's end, or
  // a closer or separator of the construct around it.
  MISSING_TYPE_TOKENS = [gttEOF, gttComma, gttRightParen, gttRightBracket,
    gttRightBrace, gttGreater, gttRightShift, gttUnsignedRightShift,
    gttSemicolon, gttColon, gttAssign, gttArrow, gttTemplateMiddle,
    gttTemplateTail];

type
  // A fault: the run is not a type at the token in TokenIndex.
  ETypeGrammarFault = class(Exception)
  public
    TokenIndex: Integer;
    Text: string;
    Suggestion: string;
  end;

  // Too deep to read further: of the run, only its brackets are still checked
  // (HasUnpairedBracket).
  ETypeGrammarTooDeep = class(Exception);

  TTypeGrammarMark = record
    Position: Integer;
    OwedGreater: Integer;
    OwedLess: Integer;
    OwedAssign: Boolean;
    DefaultCount: Integer;
  end;

  // What a look ahead in an expression that fails leaves behind
  // (TryReadArrow, TryReadExpressionTypeArguments).
  TTypeGrammarState = record
    Mark: TTypeGrammarMark;
    Depth: Integer;
    ExpressionDepth: Integer;
    ArgumentStartCount: Integer;
    BareInferEnd: Integer;
    DisallowConditional: Boolean;
    ArgumentsAfterBreak: Boolean;
    AmbientBindings: Boolean;
    AwaitContext: Boolean;
    YieldContext: Boolean;
    InDecorator: Boolean;
    PrivateNameAt: Integer;
    TakesPrivateName: Boolean;
  end;

  // A piece of an expression that ReadOnce reads.
  TTypeGrammarPiece = (
    // A whole expression with no bracket around it: the run of
    // TypeKeyExpressionAccepts
    tgpExpression,
    // An expression and the brackets around it: a computed property name in
    // a type, an object literal or a pattern, or an element access
    tgpBracketed,
    // A parameter's or a binding element's default, from its '='
    tgpDefault,
    tgpParenthesized,
    tgpArrayLiteral,
    tgpObjectLiteral,
    tgpTemplate,
    tgpArguments,
    // An arrow function's body, from the '=>' before it; the second in a
    // conditional's true branch (ReadAssignment's AAllowReturnType is False)
    tgpArrowBody,
    tgpArrowBodyInBranch,
    // A type argument list in an expression
    tgpTypeArguments
  );

  PGocciaTypeGrammarScratch = ^TGocciaTypeGrammarScratch;

  // A record with no managed field, so a run's reader takes no allocation,
  // initialization or finalization of its own.
  TTypeGrammarReader = record
  private
    FTokens: TGocciaTokenList;
    FStart: Integer;
    FEnd: Integer;
    FPosition: Integer;
    // The type of the current token, as TypeAt returns it, set by Sync
    // whenever the position or an owed '>' or '<' changes.
    FCurrentType: TGocciaTokenType;
    // The '>' a '>>' or '>>>' still stands for after the first one closed a
    // list, and the '<' a '<<' still stands for after the first one opened
    // one.
    FOwedGreater: Integer;
    FOwedLess: Integer;
    // The '=' a '>=', '>>=' or '>>>=' still stands for once its '>'s closed
    // their lists: a type parameter's default, `<T extends Array<number>=
    // number[]>`, as TypeScript's scanner, which scans a '>' alone in a
    // type, reads it. The collectors split these tokens before an
    // annotation is read; a declaration erased whole is read unsplit.
    FOwedAssign: Boolean;
    // TypeScript's DisallowConditionalTypes context: set while the type after
    // a conditional type's `extends` is read, where a further `extends` does
    // not start one.
    FDisallowConditional: Boolean;
    // A type argument list may start after a line break, as in a heritage
    // clause's `implements A` / `<T>`.
    FArgumentsAfterBreak: Boolean;
    // Set while an ambient variable's binding pattern is read, where a
    // default is a value read as an ambient initializer's is.
    FAmbientBindings: Boolean;
    FDepth: Integer;
    // Its GroupEnds holds the index just past the group each opening
    // bracket opens, from FStart, 0 when nothing closes it and -1 when it is
    // in a group that was stepped over (PairedEnd); computed the first time a
    // group is stepped over, so each step is one look up.
    FScratch: PGocciaTypeGrammarScratch;
    FGroupEndsKnown: Boolean;
    // The first closer in the run that closes nothing or a bracket of another
    // kind, or -1; computed with the group ends.
    FMismatchedCloser: Integer;
    // The last bracket in the run that nothing closes, or -1, likewise.
    FUnclosedOpener: Integer;
    // The run is an ambient declaration's (ADR 0356), which runs nothing: a
    // parameter in it takes no default, and ReadComputedName limits its
    // computed property names. Any expression may stand in another run's.
    FAmbient: Boolean;
    // The run's top took `x is` as a type predicate's start.
    FTookPredicate: Boolean;
    // The token index after the last `infer V` read with no constraint.
    FBareInferEnd: Integer;
    // The run of modifier words whose members RefuseNoTypeMemberStart has
    // found start, from the first word to the token after the run.
    FMemberRunFrom, FMemberRunEnd: Integer;
    // How many expressions, a computed property name's or a default's, are
    // being read around the current token.
    FExpressionDepth: Integer;
    // Whether `await` and `yield` start an expression whatever follows them,
    // as in an async function's or a generator's parameters and an async
    // arrow function's body (TypeScript's await and yield contexts). A type
    // clears both (TypeExcludesFlags), so each computed key and default in one
    // starts outside them (ReadType).
    FAwaitContext: Boolean;
    FYieldContext: Boolean;
    // Where a run went past READER_NESTING_DEPTH: the '[' of the innermost
    // computed name around that place, or -1, which it also is when the native
    // stack ran low; and whether that place is a name kept as too deep on its
    // own, with which the names around it are too.
    FDeepKey: Integer;
    FHoldsDeepKey: Boolean;
    // Whether what is read is a decorator's own expression, in which a '['
    // after an operand is no element access but a member's computed name
    // (TypeScript's decorator context). An expression in brackets, a call's
    // arguments, a conditional's true branch and a function clear it; the
    // elements of a literal and a type do not.
    FInDecorator: Boolean;
    // Set while TryReadExpressionTypeArguments reads a list: a private name in
    // an entity name there, `typeof a.#b`, is stepped over, and the first
    // one's '#' is kept, or -1. TypeScript reads one so too: it refuses the
    // name (TS1003) and still takes the list.
    FTakesPrivateName: Boolean;
    FPrivateNameAt: Integer;
    // How many of FScratch^.Findings this run has made.
    FFindingCount: Integer;
    // FScratch^.Found has been cleared for this run.
    FFoundCleared: Boolean;
    // How many of FScratch^.ArgumentStarts are in use.
    FArgumentStartCount: Integer;

    function TypeAt: TGocciaTokenType; inline;
    function TypeAfter: TGocciaTokenType; inline;
    function CurrentIndex: Integer; inline;
    function AtEnd: Boolean; inline;
    function IsWord(const AText: string): Boolean; inline;
    function IsModifierWord: Boolean;
    function BreakBefore: Boolean;
    procedure Sync; inline;
    function Mark: TTypeGrammarMark; inline;
    procedure Reset(const AMark: TTypeGrammarMark); inline;
    procedure Next; inline;
    procedure NextKeyword;
    procedure FailEscapedKeyword;
    procedure Enter; inline;
    procedure Leave; inline;
    procedure ComputeGroupEnds(const AStepsOverGroups: Boolean = True);
    function PairedEnd(const AIndex: Integer): Integer;
    procedure SkipGroup;
    procedure SkipBody;
    function HasUnpairedBracket(out AError: TGocciaTypeGrammarError): Boolean;

    function Describe(const AIndex: Integer): string;
    function DescribeUnexpected(const AIndex: Integer): string;
    procedure Fail(const AMessage, ASuggestion: string);
    procedure FailNotType(const ASuggestion: string = '');
    procedure FailAfterType;
    procedure FailExpected(const AWhat, AWhere: string);
    procedure Expect(const ATokenType: TGocciaTokenType;
      const AWhat, AWhere: string);
    procedure ExpectLess;
    procedure ExpectGreater(const AWhere: string);

    function StartsFunctionOrConstructorType: Boolean;
    function IsUnambiguouslyStartOfFunctionType: Boolean;
    function IsUnambiguouslyStartOfFunctionTypeAhead: Boolean;
    function SkipParameterStart: Boolean;
    function TryReadBindingPattern: Boolean;
    function NextCanFollowModifier(const APermitConst: Boolean = False):
      Boolean;
    function NextCanFollowModifierAhead(const APermitConst: Boolean):
      Boolean;
    function StartsMappedType: Boolean;
    function StartsMappedTypeAhead: Boolean;
    function IsUnambiguouslyIndexSignature: Boolean;
    function IsUnambiguouslyIndexSignatureAhead: Boolean;
    function IsTupleElementName: Boolean;
    function IsTupleElementNameAhead: Boolean;
    function IsStartOfType: Boolean;
    procedure ExpectStartOfType;
    procedure RefuseExpressionConstraint;
    function IsLiteralPropertyName(const ATokenType: TGocciaTokenType): Boolean;
    procedure SkipModifiers(const ARefuseEscaped: Boolean = True;
      const APermitConst: Boolean = False);
    procedure RefuseNoTypeMemberStart;
    function StartsParenthesizedOrFunctionType: Boolean;
    procedure RefuseReservedName;
    procedure NextName;
    function IsEscapedWord(const AWord: string): Boolean;
    function IsEscapedTypeStartWord: Boolean;
    procedure RefuseNonExpressionStart;
    procedure RefuseIncompleteComputedName;

    procedure ReadType;
    procedure ReadTypeOrTypePredicate(const AAtTop: Boolean = False);
    procedure ReadFunctionOrConstructorType;
    procedure ReadUnion;
    procedure ReadIntersection;
    procedure ReadTypeOperator;
    procedure ReadInferType;
    procedure ReadPostfixType;
    procedure ReadNonArrayType;
    procedure ReadTypeReference;
    procedure ReadEntityNameTail;
    procedure ReadTypeArguments;
    procedure ReadTypeQuery;
    procedure ReadImportType;
    procedure ReadTemplateType;
    procedure ReadTupleType;
    procedure ReadParenthesizedType;
    procedure ReadObjectType;
    procedure ReadMappedType;
    procedure ReadTypeMember;
    procedure ReadSignature(const AIsType: Boolean);
    procedure ReadIndexSignature;
    procedure ReadPropertyName;
    procedure SkipComputedName;
    function KnowsKey(const AOffset: Integer;
      out AReading: TGocciaKeyReading): Boolean;
    procedure KeepKey(const AIndex: Integer;
      const AReading: TGocciaKeyReading);
    procedure SkipComputedNameExpression;
    procedure ReadHoldingNoStatementEnd(const APiece: TTypeGrammarPiece;
      const AWhat, AWhere: string);
    procedure ReadComputedName;
    procedure ReadMemberEnd(const AName: Integer);
    procedure ReadTypeParameters(const AAllowEmpty: Boolean = False);
    procedure ReadParameters(const ACloser: TGocciaTokenType);
    function ReadParameter(const AInParentheses: Boolean): Boolean;
    procedure RefuseStatementEnd(const AFrom, ATo: Integer;
      const AWhat, AWhere: string);
    procedure ReadBindingName;
    procedure ReadBindingPattern;
    procedure RefuseInitializer;
    procedure ReadDefault;
    procedure RecordDefault(const AStart: Integer);
    procedure ReadClassMember;
    procedure ReadClassMemberEnd(const AName: Integer);
    procedure RefuseImplementation;
    procedure ReadAmbientValue;
    procedure ReadAmbientInitializer;
    procedure RefuseAmbientInitializer;
    procedure ReadAmbientVariables;
    procedure ReadAmbientFunction;

    // The expression a computed property name or a default holds, read as
    // TypeScript's parser reads it (parseExpression and the functions it
    // calls), from a type.
    procedure ReadExpressionInType(const APiece: TTypeGrammarPiece);
    procedure ReadOnce(const APiece: TTypeGrammarPiece);
    procedure ReadPiece(const APiece: TTypeGrammarPiece);
    function WasRead(const AOpen: Integer; const AWhat: Byte): Boolean;
    procedure RememberRead(const AOpen: Integer; const AWhat: Byte;
      const AFault: ETypeGrammarFault);
    procedure PrepareExpressions;
    function SaveState: TTypeGrammarState;
    procedure RestoreState(const AState: TTypeGrammarState);
    function GroupEndAt(const AIndex: Integer): Integer;
    function HasFound(const AIndex: Integer; const AWhat: Byte): Boolean;
    procedure SetFound(const AIndex: Integer; const AWhat: Byte);
    procedure FailNoExpression;
    procedure FailInExpression;
    procedure FailNoPropertyName;
    function IsBinaryOperator: Boolean;
    function StartsExpression: Boolean;
    function OperandFollows: Boolean;
    function IsReservedInContext(const AIndex: Integer): Boolean;
    function BreakBetween(const AIndex: Integer): Boolean;
    procedure ReadExpression;
    procedure ReadAssignment(const AAllowReturnType: Boolean);
    function TryReadArrow(const AAllowReturnType: Boolean): Boolean;
    function ArrowState(const AOpen: Integer): Integer;
    procedure ReadArrow(const AAsync, AAllowAmbiguity,
      AAllowReturnType: Boolean; out ASettled: Boolean);
    procedure ReadArrowBody(const AAsync, AAllowReturnType: Boolean);
    function ReadBinary: Boolean;
    function AtRegexDivision: Boolean;
    procedure ReadRegexDivision;
    function ReadUnary: Boolean;
    procedure ReadSimpleUnary;
    function ReadUpdate: Boolean;
    procedure ReadLeftHandSide;
    procedure ReadPrimary;
    procedure ReadSplitRegex;
    procedure ReadNameAfterDot;
    procedure ReadMemberRest(const AAllowOptionalChain: Boolean;
      var AInChain: Boolean);
    procedure ReadCallRest(var AInChain: Boolean);
    function TryReadExpressionTypeArguments: Boolean;
    function CanFollowTypeArguments: Boolean;
    procedure ReadArguments;
    procedure ReadBracketed;
    procedure ReadParenthesized;
    procedure ReadArrayLiteral;
    procedure ReadObjectLiteral;
    procedure ReadObjectLiteralMember;
    procedure FailPrivateName(const AHashIndex: Integer);
    procedure ReadExpressionPropertyName;
    procedure ReadMethodRest(const AAsync, AGenerator: Boolean);
    procedure ReadFunctionParameters(const AAsync, AGenerator: Boolean);
    procedure ReadFunctionExpression(const AAsync: Boolean);
    function StartsImplements: Boolean;
    function StartsHeritageElement: Boolean;
    procedure ReadClassExpression;
    procedure ReadDecorators;
    procedure ReadTemplateExpression;
    procedure ReadNew;
    procedure ReadSuper;
  public
    procedure Init(const ATokens: TGocciaTokenList;
      const AStartIndex, AEndIndex: Integer);
    procedure ReadRun(const AContext: TGocciaTypeGrammarContext);
  end;

// Whether two words are equal, looking at their lengths before their text:
// most words a type is tested against differ there. The words are short, so
// a loop over their characters costs less than a string comparison's call.
function SameWord(const ALexeme, AText: string): Boolean; inline;
var
  I, Count: Integer;
begin
  Count := Length(AText);
  if (Length(ALexeme) <> Count) or (Count = 0) then
    Exit(False);
  for I := 1 to Count do
    if ALexeme[I] <> AText[I] then
      Exit(False);
  Result := True;
end;

// The expression of a default or a computed property name, from AFrom up to,
// not including, ATo, is one expression: a ';' in it, which the token-level
// check steps over, would end a statement and start another,
// `(x = 1; n++) => void` or `(x = (1; n++)) => void`, that erasing the type
// would never run. Two kinds of '{' hold a ';' of their own:
//
// - A function's or a class's body. A '{' after `=>`, a ')', a class's head or
//   a return type opens one, and a ';' anywhere inside it is its own.
// - An object type, wherever it stands in a type (#3679), where a ';' right
//   inside it ends a member. A type starts after `as` or `satisfies`, after
//   the ':' of a parameter or a return type, and after a '<' that a '>' closes.
//   It ends at an operator, as in `x as Foo - {}`. A bracket that opens in a
//   type holds types too, apart from its defaults and computed keys.
//
// Any other '{' is taken for an object literal.
function FindStatementEnd(const ATokens: TGocciaTokenList;
  const AFrom, ATo: Integer; out ADepth: Integer): Integer;
const
  // Operators that end the type before them, whatever stands before or after
  // them.
  EXPRESSION_OPERATORS = [gttAnd, gttOr, gttNullishCoalescing, gttStar,
    gttSlash, gttPercent, gttPower, gttEqual, gttNotEqual, gttLooseEqual,
    gttLooseNotEqual, gttLessEqual, gttBitwiseXor, gttPlusAssign,
    gttMinusAssign, gttStarAssign, gttSlashAssign, gttPercentAssign,
    gttPowerAssign, gttNullishCoalescingAssign, gttLogicalAndAssign,
    gttLogicalOrAssign, gttBitwiseAndAssign, gttBitwiseOrAssign,
    gttBitwiseXorAssign, gttLeftShiftAssign];
  // Tokens a type can start after, where a '-' is a negative literal type's.
  BEFORE_TYPE_TOKENS = [gttAs, gttBitwiseOr, gttBitwiseAnd, gttQuestion,
    gttColon, gttExtends, gttAssign, gttComma, gttLess, gttLeftShift, gttArrow,
    gttIn, gttLeftParen, gttLeftBracket, gttTemplateHead, gttTemplateMiddle];
type
  // What was read of the tokens right inside one open bracket, or of those
  // outside every bracket.
  TLevel = record
    Opener: TGocciaTokenType;
    // The bracket stands in a type, so what it holds are types: each parameter,
    // element or member, up to its default's '='.
    InType: Boolean;
    // A type is being read here: with OwnType, one the bracket holds, else one
    // that an expression here started. Its own `extends`, whose '?' and ':'
    // belong to it, and how many of its '<' are open.
    TypeOpen, OwnType, HasExtends: Boolean;
    TypeAngles: Integer;
    // The type an expression started is a return type, which a body can follow.
    ReturnType: Boolean;
    // Of the expression here: each '<' that no '>' followed yet, and each '?'
    // that waits for its ':'.
    Angles, Questions: Integer;
    // A `class` or a `function` here has not come to its body yet.
    ClassHead, FunctionHead: Boolean;
  end;
var
  Levels: array of TLevel;
  BodyDepth, I, TypeEnd: Integer;

  function AngleCount(const AType: TGocciaTokenType): Integer;
  begin
    case AType of
      gttGreater, gttGreaterEqual:
        Result := 1;
      gttRightShift, gttRightShiftAssign:
        Result := 2;
      gttUnsignedRightShift, gttUnsignedRightShiftAssign:
        Result := 3;
    else
      Result := 0;
    end;
  end;

  function HasSemicolon: Boolean;
  var
    Index: Integer;
  begin
    for Index := AFrom to ATo - 1 do
      if ATokens.At(Index).TokenType = gttSemicolon then
        Exit(True);
    Result := False;
  end;

  // Whether the token at AIndex is an `as` or `satisfies` that asserts a type
  // and is no name, `class as {}`.
  function Asserts(const AIndex: Integer): Boolean;
  begin
    Result := ((ATokens.At(AIndex).TokenType = gttAs) or
      ((ATokens.At(AIndex).TokenType = gttIdentifier) and
       (ATokens.At(AIndex).Lexeme = KEYWORD_SATISFIES))) and
      (AIndex > AFrom) and
      not (ATokens.At(AIndex - 1).TokenType in [gttClass, gttExtends, gttComma,
        gttColon, gttDot, gttBitwiseOr, gttBitwiseAnd]);
  end;

  // Whether the word at AIndex takes the type after it, `keyof {}` or
  // `x is {}`, and is no name, `typeof keyof`.
  function TakesType(const AIndex: Integer): Boolean;
  begin
    if (ATokens.At(AIndex).TokenType <> gttIdentifier) or (AIndex <= AFrom) then
      Exit(False);
    if ATokens.At(AIndex).Lexeme = KEYWORD_IS then
      Exit(ATokens.At(AIndex - 1).TokenType in BINDING_TOKENS + [gttThis]);
    Result := ((ATokens.At(AIndex).Lexeme = KEYWORD_KEYOF) or
      (ATokens.At(AIndex).Lexeme = KEYWORD_READONLY) or
      (ATokens.At(AIndex).Lexeme = KEYWORD_UNIQUE)) and
      not (ATokens.At(AIndex - 1).TokenType in [gttTypeof, gttDot]);
  end;

  // Whether a type, or the name of a class, can be complete with the token at
  // AIndex: no object type follows it.
  function CompletesType(const AIndex: Integer): Boolean;
  begin
    Result := (ATokens.At(AIndex).TokenType in BINDING_TOKENS +
      [gttRightBracket, gttRightBrace, gttGreater, gttRightShift,
      gttUnsignedRightShift, gttString, gttNumber, gttBigInt, gttTrue,
      gttFalse, gttNull, gttThis, gttVoid, gttTemplate, gttTemplateTail]) and
      not Asserts(AIndex) and
      not ((ADepth >= 0) and
        (Levels[ADepth].TypeOpen or (Levels[ADepth].Angles > 0)) and
        TakesType(AIndex));
  end;

  // Whether the '{' at AIndex opens a function's or a class's body: after '=>'
  // or a ')', or where a class's head or a return type is complete.
  function OpensBody(const AIndex: Integer): Boolean;
  begin
    if AIndex <= AFrom then
      Exit(False);
    // After `function (): () =>` it opens an object type.
    if (ATokens.At(AIndex - 1).TokenType = gttArrow) and (ADepth >= 0) and
       Levels[ADepth].FunctionHead and Levels[ADepth].TypeOpen and
       Levels[ADepth].ReturnType then
      Exit(False);
    if ATokens.At(AIndex - 1).TokenType in [gttArrow, gttRightParen, gttClass] then
      Exit(True);
    Result := CompletesType(AIndex - 1) and ((ADepth < 0) or
      Levels[ADepth].ClassHead or
      (Levels[ADepth].TypeOpen and Levels[ADepth].ReturnType));
  end;

  // Starts reading the types a bracket that stands in a type holds.
  procedure StartOwnType(var ALevel: TLevel);
  begin
    ALevel.TypeOpen := True;
    ALevel.OwnType := True;
    ALevel.HasExtends := False;
    ALevel.TypeAngles := 0;
    ALevel.Questions := 0;
  end;

  // Whether the '[' at AIndex, right inside the '{' of a type, opens a computed
  // key's expression: not an indexed access, `T["a"]`, an index signature,
  // `[k: string]`, or a mapped type's key, `[K in T]`.
  function OpensComputedKey(const AIndex: Integer): Boolean;
  begin
    Result := (Levels[ADepth].Opener = gttLeftBrace) and
      ((ATokens.At(AIndex - 1).TokenType in [gttLeftBrace, gttSemicolon,
        gttComma]) or
       LineTerminatorBetween(ATokens.At(AIndex - 1), ATokens.At(AIndex))) and
      not ((AIndex + 2 < ATo) and
        (ATokens.At(AIndex + 1).TokenType in BINDING_TOKENS) and
        (ATokens.At(AIndex + 2).TokenType in [gttColon, gttIn]));
  end;

  procedure OpenLevel(const AIndex: Integer);
  var
    InType: Boolean;
  begin
    InType := (ADepth >= 0) and Levels[ADepth].TypeOpen and
      not ((ATokens.At(AIndex).TokenType = gttLeftBracket) and
        Levels[ADepth].OwnType and OpensComputedKey(AIndex)) and
      not ((ATokens.At(AIndex).TokenType = gttLeftBrace) and
        (AIndex > AFrom) and CompletesType(AIndex - 1));
    Inc(ADepth);
    // More brackets closed than were opened: another check reports them.
    if ADepth <= 0 then
      Exit;
    if ADepth = Length(Levels) then
      SetLength(Levels, ADepth * 2);
    Levels[ADepth] := Default(TLevel);
    Levels[ADepth].Opener := ATokens.At(AIndex).TokenType;
    Levels[ADepth].InType := InType;
    if InType then
      StartOwnType(Levels[ADepth]);
  end;

  // Whether the token at AIndex, in a type, is an operator that ends it: any of
  // EXPRESSION_OPERATORS, and a '+', '-', `in` or `instanceof` that is no part
  // of the type.
  function EndsType(const AIndex: Integer; const ALevel: TLevel): Boolean;
  var
    InObjectType: Boolean;
    Following, Previous: TGocciaTokenType;
  begin
    if not (ATokens.At(AIndex).TokenType in [gttPlus, gttMinus, gttIn,
       gttInstanceof]) then
      Exit(ATokens.At(AIndex).TokenType in EXPRESSION_OPERATORS);
    InObjectType := ALevel.OwnType and (ALevel.Opener = gttLeftBrace);
    Previous := ATokens.At(AIndex - 1).TokenType;
    Following := gttEOF;
    if AIndex + 1 < ATo then
      Following := ATokens.At(AIndex + 1).TokenType;
    if ATokens.At(AIndex).TokenType in [gttPlus, gttMinus] then
    begin
      // A mapped type's modifiers, `{ -readonly [K in T]+?: U }`.
      if InObjectType and ((Following = gttQuestion) or
         ((Following = gttIdentifier) and
          (ATokens.At(AIndex + 1).Lexeme = KEYWORD_READONLY))) then
        Exit(False);
      Exit((ATokens.At(AIndex).TokenType = gttPlus) or
        not ((Previous in BEFORE_TYPE_TOKENS) or
          ((Previous = gttIdentifier) and
           (ATokens.At(AIndex - 1).Lexeme = KEYWORD_SATISFIES))));
    end;
    // A name, `Shapes.in`, `[in: T]` or `{ in(): T }`, a type parameter's
    // modifier, `<in T>`, or a mapped type's, `[K in T]`.
    Result := (ALevel.TypeAngles = 0) and
      not (Previous in [gttDot, gttLeftBrace, gttLeftBracket, gttLeftParen,
        gttComma, gttSemicolon]) and
      not (Following in [gttColon, gttQuestion]) and
      not (InObjectType and (Following in [gttLeftParen, gttLess])) and
      not (ALevel.OwnType and (ALevel.Opener = gttLeftBracket) and
        (ATokens.At(AIndex - 2).TokenType = gttLeftBracket));
  end;

  // Whether the reserved word at AIndex names a property, `a.class` or
  // `{ class: 1 }`.
  function IsName(const AIndex: Integer): Boolean;
  begin
    Result := ((AIndex > AFrom) and (ATokens.At(AIndex - 1).TokenType in
      [gttDot, gttOptionalChaining])) or
      ((AIndex + 1 < ATo) and
       (ATokens.At(AIndex + 1).TokenType = gttColon));
  end;

  // Reads what the token at AIndex, no bracket, says of where a type starts
  // and ends at the level it stands at.
  procedure ReadAtLevel(const AIndex: Integer; var ALevel: TLevel);
  var
    CurrentType: TGocciaTokenType;
    AfterParameters: Boolean;

    procedure StartType(const AReturnType: Boolean);
    begin
      ALevel.TypeOpen := True;
      ALevel.OwnType := False;
      ALevel.ReturnType := AReturnType;
      ALevel.HasExtends := False;
      ALevel.TypeAngles := 0;
    end;

  begin
    CurrentType := ATokens.At(AIndex).TokenType;
    if ALevel.TypeOpen then
    begin
      case CurrentType of
        gttLess:
          Inc(ALevel.TypeAngles);
        gttLeftShift:
          Inc(ALevel.TypeAngles, 2);
        gttGreater, gttRightShift, gttUnsignedRightShift:
          begin
            Dec(ALevel.TypeAngles, AngleCount(CurrentType));
            ALevel.TypeOpen := ALevel.TypeAngles >= 0;
          end;
        // Its '>'s close lists and its '=' starts a default.
        gttGreaterEqual, gttRightShiftAssign, gttUnsignedRightShiftAssign:
          begin
            Dec(ALevel.TypeAngles, AngleCount(CurrentType));
            ALevel.TypeOpen := ALevel.TypeAngles > 0;
          end;
        gttExtends:
          ALevel.HasExtends := True;
        gttComma, gttAssign:
          ALevel.TypeOpen := ALevel.TypeAngles > 0;
        gttQuestion, gttColon:
          ALevel.TypeOpen := ALevel.OwnType or ALevel.HasExtends or
            (ALevel.TypeAngles > 0);
        // Past a function type's parameters the type goes on; any other '=>'
        // starts the body of the arrow function whose return type it was.
        gttArrow:
          ALevel.TypeOpen := (ALevel.TypeAngles > 0) or
            (ATokens.At(AIndex - 1).TokenType = gttRightParen);
      else
        ALevel.TypeOpen := not EndsType(AIndex, ALevel);
      end;
      if ALevel.TypeOpen then
        Exit;
    end;
    case CurrentType of
      gttComma:
        if ALevel.InType then
          StartOwnType(ALevel);
      gttLess:
        Inc(ALevel.Angles);
      gttGreater, gttRightShift, gttUnsignedRightShift:
        begin
          Dec(ALevel.Angles, AngleCount(CurrentType));
          if ALevel.Angles < 0 then
            ALevel.Angles := 0;
        end;
      // Not the '?' of an optional parameter, `(a?: T, b?) => a`.
      gttQuestion:
        if (AIndex + 1 < ATo) and not (ATokens.At(AIndex + 1).TokenType in
           [gttColon, gttComma, gttRightParen]) then
          Inc(ALevel.Questions);
      gttColon:
        begin
          AfterParameters := (AIndex > AFrom) and
            (ATokens.At(AIndex - 1).TokenType = gttRightParen);
          if (ALevel.Questions > 0) and
             not (ALevel.FunctionHead and AfterParameters) then
            Dec(ALevel.Questions)
          // A property's value follows its ':' in an object literal.
          else if (ALevel.Opener <> gttLeftBrace) or AfterParameters then
            StartType(AfterParameters);
        end;
      gttClass:
        ALevel.ClassHead := not IsName(AIndex);
      gttFunction:
        ALevel.FunctionHead := not IsName(AIndex);
    else
      if Asserts(AIndex) then
        StartType(False);
    end;
  end;

  // Whether what follows the ';' at AIndex shows that the '{' around it stands
  // in a type: a '>' closes a '<' that was open where one of the brackets
  // around it opened, or a '=>' follows one of them that no parameters end
  // with, as in `c ? (a): { b: T; c: T } => a : d`. TypeEnd is then where the
  // type ends at the earliest.
  function TypeEndsAfter(const AIndex: Integer): Boolean;
  var
    Angles, Depth, Index, Outer: Integer;
    CurrentType: TGocciaTokenType;
    MayClose: Boolean;
  begin
    Depth := ADepth;
    Outer := ADepth;
    Angles := 0;
    // The brackets inside the '{' itself say nothing about it.
    MayClose := False;
    for Index := AIndex to ATo - 1 do
    begin
      CurrentType := ATokens.At(Index).TokenType;
      case CurrentType of
        gttLeftBrace, gttLeftParen, gttLeftBracket, gttTemplateHead,
        gttTemplateMiddle:
          Inc(Depth);
        gttRightBrace, gttRightParen, gttRightBracket:
          begin
            Dec(Depth);
            if Depth < 0 then
              Exit(False);
            if Depth < Outer then
            begin
              if (CurrentType <> gttRightParen) and (Index + 1 < ATo) and
                 (ATokens.At(Index + 1).TokenType = gttArrow) then
              begin
                TypeEnd := Index;
                Exit(True);
              end;
              Outer := Depth;
              Angles := Levels[Depth].Angles;
              MayClose := Angles > 0;
            end;
          end;
      else
        if (Depth = Outer) and MayClose then
        begin
          if CurrentType = gttLess then
            Inc(Angles)
          else if (CurrentType in [gttSemicolon, gttGreaterEqual,
             gttRightShiftAssign, gttUnsignedRightShiftAssign]) or
             EndsType(Index, Levels[Depth]) then
            MayClose := False
          else if AngleCount(CurrentType) > 0 then
          begin
            Dec(Angles, AngleCount(CurrentType));
            if Angles < Levels[Depth].Angles then
            begin
              TypeEnd := Index;
              Exit(True);
            end;
          end;
        end;
      end;
    end;
    Result := False;
  end;

begin
  Result := -1;
  ADepth := 0;
  if not HasSemicolon then
    Exit;
  TypeEnd := -1;
  // The depth inside the outermost body, or -1 outside every body.
  BodyDepth := -1;
  Levels := nil;
  SetLength(Levels, 8);
  Levels[0] := Default(TLevel);
  Levels[0].Opener := gttEOF;
  for I := AFrom to ATo - 1 do
    case ATokens.At(I).TokenType of
      gttLeftBrace:
        begin
          if (BodyDepth < 0) and OpensBody(I) then
          begin
            BodyDepth := ADepth;
            // The type before it was the function's return type.
            if ADepth >= 0 then
            begin
              if not Levels[ADepth].OwnType then
                Levels[ADepth].TypeOpen := False;
              Levels[ADepth].ClassHead := False;
              Levels[ADepth].FunctionHead := False;
            end;
          end;
          OpenLevel(I);
        end;
      // A '}' that closes a template substitution is a gttRightBrace; the
      // span after it is the gttTemplateMiddle or gttTemplateTail.
      gttLeftParen, gttLeftBracket, gttTemplateHead, gttTemplateMiddle:
        OpenLevel(I);
      gttRightParen, gttRightBracket, gttRightBrace:
        begin
          Dec(ADepth);
          if ADepth <= BodyDepth then
            BodyDepth := -1;
        end;
      gttSemicolon:
        if BodyDepth < 0 then
        begin
          if (ADepth <= 0) or (Levels[ADepth].Opener <> gttLeftBrace) or
             not (Levels[ADepth].InType or (I < TypeEnd) or
             TypeEndsAfter(I)) then
            Exit(I);
          if Levels[ADepth].InType then
            StartOwnType(Levels[ADepth]);
        end;
    else
      if (BodyDepth < 0) and (ADepth >= 0) then
        ReadAtLevel(I, Levels[ADepth]);
    end;
end;

// What a piece and the context it is read in are kept as in a finding.
function PieceKey(const APiece: TTypeGrammarPiece;
  const AAwait, AYield, AInDecorator: Boolean): Byte;
begin
  Result := ((Ord(APiece) * 2 + Ord(AAwait)) * 2 + Ord(AYield)) * 2 +
    Ord(AInDecorator);
end;

// TTypeGrammarReader

procedure TTypeGrammarReader.Sync;
begin
  if FOwedGreater > 0 then
    FCurrentType := gttGreater
  else if FOwedLess > 0 then
    FCurrentType := gttLess
  else if FOwedAssign then
  begin
    if (FPosition < FEnd) and
       (FTokens.At(FPosition).TokenType = gttGreater) and
       (FTokens.At(FPosition).StartOffset =
        FTokens.At(FPosition - 1).Span.EndOffset) then
      FCurrentType := gttArrow
    else
      FCurrentType := gttAssign;
  end
  else if FPosition >= FEnd then
    FCurrentType := gttEOF
  else
    FCurrentType := FTokens.At(FPosition).TokenType;
end;

function TTypeGrammarReader.Mark: TTypeGrammarMark;
begin
  Result.Position := FPosition;
  Result.OwedGreater := FOwedGreater;
  Result.OwedLess := FOwedLess;
  Result.OwedAssign := FOwedAssign;
  Result.DefaultCount := FScratch^.DefaultCount;
end;

procedure TTypeGrammarReader.Reset(const AMark: TTypeGrammarMark);
begin
  FPosition := AMark.Position;
  FOwedGreater := AMark.OwedGreater;
  FOwedLess := AMark.OwedLess;
  FOwedAssign := AMark.OwedAssign;
  FScratch^.DefaultCount := AMark.DefaultCount;
  Sync;
end;

procedure TTypeGrammarReader.Init(const ATokens: TGocciaTokenList;
  const AStartIndex, AEndIndex: Integer);
begin
  FTokens := ATokens;
  FOwedGreater := 0;
  FOwedLess := 0;
  FOwedAssign := False;
  FDisallowConditional := False;
  FArgumentsAfterBreak := False;
  FAmbientBindings := False;
  FDepth := 0;
  FGroupEndsKnown := False;
  FScratch := nil;
  FTookPredicate := False;
  FBareInferEnd := -1;
  FMemberRunFrom := -1;
  FMemberRunEnd := -1;
  FExpressionDepth := 0;
  FAwaitContext := False;
  FYieldContext := False;
  FInDecorator := False;
  FTakesPrivateName := False;
  FPrivateNameAt := -1;
  FFoundCleared := False;
  FArgumentStartCount := 0;
  FDeepKey := -1;
  FHoldsDeepKey := False;
  FStart := AStartIndex;
  FEnd := AEndIndex;
  if FEnd > FTokens.Count then
    FEnd := FTokens.Count;
  FPosition := AStartIndex;
  Sync;
end;

function TTypeGrammarReader.TypeAt: TGocciaTokenType;
begin
  Result := FCurrentType;
end;

// The type of the token after the current one, which no caller asks for while
// a '>' or '<' is owed.
function TTypeGrammarReader.TypeAfter: TGocciaTokenType;
begin
  if (FOwedGreater > 0) or (FOwedLess > 0) or FOwedAssign or
     (FPosition + 1 >= FEnd) then
    Exit(gttEOF);
  Result := FTokens.At(FPosition + 1).TokenType;
end;

// The token a fault stands at: the one an owed '>' or '<' came from, else
// the current one, or AEndIndex at the run's end.
function TTypeGrammarReader.CurrentIndex: Integer;
begin
  if (FOwedGreater > 0) or (FOwedLess > 0) or FOwedAssign then
    Result := FPosition - 1
  else
    Result := FPosition;
end;

function TTypeGrammarReader.AtEnd: Boolean;
begin
  Result := TypeAt = gttEOF;
end;

function TTypeGrammarReader.IsWord(const AText: string): Boolean;
begin
  Result := (FCurrentType = gttIdentifier) and
    SameWord(FTokens.At(FPosition).Lexeme, AText);
end;

// TypeScript's isModifierKind. `const`, `default`, `export`, `in` and `static`
// lex as keywords of their own; the rest as identifiers.
function IsModifierLexeme(const ALexeme: string): Boolean;
begin
  // By the first letter, which most names do not share with a modifier.
  if ALexeme = '' then
    Exit(False);
  case ALexeme[1] of
    'a':
      Result := SameWord(ALexeme, KEYWORD_ABSTRACT) or
        SameWord(ALexeme, KEYWORD_ACCESSOR) or SameWord(ALexeme, KEYWORD_ASYNC);
    'd':
      Result := SameWord(ALexeme, KEYWORD_DECLARE);
    'o':
      Result := SameWord(ALexeme, KEYWORD_OUT) or
        SameWord(ALexeme, KEYWORD_OVERRIDE);
    'p':
      Result := SameWord(ALexeme, KEYWORD_PUBLIC) or
        SameWord(ALexeme, KEYWORD_PRIVATE) or
        SameWord(ALexeme, KEYWORD_PROTECTED);
    'r':
      Result := SameWord(ALexeme, KEYWORD_READONLY);
  else
    Result := False;
  end;
end;

// The words that read on from a type's first word, as a type operator with
// its operand (`keyof T`) or as an assertion's predicate (`asserts x`).
function IsOperatorLexeme(const ALexeme: string): Boolean;
begin
  if ALexeme = '' then
    Exit(False);
  case ALexeme[1] of
    'a':
      Result := SameWord(ALexeme, KEYWORD_ASSERTS);
    'i':
      Result := SameWord(ALexeme, KEYWORD_INFER);
    'k':
      Result := SameWord(ALexeme, KEYWORD_KEYOF);
    'r':
      Result := SameWord(ALexeme, KEYWORD_READONLY);
    'u':
      Result := SameWord(ALexeme, KEYWORD_UNIQUE);
  else
    Result := False;
  end;
end;

// The predefined type keywords, which take no type arguments unless a '.'
// follows (parseKeywordAndNoDot), by length and first letter.
function IsPredefinedTypeLexeme(const ALexeme: string): Boolean;
begin
  case Length(ALexeme) of
    3:
      Result := SameWord(ALexeme, 'any');
    5:
      Result := SameWord(ALexeme, 'never');
    6:
      case ALexeme[1] of
        's':
          Result := SameWord(ALexeme, 'string') or
            SameWord(ALexeme, 'symbol');
        'n':
          Result := SameWord(ALexeme, 'number');
        'b':
          Result := SameWord(ALexeme, 'bigint');
        'o':
          Result := SameWord(ALexeme, 'object');
      else
        Result := False;
      end;
    7:
      Result := SameWord(ALexeme, 'unknown') or SameWord(ALexeme, 'boolean');
    9:
      Result := SameWord(ALexeme, 'undefined');
  else
    Result := False;
  end;
end;

function ClassifyTypeStartWord(const AToken: TGocciaToken): TGocciaTypeStartWord;
var
  Lexeme: string;
begin
  Result := tswName;
  if AToken.TokenType <> gttIdentifier then
    Exit;
  Lexeme := AToken.Lexeme;
  if Lexeme = KEYWORD_DEBUGGER then
    Exit(tswNoTypeStart);
  if not AToken.ContainsEscape then
    Exit;
  if IsPredefinedTypeLexeme(Lexeme) then
    Result := tswEscapedPredefinedType
  else if Lexeme = KEYWORD_FUNCTION then
    Result := tswEscapedFunction
  else if Lexeme = KEYWORD_NEW then
    Result := tswEscapedNew
  else if (Lexeme = KEYWORD_THIS) or (Lexeme = KEYWORD_VOID) or
     (Lexeme = KEYWORD_TYPEOF) or (Lexeme = KEYWORD_IMPORT) or (Lexeme = KEYWORD_NULL) or
     (Lexeme = KEYWORD_TRUE) or (Lexeme = KEYWORD_FALSE) or
     ((Lexeme <> KEYWORD_ASSERTS) and IsOperatorLexeme(Lexeme)) then
    Result := tswEscapedTypeKeyword
  // `await` and `yield` are names in a type, however written.
  else if IsReservedWord(Lexeme) and (Lexeme <> KEYWORD_AWAIT) and
     (Lexeme <> KEYWORD_YIELD) then
    Result := tswNoTypeStart;
end;

function WordStartsType(const AToken: TGocciaToken): Boolean;
begin
  case AToken.TokenType of
    gttIdentifier:
      Result := ClassifyTypeStartWord(AToken) <> tswNoTypeStart;
    gttTrue, gttFalse, gttNull, gttThis, gttTypeof, gttVoid, gttNew,
    gttImport, gttFunction, gttAs, gttFrom, gttStatic, gttLet:
      Result := True;
  else
    Result := not (AToken.TokenType in WORD_TOKENS);
  end;
end;

function StartsExpressionConstraint(const AToken: TGocciaToken): Boolean;
begin
  case AToken.TokenType of
    gttClass, gttDelete, gttIn, gttInstanceof, gttSuper:
      Result := True;
    gttIdentifier:
      Result := AToken.ContainsEscape and ((AToken.Lexeme = KEYWORD_CLASS) or
        (AToken.Lexeme = KEYWORD_DELETE) or (AToken.Lexeme = KEYWORD_IN) or
        (AToken.Lexeme = KEYWORD_INSTANCEOF) or
        (AToken.Lexeme = KEYWORD_SUPER));
  else
    Result := False;
  end;
end;

function IsTypeModifierToken(const AToken: TGocciaToken): Boolean;
begin
  case TypeModifierKind(AToken) of
    gttConst, gttDefault, gttExport, gttIn, gttStatic:
      Result := True;
    gttIdentifier:
      Result := IsModifierLexeme(AToken.Lexeme);
  else
    Result := False;
  end;
end;

function TypeModifierKind(const AToken: TGocciaToken): TGocciaTokenType;
begin
  Result := AToken.TokenType;
  if (Result <> gttIdentifier) or not AToken.ContainsEscape then
    Exit;
  if AToken.Lexeme = KEYWORD_CONST then
    Result := gttConst
  else if AToken.Lexeme = KEYWORD_DEFAULT then
    Result := gttDefault
  else if AToken.Lexeme = KEYWORD_EXPORT then
    Result := gttExport
  else if AToken.Lexeme = KEYWORD_IN then
    Result := gttIn
  else if AToken.Lexeme = KEYWORD_STATIC then
    Result := gttStatic;
end;

// canFollowModifier, for the token after a modifier.
function CanFollowModifierToken(const ATokenType: TGocciaTokenType): Boolean;
begin
  Result := (ATokenType in [gttLeftBracket, gttLeftBrace, gttStar, gttSpread,
    gttHash, gttString, gttNumber, gttBigInt]) or (ATokenType in WORD_TOKENS);
end;

function IsContextualWordToken(const AToken: TGocciaToken;
  const AWord: string): Boolean;
begin
  Result := Assigned(AToken) and (AToken.TokenType = gttIdentifier) and
    (AToken.Lexeme = AWord);
end;

// nextTokenCanFollowDefaultKeyword, from the token after `default`.
function CanFollowDefaultModifier(const ANext, AAfterNext: TGocciaToken): Boolean;
begin
  Result := Assigned(ANext) and
    ((ANext.TokenType in [gttClass, gttFunction, gttAt]) or
     IsContextualWordToken(ANext, KEYWORD_INTERFACE) or
     (Assigned(AAfterNext) and not LineTerminatorBetween(ANext, AAfterNext) and
      ((IsContextualWordToken(ANext, KEYWORD_ABSTRACT) and
        (AAfterNext.TokenType = gttClass)) or
       (IsContextualWordToken(ANext, KEYWORD_ASYNC) and
        (AAfterNext.TokenType = gttFunction)))));
end;

// canFollowExportModifier.
function CanFollowExportModifier(const ANext: TGocciaToken): Boolean;
begin
  Result := Assigned(ANext) and ((ANext.TokenType = gttAt) or
    (not (ANext.TokenType in [gttStar, gttAs, gttLeftBrace]) and
     CanFollowModifierToken(ANext.TokenType)));
end;

function TokenCanFollowModifier(const AModifier: TGocciaTokenType;
  const ANext: TGocciaToken; const ABreakBefore, APermitConst: Boolean;
  const AAfterNext: TGocciaToken; const AThird: TGocciaToken): Boolean;
begin
  if APermitConst and (AModifier = gttConst) then
    Exit(not ABreakBefore and CanFollowModifierToken(ANext.TokenType));
  case AModifier of
    gttConst:
      Result := ANext.TokenType = gttEnum;
    gttDefault:
      Result := CanFollowDefaultModifier(ANext, AAfterNext);
    gttExport:
      if TypeModifierKind(ANext) = gttDefault then
        Result := CanFollowDefaultModifier(AAfterNext, AThird)
      else if IsContextualWordToken(ANext, KEYWORD_TYPE) then
        Result := CanFollowExportModifier(AAfterNext)
      else
        Result := CanFollowExportModifier(ANext);
    gttStatic:
      Result := CanFollowModifierToken(ANext.TokenType);
  else
    Result := not ABreakBefore and CanFollowModifierToken(ANext.TokenType);
  end;
end;

function TTypeGrammarReader.IsModifierWord: Boolean;
begin
  Result := (TypeAt in [gttConst, gttDefault, gttExport, gttIn, gttStatic,
    gttIdentifier]) and IsTypeModifierToken(FTokens.At(FPosition));
end;

// Whether a line break comes before the current token. None comes before an
// owed '>' or '<', which is part of the token before it.
function TTypeGrammarReader.BreakBefore: Boolean;
begin
  if (FOwedGreater > 0) or (FOwedLess > 0) or FOwedAssign or
     (FPosition <= 0) then
    Exit(False);
  if FPosition >= FTokens.Count then
    Exit(True);
  Result := LineTerminatorBetween(FTokens.At(FPosition - 1),
    FTokens.At(FPosition));
end;

procedure TTypeGrammarReader.Next;
begin
  if FOwedGreater > 0 then
    Dec(FOwedGreater)
  else if FOwedLess > 0 then
    Dec(FOwedLess)
  else if FOwedAssign then
  begin
    FOwedAssign := False;
    if FCurrentType = gttArrow then
      Inc(FPosition);
  end
  else if FPosition < FEnd then
    Inc(FPosition);
  Sync;
end;

// Steps past a word taken as a keyword: a modifier, a type operator, or the
// `is` of a type predicate. TypeScript's scanner reads a keyword written with
// an escape as the keyword, and its parser refuses it (TS1260), so this does
// too.
procedure TTypeGrammarReader.NextKeyword;
begin
  if (TypeAt = gttIdentifier) and FTokens.At(CurrentIndex).ContainsEscape then
    FailEscapedKeyword;
  Next;
end;

procedure TTypeGrammarReader.FailEscapedKeyword;
begin
  Fail('Keyword must not contain escaped characters', '');
end;

procedure TTypeGrammarReader.Enter;
begin
  Inc(FDepth);
  if (FDepth > READER_NESTING_DEPTH) or NestingStackExhausted(FDepth) then
    raise ETypeGrammarTooDeep.Create('');
end;

procedure TTypeGrammarReader.Leave;
begin
  Dec(FDepth);
end;

function CloserOf(const AOpener: TGocciaTokenType): TGocciaTokenType;
begin
  case AOpener of
    gttLeftParen:
      Result := gttRightParen;
    gttLeftBracket:
      Result := gttRightBracket;
  else
    Result := gttRightBrace;
  end;
end;

// Pairs every '(', '[' and '{' in the run with its closer, and each of a
// template's substitutions with the '}' that ends it, before the template's
// middle or tail token. An unpaired closer pairs with nothing, and one of
// another kind than its opener is a fault where the group is stepped over
// (SkipBody).
//
// A group that a scan recorded and in which every bracket paired here is noted
// in the token list. Another read of its tokens steps over it
// (AStepsOverGroups) and leaves the ends inside it at -1, for PairedEnd: a type
// in a nest of types is read once for each type around it, and must not go over
// all of its tokens each time.
procedure TTypeGrammarReader.ComputeGroupEnds(const AStepsOverGroups: Boolean);
var
  Top, I, CloseIndex, LastMismatch, OpenIndex: Integer;
begin
  if Length(FScratch^.GroupEnds) < FEnd - FStart then
  begin
    SetLength(FScratch^.GroupEnds, FEnd - FStart);
    SetLength(FScratch^.Stack, FEnd - FStart);
  end;
  if FEnd > FStart then
    FillChar(FScratch^.GroupEnds[0], (FEnd - FStart) * SizeOf(Integer), $FF);
  Top := 0;
  FMismatchedCloser := -1;
  LastMismatch := -1;
  I := FStart;
  while I < FEnd do
  begin
    FScratch^.GroupEnds[I - FStart] := 0;
    case FTokens.At(I).TokenType of
      gttLeftParen, gttLeftBracket, gttLeftBrace, gttTemplateHead,
      gttTemplateMiddle:
        begin
          CloseIndex := -1;
          if AStepsOverGroups then
            CloseIndex := FTokens.PairedGroupClose(I);
          if (CloseIndex > I) and (CloseIndex < FEnd) then
          begin
            FScratch^.GroupEnds[I - FStart] := CloseIndex + 1;
            I := CloseIndex;
            FScratch^.GroupEnds[I - FStart] := 0;
          end
          else
          begin
            FScratch^.Stack[Top] := I;
            Inc(Top);
          end;
        end;
      gttRightParen, gttRightBracket, gttRightBrace:
        if Top = 0 then
        begin
          LastMismatch := I;
          if FMismatchedCloser < 0 then
            FMismatchedCloser := I;
        end
        else
        begin
          Dec(Top);
          OpenIndex := FScratch^.Stack[Top];
          FScratch^.GroupEnds[OpenIndex - FStart] := I + 1;
          if FTokens.At(I).TokenType <>
             CloserOf(FTokens.At(OpenIndex).TokenType) then
          begin
            LastMismatch := I;
            if FMismatchedCloser < 0 then
              FMismatchedCloser := I;
          end
          else if LastMismatch < OpenIndex then
            FTokens.NotePairedGroup(OpenIndex, I);
        end;
    else
      ;
    end;
    Inc(I);
  end;
  FUnclosedOpener := -1;
  if Top > 0 then
    FUnclosedOpener := FScratch^.Stack[Top - 1];
  FGroupEndsKnown := True;
end;

// The index just past the group that the token at AIndex opens, or 0.
function TTypeGrammarReader.PairedEnd(const AIndex: Integer): Integer;
begin
  Result := FScratch^.GroupEnds[AIndex - FStart];
  if Result >= 0 then
    Exit;
  Result := FTokens.PairedGroupClose(AIndex) + 1;
  if (Result > 0) and (Result <= FEnd) then
    Exit;
  ComputeGroupEnds(False);
  Result := FScratch^.GroupEnds[AIndex - FStart];
end;

// Whether a run that nests too deep to be read holds a bracket that does not
// pair, the one check left for it, which AError then says.
function TTypeGrammarReader.HasUnpairedBracket(
  out AError: TGocciaTypeGrammarError): Boolean;
var
  Closer: Integer;
begin
  if not FGroupEndsKnown then
    ComputeGroupEnds;
  Result := True;
  AError.Suggestion := SSuggestMatchTypeBrackets;
  // A closer that ended the run closes a bracket around it, not the one that is
  // still open in it.
  Closer := FMismatchedCloser;
  if (Closer < 0) and (FUnclosedOpener >= 0) and (FEnd < FTokens.Count) and
     (FTokens.At(FEnd).TokenType in [gttRightParen, gttRightBracket,
      gttRightBrace]) then
    Closer := FEnd;
  if Closer >= 0 then
  begin
    AError.TokenIndex := Closer;
    AError.Message := Format('Unexpected %s in type syntax',
      [Describe(Closer)]);
  end
  else if FUnclosedOpener >= 0 then
  begin
    AError.TokenIndex := FUnclosedOpener;
    AError.Message := Format('Unclosed %s in type syntax',
      [Describe(FUnclosedOpener)]);
  end
  else
  begin
    AError.TokenIndex := -1;
    AError.Message := '';
    AError.Suggestion := '';
    Result := False;
  end;
end;

// Steps over the group the current token opens, to just past its closer, or
// to the run's end when it has none.
procedure TTypeGrammarReader.SkipGroup;
var
  GroupEnd: Integer;
begin
  if not FGroupEndsKnown then
    ComputeGroupEnds;
  GroupEnd := PairedEnd(FPosition);
  if GroupEnd = 0 then
    FPosition := FEnd
  else
    FPosition := GroupEnd;
  Sync;
end;

// SkipGroup for a body in an expression, which nothing reads: a bracket in it
// that another kind closes is refused at the closer.
procedure TTypeGrammarReader.SkipBody;
var
  Start: Integer;
begin
  Start := FPosition;
  SkipGroup;
  if (FMismatchedCloser <= Start) or (FMismatchedCloser >= FPosition) then
    Exit;
  FPosition := FMismatchedCloser;
  Sync;
  Fail(Format('Unexpected %s in type syntax', [Describe(FPosition)]),
    SSuggestMatchTypeBrackets);
end;

// The token as `Unexpected %s` names it: `Unexpected end of the input`.
function TTypeGrammarReader.DescribeUnexpected(const AIndex: Integer): string;
begin
  Result := Describe(AIndex);
  if Result = 'the end of the input' then
    Result := 'end of the input';
end;

function TTypeGrammarReader.Describe(const AIndex: Integer): string;
var
  Token: TGocciaToken;
begin
  if (AIndex < 0) or (AIndex >= FTokens.Count) then
    Exit('the end of the input');
  Token := FTokens[AIndex];
  case Token.TokenType of
    gttEOF:
      Result := 'the end of the input';
    gttTemplate, gttTemplateHead:
      Result := 'template literal';
    gttTemplateMiddle, gttTemplateTail:
      Result := '"}"';
    gttString:
      begin
        Result := Token.Span.Text;
        if Result = '' then
          Result := '"' + Token.Lexeme + '"';
      end;
    gttNumber, gttBigInt, gttRegex:
      begin
        Result := Token.Span.Text;
        if Result = '' then
          Result := Token.Lexeme;
        Result := '"' + Result + '"';
      end;
  else
    Result := '"' + Token.Lexeme + '"';
  end;
end;

procedure TTypeGrammarReader.Fail(const AMessage, ASuggestion: string);
var
  Fault: ETypeGrammarFault;
begin
  Fault := ETypeGrammarFault.Create('');
  Fault.TokenIndex := CurrentIndex;
  Fault.Text := AMessage;
  Fault.Suggestion := ASuggestion;
  raise Fault;
end;

// Where a type has to start and the current token cannot start one.
procedure TTypeGrammarReader.FailNotType(const ASuggestion: string);
var
  Suggestion: string;
begin
  if TypeAt in MISSING_TYPE_TOKENS then
  begin
    if ASuggestion = '' then
      Suggestion := SSuggestTypeOperandExpected
    else
      Suggestion := ASuggestion;
    Fail(Format('Expected a type before %s', [Describe(CurrentIndex)]),
      Suggestion);
  end;
  if ASuggestion = '' then
    Suggestion := SSuggestNotTypeSyntax
  else
    Suggestion := ASuggestion;
  Fail(Format('%s is not valid type syntax', [Describe(CurrentIndex)]),
    Suggestion);
end;

// Where a type is complete and the current token does not go on from it.
procedure TTypeGrammarReader.FailAfterType;
var
  Previous: TGocciaToken;
begin
  if (FOwedGreater = 0) and (FOwedLess = 0) and not FOwedAssign and
     (FPosition > FStart) then
  begin
    Previous := FTokens[FPosition - 1];
    if Previous.TokenType in (WORD_TOKENS + [gttString, gttNumber,
        gttBigInt]) then
      Fail(Format('Unexpected %s after the type "%s"',
        [DescribeUnexpected(CurrentIndex), Previous.Lexeme]), SSuggestCodeAfterType);
  end;
  Fail(Format('Unexpected %s after a type', [DescribeUnexpected(CurrentIndex)]),
    SSuggestCodeAfterType);
end;

procedure TTypeGrammarReader.FailExpected(const AWhat, AWhere: string);
begin
  Fail(Format('Expected %s %s, found %s', [AWhat, AWhere,
    Describe(CurrentIndex)]), SSuggestNotTypeSyntax);
end;

procedure TTypeGrammarReader.Expect(const ATokenType: TGocciaTokenType;
  const AWhat, AWhere: string);
begin
  if TypeAt <> ATokenType then
    FailExpected(AWhat, AWhere);
  Next;
end;

// The '<' that opens a type argument list. A '<<' opens it and stands for the
// '<' of a generic function type's parameters after it, `Array<<T>() => T>`,
// as TypeScript's reScanLessThanToken reads it.
procedure TTypeGrammarReader.ExpectLess;
begin
  if (TypeAt = gttLeftShift) then
  begin
    Inc(FPosition);
    FOwedLess := 1;
    Sync;
    Exit;
  end;
  Expect(gttLess, '"<"', 'here');
end;

procedure TTypeGrammarReader.ExpectGreater(const AWhere: string);
begin
  case TypeAt of
    gttGreater:
      Next;
    gttRightShift:
      begin
        Inc(FPosition);
        FOwedGreater := 1;
        Sync;
      end;
    gttUnsignedRightShift:
      begin
        Inc(FPosition);
        FOwedGreater := 2;
        Sync;
      end;
    gttGreaterEqual, gttRightShiftAssign, gttUnsignedRightShiftAssign:
      begin
        case TypeAt of
          gttRightShiftAssign:
            FOwedGreater := 1;
          gttUnsignedRightShiftAssign:
            FOwedGreater := 2;
        end;
        Inc(FPosition);
        FOwedAssign := True;
        Sync;
      end;
  else
    FailExpected('">"', AWhere);
  end;
end;

// isStartOfFunctionTypeOrConstructorType. A `new` written with an escape is
// the keyword to TypeScript's scanner, after `abstract` too, and then refused
// (TS1260) by ReadFunctionOrConstructorType.
function TTypeGrammarReader.StartsFunctionOrConstructorType: Boolean;
var
  After: TGocciaToken;
begin
  case TypeAt of
    gttLess, gttNew:
      Result := True;
    gttLeftParen:
      Result := IsUnambiguouslyStartOfFunctionType;
  else
    if IsWord(KEYWORD_ABSTRACT) and (TypeAfter in [gttNew, gttIdentifier]) then
    begin
      After := FTokens.At(FPosition + 1);
      Result := (After.TokenType = gttNew) or
        (After.ContainsEscape and (After.Lexeme = KEYWORD_NEW));
    end
    else
      Result := IsEscapedWord(KEYWORD_NEW);
  end;
end;

// isUnambiguouslyStartOfFunctionType: from a '(', whether a parameter list
// starts there rather than a parenthesized type.
// Looks ahead in the function after it and steps back, with no try block,
// which would give each call an exception frame.
function TTypeGrammarReader.IsUnambiguouslyStartOfFunctionType: Boolean;
var
  Start: TTypeGrammarMark;
begin
  Start := Mark;
  Result := IsUnambiguouslyStartOfFunctionTypeAhead;
  Reset(Start);
end;

function TTypeGrammarReader.IsUnambiguouslyStartOfFunctionTypeAhead: Boolean;
begin
  Next;
  if TypeAt in [gttRightParen, gttSpread] then
    Exit(True);
  if SkipParameterStart then
  begin
    if TypeAt in [gttColon, gttComma, gttQuestion, gttAssign] then
      Exit(True);
    if TypeAt = gttRightParen then
    begin
      Next;
      if TypeAt = gttArrow then
        Exit(True);
    end;
  end;
  Result := False;
end;

// skipParameterStart. TypeScript parses a binding pattern here and takes it
// only without errors. In an expression, where a '=>' after the ')' may be an
// arrow function's, `(): ([a, b[]]) => 1`, this reads the pattern too. Outside
// one a '=>' there is a function type's or an error, so it steps over the
// brackets, and an error in them is reported where it stands.
function TTypeGrammarReader.SkipParameterStart: Boolean;
begin
  SkipModifiers(False);
  if (TypeAt in BINDING_TOKENS) or (TypeAt = gttThis) then
  begin
    Next;
    Exit(True);
  end;
  if TypeAt in [gttLeftBracket, gttLeftBrace] then
  begin
    if FExpressionDepth > 0 then
      Exit(TryReadBindingPattern);
    SkipGroup;
    Exit(True);
  end;
  Result := False;
end;

// Reads a binding pattern, or leaves the reader at its bracket when it does
// not read as one.
function TTypeGrammarReader.TryReadBindingPattern: Boolean;
var
  Saved: TTypeGrammarState;
begin
  Saved := SaveState;
  try
    ReadBindingPattern;
    Result := True;
  except
    on ETypeGrammarFault do
      Result := False;
  end;
  if not Result then
    RestoreState(Saved);
end;

function TTypeGrammarReader.IsLiteralPropertyName(
  const ATokenType: TGocciaTokenType): Boolean;
begin
  Result := (ATokenType in WORD_TOKENS) or
    (ATokenType in [gttString, gttNumber, gttBigInt]);
end;

// nextTokenCanFollowModifier, from a modifier at the current token. With
// APermitConst, as in a type parameter list, a `const` is a modifier on the
// terms every other modifier is.
// Looks ahead in the function after it and steps back, with no try block,
// which would give each call an exception frame.
function TTypeGrammarReader.NextCanFollowModifier(
  const APermitConst: Boolean): Boolean;
var
  Start: TTypeGrammarMark;
begin
  Start := Mark;
  Result := NextCanFollowModifierAhead(APermitConst);
  Reset(Start);
end;

function TTypeGrammarReader.NextCanFollowModifierAhead(
  const APermitConst: Boolean): Boolean;
var
  Modifier: TGocciaTokenType;
  AfterNext, Third: TGocciaToken;
begin
  Modifier := TypeModifierKind(FTokens.At(FPosition));
  Next;
  if AtEnd then
    Exit(False);
  AfterNext := nil;
  Third := nil;
  if Modifier in [gttDefault, gttExport] then
  begin
    if FPosition + 1 < FEnd then
      AfterNext := FTokens.At(FPosition + 1);
    if FPosition + 2 < FEnd then
      Third := FTokens.At(FPosition + 2);
  end;
  Result := TokenCanFollowModifier(Modifier, FTokens.At(FPosition),
    BreakBefore, APermitConst, AfterNext, Third);
end;

// parseModifiers without decorators. A look ahead steps over a modifier
// written with an escape, as TypeScript's does, and reports nothing. A
// `static` after one is no modifier (tryParseModifier): `{ static static: T }`
// is a member named `static`. APermitConst as for NextCanFollowModifier.
procedure TTypeGrammarReader.SkipModifiers(const ARefuseEscaped: Boolean;
  const APermitConst: Boolean);
var
  SeenStatic: Boolean;
begin
  SeenStatic := False;
  while IsModifierWord and NextCanFollowModifier(APermitConst) do
  begin
    if TypeModifierKind(FTokens.At(FPosition)) = gttStatic then
    begin
      if SeenStatic then
        Exit;
      SeenStatic := True;
    end;
    if ARefuseEscaped then
      NextKeyword
    else
      Next;
  end;
end;

// A name the run takes as a binding or a reference, which lexes as an
// identifier when it is `debugger`, however written, or a reserved word
// written with an escape. Each is refused with the message the parser gives
// for the same name outside a type (ValidateReservedIdentifierName), where
// TypeScript's parser refuses it too; the other reserved words lex as tokens
// of their own, which no binding takes.
procedure TTypeGrammarReader.RefuseReservedName;
var
  Token: TGocciaToken;
begin
  if TypeAt <> gttIdentifier then
    Exit;
  Token := FTokens.At(CurrentIndex);
  if Token.Lexeme = KEYWORD_DEBUGGER then
    Fail('Unexpected reserved word "debugger"', '');
  if Token.ContainsEscape and IsReservedKeyword(Token.Lexeme) and
     (Token.Lexeme <> KEYWORD_LET) then
    Fail('Keyword must not contain escaped characters', '');
end;

// A computed property name's expression from its first token, which a ':',
// an `in`, a ',' or the ']' follows: `{ [true: string]: T }` and
// `{ [new in K]: T }` are no index signature and no mapped type, since a
// reserved word names neither's parameter, and no expression either, so
// TypeScript's parser refuses them. Each is refused with the message the
// parser gives for the same computed name in an object literal, `{ [new: 1] }`
// (with function expressions on, for `function`), but a `super` before `in`,
// which the parser reads there as an operand; the token-level check steps
// over the expression without reading it.
procedure TTypeGrammarReader.RefuseIncompleteComputedName;
begin
  // An optional parameter's `?` before its `:`, `,` or `]` too:
  // `{ [new?: string]: T }`.
  if not ((TypeAfter in [gttColon, gttIn, gttComma, gttRightBracket]) or
     ((TypeAfter = gttQuestion) and (FPosition + 2 < FEnd) and
      (FTokens.At(FPosition + 2).TokenType in [gttColon, gttComma,
       gttRightBracket]))) then
    Exit;
  // Each at the token the parser reports it at: the one after the word,
  // where the operand, the name or the bracket it needs belongs, but for a
  // `super` the parser refuses before it reads on.
  case TypeAt of
    gttSuper:
      if TypeAfter in [gttColon, gttComma] then
      begin
        Next;
        Fail('Expected "]" after computed property name', '');
      end
      else
        Fail('''super'' keyword unexpected here', '');
    gttClass:
      begin
        Next;
        if TypeAt = gttIn then
          Fail('Expected class name', '')
        else
          Fail('Expected "{" before class body', '');
      end;
    gttImport:
      begin
        Next;
        Fail('Expected "." or "(" after "import" in expression context', '');
      end;
    // The message the parser gives a `function` where it reads function
    // expressions (--compat-function); without them it refuses the word.
    gttFunction:
      begin
        Next;
        Fail('Expected "(" before function parameters', '');
      end;
    gttNew, gttDelete, gttTypeof, gttVoid:
      begin
        Next;
        Fail('Expected expression', '');
      end;
  else
    if TypeAfter = gttColon then
    begin
      Next;
      Fail('Expected "]" after computed property name', '');
    end
    // `[true?: string]`: a conditional with no consequent.
    else if TypeAfter = gttQuestion then
    begin
      Next;
      Next;
      Fail('Expected expression', '');
    end;
  end;
end;

// Steps past a name, refusing a reserved one.
procedure TTypeGrammarReader.NextName;
begin
  RefuseReservedName;
  Next;
end;

// Whether the token at the run is AWord written with an escape. TypeScript's
// scanner reads such a word as the keyword itself, so it stands where the
// keyword may: `(\u0074his: T) => R` has a `this` parameter.
function TTypeGrammarReader.IsEscapedWord(const AWord: string): Boolean;
var
  Token: TGocciaToken;
begin
  if TypeAt <> gttIdentifier then
    Exit(False);
  Token := FTokens.At(CurrentIndex);
  Result := Token.ContainsEscape and (Token.Lexeme = AWord);
end;

// Whether the token at the run is a reserved word that starts a type
// (isStartOfType), written with an escape: as a tuple element's label it is
// one, as the word is written plainly, `[\u0074rue: string]`.
function TTypeGrammarReader.IsEscapedTypeStartWord: Boolean;
begin
  Result := IsEscapedWord(KEYWORD_VOID) or IsEscapedWord(KEYWORD_NULL) or
    IsEscapedWord(KEYWORD_THIS) or IsEscapedWord(KEYWORD_TYPEOF) or
    IsEscapedWord(KEYWORD_NEW) or IsEscapedWord(KEYWORD_TRUE) or
    IsEscapedWord(KEYWORD_FALSE) or IsEscapedWord(KEYWORD_IMPORT) or
    IsEscapedWord(KEYWORD_FUNCTION);
end;

// A computed property name's expression from its first token, before it is
// read (ReadBracketed): a reserved word that starts no expression,
// `{ [if: string]: T }` or `{ [break in K]: T }`, is refused as the parser
// refuses it outside a type, and so is a name RefuseReservedName refuses.
procedure TTypeGrammarReader.RefuseNonExpressionStart;
begin
  if TypeAt in [gttConst, gttEnum, gttExtends, gttReturn, gttIf, gttElse,
    gttFor, gttWhile, gttDo, gttSwitch, gttCase, gttDefault, gttBreak,
    gttContinue, gttThrow, gttTry, gttCatch, gttFinally, gttExport, gttVar,
    gttWith, gttInstanceof, gttIn] then
    Fail('Expected expression', '');
  RefuseReservedName;
end;

// isStartOfMappedType: from a '{'.
// Looks ahead in the function after it and steps back, with no try block,
// which would give each call an exception frame.
function TTypeGrammarReader.StartsMappedType: Boolean;
var
  Start: TTypeGrammarMark;
begin
  Start := Mark;
  Result := StartsMappedTypeAhead;
  Reset(Start);
end;

function TTypeGrammarReader.StartsMappedTypeAhead: Boolean;
begin
  Next;
  if TypeAt in [gttPlus, gttMinus] then
  begin
    Next;
    Exit(IsWord(KEYWORD_READONLY));
  end;
  if IsWord(KEYWORD_READONLY) then
    Next;
  if TypeAt <> gttLeftBracket then
    Exit(False);
  Next;
  if not (TypeAt in BINDING_TOKENS) then
    Exit(False);
  Next;
  Result := TypeAt = gttIn;
end;

// isUnambiguouslyIndexSignature: from a '['.
// Looks ahead in the function after it and steps back, with no try block,
// which would give each call an exception frame.
function TTypeGrammarReader.IsUnambiguouslyIndexSignature: Boolean;
var
  Start: TTypeGrammarMark;
begin
  Start := Mark;
  Result := IsUnambiguouslyIndexSignatureAhead;
  Reset(Start);
end;

function TTypeGrammarReader.IsUnambiguouslyIndexSignatureAhead: Boolean;
begin
  Next;
  if TypeAt in [gttSpread, gttRightBracket] then
    Exit(True);
  if IsModifierWord then
  begin
    Next;
    if TypeAt in BINDING_TOKENS then
      Exit(True);
  end
  else if not (TypeAt in BINDING_TOKENS) then
    Exit(False)
  else
    Next;
  if TypeAt in [gttColon, gttComma] then
    Exit(True);
  if TypeAt <> gttQuestion then
    Exit(False);
  Next;
  Result := TypeAt in [gttColon, gttComma, gttRightBracket];
end;

// isTupleElementName.
// Looks ahead in the function after it and steps back, with no try block,
// which would give each call an exception frame.
function TTypeGrammarReader.IsTupleElementName: Boolean;
var
  Start: TTypeGrammarMark;
begin
  Start := Mark;
  Result := IsTupleElementNameAhead;
  Reset(Start);
end;

function TTypeGrammarReader.IsTupleElementNameAhead: Boolean;
begin
  if TypeAt = gttSpread then
    Next;
  if not (TypeAt in WORD_TOKENS) then
    Exit(False);
  Next;
  if TypeAt = gttColon then
    Exit(True);
  if TypeAt <> gttQuestion then
    Exit(False);
  Next;
  Result := TypeAt = gttColon;
end;

// isStartOfType: what may start an element of a tuple or of a type argument
// list, `Foo<if>`, `[if: T]` and `Foo<debugger>` being none, nor
// `Foo<(debugger)>` (StartsParenthesizedOrFunctionType).
function TTypeGrammarReader.IsStartOfType: Boolean;
begin
  case TypeAt of
    gttLeftParen:
      Result := StartsParenthesizedOrFunctionType;
    gttString, gttNumber, gttBigInt, gttTrue, gttFalse, gttNull, gttThis,
    gttTypeof, gttVoid, gttNew, gttImport, gttFunction, gttLeftBrace,
    gttLeftBracket, gttLess, gttLeftShift, gttBitwiseOr,
    gttBitwiseAnd, gttStar, gttQuestion, gttNot, gttSpread, gttTemplate,
    gttTemplateHead:
      Result := True;
    gttMinus:
      Result := TypeAfter in [gttNumber, gttBigInt];
  else
    // A word, which no bracket owed stands for.
    Result := (TypeAt in WORD_TOKENS) and
      WordStartsType(FTokens.At(FPosition));
  end;
end;

// isStartOfParenthesizedOrFunctionType, from a '(': a ')', a parameter's
// start or a type's start follows it. A parameter starts with `...`, `@`, a
// private name, a binding name or a modifier word, so `(const)` starts a type
// though `(debugger)` and `(if)` do not. A '(' after it starts one when the
// one after that does, so this reads a run of them as one.
function TTypeGrammarReader.StartsParenthesizedOrFunctionType: Boolean;
var
  Start: TTypeGrammarMark;
begin
  Start := Mark;
  repeat
    Next;
  until AtEnd or (TypeAt <> gttLeftParen);
  case TypeAt of
    gttRightParen, gttSpread, gttAt, gttHash:
      Result := True;
  else
    if TypeAt in WORD_TOKENS then
      Result := WordStartsType(FTokens.At(FPosition)) or
        IsTypeModifierToken(FTokens.At(FPosition))
    else
      Result := IsStartOfType;
  end;
  Reset(Start);
end;

// Refuses a tuple's element or a type argument that starts no type, a word
// that names no binding with the message RefuseReservedName gives it.
procedure TTypeGrammarReader.ExpectStartOfType;
begin
  if IsStartOfType then
    Exit;
  RefuseReservedName;
  FailNotType;
end;

// parseType.
procedure TTypeGrammarReader.ReadType;
var
  SavedDisallow, NoPostfix, SavedAwait, SavedYield: Boolean;
begin
  // A type that is one name or literal before what closes or separates it,
  // as each argument of `Map<string, number>`: every level below would step
  // over nothing and take the name or literal alone, so this takes it here.
  // The type operators, which take an operand, and `asserts` read on.
  if TypeAfter in TYPE_CLOSING_TOKENS then
    case FCurrentType of
      gttString, gttNumber, gttBigInt, gttTrue, gttFalse, gttNull, gttVoid,
      gttTemplate:
        begin
          Next;
          Exit;
        end;
      // A keyword written with an escape that is refused reads on, to be
      // refused where its type is read.
      gttIdentifier:
        if not IsOperatorLexeme(FTokens.At(FPosition).Lexeme) and
           (ClassifyTypeStartWord(FTokens.At(FPosition)) in [tswName,
            tswEscapedFunction, tswNoTypeStart]) then
        begin
          Next;
          Exit;
        end;
    else
      ;
    end;
  Enter;
  SavedAwait := FAwaitContext;
  SavedYield := FYieldContext;
  FAwaitContext := False;
  FYieldContext := False;
  if StartsFunctionOrConstructorType then
    ReadFunctionOrConstructorType
  else
  begin
    ReadUnion;
    if not FDisallowConditional and (TypeAt = gttExtends) and
       not BreakBefore then
    begin
      Next;
      SavedDisallow := FDisallowConditional;
      FDisallowConditional := True;
      ReadType;
      FDisallowConditional := False;
      // The true branch starts a type, else TypeScript reads the '?' as a
      // postfix of the extends clause's type, and then misses its '?'. No
      // postfix follows an `infer V` (parseInferType), and none follows a
      // line break (parsePostfixTypeOrHigher), so either takes any.
      NoPostfix := (FBareInferEnd = CurrentIndex) or
        ((TypeAt = gttQuestion) and BreakBefore);
      Expect(gttQuestion, '"?"', 'after a conditional type''s extends clause');
      if not NoPostfix then
        ExpectStartOfType;
      ReadType;
      Expect(gttColon, '":"', 'after a conditional type''s true branch');
      ReadType;
      FDisallowConditional := SavedDisallow;
    end;
  end;
  FAwaitContext := SavedAwait;
  FYieldContext := SavedYield;
  Leave;
end;

// parseTypeOrTypePredicate: a type, or `x is T`. AAtTop when the run is an
// annotation, which may not be a return type: `keyof is` that ends it is the
// operator applied to a type named `is`. A function type's or a signature's
// return type is one, where TypeScript takes `x is` as a predicate's start
// whatever follows, so `() => asserts is` is a predicate whose type is
// missing, not `asserts` and its target.
procedure TTypeGrammarReader.ReadTypeOrTypePredicate(const AAtTop: Boolean);
var
  Start, Taken: TTypeGrammarMark;
begin
  if TypeAt in BINDING_TOKENS then
  begin
    Start := Mark;
    Next;
    // `keyof is` that a line break ends under ASI is a type, not a
    // predicate with its type missing.
    if IsWord(KEYWORD_IS) and not BreakBefore then
    begin
      Next;
      if AtEnd and AAtTop then
        Reset(Start)
      else
      begin
        Taken := Mark;
        Reset(Start);
        // Set before the refusals below, so an annotation that fails as a
        // predicate is read again as a type: `keyof \u0069s.B` names `is`.
        FTookPredicate := FDepth = 0;
        RefuseReservedName;
        Next;
        NextKeyword;
        Reset(Taken);
      end;
    end
    else
      Reset(Start);
  end;
  ReadType;
end;

// parseFunctionOrConstructorType.
procedure TTypeGrammarReader.ReadFunctionOrConstructorType;
var
  SavedDisallow: Boolean;
begin
  if IsWord(KEYWORD_ABSTRACT) then
    NextKeyword;
  if TypeAt = gttNew then
    Next
  else if IsEscapedWord(KEYWORD_NEW) then
    FailEscapedKeyword;
  if TypeAt = gttLess then
    ReadTypeParameters;
  if TypeAt <> gttLeftParen then
    FailExpected('"("', 'to open a function type''s parameters');
  ReadParameters(gttRightParen);
  Expect(gttArrow, '"=>"', 'after a function type''s parameters');
  SavedDisallow := FDisallowConditional;
  FDisallowConditional := False;
  ReadTypeOrTypePredicate;
  FDisallowConditional := SavedDisallow;
end;

// parseUnionTypeOrHigher. TypeScript reports a function type after a '|'
// without parentheses, and reads it whole; so does this, without the report.
procedure TTypeGrammarReader.ReadUnion;
begin
  if TypeAt = gttBitwiseOr then
  begin
    Next;
    if StartsFunctionOrConstructorType then
      ReadFunctionOrConstructorType
    else
      ReadIntersection;
  end
  else
    ReadIntersection;
  while TypeAt = gttBitwiseOr do
  begin
    Next;
    if StartsFunctionOrConstructorType then
      ReadFunctionOrConstructorType
    else
      ReadIntersection;
  end;
end;

procedure TTypeGrammarReader.ReadIntersection;
begin
  if TypeAt = gttBitwiseAnd then
  begin
    Next;
    if StartsFunctionOrConstructorType then
      ReadFunctionOrConstructorType
    else
      ReadTypeOperator;
  end
  else
    ReadTypeOperator;
  while TypeAt = gttBitwiseAnd do
  begin
    Next;
    if StartsFunctionOrConstructorType then
      ReadFunctionOrConstructorType
    else
      ReadTypeOperator;
  end;
end;

// parseTypeOperatorOrHigher.
procedure TTypeGrammarReader.ReadTypeOperator;
var
  SavedDisallow: Boolean;
  Token: TGocciaToken;
begin
  if FCurrentType = gttIdentifier then
  begin
    Token := FTokens.At(FPosition);
    if SameWord(Token.Lexeme, KEYWORD_KEYOF) or
       SameWord(Token.Lexeme, KEYWORD_UNIQUE) or
       SameWord(Token.Lexeme, KEYWORD_READONLY) then
    begin
      Enter;
      NextKeyword;
      ReadTypeOperator;
      Leave;
      Exit;
    end;
    if SameWord(Token.Lexeme, KEYWORD_INFER) then
    begin
      ReadInferType;
      Exit;
    end;
  end;
  SavedDisallow := FDisallowConditional;
  FDisallowConditional := False;
  ReadPostfixType;
  FDisallowConditional := SavedDisallow;
end;

// parseInferType, with tryParseConstraintOfInferType: the constraint stays
// `infer U extends C` only inside an extends clause or when no '?' follows,
// else the `extends` starts a conditional type.
procedure TTypeGrammarReader.ReadInferType;
var
  BeforeExtends: TTypeGrammarMark;
  SavedDisallow: Boolean;
begin
  NextKeyword;
  if not (TypeAt in BINDING_TOKENS) then
    FailExpected('a name', 'after "infer"');
  NextName;
  if TypeAt <> gttExtends then
  begin
    FBareInferEnd := CurrentIndex;
    Exit;
  end;
  BeforeExtends := Mark;
  Next;
  SavedDisallow := FDisallowConditional;
  FDisallowConditional := True;
  ReadType;
  FDisallowConditional := SavedDisallow;
  if not FDisallowConditional and (TypeAt = gttQuestion) then
  begin
    Reset(BeforeExtends);
    FBareInferEnd := CurrentIndex;
  end;
end;

// parsePostfixTypeOrHigher. A postfix '?' is a JSDoc type, refused, except
// the optional element of a tuple, which ReadTupleType reads.
procedure TTypeGrammarReader.ReadPostfixType;
begin
  ReadNonArrayType;
  while (TypeAt in [gttNot, gttLeftBracket]) and not BreakBefore do
    case TypeAt of
      gttNot:
        Next;
      gttLeftBracket:
        begin
          Next;
          // An index starts a type, else the brackets make an array type
          // (parsePostfixTypeOrHigher), which then needs its ']'.
          if TypeAt <> gttRightBracket then
          begin
            ExpectStartOfType;
            ReadType;
          end;
          Expect(gttRightBracket, '"]"',
            'to close an indexed access type');
        end;
    else
      Break;
    end;
end;

// parseNonArrayType.
procedure TTypeGrammarReader.ReadNonArrayType;
var
  Start: TTypeGrammarMark;
begin
  case TypeAt of
    gttString, gttNumber, gttBigInt, gttTrue, gttFalse, gttNull, gttTemplate,
    gttVoid:
      Next;
    gttMinus:
      begin
        if not (TypeAfter in [gttNumber, gttBigInt]) then
          FailNotType;
        Next;
        Next;
      end;
    gttThis:
      begin
        Next;
        if IsWord(KEYWORD_IS) and not BreakBefore then
        begin
          NextKeyword;
          ReadType;
        end;
      end;
    gttTypeof:
      if TypeAfter = gttImport then
        ReadImportType
      else
        ReadTypeQuery;
    gttLeftBrace:
      if StartsMappedType then
        ReadMappedType
      else
        ReadObjectType;
    gttLeftBracket:
      ReadTupleType;
    gttLeftParen:
      ReadParenthesizedType;
    gttImport:
      ReadImportType;
    gttTemplateHead:
      ReadTemplateType;
    // Without a '(' after it, `function` is a name alone, with no '.' and no
    // type arguments after it (parseJSDocFunctionType).
    gttFunction:
      if TypeAfter = gttLeftParen then
        FailNotType(SSuggestJSDocType)
      else
        Next;
    gttStar, gttStarAssign, gttQuestion, gttNullishCoalescing, gttNot:
      FailNotType(SSuggestJSDocType);
  else
    if TypeAt = gttIdentifier then
      case ClassifyTypeStartWord(FTokens.At(FPosition)) of
        tswEscapedPredefinedType:
          if TypeAfter <> gttDot then
            FailEscapedKeyword;
        tswEscapedTypeKeyword:
          FailEscapedKeyword;
        tswEscapedFunction:
          begin
            Next;
            Exit;
          end;
      else
        ;
      end;
    if IsWord(KEYWORD_ASSERTS) then
    begin
      Start := Mark;
      Next;
      if (TypeAt in WORD_TOKENS) and not BreakBefore then
      begin
        // parseAssertsTypePredicate
        Reset(Start);
        NextKeyword;
        if TypeAt = gttThis then
          Next
        else if TypeAt in BINDING_TOKENS then
          NextName
        else
          FailExpected('a parameter name', 'after "asserts"');
        if IsWord(KEYWORD_IS) then
        begin
          NextKeyword;
          ReadType;
        end;
        Exit;
      end;
      Reset(Start);
    end;
    ReadTypeReference;
  end;
end;

// parseTypeReference: a name, its qualified parts, and its type arguments. A
// predefined type keyword takes none.
procedure TTypeGrammarReader.ReadTypeReference;
var
  Predefined, ArgumentsAfterBreak: Boolean;
begin
  // Only the heritage clause's own name takes its arguments after a break;
  // the types inside them follow the usual rule.
  ArgumentsAfterBreak := FArgumentsAfterBreak;
  FArgumentsAfterBreak := False;
  if not (TypeAt in WORD_TOKENS) then
    FailNotType;
  Predefined := False;
  if TypeAt = gttIdentifier then
    Predefined := IsPredefinedTypeLexeme(FTokens.At(FPosition).Lexeme);
  Next;
  if Predefined and (TypeAt <> gttDot) then
    Exit;
  ReadEntityNameTail;
  if (TypeAt in [gttLess, gttLeftShift]) and
     (ArgumentsAfterBreak or not BreakBefore) then
    ReadTypeArguments;
end;

// The `.b.c` after an entity name's first word. A private name ends none,
// a type query's included, `typeof this.#a`: TypeScript's parser reads only
// a name after the '.' (parseEntityName), where it refuses a private one
// (TS1003), and the run would be erased with the code after it.
procedure TTypeGrammarReader.ReadEntityNameTail;
begin
  while TypeAt = gttDot do
  begin
    Next;
    // Under ASI a '.' that ends a line names no member when the next line
    // starts a statement of its own, `typeof shapes.` / `let unit = 2`: the
    // collector ends the run after the '.'.
    if AtEnd and BreakBefore then
      Exit;
    if (TypeAt = gttHash) and (TypeAfter in WORD_TOKENS) then
    begin
      if not FTakesPrivateName then
        FailPrivateName(CurrentIndex);
      if FPrivateNameAt < 0 then
        FPrivateNameAt := CurrentIndex;
      Next;
    end;
    if not (TypeAt in WORD_TOKENS) then
      FailExpected('a name', 'after "."');
    Next;
  end;
end;

// `typeof a.#b`, a private name in an entity name, at its '#' (TS1003).
procedure TTypeGrammarReader.FailPrivateName(const AHashIndex: Integer);
begin
  FPosition := AHashIndex;
  FOwedGreater := 0;
  FOwedLess := 0;
  FOwedAssign := False;
  Sync;
  Fail(Format('Unexpected private name "#%s" after "."',
    [FTokens.At(AHashIndex + 1).Lexeme]), SSuggestPrivateNameInType);
end;

// A type argument list, from its '<' or '<<'.
procedure TTypeGrammarReader.ReadTypeArguments;
var
  Pushed: Boolean;
  Open, PrivateBefore: Integer;
begin
  // A list read inside an expression is put on a stack, so that when a look
  // ahead from a '<' before it fails, each list it was reading is known to
  // fail too (TryReadExpressionTypeArguments). One that a failure does not
  // reach is taken off below. One that reads is kept as read, since what
  // follows it may still make it none (ReadOnce).
  Open := FPosition;
  PrivateBefore := FPrivateNameAt;
  FPrivateNameAt := -1;
  Pushed := (FExpressionDepth > 0) and (FCurrentType = gttLess) and
    (FOwedGreater = 0) and (FOwedLess = 0) and not FOwedAssign and
    not FDisallowConditional;
  if Pushed then
  begin
    if WasRead(Open,
         PieceKey(tgpTypeArguments, False, False, FInDecorator)) then
    begin
      if PrivateBefore >= 0 then
        FPrivateNameAt := PrivateBefore;
      Exit;
    end;
    if FArgumentStartCount >= Length(FScratch^.ArgumentStarts) then
      SetLength(FScratch^.ArgumentStarts, FArgumentStartCount * 2 + 8);
    FScratch^.ArgumentStarts[FArgumentStartCount] := FPosition;
    Inc(FArgumentStartCount);
  end;
  ExpectLess;
  repeat
    ExpectStartOfType;
    ReadType;
    if TypeAt <> gttComma then
      Break;
    Next;
    // A trailing comma, `Wrap<T,>`.
  until TypeAt in CLOSING_ANGLE_TOKENS;
  if not (TypeAt in CLOSING_ANGLE_TOKENS) then
    FailAfterType;
  ExpectGreater('to close a type argument list');
  if Pushed then
  begin
    Dec(FArgumentStartCount);
    RememberRead(Open, PieceKey(tgpTypeArguments, False, False, FInDecorator),
      nil);
  end;
  if PrivateBefore >= 0 then
    FPrivateNameAt := PrivateBefore;
end;

// parseTypeQuery: `typeof` and an entity name, with type arguments after it
// from a '<' alone.
procedure TTypeGrammarReader.ReadTypeQuery;
begin
  Next;
  // `typeof import` is an import type, however `import` is written.
  if IsEscapedWord(KEYWORD_IMPORT) then
    FailEscapedKeyword;
  if not (TypeAt in WORD_TOKENS) then
    FailExpected('a name', 'after "typeof"');
  Next;
  ReadEntityNameTail;
  if (TypeAt = gttLess) and not BreakBefore then
    ReadTypeArguments;
end;

// parseImportType: `import("m")`, with `typeof` before it, attributes after
// its specifier, a qualified name and type arguments after it.
procedure TTypeGrammarReader.ReadImportType;
begin
  if TypeAt = gttTypeof then
    Next;
  Expect(gttImport, '"import"', 'here');
  Expect(gttLeftParen, '"("', 'after "import"');
  ReadType;
  if TypeAt = gttComma then
  begin
    Next;
    Expect(gttLeftBrace, '"{"', 'to open an import type''s attributes');
    // An escaped `with` lexes as a name; NextKeyword refuses it as it
    // refuses an escaped `assert`.
    if (TypeAt = gttWith) or IsEscapedWord(KEYWORD_WITH) or
       IsWord(KEYWORD_ASSERT) then
      NextKeyword
    else
      FailExpected('"with"', 'in an import type''s attributes');
    Expect(gttColon, '":"', 'after "with"');
    Expect(gttLeftBrace, '"{"', 'to open an import type''s attributes');
    while TypeAt <> gttRightBrace do
    begin
      if not ((TypeAt in WORD_TOKENS) or (TypeAt = gttString)) then
        FailExpected('an attribute name', 'in an import type');
      Next;
      Expect(gttColon, '":"', 'after an import attribute''s name');
      Expect(gttString, 'a string', 'as an import attribute''s value');
      if TypeAt = gttComma then
        Next
      else if TypeAt <> gttRightBrace then
        FailExpected('","', 'after an import attribute');
    end;
    Next;
    if TypeAt = gttComma then
      Next;
    Expect(gttRightBrace, '"}"', 'to close an import type''s attributes');
  end;
  Expect(gttRightParen, '")"', 'to close an import type''s specifier');
  if TypeAt = gttDot then
  begin
    Next;
    if not (TypeAt in WORD_TOKENS) then
      FailExpected('a name', 'after "."');
    Next;
    ReadEntityNameTail;
  end;
  if (TypeAt in [gttLess, gttLeftShift]) and not BreakBefore then
    ReadTypeArguments;
end;

// parseTemplateType: each substitution holds a type and ends at its '}',
// which the lexer gives as a token of its own before the template's next
// span.
procedure TTypeGrammarReader.ReadTemplateType;
begin
  Next;
  repeat
    ReadType;
    if TypeAt <> gttRightBrace then
      FailAfterType;
    Next;
    case TypeAt of
      gttTemplateMiddle:
        Next;
      gttTemplateTail:
        begin
          Next;
          Exit;
        end;
    else
      FailExpected('the rest of the template', 'after its substitution');
    end;
  until False;
end;

// parseTupleType. An element may be named, `[key?: A]`, be a rest element,
// `...T`, or end in '?', `[A?]`, which makes it optional.
procedure TTypeGrammarReader.ReadTupleType;
begin
  Next;
  while TypeAt <> gttRightBracket do
  begin
    ExpectStartOfType;
    if IsTupleElementName then
    begin
      // After a `...` a label is any word, however written, as the `...`
      // already starts a type. Without one it is any word that starts a
      // type, the reserved ones however written, or a name.
      if TypeAt = gttSpread then
      begin
        Next;
        Next;
      end
      else if IsEscapedTypeStartWord then
        Next
      else
        NextName;
      if TypeAt = gttQuestion then
        Next;
      Next;
    end;
    if TypeAt = gttSpread then
      Next;
    ReadType;
    if (TypeAt = gttQuestion) and not BreakBefore then
      Next;
    if TypeAt = gttComma then
      Next
    else if TypeAt <> gttRightBracket then
      FailAfterType;
  end;
  Next;
end;

procedure TTypeGrammarReader.ReadParenthesizedType;
begin
  Next;
  ReadType;
  if TypeAt <> gttRightParen then
    FailAfterType;
  Next;
end;

// parseTypeLiteral: an object type's members, up to its '}'.
procedure TTypeGrammarReader.ReadObjectType;
begin
  Enter;
  Next;
  while TypeAt <> gttRightBrace do
  begin
    if AtEnd then
      FailExpected('"}"', 'to close an object type');
    ReadTypeMember;
  end;
  Next;
  Leave;
end;

// parseMappedType: `{ -readonly [K in T as U]-?: V; }`. Members after it are
// read as an object type's, as TypeScript reads them. After a `+` or `-` the
// key is any word, however written, as TypeScript's parser reads it
// (parseMappedTypeParameter after isStartOfMappedType's sign); without one it
// is a binding name.
procedure TTypeGrammarReader.ReadMappedType;
var
  Signed: Boolean;
begin
  Enter;
  Next;
  Signed := TypeAt in [gttPlus, gttMinus];
  if Signed then
    Next;
  if IsWord(KEYWORD_READONLY) then
    NextKeyword;
  Expect(gttLeftBracket, '"["', 'to open a mapped type''s key');
  if Signed and (TypeAt in WORD_TOKENS) then
    Next
  else
  begin
    if not (TypeAt in BINDING_TOKENS) then
      FailExpected('a name', 'as a mapped type''s key');
    NextName;
  end;
  Expect(gttIn, '"in"', 'after a mapped type''s key');
  ReadType;
  if TypeAt = gttAs then
  begin
    Next;
    ReadType;
  end;
  if TypeAt <> gttRightBracket then
    FailAfterType;
  Next;
  if TypeAt in [gttPlus, gttMinus] then
  begin
    Next;
    Expect(gttQuestion, '"?"', 'after "+" or "-"');
  end
  else if TypeAt = gttQuestion then
    Next;
  if TypeAt = gttColon then
  begin
    Next;
    ReadType;
  end;
  if TypeAt = gttSemicolon then
    Next
  else if not ((TypeAt = gttRightBrace) or AtEnd or BreakBefore) then
    FailAfterType;
  while TypeAt <> gttRightBrace do
  begin
    if AtEnd then
      FailExpected('"}"', 'to close a mapped type');
    ReadTypeMember;
  end;
  Next;
  Leave;
end;

// parseTypeMember.
procedure TTypeGrammarReader.ReadTypeMember;
var
  Start: TTypeGrammarMark;
  Name: Integer;
begin
  if TypeAt in [gttLeftParen, gttLess] then
  begin
    ReadSignature(True);
    ReadMemberEnd(-1);
    Exit;
  end;
  if ((TypeAt = gttNew) or IsEscapedWord(KEYWORD_NEW)) and
     (TypeAfter in [gttLeftParen, gttLess]) then
  begin
    NextKeyword;
    ReadSignature(True);
    ReadMemberEnd(-1);
    Exit;
  end;
  if IsModifierWord then
    RefuseNoTypeMemberStart;
  SkipModifiers;
  // An accessor, when what follows `get` or `set` can name it.
  if IsWord(KEYWORD_GET) or IsWord(KEYWORD_SET) then
  begin
    Start := Mark;
    Next;
    if (TypeAt = gttLeftBracket) or IsLiteralPropertyName(TypeAt) then
    begin
      Reset(Start);
      NextKeyword;
      Name := CurrentIndex;
      ReadPropertyName;
      ReadSignature(False);
      if TypeAt = gttLeftBrace then
        FailNotType(SSuggestAccessorBodyInType);
      ReadMemberEnd(Name);
      Exit;
    end;
    Reset(Start);
  end;
  if (TypeAt = gttLeftBracket) and IsUnambiguouslyIndexSignature then
  begin
    ReadIndexSignature;
    ReadMemberEnd(-1);
    Exit;
  end;
  // parsePropertyOrMethodSignature
  Name := CurrentIndex;
  ReadPropertyName;
  if TypeAt = gttQuestion then
    Next;
  if TypeAt in [gttLeftParen, gttLess] then
    ReadSignature(True)
  else
  begin
    if TypeAt = gttColon then
    begin
      Next;
      ReadType;
    end;
    if TypeAt = gttAssign then
      RefuseInitializer;
  end;
  ReadMemberEnd(Name);
end;

// isTypeMemberStart, for a member that starts with a modifier word.
// TypeScript steps over every modifier word there, whatever follows it, and
// over one name, and reads a member only where a '(', '<', '?', ':', ',' or
// the member's end follows: `{ public get a(): T }` is no member, though
// `{ get a(): T }` and `{ public get(): T }` are. A member that starts inside
// a run already read reaches the same end and the same answer, so words on
// lines of their own, each a member, are read once.
procedure TTypeGrammarReader.RefuseNoTypeMemberStart;
var
  Start: TTypeGrammarMark;
  From, RunEnd: Integer;
begin
  From := CurrentIndex;
  if (From >= FMemberRunFrom) and (From < FMemberRunEnd) then
    Exit;
  Start := Mark;
  while not AtEnd and IsModifierWord do
    Next;
  RunEnd := CurrentIndex;
  // isLiteralPropertyName takes a private name too: `{ public #a: T }`.
  if (TypeAt = gttHash) and (TypeAfter in WORD_TOKENS) then
    Next;
  if not AtEnd and IsLiteralPropertyName(TypeAt) then
    Next
  else if TypeAt = gttLeftBracket then
  begin
    Reset(Start);
    FMemberRunFrom := From;
    FMemberRunEnd := RunEnd;
    Exit;
  end;
  if AtEnd or BreakBefore or (TypeAt in [gttLeftParen, gttLess, gttQuestion,
     gttColon, gttComma, gttSemicolon, gttRightBrace]) then
  begin
    Reset(Start);
    FMemberRunFrom := From;
    FMemberRunEnd := RunEnd;
    Exit;
  end;
  Fail(Format('Unexpected %s after the member "%s"',
    [DescribeUnexpected(CurrentIndex), FTokens[CurrentIndex - 1].Lexeme]),
    SSuggestCodeAfterType);
end;

// A signature's type parameters, parameters and return type: a call or
// construct signature's and a method signature's (AIsType), or an accessor's.
// A '=>' where the ':' goes is TypeScript's error too.
procedure TTypeGrammarReader.ReadSignature(const AIsType: Boolean);
var
  SavedDisallow: Boolean;
begin
  if TypeAt = gttLess then
    ReadTypeParameters;
  if TypeAt <> gttLeftParen then
    FailExpected('"("', 'to open a signature''s parameters');
  ReadParameters(gttRightParen);
  if TypeAt = gttColon then
  begin
    Next;
    SavedDisallow := FDisallowConditional;
    FDisallowConditional := False;
    ReadTypeOrTypePredicate;
    FDisallowConditional := SavedDisallow;
  end
  else if AIsType and (TypeAt = gttArrow) then
    FailExpected('":"', 'before a signature''s return type');
end;

// parseIndexSignatureDeclaration: `[key: string]: T`.
procedure TTypeGrammarReader.ReadIndexSignature;
begin
  ReadParameters(gttRightBracket);
  if TypeAt = gttColon then
  begin
    Next;
    ReadType;
  end;
end;

// Whether a run kept a verdict on the key at the source offset AOffset that is
// still one, and which. A look can give the tokens after a key back, and with
// them the verdicts on the keys around it alone: were the others dropped too, a
// nest of types deeper than the nesting limit would be read again from each
// level past it.
function TTypeGrammarReader.KnowsKey(const AOffset: Integer;
  out AReading: TGocciaKeyReading): Boolean;
var
  Holds: Boolean;
  Known: TGocciaLookKeyVerdict;
begin
  AReading := krFails;
  if Assigned(FScratch^.Verdicts) then
  begin
    Result := FScratch^.Verdicts.TryGetValue(AOffset, Holds);
    if Result and Holds then
      AReading := krHolds;
    Exit;
  end;
  Result := FScratch^.LookVerdicts.TryGetValue(AOffset, Known) and
    (FTokens.KeptSince(Known.Stamp) >= Known.EndIndex);
  if Result then
    AReading := Known.Reading;
end;

// Keeps the verdict on the key whose '[' is at AIndex. The tokens up to its ']'
// decided it, as no read passes a closer that is not its own.
procedure TTypeGrammarReader.KeepKey(const AIndex: Integer;
  const AReading: TGocciaKeyReading);
var
  Offset: Integer;
  Known: TGocciaLookKeyVerdict;
begin
  Offset := FTokens.At(AIndex).StartOffset;
  if Assigned(FScratch^.Verdicts) then
  begin
    FScratch^.Verdicts.AddOrSetValue(Offset, AReading = krHolds);
    Exit;
  end;
  Known.Reading := AReading;
  Known.EndIndex := Min(GroupEndAt(AIndex), FEnd);
  Known.Stamp := FTokens.TruncationStamp;
  FScratch^.LookVerdicts.AddOrSetValue(Offset, Known);
end;

// A computed property name, `[Symbol.iterator]`, with the expression in it. One
// a run of TypeKeyExpressionAccepts or of a look has a verdict for is not read
// again. A look's run that goes too deep leaves the innermost key it was in for
// SettleDeepKeys to read on its own, or keeps that all of them are too deep.
procedure TTypeGrammarReader.SkipComputedName;
var
  Start, After: Integer;
  Reading: TGocciaKeyReading;
begin
  if FAmbient then
  begin
    ReadComputedName;
    Exit;
  end;
  // A pattern's key in an async or a generator function's parameters is read
  // in their context, which a verdict does not name.
  if not (Assigned(FScratch^.Verdicts) or
     Assigned(FScratch^.LookVerdicts)) or FAwaitContext or FYieldContext then
  begin
    SkipComputedNameExpression;
    Exit;
  end;
  if not FGroupEndsKnown then
    ComputeGroupEnds;
  // A key read before, in this run or an earlier one, is not read again.
  Start := FPosition;
  if KnowsKey(FTokens.At(Start).StartOffset, Reading) then
  begin
    if Reading = krFails then
      FailInExpression;
    if Reading = krTooDeep then
    begin
      FHoldsDeepKey := True;
      raise ETypeGrammarTooDeep.Create('');
    end;
    After := GroupEndAt(FPosition);
    if (After > FPosition + 1) and (After <= FEnd) and
       (FTokens.At(After - 1).TokenType = gttRightBracket) then
    begin
      FPosition := After;
      Sync;
      Exit;
    end;
  end;
  try
    SkipComputedNameExpression;
  except
    on ETypeGrammarFault do
    begin
      KeepKey(Start, krFails);
      raise;
    end;
    on ETypeGrammarTooDeep do
    begin
      if FHoldsDeepKey then
        KeepKey(Start, krTooDeep)
      else if (FDeepKey < 0) and (FDepth > READER_NESTING_DEPTH) then
        FDeepKey := Start;
      raise;
    end;
  end;
  KeepKey(Start, krHolds);
end;

procedure TTypeGrammarReader.SkipComputedNameExpression;
var
  Start: Integer;
begin
  Start := FPosition;
  Next;
  RefuseNonExpressionStart;
  RefuseIncompleteComputedName;
  FPosition := Start;
  Sync;
  ReadHoldingNoStatementEnd(tgpBracketed, '"]"',
    'after a computed property name');
end;

// Reads an expression in the type, from the '[' or the '=' before it. What it
// reads to its end holds no ';' that ends a statement. Where it fails, or nests
// too deep to be read, the tokens up to there, or the rest of the brackets
// around it, are looked through for such a ';', which is then what is reported.
// The look of the outermost expression covers the names and defaults nested in
// it, so each token is looked at once.
procedure TTypeGrammarReader.ReadHoldingNoStatementEnd(
  const APiece: TTypeGrammarPiece; const AWhat, AWhere: string);
var
  Start, Last: Integer;
begin
  if FExpressionDepth > 0 then
  begin
    ReadExpressionInType(APiece);
    Exit;
  end;
  Start := CurrentIndex;
  try
    ReadExpressionInType(APiece);
  except
    on E: ETypeGrammarFault do
    begin
      RefuseStatementEnd(Start + 1, Min(E.TokenIndex + 1, FEnd), AWhat, AWhere);
      raise;
    end;
    on ETypeGrammarTooDeep do
    begin
      if not FGroupEndsKnown then
        ComputeGroupEnds;
      Last := Start + 1;
      while (Last < FEnd) and not (FTokens.At(Last).TokenType in
            [gttRightParen, gttRightBracket, gttRightBrace]) do
        if PairedEnd(Last) > 0 then
          Last := PairedEnd(Last)
        else
          Inc(Last);
      RefuseStatementEnd(Start + 1, Last, AWhat, AWhere);
      raise;
    end;
  end;
  if (APiece = tgpDefault) and (TypeAt = gttSemicolon) then
    FailExpected(AWhat, AWhere);
end;

// A computed property name in an ambient declaration: TypeScript's checker
// requires one in an interface, an object type or an ambient class to have a literal
// or a `unique symbol` type (TS1166, TS1169, TS1170), which a string, a
// number, a template with no substitution or a name and its members read by
// '.' or by '[' and a string or a number has, `[Symbol.iterator]`. Anything
// else, `[f()]` among them, is code that would be erased with the
// declaration, and is refused where it stands.
procedure TTypeGrammarReader.ReadComputedName;

  procedure Refuse;
  begin
    if AtEnd then
      FailExpected('"]"', 'after a computed property name');
    Fail(Format('Unexpected %s in a computed property name',
      [DescribeUnexpected(CurrentIndex)]), SSuggestComputedNameInDeclaration);
  end;

begin
  Next;
  if TypeAt in [gttString, gttNumber, gttTemplate] then
    Next
  // A negative number, `[-1]`, which TypeScript takes as a literal name.
  else if (TypeAt = gttMinus) and (TypeAfter = gttNumber) then
  begin
    Next;
    Next;
  end
  // A name, `[from]` among them: every binding identifier, as TypeScript's
  // parser takes it; a reserved word, `[enum]`, stays refused.
  else if TypeAt in BINDING_TOKENS then
  begin
    NextName;
    while True do
      if (TypeAt = gttDot) and (TypeAfter in WORD_TOKENS) then
      begin
        Next;
        Next;
      end
      else if (TypeAt = gttLeftBracket) and
        (TypeAfter in [gttString, gttNumber]) and
        (CurrentIndex + 2 < FEnd) and
        (FTokens.At(CurrentIndex + 2).TokenType = gttRightBracket) then
      begin
        Next;
        Next;
        Next;
      end
      else
        Break;
  end
  else
    Refuse;
  if TypeAt <> gttRightBracket then
    Refuse;
  Next;
end;

procedure TTypeGrammarReader.ReadPropertyName;
begin
  if IsLiteralPropertyName(TypeAt) then
    Next
  else if TypeAt = gttLeftBracket then
    SkipComputedName
  else if (TypeAt = gttHash) and (TypeAfter in WORD_TOKENS) then
  begin
    Next;
    Next;
  end
  else if AtEnd then
    FailExpected('"}"', 'to close an object type')
  else
    FailExpected('a member', 'in an object type');
end;

// parseTypeMemberSemicolon: a ',' or ';', or a line break or the '}' before
// the next member. AName is the member's name, or -1 for a signature.
procedure TTypeGrammarReader.ReadMemberEnd(const AName: Integer);
begin
  if TypeAt in [gttComma, gttSemicolon] then
  begin
    Next;
    Exit;
  end;
  if (TypeAt = gttRightBrace) or AtEnd or BreakBefore then
    Exit;
  if (AName >= 0) and (AName = FPosition - 1) then
    Fail(Format('Unexpected %s after the member "%s"',
      [DescribeUnexpected(CurrentIndex), FTokens[AName].Lexeme]), SSuggestCodeAfterType);
  FailAfterType;
end;

// A type parameter's constraint that TypeScript reads as an expression
// (StartsExpressionConstraint). In every other place a type reference's name
// may be any word.
procedure TTypeGrammarReader.RefuseExpressionConstraint;
begin
  if AtEnd or (FOwedGreater > 0) or (FOwedLess > 0) or FOwedAssign or
     not StartsExpressionConstraint(FTokens.At(FPosition)) then
    Exit;
  if TypeAt = gttIdentifier then
    FailEscapedKeyword;
  FailExpected('a type', 'after "extends"');
end;

// parseTypeParameters: `<const T extends U = V, in out W>`.
procedure TTypeGrammarReader.ReadTypeParameters(const AAllowEmpty: Boolean);
begin
  Next;
  repeat
    // TS1098; after a ',' a '>' ends the loop below.
    if TypeAt = gttGreater then
    begin
      if AAllowEmpty then
        Break;
      Fail('A type parameter list cannot be empty',
        SSuggestEmptyTypeParameterList);
    end;
    // A type parameter starts with `in`, `const` or a name (isListElement),
    // so another reserved word is no modifier here: `<export T>` is refused.
    if not (TypeAt in [gttIn, gttConst] + BINDING_TOKENS) then
      FailExpected('a type parameter''s name', 'here');
    SkipModifiers(True, True);
    if not (TypeAt in BINDING_TOKENS) then
      FailExpected('a type parameter''s name', 'here');
    NextName;
    if TypeAt = gttExtends then
    begin
      Next;
      RefuseExpressionConstraint;
      ReadType;
    end;
    if TypeAt = gttAssign then
    begin
      Next;
      ReadType;
    end;
    if TypeAt <> gttComma then
      Break;
    Next;
  until TypeAt = gttGreater;
  if TypeAt <> gttGreater then
    FailAfterType;
  ExpectGreater('to close a type parameter list');
end;

// parseParameters for a type, from its '(' (or an index signature's '['), up
// to and past ACloser.
procedure TTypeGrammarReader.ReadParameters(const ACloser: TGocciaTokenType);
var
  Typed: Boolean;
begin
  Next;
  while TypeAt <> ACloser do
  begin
    Typed := ReadParameter(ACloser = gttRightParen);
    if TypeAt = gttComma then
      Next
    else if TypeAt = ACloser then
      Break
    else if Typed then
      FailAfterType
    else
      FailExpected('","', 'after a parameter');
  end;
  Next;
end;

// parseParameterWorker, without the initializer it would erase. Whether the
// parameter ends with its type. AInParentheses is False for an index
// signature's parameter, where an escaped `this` is no `this` parameter and
// TypeScript refuses it (TS1260).
function TTypeGrammarReader.ReadParameter(
  const AInParentheses: Boolean): Boolean;
var
  Start: TTypeGrammarMark;
  First: Integer;
begin
  Result := False;
  if TypeAt = gttAt then
    FailNotType(SSuggestDecoratorInType);
  Start := Mark;
  First := CurrentIndex;
  SkipModifiers;
  if (TypeAt = gttThis) or
     (AInParentheses and IsEscapedWord(KEYWORD_THIS)) then
  begin
    // TS1433, which TypeScript's parser reports at the first modifier.
    if CurrentIndex <> First then
    begin
      Reset(Start);
      Fail(Format('A modifier cannot be applied to a "this" parameter, ' +
        'found %s', [Describe(CurrentIndex)]), SSuggestModifierOnThisParameter);
    end;
    Next;
    if TypeAt = gttColon then
    begin
      Next;
      ReadType;
      Result := True;
    end;
    Exit;
  end;
  if TypeAt = gttSpread then
    Next;
  ReadBindingName;
  if TypeAt = gttQuestion then
    Next;
  if TypeAt = gttColon then
  begin
    Next;
    ReadType;
    Result := True;
  end;
  if TypeAt = gttAssign then
  begin
    ReadDefault;
    Result := False;
  end;
end;

// Refuses a ';' that would end a statement in the expression of a default or a
// computed property name, from AFrom up to, not including, ATo.
procedure TTypeGrammarReader.RefuseStatementEnd(const AFrom, ATo: Integer;
  const AWhat, AWhere: string);
var
  Index, Depth: Integer;
begin
  Index := FindStatementEnd(FTokens, AFrom, ATo, Depth);
  if Index < 0 then
    Exit;
  FPosition := Index;
  Sync;
  if Depth <= 0 then
    FailExpected(AWhat, AWhere);
  Fail('Unexpected ";" in an expression inside a type',
    SSuggestNotTypeSyntax);
end;

// parseIdentifierOrPattern.
procedure TTypeGrammarReader.ReadBindingName;
begin
  if TypeAt in [gttLeftBracket, gttLeftBrace] then
    ReadBindingPattern
  else if TypeAt in BINDING_TOKENS then
    NextName
  else
    FailExpected('a parameter name', 'here');
end;

// An object or array binding pattern, without the defaults it would erase.
procedure TTypeGrammarReader.ReadBindingPattern;
var
  Shorthand: Boolean;

  // An ambient variable's default runs nothing, so it is a value an ambient
  // initializer may be, `declare const { a = 1 }: T`. TypeScript's checker
  // takes any expression there; code would never run, so it is refused, as
  // in an ambient initializer. A parameter's default is ReadDefault's.
  procedure ReadBindingDefault;
  begin
    if FAmbientBindings then
    begin
      Next;
      ReadAmbientValue;
    end
    else
      ReadDefault;
  end;

begin
  Enter;
  if TypeAt = gttLeftBrace then
  begin
    Next;
    while TypeAt <> gttRightBrace do
    begin
      if TypeAt = gttSpread then
        Next;
      Shorthand := TypeAt in BINDING_TOKENS;
      if Shorthand and not (TypeAfter = gttColon) then
        NextName
      else if IsLiteralPropertyName(TypeAt) then
        Next
      else if TypeAt = gttLeftBracket then
        SkipComputedName
      else
        FailExpected('a property name', 'in a binding pattern');
      if not Shorthand or (TypeAt = gttColon) then
      begin
        Expect(gttColon, '":"', 'after a binding pattern''s property name');
        ReadBindingName;
      end;
      if TypeAt = gttAssign then
        ReadBindingDefault;
      if TypeAt = gttComma then
        Next
      else if TypeAt <> gttRightBrace then
        FailExpected('"}"', 'to close a binding pattern');
    end;
    Next;
  end
  else
  begin
    Next;
    while TypeAt <> gttRightBracket do
    begin
      if TypeAt = gttComma then
      begin
        Next;
        Continue;
      end;
      if TypeAt = gttSpread then
        Next;
      ReadBindingName;
      if TypeAt = gttAssign then
        ReadBindingDefault;
      if TypeAt = gttComma then
        Next
      else if TypeAt <> gttRightBracket then
        FailExpected('"]"', 'to close a binding pattern');
    end;
    Next;
  end;
  Leave;
end;

procedure TTypeGrammarReader.RefuseInitializer;
begin
  Fail(Format('%s is not valid type syntax', [Describe(CurrentIndex)]),
    SSuggestInitializerInType);
end;

// A parameter's default, `(x = a / b) => T`, and the expression in it.
procedure TTypeGrammarReader.ReadDefault;
var
  Start: Integer;
begin
  // An ambient declaration's parameter: TypeScript's checker refuses the
  // default (TS2371).
  if FAmbient then
    Fail('A parameter of an ambient declaration takes no default',
      SSuggestAmbientParameterDefault);
  Start := CurrentIndex;
  ReadHoldingNoStatementEnd(tgpDefault, '","', 'after a default');
  // A default inside an expression, an arrow function's parameter's, is that
  // expression's.
  if FExpressionDepth > 0 then
    Exit;
  if not AtEnd and not (TypeAt in [gttComma, gttRightParen, gttRightBracket,
     gttRightBrace]) then
    FailInExpression;
  RecordDefault(Start);
end;

// Keeps where the default whose '=' is the token at AStart ends.
procedure TTypeGrammarReader.RecordDefault(const AStart: Integer);
var
  Index: Integer;
begin
  Index := FScratch^.DefaultCount;
  if Index >= Length(FScratch^.Defaults) then
    SetLength(FScratch^.Defaults, Index * 2 + 8);
  FScratch^.Defaults[Index].StartIndex := AStart;
  FScratch^.Defaults[Index].EndIndex := CurrentIndex;
  Inc(FScratch^.DefaultCount);
end;

// parseClassElement in an ambient class, which runs no code: a property, a
// method, an accessor, a constructor or an index signature, each with its
// modifiers and none with a body, and an empty static block. A body
// (TS1183) and a statement in a static block (TS1036) are code that would be
// erased with the class, which TypeScript's checker reports, and are refused
// where they stand. So is a decorator, which its checker takes on a property
// and reports only on a method (TS1249): it is code that would never run.
procedure TTypeGrammarReader.ReadClassMember;
var
  Start: TTypeGrammarMark;
  Name: Integer;
  Generator: Boolean;
begin
  if TypeAt = gttSemicolon then
  begin
    Next;
    Exit;
  end;
  if TypeAt = gttAt then
    Fail(Format('Unexpected %s in an ambient class',
      [DescribeUnexpected(CurrentIndex)]), SSuggestAmbientClassMember);
  SkipModifiers;
  // A static block, `static { ... }`. An empty one runs nothing, and
  // TypeScript takes it; a statement in one is code (TS1036).
  if TypeAt = gttLeftBrace then
  begin
    if (CurrentIndex > FStart) and
       (FTokens[CurrentIndex - 1].TokenType = gttStatic) and
       (TypeAfter = gttRightBrace) then
    begin
      Next;
      Next;
      Exit;
    end;
    if (CurrentIndex > FStart) and
       (FTokens[CurrentIndex - 1].TokenType = gttStatic) then
      Next;
    Fail(Format('Unexpected %s in an ambient class',
      [DescribeUnexpected(CurrentIndex)]), SSuggestAmbientClassMember);
  end;
  if (TypeAt = gttLeftBracket) and IsUnambiguouslyIndexSignature then
  begin
    ReadIndexSignature;
    ReadClassMemberEnd(-1);
    Exit;
  end;
  // An accessor, when what follows `get` or `set` can name it.
  if IsWord(KEYWORD_GET) or IsWord(KEYWORD_SET) then
  begin
    Start := Mark;
    Next;
    if (TypeAt in [gttLeftBracket, gttHash]) or
       IsLiteralPropertyName(TypeAt) then
    begin
      Reset(Start);
      NextKeyword;
      Name := CurrentIndex;
      ReadPropertyName;
      ReadSignature(False);
      RefuseImplementation;
      ReadClassMemberEnd(Name);
      Exit;
    end;
    Reset(Start);
  end;
  // A generator method, `*[Symbol.iterator](): Iterator<T>`.
  Generator := TypeAt = gttStar;
  if Generator then
    Next;
  if not ((TypeAt in [gttLeftBracket, gttHash]) or
          IsLiteralPropertyName(TypeAt)) then
  begin
    if AtEnd then
      FailExpected('"}"', 'to close an ambient class');
    FailExpected('a member', 'in an ambient class');
  end;
  Name := CurrentIndex;
  ReadPropertyName;
  // `m?(): T`, `p?: T`, and a definite assignment's `p!: T`.
  if (TypeAt = gttQuestion) or ((TypeAt = gttNot) and not Generator) then
    Next;
  if TypeAt in [gttLeftParen, gttLess] then
  begin
    ReadSignature(True);
    RefuseImplementation;
  end
  // After a '*' only a method follows, as TypeScript's parser reads it
  // (parsePropertyOrMethodDeclaration): `*m: T` and `*m;` are no property.
  else if Generator then
    FailExpected('"("', 'after a generator method''s name')
  else
  begin
    if TypeAt = gttColon then
    begin
      Next;
      ReadType;
    end;
    if TypeAt = gttAssign then
      ReadAmbientInitializer;
  end;
  ReadClassMemberEnd(Name);
end;

// parseSemicolon after a class member: a ';', or a line break or the '}'
// before the next one. AName is the member's name, or -1 for an index
// signature.
procedure TTypeGrammarReader.ReadClassMemberEnd(const AName: Integer);
begin
  if TypeAt = gttSemicolon then
  begin
    Next;
    Exit;
  end;
  if (TypeAt = gttRightBrace) or AtEnd or BreakBefore then
    Exit;
  if (AName >= 0) and (AName = FPosition - 1) then
    Fail(Format('Unexpected %s after the member "%s"',
      [DescribeUnexpected(CurrentIndex), FTokens[AName].Lexeme]), SSuggestCodeAfterType);
  FailAfterType;
end;

// A body where an ambient declaration's signature ends, `m(): void { ... }`.
procedure TTypeGrammarReader.RefuseImplementation;
begin
  if TypeAt = gttLeftBrace then
    Fail(Format(SErrorAmbientImplementation, [Describe(CurrentIndex)]),
      SSuggestAmbientImplementation);
end;

procedure TTypeGrammarReader.RefuseAmbientInitializer;
begin
  if AtEnd then
    Fail(Format('Expected a value after "=", found %s',
      [Describe(CurrentIndex)]), SSuggestAmbientInitializer);
  Fail(Format('Unexpected %s in an ambient initializer',
    [DescribeUnexpected(CurrentIndex)]), SSuggestAmbientInitializer);
end;

// The initializer of an ambient variable or of an ambient class's property,
// from its '='. Nothing in it runs, so it is what TypeScript's checker takes
// there and nothing else (checkAmbientInitializer): a string, a template with
// no substitution, a number or a bigint with or without a '-', `true`,
// `false`, or an enum member, a name's member read by '.' or by '[' and a
// string or a number, `E.A` or `E["A"]`. Its checker refuses any other
// expression there (TS1039, TS1254), and erased, its code would never run.
// It refuses none of these where a type annotation stands before it or the
// declaration is no `const` or `readonly`, as its checker does, since the
// value is erased all the same.
procedure TTypeGrammarReader.ReadAmbientInitializer;
begin
  Next;
  ReadAmbientValue;
  // What goes on from the value is code too: `= 1 + f()`.
  if not ((TypeAt in [gttSemicolon, gttComma, gttRightBrace]) or AtEnd or
          BreakBefore) then
    RefuseAmbientInitializer;
end;

// The value ReadAmbientInitializer describes, from its first token.
procedure TTypeGrammarReader.ReadAmbientValue;
begin
  // An enum member, `E.A` or `E["A"]`, whose enum may have any binding
  // identifier for its name, `from.A` among them.
  if TypeAt in BINDING_TOKENS then
  begin
    // A name alone reads a variable.
    if not (TypeAfter in [gttDot, gttLeftBracket]) then
      RefuseAmbientInitializer;
    NextName;
    while TypeAt = gttDot do
    begin
      Next;
      if not (TypeAt in WORD_TOKENS) then
        FailExpected('a name', 'after "."');
      Next;
    end;
    if TypeAt = gttLeftBracket then
    begin
      Next;
      if not (TypeAt in [gttString, gttNumber]) then
        RefuseAmbientInitializer;
      Next;
      Expect(gttRightBracket, '"]"', 'after an enum member''s name');
    end;
    Exit;
  end;
  case TypeAt of
    gttString, gttTemplate, gttNumber, gttBigInt, gttTrue, gttFalse:
      Next;
    gttMinus:
      begin
        if not (TypeAfter in [gttNumber, gttBigInt]) then
          RefuseAmbientInitializer;
        Next;
        Next;
      end;
  else
    RefuseAmbientInitializer;
  end;
end;

// parseVariableDeclarationList after `declare let`, `declare const` or
// `declare var`: each declaration's name or binding pattern, a definite
// assignment's '!', its type and its initializer (ReadAmbientInitializer).
// `declare let;` declares nothing: TypeScript's parser takes it, and only its
// checker reports the empty list (TS1123), so it is erased as it was.
procedure TTypeGrammarReader.ReadAmbientVariables;
var
  Initialized: Boolean;
begin
  if AtEnd then
    Exit;
  repeat
    Initialized := False;
    if TypeAt in [gttLeftBracket, gttLeftBrace] then
    begin
      FAmbientBindings := True;
      ReadBindingPattern;
      FAmbientBindings := False;
    end
    else if TypeAt in BINDING_TOKENS then
      NextName
    else
      FailExpected('a variable name', 'here');
    if TypeAt = gttNot then
      Next;
    if TypeAt = gttColon then
    begin
      Next;
      ReadType;
    end;
    if TypeAt = gttAssign then
    begin
      ReadAmbientInitializer;
      Initialized := True;
    end;
    if TypeAt <> gttComma then
      Break;
    Next;
  until False;
  // The next line, with no ';' and no ASI to end the declaration before it,
  // as after `const v = 1`.
  if Initialized and not AtEnd then
    Fail('Expected ";" after variable declaration', SSuggestAddSemicolon);
end;

// An ambient function's type parameters, parameters and return type, from
// its '<' or '(': a signature with no body.
procedure TTypeGrammarReader.ReadAmbientFunction;
begin
  ReadSignature(False);
  RefuseImplementation;
end;

procedure TTypeGrammarReader.ReadRun(
  const AContext: TGocciaTypeGrammarContext);
var
  Start: TTypeGrammarMark;
  First: ETypeGrammarFault;
  Token: TGocciaToken;
begin
  // The commonest type, one word or literal as in `x: number`, reads as
  // below, without the descent through every level of the grammar: a type
  // reference or a literal type. Of the words, only the type operators take
  // an operand, which a run of one token lacks, and a keyword written with an
  // escape that is refused reads on, to be refused where its type is read.
  if (FEnd - FStart = 1) and (AContext in [tgcAnnotation, tgcType]) then
    case FCurrentType of
      gttString, gttNumber, gttBigInt, gttTrue, gttFalse, gttNull, gttVoid,
      gttThis, gttTemplate:
        Exit;
      gttIdentifier:
        begin
          Token := FTokens.At(FPosition);
          if not IsOperatorLexeme(Token.Lexeme) and
             (ClassifyTypeStartWord(Token) in [tswName, tswEscapedFunction,
              tswNoTypeStart]) then
            Exit;
        end;
    else
      ;
    end;
  case AContext of
    tgcAnnotation:
      begin
        // An annotation does not say whether it is a return type, where
        // alone a predicate `x is T` stands, so a run that fails read as one
        // is read again as a type: a parameter's `keyof is<T>` is the
        // operator applied to a type named `is`. Of two failures, the one
        // that read further stands.
        // Only `x is` at the start can be read either way.
        if not ((TypeAt in BINDING_TOKENS) and (TypeAfter = gttIdentifier) and
                SameWord(FTokens.At(FPosition + 1).Lexeme, KEYWORD_IS)) then
        begin
          ReadTypeOrTypePredicate(True);
          if not AtEnd then
            FailAfterType;
          Exit;
        end;
        Start := Mark;
        try
          ReadTypeOrTypePredicate(True);
          if not AtEnd then
            FailAfterType;
          Exit;
        except
          on E: ETypeGrammarFault do
          begin
            if not FTookPredicate then
              raise;
            First := ETypeGrammarFault.Create('');
            First.TokenIndex := E.TokenIndex;
            First.Text := E.Text;
            First.Suggestion := E.Suggestion;
          end;
        end;
        Reset(Start);
        FDepth := 0;
        FDisallowConditional := False;
        FExpressionDepth := 0;
        FArgumentStartCount := 0;
        try
          ReadType;
          if not AtEnd then
            FailAfterType;
        except
          on E: ETypeGrammarFault do
            if E.TokenIndex > First.TokenIndex then
            begin
              First.Free;
              raise;
            end
            else
              raise First;
          on ETypeGrammarTooDeep do
          begin
            First.Free;
            raise;
          end;
        end;
        First.Free;
      end;
    tgcHeritage:
      begin
        FArgumentsAfterBreak := True;
        ReadTypeReference;
      end;
    tgcTypeParameters, tgcDeclarationTypeParameters:
      begin
        if TypeAt <> gttLess then
          FailExpected('"<"', 'to open a type parameter list');
        ReadTypeParameters(AContext = tgcDeclarationTypeParameters);
      end;
    tgcTypeArguments:
      ReadTypeArguments;
    tgcInterfaceBody:
      begin
        if TypeAt <> gttLeftBrace then
          FailExpected('"{"', 'before an interface''s body');
        ReadObjectType;
      end;
    tgcAmbientClassBody:
      begin
        if TypeAt <> gttLeftBrace then
          FailExpected('"{"', 'before a class''s body');
        Next;
        while TypeAt <> gttRightBrace do
        begin
          if AtEnd then
            FailExpected('"}"', 'to close an ambient class');
          ReadClassMember;
        end;
        Next;
      end;
    tgcClassIndexSignature:
      begin
        // parseClassElement's modifiers, where `const` is one too.
        while IsModifierWord and NextCanFollowModifier(True) do
          NextKeyword;
        if TypeAt <> gttLeftBracket then
          FailExpected('"["', 'to open an index signature');
        ReadParameters(gttRightBracket);
      end;
    tgcAmbientVariables:
      ReadAmbientVariables;
    tgcAmbientFunction:
      ReadAmbientFunction;
  else
    ReadType;
  end;
  if not AtEnd then
    FailAfterType;
end;

procedure InitReader(out AReader: TTypeGrammarReader;
  const ATokens: TGocciaTokenList; const AStartIndex, AEndIndex: Integer;
  const AAmbient: Boolean; var AScratch: TGocciaTypeGrammarScratch);
begin
  AReader.Init(ATokens, AStartIndex, AEndIndex);
  AReader.FScratch := @AScratch;
  AReader.FAmbient := AAmbient;
  AScratch.DefaultCount := 0;
end;

{ The expression reader }

// A computed property name and a parameter's default hold an expression in
// TypeScript, `{ [a.b]: T }` and `(x = a / b) => T`, which its parser reads
// with parseExpression and parseAssignmentExpressionOrHigher. These read it
// the same way, so what TypeScript's parser refuses there is refused here,
// `{ [a.]: T }` and `(x = a +) => T` among it, and would not be erased with
// the type it stands in. The types inside it are this reader's own, so one
// pass reads every level. A body of a function, an arrow function, a method
// or a class is stepped over: it holds statements, which no type erases on
// its own (FindStatementEnd).
//
// The look aheads that decide what a '(' or a '<' starts, an arrow
// function's parameters or a type argument list, read on as TypeScript's
// tryParse does and step back where that fails. What each one found is kept
// for its token (Found), as TypeScript keeps notParenthesizedArrow, so no
// token is looked ahead from twice, and a failed type argument list marks the
// lists it was inside of too, so `a < b < c < ...` is read once.

procedure TTypeGrammarReader.PrepareExpressions;
begin
  if not FGroupEndsKnown then
    ComputeGroupEnds;
  if FFoundCleared then
    Exit;
  if Length(FScratch^.Found) < FEnd - FStart then
  begin
    SetLength(FScratch^.Found, FEnd - FStart);
    SetLength(FScratch^.FindingAt, FEnd - FStart);
  end;
  if FEnd > FStart then
  begin
    FillChar(FScratch^.Found[0], FEnd - FStart, 0);
    FillChar(FScratch^.FindingAt[0], (FEnd - FStart) * SizeOf(Integer), 0);
  end;
  FFindingCount := 0;
  FFoundCleared := True;
end;

function TTypeGrammarReader.SaveState: TTypeGrammarState;
begin
  Result.Mark := Mark;
  Result.Depth := FDepth;
  Result.ExpressionDepth := FExpressionDepth;
  Result.ArgumentStartCount := FArgumentStartCount;
  Result.BareInferEnd := FBareInferEnd;
  Result.DisallowConditional := FDisallowConditional;
  Result.ArgumentsAfterBreak := FArgumentsAfterBreak;
  Result.AmbientBindings := FAmbientBindings;
  Result.AwaitContext := FAwaitContext;
  Result.YieldContext := FYieldContext;
  Result.InDecorator := FInDecorator;
  Result.PrivateNameAt := FPrivateNameAt;
  Result.TakesPrivateName := FTakesPrivateName;
end;

procedure TTypeGrammarReader.RestoreState(const AState: TTypeGrammarState);
begin
  Reset(AState.Mark);
  FDepth := AState.Depth;
  FExpressionDepth := AState.ExpressionDepth;
  FArgumentStartCount := AState.ArgumentStartCount;
  FBareInferEnd := AState.BareInferEnd;
  FDisallowConditional := AState.DisallowConditional;
  FArgumentsAfterBreak := AState.ArgumentsAfterBreak;
  FAmbientBindings := AState.AmbientBindings;
  FAwaitContext := AState.AwaitContext;
  FYieldContext := AState.YieldContext;
  FInDecorator := AState.InDecorator;
  FPrivateNameAt := AState.PrivateNameAt;
  FTakesPrivateName := AState.TakesPrivateName;
end;

// The index just past the group the token at AIndex opens.
function TTypeGrammarReader.GroupEndAt(const AIndex: Integer): Integer;
begin
  Result := PairedEnd(AIndex);
  if Result = 0 then
    Result := FEnd;
end;

function TTypeGrammarReader.HasFound(const AIndex: Integer;
  const AWhat: Byte): Boolean;
begin
  Result := (AIndex >= FStart) and (AIndex < FEnd) and
    (FScratch^.Found[AIndex - FStart] and AWhat <> 0);
end;

procedure TTypeGrammarReader.SetFound(const AIndex: Integer;
  const AWhat: Byte);
begin
  if (AIndex >= FStart) and (AIndex < FEnd) then
    FScratch^.Found[AIndex - FStart] :=
      FScratch^.Found[AIndex - FStart] or AWhat;
end;

// What was found where the piece AWhat was read from the token at AOpen
// before: False when it was not; else its failure is raised again, or the
// reader is moved to where the piece ends. A private name in a type argument
// list is met again with the list.
function TTypeGrammarReader.WasRead(const AOpen: Integer;
  const AWhat: Byte): Boolean;
var
  Fault: ETypeGrammarFault;
  Ref: Integer;
begin
  Ref := FScratch^.FindingAt[AOpen - FStart];
  while (Ref > 0) and (FScratch^.Findings[Ref - 1].What <> AWhat) do
    Ref := FScratch^.Findings[Ref - 1].Earlier;
  Result := Ref > 0;
  if not Result then
    Exit;
  Dec(Ref);
  if FScratch^.Findings[Ref].Failed then
  begin
    Fault := ETypeGrammarFault.Create('');
    Fault.TokenIndex := FScratch^.Findings[Ref].FaultIndex;
    Fault.Text := FScratch^.Findings[Ref].FaultText;
    Fault.Suggestion := FScratch^.Findings[Ref].FaultSuggestion;
    raise Fault;
  end;
  FPosition := FScratch^.Findings[Ref].EndIndex;
  FOwedGreater := FScratch^.Findings[Ref].EndOwedGreater;
  FOwedLess := FScratch^.Findings[Ref].EndOwedLess;
  FOwedAssign := FScratch^.Findings[Ref].EndOwedAssign;
  Sync;
  if FScratch^.Findings[Ref].PrivateNameAt >= 0 then
  begin
    if not FTakesPrivateName then
      FailPrivateName(FScratch^.Findings[Ref].PrivateNameAt);
    FPrivateNameAt := FScratch^.Findings[Ref].PrivateNameAt;
  end;
end;

// Keeps that the piece AWhat, read from the token at AOpen, ended at the
// reader's position, or in AFault.
procedure TTypeGrammarReader.RememberRead(const AOpen: Integer;
  const AWhat: Byte; const AFault: ETypeGrammarFault);
var
  Index: Integer;
begin
  Index := FFindingCount;
  if Index >= Length(FScratch^.Findings) then
    SetLength(FScratch^.Findings, Index * 2 + 8);
  Inc(FFindingCount);
  FScratch^.Findings[Index].What := AWhat;
  FScratch^.Findings[Index].Failed := Assigned(AFault);
  FScratch^.Findings[Index].Earlier := FScratch^.FindingAt[AOpen - FStart];
  FScratch^.FindingAt[AOpen - FStart] := Index + 1;
  if Assigned(AFault) then
  begin
    FScratch^.Findings[Index].FaultIndex := AFault.TokenIndex;
    FScratch^.Findings[Index].FaultText := AFault.Text;
    FScratch^.Findings[Index].FaultSuggestion := AFault.Suggestion;
    Exit;
  end;
  FScratch^.Findings[Index].EndIndex := FPosition;
  FScratch^.Findings[Index].EndOwedGreater := FOwedGreater;
  FScratch^.Findings[Index].EndOwedLess := FOwedLess;
  FScratch^.Findings[Index].EndOwedAssign := FOwedAssign;
  FScratch^.Findings[Index].PrivateNameAt := -1;
  if AWhat = PieceKey(tgpTypeArguments, False, False, FInDecorator) then
    FScratch^.Findings[Index].PrivateNameAt := FPrivateNameAt;
end;

// Reads a piece of an expression from the current token, or an arrow
// function's body from the '=>' before it and a default from the '>=' that
// holds its '=', once in each await, yield and decorator context, the only
// state that such a piece reads differently in. A failed
// look ahead, `a < { [k]: 1 }` read as a type argument list first, leads to
// the same piece again by another path, and in a nest that happens at every
// level: read again each time, a nest would take time in proportion to the
// square of its depth or worse, whether it reads or ends in an error.
procedure TTypeGrammarReader.ReadOnce(const APiece: TTypeGrammarPiece);
var
  Open: Integer;
  What: Byte;
  Reading: TGocciaKeyReading;
begin
  Open := FPosition;
  if (APiece in [tgpArrowBody, tgpArrowBodyInBranch]) or
     ((APiece = tgpDefault) and FOwedAssign) then
    Dec(Open);
  What := PieceKey(APiece, FAwaitContext, FYieldContext, FInDecorator);
  if WasRead(Open, What) then
    Exit;
  // After a look that found no type, the same braces are read as an object
  // literal, whose key fails as the type's did.
  if (APiece = tgpBracketed) and Assigned(FScratch^.LookVerdicts) and
     not (FAwaitContext or FYieldContext) and
     KnowsKey(FTokens.At(Open).StartOffset, Reading) and
     (Reading = krFails) then
    FailInExpression;
  try
    ReadPiece(APiece);
  except
    on E: ETypeGrammarFault do
    begin
      RememberRead(Open, What, E);
      raise;
    end;
  end;
  RememberRead(Open, What, nil);
end;

procedure TTypeGrammarReader.ReadPiece(const APiece: TTypeGrammarPiece);
begin
  case APiece of
    tgpExpression:
      ReadExpression;
    tgpBracketed:
      ReadBracketed;
    tgpDefault:
      begin
        Next;
        ReadAssignment(True);
      end;
    tgpParenthesized:
      ReadParenthesized;
    tgpArrayLiteral:
      ReadArrayLiteral;
    tgpObjectLiteral:
      ReadObjectLiteral;
    tgpTemplate:
      ReadTemplateExpression;
    tgpArguments:
      ReadArguments;
    tgpArrowBody:
      ReadAssignment(True);
    tgpArrowBodyInBranch:
      ReadAssignment(False);
  end;
end;

// Where an operand has to start and none does, `{ [a + ]: T }`, with the
// message the parser gives the same expression outside a type.
procedure TTypeGrammarReader.FailNoExpression;
begin
  Fail('Expected expression', SSuggestExpressionInType);
end;

// Where the expression cannot go on with the current token,
// `{ [f(a b)]: T }`.
procedure TTypeGrammarReader.FailInExpression;
begin
  Fail(Format('Unexpected %s in expression',
    [DescribeUnexpected(CurrentIndex)]), SSuggestExpressionInType);
end;

procedure TTypeGrammarReader.FailNoPropertyName;
begin
  Fail('Expected property name after "."', SSuggestExpressionInType);
end;

// Whether a line break comes before the token at AIndex.
function TTypeGrammarReader.BreakBetween(const AIndex: Integer): Boolean;
begin
  Result := (AIndex > 0) and (AIndex < FTokens.Count) and
    LineTerminatorBetween(FTokens.At(AIndex - 1), FTokens.At(AIndex));
end;

// isBinaryOperator: `as` and `satisfies` too, which take a type.
function TTypeGrammarReader.IsBinaryOperator: Boolean;
begin
  Result := (TypeAt in EXPRESSION_BINARY_TOKENS) or (TypeAt = gttAs) or
    IsWord(KEYWORD_SATISFIES);
end;

// isStartOfExpression, which takes a binary operator too.
function TTypeGrammarReader.StartsExpression: Boolean;
begin
  case TypeAt of
    gttThis, gttSuper, gttNull, gttTrue, gttFalse, gttNumber, gttBigInt,
    gttString, gttTemplate, gttTemplateHead, gttRegex, gttLeftParen,
    gttLeftBracket, gttLeftBrace, gttFunction, gttClass, gttNew, gttSlash,
    gttSlashAssign, gttPlus, gttMinus, gttBitwiseNot, gttNot, gttDelete,
    gttTypeof, gttVoid, gttIncrement, gttDecrement, gttLess, gttHash, gttAt,
    gttIdentifier, gttAs, gttFrom, gttStatic, gttLet:
      Result := True;
    gttImport:
      Result := TypeAfter in [gttLeftParen, gttLess, gttDot];
  else
    Result := IsBinaryOperator;
  end;
end;

// Whether an `await` or a `yield` at the current token takes an operand
// outside an async function or a generator: a word, a private name or a
// literal follows it on its line (nextTokenIsIdentifierOrKeywordOrLiteral
// OnSameLine, whose identifiers include a private name).
function TTypeGrammarReader.OperandFollows: Boolean;
begin
  Result := (FOwedGreater = 0) and (FOwedLess = 0) and not FOwedAssign and
    (FPosition + 1 < FEnd) and not BreakBetween(FPosition + 1) and
    (TypeAfter in WORD_TOKENS + [gttNumber, gttBigInt, gttString, gttHash]);
end;

// Whether the current token is `yield` in a generator's parameters or `await`
// in an async function's, where neither is a name (isIdentifier).
function TTypeGrammarReader.IsReservedInContext(
  const AIndex: Integer): Boolean;
var
  Token: TGocciaToken;
begin
  Token := FTokens.At(AIndex);
  Result := (Token.TokenType = gttIdentifier) and
    ((FYieldContext and SameWord(Token.Lexeme, KEYWORD_YIELD)) or
     (FAwaitContext and SameWord(Token.Lexeme, KEYWORD_AWAIT)));
end;

// A computed property name's expression or a default's, from a type or a
// parameter: what the type around it has set does not reach into it.
procedure TTypeGrammarReader.ReadExpressionInType(
  const APiece: TTypeGrammarPiece);
var
  SavedDisallow, SavedAfterBreak, SavedAmbient, SavedTakes: Boolean;
begin
  PrepareExpressions;
  SavedDisallow := FDisallowConditional;
  SavedAfterBreak := FArgumentsAfterBreak;
  SavedAmbient := FAmbientBindings;
  SavedTakes := FTakesPrivateName;
  FDisallowConditional := False;
  FArgumentsAfterBreak := False;
  FAmbientBindings := False;
  FTakesPrivateName := False;
  Inc(FExpressionDepth);
  ReadOnce(APiece);
  Dec(FExpressionDepth);
  FDisallowConditional := SavedDisallow;
  FArgumentsAfterBreak := SavedAfterBreak;
  FAmbientBindings := SavedAmbient;
  FTakesPrivateName := SavedTakes;
end;

// parseExpression.
procedure TTypeGrammarReader.ReadExpression;
var
  SavedInDecorator: Boolean;
begin
  SavedInDecorator := FInDecorator;
  FInDecorator := False;
  ReadAssignment(True);
  while TypeAt = gttComma do
  begin
    Next;
    ReadAssignment(True);
  end;
  FInDecorator := SavedInDecorator;
end;

// parseAssignmentExpressionOrHigher. AAllowReturnType is False in a
// conditional's true branch, where an arrow function's return type needs a
// ':' after its body, `a ? (x): T => x : y`.
procedure TTypeGrammarReader.ReadAssignment(const AAllowReturnType: Boolean);
var
  First: Integer;
  LeftHandSide, SavedInDecorator: Boolean;
begin
  Enter;
  // parseYieldExpression: in a generator's parameters the operand is
  // optional, `yield` alone or before what starts no expression.
  if IsWord(KEYWORD_YIELD) and (FYieldContext or OperandFollows) then
  begin
    Next;
    if not FYieldContext then
      ReadAssignment(True)
    else if not BreakBefore and ((TypeAt = gttStar) or StartsExpression) then
    begin
      if TypeAt = gttStar then
        Next;
      ReadAssignment(True);
    end;
    Leave;
    Exit;
  end;
  if TryReadArrow(AAllowReturnType) then
  begin
    Leave;
    Exit;
  end;
  First := FPosition;
  LeftHandSide := ReadBinary;
  // `x => ...`, after one name alone.
  if (TypeAt = gttArrow) and (FPosition = First + 1) and
     (FTokens.At(First).TokenType in BINDING_TOKENS) then
  begin
    Next;
    ReadArrowBody(False, AAllowReturnType);
  end
  else if LeftHandSide and (TypeAt in EXPRESSION_ASSIGNMENT_TOKENS) then
  begin
    Next;
    ReadAssignment(AAllowReturnType);
  end
  else if TypeAt = gttQuestion then
  begin
    Next;
    SavedInDecorator := FInDecorator;
    FInDecorator := False;
    ReadAssignment(False);
    FInDecorator := SavedInDecorator;
    if TypeAt <> gttColon then
      FailInExpression;
    Next;
    ReadAssignment(AAllowReturnType);
  end;
  Leave;
end;

// isParenthesizedArrowFunctionExpressionWorker, from the '(' or '<' at
// AOpen: whether an arrow function starts there (ARROW_YES), cannot
// (ARROW_NO), or may (ARROW_MAYBE), which only reading on tells.
function TTypeGrammarReader.ArrowState(const AOpen: Integer): Integer;

  function TypeAtIndex(const AIndex: Integer): TGocciaTokenType;
  begin
    if AIndex >= FEnd then
      Result := gttEOF
    else
      Result := FTokens.At(AIndex).TokenType;
  end;

var
  Second: TGocciaTokenType;
begin
  Second := TypeAtIndex(AOpen + 1);
  if TypeAtIndex(AOpen) = gttLess then
  begin
    if (Second in BINDING_TOKENS) or (Second = gttConst) then
      Exit(ARROW_MAYBE);
    Exit(ARROW_NO);
  end;
  case Second of
    gttRightParen:
      if TypeAtIndex(AOpen + 2) in [gttArrow, gttColon, gttLeftBrace] then
        Exit(ARROW_YES)
      else
        Exit(ARROW_NO);
    gttLeftBracket, gttLeftBrace:
      Exit(ARROW_MAYBE);
    gttSpread:
      Exit(ARROW_YES);
    gttEOF:
      Exit(ARROW_NO);
  else
    ;
  end;
  // A modifier but `async` before a name, `(public x`, but for `as` after it.
  if IsTypeModifierToken(FTokens.At(AOpen + 1)) and
     not SameWord(FTokens.At(AOpen + 1).Lexeme, KEYWORD_ASYNC) and
     (TypeAtIndex(AOpen + 2) in BINDING_TOKENS) then
  begin
    if TypeAtIndex(AOpen + 2) = gttAs then
      Exit(ARROW_NO);
    Exit(ARROW_YES);
  end;
  if not (Second in BINDING_TOKENS) and (Second <> gttThis) then
    Exit(ARROW_NO);
  case TypeAtIndex(AOpen + 2) of
    gttColon:
      Result := ARROW_YES;
    gttQuestion:
      if TypeAtIndex(AOpen + 3) in [gttColon, gttComma, gttAssign,
         gttRightParen] then
        Result := ARROW_YES
      else
        Result := ARROW_NO;
    gttComma, gttAssign, gttRightParen:
      Result := ARROW_MAYBE;
  else
    Result := ARROW_NO;
  end;
end;

// tryParseParenthesizedArrowFunctionExpression and
// tryParseAsyncSimpleArrowFunctionExpression: an arrow function from its
// '(', its '<' or its `async`, when one starts at the current token.
function TTypeGrammarReader.TryReadArrow(
  const AAllowReturnType: Boolean): Boolean;
var
  Open, State, After: Integer;
  Async, Settled: Boolean;
  Saved: TTypeGrammarState;
begin
  Result := False;
  if (FOwedGreater > 0) or (FOwedLess > 0) or FOwedAssign then
    Exit;
  Open := FPosition;
  Async := False;
  if IsWord(KEYWORD_ASYNC) then
  begin
    if (FPosition + 1 >= FEnd) or BreakBetween(FPosition + 1) then
      Exit;
    case FTokens.At(FPosition + 1).TokenType of
      gttLeftParen, gttLess:
        begin
          Async := True;
          Open := FPosition + 1;
        end;
      gttIdentifier, gttAs, gttFrom, gttStatic, gttLet:
        begin
          // `async x => ...`
          if (FPosition + 2 >= FEnd) or
             (FTokens.At(FPosition + 2).TokenType <> gttArrow) or
             BreakBetween(FPosition + 2) or
             IsReservedInContext(FPosition + 1) then
            Exit;
          Next;
          NextName;
          Next;
          ReadArrowBody(True, AAllowReturnType);
          Exit(True);
        end;
    else
      Exit;
    end;
  end
  else if not (TypeAt in [gttLeftParen, gttLess]) then
    Exit;
  State := ArrowState(Open);
  if State = ARROW_NO then
    Exit;
  if State = ARROW_YES then
  begin
    ReadArrow(Async, True, True, Settled);
    Exit(True);
  end;
  if HasFound(Open, FOUND_NO_ARROW) then
    Exit;
  // After a '(' only its ')' and a ':', a '=>' or a '{' go on as an arrow
  // function's head.
  if FTokens.At(Open).TokenType = gttLeftParen then
  begin
    After := GroupEndAt(Open);
    if (After >= FEnd) or not (FTokens.At(After).TokenType in [gttColon,
       gttArrow, gttLeftBrace]) then
    begin
      SetFound(Open, FOUND_NO_ARROW);
      Exit;
    end;
  end;
  Saved := SaveState;
  Settled := False;
  try
    ReadArrow(Async, False, AAllowReturnType, Settled);
    Result := True;
  except
    on ETypeGrammarFault do
    begin
      if Settled then
        raise;
      Result := False;
    end;
  end;
  if not Result then
  begin
    RestoreState(Saved);
    SetFound(Open, FOUND_NO_ARROW);
  end;
end;

// parseParenthesizedArrowFunctionExpression, from its `async`, its '<' or
// its '('. Without AAllowAmbiguity it is a look ahead, which fails where the
// body of a conditional's true branch has no ':' after it. ASettled: nothing
// but an arrow function goes on from here, so a fault in its body is the
// expression's own, reported where it is.
procedure TTypeGrammarReader.ReadArrow(const AAsync, AAllowAmbiguity,
  AAllowReturnType: Boolean; out ASettled: Boolean);
var
  HasReturnColon, SavedAwait, SavedYield: Boolean;
begin
  ASettled := AAllowAmbiguity;
  if AAsync then
    Next;
  if TypeAt = gttLess then
    ReadTypeParameters;
  if TypeAt <> gttLeftParen then
    FailInExpression;
  SavedAwait := FAwaitContext;
  SavedYield := FYieldContext;
  FAwaitContext := AAsync;
  FYieldContext := False;
  ReadParameters(gttRightParen);
  FAwaitContext := SavedAwait;
  FYieldContext := SavedYield;
  HasReturnColon := TypeAt = gttColon;
  if HasReturnColon then
  begin
    Next;
    ReadTypeOrTypePredicate;
  end;
  if TypeAt <> gttArrow then
    FailInExpression;
  Next;
  ASettled := AAllowAmbiguity or AAllowReturnType or not HasReturnColon;
  ReadArrowBody(AAsync, AAllowReturnType);
  if not AAllowAmbiguity and not AAllowReturnType and HasReturnColon and
     (TypeAt <> gttColon) then
    FailInExpression;
end;

// parseArrowFunctionExpressionBody: a block is stepped over; an expression
// is read in an async arrow function's await context, and in no yield
// context. A '@' starts a statement there, not a class expression, and a
// statement needs its '{'.
procedure TTypeGrammarReader.ReadArrowBody(const AAsync,
  AAllowReturnType: Boolean);
var
  SavedAwait, SavedYield: Boolean;
begin
  if TypeAt = gttLeftBrace then
  begin
    SkipBody;
    Exit;
  end;
  if TypeAt = gttAt then
    FailNoExpression;
  SavedAwait := FAwaitContext;
  SavedYield := FYieldContext;
  FAwaitContext := AAsync;
  FYieldContext := False;
  if AAllowReturnType then
    ReadOnce(tgpArrowBody)
  else
    ReadOnce(tgpArrowBodyInBranch);
  FAwaitContext := SavedAwait;
  FYieldContext := SavedYield;
end;

// parseBinaryExpressionOrHigher. Whether the expression is a left-hand side,
// which an assignment may follow. Precedence decides no more than the shape,
// so every operator is read alike.
function TTypeGrammarReader.ReadBinary: Boolean;
begin
  Result := ReadUnary;
  while True do
  begin
    if (TypeAt = gttAs) or IsWord(KEYWORD_SATISFIES) then
    begin
      if BreakBefore then
        Exit;
      Next;
      ReadType;
    end
    else if TypeAt in EXPRESSION_BINARY_TOKENS then
    begin
      Next;
      ReadUnary;
    end
    else if AtRegexDivision then
      ReadRegexDivision
    else
      Exit;
    Result := False;
  end;
end;

// Whether the current token is a regular expression that the lexer read after
// the '>' of a type argument list or an asserted type, `f<T> /x/g`, where
// TypeScript divides: no regular expression starts after a whole operand.
function TTypeGrammarReader.AtRegexDivision: Boolean;
begin
  Result := (TypeAt = gttRegex) and (FPosition > FStart) and
    (FTokens.At(FPosition - 1).TokenType in [gttGreater, gttRightShift,
      gttUnsignedRightShift]);
end;

// The two divisions such a token stands for. Its flags are the start of the
// second one's divisor, `f<T> /x/g.y`; without any, the divisor follows. What
// stands between the two '/' is text to the lexer and is not read.
procedure TTypeGrammarReader.ReadRegexDivision;
var
  Text: string;
  InChain: Boolean;
begin
  Text := FTokens.At(FPosition).Span.Text;
  Next;
  if Text[Length(Text)] = '/' then
  begin
    ReadUnary;
    Exit;
  end;
  InChain := False;
  ReadCallRest(InChain);
end;

// parseUnaryExpressionOrHigher: a prefix operator's operand takes no `**`
// after it, `-a ** b`, nor does the word `await`, a name or not (TS17006).
function TTypeGrammarReader.ReadUnary: Boolean;
var
  TakesNoPower: Boolean;
begin
  TakesNoPower := IsWord(KEYWORD_AWAIT);
  if (TypeAt in [gttPlus, gttMinus, gttBitwiseNot, gttNot, gttDelete,
      gttTypeof, gttVoid, gttLess]) or
     (TakesNoPower and (FAwaitContext or OperandFollows)) then
  begin
    ReadSimpleUnary;
    TakesNoPower := True;
    Result := False;
  end
  else
    Result := ReadUpdate;
  if TakesNoPower and (TypeAt = gttPower) then
    FailInExpression;
end;

// parseSimpleUnaryExpression, with `<T>x`, a type assertion.
procedure TTypeGrammarReader.ReadSimpleUnary;
begin
  Enter;
  case TypeAt of
    gttPlus, gttMinus, gttBitwiseNot, gttNot, gttDelete, gttTypeof, gttVoid:
      begin
        Next;
        ReadSimpleUnary;
      end;
    gttLess:
      begin
        // parseTypeAssertion looks for no type's start first, so `<const>a`
        // reads as `a as const` does.
        Next;
        ReadType;
        ExpectGreater('to close a type assertion');
        ReadSimpleUnary;
      end;
  else
    if IsWord(KEYWORD_AWAIT) and (FAwaitContext or OperandFollows) then
    begin
      Next;
      ReadSimpleUnary;
    end
    else
      ReadUpdate;
  end;
  Leave;
end;

// parseUpdateExpression. Whether the expression is a left-hand side.
function TTypeGrammarReader.ReadUpdate: Boolean;
begin
  if TypeAt in [gttIncrement, gttDecrement] then
  begin
    Next;
    ReadLeftHandSide;
    Exit(False);
  end;
  ReadLeftHandSide;
  Result := True;
  if (TypeAt in [gttIncrement, gttDecrement]) and not BreakBefore then
  begin
    Next;
    Result := False;
  end;
end;

// parseLeftHandSideExpressionOrHigher.
procedure TTypeGrammarReader.ReadLeftHandSide;
var
  InChain: Boolean;
begin
  Enter;
  InChain := False;
  if TypeAt = gttImport then
  begin
    case TypeAfter of
      gttLeftParen, gttLess:
        Next;
      gttDot:
        begin
          Next;
          Next;
          ReadNameAfterDot;
        end;
    else
      FailNoExpression;
    end;
  end
  else if TypeAt = gttSuper then
    ReadSuper
  else
  begin
    ReadPrimary;
    ReadMemberRest(True, InChain);
  end;
  ReadCallRest(InChain);
  Leave;
end;

// parseSuperExpression: a call, a '.' or a '[' follows, and no type
// arguments.
procedure TTypeGrammarReader.ReadSuper;
var
  Start: TTypeGrammarMark;
begin
  Next;
  Start := Mark;
  if (TypeAt = gttLess) and TryReadExpressionTypeArguments then
  begin
    Reset(Start);
    FailInExpression;
  end;
  if not (TypeAt in [gttLeftParen, gttDot, gttLeftBracket]) then
    FailInExpression;
end;

// parsePrimaryExpression.
procedure TTypeGrammarReader.ReadPrimary;
begin
  case TypeAt of
    gttNumber, gttBigInt, gttString, gttTemplate, gttRegex, gttThis,
    gttSuper, gttNull, gttTrue, gttFalse:
      Next;
    gttSlash, gttSlashAssign:
      ReadSplitRegex;
    gttLeftParen:
      ReadOnce(tgpParenthesized);
    gttLeftBracket:
      ReadOnce(tgpArrayLiteral);
    gttLeftBrace:
      ReadOnce(tgpObjectLiteral);
    gttAt:
      begin
        ReadDecorators;
        if TypeAt <> gttClass then
          FailNoExpression;
        ReadClassExpression;
      end;
    gttClass:
      ReadClassExpression;
    gttFunction:
      ReadFunctionExpression(False);
    gttNew:
      ReadNew;
    gttTemplateHead:
      ReadOnce(tgpTemplate);
    // `#a in b`.
    gttHash:
      begin
        if not (TypeAfter in WORD_TOKENS) then
          FailNoExpression;
        Next;
        Next;
      end;
    gttIdentifier, gttAs, gttFrom, gttStatic, gttLet:
      if IsWord(KEYWORD_ASYNC) and (TypeAfter = gttFunction) and
         not BreakBetween(FPosition + 1) then
      begin
        Next;
        ReadFunctionExpression(True);
      end
      else if IsReservedInContext(FPosition) then
        FailNoExpression
      else
        NextName;
  else
    FailNoExpression;
  end;
end;

// A regular expression that the type's tokens hold as a division, from its
// first '/' or '/=': where an operand starts, TypeScript scans one again as a
// regular expression (reScanSlashToken). It ends at the next '/' or '/=' on
// its line, and its flags are the word that touches that.
procedure TTypeGrammarReader.ReadSplitRegex;
var
  Line: Integer;
begin
  Line := FTokens.At(FPosition).StartLine;
  Next;
  while (FPosition < FEnd) and not (TypeAt in [gttSlash, gttSlashAssign]) do
  begin
    if FTokens.At(FPosition).StartLine <> Line then
      FailNoExpression;
    Next;
  end;
  if (FPosition >= FEnd) or (FTokens.At(FPosition).StartLine <> Line) then
    FailNoExpression;
  Next;
  if (FPosition < FEnd) and (TypeAt in WORD_TOKENS) and
     (FTokens.At(FPosition).StartOffset = FTokens.At(FPosition - 1).EndOffset)
     then
    Next;
end;

// parseRightSideOfDot, and the name of a meta property: a name, or a private
// one, which TypeScript's parser takes in `import.#a` too.
procedure TTypeGrammarReader.ReadNameAfterDot;
begin
  if (TypeAt = gttHash) and (TypeAfter in WORD_TOKENS) then
  begin
    Next;
    Next;
    Exit;
  end;
  if not (TypeAt in WORD_TOKENS) then
    FailNoPropertyName;
  Next;
end;

// parseMemberExpressionRest. AInChain is set once a '?.' has started an
// optional chain, which takes no private name (TS18030). A decorator's own
// expression takes no '[' outside such a chain's step (FInDecorator).
procedure TTypeGrammarReader.ReadMemberRest(
  const AAllowOptionalChain: Boolean; var AInChain: Boolean);
var
  Optional, Instantiated, WasInstantiated: Boolean;
begin
  Instantiated := False;
  while True do
  begin
    WasInstantiated := Instantiated;
    Instantiated := False;
    Optional := False;
    if AAllowOptionalChain and (TypeAt = gttOptionalChaining) and
       (TypeAfter in WORD_TOKENS + [gttLeftBracket, gttTemplate,
        gttTemplateHead]) then
    begin
      Next;
      Optional := True;
      AInChain := True;
      if TypeAt in WORD_TOKENS then
      begin
        // An instantiation expression takes no member (TS1477).
        if WasInstantiated then
          FailInExpression;
        Next;
        Continue;
      end;
    end
    else if TypeAt = gttDot then
    begin
      if WasInstantiated then
        FailInExpression;
      Next;
      if AInChain and (TypeAt = gttHash) then
        FailInExpression;
      ReadNameAfterDot;
      Continue;
    end;
    if (TypeAt = gttLeftBracket) and (Optional or not FInDecorator) then
    begin
      ReadOnce(tgpBracketed);
      Continue;
    end;
    if TypeAt in [gttTemplate, gttTemplateHead] then
    begin
      if TypeAt = gttTemplate then
        Next
      else
        ReadOnce(tgpTemplate);
      Continue;
    end;
    if not Optional then
    begin
      if (TypeAt = gttNot) and not BreakBefore then
      begin
        Next;
        Continue;
      end;
      if (TypeAt in [gttLess, gttLeftShift]) and
         TryReadExpressionTypeArguments then
      begin
        Instantiated := True;
        Continue;
      end;
    end;
    Exit;
  end;
end;

// A computed property name or an element access, from its '['; an empty one
// holds no expression (TS1011).
procedure TTypeGrammarReader.ReadBracketed;
begin
  Next;
  ReadExpression;
  if TypeAt <> gttRightBracket then
    FailInExpression;
  Next;
end;

// parseCallExpressionRest.
procedure TTypeGrammarReader.ReadCallRest(var AInChain: Boolean);
var
  Optional, Arguments: Boolean;
begin
  while True do
  begin
    ReadMemberRest(True, AInChain);
    Optional := False;
    Arguments := False;
    if TypeAt = gttOptionalChaining then
    begin
      Next;
      Optional := True;
      AInChain := True;
      if TypeAt in [gttLess, gttLeftShift] then
        Arguments := TryReadExpressionTypeArguments;
      if TypeAt in [gttTemplate, gttTemplateHead] then
      begin
        if TypeAt = gttTemplate then
          Next
        else
          ReadOnce(tgpTemplate);
        Continue;
      end;
    end;
    if Arguments or (TypeAt = gttLeftParen) then
    begin
      if TypeAt <> gttLeftParen then
        FailInExpression;
      ReadOnce(tgpArguments);
      Continue;
    end;
    if Optional then
      FailNoPropertyName;
    Exit;
  end;
end;

// parseTypeArgumentsInExpression, as a look ahead: a type argument list
// that a token follows which can follow one, else nothing is read.
function TTypeGrammarReader.TryReadExpressionTypeArguments: Boolean;
var
  Index, I: Integer;
  Saved: TTypeGrammarState;
begin
  Result := False;
  if (FOwedGreater > 0) or (FOwedLess > 0) or FOwedAssign then
    Exit;
  Index := FPosition;
  if HasFound(Index, FOUND_NO_TYPE_ARGUMENTS) then
    Exit;
  // An empty list, `f<>(x)`, which TypeScript's parser takes where a list
  // may follow and its checker refuses (TS1099), is refused as in any type.
  if (TypeAt = gttLess) and (TypeAfter = gttGreater) then
  begin
    Saved := SaveState;
    Next;
    Next;
    Result := CanFollowTypeArguments;
    RestoreState(Saved);
    if Result then
      ReadTypeArguments;
    SetFound(Index, FOUND_NO_TYPE_ARGUMENTS);
    Exit(False);
  end;
  Saved := SaveState;
  FTakesPrivateName := True;
  FPrivateNameAt := -1;
  try
    ReadTypeArguments;
    // reScanGreaterToken: a '>' that stands before another '>' or a '=' is
    // one operator with them, `a < b >= c`, and closes no list.
    Result := (FOwedGreater = 0) and not FOwedAssign and
      CanFollowTypeArguments;
  except
    on ETypeGrammarFault do
    begin
      // Each list the failure left open fails wherever it is read from.
      for I := Saved.ArgumentStartCount to FArgumentStartCount - 1 do
        SetFound(FScratch^.ArgumentStarts[I], FOUND_NO_TYPE_ARGUMENTS);
      Result := False;
    end;
  end;
  if not Result then
  begin
    RestoreState(Saved);
    SetFound(Index, FOUND_NO_TYPE_ARGUMENTS);
    Exit;
  end;
  if FPrivateNameAt >= 0 then
    FailPrivateName(FPrivateNameAt);
  FTakesPrivateName := Saved.TakesPrivateName;
  FPrivateNameAt := Saved.PrivateNameAt;
end;

// canFollowTypeArgumentsInExpression.
function TTypeGrammarReader.CanFollowTypeArguments: Boolean;
begin
  case TypeAt of
    // A regular expression there is a division, which TypeScript reads
    // (AtRegexDivision).
    gttLeftParen, gttTemplate, gttTemplateHead, gttRegex:
      Exit(True);
    gttLess, gttGreater, gttPlus, gttMinus, gttRightShift,
    gttUnsignedRightShift, gttGreaterEqual, gttRightShiftAssign,
    gttUnsignedRightShiftAssign:
      Exit(False);
  else
    ;
  end;
  Result := BreakBefore or IsBinaryOperator or not StartsExpression;
end;

// parseArgumentList, from its '('.
procedure TTypeGrammarReader.ReadArguments;
var
  SavedInDecorator: Boolean;
begin
  SavedInDecorator := FInDecorator;
  FInDecorator := False;
  Next;
  while TypeAt <> gttRightParen do
  begin
    if TypeAt = gttSpread then
      Next;
    ReadAssignment(True);
    if TypeAt = gttComma then
      Next
    else if TypeAt <> gttRightParen then
      FailInExpression;
  end;
  Next;
  FInDecorator := SavedInDecorator;
end;

// parseParenthesizedExpression: `()` holds no expression.
procedure TTypeGrammarReader.ReadParenthesized;
begin
  Next;
  ReadExpression;
  if TypeAt <> gttRightParen then
    FailInExpression;
  Next;
end;

// parseArrayLiteralExpression, with its holes.
procedure TTypeGrammarReader.ReadArrayLiteral;
begin
  Next;
  while TypeAt <> gttRightBracket do
  begin
    if TypeAt = gttComma then
    begin
      Next;
      Continue;
    end;
    if TypeAt = gttSpread then
      Next;
    ReadAssignment(True);
    if TypeAt = gttComma then
      Next
    else if TypeAt <> gttRightBracket then
      FailInExpression;
  end;
  Next;
end;

// parseObjectLiteralExpression.
procedure TTypeGrammarReader.ReadObjectLiteral;
begin
  Next;
  while TypeAt <> gttRightBrace do
  begin
    ReadObjectLiteralMember;
    if TypeAt = gttComma then
      Next
    else if TypeAt <> gttRightBrace then
      FailInExpression;
  end;
  Next;
end;

// parseObjectLiteralElement: a spread, an accessor, a method, a property or a
// shorthand property, which may have an initializer, `{ a = 1 }`, as in a
// pattern an assignment takes. TypeScript's checker refuses its modifiers,
// and its parser a decorator, which starts no member (TS1136).
procedure TTypeGrammarReader.ReadObjectLiteralMember;
var
  Async, Generator, Identifier: Boolean;
begin
  if TypeAt = gttSpread then
  begin
    Next;
    ReadAssignment(True);
    Exit;
  end;
  Async := False;
  while IsModifierWord and NextCanFollowModifier do
  begin
    if IsWord(KEYWORD_ASYNC) then
      Async := True;
    NextKeyword;
  end;
  if (IsWord(KEYWORD_GET) or IsWord(KEYWORD_SET)) and
     (IsLiteralPropertyName(TypeAfter) or
      (TypeAfter in [gttLeftBracket, gttHash])) then
  begin
    Next;
    ReadExpressionPropertyName;
    ReadMethodRest(False, False);
    Exit;
  end;
  Generator := TypeAt = gttStar;
  if Generator then
    Next;
  Identifier := (TypeAt in BINDING_TOKENS) and
    not IsReservedInContext(FPosition);
  ReadExpressionPropertyName;
  if TypeAt = gttQuestion then
    Next;
  if TypeAt = gttNot then
    Next;
  if Generator or (TypeAt in [gttLeftParen, gttLess]) then
  begin
    ReadMethodRest(Async, Generator);
    Exit;
  end;
  if Identifier and (TypeAt <> gttColon) then
  begin
    if TypeAt = gttAssign then
    begin
      Next;
      ReadAssignment(True);
    end;
    Exit;
  end;
  if TypeAt <> gttColon then
    FailInExpression;
  Next;
  ReadAssignment(True);
end;

// parsePropertyName in an object literal.
procedure TTypeGrammarReader.ReadExpressionPropertyName;
begin
  if IsLiteralPropertyName(TypeAt) then
    Next
  else if TypeAt = gttLeftBracket then
    ReadOnce(tgpBracketed)
  else if (TypeAt = gttHash) and (TypeAfter in WORD_TOKENS) then
  begin
    Next;
    Next;
  end
  else
    FailInExpression;
end;

// parseMethodDeclaration and parseAccessorDeclaration after the name: a
// body, which is stepped over, or none where a ';' could go, which
// TypeScript's checker refuses.
procedure TTypeGrammarReader.ReadMethodRest(const AAsync,
  AGenerator: Boolean);
begin
  if TypeAt = gttLess then
    ReadTypeParameters;
  if TypeAt <> gttLeftParen then
    FailInExpression;
  ReadFunctionParameters(AAsync, AGenerator);
  if TypeAt = gttColon then
  begin
    Next;
    ReadTypeOrTypePredicate;
  end;
  if TypeAt = gttLeftBrace then
    SkipBody
  else if TypeAt = gttSemicolon then
    Next
  else if not ((TypeAt in [gttRightBrace, gttEOF]) or BreakBefore) then
    FailInExpression;
end;

// parseParametersWorker for a function's or a method's parameters, in the
// await and yield contexts its `async` and its '*' set.
procedure TTypeGrammarReader.ReadFunctionParameters(const AAsync,
  AGenerator: Boolean);
var
  SavedAwait, SavedYield: Boolean;
begin
  SavedAwait := FAwaitContext;
  SavedYield := FYieldContext;
  FAwaitContext := AAsync;
  FYieldContext := AGenerator;
  ReadParameters(gttRightParen);
  FAwaitContext := SavedAwait;
  FYieldContext := SavedYield;
end;

// parseFunctionExpression, from `function`; its body is stepped over.
procedure TTypeGrammarReader.ReadFunctionExpression(const AAsync: Boolean);
var
  Generator, SavedInDecorator: Boolean;
begin
  SavedInDecorator := FInDecorator;
  FInDecorator := False;
  Next;
  Generator := TypeAt = gttStar;
  if Generator then
    Next;
  if TypeAt in BINDING_TOKENS then
    NextName;
  if TypeAt = gttLess then
    ReadTypeParameters;
  if TypeAt <> gttLeftParen then
    FailInExpression;
  ReadFunctionParameters(AAsync, Generator);
  if TypeAt = gttColon then
  begin
    Next;
    ReadTypeOrTypePredicate;
  end;
  if TypeAt <> gttLeftBrace then
    FailExpected('"{"', 'before a function''s body');
  SkipBody;
  FInDecorator := SavedInDecorator;
end;

// Whether the current `implements` starts a clause: an expression starts
// after it. In `class extends implements.a {}` it is a name.
function TTypeGrammarReader.StartsImplements: Boolean;
var
  Start: TTypeGrammarMark;
begin
  Result := IsWord(KEYWORD_IMPLEMENTS);
  if not Result then
    Exit;
  Start := Mark;
  Next;
  Result := StartsExpression;
  Reset(Start);
end;

// isListElement for a heritage clause's element (HeritageClauseElement):
// isValidHeritageClauseObjectLiteral for a '{', else isStartOfLeftHand
// SideExpression and no `extends` or `implements` clause
// (isHeritageClauseExtendsOrImplementsKeyword).
function TTypeGrammarReader.StartsHeritageElement: Boolean;
var
  Third: TGocciaToken;
begin
  case TypeAt of
    gttLeftBrace:
      begin
        if TypeAfter <> gttRightBrace then
          Exit(True);
        if FPosition + 2 >= FEnd then
          Exit(False);
        Third := FTokens.At(FPosition + 2);
        Result := (Third.TokenType in [gttComma, gttLeftBrace, gttExtends]) or
          SameWord(Third.Lexeme, KEYWORD_IMPLEMENTS);
      end;
    gttThis, gttSuper, gttNull, gttTrue, gttFalse, gttNumber, gttBigInt,
    gttString, gttTemplate, gttTemplateHead, gttRegex, gttSlash,
    gttSlashAssign, gttLeftParen, gttLeftBracket, gttFunction, gttClass,
    gttNew, gttIdentifier, gttAs, gttFrom, gttStatic, gttLet:
      Result := not StartsImplements;
    gttImport:
      Result := TypeAfter in [gttLeftParen, gttLess, gttDot];
  else
    Result := False;
  end;
end;

// parseClassDeclarationOrExpression for an expression, from `class`; its
// body is stepped over.
procedure TTypeGrammarReader.ReadClassExpression;
begin
  Next;
  if (TypeAt in BINDING_TOKENS) and
     not (IsWord(KEYWORD_IMPLEMENTS) and (TypeAfter in WORD_TOKENS)) then
    NextName;
  if TypeAt = gttLess then
    ReadTypeParameters;
  while (TypeAt = gttExtends) or StartsImplements do
  begin
    Next;
    // parseDelimitedList(HeritageClauseElement): a list may be empty or end
    // in a ',', which only the checker refuses (TS1097, TS1009), and a '{'
    // starts an element unless it is a `{}` that neither a ',' nor a '{',
    // `extends` or `implements` follows (isValidHeritageClauseObjectLiteral):
    // the class's body.
    if not StartsHeritageElement then
      Continue;
    repeat
      ReadLeftHandSide;
      if TypeAt in [gttLess, gttLeftShift] then
        ReadTypeArguments;
      if TypeAt <> gttComma then
        Break;
      Next;
      // A trailing ',' before the body, which only the checker refuses.
      if not StartsHeritageElement then
        Break;
    until False;
  end;
  if TypeAt <> gttLeftBrace then
    FailExpected('"{"', 'before a class''s body');
  SkipBody;
end;

// The decorators before a class expression.
procedure TTypeGrammarReader.ReadDecorators;
var
  SavedInDecorator: Boolean;
begin
  SavedInDecorator := FInDecorator;
  FInDecorator := True;
  while TypeAt = gttAt do
  begin
    Next;
    ReadLeftHandSide;
  end;
  FInDecorator := SavedInDecorator;
end;

// parseTemplateExpression, from its head: no substitution is empty.
procedure TTypeGrammarReader.ReadTemplateExpression;
begin
  Next;
  repeat
    ReadExpression;
    if TypeAt <> gttRightBrace then
      FailInExpression;
    Next;
    case TypeAt of
      gttTemplateMiddle:
        Next;
      gttTemplateTail:
        begin
          Next;
          Exit;
        end;
    else
      FailInExpression;
    end;
  until False;
end;

// parseNewExpressionOrNewDotTarget, from `new`: no optional chain follows
// its callee (TS1209).
procedure TTypeGrammarReader.ReadNew;
var
  InChain: Boolean;
begin
  Next;
  if TypeAt = gttDot then
  begin
    Next;
    ReadNameAfterDot;
    Exit;
  end;
  InChain := False;
  ReadPrimary;
  ReadMemberRest(False, InChain);
  if TypeAt = gttOptionalChaining then
    FailInExpression;
  if TypeAt = gttLeftParen then
    ReadOnce(tgpArguments);
end;

function TypeKeyExpressionAccepts(const ATokens: TGocciaTokenList;
  const AStartIndex, AEndIndex: Integer;
  var AScratch: TGocciaTypeGrammarScratch;
  out ATooDeep, AStackIsLow: Boolean): Boolean;
var
  Reader: TTypeGrammarReader;
begin
  ATooDeep := False;
  AStackIsLow := False;
  if AStartIndex >= AEndIndex then
    Exit(False);
  InitReader(Reader, ATokens, AStartIndex, AEndIndex, False, AScratch);
  try
    Reader.ReadExpressionInType(tgpExpression);
    Result := Reader.AtEnd;
  except
    on ETypeGrammarFault do
      Result := False;
    on ETypeGrammarTooDeep do
    begin
      ATooDeep := True;
      AStackIsLow := not Reader.FHoldsDeepKey and
        (Reader.FDepth <= READER_NESTING_DEPTH);
      Result := False;
    end;
  end;
end;

// Reads the computed name at ATokens[AKey], in which a look's run went too deep,
// on its own, so that it has a verdict. Where that goes too deep in turn, the
// innermost name around that place is read first. So a nest is read once,
// however many looks begin above its READER_NESTING_DEPTH innermost levels.
// False when the native stack ran low, which leaves a name without a verdict, or
// when a run went too deep in a name with a verdict that it could not use.
function SettleDeepKeys(const ATokens: TGocciaTokenList;
  const AKey, AEndIndex: Integer;
  var AScratch: TGocciaTypeGrammarScratch): Boolean;
var
  Reader: TTypeGrammarReader;
  // The names to read, the innermost last.
  Keys: array of Integer;
  Count, Key: Integer;
  Reading: TGocciaKeyReading;
begin
  Keys := nil;
  SetLength(Keys, 4);
  Keys[0] := AKey;
  Count := 1;
  while Count > 0 do
  begin
    Key := Keys[Count - 1];
    Dec(Count);
    InitReader(Reader, ATokens, Key, AEndIndex, False, AScratch);
    if Reader.KnowsKey(ATokens.At(Key).StartOffset, Reading) then
      Exit(False);
    // As inside another name, so that no ';' is looked for in it
    // (ReadHoldingNoStatementEnd).
    Reader.FExpressionDepth := 1;
    try
      Reader.SkipComputedName;
    except
      on ETypeGrammarFault do
        ;
      on ETypeGrammarTooDeep do
        if Reader.FDeepKey = Key then
          Reader.KeepKey(Key, krTooDeep)
        else if Reader.FDeepKey >= 0 then
        begin
          if Count + 2 > Length(Keys) then
            SetLength(Keys, Length(Keys) * 2);
          Keys[Count + 1] := Reader.FDeepKey;
          Inc(Count, 2);
        end
        else if not Reader.FHoldsDeepKey then
          Exit(False);
    end;
  end;
  Result := True;
end;

function TypeGrammarAccepts(const ATokens: TGocciaTokenList;
  const AContext: TGocciaTypeGrammarContext;
  const AStartIndex, AEndIndex: Integer;
  var AScratch: TGocciaTypeGrammarScratch): Boolean;
var
  Reader: TTypeGrammarReader;
  Error: TGocciaTypeGrammarError;
begin
  if AStartIndex >= AEndIndex then
    Exit(True);
  while True do
  begin
    InitReader(Reader, ATokens, AStartIndex, AEndIndex,
      AContext in AMBIENT_CONTEXTS, AScratch);
    try
      Reader.ReadRun(AContext);
      Exit(True);
    except
      on ETypeGrammarFault do
        Exit(False);
      on ETypeGrammarTooDeep do
        ;
    end;
    if (Reader.FDeepKey < 0) or
       not SettleDeepKeys(ATokens, Reader.FDeepKey, AEndIndex, AScratch) then
      Exit(not Reader.HasUnpairedBracket(Error));
  end;
end;

function ReadTypeGrammar(const ATokens: TGocciaTokenList;
  const AContext: TGocciaTypeGrammarContext;
  const AStartIndex, AEndIndex: Integer;
  var AScratch: TGocciaTypeGrammarScratch;
  out AError: TGocciaTypeGrammarError): Boolean;
var
  Reader: TTypeGrammarReader;
begin
  Result := True;
  AError.TokenIndex := -1;
  AError.Message := '';
  AError.Suggestion := '';
  if AStartIndex >= AEndIndex then
    Exit;
  InitReader(Reader, ATokens, AStartIndex, AEndIndex,
    AContext in AMBIENT_CONTEXTS, AScratch);
  try
    Reader.ReadRun(AContext);
  except
    on E: ETypeGrammarFault do
    begin
      Result := False;
      AError.TokenIndex := E.TokenIndex;
      AError.Message := E.Text;
      AError.Suggestion := E.Suggestion;
    end;
    on ETypeGrammarTooDeep do
      Result := not Reader.HasUnpairedBracket(AError);
  end;
end;

end.
