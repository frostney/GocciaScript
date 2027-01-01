unit Goccia.JSX.Transformer;

{$I Goccia.inc}

interface

uses
  Classes,
  SysUtils,

  Goccia.Error,
  Goccia.Keywords.Contextual,
  Goccia.Keywords.Reserved,
  Goccia.Lexer,
  Goccia.OriginMap,
  Goccia.Parser,
  Goccia.SourceMap,
  Goccia.StringBuffer;

const
  DEFAULT_JSX_FACTORY_NAME = 'createElement';
  DEFAULT_JSX_FRAGMENT_NAME = 'Fragment';

type
  { The lexical pieces of JSX itself, which never reach the lexer: an element
    is rewritten whole, so its tag names, attribute names, punctuation, text
    and attribute strings exist only in the input. Recorded only when a caller
    opts in, as the lexer records comments. The code inside an expression
    container is copied, so the lexer tokenizes it and none of it is here.
    The comments the rewrite removes are in the result's Comments. }
  TGocciaJSXTokenKind = (jtkPunctuator, jtkJSXIdentifier, jtkIdentifier,
    jtkJSXText, jtkString);

  TGocciaJSXToken = record
    Kind: TGocciaJSXTokenKind;
    StartOffset: Integer;  // 0-based into the input, inclusive
    EndOffset: Integer;    // 0-based into the input, exclusive
  end;

  TGocciaJSXTokenArray = array of TGocciaJSXToken;

  TGocciaJSXTransformResult = record
    Source: string;
    SourceMap: TGocciaSourceMap;
    { Which bytes of the output are which bytes of the input. The source map
      answers the debugger's question; this answers the editor's. See
      [ADR 0118](../../docs/adr/0118-original-file-source-ranges.md). }
    OriginMap: TGocciaOriginMap;
    { In source order, and empty unless tokens were asked for. See
      [ADR 0163](../../docs/adr/0163-goccia-ast-reports-the-committed-token-stream.md). }
    Tokens: TGocciaJSXTokenArray;
    { The comments the rewrite removed, so the lexer never sees them: those
      between attributes and those in a container that holds nothing else.
      Measured in the input, in source order, and empty unless comments were
      asked for. Every other comment is copied and the lexer records it. }
    Comments: TGocciaCommentSpanArray;
  end;

procedure WarnIfJSXExtensionMismatch(const AFilePath: string);

type
  TGocciaJSXTransformer = class
  private
    type
      // ltkLineBreak is a line break after an expression's end: it reads as
      // an operator, since a statement may start on the next line, but the
      // expression may also go on there.
      TLastTokenKind = (ltkNone, ltkExpressionEnd, ltkOperator, ltkLineBreak);
      TScanContext = (scSource, scAttributes, scChildren, scExpression);
      TForHeader = record
        Depth: Integer;
        SawOf: Boolean;
      end;
      // The places an expression container stands in, which its diagnostics
      // name: a child, an attribute's value, a spread attribute and a spread
      // child.
      TContainerKind = (ckChild, ckAttribute, ckSpreadAttribute,
        ckSpreadChild);
      // A brace copied and not yet closed: whether it holds members, as a
      // class's or an interface's body, an object literal and an object type
      // do, and how deep parentheses nest where it opens.
      // IsClass marks a class's body, where a `:` that is no conditional's
      // starts a type annotation (NoteColon), and EndsStatement a brace whose
      // `}` ends a statement, a block's or an interface's body, after which
      // another statement may start on the same line: `if (v) {} <b />`.
      // ReadsValue marks a brace that holds members while a member's value is
      // read, from a property's `:` or a field's `=` to the next `,`, `;` or
      // member: no member starts in it (IsMemberStart).
      TOpenBrace = record
        HoldsMembers: Boolean;
        IsClass: Boolean;
        EndsStatement: Boolean;
        ReadsValue: Boolean;
        ParenDepth: Integer;
      end;
      // The body a head waits for: a class's, an interface's or a function
      // declaration's, and whether its `}` ends a statement.
      TBodyKind = (bykClass, bykInterface, bykFunction);
      TOpenBody = record
        BraceCount: Integer;
        ParenDepth: Integer;
        Kind: TBodyKind;
        EndsStatement: Boolean;
      end;
      // A level of nesting: the top level, a parenthesis, a square bracket or
      // a brace copied and not yet closed, or a template's substitution.
      // Questions counts the `?` of conditionals in it that wait for their
      // `:`, CasePending whether a `case` in it waits for its `:`, OpenBefore
      // is the FLastSignificant before its opener, and AtMemberStart whether
      // a square bracket opened where a member's name starts, `[k]?<T>()`.
      TNestKind = (nkTop, nkParen, nkSquare, nkBrace, nkSubstitution);
      // A tag name: a name (`div`, `my-element`, `Foo`), a namespaced name
      // (`svg:rect`) or a member name (`ui.Button`).
      TJSXTagNameKind = (tnkName, tnkNamespaced, tnkMember);
      TNestLevel = record
        Kind: TNestKind;
        Questions: Integer;
        CasePending: Boolean;
        OpenBefore: Integer;
        AtMemberStart: Boolean;
        DeclarationOpen: Boolean;
      end;
      // Where the decorator being read stands: before a class's member, before
      // a statement (a class declaration), or neither.
      TDecoratorKind = (dkNone, dkMember, dkStatement);
      // An element read inside an expression container: its input positions,
      // Finish exclusive, the line and column after it, and whether it spans
      // lines.
      TElementSpan = record
        Start: Integer;
        Finish: Integer;
        EndLine: Integer;
        EndColumn: Integer;
        HasLineBreak: Boolean;
      end;
  private
    FSource: string;
    FPos: Integer;
    FLine: Integer;
    FColumn: Integer;
    FOutputLine: Integer;
    FOutputColumn: Integer;
    FOutput: TStringBuffer;
    FSourceMap: TGocciaSourceMap;
    FOriginRuns: TGocciaOriginRuns;
    FFactoryName: string;
    FFragmentName: string;
    FLastTokenKind: TLastTokenKind;
    // Parenthesis nesting, and the `for (...)` headers open within it,
    // innermost last: `of` is a keyword only at the top level of one.
    FParenDepth: Integer;
    FForHeaders: array of TForHeader;
    FForPending: Boolean;
    // The depths of the open parentheses that are an `if`, `while`, `for` or
    // `with` statement's header, innermost last, and whether the word before
    // the next `(` asks for one. A statement follows such a header's `)`, so
    // an operand may start there: `if (ok) /re/.test(s)` is a regex.
    FHeaderDepths: array of Integer;
    FHeaderPending: Boolean;
    // How deep expression containers and template substitutions nest, each
    // read by a TransformSource of its own.
    FExpressionDepth: Integer;
    // Whether the container read last goes in parentheses: one that holds a
    // `<` outside its own parentheses and braces, since written next to each
    // other in the factory's call, `f < a` and `b > (c)` would read as one
    // call with type arguments, and one that holds a comma expression, which
    // is one value (CheckContainer).
    FContainerNeedsParentheses: Boolean;
    // How many expression containers are being read; inside one the elements
    // read are noted in FElementSpans, innermost element's first, and those an
    // element holds are dropped when it ends, so a container finds there the
    // elements of its own text (CheckContainer).
    FContainerDepth: Integer;
    FElementSpans: array of TElementSpan;
    FElementSpanCount: Integer;
    // The parser that reads a container's text when no element stands in it
    // (CheckContainer), and its lexer, over this source; nil before the first
    // is asked for. A container's transformer uses the same two.
    FCheckParser: TGocciaParser;
    FCheckLexer: TGocciaLexer;
    // Whether the program's parser inserts semicolons, which the parsers
    // that read a container's text do as it does.
    FAutomaticSemicolonInsertion: Boolean;
    FHasJSX: Boolean;
    FFileName: string;
    FJSXDepth: Integer;
    FCollectTokens: Boolean;
    FTokens: TGocciaJSXTokenArray;
    FTokenCount: Integer;
    FCollectComments: Boolean;
    FComments: TGocciaCommentSpanArray;
    FCommentCount: Integer;
    // Where the last type argument list that did not close stopped scanning.
    // A list that starts before it would stop there too (IsJSXStart).
    FTypeArgumentsScannedTo: Integer;
    // Where the last type found in an expression ends (NoteTypeAfterWord,
    // NoteNewTypeArguments): before that no `<` opens an element. And how far
    // the search for one has read: an `as` before that is in a type.
    FTypeEnd: Integer;
    FTypeScannedTo: Integer;
    // The parser that says where the type arguments after a `new` end
    // (NoteNewTypeArguments), and its lexer; nil before the first is asked
    // for. A container's transformer uses the same two (TransformContainerAt),
    // since the parser remembers which `<` opens no list.
    FListParser: TGocciaParser;
    FListLexer: TGocciaLexer;
    // FNewEnd is the FLastSignificant at which the last `new` ends; any token
    // after it moves FLastSignificant on, but an element, which is not copied,
    // resets FNewEnd (TransformSource). In a TypeScript file (FIsTypeScript)
    // a `<` after a `new` and its callee may open type arguments. There,
    // FCalleeEnd is the FLastSignificant at which the callee read last ends,
    // or goes on after a `.` or `#`, and FCalleeBrackets holds the depths of
    // the open parentheses and square brackets that belong to a callee,
    // innermost last (NoteCalleeWord, NoteCalleeOperator).
    FIsTypeScript: Boolean;
    FNewEnd: Integer;
    // The FLastSignificant at which the last `function` keyword ends.
    FFunctionEnd: Integer;
    // The FLastSignificant at which the last head ends that a type parameter
    // list may follow, on the next line too (NoteDeclarationHead): a class's
    // or a function's keyword or name, or an interface's or a type alias's
    // name.
    FTypeParametersMayFollow: Integer;
    // The keyword that a declaration's name may follow, and the
    // FLastSignificant at which it ends.
    FDeclarationKeyword: string;
    FDeclarationKeywordEnd: Integer;
    // The braces copied and not yet closed, innermost last (OpenBrace). And
    // the heads of classes and interfaces being read, innermost last, whose
    // body is the next brace that opens where its keyword stands: how many
    // braces and how deep parentheses are open there (ExpectBody).
    FBraces: array of TOpenBrace;
    FBraceCount: Integer;
    FBodies: array of TOpenBody;
    FBodyCount: Integer;
    // The FLastSignificant of the last `:` that ends a `case`, a `default`
    // or a label, whose block holds statements (NoteColon).
    FStatementColon: Integer;
    // The levels of nesting, the top level first and the innermost last
    // (PushNest, PopNest), and the OpenBefore of the level closed last. Each
    // level holds the `?`s of conditionals that wait for their `:`, whether a
    // `case` waits for its `:`, and whether a `let`, `const`, `var` or `using`
    // declaration is open on it.
    FNest: array of TNestLevel;
    FNestCount: Integer;
    FClosedOpenBefore: Integer;
    // The FLastSignificant at which the last name ends that stands where a
    // member's name starts, in a brace that holds members (NoteMemberName),
    // or 0; and whether a `#` stood there. A `?` right after such a name
    // marks an optional member, `m?<T>(t: T): T`, and is no conditional's.
    FMemberNameEnd: Integer;
    FHashAtMemberStart: Boolean;
    // The FLastSignificant of a generator method's `*` where a member's name
    // starts, `*m<T>() {}`, or 0; and of the last `*` right after `function`.
    FGeneratorStarEnd: Integer;
    FFunctionStarEnd: Integer;
    // The FLastSignificant of the last optional member's `?`.
    FOptionalMemberEnd: Integer;
    // The FLastSignificant of the `)` that closed a statement's header last,
    // and of a type alias's last character: a brace right after either opens
    // a block (OpenBrace).
    FHeaderCloseEnd: Integer;
    FAliasTypeLast: Integer;
    // Whether the last word stood at the start of a line after an
    // expression's end, where a statement may start: a label (NoteColon).
    FLastWordAfterBreak: Boolean;
    // The token kind before the word being copied (CopyIdentifierOrKeyword).
    FWordKindBefore: TLastTokenKind;
    // Where the last word ends, the FLastSignificant before it and the token
    // kind before it (NoteStatementWord).
    FLastWordEnd: Integer;
    FLastWordBefore: Integer;
    FLastWordKindBefore: TLastTokenKind;
    // Where the decorator being read last ends, after its `@`, its name, its
    // dotted names or its parentheses, and where it stands (CopyOperator).
    FDecoratorEnd: Integer;
    FDecoratorKind: TDecoratorKind;
    // Where the scan of the last type parameter list that did not close
    // stopped: a `<` before it opens none either (NoteTypeParameterList).
    // So for the type of a type alias (NoteAliasType), a return type after a
    // `)` that no `=>` follows (ArrowReturnTypeFollows) and the type
    // arguments of a heritage clause (NoteHeritageTypeArguments).
    FTypeParametersFailedAt: Integer;
    FAliasTypeFailedAt: Integer;
    FReturnTypeFailedAt: Integer;
    FCalleeEnd: Integer;
    // FNewTypeArgumentsEnd is the FLastSignificant of the `>` that closes type
    // arguments after a callee: a template there goes on with the callee, as
    // one right after the callee does (`new A<B>`t`.C<D>()`).
    FNewTypeArgumentsEnd: Integer;
    FBracketDepth: Integer;
    FCalleeBrackets: array of Integer;
    // The last character copied that is neither whitespace nor part of a
    // comment, 0 before the first: the end of the token before a `<`.
    FLastSignificant: Integer;
    // Constructs left to copy before the next look at the run's limits
    // (Goccia.NativeLimits CheckCompileLimits).
    FLimitCountdown: Integer;
    // The input position at which AdvanceInput next looks, every
    // COMPILE_LIMIT_STEPS characters: a long string, template, comment or run
    // of text is one construct.
    FNextCharLook: Integer;

    function Peek: Char; {$IFDEF FPC}inline;{$ENDIF}
    // One step of a loop that reads the source by index: ASteps counts down,
    // and the step that takes it to 0 looks at the run's limits.
    procedure CountStep(var ASteps: Integer); {$IFDEF FPC}inline;{$ENDIF}
    function PeekAt(const AOffset: Integer): Char; {$IFDEF FPC}inline;{$ENDIF}
    function IsAtEnd: Boolean; {$IFDEF FPC}inline;{$ENDIF}
    procedure AdvanceInput; {$IFDEF FPC}inline;{$ENDIF}
    function CurrentChar: Char; {$IFDEF FPC}inline;{$ENDIF}

    procedure RaiseJSXError(const AMessage: string); overload;
    procedure RaiseJSXError(const AMessage: string;
      const ALine, AColumn: Integer); overload;
    procedure RequireScanProgress(var AGuardPosition: Integer;
      const AContext: TScanContext);
    function ScanContextName(const AContext: TScanContext): string;
    function IsUnsupportedAttributeChar(const AChar: Char): Boolean;
    function DescribeOffenderChar(const AIndex: Integer): string;

    procedure Emit(const AText: string);
    procedure EmitMapped(const AText: string; const ASourceLine, ASourceColumn: Integer);
    procedure EmitSourceChar; {$IFDEF FPC}inline;{$ENDIF}
    procedure EmitLineBreaks(const ACount: Integer);
    procedure AddIdentityMapping;
    procedure AnchorOrigin; {$IFDEF FPC}inline;{$ENDIF}
    { AStart and AEnd are 1-based input positions, AEnd exclusive, which is
      how every scan loop here holds them. }
    procedure NoteToken(const AKind: TGocciaJSXTokenKind;
      const AStart, AEnd: Integer);
    procedure NoteComment(const AKind: TGocciaCommentKind;
      const AStart, AEnd: Integer);
    procedure NoteNestedComments(const AComments: TGocciaCommentSpanArray);
    procedure NoteNestedTokens(const ATokens: TGocciaJSXTokenArray);

    procedure CopyChar;
    procedure CopyString(const AQuote: Char);
    procedure CopyTemplate;
    procedure CopyRegexLiteral;
    procedure CopyLineComment;
    procedure CopyBlockComment;
    function CopyIdentifierOrKeyword: string;
    function TokenKindAfterWord(const AWord: string;
      const AStart, ABefore: Integer): TLastTokenKind;
    procedure NoteTypeAfterWord(const AWord: string;
      const AStart, AOperandEnd: Integer);
    procedure NoteNewTypeArguments;
    procedure NoteCalleeWord(const AWord: string; const ABefore: Integer);
    procedure NoteDeclarationHead(const AWord: string;
      const AStart, ABefore: Integer);
    procedure NoteCalleeOperator(const ABefore: Integer);
    function CalleeMayStart(const ABefore: Integer): Boolean;
    function IsMemberName(const AStart: Integer): Boolean;
    function EndsInKeyword(const AEnd: Integer;
      const AKeyword: string): Boolean;
    function HasLineBreakBetween(const AStart, AEnd: Integer): Boolean;
    procedure CopyNumber;
    procedure CopyOperator;
    procedure OpenParen;
    function CloseParen: Boolean;
    procedure OpenBrace(const ABefore: Integer);
    function CloseBrace: Boolean;
    procedure ExpectBody(const AKind: TBodyKind;
      const AEndsStatement: Boolean);
    function IsStatementStart(const ABefore: Integer;
      const AKindBefore: TLastTokenKind): Boolean;
    function InStatements: Boolean;
    procedure NoteStatementWord(const AWord: string;
      const AStart, ABefore: Integer);
    procedure NoteColon(const ABefore: Integer);
    procedure NoteQuestion(const ABefore: Integer);
    procedure NoteTypeAnnotation;
    function ArrowReturnTypeFollows: Boolean;
    procedure NoteAliasType;
    procedure NoteTypeParameterList;
    procedure NoteMemberName(const ABefore: Integer;
      const AKindBefore: TLastTokenKind; const AWord: string = '');
    function IsMemberStart(const ABefore: Integer;
      const AKindBefore: TLastTokenKind;
      const AOpensSquare: Boolean = False): Boolean;
    function MemberStartsAt(const ABefore: Integer;
      const AKindBefore: TLastTokenKind;
      const AOpensSquare: Boolean = False): Boolean;
    function ArrowReturnTypeAfter(const ABefore: Integer): Boolean;
    function ClosesFunctionParameters: Boolean;
    function ClosesCallArguments: Boolean;
    function ListParser: TGocciaParser;
    procedure NoteCallTypeArguments(const AAfterOptionalChain: Boolean);
    procedure NoteHeritageTypeArguments;
    procedure PushNest(const AKind: TNestKind; const ABefore: Integer;
      const AKindBefore: TLastTokenKind);
    procedure PopNest;
    function InMembers: Boolean;
    function NamesNamespaceBody(const ABefore: Integer): Boolean;
    procedure DropBodies(const AHere: Boolean);
    function IsForOfKeyword(const AStart: Integer): Boolean;
    function InForHeader: Boolean;

    function IsJSXContext: Boolean;
    function IsJSXStart: Boolean;
    function CharAt(const AIndex: Integer): Char; {$IFDEF FPC}inline;{$ENDIF}
    function OpensTypeParameterList(const ANameStart: Integer): Boolean;
    function OpensMethodTypeParameters: Boolean;
    function StartsAssignmentExpression: Boolean;
    function IsSpreadAt(const AIndex: Integer): Boolean;
    function FollowsOperand: Boolean;
    function FollowsOptionalChain: Boolean;
    function FollowsMemberDot: Boolean;
    function RegexMayStart: Boolean;
    function NameStartsAt(const AIndex: Integer): Boolean;
    function IdentifierEndAt(const AIndex: Integer): Integer;
    function IsIdentifierStart(const AChar: Char): Boolean; {$IFDEF FPC}inline;{$ENDIF}
    function IsIdentifierPart(const AChar: Char): Boolean; {$IFDEF FPC}inline;{$ENDIF}

    procedure TransformJSXElement;
    function ReadJSXTagName(out AKind: TJSXTagNameKind;
      out ALineBreaks: Integer): string;
    function TagNameIsString(const ATagName: string;
      const AKind: TJSXTagNameKind): Boolean;
    function JSXNameEndAt(const AIndex: Integer): Integer;
    function SkipTriviaAt(const AIndex: Integer): Integer;
    function SkipQuotedAt(const AIndex, ADepth: Integer): Integer;
    function JSXTypeArgumentsStart(const AIndex: Integer): Integer;
    function JSXTypeArgumentsEnd(const AStart: Integer;
      out AStoppedAt: Integer): Integer;
    function PassQuotedOrComment(var AIndex: Integer;
      out AUnclosed: Boolean): Boolean;
    function BracketsEndAt(const AStart: Integer;
      out AStoppedAt: Integer): Integer;
    function TypeEndAt(const AStart, ADepth: Integer;
      out AStoppedAt: Integer): Integer;
    function TypeArgumentsEndAt(const AStart, ADepth: Integer;
      out AStoppedAt: Integer): Integer;
    procedure CopyJSXTypeArguments(const ATagName: string);
    procedure EmitJSXAttributes(const ALeadingNewlines: Integer;
      out AHadAttributes: Boolean);
    procedure EmitJSXChildren(const ATagName: string;
      const AStartLine, AStartColumn: Integer);
    function CollectJSXText: string;
    function IsCommentOnlyJSXExpression(out AClosingBrace: Integer;
      var AComments: TGocciaCommentSpanArray): Boolean;
    procedure CopyJSXExpression(const AKind: TContainerKind;
      const AAttributeName: string);
    function TransformContainerAt(const AKind: TContainerKind;
      const AAttributeName: string;
      out AResult: TGocciaJSXTransformResult): Integer;
    procedure CheckContainer(const AKind: TContainerKind;
      const AAttributeName: string; const AStart, AStartLine, AStartColumn,
      AFirstElement: Integer);
    function ContainerName(const AKind: TContainerKind;
      const AAttributeName: string): string;
    procedure PositionAt(const AIndex, AFromIndex, AFromLine,
      AFromColumn: Integer; out ALine, AColumn: Integer);
    procedure ExpectJSXClosingTag(const ATagName: string);
    function TrimJSXWhitespace(const AText: string): string;
    function EscapeJSXString(const AText: string): string;
    function FormatPropertyKey(const AName: string): string;

    procedure SkipWhitespace;
    function SkipTagTrivia: Integer;
    procedure ScanPragmas;
    procedure TransformSource(const AContainer: Boolean);
    procedure Initialize(const ASource, AFileName, AFactoryName,
      AFragmentName: string; const ACollectTokens, ACollectComments: Boolean);
  public
    class function Transform(const ASource: string;
      const AFileName: string = '';
      const AFactoryName: string = DEFAULT_JSX_FACTORY_NAME;
      const AFragmentName: string = DEFAULT_JSX_FRAGMENT_NAME;
      const ACollectTokens: Boolean = False;
      const ACollectComments: Boolean = False;
      const AAutomaticSemicolonInsertion: Boolean = False):
      TGocciaJSXTransformResult;
  end;

implementation

uses
  Goccia.Error.Messages,
  Goccia.FileExtensions,
  Goccia.JSX.CharacterReferences,
  Goccia.NativeLimits,
  Goccia.NestingLimit,
  Goccia.TextEncoding,
  Goccia.TextSemantics,
  Goccia.Token;

const
  INITIAL_TOKEN_CAPACITY = 64;
  // Levels of nesting room made at the start, doubled when they fill.
  INITIAL_NEST_CAPACITY = 8;

  // The characters that end an operator after which an operand may start.
  OPERAND_MAY_FOLLOW_CHARS = ['(', '[', ',', ':', '?', '=', '<', '+', '-', '*',
    '/', '%', '&', '|', '^', '~', '!'];

  // Defence-in-depth bound on JSX nesting recursion. Real JSX rarely nests
  // beyond a few dozen levels; this fires when the transformer's open-tag
  // detection runs away on non-JSX input (e.g. regex content the transformer
  // has misclassified). Without this, a runaway descent silently consumes the
  // worker thread's stack until FPC_STACKCHECK traps and the testrunner
  // watchdog has to orphan the worker.
  MAX_JSX_DEPTH = 256;

  // Scan contexts reported by RequireScanProgress, so a stalled loop names the
  // construct it was scanning rather than a bare position.
  JSX_CONTEXT_SOURCE = 'source';
  JSX_CONTEXT_ATTRIBUTES = 'attribute list';
  JSX_CONTEXT_CHILDREN = 'children';
  JSX_CONTEXT_EXPRESSION = 'expression';

  // Rendering for an offending non-ASCII character: its code point in hex, at
  // least two digits (DescribeOffenderChar).
  JSX_CODE_POINT_ESCAPE_PREFIX = '\x';
  JSX_CODE_POINT_ESCAPE_DIGITS = 2;

  // The decoded characters EscapeJSXString writes as a \u escape: NUL, the
  // two line terminators a string literal may hold raw, and a surrogate
  // that a reference names on its own.
  JSX_NUL_CODE_POINT = 0;
  JSX_LINE_SEPARATOR_CODE_POINT = $2028;
  JSX_PARAGRAPH_SEPARATOR_CODE_POINT = $2029;
  JSX_SURROGATE_START = $D800;
  JSX_SURROGATE_END = $DFFF;
  JSX_BMP_MAX_CODE_POINT = $FFFF;
  JSX_UNICODE_ESCAPE_PREFIX = '\u';
  JSX_UNICODE_ESCAPE_DIGITS = 4;

// ES2026 §12.3 LineTerminator :: <LF> | <CR> | <LS> | <PS>, as positions count them (#2949)
function EndsLine(const AChar: Char): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := IsSourceLineTerminator(AChar);
end;

// Whether the line after the character at AIndex is a new one, as the lexer
// counts lines: a CR LF ends one line, at its LF.
function EndsLineAt(const AText: string; const AIndex: Integer): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := EndsLine(AText[AIndex]) and not ((AText[AIndex] = #13) and
    (AIndex < Length(AText)) and (AText[AIndex + 1] = #10));
end;

// Whether AChar is white space or ends a line, outside ASCII too: a no-break
// space separates words as a space does.
function IsWhiteSpace(const AChar: Char): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := CharInSet(AChar, [' ', #9..#13]) or
    ((AChar >= #128) and IsECMAScriptWhitespaceCodePoint(Ord(AChar)));
end;

// Whether AChar is outside ASCII and part of a name (`π`, `größe`): the engine
// reads every such character that is no white space as one.
function IsNonASCIINamePart(const AChar: Char): Boolean; {$IFDEF FPC}inline;{$ENDIF}
begin
  Result := (AChar >= #128) and
    not IsECMAScriptWhitespaceCodePoint(Ord(AChar));
end;

procedure WarnIfJSXExtensionMismatch(const AFilePath: string);
begin
  if not IsJSXNativeExtension(ExtractFileExt(AFilePath)) then
    WriteLn(Format('Warning: JSX syntax found in %s — consider using a .jsx or .tsx extension', [AFilePath]));
end;

class function TGocciaJSXTransformer.Transform(const ASource: string;
  const AFileName: string;
  const AFactoryName: string;
  const AFragmentName: string;
  const ACollectTokens: Boolean;
  const ACollectComments: Boolean;
  const AAutomaticSemicolonInsertion: Boolean): TGocciaJSXTransformResult;
var
  Transformer: TGocciaJSXTransformer;
begin
  Transformer := TGocciaJSXTransformer.Create;
  try
    Transformer.Initialize(ASource, AFileName, AFactoryName, AFragmentName,
      ACollectTokens, ACollectComments);
    Transformer.FAutomaticSemicolonInsertion := AAutomaticSemicolonInsertion;
    try
      Transformer.ScanPragmas;
      Transformer.TransformSource(False);
      // The end of the input is a position every map needs and no copy
      // records: a file whose last construct is JSX ends in synthesized text.
      Transformer.AnchorOrigin;
      Result.Source := Transformer.FOutput.ToString;
      if Transformer.FHasJSX then
      begin
        Result.SourceMap := Transformer.FSourceMap;
        Transformer.FSourceMap := nil;
        Result.OriginMap := TGocciaOriginMap.Create(Transformer.FOriginRuns,
          Length(ASource));
        SetLength(Transformer.FTokens, Transformer.FTokenCount);
        Result.Tokens := Transformer.FTokens;
        SetLength(Transformer.FComments, Transformer.FCommentCount);
        Result.Comments := Transformer.FComments;
      end
      else
      begin
        // Nothing was rewritten, so the output is the input and every offset
        // already is an original one. A map would say only that.
        Result.Source := ASource;
        Result.SourceMap := nil;
        Result.OriginMap := nil;
        Result.Tokens := nil;
        Result.Comments := nil;
      end;
    finally
      Transformer.FListParser.Free;
      Transformer.FListLexer.Free;
      Transformer.FCheckParser.Free;
      Transformer.FCheckLexer.Free;
      Transformer.FSourceMap.Free;
    end;
  finally
    Transformer.Free;
  end;
end;

// The state a transformer starts from, at the start of ASource.
procedure TGocciaJSXTransformer.Initialize(const ASource, AFileName,
  AFactoryName, AFragmentName: string; const ACollectTokens,
  ACollectComments: Boolean);
begin
  FFileName := AFileName;
  FIsTypeScript := IsTypeScriptFileName(AFileName);
  FSource := ASource;
  FPos := 1;
  FNextCharLook := COMPILE_LIMIT_STEPS;
  FLine := 1;
  FColumn := 1;
  FOutputLine := 1;
  FOutputColumn := 1;
  FFactoryName := AFactoryName;
  FFragmentName := AFragmentName;
  FLastTokenKind := ltkNone;
  FHasJSX := False;
  FJSXDepth := 0;
  FCollectTokens := ACollectTokens;
  FTokenCount := 0;
  FCollectComments := ACollectComments;
  FCommentCount := 0;
  SetLength(FNest, INITIAL_NEST_CAPACITY);
  FNestCount := 1;
  FNest[0].Kind := nkTop;
  FNest[0].Questions := 0;
  FNest[0].CasePending := False;
  FNest[0].OpenBefore := 0;
  FNest[0].AtMemberStart := False;
  FNest[0].DeclarationOpen := False;
  FOutput := TStringBuffer.Create(Length(ASource));
  FSourceMap := TGocciaSourceMap.Create('');
  FSourceMap.AddSource('');
end;

function TGocciaJSXTransformer.Peek: Char;
begin
  if FPos > Length(FSource) then
    Result := #0
  else
    Result := FSource[FPos];
end;

procedure TGocciaJSXTransformer.CountStep(var ASteps: Integer);
begin
  Dec(ASteps);
  if ASteps <= 0 then
    CheckCompileLimits(ASteps);
end;

function TGocciaJSXTransformer.PeekAt(const AOffset: Integer): Char;
var
  Idx: Integer;
begin
  Idx := FPos + AOffset;
  if (Idx < 1) or (Idx > Length(FSource)) then
    Result := #0
  else
    Result := FSource[Idx];
end;

function TGocciaJSXTransformer.IsAtEnd: Boolean;
begin
  Result := FPos > Length(FSource);
end;

procedure TGocciaJSXTransformer.AdvanceInput;
begin
  if FPos >= FNextCharLook then
  begin
    CheckCompileLimitsNow;
    FNextCharLook := FPos + COMPILE_LIMIT_STEPS;
  end;
  if EndsLineAt(FSource, FPos) then
  begin
    Inc(FLine);
    FColumn := 1;
  end
  else
    Inc(FColumn);
  Inc(FPos);
end;

function TGocciaJSXTransformer.CurrentChar: Char;
begin
  Result := FSource[FPos];
end;

// A diagnostic at the scan position.
procedure TGocciaJSXTransformer.RaiseJSXError(const AMessage: string);
begin
  RaiseJSXError(AMessage, FLine, FColumn);
end;

// Every transformer diagnostic is raised here, through one overload or the
// other, so preprocessor failures reach the host as ordinary positioned
// syntax errors instead of a bare Exception the CLI can only print as
// "Error: <message>".
procedure TGocciaJSXTransformer.RaiseJSXError(const AMessage: string;
  const ALine, AColumn: Integer);
begin
  raise TGocciaSyntaxError.Create(AMessage, ALine, AColumn, FFileName, nil);
end;

function TGocciaJSXTransformer.ScanContextName(
  const AContext: TScanContext): string;
begin
  case AContext of
    scAttributes: Result := JSX_CONTEXT_ATTRIBUTES;
    scChildren: Result := JSX_CONTEXT_CHILDREN;
    scExpression: Result := JSX_CONTEXT_EXPRESSION;
  else
    Result := JSX_CONTEXT_SOURCE;
  end;
end;

// ':' opens a JSXNamespacedName (`xlink:href`) and bytes at or above #128 are
// the lead bytes of a non-ASCII identifier. Both are legitimate JSX that this
// transformer does not implement yet, so a stall on one is a missing feature
// rather than evidence that the source was never JSX.
function TGocciaJSXTransformer.IsUnsupportedAttributeChar(
  const AChar: Char): Boolean;
begin
  Result := (AChar = ':') or (AChar >= #128);
end;

// The character at AIndex as the diagnostic names it. A non-ASCII one is
// rendered as '\x' and its code point in hex, so the message stays ASCII on its
// way into the CLI's JSON error envelope while still naming the exact
// character: the whole code point of a surrogate pair (the source is UTF-16),
// or the code unit of an unpaired surrogate.
function TGocciaJSXTransformer.DescribeOffenderChar(const AIndex: Integer): string;
var
  CodePoint: Cardinal;
  CodeUnits: Integer;
begin
  if AIndex > Length(FSource) then
    Exit(#0);
  if FSource[AIndex] < #128 then
    Exit(FSource[AIndex]);
  TryReadCodePointAtAllowSurrogates(FSource, AIndex, CodePoint, CodeUnits);
  Result := JSX_CODE_POINT_ESCAPE_PREFIX +
    LowerCase(IntToHex(CodePoint, JSX_CODE_POINT_ESCAPE_DIGITS));
end;

// Progress guard for the scanning loops. Each loop that can reach a character
// none of its branches consume calls this once per iteration with its own guard
// variable, initialised to 0 (FPos is 1-based, so the first iteration always
// passes). A stalled FPos means the transformer is scanning input that only
// looked like JSX — a child `<T,` among an element's children is enough to
// get here — and without the guard the loop spins forever at 100% CPU
// instead of reporting the error.
procedure TGocciaJSXTransformer.RequireScanProgress(var AGuardPosition: Integer;
  const AContext: TScanContext);
var
  Offender: Char;
  Rendered: string;
begin
  if FPos > AGuardPosition then
  begin
    AGuardPosition := FPos;
    // Each construct a scan loop copies counts toward the next look at the
    // run's limits.
    Dec(FLimitCountdown);
    if FLimitCountdown <= 0 then
      CheckCompileLimits(FLimitCountdown);
    Exit;
  end;

  Offender := Peek;
  Rendered := DescribeOffenderChar(FPos);
  if (AContext = scAttributes) and IsUnsupportedAttributeChar(Offender) then
    RaiseJSXError(Format('JSX: Unsupported attribute syntax at "%s"',
      [Rendered]))
  else
    RaiseJSXError(Format(
      'JSX: Unexpected character "%s" in %s (likely runaway scan on non-JSX input)',
      [Rendered, ScanContextName(AContext)]));
end;

procedure TGocciaJSXTransformer.Emit(const AText: string);
var
  I: Integer;
begin
  FOutput.Append(AText);
  for I := 1 to Length(AText) do
  begin
    if EndsLineAt(AText, I) then
    begin
      Inc(FOutputLine);
      FOutputColumn := 1;
    end
    else
      Inc(FOutputColumn);
  end;
end;

procedure TGocciaJSXTransformer.EmitMapped(const AText: string;
  const ASourceLine, ASourceColumn: Integer);
begin
  FSourceMap.AddMapping(FOutputLine, FOutputColumn - 1, 0,
    ASourceLine - 1, ASourceColumn - 1);
  Emit(AText);
end;

{ The one way a character of the input reaches the output. Every copy this
  transformer makes goes through here, which is what lets the origin map claim
  that the bytes it records are byte-for-byte the input's: the claim is
  structural rather than a convention every call site has to keep. Advancing
  is the caller's, because several of them copy a character and then look at
  it again. }
procedure TGocciaJSXTransformer.EmitSourceChar;
var
  C: Char;
begin
  C := FSource[FPos];
  FOriginRuns.NoteCopy(FOutput.Length, FPos - 1, 1);
  FOutput.AppendChar(C);
  if (C > ' ') and not IsWhiteSpace(C) then
    FLastSignificant := FPos;
  if EndsLineAt(FSource, FPos) then
  begin
    Inc(FOutputLine);
    FOutputColumn := 1;
  end
  else
    Inc(FOutputColumn);
end;

procedure TGocciaJSXTransformer.EmitLineBreaks(const ACount: Integer);
var
  I: Integer;
begin
  for I := 1 to ACount do
    Emit(#10);
end;

procedure TGocciaJSXTransformer.AddIdentityMapping;
begin
  FSourceMap.AddMapping(FOutputLine, FOutputColumn - 1, 0,
    FLine - 1, FColumn - 1);
end;

{ Ties the current output position to the current input position without
  claiming any text between them. Placed at the edges of a construct that is
  rewritten whole, so a range ending there still ends where the construct did
  rather than at the last character that happened to be copied. }
procedure TGocciaJSXTransformer.AnchorOrigin;
begin
  FOriginRuns.NoteAnchor(FOutput.Length, FPos - 1);
end;

procedure TGocciaJSXTransformer.NoteToken(const AKind: TGocciaJSXTokenKind;
  const AStart, AEnd: Integer);
begin
  if not FCollectTokens or (AEnd <= AStart) then
    Exit;
  if FTokenCount = Length(FTokens) then
    if FTokenCount = 0 then
      SetLength(FTokens, INITIAL_TOKEN_CAPACITY)
    else
      SetLength(FTokens, FTokenCount * 2);
  FTokens[FTokenCount].Kind := AKind;
  FTokens[FTokenCount].StartOffset := AStart - 1;
  FTokens[FTokenCount].EndOffset := AEnd - 1;
  Inc(FTokenCount);
end;

procedure TGocciaJSXTransformer.NoteComment(const AKind: TGocciaCommentKind;
  const AStart, AEnd: Integer);
begin
  if not FCollectComments or (AEnd <= AStart) then
    Exit;
  if FCommentCount = Length(FComments) then
    if FCommentCount = 0 then
      SetLength(FComments, INITIAL_TOKEN_CAPACITY)
    else
      SetLength(FComments, FCommentCount * 2);
  FComments[FCommentCount].Kind := AKind;
  FComments[FCommentCount].StartOffset := AStart - 1;
  FComments[FCommentCount].EndOffset := AEnd - 1;
  Inc(FCommentCount);
end;

{ Records comments measured elsewhere in this input: those an attribute
  expression's inner transformer removed, measured in this source, or a
  comment-only container's. }
procedure TGocciaJSXTransformer.NoteNestedComments(
  const AComments: TGocciaCommentSpanArray);
var
  I: Integer;
begin
  for I := 0 to High(AComments) do
    NoteComment(AComments[I].Kind, AComments[I].StartOffset + 1,
      AComments[I].EndOffset + 1);
end;

{ Records tokens measured elsewhere in this input: an attribute
  expression's, which an inner transformer measured in this source. }
procedure TGocciaJSXTransformer.NoteNestedTokens(
  const ATokens: TGocciaJSXTokenArray);
var
  I: Integer;
begin
  for I := 0 to High(ATokens) do
    NoteToken(ATokens[I].Kind, ATokens[I].StartOffset + 1,
      ATokens[I].EndOffset + 1);
end;

procedure TGocciaJSXTransformer.CopyChar;
begin
  EmitSourceChar;
  AdvanceInput;
end;

procedure TGocciaJSXTransformer.CopyString(const AQuote: Char);
begin
  CopyChar;
  while not IsAtEnd and (CurrentChar <> AQuote) do
  begin
    if CurrentChar = '\' then
      CopyChar;
    if not IsAtEnd then
      CopyChar;
  end;
  if not IsAtEnd then
    CopyChar;
  FLastTokenKind := ltkExpressionEnd;
end;

procedure TGocciaJSXTransformer.CopyTemplate;
begin
  CopyChar;
  while not IsAtEnd do
  begin
    if CurrentChar = '\' then
    begin
      CopyChar;
      if not IsAtEnd then
        CopyChar;
    end
    else if (CurrentChar = '$') and (PeekAt(1) = '{') then
    begin
      CopyChar;
      CopyChar;
      // A substitution is an expression, read as one: a brace, quote or
      // backtick in its strings, templates, comments, regular expressions
      // or elements does not end it, and its elements are transformed.
      FLastTokenKind := ltkOperator;
      PushNest(nkSubstitution, FLastSignificant, FLastTokenKind);
      TransformSource(True);
      PopNest;
      if not IsAtEnd then
        CopyChar;
    end
    else if CurrentChar = '`' then
    begin
      CopyChar;
      Break;
    end
    else
      CopyChar;
  end;
  FLastTokenKind := ltkExpressionEnd;
end;

procedure TGocciaJSXTransformer.CopyRegexLiteral;
var
  InClass: Boolean;
begin
  // Caller has determined CurrentChar = '/' and we are at an expression-start
  // position, so this is a regex literal (not division and not a comment —
  // line/block comment leads have already been filtered upstream).
  // Copy the regex body verbatim, honouring `\` escapes and `[...]` character
  // classes (where `/` does not terminate). Then copy any trailing flag
  // identifier characters (gimsuy and friends).
  CopyChar; // opening '/'
  InClass := False;
  while not IsAtEnd do
  begin
    case CurrentChar of
      '\':
      begin
        CopyChar;
        if not IsAtEnd then
          CopyChar;
      end;
      '[':
      begin
        InClass := True;
        CopyChar;
      end;
      ']':
      begin
        InClass := False;
        CopyChar;
      end;
      '/':
      begin
        if InClass then
          CopyChar
        else
        begin
          CopyChar;
          Break;
        end;
      end;
      #10, #13, Char(JSX_LINE_SEPARATOR_CODE_POINT),
      Char(JSX_PARAGRAPH_SEPARATOR_CODE_POINT):
        // Unterminated regex — bail to avoid scanning into the next line.
        Break;
    else
      CopyChar;
    end;
  end;
  // Trailing flag identifier characters.
  while not IsAtEnd and IsIdentifierPart(CurrentChar) do
    CopyChar;
  FLastTokenKind := ltkExpressionEnd;
end;

procedure TGocciaJSXTransformer.CopyLineComment;
var
  LastSignificant: Integer;
begin
  LastSignificant := FLastSignificant;
  while not IsAtEnd and not EndsLine(CurrentChar) do
    CopyChar;
  FLastSignificant := LastSignificant;
end;

procedure TGocciaJSXTransformer.CopyBlockComment;
var
  LastSignificant: Integer;
begin
  LastSignificant := FLastSignificant;
  CopyChar;
  CopyChar;
  while not IsAtEnd do
  begin
    if (CurrentChar = '*') and (PeekAt(1) = '/') then
    begin
      CopyChar;
      CopyChar;
      Break;
    end;
    CopyChar;
  end;
  FLastSignificant := LastSignificant;
end;

// A word: an identifier or keyword. A byte at or above #128 is part of a
// non-ASCII name (`π`, `größe`), which the engine reads as an identifier, so
// it ends an operand too: `π / 2` divides.
function TGocciaJSXTransformer.CopyIdentifierOrKeyword: string;
var
  Before, OperandEnd, Start: Integer;
  KindBefore: TLastTokenKind;
begin
  Start := FPos;
  Before := FLastSignificant;
  KindBefore := FLastTokenKind;
  FWordKindBefore := KindBefore;
  OperandEnd := 0;
  // An object literal's `}` ends an operand too, `{ m: 1 } as T`, but not a
  // class member's body.
  if FollowsOperand or ((FLastTokenKind = ltkExpressionEnd) and
     (FLastSignificant > 0) and (FSource[FLastSignificant] = '}') and
     (not InMembers or FBraces[FBraceCount - 1].ReadsValue)) then
    OperandEnd := FLastSignificant;
  while not IsAtEnd and (IsIdentifierPart(CurrentChar) or
        IsNonASCIINamePart(CurrentChar)) do
    CopyChar;
  Result := Copy(FSource, Start, FPos - Start);
  // `let` and `x: T` on the next line declare x.
  FLastWordAfterBreak := (KindBefore = ltkLineBreak) and
    not (EndsInKeyword(Before, KEYWORD_LET) or
         EndsInKeyword(Before, KEYWORD_CONST) or
         EndsInKeyword(Before, KEYWORD_VAR) or
         EndsInKeyword(Before, KEYWORD_USING));
  // A decorator's name, `@d` and `@a.b`.
  if (FDecoratorKind <> dkNone) and (Before = FDecoratorEnd) and
     CharInSet(FSource[Before], ['@', '.']) then
    FDecoratorEnd := FLastSignificant;
  NoteMemberName(Before, KindBefore, Result);
  FLastTokenKind := TokenKindAfterWord(Result, Start, Before);
  NoteTypeAfterWord(Result, Start, OperandEnd);
  NoteCalleeWord(Result, Before);
  NoteDeclarationHead(Result, Start, Before);
  NoteStatementWord(Result, Start, Before);
end;

{ Notes the head of a declaration or expression that a type parameter list
  may follow, which AWord, just copied at AStart after the FLastSignificant
  ABefore, ends: the keyword `class` or `function`, or the name after one, or
  the name after `interface` or `type` on the keyword's line. TypeScript reads
  a `<` after such a head as the list's, wherever the line breaks
  (parseTypeParameters), and an interface or a type alias only with its name
  on the keyword's line (nextTokenIsIdentifierOnSameLine): a `type` or an
  `interface` before a line break is a name. }
procedure TGocciaJSXTransformer.NoteDeclarationHead(const AWord: string;
  const AStart, ABefore: Integer);
var
  Next: Char;
  NextStart: Integer;
  Starts: Boolean;
begin
  if IsMemberName(AStart) then
    Exit;
  if (FDeclarationKeywordEnd > 0) and (ABefore = FDeclarationKeywordEnd) and
     not IsReservedWord(AWord) and (AWord <> KEYWORD_IMPLEMENTS) and
     ((FDeclarationKeyword = KEYWORD_CLASS) or
      (FDeclarationKeyword = KEYWORD_FUNCTION) or
      not HasLineBreakBetween(ABefore + 1, AStart)) then
  begin
    FTypeParametersMayFollow := FLastSignificant;
    if FDeclarationKeyword = KEYWORD_INTERFACE then
      ExpectBody(bykInterface, True)
    else if FDeclarationKeyword = KEYWORD_TYPE then
      NoteAliasType;
    FDeclarationKeywordEnd := 0;
    Exit;
  end;
  if (AWord = KEYWORD_CLASS) or (AWord = KEYWORD_FUNCTION) or
     (AWord = KEYWORD_INTERFACE) or (AWord = KEYWORD_TYPE) then
  begin
    // A word that a `:`, `=`, `;`, `,`, `}`, `)`, `?`, `!` or `as` follows
    // is a name, `{ class: "a" }`, `class = 1`, `{ class as k }`; so is one
    // that a `(` follows, `get class()`, but for `function`, and one where a
    // member's name starts, in a class's body, an object literal or an
    // object type: after its `{`, a `;`, a `,` or a `}`, or on the line
    // after an operand.
    NextStart := SkipTriviaAt(FPos);
    Next := CharAt(NextStart);
    if CharInSet(Next, [':', '=', ';', ',', '}', ')', '?', '!']) or
       ((Next = '(') and (AWord <> KEYWORD_FUNCTION)) or
       ((Copy(FSource, NextStart, Length(KEYWORD_AS)) = KEYWORD_AS) and
        not IsIdentifierPart(CharAt(NextStart + Length(KEYWORD_AS)))) then
      Exit;
    if InMembers and ((ABefore = 0) or
       CharInSet(FSource[ABefore], ['{', ';', ',', '}']) or
       (HasLineBreakBetween(ABefore + 1, AStart) and
        not CharInSet(FSource[ABefore], OPERAND_MAY_FOLLOW_CHARS))) then
      Exit;
    // A type alias or an interface is a statement: `for (const type of xs)`
    // names a binding.
    if ((AWord = KEYWORD_INTERFACE) or (AWord = KEYWORD_TYPE)) and
       not IsStatementStart(ABefore, FWordKindBefore) then
      Exit;
    FDeclarationKeyword := AWord;
    FDeclarationKeywordEnd := FLastSignificant;
    if (AWord = KEYWORD_CLASS) or (AWord = KEYWORD_FUNCTION) then
      FTypeParametersMayFollow := FLastSignificant;
    // A declaration is a statement, and another may follow its body on the
    // same line: `function f() {} <b />`.
    if AWord = KEYWORD_CLASS then
      ExpectBody(bykClass, IsStatementStart(ABefore, FWordKindBefore))
    else if AWord = KEYWORD_FUNCTION then
    begin
      // `async function f() {}` is a declaration where the `async` starts a
      // statement, on the same line as `function`.
      if (ABefore > 0) and (ABefore = FLastWordEnd) and
         EndsInKeyword(ABefore, KEYWORD_ASYNC) and
         not HasLineBreakBetween(ABefore + 1, AStart) then
        Starts := IsStatementStart(FLastWordBefore, FLastWordKindBefore)
      else
        Starts := IsStatementStart(ABefore, FWordKindBefore);
      if Starts then
        ExpectBody(bykFunction, True);
    end;
  end;
end;

// The next brace that opens here is the body of the class, interface or
// function declaration, as AKind says, whose head is being read, and
// AEndsStatement says whether its `}` ends a statement.
procedure TGocciaJSXTransformer.ExpectBody(const AKind: TBodyKind;
  const AEndsStatement: Boolean);
begin
  if FBodyCount = Length(FBodies) then
    SetLength(FBodies, 2 * FBodyCount + 4);
  FBodies[FBodyCount].BraceCount := FBraceCount;
  FBodies[FBodyCount].ParenDepth := FParenDepth;
  FBodies[FBodyCount].Kind := AKind;
  FBodies[FBodyCount].EndsStatement := AEndsStatement;
  Inc(FBodyCount);
end;

// Whether a statement starts after the FLastSignificant ABefore, whose token
// kind was AKindBefore: where statements stand, at the start of the input,
// after a `;`, `{` or `}`, a statement's header, a `case`'s, a `default`'s
// or a label's `:`, a decorator that stands where a statement starts, an
// `export`, a `default`, a `declare` or an `abstract`, or on the line after
// an expression's end.
function TGocciaJSXTransformer.IsStatementStart(const ABefore: Integer;
  const AKindBefore: TLastTokenKind): Boolean;
begin
  Result := InStatements and ((ABefore = 0) or
    CharInSet(FSource[ABefore], [';', '{', '}']) or
    (AKindBefore = ltkLineBreak) or (ABefore = FStatementColon) or
    ((ABefore = FDecoratorEnd) and (FDecoratorKind = dkStatement) and
     (FSource[ABefore] <> '@')) or
    (ABefore = FHeaderCloseEnd) or EndsInKeyword(ABefore, KEYWORD_EXPORT) or
    EndsInKeyword(ABefore, KEYWORD_DEFAULT) or
    EndsInKeyword(ABefore, KEYWORD_DECLARE) or
    EndsInKeyword(ABefore, KEYWORD_ABSTRACT));
end;

(* Notes the type parameter list that opens at FPos as a type (FTypeEnd), so
  that no `<` in its constraints and defaults opens an element: one after a
  declaration's head (NoteDeclarationHead), and one with a `(` after it after
  a member's name (`m<T extends { f: <U>() => U }>() {}`) or where a generic
  arrow function starts (OpensTypeParameterList). *)
procedure TGocciaJSXTransformer.NoteTypeParameterList;
var
  Head: Boolean;
  ListEnd, NameStart, StoppedAt: Integer;
begin
  if FPos < FTypeParametersFailedAt then
    Exit;
  Head := (FTypeParametersMayFollow > 0) and
    (FLastSignificant = FTypeParametersMayFollow);
  if not Head and
     not ((FMemberNameEnd > 0) and (FLastSignificant = FMemberNameEnd)) and
     not ((FOptionalMemberEnd > 0) and
          (FLastSignificant = FOptionalMemberEnd)) then
  begin
    if not IsJSXContext then
      Exit;
    NameStart := SkipTriviaAt(FPos + 1);
    if not NameStartsAt(NameStart) or
       not StartsAssignmentExpression or
       not OpensTypeParameterList(NameStart) then
      Exit;
  end;
  ListEnd := JSXTypeArgumentsEnd(FPos, StoppedAt);
  if ListEnd = 0 then
  begin
    // A `<` that the scan passed is not scanned again, so the pass stays
    // linear.
    if StoppedAt > FTypeParametersFailedAt then
      FTypeParametersFailedAt := StoppedAt;
    Exit;
  end;
  if not Head and (CharAt(SkipTriviaAt(ListEnd)) <> '(') then
    Exit;
  FTypeEnd := ListEnd;
  if ListEnd > FTypeScannedTo then
    FTypeScannedTo := ListEnd;
end;

(* Notes the type of the type alias whose name was just copied, as a type
  (FTypeEnd): what stands between the `=` after the name, and its type
  parameter list if any, and the type's end. An element holds a `/`, which no
  type does, so none can start in it: `type R = () => { m` and `<T>(t: T): T }`
  on the next line is a method signature. *)
procedure TGocciaJSXTransformer.NoteAliasType;
var
  Next, TypeEnd, StoppedAt: Integer;
begin
  if (FPos < FTypeScannedTo) or (FPos < FAliasTypeFailedAt) then
    Exit;
  Next := SkipTriviaAt(FPos);
  if CharAt(Next) = '<' then
  begin
    Next := JSXTypeArgumentsEnd(Next, StoppedAt);
    if Next = 0 then
    begin
      // `type A<` repeated: a name before where the scan stopped is not
      // scanned again, so the pass stays linear.
      if StoppedAt > FAliasTypeFailedAt then
        FAliasTypeFailedAt := StoppedAt;
      Exit;
    end;
    Next := SkipTriviaAt(Next);
  end;
  if (CharAt(Next) <> '=') or CharInSet(CharAt(Next + 1), ['=', '>']) then
    Exit;
  TypeEnd := TypeEndAt(Next + 1, 0, StoppedAt);
  if StoppedAt > FTypeScannedTo then
    FTypeScannedTo := StoppedAt;
  if TypeEnd = 0 then
    Exit;
  FTypeEnd := TypeEnd;
  FAliasTypeLast := TypeEnd - 1;
end;

// Heads that end with no body: those in a brace that closed, and with AHere
// the one whose body would open here, where a `;` came (`class = 1;`).
procedure TGocciaJSXTransformer.DropBodies(const AHere: Boolean);
begin
  while (FBodyCount > 0) and
        ((FBodies[FBodyCount - 1].BraceCount > FBraceCount) or
         (AHere and (FBodies[FBodyCount - 1].BraceCount = FBraceCount) and
          (FBodies[FBodyCount - 1].ParenDepth = FParenDepth))) do
    Dec(FBodyCount);
end;

(* Notes the brace just copied, after the FLastSignificant ABefore: whether it
  holds members, whose names a type parameter list may follow on the next
  line (IsJSXStart). A class's or an interface's body does, and so does a
  brace where an operand may start, which opens an object literal or an
  object type: after a `(`, `[`, `,`, `:`, `?`, `=`, `<` or another operator
  but `=>` and `>`, after a spread's `...`, and after a keyword that an
  operand or a type follows, `keyof` and `extends` among them. A `:` that
  ends a `case`, a `default` or a label (NoteColon), a return type `void`,
  and an operator's last character after an operand (`i++`, `/x/`) come
  before a block. Every other brace, a block's or a function body's, holds
  statements. *)
procedure TGocciaJSXTransformer.OpenBrace(const ABefore: Integer);
var
  HoldsMembers, OperandMayStart, IsClass, EndsStatement: Boolean;
  BodyEnd, StoppedAt: Integer;
  C: Char;
begin
  OperandMayStart := (ABefore > 0) and
    (CharInSet(FSource[ABefore], OPERAND_MAY_FOLLOW_CHARS) or
     EndsInKeyword(ABefore, KEYWORD_EXTENDS) or
     EndsInKeyword(ABefore, KEYWORD_KEYOF));
  // A brace where an operand may start, in a head, opens an object type in
  // it, `extends B<{ a: 1 }>`, `<A = {}>` or `<T extends { id: string }>`,
  // and the body is still to come.
  IsClass := False;
  EndsStatement := False;
  if (FBodyCount > 0) and
     (FBraceCount = FBodies[FBodyCount - 1].BraceCount) and
     (FParenDepth = FBodies[FBodyCount - 1].ParenDepth) and
     not OperandMayStart then
  begin
    Dec(FBodyCount);
    HoldsMembers := FBodies[FBodyCount].Kind <> bykFunction;
    IsClass := FBodies[FBodyCount].Kind = bykClass;
    EndsStatement := FBodies[FBodyCount].EndsStatement;
    // An interface's body is a type, which holds no element.
    if FBodies[FBodyCount].Kind = bykInterface then
    begin
      if FPos > FTypeScannedTo then
      begin
        BodyEnd := BracketsEndAt(FPos - 1, StoppedAt);
        if StoppedAt > FTypeScannedTo then
          FTypeScannedTo := StoppedAt;
        // Up to its `}`, after which a statement may start (CloseBrace).
        if BodyEnd > 0 then
          FTypeEnd := BodyEnd - 1;
      end;
    end;
  end
  else if ABefore = 0 then
  begin
    HoldsMembers := False;
    EndsStatement := True;
  end
  // Right after a template substitution's `${` or an expression container's
  // `{` an operand starts: an object literal.
  else if (FNest[FNestCount - 1].Kind = nkSubstitution) and
     (ABefore = FNest[FNestCount - 1].OpenBefore) then
    HoldsMembers := True
  // The block of a `case`, a `default` or a label holds statements, and so
  // does one after a statement's header, or after a type alias that a line
  // break ended (`type Z = void` and `{` on the next line).
  else if (ABefore = FStatementColon) or (ABefore = FHeaderCloseEnd) or
     (ABefore = FAliasTypeLast) then
  begin
    HoldsMembers := False;
    EndsStatement := True;
  end
  // So does the body of a function whose return type is `void`, or a type
  // predicate's `void`.
  else if (ABefore = FLastWordEnd) and EndsInKeyword(ABefore, KEYWORD_VOID) and
     (FLastWordBefore > 0) and
     (CharInSet(FSource[FLastWordBefore], [':', '|', '&', '>']) or
      EndsInKeyword(FLastWordBefore, KEYWORD_IS)) then
    HoldsMembers := False
  // `extends {` opens an object type, in a head or a conditional type.
  else if EndsInKeyword(ABefore, KEYWORD_EXTENDS) then
    HoldsMembers := True
  else
  begin
    C := FSource[ABefore];
    if IsIdentifierPart(C) or IsNonASCIINamePart(C) then
      HoldsMembers := EndsInKeyword(ABefore, KEYWORD_RETURN) or
         EndsInKeyword(ABefore, KEYWORD_THROW) or
         EndsInKeyword(ABefore, KEYWORD_CASE) or
         EndsInKeyword(ABefore, KEYWORD_YIELD) or
         EndsInKeyword(ABefore, KEYWORD_AWAIT) or
         EndsInKeyword(ABefore, KEYWORD_TYPEOF) or
         EndsInKeyword(ABefore, KEYWORD_VOID) or
         EndsInKeyword(ABefore, KEYWORD_DELETE) or
         EndsInKeyword(ABefore, KEYWORD_IN) or
         EndsInKeyword(ABefore, KEYWORD_INSTANCEOF) or
         EndsInKeyword(ABefore, KEYWORD_DEFAULT) or
         EndsInKeyword(ABefore, KEYWORD_KEYOF)
    // Not the last character of a postfix operator, a regular expression or
    // a non-null assertion, after which a block starts.
    else if CharInSet(C, OPERAND_MAY_FOLLOW_CHARS) then
      HoldsMembers := not (FLastTokenKind in [ltkExpressionEnd, ltkLineBreak])
    else if C = '.' then
      HoldsMembers := (ABefore > 1) and (FSource[ABefore - 1] = '.')
    else
      HoldsMembers := False;
    // A block's brace at a statement's start, or after `else`, `do`, `try`,
    // `catch` or `finally`, and the body of a namespace, a module, an enum
    // or `declare global`, where statements stand.
    EndsStatement := not HoldsMembers and InStatements and
      (CharInSet(C, ['{', '}', ';']) or EndsInKeyword(ABefore, KEYWORD_ELSE) or
       EndsInKeyword(ABefore, KEYWORD_DO) or
       EndsInKeyword(ABefore, KEYWORD_TRY) or
       EndsInKeyword(ABefore, KEYWORD_CATCH) or
       EndsInKeyword(ABefore, KEYWORD_FINALLY) or
       EndsInKeyword(ABefore, KEYWORD_GLOBAL) or
       NamesNamespaceBody(ABefore));
  end;
  if FBraceCount = Length(FBraces) then
    SetLength(FBraces, 2 * FBraceCount + 4);
  FBraces[FBraceCount].HoldsMembers := HoldsMembers;
  FBraces[FBraceCount].IsClass := IsClass;
  FBraces[FBraceCount].EndsStatement := EndsStatement;
  FBraces[FBraceCount].ReadsValue := False;
  FBraces[FBraceCount].ParenDepth := FParenDepth;
  Inc(FBraceCount);
end;

(* Whether the brace after the FLastSignificant ABefore opens the body of a
  namespace, a module or an enum: whether that keyword comes before ABefore
  and, between the two, a name or names joined by dots (`namespace N.M`), or
  for a module a string (`module "x"`). *)
function TGocciaJSXTransformer.NamesNamespaceBody(
  const ABefore: Integer): Boolean;
var
  I, Steps: Integer;
  Quote: Char;

  procedure SkipWhiteSpaceBack;
  begin
    while (I > 0) and IsWhiteSpace(FSource[I]) do
    begin
      CountStep(Steps);
      Dec(I);
    end;
  end;

  function NamePartAt(const AIndex: Integer): Boolean;
  begin
    Result := (AIndex > 0) and (IsIdentifierPart(FSource[AIndex]) or
      IsNonASCIINamePart(FSource[AIndex]));
  end;

begin
  I := ABefore;
  Steps := COMPILE_LIMIT_STEPS;
  if (I > 0) and CharInSet(FSource[I], ['"', '''']) then
  begin
    Quote := FSource[I];
    Dec(I);
    while (I > 0) and (FSource[I] <> Quote) do
    begin
      CountStep(Steps);
      Dec(I);
    end;
    if I = 0 then
      Exit(False);
    Dec(I);
    SkipWhiteSpaceBack;
    Exit(EndsInKeyword(I, KEYWORD_MODULE));
  end;
  repeat
    if not NamePartAt(I) then
      Exit(False);
    while NamePartAt(I) do
    begin
      CountStep(Steps);
      Dec(I);
    end;
    SkipWhiteSpaceBack;
    if (I = 0) or (FSource[I] <> '.') then
      Break;
    Dec(I);
    SkipWhiteSpaceBack;
  until False;
  Result := EndsInKeyword(I, KEYWORD_NAMESPACE) or
    EndsInKeyword(I, KEYWORD_MODULE) or EndsInKeyword(I, KEYWORD_ENUM);
end;

// Closes a brace: whether its `}` ends a statement (TOpenBrace).
function TGocciaJSXTransformer.CloseBrace: Boolean;
begin
  Result := False;
  if FBraceCount > 0 then
  begin
    Dec(FBraceCount);
    Result := FBraces[FBraceCount].EndsStatement;
  end;
  DropBodies(False);
end;

// Whether members stand here: right in a brace that holds them, with no
// parentheses, square brackets, template substitution or expression container
// opened in it.
function TGocciaJSXTransformer.InMembers: Boolean;
begin
  Result := (FBraceCount > 0) and (FNest[FNestCount - 1].Kind = nkBrace) and
    FBraces[FBraceCount - 1].HoldsMembers and
    (FBraces[FBraceCount - 1].ParenDepth = FParenDepth);
end;

// Whether statements stand here: at the top, or right in a brace that holds
// them, with nothing opened in it, as InMembers says.
function TGocciaJSXTransformer.InStatements: Boolean;
begin
  if FBraceCount = 0 then
    Result := (FParenDepth = 0) and (FNest[FNestCount - 1].Kind = nkTop)
  else
    Result := (FNest[FNestCount - 1].Kind = nkBrace) and
      not FBraces[FBraceCount - 1].HoldsMembers and
      (FBraces[FBraceCount - 1].ParenDepth = FParenDepth);
end;

{ Notes the word AWord just copied at AStart, after the FLastSignificant
  ABefore, for NoteColon: where it ends, a `case` that starts a clause, and a
  declaration that `let`, `const`, `var` or `using` opens. }
procedure TGocciaJSXTransformer.NoteStatementWord(const AWord: string;
  const AStart, ABefore: Integer);
begin
  FLastWordEnd := FLastSignificant;
  FLastWordBefore := ABefore;
  FLastWordKindBefore := FWordKindBefore;
  if IsMemberName(AStart) or not InStatements then
    Exit;
  if AWord = KEYWORD_CASE then
  begin
    FNest[FNestCount - 1].CasePending := True;
    FNest[FNestCount - 1].Questions := 0;
  end
  // `let a = 1, f: <T>(t: T) => T;`: a name after the declaration's `,` is
  // declared too (NoteColon).
  else if (AWord = KEYWORD_LET) or (AWord = KEYWORD_CONST) or
     (AWord = KEYWORD_VAR) or (AWord = KEYWORD_USING) then
    FNest[FNestCount - 1].DeclarationOpen := True;
end;

// Opens a level after the FLastSignificant ABefore, whose token kind was
// AKindBefore.
procedure TGocciaJSXTransformer.PushNest(const AKind: TNestKind;
  const ABefore: Integer; const AKindBefore: TLastTokenKind);
begin
  if FNestCount = Length(FNest) then
    SetLength(FNest, 2 * FNestCount);
  FNest[FNestCount].Kind := AKind;
  FNest[FNestCount].Questions := 0;
  FNest[FNestCount].CasePending := False;
  FNest[FNestCount].OpenBefore := ABefore;
  FNest[FNestCount].AtMemberStart := (AKind = nkSquare) and
    MemberStartsAt(ABefore, AKindBefore, True);
  Inc(FNestCount);
end;

// Closes the innermost level, but never the top one, which a stray closing
// bracket does not close either.
procedure TGocciaJSXTransformer.PopNest;
begin
  if FNestCount > 1 then
  begin
    Dec(FNestCount);
    FClosedOpenBefore := FNest[FNestCount].OpenBefore;
  end
  else
    FClosedOpenBefore := 0;
end;

(* Whether a member's name starts after the FLastSignificant ABefore, whose
  token kind was AKindBefore, in a brace that holds members: after the brace,
  a `;`, a `,` or a `}`, a modifier such as `static` or `readonly`, a
  decorator, a generator's `*`, or on the line after an expression's end. None
  starts in a member's value (ReadsValue), `{ icon: set[k] ? <a /> : <b /> }`,
  but for a class's field, which a line break ends before a name, not before
  the `[` that AOpensSquare says opens here: `x = a` and `[k]` on the next
  line index a. A name in a type that the value holds is the type's, `x = 1 as`
  and `any` on the next line. *)
function TGocciaJSXTransformer.IsMemberStart(const ABefore: Integer;
  const AKindBefore: TLastTokenKind; const AOpensSquare: Boolean): Boolean;
begin
  if (ABefore = 0) or (FSource[ABefore] = '@') then
    Exit(False);
  if FBraces[FBraceCount - 1].ReadsValue and
     (AOpensSquare or not FBraces[FBraceCount - 1].IsClass or
      (AKindBefore <> ltkLineBreak) or (FLastSignificant < FTypeEnd)) then
    Exit(False);
  if FSource[ABefore] = '#' then
    Exit(FHashAtMemberStart);
  if FSource[ABefore] = '*' then
    Exit(ABefore = FGeneratorStarEnd);
  Result := CharInSet(FSource[ABefore], ['{', ';', ',', '}']) or
    (AKindBefore = ltkLineBreak) or
    ((ABefore = FDecoratorEnd) and (FDecoratorKind = dkMember)) or
    EndsInKeyword(ABefore, KEYWORD_STATIC) or
    EndsInKeyword(ABefore, KEYWORD_PUBLIC) or
    EndsInKeyword(ABefore, KEYWORD_PRIVATE) or
    EndsInKeyword(ABefore, KEYWORD_PROTECTED) or
    EndsInKeyword(ABefore, KEYWORD_READONLY) or
    EndsInKeyword(ABefore, KEYWORD_ABSTRACT) or
    EndsInKeyword(ABefore, KEYWORD_OVERRIDE) or
    EndsInKeyword(ABefore, KEYWORD_DECLARE) or
    EndsInKeyword(ABefore, KEYWORD_ACCESSOR) or
    EndsInKeyword(ABefore, KEYWORD_ASYNC) or
    EndsInKeyword(ABefore, KEYWORD_GET) or
    EndsInKeyword(ABefore, KEYWORD_SET);
end;

// Whether members stand here and one starts after ABefore (IsMemberStart):
// then the member before it has no value left to read.
function TGocciaJSXTransformer.MemberStartsAt(const ABefore: Integer;
  const AKindBefore: TLastTokenKind; const AOpensSquare: Boolean): Boolean;
begin
  Result := InMembers and IsMemberStart(ABefore, AKindBefore, AOpensSquare);
  if Result then
    FBraces[FBraceCount - 1].ReadsValue := False;
end;

// Notes the name just copied, a word AWord, a string or a number, after the
// FLastSignificant ABefore, whose token kind was AKindBefore: whether a
// member's name it is (FMemberNameEnd). An `in` or `instanceof` goes on with a
// member's value, on the next line too.
procedure TGocciaJSXTransformer.NoteMemberName(const ABefore: Integer;
  const AKindBefore: TLastTokenKind; const AWord: string);
begin
  if ((AWord = KEYWORD_IN) or (AWord = KEYWORD_INSTANCEOF)) and InMembers and
     FBraces[FBraceCount - 1].ReadsValue then
    FMemberNameEnd := 0
  else if MemberStartsAt(ABefore, AKindBefore) then
    FMemberNameEnd := FLastSignificant
  else
    FMemberNameEnd := 0;
end;

(* Notes the `?` just copied, after the FLastSignificant ABefore: a
  conditional's, whose `:` NoteColon is to pair with it, unless it is an
  optional chain's (`a?.b`), an optional member's, right after a member's name
  (`m?<T>(t: T): T`, `x?: T`), or an optional parameter's or tuple element's,
  before a `:`, `)`, `,`, `;` or `]`. An optional member's name ends an
  operand: no element follows it, and a `<` after it, on the next line too,
  is the member's type parameter list (IsJSXStart). *)
procedure TGocciaJSXTransformer.NoteQuestion(const ABefore: Integer);
var
  Next: Integer;
begin
  if (CurrentChar = '.') and not CharInSet(PeekAt(1), ['0'..'9']) then
    Exit;
  if (FMemberNameEnd > 0) and (ABefore = FMemberNameEnd) then
  begin
    FLastTokenKind := ltkExpressionEnd;
    FOptionalMemberEnd := FLastSignificant;
    Exit;
  end;
  Next := SkipTriviaAt(FPos);
  if CharInSet(CharAt(Next), [':', ')', ',', ';', ']']) then
    Exit;
  Inc(FNest[FNestCount - 1].Questions);
end;

(* Notes the `:` just copied, after the FLastSignificant ABefore. It pairs
  with a conditional's `?` (NoteQuestion), or ends a `case` clause's
  expression, a `default` or a label (`done:`, a name right after a `{`, `}`,
  `;`, `:`, a `)` such as an `if`'s or a loop's, a `]`, the end of a string
  or a template, an `else` or a `do`, or at the start of a line after an
  expression's end) where statements stand: the block after it holds
  statements (OpenBrace). Or it starts a type annotation (NoteTypeAnnotation),
  as TypeScript reads it: one in parentheses or square brackets, a
  parameter's, a tuple element's or an index signature's; one after a `)`, a
  return type; one right in a class's body, a member's; and one after the
  binding a `let`, `const`, `var` or `using` declares. Any other is a
  property's, in a brace that holds members, which an object literal's value
  follows. *)
procedure TGocciaJSXTransformer.NoteColon(const ABefore: Integer);
var
  Declared, Level: Integer;
  Kind: TNestKind;
begin
  Level := FNestCount - 1;
  // A `default`'s `:`, and a label's at the start of a line after an
  // expression's end, pair with no `?`: no valid source leaves a conditional
  // open there, but one whose first branch read as an arrow function with a
  // return type does, `let r = a ? (b) : y => y` and `lbl:` on the next line.
  if (FNest[Level].Questions > 0) and InStatements and (ABefore > 0) and
     (EndsInKeyword(ABefore, KEYWORD_DEFAULT) or
      ((ABefore = FLastWordEnd) and FLastWordAfterBreak)) then
  begin
    FNest[Level].Questions := 0;
    FStatementColon := FLastSignificant;
    Exit;
  end;
  if FNest[Level].Questions > 0 then
  begin
    // `a ? (b): T => b : c`: an arrow function's return type in the
    // conditional's branch, which a `=>` follows, takes no `?`; nor does a
    // function expression's, `a ? function (b): T { } : c`.
    if (FPos - 1 >= FTypeEnd) and ArrowReturnTypeAfter(ABefore) then
      Exit;
    if (ABefore > 0) and (FSource[ABefore] = ')') and (FPos - 1 >= FTypeEnd) and
       ClosesFunctionParameters then
    begin
      NoteTypeAnnotation;
      Exit;
    end;
    Dec(FNest[Level].Questions);
    Exit;
  end;
  // A type's own colons, an object type member's among them.
  if (FPos - 1 < FTypeEnd) or (FPos - 1 < FTypeScannedTo) then
    Exit;
  if FNest[Level].CasePending then
  begin
    // `case (a: number): number => 1:` ends at its last colon.
    if ArrowReturnTypeAfter(ABefore) then
      Exit;
    FNest[Level].CasePending := False;
    FStatementColon := FLastSignificant;
    Exit;
  end;
  if InStatements and (EndsInKeyword(ABefore, KEYWORD_DEFAULT) or
     ((ABefore > 0) and (ABefore = FLastWordEnd) and
      (FLastWordAfterBreak or (FLastWordBefore = 0) or
       CharInSet(FSource[FLastWordBefore],
         ['{', '}', ';', ':', ')', ']', '"', '''', '`']) or
       EndsInKeyword(FLastWordBefore, KEYWORD_ELSE) or
       EndsInKeyword(FLastWordBefore, KEYWORD_DO)))) then
  begin
    FStatementColon := FLastSignificant;
    Exit;
  end;
  Kind := FNest[Level].Kind;
  if (Kind in [nkParen, nkSquare]) or
     ((ABefore > 0) and (FSource[ABefore] = ')')) or
     ((Kind = nkBrace) and InMembers and FBraces[FBraceCount - 1].IsClass) then
    NoteTypeAnnotation
  else if InStatements and (ABefore > 0) then
  begin
    // `let x: T`, `let x!: T`, `const { a }: T` and `const [a]: T`.
    if (ABefore = FLastWordEnd) or
       ((FSource[ABefore] = '!') and (ABefore = FLastWordEnd + 1)) then
      Declared := FLastWordBefore
    else if CharInSet(FSource[ABefore], ['}', ']']) then
      Declared := FClosedOpenBefore
    else
      Declared := 0;
    if EndsInKeyword(Declared, KEYWORD_LET) or
       EndsInKeyword(Declared, KEYWORD_CONST) or
       EndsInKeyword(Declared, KEYWORD_VAR) or
       EndsInKeyword(Declared, KEYWORD_USING) or
       ((Declared > 0) and (FSource[Declared] = ',') and
        FNest[Level].DeclarationOpen) then
      NoteTypeAnnotation;
  end
  // A property's value follows its `:`.
  else if InMembers then
    FBraces[FBraceCount - 1].ReadsValue := True;
end;

// Notes the type annotation after the `:` just copied, as a type (FTypeEnd).
procedure TGocciaJSXTransformer.NoteTypeAnnotation;
var
  TypeEnd, StoppedAt: Integer;
begin
  TypeEnd := TypeEndAt(FPos, 0, StoppedAt);
  if StoppedAt > FTypeScannedTo then
    FTypeScannedTo := StoppedAt;
  if TypeEnd > 0 then
    FTypeEnd := TypeEnd;
end;

// Whether the `:` just copied, after a `)`, starts an arrow function's return
// type, which a `=>` follows: then it is noted as a type. A scan that finds
// none is not repeated for a `:` before where it stopped
// (FReturnTypeFailedAt), so the pass stays linear.
function TGocciaJSXTransformer.ArrowReturnTypeFollows: Boolean;
var
  TypeEnd, StoppedAt, Next: Integer;
begin
  if FPos < FReturnTypeFailedAt then
    Exit(False);
  TypeEnd := TypeEndAt(FPos, 0, StoppedAt);
  Result := False;
  if TypeEnd > 0 then
  begin
    Next := SkipTriviaAt(TypeEnd);
    Result := (CharAt(Next) = '=') and (CharAt(Next + 1) = '>');
  end;
  if Result then
  begin
    FTypeEnd := TypeEnd;
    if StoppedAt > FTypeScannedTo then
      FTypeScannedTo := StoppedAt;
  end
  else if StoppedAt > FReturnTypeFailedAt then
    FReturnTypeFailedAt := StoppedAt;
end;

// Whether the `:` just copied, after the FLastSignificant ABefore, starts an
// arrow function's return type (ArrowReturnTypeFollows): after a `)` that
// closed no call's arguments. `a ? f(b) : y => y` is a conditional, as in
// TypeScript.
function TGocciaJSXTransformer.ArrowReturnTypeAfter(
  const ABefore: Integer): Boolean;
begin
  Result := (ABefore > 0) and (FSource[ABefore] = ')') and
    not ClosesCallArguments and ArrowReturnTypeFollows;
end;

// Whether the `)` closed last, a level's that opened after FClosedOpenBefore,
// closed a call's arguments: a `(` right after an operand's end, a name that
// is no operator's keyword, a `)` or a `]`.
function TGocciaJSXTransformer.ClosesCallArguments: Boolean;
var
  B: Integer;
begin
  B := FClosedOpenBefore;
  if B = 0 then
    Exit(False);
  if CharInSet(FSource[B], [')', ']']) then
    Exit(True);
  if not (IsIdentifierPart(FSource[B]) or IsNonASCIINamePart(FSource[B])) then
    Exit(False);
  Result := not (EndsInKeyword(B, KEYWORD_ASYNC) or
    EndsInKeyword(B, KEYWORD_RETURN) or EndsInKeyword(B, KEYWORD_THROW) or
    EndsInKeyword(B, KEYWORD_CASE) or EndsInKeyword(B, KEYWORD_YIELD) or
    EndsInKeyword(B, KEYWORD_AWAIT) or EndsInKeyword(B, KEYWORD_TYPEOF) or
    EndsInKeyword(B, KEYWORD_VOID) or EndsInKeyword(B, KEYWORD_DELETE) or
    EndsInKeyword(B, KEYWORD_IN) or EndsInKeyword(B, KEYWORD_OF) or
    EndsInKeyword(B, KEYWORD_INSTANCEOF) or EndsInKeyword(B, KEYWORD_NEW) or
    EndsInKeyword(B, KEYWORD_ELSE) or EndsInKeyword(B, KEYWORD_DO) or
    EndsInKeyword(B, KEYWORD_EXTENDS) or EndsInKeyword(B, KEYWORD_DEFAULT));
end;

// Whether the `)` closed last closed a function expression's parameters:
// one that opened after `function`, the `*` right after it (FFunctionStarEnd)
// or the name after either.
function TGocciaJSXTransformer.ClosesFunctionParameters: Boolean;
var
  I, Steps: Integer;
begin
  I := FClosedOpenBefore;
  if I = 0 then
    Exit(False);
  if EndsInKeyword(I, KEYWORD_FUNCTION) then
    Exit(True);
  if FSource[I] = '*' then
    Exit(I = FFunctionStarEnd);
  if not (IsIdentifierPart(FSource[I]) or IsNonASCIINamePart(FSource[I])) then
    Exit(False);
  Steps := COMPILE_LIMIT_STEPS;
  while (I > 0) and (IsIdentifierPart(FSource[I]) or
        IsNonASCIINamePart(FSource[I])) do
  begin
    CountStep(Steps);
    Dec(I);
  end;
  while (I > 0) and IsWhiteSpace(FSource[I]) do
  begin
    CountStep(Steps);
    Dec(I);
  end;
  Result := (I > 0) and (EndsInKeyword(I, KEYWORD_FUNCTION) or
    (I = FFunctionStarEnd));
end;

{ Notes where the type that AWord brings into an expression ends, so that its
  last `>` is not read as a comparison, nor a `<` in it as an element: the
  type after an assertion's `as` or `satisfies`, which follow an operand on the
  same line. AStart is the word's position in FSource and AOperandEnd where the
  operand before it ends, or 0. }
procedure TGocciaJSXTransformer.NoteTypeAfterWord(const AWord: string;
  const AStart, AOperandEnd: Integer);
begin
  if (AStart < FTypeScannedTo) or (AOperandEnd = 0) or IsMemberName(AStart) then
    Exit;
  // `import { default as name }` holds no type.
  if ((AWord = KEYWORD_AS) or (AWord = KEYWORD_SATISFIES)) and
     not EndsInKeyword(AOperandEnd, KEYWORD_DEFAULT) and
     not HasLineBreakBetween(AOperandEnd + 1, AStart) then
    FTypeEnd := TypeEndAt(FPos, 0, FTypeScannedTo);
end;

{ Notes where the type arguments end that open at FPos, a `<` after a `new` and
  its callee in a TypeScript file, for what NoteTypeAfterWord notes a type for.
  What is between those angles can also be an operand,
  `new a < (f()) > /c/.test(d)`, so the parser says which it is: it reads the
  output of this pass, and a second answer that differed would refuse valid
  source. }
procedure TGocciaJSXTransformer.NoteNewTypeArguments;
var
  ListEnd: Integer;
begin
  ListEnd := ListParser.NewTypeArgumentsEnd(FPos - 1) + 1;
  // What does not read as a list is an expression, which may hold types.
  if ListEnd = 0 then
    Exit;
  FTypeEnd := ListEnd;
  FNewTypeArgumentsEnd := ListEnd - 1;
  if ListEnd > FTypeScannedTo then
    FTypeScannedTo := ListEnd;
end;

// The parser that NoteNewTypeArguments and NoteCallTypeArguments ask, made
// the first time one does.
function TGocciaJSXTransformer.ListParser: TGocciaParser;
begin
  if not Assigned(FListParser) then
  begin
    FListLexer := TGocciaLexer.Create(FSource, FFileName);
    // What the lexer refuses here is often an element's text, and each error
    // would copy every line of the source.
    FListLexer.OmitErrorSource := True;
    FListParser := TGocciaParser.CreateFromLexer(FListLexer, FFileName, nil);
  end;
  Result := FListParser;
end;

{ Notes where the type arguments end that open at FPos, a `<` after an operand
  on its line or after a `?.` in a TypeScript file, wherever the parser reads
  them: a call's, `h<string, <T>(x: T) => T>(1)` or `h?.<string, <T>(x: T) =>
  T>(1)`, and a value's, `const g = h<string, <T>(x: T) => T>;`, before what
  the file lets follow one (ADR 0351), so that no `<` in them opens an
  element. A `<<` whose second `<` opens a generic function type's type
  parameters opens them too, `h<<T>(x: T) => <U>(y: U) => U>(1)` (ADR 0377);
  the parser says so, and a `<<` that shifts is no list. }
procedure TGocciaJSXTransformer.NoteCallTypeArguments(
  const AAfterOptionalChain: Boolean);
var
  ListEnd: Integer;
begin
  ListEnd := ListParser.CallTypeArgumentsEnd(FPos - 1,
    AAfterOptionalChain) + 1;
  if ListEnd = 0 then
    Exit;
  FTypeEnd := ListEnd;
  if ListEnd > FTypeScannedTo then
    FTypeScannedTo := ListEnd;
end;

(* Notes the type arguments that open at FPos in the head of a class or an
  interface, after the operand of its `extends` or `implements`, as a type
  (FTypeEnd): TypeScript reads a `<` there as theirs, whatever follows them,
  `class C extends Map<string, <T>(x: T) => T> {}`. *)
procedure TGocciaJSXTransformer.NoteHeritageTypeArguments;
var
  ListEnd, StoppedAt: Integer;
begin
  if (FPos < FTypeParametersFailedAt) or (FBodyCount = 0) or
     not (FBodies[FBodyCount - 1].Kind in [bykClass, bykInterface]) or
     (FBodies[FBodyCount - 1].BraceCount <> FBraceCount) or
     (FBodies[FBodyCount - 1].ParenDepth <> FParenDepth) or
     (FLastTokenKind <> ltkExpressionEnd) then
    Exit;
  ListEnd := JSXTypeArgumentsEnd(FPos, StoppedAt);
  if ListEnd = 0 then
  begin
    if StoppedAt > FTypeParametersFailedAt then
      FTypeParametersFailedAt := StoppedAt;
    Exit;
  end;
  FTypeEnd := ListEnd;
  if ListEnd > FTypeScannedTo then
    FTypeScannedTo := ListEnd;
end;

// Whether what follows ABefore, the FLastSignificant before it, starts the
// callee of a `new`.
function TGocciaJSXTransformer.CalleeMayStart(const ABefore: Integer): Boolean;
begin
  Result := (FNewEnd > 0) and (ABefore = FNewEnd);
end;

// Notes a `new`, or the callee of one that AWord, just copied, starts or goes
// on. ABefore is the FLastSignificant before the word: in `x. new` it is the
// `.` of a member.
procedure TGocciaJSXTransformer.NoteCalleeWord(const AWord: string;
  const ABefore: Integer);
begin
  if FIsTypeScript and (CalleeMayStart(ABefore) or
     ((FCalleeEnd > 0) and (ABefore = FCalleeEnd) and
      CharInSet(FSource[ABefore], ['.', '#']))) then
    FCalleeEnd := FLastSignificant;
  if ((AWord = KEYWORD_NEW) or (AWord = KEYWORD_FUNCTION)) and
     not IsMemberName(ABefore + 1) then
  begin
    if AWord = KEYWORD_NEW then
      FNewEnd := FLastSignificant
    else
      FFunctionEnd := FLastSignificant;
  end;
end;

{ Notes the callee of a `new` that the character just copied starts, goes on or
  ends: an expression in brackets, a member after a `.` or in `[…]`, or a
  non-null assertion. What is in the brackets is read as any other source is,
  another `new` in it included. }
procedure TGocciaJSXTransformer.NoteCalleeOperator(const ABefore: Integer);
var
  GoesOn: Boolean;
begin
  // A control character, which the lexer refuses, is copied as an operator
  // too.
  if not FIsTypeScript or (FLastSignificant = ABefore) then
    Exit;
  GoesOn := (FCalleeEnd > 0) and (ABefore = FCalleeEnd);
  case FSource[FLastSignificant] of
    '.', '#':
      if GoesOn then
        FCalleeEnd := FLastSignificant;
    // TypeScript's non-null assertion, on the line of what it asserts.
    '!':
      if GoesOn and not HasLineBreakBetween(ABefore + 1, FLastSignificant) then
        FCalleeEnd := FLastSignificant;
    '(', '[':
      begin
        Inc(FBracketDepth);
        if CalleeMayStart(ABefore) or
           (GoesOn and (FSource[FLastSignificant] = '[')) then
        begin
          SetLength(FCalleeBrackets, Length(FCalleeBrackets) + 1);
          FCalleeBrackets[High(FCalleeBrackets)] := FBracketDepth;
        end;
      end;
    ')', ']':
      begin
        if (Length(FCalleeBrackets) > 0) and
           (FCalleeBrackets[High(FCalleeBrackets)] = FBracketDepth) then
        begin
          SetLength(FCalleeBrackets, Length(FCalleeBrackets) - 1);
          FCalleeEnd := FLastSignificant;
        end;
        if FBracketDepth > 0 then
          Dec(FBracketDepth);
      end;
  end;
end;

// Whether a line ends from AStart up to AEnd, in a comment too.
function TGocciaJSXTransformer.HasLineBreakBetween(const AStart,
  AEnd: Integer): Boolean;
var
  Index: Integer;
begin
  for Index := AStart to AEnd - 1 do
    if EndsLine(FSource[Index]) then
      Exit(True);
  Result := False;
end;

// Whether a word at AStart is a member's or a private name, whatever it
// spells: it stands right after a `.` or `#`, but not after a spread's `...`.
// The second dot of `1..return` is a member access on the number `1.`.
function TGocciaJSXTransformer.IsMemberName(const AStart: Integer): Boolean;
begin
  Result := (AStart > 1) and ((FSource[AStart - 1] = '#') or
    ((FSource[AStart - 1] = '.') and
     not ((AStart > 3) and (FSource[AStart - 2] = '.') and
          (FSource[AStart - 3] = '.'))));
end;

// Whether the word that ends at AEnd is AKeyword and no member's name.
function TGocciaJSXTransformer.EndsInKeyword(const AEnd: Integer;
  const AKeyword: string): Boolean;
var
  Start: Integer;
begin
  Start := AEnd - Length(AKeyword) + 1;
  Result := (Start >= 1) and
    (Copy(FSource, Start, Length(AKeyword)) = AKeyword) and
    ((Start = 1) or not (IsIdentifierPart(FSource[Start - 1]) or
     IsNonASCIINamePart(FSource[Start - 1]) or
     CharInSet(FSource[Start - 1], ['.', '#'])));
end;

// What a '/' after AWord would be: a regex after a word that expects an
// operand, a division after one that ends an expression. Reads FLastTokenKind
// as the token before AWord; AStart is the word's position in FSource and
// ABefore the FLastSignificant before it.
//
// `of` is the one contextual word here: a keyword, which a regex can follow,
// only in a for-of header, and an ordinary identifier everywhere else, where
// `of / 2` divides.
function TGocciaJSXTransformer.TokenKindAfterWord(const AWord: string;
  const AStart, ABefore: Integer): TLastTokenKind;
begin
  // `obj.return / 2` and `this.#in / 2` divide, and `obj.for(x)` opens no for
  // header. So it is with a space or a comment after the dot, which
  // FLastTokenKind tells from a number's: `1. in x`.
  if IsMemberName(AStart) or
     ((FLastTokenKind = ltkOperator) and IsMemberName(ABefore + 1)) then
  begin
    FForPending := False;
    FHeaderPending := False;
    Exit(ltkExpressionEnd);
  end;

  if AWord = KEYWORD_FOR then
    FForPending := True
  else if AWord <> KEYWORD_AWAIT then
    FForPending := False;
  if (AWord = KEYWORD_IF) or (AWord = KEYWORD_WHILE) or
     (AWord = KEYWORD_FOR) or (AWord = KEYWORD_WITH) or
     (AWord = KEYWORD_SWITCH) or (AWord = KEYWORD_CATCH) then
    FHeaderPending := True
  else if AWord <> KEYWORD_AWAIT then
    FHeaderPending := False;

  if (AWord = KEYWORD_RETURN) or (AWord = KEYWORD_THROW) or (AWord = KEYWORD_CASE) or
     (AWord = KEYWORD_NEW) or (AWord = KEYWORD_TYPEOF) or (AWord = KEYWORD_VOID) or
     (AWord = KEYWORD_DELETE) or (AWord = KEYWORD_IN) or (AWord = KEYWORD_INSTANCEOF) or
     (AWord = KEYWORD_YIELD) or (AWord = KEYWORD_AWAIT) or
     // A statement follows `else` and `do`, so an operand may start there.
     (AWord = KEYWORD_ELSE) or (AWord = KEYWORD_DO) then
    Result := ltkOperator
  else if (AWord = KEYWORD_OF) and IsForOfKeyword(AStart) then
    Result := ltkOperator
  // Not every `default`: a method of that name can have type parameters,
  // `default<T>(x: T) {}`, also on the line after a member named `export`.
  else if (AWord = KEYWORD_DEFAULT) and
          EndsInKeyword(ABefore, KEYWORD_EXPORT) and
          not HasLineBreakBetween(ABefore + 1, AStart) then
    Result := ltkOperator
  else
    Result := ltkExpressionEnd;
end;

// The `of` at AStart is the for-of keyword when it sits at the top level of
// the innermost open `for (...)` header, is that header's first, and follows
// the end of a binding. The token kind says whether a binding just ended — a
// name, `]`, `}`, or `)` — and comments leave it as it was. The word before
// rules out a declaration keyword: in `for (const of of xs)` the first `of`
// is the binding.
function TGocciaJSXTransformer.IsForOfKeyword(const AStart: Integer): Boolean;
var
  Header, Index, WordEnd, Steps: Integer;
  Word: string;
begin
  Result := False;
  Header := High(FForHeaders);
  if (Header < 0) or (FForHeaders[Header].Depth <> FParenDepth) or
     FForHeaders[Header].SawOf or (FLastTokenKind <> ltkExpressionEnd) then
    Exit;

  // Back over whitespace and block comments to the word before, if any. Like
  // every look ahead or back below that reads the source by index, it looks
  // at the run's limits every COMPILE_LIMIT_STEPS characters.
  Index := AStart - 1;
  Steps := COMPILE_LIMIT_STEPS;
  while Index >= 1 do
  begin
    CountStep(Steps);
    if IsWhiteSpace(FSource[Index]) then
      Dec(Index)
    else if (Index >= 2) and (FSource[Index] = '/') and
            (FSource[Index - 1] = '*') then
    begin
      Dec(Index, 2);
      while (Index >= 2) and
            not ((FSource[Index - 1] = '/') and (FSource[Index] = '*')) do
      begin
        CountStep(Steps);
        Dec(Index);
      end;
      Dec(Index, 2);
    end
    else
      Break;
  end;
  Word := '';
  if (Index >= 1) and IsIdentifierPart(FSource[Index]) then
  begin
    WordEnd := Index;
    while (Index >= 1) and IsIdentifierPart(FSource[Index]) do
    begin
      CountStep(Steps);
      Dec(Index);
    end;
    Word := Copy(FSource, Index + 1, WordEnd - Index);
  end;

  Result := (Word <> KEYWORD_CONST) and (Word <> KEYWORD_LET) and
    (Word <> KEYWORD_VAR) and (Word <> KEYWORD_USING);
  if Result then
    FForHeaders[Header].SawOf := True;
end;

function TGocciaJSXTransformer.InForHeader: Boolean;
begin
  Result := (Length(FForHeaders) > 0) and
    (FForHeaders[High(FForHeaders)].Depth = FParenDepth);
end;

procedure TGocciaJSXTransformer.OpenParen;
begin
  Inc(FParenDepth);
  if FHeaderPending then
  begin
    SetLength(FHeaderDepths, Length(FHeaderDepths) + 1);
    FHeaderDepths[High(FHeaderDepths)] := FParenDepth;
    FHeaderPending := False;
  end;
  if FForPending then
  begin
    SetLength(FForHeaders, Length(FForHeaders) + 1);
    FForHeaders[High(FForHeaders)].Depth := FParenDepth;
    FForHeaders[High(FForHeaders)].SawOf := False;
    FForPending := False;
  end;
end;

// Closes a parenthesis: whether it closed a statement's header.
function TGocciaJSXTransformer.CloseParen: Boolean;
begin
  if (Length(FForHeaders) > 0) and
     (FForHeaders[High(FForHeaders)].Depth = FParenDepth) then
    SetLength(FForHeaders, Length(FForHeaders) - 1);
  Result := (Length(FHeaderDepths) > 0) and
    (FHeaderDepths[High(FHeaderDepths)] = FParenDepth);
  if Result then
    SetLength(FHeaderDepths, Length(FHeaderDepths) - 1);
  if FParenDepth > 0 then
    Dec(FParenDepth);
end;

procedure TGocciaJSXTransformer.CopyNumber;
begin
  if (CurrentChar = '0') and CharInSet(PeekAt(1), ['x', 'X', 'b', 'B', 'o', 'O']) then
  begin
    CopyChar;
    CopyChar;
    while not IsAtEnd and CharInSet(CurrentChar, ['0'..'9', 'a'..'f', 'A'..'F', '_']) do
      CopyChar;
  end
  else
  begin
    while not IsAtEnd and CharInSet(CurrentChar, ['0'..'9', '_']) do
      CopyChar;
    // The first dot is the number's, whether digits stand on both sides of it
    // or on one (`.5`, `1. / 2`).
    if not IsAtEnd and (CurrentChar = '.') then
    begin
      CopyChar;
      while not IsAtEnd and CharInSet(CurrentChar, ['0'..'9', '_']) do
        CopyChar;
    end;
    if not IsAtEnd and CharInSet(CurrentChar, ['e', 'E']) then
    begin
      CopyChar;
      if not IsAtEnd and CharInSet(CurrentChar, ['+', '-']) then
        CopyChar;
      while not IsAtEnd and CharInSet(CurrentChar, ['0'..'9']) do
        CopyChar;
    end;
  end;
  if not IsAtEnd and CharInSet(CurrentChar, ['n']) then
    CopyChar;
  FLastTokenKind := ltkExpressionEnd;
end;

procedure TGocciaJSXTransformer.CopyOperator;
var
  C, Next: Char;
  PostfixBang, IsGeneratorStar: Boolean;
  Before: Integer;
  KindBefore: TLastTokenKind;
begin
  C := CurrentChar;
  Next := PeekAt(1);
  Before := FLastSignificant;
  KindBefore := FLastTokenKind;
  // Only a `(` right after `for`, `if`, `while`, `with`, `switch` or `catch`
  // opens a header: in `{ for: (n) / 2 }` the `:` ends the chance.
  if C <> '(' then
  begin
    FForPending := False;
    FHeaderPending := False;
  end;

  if ((C = '+') and (Next = '+')) or ((C = '-') and (Next = '-')) then
  begin
    CopyChar;
    CopyChar;
    FLastTokenKind := ltkExpressionEnd;
    Exit;
  end;

  if ((C = '=') and (Next = '>')) then
  begin
    CopyChar;
    CopyChar;
    FLastTokenKind := ltkOperator;
    Exit;
  end;

  if ((C = '&') and (Next = '&')) or ((C = '|') and (Next = '|')) or
     ((C = '?') and (Next = '?')) or ((C = '<') and (Next = '<')) or
     ((C = '>') and (Next = '>')) or ((C = '*') and (Next = '*')) then
  begin
    CopyChar;
    CopyChar;
    if not IsAtEnd and (CurrentChar = '=') then
      CopyChar;
    FLastTokenKind := ltkOperator;
    Exit;
  end;

  // A spread's last dot is no number's: `...1. / 2` divides.
  if (C = '.') and (Next = '.') and (PeekAt(2) = '.') then
  begin
    CopyChar;
    CopyChar;
    CopyChar;
    FLastTokenKind := ltkOperator;
    Exit;
  end;

  if (Next = '=') and CharInSet(C, ['+', '-', '*', '/', '%', '=', '!', '<', '>', '&', '|', '^']) then
  begin
    CopyChar;
    CopyChar;
    if not IsAtEnd and (CurrentChar = '=') then
      CopyChar;
    FLastTokenKind := ltkOperator;
    Exit;
  end;

  PostfixBang := (C = '!') and FollowsOperand;
  // A `*` after `function` is a generator head, never multiplication: neither
  // a JSX element (`function* <T>() {}`) nor a regex can start after it.
  IsGeneratorStar := (C = '*') and (FFunctionEnd > 0) and
    (FFunctionEnd = FLastSignificant);
  CopyChar;

  if C = '(' then
  begin
    PushNest(nkParen, Before, KindBefore);
    OpenParen;
    FLastTokenKind := ltkOperator;
  end
  else if C = ')' then
  begin
    PopNest;
    // `@d(a)` and `@(e)` end with their `)`.
    if (FDecoratorKind <> dkNone) and (FClosedOpenBefore > 0) and
       (FClosedOpenBefore = FDecoratorEnd) then
      FDecoratorEnd := FLastSignificant;
    if CloseParen then
    begin
      FLastTokenKind := ltkOperator;
      FHeaderCloseEnd := FLastSignificant;
    end
    else
      FLastTokenKind := ltkExpressionEnd;
  end
  else if C = ']' then
  begin
    FLastTokenKind := ltkExpressionEnd;
    // A computed name, `[k]?<T>(t: T): T`.
    if (FNestCount > 1) and FNest[FNestCount - 1].AtMemberStart then
      FMemberNameEnd := FLastSignificant
    else
      FMemberNameEnd := 0;
    PopNest;
  end
  else if C = '}' then
  begin
    PopNest;
    // After a block's `}` a statement may start: `if (v) {} <b />`.
    if CloseBrace then
      FLastTokenKind := ltkOperator
    else
      FLastTokenKind := ltkExpressionEnd;
  end
  else if C = '{' then
  begin
    OpenBrace(Before);
    PushNest(nkBrace, Before, KindBefore);
    FLastTokenKind := ltkOperator;
  end
  else if PostfixBang or IsGeneratorStar then
  begin
    FLastTokenKind := ltkExpressionEnd;
    // `function*` is a function's keyword as `function` is.
    if IsGeneratorStar then
    begin
      FFunctionStarEnd := FLastSignificant;
      FTypeParametersMayFollow := FLastSignificant;
      FDeclarationKeyword := KEYWORD_FUNCTION;
      FDeclarationKeywordEnd := FLastSignificant;
    end;
  end
  else
  begin
    FLastTokenKind := ltkOperator;
    if C = ':' then
      NoteColon(Before)
    else if C = '?' then
      NoteQuestion(Before)
    else if C = '#' then
      FHashAtMemberStart := MemberStartsAt(Before, KindBefore)
    else if C = '[' then
      PushNest(nkSquare, Before, KindBefore)
    // A generator method's `*`, `*m<T>() {}` and `async *m<T>() {}`.
    else if C = '*' then
    begin
      if MemberStartsAt(Before, KindBefore) then
        FGeneratorStarEnd := FLastSignificant;
    end
    // A field's value follows its `=`, and a `,` ends a property's.
    else if C = '=' then
    begin
      if InMembers then
        FBraces[FBraceCount - 1].ReadsValue := True;
    end
    // Not one in a type the value holds, `a as Map<K, V>` or `f<K, V>(x)`.
    // A conditional's branch holds no `,` of its own, so no `?` before one
    // waits for a `:` after it: `const r = a ? (b) : y => y, g: <T>() => T`,
    // where the first branch read as an arrow function with a return type.
    else if C = ',' then
    begin
      if FLastSignificant >= FTypeEnd then
        FNest[FNestCount - 1].Questions := 0;
      if InMembers and (FLastSignificant >= FTypeEnd) then
        FBraces[FBraceCount - 1].ReadsValue := False;
    end
    // A decorator, before a class's member or a class declaration: what
    // follows it stands where the member or the statement starts.
    else if C = '@' then
    begin
      if MemberStartsAt(Before, KindBefore) then
        FDecoratorKind := dkMember
      else if IsStatementStart(Before, KindBefore) then
        FDecoratorKind := dkStatement
      else
        FDecoratorKind := dkNone;
      FDecoratorEnd := FLastSignificant;
    end
    // `@a.b`: the decorator goes on with the name after the `.`.
    else if (C = '.') and (FDecoratorKind <> dkNone) and
       (Before = FDecoratorEnd) and (FSource[Before] <> '@') then
      FDecoratorEnd := FLastSignificant
    // A head that a `;` ends has no body, an overload's or a declared
    // function's: `function f<T>(t: T): T;`. A `;` ends a statement, and no
    // `?` before it waits for a `:`.
    else if C = ';' then
    begin
      DropBodies(True);
      if InMembers and (FLastSignificant >= FTypeEnd) then
        FBraces[FBraceCount - 1].ReadsValue := False;
      if InStatements then
      begin
        FNest[FNestCount - 1].Questions := 0;
        FNest[FNestCount - 1].DeclarationOpen := False;
      end;
    end;
  end;
end;

(* Whether a `/` here starts a regular expression rather than dividing:
  where an operand may start. A line break after an expression's end does
  not end it, since no statement can start with `/` there (`a` and `/ 2` on
  the next line divide), unless the line ended with a block's `}`, after
  which the next statement may be a regular expression. *)
function TGocciaJSXTransformer.RegexMayStart: Boolean;
begin
  case FLastTokenKind of
    ltkNone, ltkOperator:
      Result := True;
    ltkLineBreak:
      Result := (FLastSignificant > 0) and (FSource[FLastSignificant] = '}');
  else
    Result := False;
  end;
end;

(* Whether a `!` here is TypeScript's non-null assertion (`size! / 2`): right
  after an operand on the same line, which a prefix `!` never follows. A
  block's `}` and a line break end no operand, so `} !/re/` and a `!` on the
  next line are prefixes. *)
function TGocciaJSXTransformer.FollowsOperand: Boolean;
begin
  Result := (FLastTokenKind = ltkExpressionEnd) and (FLastSignificant > 0) and
    (FSource[FLastSignificant] <> '}');
end;

// Whether the last token is a `?.`, after which a `<` opens an optional call's
// type arguments in a TypeScript file, `f?.<T>(x)`, and no element: a `?`
// before a `.` starts no conditional's consequent, `.5` being a number.
function TGocciaJSXTransformer.FollowsOptionalChain: Boolean;
begin
  Result := (FLastSignificant > 1) and (FSource[FLastSignificant] = '.') and
    (FSource[FLastSignificant - 1] = '?');
end;

// Whether the last significant character is a member's `.` or `?.`: not a
// spread's `...`, and not the decimal point that ends a number, `1.`.
function TGocciaJSXTransformer.FollowsMemberDot: Boolean;
var
  Dot, WordStart, Index: Integer;
begin
  Result := False;
  Dot := FLastSignificant;
  if (Dot < 1) or (FSource[Dot] <> '.') then
    Exit;
  if (Dot > 2) and (FSource[Dot - 1] = '.') and (FSource[Dot - 2] = '.') then
    Exit;
  WordStart := Dot;
  while (WordStart > 1) and CharInSet(FSource[WordStart - 1], ['0'..'9',
        'A'..'Z', 'a'..'z', '_', '$']) do
    Dec(WordStart);
  // A decimal integer with no '.' or letter before it.
  if (WordStart < Dot) and CharInSet(FSource[WordStart], ['0'..'9']) and
     ((WordStart = 1) or ((FSource[WordStart - 1] <> '.') and
      (Ord(FSource[WordStart - 1]) < 128))) then
  begin
    Index := WordStart;
    while (Index < Dot) and CharInSet(FSource[Index], ['0'..'9', '_']) do
      Inc(Index);
    if Index = Dot then
      Exit;
  end;
  Result := True;
end;

function TGocciaJSXTransformer.IsJSXContext: Boolean;
begin
  Result := FLastTokenKind in [ltkNone, ltkOperator, ltkLineBreak];
end;

function TGocciaJSXTransformer.IsJSXStart: Boolean;
var
  Index, NameStart, Next, TypeArgumentsStart, StoppedAt, Steps: Integer;
  Tail: Char;
begin
  if not IsJSXContext then
    Exit(False);
  if IsAtEnd then
    Exit(False);
  if CurrentChar <> '<' then
    Exit(False);
  // A member's `.` or `?.` is followed by its name, `[`, `(` or a template,
  // never by an element: `h.<div />` is no JavaScript, and in a TypeScript
  // file `h?.<T>(x)` opens an optional call's type arguments. The parser
  // reports what else stands there, as it does without elements.
  if FollowsMemberDot then
    Exit(False);
  // `class C` and `<T> {}` on the next line: a `<` after a head that a type
  // parameter list may follow opens the list (NoteDeclarationHead). On the
  // head's own line no element can start there anyway.
  if (FLastTokenKind = ltkLineBreak) and (FTypeParametersMayFollow > 0) and
     (FLastSignificant = FTypeParametersMayFollow) then
    Exit(False);
  // So does one on the line after a member's name, `m` and `<T>() {}`: in a
  // class's or an interface's body, an object literal or an object type, a
  // `<` on the line after an operand that opens a whole type parameter list
  // with a `(` after it is a method's. Anything else there is still read as
  // an element, so a brace taken for one that holds members costs no element
  // but one that reads as such a list.
  if (FLastTokenKind = ltkLineBreak) and InMembers and
     OpensMethodTypeParameters then
    Exit(False);
  // A type holds no element, which always has a `/` in it, and in a TypeScript
  // file `new` constructs none, as in TypeScript: a `<` there opens the type
  // parameters of a function or constructor type.
  if (FPos < FTypeEnd) or
     (FIsTypeScript and CalleeMayStart(FLastSignificant)) then
    Exit(False);
  // `delete<T>(url: T) {}` is a method in a TypeScript file. The operator with
  // an element that reads the same, `delete <T>(url)</T>.x`, is given up for
  // it there, and needs parentheses around the element.
  if FIsTypeScript and EndsInKeyword(FLastSignificant, KEYWORD_DELETE) and
     OpensMethodTypeParameters then
    Exit(False);
  // A comment may follow the `<`, as in TypeScript's JSX (`</* c */div />`),
  // except on the line after an expression's end, where a `<` is more likely
  // a comparison. Whitespace alone does not open an element, so a spaced
  // type parameter list such as `< T>(x: T) => T` stays type syntax.
  NameStart := FPos + 1;
  if FLastTokenKind <> ltkLineBreak then
  begin
    NameStart := SkipTriviaAt(NameStart);
    if (NameStart > FPos + 1) and
       (Pos('/', Copy(FSource, FPos + 1, NameStart - FPos - 1)) = 0) then
      Exit(False);
  end;
  if NameStart > Length(FSource) then
    Exit(False);
  if FSource[NameStart] = '>' then
    Exit(True);
  // Where an operand may start nothing but an element starts with `<\`, and
  // the tag name it reads refuses the escape (ReadJSXTagName).
  if (FSource[NameStart] = '\') and (FLastTokenKind <> ltkLineBreak) then
    Exit(True);
  if not NameStartsAt(NameStart) then
    Exit(False);

  if StartsAssignmentExpression and OpensTypeParameterList(NameStart) then
    Exit(False);

  // The tag name (ReadJSXTagName). On the line after an expression's end,
  // where a `<` may also compare, only names and dots with nothing between
  // them are taken: `a` and `<b-c>d` on the next line compare.
  if FLastTokenKind = ltkLineBreak then
  begin
    Index := IdentifierEndAt(NameStart);
    while (Index <= Length(FSource)) and (FSource[Index] = '.') do
    begin
      Inc(Index);
      if not NameStartsAt(Index) then
        Exit(False);
      Index := IdentifierEndAt(Index);
    end;
  end
  else
  begin
    Index := JSXNameEndAt(NameStart);
    Next := SkipTriviaAt(Index);
    if CharAt(Next) = ':' then
    begin
      Next := SkipTriviaAt(Next + 1);
      // An escape in the name after the `:` or a `.`, which ReadJSXTagName
      // refuses.
      if CharAt(Next) = '\' then
        Exit(True);
      if not NameStartsAt(Next) then
        Exit(False);
      Index := JSXNameEndAt(Next);
      // Nothing else starts `<a:b.` where an operand may start, and the tag
      // name it reads refuses the member (ReadJSXTagName).
      if CharAt(SkipTriviaAt(Index)) = '.' then
        Exit(True);
    end
    else
      while CharAt(Next) = '.' do
      begin
        Next := SkipTriviaAt(Next + 1);
        if CharAt(Next) = '\' then
          Exit(True);
        if not NameStartsAt(Next) then
          Exit(False);
        Index := JSXNameEndAt(Next);
        Next := SkipTriviaAt(Index);
      end;
  end;

  // `<Foo<string> ...`: the tag's type arguments, which only a list that
  // closes, followed by what may follow a tag, is taken for. They are looked
  // for only where `<` cannot go on with an expression. After a line break
  // that follows an expression's end it can, as TypeScript reads it: `a` and
  // `<b<c>d` on the next line is a comparison. Elsewhere a list that does
  // not close is a syntax error whatever follows, so the starts its scan
  // passed over need not be scanned again.
  TypeArgumentsStart := JSXTypeArgumentsStart(Index);
  if TypeArgumentsStart > 0 then
  begin
    if (FLastTokenKind = ltkLineBreak) or
       (TypeArgumentsStart < FTypeArgumentsScannedTo) then
      Exit(False);
    Index := JSXTypeArgumentsEnd(TypeArgumentsStart, StoppedAt);
    if Index = 0 then
    begin
      FTypeArgumentsScannedTo := StoppedAt;
      Exit(False);
    end;
    Index := SkipTriviaAt(Index);
    if Index > Length(FSource) then
      Exit(False);
    Tail := FSource[Index];
    Exit(NameStartsAt(Index) or CharInSet(Tail, ['{', '/', '>']));
  end;

  if Index > Length(FSource) then
    Exit(False);
  Tail := FSource[Index];
  if CharInSet(Tail, ['/', '>']) then
    Exit(True);
  // An escape right after the name, which ReadJSXTagName refuses.
  if (Tail = '\') and (FLastTokenKind <> ltkLineBreak) then
    Exit(True);
  if not IsWhiteSpace(Tail) then
    Exit(False);

  Steps := COMPILE_LIMIT_STEPS;
  while (Index <= Length(FSource)) and IsWhiteSpace(FSource[Index]) do
  begin
    CountStep(Steps);
    Inc(Index);
  end;
  if Index > Length(FSource) then
    Exit(False);
  Tail := FSource[Index];
  Result := NameStartsAt(Index) or CharInSet(Tail, ['{', '/', '>']);
end;

// The character at AIndex, or #0 after the end of the input.
function TGocciaJSXTransformer.CharAt(const AIndex: Integer): Char;
begin
  if AIndex <= Length(FSource) then
    Result := FSource[AIndex]
  else
    Result := #0;
end;

{ Whether the `<` at FPos opens a whole type parameter list with a `(` after
  it, as a method's name is followed by: names, each with an optional `const`
  before it and an optional constraint and default after it. }
function TGocciaJSXTransformer.OpensMethodTypeParameters: Boolean;
var
  NameEnd, Next, Start, StoppedAt: Integer;

  // Goes past the type after the word or `=` that ends before Next.
  function PassType: Boolean;
  begin
    Next := TypeEndAt(Next, 0, StoppedAt);
    Result := Next > 0;
    if Result then
      Next := SkipTriviaAt(Next);
  end;

begin
  Result := False;
  Next := FPos;
  repeat
    Start := SkipTriviaAt(Next + 1);
    // A comma may end the list.
    if (Next > FPos) and (CharAt(Start) = '>') then
    begin
      Next := Start;
      Break;
    end;
    if not NameStartsAt(Start) then
      Exit;
    NameEnd := IdentifierEndAt(Start);
    Next := SkipTriviaAt(NameEnd);
    if (Copy(FSource, Start, NameEnd - Start) = KEYWORD_CONST) and
       NameStartsAt(Next) then
      Next := SkipTriviaAt(IdentifierEndAt(Next));

    NameEnd := IdentifierEndAt(Next);
    if Copy(FSource, Next, NameEnd - Next) = KEYWORD_EXTENDS then
    begin
      Next := NameEnd;
      if not PassType then
        Exit;
    end;
    if CharAt(Next) = '=' then
    begin
      Inc(Next);
      if not PassType then
        Exit;
    end;
  until CharAt(Next) <> ',';
  Result := (CharAt(Next) = '>') and (CharAt(SkipTriviaAt(Next + 1)) = '(');
end;

{ Whether the `<` before ANameStart opens a generic arrow's type parameter
  list rather than an element, by TypeScript's rule for JSX sources
  (parser.ts, isParenthesizedArrowFunctionExpressionWorker): a name that is
  not a reserved word, or `const` and a name, followed by `,` or `=`, or by
  `extends` and then anything but `=`, `>` or `/`. So `<T,>`, `<T = U>` and
  `<K extends keyof P>` open a list, while `<T extends>`, `<T extends="a">`,
  `<T extends />` and `<var extends x />` are elements. Whitespace and
  comments between the tokens are skipped, as TypeScript's scanner skips
  them. }
function TGocciaJSXTransformer.OpensTypeParameterList(
  const ANameStart: Integer): Boolean;

  { TypeScript's reserved words: ECMAScript's ReservedWord less `await` and
    `yield`, which TypeScript reads as names outside the functions that
    give them meaning. }
  function IsTypeScriptReservedWord(const AWord: string): Boolean;
  begin
    Result := IsReservedWord(AWord) and (AWord <> KEYWORD_AWAIT) and
      (AWord <> KEYWORD_YIELD);
  end;

var
  Name: string;
  NameEnd, Next: Integer;
begin
  NameEnd := IdentifierEndAt(ANameStart);
  Name := Copy(FSource, ANameStart, NameEnd - ANameStart);
  Next := SkipTriviaAt(NameEnd);
  if Name = KEYWORD_CONST then
  begin
    if not NameStartsAt(Next) then
      Exit(False);
    NameEnd := IdentifierEndAt(Next);
    Next := SkipTriviaAt(NameEnd);
  end
  else if IsTypeScriptReservedWord(Name) then
    Exit(False);

  case CharAt(Next) of
    ',':
      Exit(True);
    // `=` alone, not the `==`, `===` or `=>` it starts.
    '=':
      Exit(not CharInSet(CharAt(Next + 1), ['=', '>']));
  end;

  NameEnd := IdentifierEndAt(Next);
  if Copy(FSource, Next, NameEnd - Next) <> KEYWORD_EXTENDS then
    Exit(False);

  Next := SkipTriviaAt(NameEnd);
  case CharAt(Next) of
    '>':
      Result := False;
    // `=` and `/` alone; `==`, `=>` and `/=` are other tokens.
    '=':
      Result := CharInSet(CharAt(Next + 1), ['=', '>']);
    '/':
      Result := CharAt(Next + 1) = '=';
  else
    Result := True;
  end;
end;

{ Whether a `<` here starts an AssignmentExpression, the one place
  TypeScript looks for a generic arrow (parser.ts,
  parseAssignmentExpressionOrHigher). After a binary or unary operator it
  parses an element without that lookahead, so `ok && <Foo extends bar />`
  stays an element. The start of the input, a line break, which may start a
  statement, and an expression container's `{` count; so do the
  punctuators and keywords an AssignmentExpression follows. }
function TGocciaJSXTransformer.StartsAssignmentExpression: Boolean;
var
  Last, WordStart, Steps: Integer;
  C, Before: Char;
  Word: string;
begin
  if FLastTokenKind <> ltkOperator then
    Exit(FLastTokenKind in [ltkNone, ltkLineBreak]);
  Last := FLastSignificant;
  if Last = 0 then
    Exit(True);
  C := FSource[Last];
  if IsIdentifierPart(C) then
  begin
    WordStart := Last;
    Steps := COMPILE_LIMIT_STEPS;
    while (WordStart > 1) and IsIdentifierPart(FSource[WordStart - 1]) do
    begin
      CountStep(Steps);
      Dec(WordStart);
    end;
    Word := Copy(FSource, WordStart, Last - WordStart + 1);
    Exit((Word = KEYWORD_RETURN) or (Word = KEYWORD_THROW) or
      (Word = KEYWORD_CASE) or (Word = KEYWORD_YIELD) or (Word = KEYWORD_OF) or
      (Word = KEYWORD_DEFAULT));
  end;
  if Last > 1 then
    Before := FSource[Last - 1]
  else
    Before := #0;
  case C of
    // A `}` that is an operator's ends a statement (CloseBrace).
    '(', '[', '{', '}', ',', ';', ':':
      Result := True;
    // `?` but not `??`; `?.` is no operator before a `<`.
    '?':
      Result := Before <> '?';
    // `...`, a spread or rest element.
    '.':
      Result := Before = '.';
    // `=>`, but not `>`, `>>` or `>>>`.
    '>':
      Result := Before = '=';
    // `=` and every compound assignment, but not `==`, `!=`, `<=` or `>=`
    // (`<<=`, `>>=` and `>>>=` are assignments).
    '=':
      Result := not CharInSet(Before, ['=', '!', '<', '>']) or
        ((Last > 2) and CharInSet(Before, ['<', '>']) and
         (FSource[Last - 2] = Before));
  else
    Result := False;
  end;
end;

// Whether a name starts at AIndex, with an ASCII letter, `$` or `_` or with a
// non-ASCII letter: `<é />` opens an element and `<É extends B>(x: É) => x` a
// type parameter list as their ASCII spellings do.
function TGocciaJSXTransformer.NameStartsAt(const AIndex: Integer): Boolean;
var
  C: Char;
begin
  C := CharAt(AIndex);
  Result := IsIdentifierStart(C) or IsNonASCIINamePart(C);
end;

// The index after the characters of a name that start at AIndex.
function TGocciaJSXTransformer.IdentifierEndAt(const AIndex: Integer): Integer;
var
  Steps: Integer;
begin
  Result := AIndex;
  Steps := COMPILE_LIMIT_STEPS;
  while (Result <= Length(FSource)) and
        (IsIdentifierPart(FSource[Result]) or
         IsNonASCIINamePart(FSource[Result])) do
  begin
    CountStep(Steps);
    Inc(Result);
  end;
end;

// The index after the JSX name that starts at AIndex: name characters and
// dashes (ReadJSXTagName).
function TGocciaJSXTransformer.JSXNameEndAt(const AIndex: Integer): Integer;
var
  Steps: Integer;
begin
  Result := AIndex;
  Steps := COMPILE_LIMIT_STEPS;
  while (Result <= Length(FSource)) and
        (IsIdentifierPart(FSource[Result]) or
         IsNonASCIINamePart(FSource[Result]) or (FSource[Result] = '-')) do
  begin
    CountStep(Steps);
    Inc(Result);
  end;
end;

function TGocciaJSXTransformer.IsIdentifierStart(const AChar: Char): Boolean;
begin
  Result := CharInSet(AChar, ['a'..'z', 'A'..'Z', '_', '$']);
end;

function TGocciaJSXTransformer.IsIdentifierPart(const AChar: Char): Boolean;
begin
  Result := CharInSet(AChar, ['a'..'z', 'A'..'Z', '0'..'9', '_', '$']);
end;

procedure TGocciaJSXTransformer.SkipWhitespace;
begin
  while not IsAtEnd and IsWhiteSpace(CurrentChar) do
    AdvanceInput;
end;

// Skips the whitespace and comments inside a tag: after `<`, between and
// around attributes, inside a spread's or shorthand's braces and inside a
// closing tag, wherever TSX allows them (`// biome-ignore ...` on the line
// above the attribute it covers is the everyday case). Each comment is
// recorded for goccia:ast's comments, as the rewrite removes it. Returns how
// many line breaks it skipped, which the caller keeps in the output so the
// code after the element stays on its own lines.
function TGocciaJSXTransformer.SkipTagTrivia: Integer;
var
  CommentStart, StartLine: Integer;
begin
  StartLine := FLine;
  while not IsAtEnd do
  begin
    SkipWhitespace;
    if IsAtEnd or (CurrentChar <> '/') then
      Break;

    CommentStart := FPos;
    if PeekAt(1) = '/' then
    begin
      while not IsAtEnd and not EndsLine(CurrentChar) do
        AdvanceInput;
      NoteComment(gckLine, CommentStart, FPos);
    end
    else if PeekAt(1) = '*' then
    begin
      AdvanceInput;
      AdvanceInput;
      while not IsAtEnd and
            not ((CurrentChar = '*') and (PeekAt(1) = '/')) do
        AdvanceInput;
      if not IsAtEnd then
      begin
        AdvanceInput;
        AdvanceInput;
        NoteComment(gckBlock, CommentStart, FPos);
      end;
    end
    else
      // A lone '/' is the '/>' of a self-closing tag, or an error the
      // attribute scan reports with its own position.
      Break;
  end;
  Result := FLine - StartLine;
end;

(* Reads the tag name at FPos, as the JSX grammar spells one: a name, which
  may hold a `-` after its first character (`my-element`); or two such names
  with a `:` between them (`svg:rect`); or names with a `.` between each two
  (`ui.Button`), none of which holds a `-`: the grammar lets each hold one,
  but no value has such a name.
  Whitespace and comments may stand around the `:` and each `.`, which the
  name returned leaves out, and ALineBreaks counts the line breaks among them.
  AKind says which of the three the name is. An escape sequence cannot stand
  in a tag name, as in TypeScript. An empty name, a fragment's, reads as ''. *)
function TGocciaJSXTransformer.ReadJSXTagName(out AKind: TJSXTagNameKind;
  out ALineBreaks: Integer): string;
var
  SB: TStringBuffer;
  HasDash: Boolean;

  function NameStartsHere: Boolean;
  begin
    Result := not IsAtEnd and (IsIdentifierStart(CurrentChar) or
      IsNonASCIINamePart(CurrentChar));
  end;

  procedure RefuseEscape;
  begin
    if not IsAtEnd and (CurrentChar = '\') then
      RaiseJSXError('JSX: A tag name cannot hold an escape sequence');
  end;

  // Reads one name, with its dashes when AAllowDash.
  procedure ReadName(const AAllowDash: Boolean);
  var
    SegmentStart: Integer;
  begin
    SegmentStart := FPos;
    while not IsAtEnd and (IsIdentifierPart(CurrentChar) or
          IsNonASCIINamePart(CurrentChar) or
          (AAllowDash and (CurrentChar = '-'))) do
    begin
      if CurrentChar = '-' then
        HasDash := True;
      SB.AppendChar(CurrentChar);
      AdvanceInput;
    end;
    NoteToken(jtkJSXIdentifier, SegmentStart, FPos);
    RefuseEscape;
  end;

  // Steps past the trivia before and the punctuator APunctuator itself, and
  // to the name after it, which must start there.
  procedure ReadSeparator(const APunctuator: Char);
  begin
    Inc(ALineBreaks, SkipTagTrivia);
    SB.AppendChar(APunctuator);
    NoteToken(jtkPunctuator, FPos, FPos + 1);
    AdvanceInput;
    Inc(ALineBreaks, SkipTagTrivia);
    RefuseEscape;
    if not NameStartsHere then
      RaiseJSXError(Format('JSX: Expected a name after "%s" in the tag <%s>',
        [APunctuator, SB.ToString]));
  end;

var
  Next: Integer;
begin
  AKind := tnkName;
  ALineBreaks := 0;
  HasDash := False;
  SB := TStringBuffer.Create;
  RefuseEscape;
  if not NameStartsHere then
    Exit('');
  ReadName(True);
  Next := SkipTriviaAt(FPos);
  if CharAt(Next) = ':' then
  begin
    AKind := tnkNamespaced;
    ReadSeparator(':');
    ReadName(True);
    if CharAt(SkipTriviaAt(FPos)) = '.' then
      RaiseJSXError(Format('JSX: The namespaced tag name <%s> cannot have ' +
        'a member', [SB.ToString]));
  end
  else
    while CharAt(Next) = '.' do
    begin
      if HasDash then
        RaiseJSXError(Format('JSX: A member tag name cannot hold "-": <%s>',
          [SB.ToString + '.']));
      AKind := tnkMember;
      ReadSeparator('.');
      ReadName(False);
      if not IsAtEnd and (CurrentChar = '-') then
        RaiseJSXError(Format('JSX: A member tag name cannot hold "-": <%s>',
          [SB.ToString + '-']));
      Next := SkipTriviaAt(FPos);
    end;
  Result := SB.ToString;
end;

// Whether the element named ATagName, of the kind AKind, is created with its
// name as a string, as TypeScript and Babel create it: a namespaced name, a
// name that holds a `-`, and one that starts with a lowercase ASCII letter,
// `this` but; every other name, and a member name, is passed as the value it
// spells.
function TGocciaJSXTransformer.TagNameIsString(const ATagName: string;
  const AKind: TJSXTagNameKind): Boolean;
begin
  case AKind of
    tnkNamespaced:
      Result := True;
    tnkMember:
      Result := False;
  else
    Result := (Pos('-', ATagName) > 0) or
      ((ATagName <> KEYWORD_THIS) and (Length(ATagName) > 0) and
       CharInSet(ATagName[1], ['a'..'z']));
  end;
end;

// The index of the first character at or after AIndex that is not whitespace
// or part of a comment.
function TGocciaJSXTransformer.SkipTriviaAt(const AIndex: Integer): Integer;
var
  Steps: Integer;
begin
  Result := AIndex;
  Steps := COMPILE_LIMIT_STEPS;
  while Result <= Length(FSource) do
  begin
    CountStep(Steps);
    if IsWhiteSpace(FSource[Result]) then
      Inc(Result)
    else if (FSource[Result] = '/') and (Result < Length(FSource)) and
            (FSource[Result + 1] = '/') then
    begin
      while (Result <= Length(FSource)) and not EndsLine(FSource[Result]) do
      begin
        CountStep(Steps);
        Inc(Result);
      end;
    end
    else if (FSource[Result] = '/') and (Result < Length(FSource)) and
            (FSource[Result + 1] = '*') then
    begin
      Inc(Result, 2);
      while (Result < Length(FSource)) and
            not ((FSource[Result] = '*') and (FSource[Result + 1] = '/')) do
      begin
        CountStep(Steps);
        Inc(Result);
      end;
      Inc(Result, 2);
    end
    else
      Exit;
  end;
end;

// The index after the string or template that opens at AIndex, or 0 when it
// does not close: a quote's string ends at a line break. A template's
// substitutions are skipped whole, with the strings, templates and comments
// inside them, so a closing brace or a backtick in one does not end the
// template. ADepth bounds how deep substitutions nest.
function TGocciaJSXTransformer.SkipQuotedAt(const AIndex,
  ADepth: Integer): Integer;
var
  Quote, C: Char;
  BraceDepth, Steps: Integer;
begin
  if ADepth > MAX_JSX_DEPTH then
    Exit(0);
  Quote := FSource[AIndex];
  Result := AIndex + 1;
  Steps := COMPILE_LIMIT_STEPS;
  while Result <= Length(FSource) do
  begin
    CountStep(Steps);
    C := FSource[Result];
    if C = '\' then
      Inc(Result, 2)
    else if C = Quote then
      Exit(Result + 1)
    else if (Quote <> '`') and (C = #10) then
      Exit(0)
    else if (Quote = '`') and (C = '$') and (Result < Length(FSource)) and
            (FSource[Result + 1] = '{') then
    begin
      Inc(Result, 2);
      BraceDepth := 1;
      while (Result <= Length(FSource)) and (BraceDepth > 0) do
      begin
        CountStep(Steps);
        C := FSource[Result];
        if CharInSet(C, ['''', '"', '`']) then
        begin
          Result := SkipQuotedAt(Result, ADepth + 1);
          if Result = 0 then
            Exit;
          Continue;
        end;
        if (C = '/') and (Result < Length(FSource)) and
           CharInSet(FSource[Result + 1], ['/', '*']) then
        begin
          Result := SkipTriviaAt(Result);
          Continue;
        end;
        if C = '{' then
          Inc(BraceDepth)
        else if C = '}' then
          Dec(BraceDepth);
        Inc(Result);
      end;
    end
    else
      Inc(Result);
  end;
  Result := 0;
end;

// Where the type arguments after a tag name at AIndex open, as in
// `<Foo<string> />`, past whitespace and comments: the index of their `<`,
// or 0 when there are none.
function TGocciaJSXTransformer.JSXTypeArgumentsStart(
  const AIndex: Integer): Integer;
begin
  Result := SkipTriviaAt(AIndex);
  if (Result > Length(FSource)) or (FSource[Result] <> '<') then
    Result := 0;
end;

{ Where the type argument list that opens at AStart, a `<`, ends: the index
  after its matching `>`, or 0 when it does not close, with AStoppedAt where
  the search stopped. A `>` in a function type's `=>`, a string, a template
  or a comment does not count. A `;` or a closing bracket outside every
  bracket the list opened ends the search, so a `<` that opens no list costs
  a scan of its own statement, not of the rest of the file. }
function TGocciaJSXTransformer.JSXTypeArgumentsEnd(const AStart: Integer;
  out AStoppedAt: Integer): Integer;
var
  Index, Depth, BracketDepth, Steps: Integer;
  C: Char;
  Unclosed: Boolean;
begin
  Result := 0;
  Index := AStart;
  Depth := 0;
  BracketDepth := 0;
  Steps := COMPILE_LIMIT_STEPS;
  try
    while Index <= Length(FSource) do
    begin
      CountStep(Steps);
      C := FSource[Index];
      if PassQuotedOrComment(Index, Unclosed) then
      begin
        if Unclosed then
          Exit;
        Continue;
      end;
      case C of
        '=':
          if (Index < Length(FSource)) and (FSource[Index + 1] = '>') then
            Inc(Index);
        '<':
          Inc(Depth);
        '>':
          begin
            Dec(Depth);
            if Depth = 0 then
              Exit(Index + 1);
          end;
        '(', '[', '{':
          Inc(BracketDepth);
        ')', ']', '}':
          begin
            Dec(BracketDepth);
            if BracketDepth < 0 then
              Exit;
          end;
        ';':
          if BracketDepth = 0 then
            Exit;
      end;
      Inc(Index);
    end;
  finally
    AStoppedAt := Index;
  end;
end;

// Goes past the string, template or comment that opens at AIndex, if one does.
// AUnclosed is whether it is a string or template that does not close.
function TGocciaJSXTransformer.PassQuotedOrComment(var AIndex: Integer;
  out AUnclosed: Boolean): Boolean;
var
  QuotedEnd: Integer;
begin
  AUnclosed := False;
  case FSource[AIndex] of
    '''', '"', '`':
      begin
        QuotedEnd := SkipQuotedAt(AIndex, 0);
        AUnclosed := QuotedEnd = 0;
        if not AUnclosed then
          AIndex := QuotedEnd;
        Result := True;
      end;
    '/':
      begin
        Result := (AIndex < Length(FSource)) and
          CharInSet(FSource[AIndex + 1], ['/', '*']);
        if Result then
          AIndex := SkipTriviaAt(AIndex);
      end;
  else
    Result := False;
  end;
end;

{ The index after the bracket that closes the one at AStart, or 0 when it does
  not close, with AStoppedAt where the search stopped. A bracket in a string, a
  template or a comment does not count. A `/` that opens no comment ends the
  search, since no type holds one: in `static as(x = <p/>)` the brackets after
  the word `as` hold no type but an element. }
function TGocciaJSXTransformer.BracketsEndAt(const AStart: Integer;
  out AStoppedAt: Integer): Integer;
var
  Depth, Index, Steps: Integer;
  Unclosed: Boolean;
begin
  Result := 0;
  Index := AStart;
  Depth := 0;
  Steps := COMPILE_LIMIT_STEPS;
  try
    while Index <= Length(FSource) do
    begin
      CountStep(Steps);
      if PassQuotedOrComment(Index, Unclosed) then
      begin
        if Unclosed then
          Exit;
        Continue;
      end;
      case FSource[Index] of
        '(', '[', '{':
          Inc(Depth);
        ')', ']', '}':
          begin
            Dec(Depth);
            if Depth = 0 then
              Exit(Index + 1);
          end;
        '/':
          Exit;
      end;
      Inc(Index);
    end;
  finally
    AStoppedAt := Index;
  end;
end;

(* The index after the type that starts at AStart, or 0 when none does or a
  list or bracket in it does not close, with AStoppedAt where the search
  stopped. It reads names, literals, type arguments, unions, intersections,
  array, indexed access, function and conditional types, and takes what is in
  brackets as it is. As in TypeScript, a `<` or `[` on the next line is not
  part of the type before it. ADepth bounds how deep type arguments nest.

  It has to end a type where the parser does
  (TGocciaParser.CollectExpressionTypeAnnotation, and TokenTakesTypeArguments
  for a `<`); docs/type-annotations.md states the rules. *)
function TGocciaJSXTransformer.TypeEndAt(const AStart, ADepth: Integer;
  out AStoppedAt: Integer): Integer;
var
  AfterDot, AfterInfer, AfterOperand, InferredName, InQuery, OnNextLine,
    TakesArguments, AfterParameters: Boolean;
  Extending, Index, Next, OperandEnd, Steps, TrueBranches, WordEnd: Integer;
  C, Following: Char;
  Word: string;

  // Goes past the list or brackets that open at Next; False when they do not
  // close, with Index where the search stopped. A list before an operand is a
  // generic function type's parameters, `<T extends U>(x: T) => T`.
  function SkipGroup: Boolean;
  var
    GroupEnd, StoppedAt: Integer;
  begin
    if (C = '<') and AfterOperand then
      GroupEnd := TypeArgumentsEndAt(Next, ADepth + 1, StoppedAt)
    else if C = '<' then
      GroupEnd := JSXTypeArgumentsEnd(Next, StoppedAt)
    else
      GroupEnd := BracketsEndAt(Next, StoppedAt);
    Result := GroupEnd > 0;
    if Result then
      Index := GroupEnd
    else
      Index := StoppedAt;
  end;

begin
  Result := 0;
  Index := AStart;
  OperandEnd := 0;
  AfterDot := False;
  AfterInfer := False;
  AfterOperand := False;
  InferredName := False;
  InQuery := False;
  TakesArguments := False;
  AfterParameters := False;
  Extending := 0;
  TrueBranches := 0;
  Steps := COMPILE_LIMIT_STEPS;
  try
    while True do
    begin
      CountStep(Steps);
      Next := SkipTriviaAt(Index);
      if Next > Length(FSource) then
        Exit(OperandEnd);
      C := FSource[Next];
      if Next < Length(FSource) then
        Following := FSource[Next + 1]
      else
        Following := #0;

      if not AfterOperand then
      begin
        case C of
          '|', '&', '-':
            Index := Next + 1;
          '<':
            if not SkipGroup then
              Exit(0);
          '(', '[', '{':
            begin
              if not SkipGroup then
                Exit(0);
              AfterOperand := True;
              TakesArguments := False;
              AfterParameters := C = '(';
            end;
          '''', '"', '`':
            begin
              Index := SkipQuotedAt(Next, 0);
              if Index = 0 then
              begin
                Index := Next;
                Exit(0);
              end;
              AfterOperand := True;
              TakesArguments := False;
            end;
        else
          WordEnd := Next;
          while (WordEnd <= Length(FSource)) and
                (IsIdentifierPart(FSource[WordEnd]) or
                 IsNonASCIINamePart(FSource[WordEnd])) do
          begin
            CountStep(Steps);
            Inc(WordEnd);
          end;
          // A number with a dot in it or at either end.
          if (WordEnd < Length(FSource)) and (FSource[WordEnd] = '.') and
             (CharInSet(C, ['0'..'9']) or
              ((C = '.') and CharInSet(FSource[WordEnd + 1], ['0'..'9']))) then
          begin
            Index := IdentifierEndAt(WordEnd + 1);
            AfterOperand := True;
            TakesArguments := False;
            OperandEnd := Index;
            Continue;
          end;
          if WordEnd = Next then
            Exit(OperandEnd);
          Word := Copy(FSource, Next, WordEnd - Next);
          // A constructor type, not a `new` expression.
          if (Word = KEYWORD_NEW) and not AfterDot then
          begin
            Next := SkipTriviaAt(WordEnd);
            if (Next > Length(FSource)) or
               not CharInSet(FSource[Next], ['(', '<']) then
              Exit(0);
          end;
          // `import("m")`, whose type arguments follow the parenthesis.
          if (Word = KEYWORD_IMPORT) and not AfterDot then
          begin
            Next := SkipTriviaAt(WordEnd);
            if (Next > Length(FSource)) or (FSource[Next] <> '(') then
              Exit(0);
            C := '(';
            if not SkipGroup then
              Exit(0);
            WordEnd := Index;
          end;
          Index := WordEnd;
          AfterParameters := False;
          // A member's and a queried binding's name can be any word.
          TakesArguments := AfterDot or InQuery or not (CharInSet(C, ['0'..'9']) or
            (IsPrimitiveTypeName(Word) and (Word <> KEYWORD_INTRINSIC)) or
            (Word = KEYWORD_VOID) or (Word = KEYWORD_NULL) or
            (Word = KEYWORD_TRUE) or (Word = KEYWORD_FALSE) or
            (Word = KEYWORD_THIS) or (Word = KEYWORD_CONST));
          if (Word = KEYWORD_TYPEOF) and not AfterDot then
            InQuery := True;
          // `infer U extends C` names a constraint, not a conditional type.
          InferredName := AfterInfer;
          AfterInfer := (Word = KEYWORD_INFER) and (Extending > 0);
          AfterOperand := AfterDot or not ((Word = KEYWORD_KEYOF) or
            (Word = KEYWORD_TYPEOF) or (Word = KEYWORD_READONLY) or
            (Word = KEYWORD_UNIQUE) or (Word = KEYWORD_INFER) or
            (Word = KEYWORD_NEW) or
            (Word = KEYWORD_ABSTRACT) or
            // A predicate, `asserts x` or `asserts x is T`.
            ((Word = KEYWORD_ASSERTS) and
             NameStartsAt(SkipTriviaAt(WordEnd)) and
             not HasLineBreakBetween(WordEnd, SkipTriviaAt(WordEnd))));
          AfterDot := False;
        end;
        if AfterOperand then
          OperandEnd := Index;
        Continue;
      end;

      OnNextLine := HasLineBreakBetween(Index, Next);
      if not CharInSet(C, ['.', '<', '[']) then
        InQuery := False;
      // Only a parenthesized list goes on with a function type's `=>`: in
      // `(): T => x` the `=>` is the arrow function's.
      if C <> '=' then
        AfterParameters := False;
      if not IsIdentifierStart(C) then
        InferredName := False;
      case C of
        '.':
          begin
            // A spread, or a number such as `.5`, is no member.
            if CharInSet(Following, ['.', '0'..'9']) then
              Exit(OperandEnd);
            Index := Next + 1;
            AfterDot := True;
            AfterOperand := False;
          end;
        '<', '[':
          begin
            // `typeof x << 2` shifts, while `Array<<T>(x: T) => T>` opens a list.
            if OnNextLine or ((C = '<') and
               (not TakesArguments or (Following = '=') or
                (InQuery and (Following = '<')))) then
              Exit(OperandEnd);
            if not SkipGroup then
              Exit(0);
            TakesArguments := False;
            OperandEnd := Index;
          end;
        '|', '&':
          begin
            if (Following = C) or (Following = '=') then
              Exit(OperandEnd);
            Index := Next + 1;
            AfterOperand := False;
          end;
        '=':
          begin
            if (Following <> '>') or not AfterParameters then
              Exit(OperandEnd);
            Index := Next + 2;
            AfterOperand := False;
            AfterParameters := False;
          end;
        '?':
          begin
            if Extending = 0 then
              Exit(OperandEnd);
            Dec(Extending);
            Inc(TrueBranches);
            Index := Next + 1;
            AfterOperand := False;
          end;
        ':':
          begin
            if TrueBranches = 0 then
              Exit(OperandEnd);
            Dec(TrueBranches);
            Index := Next + 1;
            AfterOperand := False;
          end;
      else
        WordEnd := IdentifierEndAt(Next);
        Word := Copy(FSource, Next, WordEnd - Next);
        if OnNextLine or
           ((Word <> KEYWORD_EXTENDS) and (Word <> KEYWORD_IS)) then
          Exit(OperandEnd);
        if (Word = KEYWORD_EXTENDS) and not InferredName then
          Inc(Extending);
        InferredName := False;
        Index := WordEnd;
        AfterOperand := False;
      end;
    end;
  finally
    AStoppedAt := Index;
  end;
end;

// The index after the `>` that closes the type argument list that opens at
// AStart, or 0 when what is there does not read as one, with AStoppedAt where
// the search stopped.
function TGocciaJSXTransformer.TypeArgumentsEndAt(const AStart,
  ADepth: Integer; out AStoppedAt: Integer): Integer;
var
  Index: Integer;
begin
  AStoppedAt := AStart;
  if ADepth > MAX_JSX_DEPTH then
    Exit(0);
  Index := AStart;
  repeat
    Index := TypeEndAt(Index + 1, ADepth, AStoppedAt);
    if Index = 0 then
      Exit(0);
    Index := SkipTriviaAt(Index);
    AStoppedAt := Index;
    if Index > Length(FSource) then
      Exit(0);
  until FSource[Index] <> ',';
  if FSource[Index] <> '>' then
    Exit(0);
  Result := Index + 1;
end;

{ An element's type arguments are TypeScript's to check and erased at run
  time. They are copied, with the comments and line breaks before them, to
  where the type arguments of the factory call go, `createElement<string>(`,
  so the parser reads them as the type syntax they are (it accepts type
  arguments after text a preprocessor wrote in any file, see
  TGocciaParser.TryCollectCallExpressionTypeArguments) and every token and
  comment in them keeps its place in the file. }
procedure TGocciaJSXTransformer.CopyJSXTypeArguments(const ATagName: string);
var
  ListEnd, StoppedAt, QuotedEnd: Integer;
  C: Char;
  LineEnds: Boolean;
begin
  ListEnd := JSXTypeArgumentsEnd(JSXTypeArgumentsStart(FPos), StoppedAt);
  if ListEnd = 0 then
    RaiseJSXError(Format('JSX: Unterminated type arguments in <%s>',
      [ATagName]));

  AddIdentityMapping;
  while FPos < ListEnd do
  begin
    C := CurrentChar;
    if CharInSet(C, ['''', '"', '`']) then
      QuotedEnd := SkipQuotedAt(FPos, 0)
    else if (C = '/') and CharInSet(PeekAt(1), ['/', '*']) then
      QuotedEnd := SkipTriviaAt(FPos)
    else
      QuotedEnd := 0;
    if QuotedEnd > 0 then
    begin
      // Strings, templates and comments are copied as they are.
      while (FPos < QuotedEnd) and (FPos < ListEnd) do
      begin
        LineEnds := EndsLineAt(FSource, FPos);
        CopyChar;
        if LineEnds then
          AddIdentityMapping;
      end;
      Continue;
    end;
    LineEnds := EndsLineAt(FSource, FPos);
    CopyChar;
    if LineEnds then
      AddIdentityMapping
    else if (C = '<') and (CurrentChar = '<') then
      // `<<T>(x: T) => T>` opens a list with a generic function type, and
      // the lexer would read the two angles as a shift.
      Emit(' ');
  end;
end;

// A character as the source wrote it, in a JavaScript string literal: the
// escapes it always had. A raw U+2028 or U+2029 stays raw, so it ends a line
// in the output as it does in the source, and the lines after it keep their
// numbers.
procedure AppendEscapedSourceChar(var ABuffer: TStringBuffer;
  const AChar: Char);
begin
  case AChar of
    '\': ABuffer.Append('\\');
    '"': ABuffer.Append('\"');
    #10: ABuffer.Append('\n');
    #13: ABuffer.Append('\r');
    #9:  ABuffer.Append('\t');
  else
    ABuffer.AppendChar(AChar);
  end;
end;

// A character a reference decoded to, in a JavaScript string literal. The
// source holds no line break there, so neither may the output: U+2028 and
// U+2029 are escaped, as are NUL (so a digit after it is no octal escape) and
// a surrogate named on its own.
procedure AppendEscapedDecodedCodePoint(var ABuffer: TStringBuffer;
  const ACodePoint: Cardinal);
begin
  if ACodePoint > JSX_BMP_MAX_CODE_POINT then
    ABuffer.Append(CodePointToUTF16(ACodePoint))
  else
    case ACodePoint of
      JSX_NUL_CODE_POINT, JSX_LINE_SEPARATOR_CODE_POINT,
      JSX_PARAGRAPH_SEPARATOR_CODE_POINT,
      JSX_SURROGATE_START..JSX_SURROGATE_END:
        ABuffer.Append(JSX_UNICODE_ESCAPE_PREFIX +
          IntToHex(ACodePoint, JSX_UNICODE_ESCAPE_DIGITS));
    else
      AppendEscapedSourceChar(ABuffer, Char(ACodePoint));
    end;
end;

// The body of the JavaScript string literal that stands for a JSX attribute
// string or a run of JSX text: each HTML character reference replaced by its
// character (Goccia.JSX.CharacterReferences), the rest as written.
function TGocciaJSXTransformer.EscapeJSXString(const AText: string): string;
var
  SB: TStringBuffer;
  I, NextIndex, Steps, TextLength: Integer;
  CodePoint: Cardinal;
begin
  TextLength := Length(AText);
  SB := TStringBuffer.Create(TextLength);
  Steps := COMPILE_LIMIT_STEPS;
  I := 1;
  while I <= TextLength do
  begin
    CountStep(Steps);
    if (AText[I] = '&') and TryDecodeJSXCharacterReference(AText, I, Steps,
         CodePoint, NextIndex) then
    begin
      AppendEscapedDecodedCodePoint(SB, CodePoint);
      I := NextIndex;
    end
    else
    begin
      AppendEscapedSourceChar(SB, AText[I]);
      Inc(I);
    end;
  end;
  Result := SB.ToString;
end;

function TGocciaJSXTransformer.FormatPropertyKey(const AName: string): string;
var
  I: Integer;
  NeedsQuoting: Boolean;
begin
  NeedsQuoting := False;
  for I := 1 to Length(AName) do
  begin
    if not CharInSet(AName[I], ['a'..'z', 'A'..'Z', '0'..'9', '_', '$']) then
    begin
      NeedsQuoting := True;
      Break;
    end;
  end;
  if NeedsQuoting then
    Result := '"' + AName + '"'
  else
    Result := AName;
end;

function TGocciaJSXTransformer.TrimJSXWhitespace(const AText: string): string;
var
  Lines: TStringList;
  SB: TStringBuffer;
  I, Steps: Integer;
  Line: string;
  First: Boolean;
  HasNewline: Boolean;
begin
  if AText = '' then
    Exit('');

  HasNewline := (Pos(#10, AText) > 0) or (Pos(#13, AText) > 0);
  if not HasNewline then
    Exit(AText);

  { the split and the loop over the lines look at the limits as they go (a JSX
    text can be as long as the source) }
  Lines := CreateTextLines(AText, @CheckCompileLimitsNow);
  try
    SB := TStringBuffer.Create;
    First := True;
    Steps := COMPILE_LIMIT_STEPS;

    for I := 0 to Lines.Count - 1 do
    begin
      CountStep(Steps);
      Line := Lines[I];
      if I = 0 then
        Line := TrimRight(Line)
      else if I = Lines.Count - 1 then
        Line := TrimLeft(Line)
      else
        Line := Trim(Line);

      if Line <> '' then
      begin
        if not First then
          SB.AppendChar(' ');
        SB.Append(Line);
        First := False;
      end;
    end;

    Result := SB.ToString;
  finally
    Lines.Free;
  end;
end;

procedure TGocciaJSXTransformer.TransformJSXElement;
var
  TagName: string;
  StartLine, StartColumn, TagNameLine, TagNameColumn: Integer;
  IsFragment, IsSelfClosing: Boolean;
  HadAttributes: Boolean;
  TagKind: TJSXTagNameKind;
  TagLineBreaks, StartOffset, NameLineBreaks: Integer;
  OpenNewlines: Integer;
begin
  Inc(FJSXDepth);
  try
    if FJSXDepth > MAX_JSX_DEPTH then
      RaiseJSXError(Format(
        'JSX: Nesting depth exceeded %d (likely runaway scan on non-JSX input)',
        [MAX_JSX_DEPTH]));

    FHasJSX := True;
    StartLine := FLine;
    StartColumn := FColumn;
    StartOffset := FPos;

    NoteToken(jtkPunctuator, FPos, FPos + 1);
    AdvanceInput;
    OpenNewlines := SkipTagTrivia;
    TagNameLine := FLine;
    TagNameColumn := FColumn;

    if CurrentChar = '>' then
    begin
      IsFragment := True;
      TagName := '';
      NoteToken(jtkPunctuator, FPos, FPos + 1);
      AdvanceInput;
    end
    else
    begin
      IsFragment := False;
      TagName := ReadJSXTagName(TagKind, NameLineBreaks);
    end;

    { An element is rewritten whole, so nothing inside the factory call is a
      copy of anything but its type arguments. Its two edges still correspond
      exactly, and anchoring them is what lets a statement whose text ends at
      an element — a `const` with no semicolon, an expression statement
      closed by ASI — report the range it actually covers. }
    FOriginRuns.NoteAnchor(FOutput.Length, StartOffset - 1);
    EmitMapped(FFactoryName, StartLine, StartColumn);
    if not IsFragment and (JSXTypeArgumentsStart(FPos) > 0) then
      CopyJSXTypeArguments(TagName);
    Emit('(');
    // Line breaks between `<` and the tag name, kept inside the call's
    // parentheses so the code after the element stays on its own lines.
    EmitLineBreaks(OpenNewlines);

    if IsFragment then
    begin
      EmitMapped(FFragmentName, StartLine, StartColumn);
      Emit(', null');
      EmitJSXChildren('', StartLine, StartColumn);
      Emit(')');
      AnchorOrigin;
      FLastTokenKind := ltkExpressionEnd;
      Exit;
    end;

    if TagNameIsString(TagName, TagKind) then
      Emit('"' + TagName + '"')
    else
      EmitMapped(TagName, TagNameLine, TagNameColumn);

    // The gap between the tag name and the first attribute belongs to the
    // attribute list's line accounting, so its line terminators are counted
    // here and handed on rather than silently dropped, and so do those
    // inside the name.
    TagLineBreaks := SkipTagTrivia + NameLineBreaks;

    IsSelfClosing := False;
    if not IsAtEnd and (CurrentChar = '/') and (PeekAt(1) = '>') then
    begin
      IsSelfClosing := True;
      NoteToken(jtkPunctuator, FPos, FPos + 1);
      NoteToken(jtkPunctuator, FPos + 1, FPos + 2);
      AdvanceInput;
      AdvanceInput;
      Emit(', ');
      EmitLineBreaks(TagLineBreaks);
      Emit('null)');
      AnchorOrigin;
      FLastTokenKind := ltkExpressionEnd;
      Exit;
    end;

    if not IsAtEnd and (CurrentChar = '>') then
    begin
      NoteToken(jtkPunctuator, FPos, FPos + 1);
      AdvanceInput;
      Emit(', ');
      EmitLineBreaks(TagLineBreaks);
      Emit('null');
      EmitJSXChildren(TagName, StartLine, StartColumn);
      Emit(')');
      AnchorOrigin;
      FLastTokenKind := ltkExpressionEnd;
      Exit;
    end;

    Emit(', ');
    EmitJSXAttributes(TagLineBreaks, HadAttributes);

    if not IsAtEnd and (CurrentChar = '/') and (PeekAt(1) = '>') then
    begin
      NoteToken(jtkPunctuator, FPos, FPos + 1);
      NoteToken(jtkPunctuator, FPos + 1, FPos + 2);
      AdvanceInput;
      AdvanceInput;
      if not HadAttributes then
        Emit('null');
      Emit(')');
      AnchorOrigin;
      FLastTokenKind := ltkExpressionEnd;
      Exit;
    end;

    if not IsAtEnd and (CurrentChar = '>') then
    begin
      NoteToken(jtkPunctuator, FPos, FPos + 1);
      AdvanceInput;
      if not HadAttributes then
        Emit('null');
      EmitJSXChildren(TagName, StartLine, StartColumn);
      Emit(')');
      AnchorOrigin;
      FLastTokenKind := ltkExpressionEnd;
      Exit;
    end;

    // Only reachable at end of input: EmitJSXAttributes stops at '>', '/>' or
    // end of input, so falling through here means the opening tag was never
    // closed. Report it instead of leaving an unbalanced factory call behind.
    RaiseJSXError(Format('JSX: Unterminated opening tag <%s>', [TagName]));
  finally
    Dec(FJSXDepth);
  end;
end;

// Whether the container whose contents start at AIndex is a spread. Its `...`
// may come after whitespace or a comment, as in TypeScript's JSX
// (`{ ...props}`, `{/* c */...props}`).
function TGocciaJSXTransformer.IsSpreadAt(const AIndex: Integer): Boolean;
var
  Dots: Integer;
begin
  Dots := SkipTriviaAt(AIndex);
  Result := (Dots + 2 <= Length(FSource)) and (FSource[Dots] = '.') and
    (FSource[Dots + 1] = '.') and (FSource[Dots + 2] = '.');
end;

procedure TGocciaJSXTransformer.EmitJSXAttributes(
  const ALeadingNewlines: Integer; out AHadAttributes: Boolean);
type
  TAttributeMapping = record
    RelativeLine: Integer;
    RelativeColumn: Integer;
    SourceLine: Integer;
    SourceColumn: Integer;
  end;
  TAttributeMappingArray = array of TAttributeMapping;
  TAttrSegmentKind = (askObject, askSpread);
  TAttrSegment = record
    Kind: TAttrSegmentKind;
    Content: string;
    { Where this segment's text came from, in the segment's own coordinates.
      An attribute list is accumulated into a buffer and emitted only once the
      whole list has been read — the spreads in it decide whether it becomes
      one object literal or an `Object.assign` — so the correspondences are
      collected buffer-relative and shifted into the output when it lands. }
    Runs: TGocciaOriginRuns;
    Mappings: TAttributeMappingArray;
  end;
var
  Segments: array of TAttrSegment;
  SegmentCount: Integer;
  CurrentObjAttrs: TStringBuffer;
  CurrentObjRuns: TGocciaOriginRuns;
  CurrentObjMappings: TAttributeMappingArray;
  CurrentObjLine, CurrentObjColumn: Integer;
  AttrCount: Integer;
  AttrName: string;
  ValueStart, ValueEnd: Integer;
  I: Integer;
  GuardPosition: Integer;
  HasSpread: Boolean;
  PendingNewlines, SpreadLineBreaks, SpreadBaseColumn: Integer;
  ShorthandLineBreaks, BraceLine, BraceColumn, NameLine, NameColumn: Integer;
  ValuePrefix: string;
  SubResult: TGocciaJSXTransformResult;
  NameStart, QuoteStart: Integer;

  procedure AdvanceRelativePosition(const AText: string;
    var ARelativeLine, ARelativeColumn: Integer);
  var
    Index: Integer;
  begin
    for Index := 1 to Length(AText) do
      if EndsLineAt(AText, Index) then
      begin
        Inc(ARelativeLine);
        ARelativeColumn := 0;
      end
      else
        Inc(ARelativeColumn);
  end;

  procedure AppendObjectText(const AText: string);
  begin
    CurrentObjAttrs.Append(AText);
    AdvanceRelativePosition(AText, CurrentObjLine, CurrentObjColumn);
  end;

  procedure AppendMapping(var AMappings: TAttributeMappingArray;
    const ARelativeLine, ARelativeColumn, ASourceLine, ASourceColumn: Integer);
  var
    NextIndex: Integer;
  begin
    NextIndex := Length(AMappings);
    SetLength(AMappings, NextIndex + 1);
    AMappings[NextIndex].RelativeLine := ARelativeLine;
    AMappings[NextIndex].RelativeColumn := ARelativeColumn;
    AMappings[NextIndex].SourceLine := ASourceLine;
    AMappings[NextIndex].SourceColumn := ASourceColumn;
  end;

  procedure AppendSubSourceMap(var AMappings: TAttributeMappingArray;
    const ASubSourceMap: TGocciaSourceMap;
    const ABaseLine, ABaseColumn: Integer);
  var
    MappingIndex, First: Integer;
    Segment: TGocciaSourceMapSegment;
  begin
    if not Assigned(ASubSourceMap) then
      Exit;
    First := Length(AMappings);
    SetLength(AMappings, First + ASubSourceMap.SegmentCount);
    for MappingIndex := 0 to ASubSourceMap.SegmentCount - 1 do
    begin
      Segment := ASubSourceMap.Segments[MappingIndex];
      AMappings[First + MappingIndex].RelativeLine :=
        ABaseLine + Segment.GeneratedLine - 1;
      AMappings[First + MappingIndex].RelativeColumn := Segment.GeneratedColumn;
      if Segment.GeneratedLine = 1 then
        Inc(AMappings[First + MappingIndex].RelativeColumn, ABaseColumn);
      AMappings[First + MappingIndex].SourceLine := Segment.SourceLine;
      AMappings[First + MappingIndex].SourceColumn := Segment.SourceColumn;
    end;
  end;

  procedure EmitSegmentMappings(const AMappings: TAttributeMappingArray;
    const AStartLine, AStartColumn: Integer);
  var
    MappingIndex: Integer;
  begin
    for MappingIndex := 0 to High(AMappings) do
      if AMappings[MappingIndex].RelativeLine = 0 then
        FSourceMap.AddMapping(AStartLine,
          AStartColumn + AMappings[MappingIndex].RelativeColumn, 0,
          AMappings[MappingIndex].SourceLine,
          AMappings[MappingIndex].SourceColumn)
      else
        FSourceMap.AddMapping(AStartLine + AMappings[MappingIndex].RelativeLine,
          AMappings[MappingIndex].RelativeColumn, 0,
          AMappings[MappingIndex].SourceLine,
          AMappings[MappingIndex].SourceColumn);
  end;

  { Line terminators the trivia scan consumed are replayed into the object
    literal the attribute list becomes so each attribute stays on its source
    line. A newline inside an object literal is insignificant, so replaying
    costs nothing. }
  procedure AppendPendingNewlines;
  begin
    if PendingNewlines > 0 then
    begin
      AppendObjectText(StringOfChar(#10, PendingNewlines));
      PendingNewlines := 0;
    end;
  end;

  procedure AppendAttributeSeparator;
  begin
    if AttrCount > 0 then
      AppendObjectText(',')
    else
      AppendObjectText('{');
    AppendPendingNewlines;
  end;

  procedure FlushObjectAttrs;
  begin
    if AttrCount > 0 then
    begin
      AppendObjectText(' }');
      Inc(SegmentCount);
      SetLength(Segments, SegmentCount);
      Segments[SegmentCount - 1].Kind := askObject;
      Segments[SegmentCount - 1].Content := CurrentObjAttrs.ToString;
      Segments[SegmentCount - 1].Runs := CurrentObjRuns;
      Segments[SegmentCount - 1].Mappings := CurrentObjMappings;
      CurrentObjRuns.Reset;
      CurrentObjMappings := nil;
      CurrentObjLine := 0;
      CurrentObjColumn := 0;
      CurrentObjAttrs.Clear;
      AttrCount := 0;
    end;
  end;

  { An attribute value reaches the output unchanged apart from the JSX inside
    it, so its own map is the inner transformer's, measured in this source. }
  procedure NoteAttributeValue(const ABufferOffset: Integer;
    const AResult: TGocciaJSXTransformResult);
  begin
    CurrentObjRuns.AppendShifted(AResult.OriginMap.Runs, ABufferOffset, 0);
  end;

begin
  AHadAttributes := False;
  HasSpread := False;
  SegmentCount := 0;
  AttrCount := 0;
  PendingNewlines := ALeadingNewlines;
  CurrentObjAttrs := TStringBuffer.Create;
  // A local record's unmanaged fields start as whatever was on the stack.
  CurrentObjRuns.Reset;
  CurrentObjMappings := nil;
  CurrentObjLine := 0;
  CurrentObjColumn := 0;
  GuardPosition := 0;
  while not IsAtEnd do
  begin
    RequireScanProgress(GuardPosition, scAttributes);
    Inc(PendingNewlines, SkipTagTrivia);
    if IsAtEnd or (CurrentChar = '>') or ((CurrentChar = '/') and (PeekAt(1) = '>')) then
    begin
      if AttrCount > 0 then
        AppendPendingNewlines;
      Break;
    end;

    AHadAttributes := True;

    if (CurrentChar = '{') and IsSpreadAt(FPos + 1) then
    begin
      HasSpread := True;
      if AttrCount > 0 then
        AppendPendingNewlines;
      FlushObjectAttrs;
      // The line breaks still pending, and those before the `...`, lead the
      // spread's own text, as nothing else in this segment can carry them.
      SpreadLineBreaks := PendingNewlines;
      PendingNewlines := 0;

      NoteToken(jtkPunctuator, FPos, FPos + 1);
      AdvanceInput;
      Inc(SpreadLineBreaks, SkipTagTrivia);
      NoteToken(jtkPunctuator, FPos, FPos + 3);
      AdvanceInput;
      AdvanceInput;
      AdvanceInput;

      ValueEnd := TransformContainerAt(ckSpreadAttribute, '', SubResult);
      try
        while not IsAtEnd and (FPos < ValueEnd) do
          AdvanceInput;
        Inc(SegmentCount);
        SetLength(Segments, SegmentCount);
        Segments[SegmentCount - 1].Kind := askSpread;
        ValuePrefix := StringOfChar(#10, SpreadLineBreaks);
        SpreadBaseColumn := 0;
        if FContainerNeedsParentheses then
        begin
          ValuePrefix := ValuePrefix + '(';
          SubResult.Source := SubResult.Source + ')';
          SpreadBaseColumn := 1;
        end;
        Segments[SegmentCount - 1].Content := ValuePrefix + SubResult.Source;
        Segments[SegmentCount - 1].Runs.AppendShifted(SubResult.OriginMap.Runs,
          Length(ValuePrefix), 0);
        AppendSubSourceMap(Segments[SegmentCount - 1].Mappings,
          SubResult.SourceMap, SpreadLineBreaks, SpreadBaseColumn);
        NoteNestedTokens(SubResult.Tokens);
        NoteNestedComments(SubResult.Comments);
      finally
        SubResult.SourceMap.Free;
        SubResult.OriginMap.Free;
      end;
      if not IsAtEnd then
      begin
        NoteToken(jtkPunctuator, FPos, FPos + 1);
        AdvanceInput;
      end;
      Continue;
    end;

    if CurrentChar = '{' then
    begin
      BraceLine := FLine;
      BraceColumn := FColumn;
      NoteToken(jtkPunctuator, FPos, FPos + 1);
      AdvanceInput;
      Inc(PendingNewlines, SkipTagTrivia);
      AttrName := '';
      NameStart := FPos;
      NameLine := FLine;
      NameColumn := FColumn;
      while not IsAtEnd and IsIdentifierPart(CurrentChar) do
      begin
        AttrName := AttrName + CurrentChar;
        AdvanceInput;
      end;
      if AttrName = '' then
        RaiseJSXError('JSX: Unsupported attribute syntax at "{"', BraceLine,
          BraceColumn);
      NoteToken(jtkIdentifier, NameStart, FPos);
      // Line breaks after the name come after its value.
      ShorthandLineBreaks := SkipTagTrivia;
      if not IsAtEnd and (CurrentChar = '}') then
      begin
        NoteToken(jtkPunctuator, FPos, FPos + 1);
        AdvanceInput;
      end;
      AppendAttributeSeparator;
      AppendObjectText(' ' + FormatPropertyKey(AttrName) + ': ');
      AppendMapping(CurrentObjMappings, CurrentObjLine, CurrentObjColumn,
        NameLine - 1, NameColumn - 1);
      AppendObjectText(AttrName);
      Inc(PendingNewlines, ShorthandLineBreaks);
      Inc(AttrCount);
      Continue;
    end;

    AttrName := '';
    NameStart := FPos;
    while not IsAtEnd and IsIdentifierPart(CurrentChar) do
    begin
      AttrName := AttrName + CurrentChar;
      AdvanceInput;
    end;
    while not IsAtEnd and (CurrentChar = '-') do
    begin
      AttrName := AttrName + CurrentChar;
      AdvanceInput;
      while not IsAtEnd and IsIdentifierPart(CurrentChar) do
      begin
        AttrName := AttrName + CurrentChar;
        AdvanceInput;
      end;
    end;
    NoteToken(jtkJSXIdentifier, NameStart, FPos);

    AppendAttributeSeparator;

    // Whitespace and comments may stand on either side of `=`, as in
    // TypeScript's JSX (`id=/* c */"a"`).
    Inc(PendingNewlines, SkipTagTrivia);

    if not IsAtEnd and (CurrentChar = '=') then
    begin
      NoteToken(jtkPunctuator, FPos, FPos + 1);
      AdvanceInput;
      Inc(PendingNewlines, SkipTagTrivia);
      // The value starts on the line it is written on.
      AppendPendingNewlines;

      // A JSX attribute string has no escapes (JSXDoubleStringCharacter and
      // JSXSingleStringCharacter in the JSX specification): a backslash is an
      // ordinary character, and the string ends at the first quote of its
      // kind, so `title="C:\dir\"` is a whole value. Its HTML character
      // references are decoded (EscapeJSXString).
      QuoteStart := FPos;
      if not IsAtEnd and (CurrentChar = '"') then
      begin
        AdvanceInput;
        ValueStart := FPos;
        while not IsAtEnd and (CurrentChar <> '"') do
          AdvanceInput;
        AppendObjectText(' ' + FormatPropertyKey(AttrName) + ': "' +
          EscapeJSXString(Copy(FSource, ValueStart, FPos - ValueStart)) + '"');
        if not IsAtEnd then
          AdvanceInput;
        NoteToken(jtkString, QuoteStart, FPos);
      end
      else if not IsAtEnd and (CurrentChar = '''') then
      begin
        AdvanceInput;
        ValueStart := FPos;
        while not IsAtEnd and (CurrentChar <> '''') do
          AdvanceInput;
        AppendObjectText(' ' + FormatPropertyKey(AttrName) + ': "' +
          EscapeJSXString(Copy(FSource, ValueStart, FPos - ValueStart)) + '"');
        if not IsAtEnd then
          AdvanceInput;
        NoteToken(jtkString, QuoteStart, FPos);
      end
      else if not IsAtEnd and (CurrentChar = '{') then
      begin
        NoteToken(jtkPunctuator, FPos, FPos + 1);
        AdvanceInput;
        ValueEnd := TransformContainerAt(ckAttribute, AttrName, SubResult);
        try
          while not IsAtEnd and (FPos < ValueEnd) do
            AdvanceInput;
          // The `(` takes the place of the space, so the value's columns stay.
          if FContainerNeedsParentheses then
          begin
            ValuePrefix := ' ' + FormatPropertyKey(AttrName) + ':(';
            SubResult.Source := SubResult.Source + ')';
          end
          else
            ValuePrefix := ' ' + FormatPropertyKey(AttrName) + ': ';
          AppendObjectText(ValuePrefix);
          NoteAttributeValue(CurrentObjAttrs.Length, SubResult);
          AppendSubSourceMap(CurrentObjMappings, SubResult.SourceMap,
            CurrentObjLine, CurrentObjColumn);
          NoteNestedTokens(SubResult.Tokens);
          NoteNestedComments(SubResult.Comments);
          AppendObjectText(SubResult.Source);
        finally
          SubResult.SourceMap.Free;
          SubResult.OriginMap.Free;
        end;
        if not IsAtEnd then
        begin
          NoteToken(jtkPunctuator, FPos, FPos + 1);
          AdvanceInput;
        end;
      end;
    end
    else
      AppendObjectText(' ' + FormatPropertyKey(AttrName) + ': true');

    Inc(AttrCount);
  end;

  FlushObjectAttrs;

  // Line breaks still pending when the list ended with no plain attribute
  // after them: before the caller's `null`, or after the last spread.
  if SegmentCount = 0 then
  begin
    EmitLineBreaks(PendingNewlines);
    AHadAttributes := False;
    Exit;
  end;
  Segments[SegmentCount - 1].Content := Segments[SegmentCount - 1].Content +
    StringOfChar(#10, PendingNewlines);
  PendingNewlines := 0;

  if not HasSpread and (SegmentCount = 1) and (Segments[0].Kind = askObject) then
  begin
    EmitSegmentMappings(Segments[0].Mappings, FOutputLine, FOutputColumn - 1);
    FOriginRuns.AppendShifted(Segments[0].Runs, FOutput.Length, 0);
    Emit(Segments[0].Content);
  end
  else
  begin
    Emit('Object.assign({}');
    for I := 0 to SegmentCount - 1 do
    begin
      Emit(', ');
      EmitSegmentMappings(Segments[I].Mappings, FOutputLine, FOutputColumn - 1);
      FOriginRuns.AppendShifted(Segments[I].Runs, FOutput.Length, 0);
      Emit(Segments[I].Content);
    end;
    Emit(')');
  end;
end;

{ The children of the element whose `<` is at AStartLine:AStartColumn, up to
  and including its closing tag. Children that run to the end of the input
  are an error at that `<`; TypeScript rejects the same cases (TS17008 for an
  element, TS17014 for a fragment). Without that error, a missing closing tag
  would turn the rest of the file into text. }
procedure TGocciaJSXTransformer.EmitJSXChildren(const ATagName: string;
  const AStartLine, AStartColumn: Integer);
var
  Text: string;
  ChildStartLine, ChildStartColumn: Integer;
  ContainerEnd, SpaceIndex: Integer;
  GuardPosition: Integer;
  TextStart: Integer;
  ContainerComments: TGocciaCommentSpanArray;
  Message: string;
  Kind: TContainerKind;

  // Copies a spread child's `...` and the trivia before it.
  procedure CopySpreadDots;
  var
    Dot: Integer;
  begin
    while CurrentChar <> '.' do
      if (CurrentChar = '/') and (PeekAt(1) = '/') then
        CopyLineComment
      else if CurrentChar = '/' then
        CopyBlockComment
      else
        CopyChar;
    AddIdentityMapping;
    for Dot := 1 to Length('...') do
      CopyChar;
  end;

begin
  GuardPosition := 0;
  while not IsAtEnd do
  begin
    RequireScanProgress(GuardPosition, scChildren);
    if CurrentChar = '<' then
    begin
      if PeekAt(1) = '/' then
      begin
        // A fragment's tag name is '', so `</>` closes it and any other
        // closing tag is a mismatch.
        ExpectJSXClosingTag(ATagName);
        Exit;
      end;

      ChildStartLine := FLine;
      ChildStartColumn := FColumn;
      Emit(', ');
      FSourceMap.AddMapping(FOutputLine, FOutputColumn - 1, 0,
        ChildStartLine - 1, ChildStartColumn - 1);
      TransformJSXElement;
    end
    else if CurrentChar = '{' then
    begin
      ChildStartLine := FLine;
      ChildStartColumn := FColumn;
      NoteToken(jtkPunctuator, FPos, FPos + 1);
      AdvanceInput;
      // A container holding nothing but comments is how JSX writes a comment
      // between children. It has no child, so it contributes no argument: an
      // emitted `, ` would leave an elision (`createElement("div", null, , x)`)
      // that fails to parse.
      ContainerComments := nil;
      if IsCommentOnlyJSXExpression(ContainerEnd, ContainerComments) then
      begin
        NoteNestedComments(ContainerComments);
        NoteToken(jtkPunctuator, ContainerEnd, ContainerEnd + 1);
        while FPos <= ContainerEnd do
          AdvanceInput;
        Continue;
      end;
      Emit(',');
      FSourceMap.AddMapping(FOutputLine, FOutputColumn - 1, 0,
        ChildStartLine - 1, ChildStartColumn - 1);
      Kind := ckChild;
      if IsSpreadAt(FPos) then
      begin
        CopySpreadDots;
        Kind := ckSpreadChild;
      end;
      Emit(' ');
      SpaceIndex := FOutput.Length;
      CopyJSXExpression(Kind, '');
      if FContainerNeedsParentheses then
      begin
        FOutput.ReplaceChar(SpaceIndex, '(');
        Emit(')');
        AnchorOrigin;
      end;
      if not IsAtEnd and (CurrentChar = '}') then
      begin
        NoteToken(jtkPunctuator, FPos, FPos + 1);
        AdvanceInput;
      end;
    end
    else
    begin
      TextStart := FPos;
      Text := CollectJSXText;
      NoteToken(jtkJSXText, TextStart, FPos);
      Text := TrimJSXWhitespace(Text);
      if Text <> '' then
      begin
        Emit(', ');
        Emit('"' + EscapeJSXString(Text) + '"');
      end;
    end;
  end;

  if ATagName = '' then
    Message := 'JSX: Fragment <> has no closing tag </>'
  else
    Message := Format('JSX: Element <%s> has no closing tag </%s>',
      [ATagName, ATagName]);
  RaiseJSXError(Message, AStartLine, AStartColumn);
end;

function TGocciaJSXTransformer.CollectJSXText: string;
var
  SB: TStringBuffer;
begin
  SB := TStringBuffer.Create;
  while not IsAtEnd and (CurrentChar <> '<') and (CurrentChar <> '{') do
  begin
    SB.AppendChar(CurrentChar);
    AdvanceInput;
  end;
  Result := SB.ToString;
end;

// Looks ahead from just inside a child expression container for one whose
// whole content is whitespace and comments — a block comment, a line comment,
// or nothing at all. TSX gives such a container no child, and this decides
// that before any output is produced, so the caller can drop the container
// whole. AClosingBrace returns the position of the container's closing brace.
//
// The scan reads FSource directly instead of advancing the transformer: a
// container that turns out to hold an expression must still be copied from its
// first character, comments included.
function TGocciaJSXTransformer.IsCommentOnlyJSXExpression(
  out AClosingBrace: Integer; var AComments: TGocciaCommentSpanArray): Boolean;
var
  Scan, CommentStart, Steps: Integer;

  { The comments are dropped with the container, so the lexer never sees
    them; they are kept here for the caller to record once the container is
    known to hold nothing else. }
  procedure KeepComment(const AKind: TGocciaCommentKind);
  begin
    if not FCollectComments then
      Exit;
    SetLength(AComments, Length(AComments) + 1);
    AComments[High(AComments)].Kind := AKind;
    AComments[High(AComments)].StartOffset := CommentStart - 1;
    AComments[High(AComments)].EndOffset := Scan - 1;
  end;

begin
  Result := False;
  AClosingBrace := 0;
  Scan := FPos;
  Steps := COMPILE_LIMIT_STEPS;
  while Scan <= Length(FSource) do
  begin
    CountStep(Steps);
    CommentStart := Scan;
    if IsWhiteSpace(FSource[Scan]) then
      Inc(Scan)
    else if (FSource[Scan] = '/') and (Scan < Length(FSource)) and
            (FSource[Scan + 1] = '/') then
    begin
      while (Scan <= Length(FSource)) and not EndsLine(FSource[Scan]) do
      begin
        CountStep(Steps);
        Inc(Scan);
      end;
      KeepComment(gckLine);
    end
    else if (FSource[Scan] = '/') and (Scan < Length(FSource)) and
            (FSource[Scan + 1] = '*') then
    begin
      Inc(Scan, 2);
      while (Scan < Length(FSource)) and
            not ((FSource[Scan] = '*') and (FSource[Scan + 1] = '/')) do
      begin
        CountStep(Steps);
        Inc(Scan);
      end;
      // Unterminated block comment: leave it to the ordinary copy path, which
      // copies it to the end of the input, where the enclosing element's
      // missing closing tag is reported.
      if Scan >= Length(FSource) then
        Exit;
      Inc(Scan, 2);
      KeepComment(gckBlock);
    end
    else
    begin
      Result := FSource[Scan] = '}';
      if Result then
        AClosingBrace := Scan;
      Exit;
    end;
  end;
end;

{ The expression container whose contents start at FPos, after its opening
  brace, transformed by a transformer of its own that reads it as a child
  container is read (CopyJSXExpression). So a brace in a string, template,
  comment, regular expression or nested element neither closes nor opens it,
  and an attribute is read by the same rules as a child. The inner
  transformer reads this source from here, so its origin runs and tokens are
  measured in this source and its errors are positioned in it. Returns where
  it stopped: the container's closing brace, or the end of the input. }
function TGocciaJSXTransformer.TransformContainerAt(
  const AKind: TContainerKind; const AAttributeName: string;
  out AResult: TGocciaJSXTransformResult): Integer;
var
  Inner: TGocciaJSXTransformer;
begin
  Inner := TGocciaJSXTransformer.Create;
  try
    Inner.Initialize(FSource, FFileName, FFactoryName, FFragmentName,
      FCollectTokens, FCollectComments);
    Inner.FPos := FPos;
    Inner.FLine := FLine;
    Inner.FColumn := FColumn;
    // Nesting through attributes counts toward the same bounds.
    Inner.FJSXDepth := FJSXDepth;
    Inner.FExpressionDepth := FExpressionDepth;
    Inner.FTypeScannedTo := FTypeScannedTo;
    Inner.FListParser := FListParser;
    Inner.FListLexer := FListLexer;
    Inner.FCheckParser := FCheckParser;
    Inner.FAutomaticSemicolonInsertion := FAutomaticSemicolonInsertion;
    Inner.FCheckLexer := FCheckLexer;
    try
      Inner.CopyJSXExpression(AKind, AAttributeName);
      Inner.AnchorOrigin;
      AResult.Source := Inner.FOutput.ToString;
      AResult.SourceMap := Inner.FSourceMap;
      Inner.FSourceMap := nil;
      AResult.OriginMap := TGocciaOriginMap.Create(Inner.FOriginRuns,
        Length(FSource));
      SetLength(Inner.FTokens, Inner.FTokenCount);
      AResult.Tokens := Inner.FTokens;
      SetLength(Inner.FComments, Inner.FCommentCount);
      AResult.Comments := Inner.FComments;
      Result := Inner.FPos;
      FTypeScannedTo := Inner.FTypeScannedTo;
      FContainerNeedsParentheses := Inner.FContainerNeedsParentheses;
    finally
      FListParser := Inner.FListParser;
      FListLexer := Inner.FListLexer;
      FCheckParser := Inner.FCheckParser;
      FCheckLexer := Inner.FCheckLexer;
      Inner.FSourceMap.Free;
    end;
  finally
    Inner.Free;
  end;
end;

function TGocciaJSXTransformer.ContainerName(const AKind: TContainerKind;
  const AAttributeName: string): string;
begin
  case AKind of
    ckAttribute:
      Result := Format('the value of attribute %s', [AAttributeName]);
    ckSpreadAttribute:
      Result := 'the spread attribute';
    ckSpreadChild:
      Result := 'the spread child';
  else
    Result := 'the expression container';
  end;
end;

// The line and column of the input position AIndex, read on from AFromIndex,
// which is at AFromLine and AFromColumn, as AdvanceInput counts them.
procedure TGocciaJSXTransformer.PositionAt(const AIndex, AFromIndex,
  AFromLine, AFromColumn: Integer; out ALine, AColumn: Integer);
var
  Index: Integer;
begin
  ALine := AFromLine;
  AColumn := AFromColumn;
  for Index := AFromIndex to AIndex - 1 do
    if EndsLineAt(FSource, Index) then
    begin
      Inc(ALine);
      AColumn := 1;
    end
    else
      Inc(AColumn);
end;

{ The parsers that read a container's text take whatever an expression may
  hold in any file, every compatibility option but one: they insert
  semicolons as the program's parser does, AAutomaticSemicolonInsertion,
  since that changes where a function body's statements end. What the
  program's other options refuse in the text, its parse refuses after this
  pass. }
procedure ConfigureContainerParser(const AParser: TGocciaParser;
  const AAutomaticSemicolonInsertion: Boolean);
var
  Options: TGocciaParserOptions;
begin
  FillChar(Options, SizeOf(Options), 0);
  Options.AutomaticSemicolonInsertion := AAutomaticSemicolonInsertion;
  Options.VarDeclarationsEnabled := True;
  Options.FunctionDeclarationsEnabled := True;
  Options.TraditionalForLoopsEnabled := True;
  Options.WhileLoopsEnabled := True;
  Options.LooseEqualityEnabled := True;
  Options.NonStrictModeEnabled := True;
  Options.ImportMetaAllowed := True;
  Options.LabelStatementsEnabled := True;
  Options.ForInLoopsEnabled := True;
  AParser.ApplyOptions(Options);
end;

{ A lexer for a container's text. It reads HTML-like comments, which
  `--compat-annex-b` reads in a script, only to notice one (CheckContainer). }
function CreateContainerLexer(const ASource, AFileName: string): TGocciaLexer;
begin
  Result := TGocciaLexer.Create(ASource, AFileName);
  Result.OmitErrorSource := True;
  Result.HTMLComments := True;
end;

(* Checks that the text of the container that starts at AStart, at AStartLine
  and AStartColumn, and ends at FPos, its `}`, is one expression: the JSX
  grammar's AssignmentExpression, after a `...` in a spread; a comma
  expression is one too, as TypeScript reads it, and goes in parentheses in
  the factory's call. The text is copied into source this pass writes, where
  a `)` or a `,` in it would end its argument or property and the rest would
  run outside it (`<a>{1), (f()), (2}</a>`). Its elements, from
  FElementSpans[AFirstElement] on, were checked when they were read, and each
  stands in for itself as a call: the parser reads the rest of the text, so
  the text it reads costs no more than the container's own, however deep
  elements and containers nest. A diagnostic stands where the parser stopped,
  in this input.

  This pass does not know what kind of function the text stands in, and
  `await` and `yield` are operators in some and names in others. A text that
  holds either word is read as each kind reads it, and accepted when one
  reading holds it whole. Another reading that ends at a `)`, `]` or `}`
  could close what the pass writes around the text, and the text is refused.
  Another that fails, or ends at another token, is left to the program's
  parse, which fails there too, but only when it read the same tokens as the
  whole one up to that point: a `/` that divides after a name and starts a
  regular expression after an operator (`await ++ / 1`, `await is / 1`)
  makes the tokens differ, and what the program reads past the `}` is then
  unknown, so the text is refused. So is one with an HTML-like comment,
  which `--compat-annex-b` reads to the end of its line, past the `}`. *)
procedure TGocciaJSXTransformer.CheckContainer(const AKind: TContainerKind;
  const AAttributeName: string; const AStart, AStartLine, AStartColumn,
  AFirstElement: Integer);
const
  ELEMENT_STAND_IN = ' _() ';
  ELEMENT_LINES_STAND_IN = ' _(' + #10 + ') ';
  MAX_FOUND_LENGTH = 20;
  // The kinds of function a text is read as: an async generator, none, an
  // async function and a generator. A text with one of `await` and `yield`
  // needs the first two, one with both all four.
  READING_KINDS = 4;
  READINGS_FOR_ONE_WORD = 2;
  READ_AS_ASYNC: array[0..READING_KINDS - 1] of Boolean =
    (True, False, True, False);
  READ_AS_GENERATOR: array[0..READING_KINDS - 1] of Boolean =
    (True, False, False, True);
type
  TPiece = record
    TextStart: Integer;
    Start: Integer;
    Finish: Integer;
    Line: Integer;
    Column: Integer;
  end;
  TTokenMark = record
    Kind: TGocciaTokenType;
    Start: Integer;
  end;
  TReading = record
    Whole: Boolean;
    Failed: Boolean;
    IsSequence: Boolean;
    NextStart: Integer;
    NextEnd: Integer;
    NextChar: Char;
    // Where the parser stopped, as an offset of the lexer's input, and the
    // tokens it read up to there, when there is more than one reading.
    ErrorOffset: Integer;
    ErrorMessage: string;
    ErrorLine: Integer;
    ErrorColumn: Integer;
    Tokens: array of TTokenMark;
  end;
var
  Finish, From, Line, Column, Index, ReadingCount, Reading, Whole,
    Differs: Integer;
  Pieces: array of TPiece;
  Readings: array[0..READING_KINDS - 1] of TReading;
  Text: TStringBuffer;
  TextRead: string;
  Lexer: TGocciaLexer;
  Parser: TGocciaParser;

  procedure AddPiece(const APieceStart, APieceFinish, APieceLine,
    APieceColumn: Integer);
  begin
    SetLength(Pieces, Length(Pieces) + 1);
    Pieces[High(Pieces)].TextStart := Text.Length;
    Pieces[High(Pieces)].Start := APieceStart;
    Pieces[High(Pieces)].Finish := APieceFinish;
    Pieces[High(Pieces)].Line := APieceLine;
    Pieces[High(Pieces)].Column := APieceColumn;
    Text.Append(Copy(FSource, APieceStart, APieceFinish - APieceStart));
  end;

  // The piece the 0-based offset AOffset into the text read is in, or after.
  function PieceAt(const AOffset: Integer): Integer;
  begin
    Result := High(Pieces);
    while (Result > 0) and (Pieces[Result].TextStart > AOffset) do
      Dec(Result);
  end;

  // Where the text read at AOffset is in this input: an element's stand-in
  // is at the element's `<`.
  procedure LocateOffset(const AOffset: Integer; out AIndex, ALine,
    AColumn: Integer);
  var
    Piece: Integer;
  begin
    if Length(Pieces) = 0 then
    begin
      AIndex := AOffset + 1;
      PositionAt(AIndex, AStart, AStartLine, AStartColumn, ALine, AColumn);
      Exit;
    end;
    Piece := PieceAt(AOffset);
    AIndex := Pieces[Piece].Start + AOffset - Pieces[Piece].TextStart;
    if AIndex > Pieces[Piece].Finish then
      AIndex := Pieces[Piece].Finish;
    PositionAt(AIndex, Pieces[Piece].Start, Pieces[Piece].Line,
      Pieces[Piece].Column, ALine, AColumn);
  end;

  // Whether AText[AFrom ..< ATo] holds AWord, in or out of a name.
  function HoldsText(const AText: string; const AFrom, ATo: Integer;
    const AWord: string): Boolean;
  var
    TextIndex, Steps: Integer;
  begin
    Steps := COMPILE_LIMIT_STEPS;
    for TextIndex := AFrom to ATo - Length(AWord) do
    begin
      CountStep(Steps);
      if (AText[TextIndex] = AWord[1]) and
         (CompareByte(AText[TextIndex], AWord[1],
           Length(AWord) * SizeOf(Char)) = 0) then
        Exit(True);
    end;
    Result := False;
  end;

  // Reads AFrom ..< ATo (0-based) of the lexer's input, AText, as the kind
  // of function AKindIndex names. A parser that fails is replaced, so that
  // what it left half read does not reach the next reading.
  procedure ReadAs(var AParser: TGocciaParser; const ALexer: TGocciaLexer;
    const AText: string; const AFrom, ATo, AKindIndex: Integer;
    const AKeepTokens: Boolean; out AReading: TReading);
  var
    ErrorIndex, TokenIndex: Integer;
    HTMLCommentIndex, HTMLCommentLine, HTMLCommentColumn: Integer;
  begin
    AReading.Whole := False;
    AReading.Failed := False;
    AReading.IsSequence := False;
    AReading.NextStart := ATo;
    AReading.NextEnd := ATo;
    AReading.NextChar := #0;
    AReading.ErrorOffset := -1;
    AParser.SetFunctionContext(READ_AS_ASYNC[AKindIndex],
      READ_AS_GENERATOR[AKindIndex]);
    try
      AReading.Whole := AParser.ReadsOneExpression(AFrom, ATo,
        AReading.NextStart, AReading.NextEnd, AReading.IsSequence);
      if not AReading.Whole and (AReading.NextStart < Length(AText)) then
        AReading.NextChar := AText[AReading.NextStart + 1];
    except
      on E: TGocciaSyntaxError do
      begin
        AReading.Failed := True;
        AReading.ErrorMessage := E.Message;
        AReading.ErrorOffset := ALexer.SourceCoordinates.OffsetAtPosition(
          E.Line, E.Column);
        if Length(Pieces) = 0 then
        begin
          AReading.ErrorLine := E.Line;
          AReading.ErrorColumn := E.Column;
        end
        else
          LocateOffset(AReading.ErrorOffset, ErrorIndex, AReading.ErrorLine,
            AReading.ErrorColumn);
      end;
    end;
    if ALexer.HTMLCommentRead then
    begin
      LocateOffset(ALexer.HTMLCommentOffset, HTMLCommentIndex,
        HTMLCommentLine, HTMLCommentColumn);
      RaiseJSXError(Format('JSX: Expected no "<!--" and no "-->" at the ' +
        'start of a line in %s, which --compat-annex-b reads as a comment ' +
        'to the end of its line', [ContainerName(AKind, AAttributeName)]),
        HTMLCommentLine, HTMLCommentColumn);
    end;
    if AKeepTokens then
    begin
      SetLength(AReading.Tokens, ALexer.Tokens.Count);
      for TokenIndex := 0 to ALexer.Tokens.Count - 1 do
      begin
        AReading.Tokens[TokenIndex].Kind :=
          ALexer.Tokens[TokenIndex].TokenType;
        AReading.Tokens[TokenIndex].Start :=
          ALexer.Tokens[TokenIndex].StartOffset;
      end;
    end
    else
      AReading.Tokens := nil;
    if AReading.Failed then
    begin
      AParser.Free;
      AParser := TGocciaParser.CreateFromLexer(ALexer, FFileName, nil);
      ConfigureContainerParser(AParser, FAutomaticSemicolonInsertion);
    end;
  end;

  procedure ReadEach(var AParser: TGocciaParser; const ALexer: TGocciaLexer;
    const AText: string; const AFrom, ATo: Integer);
  var
    HasAwait, HasYield: Boolean;
    KindIndex: Integer;
  begin
    HasAwait := HoldsText(AText, AFrom + 1, ATo + 1, KEYWORD_AWAIT);
    HasYield := HoldsText(AText, AFrom + 1, ATo + 1, KEYWORD_YIELD);
    if HasAwait and HasYield then
      ReadingCount := READING_KINDS
    else if HasAwait or HasYield then
      ReadingCount := READINGS_FOR_ONE_WORD
    else
      ReadingCount := 1;
    for KindIndex := 0 to ReadingCount - 1 do
      ReadAs(AParser, ALexer, AText, AFrom, ATo, KindIndex, ReadingCount > 1,
        Readings[KindIndex]);
  end;

  procedure RaiseNotWhole(const AReading: TReading);
  var
    PieceIndex: Integer;
    Found: string;
  begin
    LocateOffset(AReading.NextStart, Index, Line, Column);
    PieceIndex := -1;
    if Length(Pieces) > 0 then
      PieceIndex := PieceAt(AReading.NextStart);
    if (PieceIndex >= 0) and (Index >= Pieces[PieceIndex].Finish) then
      Found := '<'
    else
      Found := Copy(FSource, Index, AReading.NextEnd - AReading.NextStart);
    if Length(Found) > MAX_FOUND_LENGTH then
      Found := Copy(Found, 1, MAX_FOUND_LENGTH) + '...';
    RaiseJSXError(Format('JSX: Expected "}" to end %s, found "%s"',
      [ContainerName(AKind, AAttributeName), Found]), Line, Column);
  end;

  // The offset where AReading, which does not hold the text whole, reads
  // other tokens than AWhole, which does, or -1 when it reads the same
  // tokens up to where it stops and stops at one of them.
  function FirstDifference(const AReading, AWhole: TReading): Integer;
  var
    TokenIndex: Integer;
    StopsAtToken: Boolean;
  begin
    StopsAtToken := not AReading.Failed;
    for TokenIndex := 0 to High(AReading.Tokens) do
    begin
      if (TokenIndex > High(AWhole.Tokens)) or
         (AReading.Tokens[TokenIndex].Kind <>
          AWhole.Tokens[TokenIndex].Kind) or
         (AReading.Tokens[TokenIndex].Start <>
          AWhole.Tokens[TokenIndex].Start) then
        Exit(AReading.Tokens[TokenIndex].Start);
      if AReading.Tokens[TokenIndex].Start = AReading.ErrorOffset then
        StopsAtToken := True;
    end;
    if StopsAtToken then
      Result := -1
    else
      Result := AReading.ErrorOffset;
  end;

begin
  Finish := FPos;
  if SkipTriviaAt(AStart) >= Finish then
    RaiseJSXError(Format('JSX: Expected an expression in %s',
      [ContainerName(AKind, AAttributeName)]));

  Pieces := nil;
  if AFirstElement = FElementSpanCount then
  begin
    if not Assigned(FCheckParser) then
    begin
      FCheckLexer := CreateContainerLexer(FSource, FFileName);
      FCheckParser := TGocciaParser.CreateFromLexer(FCheckLexer, FFileName,
        nil);
      ConfigureContainerParser(FCheckParser, FAutomaticSemicolonInsertion);
    end;
    ReadEach(FCheckParser, FCheckLexer, FSource, AStart - 1, Finish - 1);
  end
  else
  begin
    Text := TStringBuffer.Create(Finish - AStart);
    From := AStart;
    Line := AStartLine;
    Column := AStartColumn;
    for Index := AFirstElement to FElementSpanCount - 1 do
    begin
      AddPiece(From, FElementSpans[Index].Start, Line, Column);
      if FElementSpans[Index].HasLineBreak then
        Text.Append(ELEMENT_LINES_STAND_IN)
      else
        Text.Append(ELEMENT_STAND_IN);
      From := FElementSpans[Index].Finish;
      Line := FElementSpans[Index].EndLine;
      Column := FElementSpans[Index].EndColumn;
    end;
    AddPiece(From, Finish, Line, Column);
    TextRead := Text.ToString;
    Lexer := CreateContainerLexer(TextRead, FFileName);
    Parser := nil;
    try
      Parser := TGocciaParser.CreateFromLexer(Lexer, FFileName, nil);
      ConfigureContainerParser(Parser, FAutomaticSemicolonInsertion);
      ReadEach(Parser, Lexer, TextRead, 0, Length(TextRead));
    finally
      Parser.Free;
      Lexer.Free;
    end;
  end;

  Whole := -1;
  for Reading := 0 to ReadingCount - 1 do
    if (Whole < 0) and Readings[Reading].Whole then
      Whole := Reading;
  // No reading holds the text: the first one says where it goes wrong.
  if Whole < 0 then
  begin
    if not Readings[0].Failed then
      RaiseNotWhole(Readings[0]);
    RaiseJSXError(Format('JSX: %s in %s', [Readings[0].ErrorMessage,
      ContainerName(AKind, AAttributeName)]), Readings[0].ErrorLine,
      Readings[0].ErrorColumn);
  end;

  for Reading := 0 to ReadingCount - 1 do
    if not Readings[Reading].Whole then
    begin
      if not Readings[Reading].Failed and
         CharInSet(Readings[Reading].NextChar, [')', ']', '}']) then
        RaiseNotWhole(Readings[Reading]);
      Differs := FirstDifference(Readings[Reading], Readings[Whole]);
      if Differs >= 0 then
      begin
        LocateOffset(Differs, Index, Line, Column);
        RaiseJSXError(Format('JSX: The text in %s reads as other tokens ' +
          'where "await" or "yield" is a name than where it is an ' +
          'operator; put parentheses around what each applies to',
          [ContainerName(AKind, AAttributeName)]), Line, Column);
      end;
    end;

  for Reading := 0 to ReadingCount - 1 do
    if Readings[Reading].Whole and Readings[Reading].IsSequence then
      FContainerNeedsParentheses := True;
end;

(* The text of an expression container, from FPos, up to the `}` that closes
  it, which is left for the caller, with its elements transformed; and a
  check that the text holds one expression (CheckContainer). *)
procedure TGocciaJSXTransformer.CopyJSXExpression(const AKind: TContainerKind;
  const AAttributeName: string);
var
  SavedTokenKind: TLastTokenKind;
  Start, StartLine, StartColumn, FirstElement: Integer;
begin
  SavedTokenKind := FLastTokenKind;
  FLastTokenKind := ltkOperator;
  // The container's `{`, consumed with the element: what follows it starts
  // an AssignmentExpression.
  FLastSignificant := FPos - 1;
  Start := FPos;
  StartLine := FLine;
  StartColumn := FColumn;
  FirstElement := FElementSpanCount;
  Inc(FContainerDepth);
  // A level of its own, as a template substitution's: no member or statement
  // stands right in it.
  PushNest(nkSubstitution, FLastSignificant, FLastTokenKind);
  try
    TransformSource(True);
  finally
    PopNest;
    Dec(FContainerDepth);
  end;
  // A container the input ends in is reported with the element it is in.
  if not IsAtEnd then
    CheckContainer(AKind, AAttributeName, Start, StartLine, StartColumn,
      FirstElement);
  FElementSpanCount := FirstElement;
  FLastTokenKind := SavedTokenKind;
end;

procedure TGocciaJSXTransformer.ExpectJSXClosingTag(const ATagName: string);
var
  ClosingTag: string;
  ClosingKind: TJSXTagNameKind;
  LineBreaks, NameLineBreaks: Integer;
begin
  NoteToken(jtkPunctuator, FPos, FPos + 1);
  NoteToken(jtkPunctuator, FPos + 1, FPos + 2);
  AdvanceInput;
  AdvanceInput;
  LineBreaks := SkipTagTrivia;
  ClosingTag := ReadJSXTagName(ClosingKind, NameLineBreaks);
  Inc(LineBreaks, NameLineBreaks + SkipTagTrivia);
  if not IsAtEnd and (CurrentChar = '>') then
  begin
    NoteToken(jtkPunctuator, FPos, FPos + 1);
    AdvanceInput;
  end
  else if ClosingTag = ATagName then
    RaiseJSXError(Format('JSX: Expected ">" to end the closing tag </%s>',
      [ATagName]));
  if ClosingTag <> ATagName then
    RaiseJSXError(Format('JSX: Expected closing tag </%s> but found </%s>',
      [ATagName, ClosingTag]));
  // Line breaks inside the closing tag, emitted before the call's `)` so the
  // code after the element stays on its own lines.
  EmitLineBreaks(LineBreaks);
end;

procedure TGocciaJSXTransformer.ScanPragmas;
var
  SavedPos, SavedLine, SavedColumn, SavedNextCharLook: Integer;
  CommentStart, PragmaPos: Integer;
  CommentText, PragmaValue: string;

  function ExtractFirstWord(const AText: string; AStart: Integer): string;
  var
    I, WordStart: Integer;
  begin
    Result := '';
    I := AStart;
    while (I <= Length(AText)) and CharInSet(AText[I], [' ', #9]) do
      Inc(I);
    WordStart := I;
    while (I <= Length(AText)) and not CharInSet(AText[I], [' ', #9, #10, #13, '*', '/']) do
      Inc(I);
    if I > WordStart then
      Result := Copy(AText, WordStart, I - WordStart);
  end;

  function IsPragmaDirective(const AComment: string; const ADirective: string): Integer;
  var
    I: Integer;
  begin
    Result := 0;
    I := 1;
    while (I <= Length(AComment)) and CharInSet(AComment[I], ['/', '*', ' ', #9]) do
      Inc(I);
    if Copy(AComment, I, Length(ADirective)) = ADirective then
      Result := I;
  end;

  // Whether AValue is a name or names joined by dots (`h`, `React.createElement`),
  // of the characters the lexer reads in names; a Unicode escape is not taken.
  // The value is copied into each call the pass writes, so anything else could
  // run outside it (`h),(f()),(h`); such a pragma is ignored, as TypeScript
  // and esbuild ignore such a value in their `@jsx` pragma.
  function IsQualifiedName(const AValue: string): Boolean;
  var
    I: Integer;
    AtPartStart: Boolean;
  begin
    AtPartStart := True;
    for I := 1 to Length(AValue) do
    begin
      if AValue[I] = '.' then
      begin
        if AtPartStart then
          Exit(False);
        AtPartStart := True;
      end
      else if AtPartStart then
      begin
        if not (IsIdentifierStart(AValue[I]) or
                IsNonASCIINamePart(AValue[I])) then
          Exit(False);
        AtPartStart := False;
      end
      else if not (IsIdentifierPart(AValue[I]) or
                   IsNonASCIINamePart(AValue[I])) then
        Exit(False);
    end;
    Result := not AtPartStart;
  end;

  procedure CheckPragma(const AComment: string);
  begin
    PragmaPos := IsPragmaDirective(AComment, '@jsxFactory ');
    if PragmaPos > 0 then
    begin
      PragmaValue := ExtractFirstWord(AComment, PragmaPos + 12);
      if IsQualifiedName(PragmaValue) then
        FFactoryName := PragmaValue;
    end;

    PragmaPos := IsPragmaDirective(AComment, '@jsxFragment ');
    if PragmaPos > 0 then
    begin
      PragmaValue := ExtractFirstWord(AComment, PragmaPos + 13);
      if IsQualifiedName(PragmaValue) then
        FFragmentName := PragmaValue;
    end;
  end;

begin
  SavedPos := FPos;
  SavedLine := FLine;
  SavedColumn := FColumn;
  SavedNextCharLook := FNextCharLook;

  while not IsAtEnd do
  begin
    if IsWhiteSpace(CurrentChar) then
    begin
      AdvanceInput;
      Continue;
    end;

    if (CurrentChar = '/') and (PeekAt(1) = '/') then
    begin
      CommentStart := FPos;
      while not IsAtEnd and not EndsLine(CurrentChar) do
        AdvanceInput;
      CommentText := Copy(FSource, CommentStart, FPos - CommentStart);
      CheckPragma(CommentText);
      Continue;
    end;

    if (CurrentChar = '/') and (PeekAt(1) = '*') then
    begin
      CommentStart := FPos;
      AdvanceInput;
      AdvanceInput;
      while not IsAtEnd do
      begin
        if (CurrentChar = '*') and (PeekAt(1) = '/') then
        begin
          AdvanceInput;
          AdvanceInput;
          Break;
        end;
        AdvanceInput;
      end;
      CommentText := Copy(FSource, CommentStart, FPos - CommentStart);
      CheckPragma(CommentText);
      Continue;
    end;

    Break;
  end;

  // The transform reads these comments again from SavedPos: its next look at
  // the run's limits is where it was, not past the comments this scan read.
  FPos := SavedPos;
  FLine := SavedLine;
  FColumn := SavedColumn;
  FNextCharLook := SavedNextCharLook;
end;

(* Copies the source, transforming its elements. With AContainer it reads the
  contents of an expression container or a template substitution and stops,
  without consuming it, at the `}` that closes it, or at the end of the
  input: everything inside is read by the rules the top level is, so a
  brace in a string, template, comment, regular expression or element is
  not that `}`. *)
procedure TGocciaJSXTransformer.TransformSource(const AContainer: Boolean);
var
  C: Char;
  Before, GuardPosition, BraceDepth, ParenDepth: Integer;
  FirstElement, ElementStart, ElementLine: Integer;
  HasLessThan, IsCallee, ContinuesCallee: Boolean;
  Context: TScanContext;
  KindBefore: TLastTokenKind;
begin
  if AContainer then
  begin
    Inc(FExpressionDepth);
    if NestingDepthExceeded(FExpressionDepth) then
      RaiseJSXError(Format(SErrorNestingLimitExceeded, [MAX_NESTING_DEPTH]));
    Context := scExpression;
  end
  else
    Context := scSource;
  HasLessThan := False;
  try
    AddIdentityMapping;
    GuardPosition := 0;
    BraceDepth := 0;
    ParenDepth := FParenDepth;
    while not IsAtEnd do
    begin
      RequireScanProgress(GuardPosition, Context);
      C := CurrentChar;

      if (C = '/') and (PeekAt(1) = '/') then
      begin
        CopyLineComment;
        Continue;
      end;

      if (C = '/') and (PeekAt(1) = '*') then
      begin
        CopyBlockComment;
        Continue;
      end;

      // Regex literal: '/' at an expression-start position. Without this branch,
      // the transformer would fall into CopyOperator on a single '/' and then
      // happily scan the regex body as JS source — which means '<name>' inside
      // a regex (named groups, character classes, etc.) gets mistaken for a
      // JSX opening tag, sending TransformJSXElement / EmitJSXChildren into a
      // runaway recursive descent.
      if (C = '/') and RegexMayStart then
      begin
        CopyRegexLiteral;
        Continue;
      end;

      if CharInSet(C, ['''', '"']) then
      begin
        Before := FLastSignificant;
        KindBefore := FLastTokenKind;
        CopyString(C);
        NoteMemberName(Before, KindBefore);
        Continue;
      end;

      if C = '`' then
      begin
        Before := FLastSignificant;
        ContinuesCallee := FIsTypeScript and
          (((FCalleeEnd > 0) and (Before = FCalleeEnd)) or
           ((FNewTypeArgumentsEnd > 0) and (Before = FNewTypeArgumentsEnd)));
        CopyTemplate;
        if ContinuesCallee then
          FCalleeEnd := FLastSignificant;
        Continue;
      end;

      // A line break may start a statement, so it reads as an operator —
      // except at the top level of a for header, where none can start and the
      // token before still decides what `of` is. After an expression's end it
      // is ltkLineBreak, since the expression may also go on.
      if EndsLine(C) then
      begin
        CopyChar;
        if (C = #13) and not IsAtEnd and (CurrentChar = #10) then
          CopyChar;
        AddIdentityMapping;
        if not InForHeader then
        begin
          // So is one after a member's type that ends in a word an operator
          // can be, `m(): void` and `[k]?<T>(t: T): T` on the next line.
          if (FLastTokenKind in [ltkExpressionEnd, ltkLineBreak]) or
             (InMembers and (FTypeEnd > 0) and
              (FLastSignificant = FTypeEnd - 1)) then
            FLastTokenKind := ltkLineBreak
          else
            FLastTokenKind := ltkOperator;
        end;
        Continue;
      end;

      if IsWhiteSpace(C) then
      begin
        CopyChar;
        Continue;
      end;

      if (C = '<') and (FCalleeEnd > 0) and (FLastSignificant = FCalleeEnd) and
         (FPos >= FTypeEnd) then
        NoteNewTypeArguments;

      if (C = '<') and (FPos >= FTypeEnd) and (FPos >= FTypeScannedTo) then
        NoteTypeParameterList;

      if (C = '<') and (FPos >= FTypeEnd) and (FPos >= FTypeScannedTo) then
        NoteHeritageTypeArguments;

      if (C = '<') and FIsTypeScript and (FPos >= FTypeEnd) and
         (FPos >= FTypeScannedTo) then
        if FLastTokenKind = ltkExpressionEnd then
          NoteCallTypeArguments(False)
        else if FollowsOptionalChain then
          NoteCallTypeArguments(True);

      if IsJSXStart then
      begin
        // In `new <Tag />()` the element is the callee, so the factory's call
        // needs parentheses: `new factory(Tag, null)()` constructs the factory.
        IsCallee := CalleeMayStart(FLastSignificant);
        if IsCallee then
          Emit('(')
        // `return<b />`: the factory's name would go on with the keyword.
        else if (FPos > 1) and IsIdentifierPart(FSource[FPos - 1]) then
          Emit(' ');
        FirstElement := FElementSpanCount;
        ElementStart := FPos;
        ElementLine := FLine;
        TransformJSXElement;
        if FContainerDepth > 0 then
        begin
          FElementSpanCount := FirstElement;
          if FElementSpanCount = Length(FElementSpans) then
            SetLength(FElementSpans, 2 * FElementSpanCount + 4);
          FElementSpans[FElementSpanCount].Start := ElementStart;
          FElementSpans[FElementSpanCount].Finish := FPos;
          FElementSpans[FElementSpanCount].EndLine := FLine;
          FElementSpans[FElementSpanCount].EndColumn := FColumn;
          FElementSpans[FElementSpanCount].HasLineBreak := FLine <> ElementLine;
          Inc(FElementSpanCount);
        end;
        if IsCallee then
        begin
          Emit(')');
          AnchorOrigin;
        end;
        // Re-anchor following tokens on this line (and after multiline JSX text)
        // to their original line and column.
        AddIdentityMapping;
        // Its tokens were not copied, so FLastSignificant may not have moved.
        FNewEnd := 0;
        FCalleeEnd := 0;
        FNewTypeArgumentsEnd := 0;
        Continue;
      end;

      if IsIdentifierStart(C) or IsNonASCIINamePart(C) then
      begin
        CopyIdentifierOrKeyword;
        Continue;
      end;

      if CharInSet(C, ['0'..'9']) or
         ((C = '.') and CharInSet(PeekAt(1), ['0'..'9'])) then
      begin
        Before := FLastSignificant;
        KindBefore := FLastTokenKind;
        CopyNumber;
        NoteMemberName(Before, KindBefore);
        Continue;
      end;

      if AContainer then
        if C = '{' then
          Inc(BraceDepth)
        else if C = '}' then
        begin
          if BraceDepth = 0 then
            Exit;
          Dec(BraceDepth);
        end
        else if (C = '<') and (BraceDepth = 0) and
                (FParenDepth = ParenDepth) then
          HasLessThan := True;

      Before := FLastSignificant;
      CopyOperator;
      NoteCalleeOperator(Before);
      // The `>` that closes a type's last list ends the operand before the
      // type (NoteTypeAfterWord, NoteNewTypeArguments).
      if FPos = FTypeEnd then
        FLastTokenKind := ltkExpressionEnd;
    end;
  finally
    if AContainer then
    begin
      Dec(FExpressionDepth);
      FContainerNeedsParentheses := HasLessThan;
    end;
  end;
end;

end.
