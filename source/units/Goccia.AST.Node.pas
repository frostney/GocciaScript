unit Goccia.AST.Node;

{$I Goccia.inc}

interface

uses
  Classes,
  Generics.Collections,

  Goccia.Coverage.Hints,
  Goccia.SourceSpan;

type
  { How a binding was declared: what the parser records and every scope keeps }
  TGocciaDeclarationType = (dtLet, dtConst, dtParameter, dtVar);

  { ADR 0134 static detection. What the parser found in a function's own code,
    its parameter list included and the bodies of nested functions excluded:
    a call whose callee is the plain identifier `eval` (ES2026 §13.3.6.1 makes
    it a direct eval when the callee is %eval% at run time), and whether one
    such call is in non-strict code, so that a var it declares may land in the
    function's variable environment (§19.2.1.3 EvalDeclarationInstantiation). }
  TGocciaDirectEvalUsageFlag = (deuDirectEval, deuSloppyDirectEval);
  TGocciaDirectEvalUsage = set of TGocciaDirectEvalUsageFlag;

  TGocciaASTArena = class;

  { Every object a parse allocates for its tree: the nodes, and the four
    helper classes that are not nodes (TGocciaClassDefinition,
    TGocciaDestructuringProperty, TGocciaObjectMatchProperty,
    TGocciaMatchClause).

    Ownership rule (ADR 0143): an AST object created while a parse runs belongs
    to that parse's arena, and only the arena frees it. The arena is handed to
    the TGocciaProgram the parse returns, so freeing the program frees the
    whole tree, and a parse that raises frees what it built. A node therefore
    never frees another AST object, and a container a node holds (a list, a
    map) never owns its elements: the node frees the container alone.
    Sharing a node between two parents, or reusing it in a rewritten tree, is
    safe for the same reason.

    An object freed explicitly before its arena (a node the parser discards)
    leaves the arena first, so the arena does not free it twice. An object
    created with no parse running (a compiler temporary, a unit test's
    hand-built node) has no arena; whoever creates it frees it. }
  TGocciaASTObject = class
  private
    FArena: TGocciaASTArena;
    { Its slot in FArena, so leaving the arena costs O(1). }
    FArenaIndex: Integer;
    { Its memory is in an arena chunk, not a heap block of its own. }
    FInArenaMemory: Boolean;
  protected
    { False for an object that owns its arena instead of belonging to one:
      TGocciaProgram. }
    class function JoinsArena: Boolean; virtual;
  public
    { During a parse, an object that joins the arena is placed in the arena's
      memory: a bump in a large chunk instead of a heap block, whose size
      classes rounded a 96-112 byte node up to 128 bytes. Freeing such an
      object early finalizes its fields; its memory goes with the arena. }
    class function NewInstance: TObject; override;
    procedure FreeInstance; override;
    procedure AfterConstruction; override;
  end;

  { Owns the AST objects of one parse. Freeing it frees every object still in
    it, in no particular order: no AST object's destructor touches another. }
  TGocciaASTArena = class
  private
    FObjects: TFPList;
    FChunks: array of Pointer;
    FChunkCount: Integer;
    FBump, FBumpEnd: PByte;
    FAbandoned: Boolean;
    { The sources the tree's spans point into, held for as long as the tree:
      a span keeps only a plain reference, and the lexer that created the
      coordinates is usually freed once parsing ends. FLastCoordinates is the
      last one kept, so a node from the same source costs one comparison. }
    FKeptCoordinates: array of IGocciaSourceCoordinates;
    FLastCoordinates: TGocciaSourceCoordinates;
    procedure KeepNewCoordinates(const ACoordinates: TGocciaSourceCoordinates);
    function AllocateInstance(const ASize: PtrUInt): Pointer;
    procedure Adopt(const AObject: TGocciaASTObject);
    procedure Forget(const AObject: TGocciaASTObject);
    function GetCount: Integer;
  public
    constructor Create;
    destructor Destroy; override;
    property Count: Integer read GetCount;
    { Gives the chunk memory back without destroying the objects in it, for
      a caller that is done with the whole tree and wants its memory sooner
      than destroying half a million objects one by one allows. What the
      objects own outside the chunks (child lists, strings, literal values)
      stays allocated. After this no object of the arena may be used, and
      destroying the arena frees only the arena itself. }
    procedure AbandonMemory;
    { Keeps ACoordinates (nil is ignored) alive until the arena is destroyed. }
    procedure KeepCoordinates(const ACoordinates: TGocciaSourceCoordinates); inline;
    { diagnostics: instance bytes per class, largest first }
    function ClassStats(const AMax: Integer): string;
  end;

  TGocciaASTNode = class;

  { A piece of syntax that has a range but no node of its own: the parser
    keeps an object literal's members in maps, a function's parameters in
    records, and an import's module path as a string, so none of them is a
    TGocciaASTNode. ForEachChild reports one between EnterPart and
    LeavePart, with the nodes inside it in between. }
  TGocciaASTPartKind = (
    apkProperty,        // A member of an object literal
    apkParameter,       // A function's parameter
    apkModuleSpecifier, // The module path of an import or re-export
    apkClassMethod,     // A class's method, getter or setter
    apkClassField,      // A class's field
    apkClassAccessor,   // A class's `accessor` field
    apkStaticBlock,     // A class's `static { }` block
    { A module specifier: the whole `b as bb`, `type C`, or `* as ns`. }
    apkImportDefaultSpecifier,   // `d` in `import d from "m"`
    apkImportNamespaceSpecifier, // `* as ns`
    apkImportSpecifier,          // `b as bb` in `import { b as bb }`
    apkExportSpecifier,          // `f as g` in `export { f as g }`
    // An import attribute, `type: "json"` in a `with` clause: its key (an
    // identifier or string key kind below) and its value.
    apkImportAttribute,
    apkImportAttributeValue,     // the value's string literal
    { A static key of an object property or class member, by what it is. The
      parser keeps the key as a string, so its range is the only record. }
    apkKeyIdentifier,   // `k`, `#p`, or a reserved word used as a name
    apkKeyString,       // `"k-1"`
    apkKeyNumeric,      // `2`
    apkKeyBigInt,       // `2n`
    { The literal of a literal type (`true`, `` `id` ``); a string, number or
      bigint one is the key kind above that names its spelling. }
    apkBooleanLiteral,
    apkTemplateLiteral,
    { Type syntax the parser erased, recorded only when the parse asks for it
      (TGocciaParserOptions.RecordTypeRanges). Named in the view as
      typescript-estree names it, with a `TS` prefix. }
    apkTypeAnnotation,             // `: T`, and the `=> R` of a function type
    apkTypeParameterDeclaration,   // `<T, U>` where generics are declared
    apkTypeParameter,              // `const T extends U = V`
    apkTypeParameterInstantiation, // `<string>` where generics are applied
    apkTypeReference,              // `Map<K, V>`, `ns.T`, `const` in `as const`
    apkUnionType,
    apkIntersectionType,
    apkArrayType,                  // `T[]`
    apkIndexedAccessType,          // `T["k"]`
    apkTupleType,
    apkNamedTupleMember,           // `name?: T` in a tuple
    apkOptionalType,               // `T?` in a tuple
    apkRestType,                   // `...T` in a tuple
    apkTypeLiteral,                // `{ a: T }`
    apkPropertySignature,
    apkMethodSignature,
    apkCallSignature,              // `(a: T): R` in a type literal
    apkConstructSignature,         // `new (a: T): R` in a type literal
    apkIndexSignature,             // `[key: string]: T`
    apkMappedType,                 // `{ [K in keyof T]: U }`
    apkFunctionType,               // `(a: T) => R`
    apkConstructorType,            // `new (a: T) => R`
    apkParenthesizedType,
    apkLiteralType,                // `'a'`, `1`, `-1`, `true`
    apkTemplateLiteralType,        // `` `id-${number}` ``
    apkTypeOperator,               // `keyof T`, `readonly T[]`, `unique symbol`
    apkTypeQuery,                  // `typeof x`
    apkImportType,                 // `import("m").T`
    apkConditionalType,
    apkInferType,
    apkTypePredicate,              // `x is T`, `asserts x`
    apkThisType,
    apkAnyKeyword, apkUnknownKeyword, apkNumberKeyword, apkBigIntKeyword,
    apkBooleanKeyword, apkStringKeyword, apkSymbolKeyword, apkObjectKeyword,
    apkNeverKeyword, apkUndefinedKeyword, apkVoidKeyword, apkNullKeyword,
    apkIntrinsicKeyword,
    apkInterfaceBody,
    apkInterfaceHeritage,          // `Base<T>` in `interface I extends Base<T>`
    apkClassImplements             // `Shape<T>` in `class C implements Shape<T>`
  );

  TGocciaASTPartFlag = (
    apfComputed,  // Property, class member: `[key]`
    apfShorthand, // Property: `{ key }`
    apfMethod,    // Property: `key() {}`, `get key() {}`, `set key(v) {}`
    apfRest,      // Parameter: `...rest`
    apfStatic,    // Class member: `static`
    apfTypeOnly   // Module specifier: written with `type`, or in a type-only statement
  );
  TGocciaASTPartFlags = set of TGocciaASTPartFlag;

  { A part the parser measured and that holds nothing, as a leaf: a module
    specifier or a static key. Equal offsets mean the parser did not record
    one. }
  TGocciaASTPartRange = record
    Kind: TGocciaASTPartKind;
    StartOffset: Integer;
    EndOffset: Integer;
    Flags: TGocciaASTPartFlags;
  end;
  TGocciaASTPartRangeArray = array of TGocciaASTPartRange;

  // One `key: "value"` of an import's or re-export's `with` clause.
  TGocciaImportAttributeRange = record
    StartOffset: Integer;
    EndOffset: Integer;
    Key: TGocciaASTPartRange;
    ValueStartOffset: Integer;
    ValueEndOffset: Integer;
  end;
  TGocciaImportAttributeRangeArray = array of TGocciaImportAttributeRange;

  { One piece of erased type syntax. A type's ranges are kept in source
    order, each one followed by the ranges inside it: SubtreeEnd is the index
    just past the last of those, so the array is a tree without pointers.
    A TGocciaASTPartRange is a leaf whose equal offsets mean "not recorded";
    a type range always holds what the parser read, and may hold more. }
  TGocciaTypeRange = record
    Kind: TGocciaASTPartKind;
    StartOffset: Integer;
    EndOffset: Integer;
    Flags: TGocciaASTPartFlags;
    SubtreeEnd: Integer;
  end;
  TGocciaTypeRangeArray = array of TGocciaTypeRange;

  { Which of a node's types VisitTypeRanges reports. A function's or a
    class's type parameters come before its parameters or heritage in the
    source, and the rest of its types after them. A function's TypeScript
    `this` parameter is recorded as a type, a Parameter part, and comes
    with its type parameters, after them. }
  TGocciaTypeRangeFilter = (trfAll, trfTypeParameters, trfAfterTypeParameters);

  { Receives a node's children from TGocciaASTNode.ForEachChild. }
  TGocciaASTChildVisitor = class
  protected
    { the nodes visited since the last look at the run's limits (CountStep); 0 in a new visitor, so a walk over a
      few nodes looks at nothing }
    FLimitSteps: Integer;
    { one node of a walk over the tree: every COMPILE_LIMIT_STEPS nodes, a look at the run's limits
      (Goccia.NativeLimits CheckCompileLimits, which raises ECompileStopped once the run is to stop) }
    procedure CountStep; inline;
  public
    { ANode may be nil; a visitor ignores it. }
    procedure VisitChild(const ANode: TGocciaASTNode); virtual; abstract;
    procedure EnterPart(const AKind: TGocciaASTPartKind;
      const AStartOffset, AEndOffset: Integer;
      const AFlags: TGocciaASTPartFlags); virtual; abstract;
    procedure LeavePart; virtual; abstract;
  end;

  TGocciaASTNode = class(TGocciaASTObject)
  private
    FSpan: TGocciaSourceSpan;
    function GetLine: Integer;
    function GetColumn: Integer;
  public
    constructor Create(const ASpan: TGocciaSourceSpan);
    { Reports the nodes nested immediately beneath this one, in source order,
      to AVisitor (ADR 0162). The one walk over the tree's syntax that a tool
      outside the evaluator and the compiler shares, so that a new node class
      describes its own children here rather than in every such tool. A node
      with no children keeps the default, which reports none. }
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); virtual;
    property Span: TGocciaSourceSpan read FSpan;
    property Line: Integer read GetLine;
    property Column: Integer read GetColumn;
  end;

  { A TypeScript assertion erased from the tree: `x as T` (and `as const`),
    `x satisfies T`, `x!`, and the type arguments of a value that no call
    follows, `f<T>` (an instantiation expression). }
  TGocciaTypeAssertionKind = (takAs, takSatisfies, takNonNull,
    takInstantiation);

  { Where an erased assertion's text is, as offsets into the parsed text:
    the `as`, `satisfies` or `!` and the type after it, or the type argument
    list from its `<`, or from the opening parenthesis when the expression
    was parenthesized before it. }
  TGocciaTypeAssertion = record
    Kind: TGocciaTypeAssertionKind;
    StartOffset: Integer;
    EndOffset: Integer;
    { The asserted type, when the parse recorded it. }
    TypeRanges: TGocciaTypeRangeArray;
  end;

  TGocciaExpression = class(TGocciaASTNode)
  private
    FParenthesized: Boolean;
    FParenStartOffset: Integer;
    FParenEndOffset: Integer;
    FTypeAssertions: array of TGocciaTypeAssertion;
    FTypeRanges: TGocciaTypeRangeArray;
    function GetTypeAssertionCount: Integer;
    function GetTypeAssertion(const AIndex: Integer): TGocciaTypeAssertion;
  public
    { Records an assertion applied to this expression. The parser leaves the
      expression itself in the tree and drops the assertion, so this is the
      only place its extent survives. Recorded in source order, so each one
      ends after the one before it. }
    procedure AddTypeAssertion(const AKind: TGocciaTypeAssertionKind;
      const AStartOffset, AEndOffset: Integer;
      const ATypeRanges: TGocciaTypeRangeArray = nil);
    { Forgets the last assertion recorded, for the parser to give its text to
      the construct around the expression instead. }
    procedure DropLastTypeAssertion;
    { Records type syntax that belongs to this expression and was erased
      from it: a function's type parameters and return type, a call's type
      arguments. Only a node whose ForEachChild reports TypeRanges keeps any. }
    procedure AddTypeRanges(const ARanges: TGocciaTypeRangeArray);
    { Records the outermost pair of parentheses around this expression, as
      offsets into the parsed text. The parser drops the parentheses from the
      tree, so this is the only place their extent survives. }
    procedure MarkParenthesized(const AStartOffset, AEndOffset: Integer);
    { True when MarkParenthesized recorded where the parentheses are. An
      expression can be Parenthesized without it: the parser also marks
      synthesized wrappers. }
    function HasParenRange: Boolean;
    { Copies recorded parentheses and TypeScript assertions from ASource, for
      a pattern node built to replace an expression. Call it on a newly built
      node: the assertions are appended to any the node already has, and
      copied parentheses also mark the node Parenthesized. }
    procedure CopyWrappersFrom(const ASource: TGocciaExpression);
    property Parenthesized: Boolean read FParenthesized write FParenthesized;
    property ParenStartOffset: Integer read FParenStartOffset;
    property ParenEndOffset: Integer read FParenEndOffset;
    property TypeAssertionCount: Integer read GetTypeAssertionCount;
    property TypeAssertions[const AIndex: Integer]: TGocciaTypeAssertion
      read GetTypeAssertion;
    property TypeRanges: TGocciaTypeRangeArray read FTypeRanges;
  end;

  // A list of expressions that does not own them. Units that pass one to
  // another use this alias, so that FPC builds one specialization of it.
  TGocciaExpressionList = TList<TGocciaExpression>;

  // Offset is where the label starts in the source. Its line and column are
  // computed from it when an error about the label is raised.
  TGocciaStatementLabel = record
    Name: string;
    Offset: Integer;
  end;
  TGocciaStatementLabels = array of TGocciaStatementLabel;
  PGocciaStatementLabels = ^TGocciaStatementLabels;

  TGocciaStatement = class(TGocciaASTNode)
  private
    // nil until a label is added. Few statements have one, and a managed
    // field here would have freeing every statement finalize it (#3938).
    FLabels: PGocciaStatementLabels;
    function GetLabelCount: Integer;
    function GetLabel(const AIndex: Integer): string;
    function GetLabelOffset(const AIndex: Integer): Integer;
  public
    destructor Destroy; override;
    procedure AddLabel(const AName: string; const AOffset: Integer);
    property LabelCount: Integer read GetLabelCount;
    property Labels[const AIndex: Integer]: string read GetLabel;
    property LabelOffsets[const AIndex: Integer]: Integer read GetLabelOffset;
  end;

  // Program node. It owns the arena of the parse that produced it, so freeing
  // the program frees the whole tree (see TGocciaASTObject).
  TGocciaProgram = class(TGocciaASTNode)
  private
    FBody: TObjectList<TGocciaStatement>;
    FHasTopLevelAwait: Boolean;
    FHoldsUnrunCode: Boolean;
    FDirectEvalUsage: TGocciaDirectEvalUsage;
    FCoverageHints: TGocciaCoverageHints;
    FNodeArena: TGocciaASTArena;
  public
    property NodeArena: TGocciaASTArena read FNodeArena;
  private
  protected
    class function JoinsArena: Boolean; override;
  public
    { ABody must not own its statements; the program frees the list. }
    constructor Create(const ABody: TObjectList<TGocciaStatement>);
    destructor Destroy; override;
    { Takes ownership of the arena holding this program's nodes. }
    procedure AdoptArena(const AArena: TGocciaASTArena);
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    property Body: TObjectList<TGocciaStatement> read FBody;
    property HasTopLevelAwait: Boolean read FHasTopLevelAwait write FHasTopLevelAwait;
    { The tree holds code that never runs, and nothing has looked for the
      early errors in it that are the compiler's to find: a statement or an
      expression that warning recovery skipped, what a signature or a class
      member without a body holds, the value of an assignment to a call. }
    property HoldsUnrunCode: Boolean read FHoldsUnrunCode
      write FHoldsUnrunCode;
    property DirectEvalUsage: TGocciaDirectEvalUsage read FDirectEvalUsage
      write FDirectEvalUsage;
    { The comments that leave code out of the coverage, when the parse was to
      collect them: a run with coverage. }
    property CoverageHints: TGocciaCoverageHints read FCoverageHints
      write FCoverageHints;
  end;

{ Reports a recorded leaf part, if the parser recorded one. }
procedure VisitPartRange(const AVisitor: TGocciaASTChildVisitor;
  const ARange: TGocciaASTPartRange);

{ Reports each recorded leaf part, in the order given. }
procedure VisitPartRanges(const AVisitor: TGocciaASTChildVisitor;
  const ARanges: TGocciaASTPartRangeArray);

{ Reports each recorded type AFilter selects, with the ranges inside it
  nested between its EnterPart and LeavePart. }
procedure VisitTypeRanges(const AVisitor: TGocciaASTChildVisitor;
  const ARanges: TGocciaTypeRangeArray;
  const AFilter: TGocciaTypeRangeFilter = trfAll);

{ Adds ASource to the end of ATarget. }
procedure AppendTypeRanges(var ATarget: TGocciaTypeRangeArray;
  const ASource: TGocciaTypeRangeArray);

{ Reports each attribute with its key and value inside it. }
procedure VisitImportAttributes(const AVisitor: TGocciaASTChildVisitor;
  const AAttributes: TGocciaImportAttributeRangeArray);

{ Adds one leaf part to the end of ARanges. }
procedure AppendPartRange(var ARanges: TGocciaASTPartRangeArray;
  const AKind: TGocciaASTPartKind; const AStartOffset, AEndOffset: Integer;
  const AFlags: TGocciaASTPartFlags);

{ The arena AST objects created on this thread join, or nil. }
function ActiveASTArena: TGocciaASTArena;
{ Makes AArena the active arena and returns the one it replaces, which the
  caller restores with RestoreASTArena when its parse ends. }
function ActivateASTArena(const AArena: TGocciaASTArena): TGocciaASTArena;
procedure RestoreASTArena(const APrevious: TGocciaASTArena);

// Conservative pre-scan the bytecode compiler uses to decide whether a
// non-arrow function must materialize an implicit arguments object (only
// relevant under --compat-arguments-object). The arguments object
// is observable only through the identifier `arguments` or through direct
// `eval`, and a function's source text spans its whole body — including any
// nested arrow functions, which share the enclosing `arguments`. A body that
// references neither can skip the costly allocation.
//
// The scan must account for Unicode-escaped identifiers: the lexer decodes
// escape sequences inside identifiers, so an escaped spelling of `arguments` or
// `eval` references the object even though the decoded word never appears
// literally in the raw source. Every IdentifierName escape is a \uXXXX /
// \u{...} sequence, so the presence of \u anywhere forces creation. All three
// substring checks
// over-approximate (a comment, string literal, regex, or longer identifier that
// merely contains "arguments"/"eval"/"\u" forces creation), which is always
// safe: it may keep a needless object but never drops a needed one. Empty
// source (synthetic functions) is treated conservatively as "may reference".
function FunctionSourceMayReferenceArgumentsObject(
  const ASourceText: string): Boolean;

implementation

uses
  SysUtils,

  Goccia.NativeLimits,
  Goccia.ThreadState;

threadvar
  GActiveASTArena: TGocciaASTArena;

procedure TGocciaASTChildVisitor.CountStep;
begin
  Inc(FLimitSteps);
  if FLimitSteps >= COMPILE_LIMIT_STEPS then
  begin
    FLimitSteps := 0;
    CheckCompileLimitsNow;
  end;
end;

procedure VisitPartRange(const AVisitor: TGocciaASTChildVisitor;
  const ARange: TGocciaASTPartRange);
begin
  if ARange.EndOffset <= ARange.StartOffset then
    Exit;
  AVisitor.EnterPart(ARange.Kind, ARange.StartOffset, ARange.EndOffset,
    ARange.Flags);
  AVisitor.LeavePart;
end;

procedure VisitPartRanges(const AVisitor: TGocciaASTChildVisitor;
  const ARanges: TGocciaASTPartRangeArray);
var
  I: Integer;
begin
  for I := 0 to High(ARanges) do
    VisitPartRange(AVisitor, ARanges[I]);
end;

procedure VisitImportAttributes(const AVisitor: TGocciaASTChildVisitor;
  const AAttributes: TGocciaImportAttributeRangeArray);
var
  I: Integer;
begin
  for I := 0 to High(AAttributes) do
  begin
    AVisitor.EnterPart(apkImportAttribute, AAttributes[I].StartOffset,
      AAttributes[I].EndOffset, []);
    VisitPartRange(AVisitor, AAttributes[I].Key);
    AVisitor.EnterPart(apkImportAttributeValue,
      AAttributes[I].ValueStartOffset, AAttributes[I].ValueEndOffset, []);
    AVisitor.LeavePart;
    AVisitor.LeavePart;
  end;
end;

procedure VisitTypeRanges(const AVisitor: TGocciaASTChildVisitor;
  const ARanges: TGocciaTypeRangeArray;
  const AFilter: TGocciaTypeRangeFilter);

  procedure VisitFrom(var AIndex: Integer);
  var
    Last: Integer;
  begin
    Last := ARanges[AIndex].SubtreeEnd;
    AVisitor.EnterPart(ARanges[AIndex].Kind, ARanges[AIndex].StartOffset,
      ARanges[AIndex].EndOffset, ARanges[AIndex].Flags);
    Inc(AIndex);
    while AIndex < Last do
      VisitFrom(AIndex);
    AVisitor.LeavePart;
  end;

type
  TSelection = (selAll, selTypeParameters, selThisParameter, selRest);

  // Reports each top-level range ASelection takes, with what it holds.
  procedure VisitSelected(const ASelection: TSelection);
  var
    I: Integer;
    Taken: Boolean;
  begin
    I := 0;
    while I < Length(ARanges) do
    begin
      case ASelection of
        selTypeParameters:
          Taken := ARanges[I].Kind = apkTypeParameterDeclaration;
        selThisParameter:
          Taken := ARanges[I].Kind = apkParameter;
        selRest:
          Taken := not (ARanges[I].Kind in [apkTypeParameterDeclaration,
            apkParameter]);
      else
        Taken := True;
      end;
      if Taken then
        VisitFrom(I)
      else
        I := ARanges[I].SubtreeEnd;
    end;
  end;

begin
  case AFilter of
    trfAll:
      VisitSelected(selAll);
    trfTypeParameters:
      begin
        VisitSelected(selTypeParameters);
        VisitSelected(selThisParameter);
      end;
    trfAfterTypeParameters:
      VisitSelected(selRest);
  end;
end;

procedure AppendTypeRanges(var ATarget: TGocciaTypeRangeArray;
  const ASource: TGocciaTypeRangeArray);
var
  Base, I: Integer;
begin
  if Length(ASource) = 0 then
    Exit;
  if Length(ATarget) = 0 then
  begin
    ATarget := ASource;
    Exit;
  end;
  Base := Length(ATarget);
  SetLength(ATarget, Base + Length(ASource));
  for I := 0 to High(ASource) do
  begin
    ATarget[Base + I] := ASource[I];
    Inc(ATarget[Base + I].SubtreeEnd, Base);
  end;
end;

procedure AppendPartRange(var ARanges: TGocciaASTPartRangeArray;
  const AKind: TGocciaASTPartKind; const AStartOffset, AEndOffset: Integer;
  const AFlags: TGocciaASTPartFlags);
var
  Index: Integer;
begin
  Index := Length(ARanges);
  SetLength(ARanges, Index + 1);
  ARanges[Index].Kind := AKind;
  ARanges[Index].StartOffset := AStartOffset;
  ARanges[Index].EndOffset := AEndOffset;
  ARanges[Index].Flags := AFlags;
end;

function ActiveASTArena: TGocciaASTArena;
begin
  Result := GActiveASTArena;
end;

function ActivateASTArena(const AArena: TGocciaASTArena): TGocciaASTArena;
begin
  Result := GActiveASTArena;
  GActiveASTArena := AArena;
end;

procedure RestoreASTArena(const APrevious: TGocciaASTArena);
begin
  GActiveASTArena := APrevious;
end;

{ TGocciaASTObject }

class function TGocciaASTObject.JoinsArena: Boolean;
begin
  Result := True;
end;

const
  AST_CHUNK_BYTES = 256 * 1024;
  AST_MAX_ARENA_INSTANCE = 4 * 1024;

class function TGocciaASTObject.NewInstance: TObject;
var
  Arena: TGocciaASTArena;
  Size: PtrUInt;
begin
  Arena := GActiveASTArena;
  Size := InstanceSize;
  if (Arena = nil) or (Size > AST_MAX_ARENA_INSTANCE) or not JoinsArena then
    Exit(inherited NewInstance);
  Result := InitInstance(Arena.AllocateInstance(Size));
  TGocciaASTObject(Result).FInArenaMemory := True;
  Arena.Adopt(TGocciaASTObject(Result));
end;

procedure TGocciaASTObject.FreeInstance;
begin
  // Here and not in BeforeDestruction, which an object whose constructor
  // raised an exception is freed without.
  if Assigned(FArena) then
    FArena.Forget(Self);
  if FInArenaMemory then
    CleanupInstance
  else
    inherited FreeInstance;
end;

procedure TGocciaASTObject.AfterConstruction;
begin
  inherited;
  // NewInstance adopted an object placed in arena memory; one too large for
  // a chunk joins here.
  if (not FInArenaMemory) and Assigned(GActiveASTArena) and JoinsArena then
    GActiveASTArena.Adopt(Self);
end;

{ TGocciaASTArena }

constructor TGocciaASTArena.Create;
begin
  inherited Create;
  FObjects := TFPList.Create;
end;

procedure TGocciaASTArena.KeepCoordinates(
  const ACoordinates: TGocciaSourceCoordinates);
begin
  if (ACoordinates <> FLastCoordinates) and Assigned(ACoordinates) then
    KeepNewCoordinates(ACoordinates);
end;

procedure TGocciaASTArena.KeepNewCoordinates(
  const ACoordinates: TGocciaSourceCoordinates);
var
  I: Integer;
begin
  FLastCoordinates := ACoordinates;
  for I := 0 to High(FKeptCoordinates) do
    if FKeptCoordinates[I] = IGocciaSourceCoordinates(ACoordinates) then
      Exit;
  SetLength(FKeptCoordinates, Length(FKeptCoordinates) + 1);
  FKeptCoordinates[High(FKeptCoordinates)] := ACoordinates;
end;

procedure TGocciaASTArena.AbandonMemory;
var
  I: Integer;
begin
  for I := 0 to FChunkCount - 1 do
    FreeMem(FChunks[I]);
  FChunks := nil;
  FChunkCount := 0;
  FBump := nil;
  FBumpEnd := nil;
  FObjects.Count := 0;
  FAbandoned := True;
end;

destructor TGocciaASTArena.Destroy;
var
  I: Integer;
  AObject: TGocciaASTObject;
begin
  // Create that found no memory for the list
  if not Assigned(FObjects) then
    Exit;
  for I := 0 to FObjects.Count - 1 do
  begin
    AObject := TGocciaASTObject(FObjects[I]);
    if not Assigned(AObject) then
      Continue;
    AObject.FArena := nil;
    AObject.Free;
  end;
  FObjects.Free;
  // Every object placed in a chunk has been freed above, or earlier.
  for I := 0 to FChunkCount - 1 do
    FreeMem(FChunks[I]);
  FChunks := nil;
  inherited;
end;

function TGocciaASTArena.AllocateInstance(const ASize: PtrUInt): Pointer;
var
  Size: PtrUInt;
begin
  Size := (ASize + 7) and not PtrUInt(7);
  if (FBump = nil) or (PtrUInt(FBumpEnd - FBump) < Size) then
  begin
    if FChunkCount = Length(FChunks) then
      SetLength(FChunks, FChunkCount * 2 + 16);
    FBump := GetMem(AST_CHUNK_BYTES);
    FBumpEnd := FBump + AST_CHUNK_BYTES;
    FChunks[FChunkCount] := FBump;
    Inc(FChunkCount);
  end;
  Result := FBump;
  Inc(FBump, Size);
end;

procedure TGocciaASTArena.Adopt(const AObject: TGocciaASTObject);
begin
  AObject.FArena := Self;
  AObject.FArenaIndex := FObjects.Add(AObject);
end;

procedure TGocciaASTArena.Forget(const AObject: TGocciaASTObject);
var
  Index: Integer;
begin
  { By slot, not by search: a syntax error inside a long list frees each
    element with the list, and a search from the end would scan past every
    node built after it, quadratic in the size of the parse. }
  Index := AObject.FArenaIndex;
  if (Index < 0) or (Index >= FObjects.Count) or
     (FObjects[Index] <> Pointer(AObject)) then
    Exit;
  if Index = FObjects.Count - 1 then
    FObjects.Count := Index
  else
    FObjects[Index] := nil;
  AObject.FArena := nil;
end;

function TGocciaASTArena.ClassStats(const AMax: Integer): string;
var
  Names: TStringList;
  I, J, Idx: Integer;
  Sizes: array of Int64;
  Counts: array of Int64;
  Total: Int64;
  Best: Integer;
  Obj: TObject;
begin
  Names := TStringList.Create;
  try
    Names.Sorted := False;
    SetLength(Sizes, 0);
    SetLength(Counts, 0);
    Total := 0;
    for I := 0 to FObjects.Count - 1 do
    begin
      Obj := TObject(FObjects[I]);
      if Obj = nil then Continue;
      Idx := Names.IndexOf(Obj.ClassName);
      if Idx < 0 then
      begin
        Idx := Names.Add(Obj.ClassName);
        SetLength(Sizes, Names.Count);
        SetLength(Counts, Names.Count);
        Sizes[Idx] := 0;
        Counts[Idx] := 0;
      end;
      Inc(Sizes[Idx], Obj.InstanceSize);
      Inc(Counts[Idx]);
      Inc(Total, Obj.InstanceSize);
    end;
    Result := Format('arena objects %d, instance bytes %d KB', [FObjects.Count, Total div 1024]) + LineEnding;
    for J := 1 to AMax do
    begin
      Best := -1;
      for I := 0 to Names.Count - 1 do
        if (Sizes[I] > 0) and ((Best < 0) or (Sizes[I] > Sizes[Best])) then Best := I;
      if Best < 0 then Break;
      Result := Result + Format('  %8d KB %9d x %4d B  %s', [Sizes[Best] div 1024, Counts[Best],
        Sizes[Best] div Counts[Best], Names[Best]]) + LineEnding;
      Sizes[Best] := 0;
    end;
  finally
    Names.Free;
  end;
end;

function TGocciaASTArena.GetCount: Integer;
begin
  Result := FObjects.Count;
end;

function FunctionSourceMayReferenceArgumentsObject(
  const ASourceText: string): Boolean;
begin
  Result := (ASourceText = '') or
            (Pos('arguments', ASourceText) > 0) or
            (Pos('eval', ASourceText) > 0) or
            (Pos('\u', ASourceText) > 0);
end;

constructor TGocciaASTNode.Create(const ASpan: TGocciaSourceSpan);
begin
  FSpan := ASpan;
  // A node too large for an arena chunk joins its arena only after this
  // constructor, so the active arena stands in for it here.
  if Assigned(FArena) then
    FArena.KeepCoordinates(ASpan.Coordinates)
  else if Assigned(GActiveASTArena) then
    GActiveASTArena.KeepCoordinates(ASpan.Coordinates);
end;

procedure TGocciaASTNode.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
begin
end;

{ TGocciaExpression }

procedure TGocciaExpression.MarkParenthesized(const AStartOffset,
  AEndOffset: Integer);
begin
  FParenthesized := True;
  { `((x))` marks the inner pair first; the outer pair, seen last, wins. }
  FParenStartOffset := AStartOffset;
  FParenEndOffset := AEndOffset;
end;

function TGocciaExpression.HasParenRange: Boolean;
begin
  Result := FParenEndOffset > FParenStartOffset;
end;

procedure TGocciaExpression.AddTypeAssertion(
  const AKind: TGocciaTypeAssertionKind; const AStartOffset,
  AEndOffset: Integer; const ATypeRanges: TGocciaTypeRangeArray);
var
  Index: Integer;
begin
  Index := Length(FTypeAssertions);
  SetLength(FTypeAssertions, Index + 1);
  FTypeAssertions[Index].Kind := AKind;
  FTypeAssertions[Index].StartOffset := AStartOffset;
  FTypeAssertions[Index].EndOffset := AEndOffset;
  FTypeAssertions[Index].TypeRanges := ATypeRanges;
end;

procedure TGocciaExpression.DropLastTypeAssertion;
begin
  if Length(FTypeAssertions) > 0 then
    SetLength(FTypeAssertions, Length(FTypeAssertions) - 1);
end;

procedure TGocciaExpression.AddTypeRanges(
  const ARanges: TGocciaTypeRangeArray);
begin
  AppendTypeRanges(FTypeRanges, ARanges);
end;

procedure TGocciaExpression.CopyWrappersFrom(const ASource: TGocciaExpression);
var
  Assertion: TGocciaTypeAssertion;
  I: Integer;
begin
  if not Assigned(ASource) then
    Exit;
  if ASource.HasParenRange then
    MarkParenthesized(ASource.ParenStartOffset, ASource.ParenEndOffset);
  for I := 0 to ASource.TypeAssertionCount - 1 do
  begin
    Assertion := ASource.TypeAssertions[I];
    AddTypeAssertion(Assertion.Kind, Assertion.StartOffset,
      Assertion.EndOffset, Assertion.TypeRanges);
  end;
end;

function TGocciaExpression.GetTypeAssertionCount: Integer;
begin
  Result := Length(FTypeAssertions);
end;

function TGocciaExpression.GetTypeAssertion(
  const AIndex: Integer): TGocciaTypeAssertion;
begin
  Result := FTypeAssertions[AIndex];
end;

function TGocciaASTNode.GetLine: Integer;
begin
  Result := FSpan.StartLine;
end;

function TGocciaASTNode.GetColumn: Integer;
begin
  Result := FSpan.StartColumn;
end;

{ TGocciaStatement }

destructor TGocciaStatement.Destroy;
begin
  if Assigned(FLabels) then
    Dispose(FLabels);
  inherited;
end;

function TGocciaStatement.GetLabelCount: Integer;
begin
  if Assigned(FLabels) then
    Result := Length(FLabels^)
  else
    Result := 0;
end;

function TGocciaStatement.GetLabel(const AIndex: Integer): string;
begin
  Result := FLabels^[AIndex].Name;
end;

function TGocciaStatement.GetLabelOffset(const AIndex: Integer): Integer;
begin
  Result := FLabels^[AIndex].Offset;
end;

procedure TGocciaStatement.AddLabel(const AName: string; const AOffset: Integer);
var
  Index: Integer;
begin
  if not Assigned(FLabels) then
    New(FLabels);
  Index := Length(FLabels^);
  SetLength(FLabels^, Index + 1);
  FLabels^[Index].Name := AName;
  FLabels^[Index].Offset := AOffset;
end;

{ TGocciaProgram }

constructor TGocciaProgram.Create(const ABody: TObjectList<TGocciaStatement>);
begin
  if ABody.Count > 0 then
    inherited Create(ABody[0].Span.Cover(ABody[ABody.Count - 1].Span))
  else
    inherited Create(TGocciaSourceSpan.Empty);
  FBody := ABody;
end;

destructor TGocciaProgram.Destroy;
begin
  if Assigned(FBody) then
    FBody.OwnsObjects := False;
  FBody.Free;
  FNodeArena.Free;
  inherited;
end;

class function TGocciaProgram.JoinsArena: Boolean;
begin
  Result := False;
end;

procedure TGocciaProgram.AdoptArena(const AArena: TGocciaASTArena);
begin
  FNodeArena := AArena;
end;

procedure TGocciaProgram.ForEachChild(const AVisitor: TGocciaASTChildVisitor);
var
  I: Integer;
begin
  for I := 0 to FBody.Count - 1 do
    AVisitor.VisitChild(FBody[I]);
end;

initialization
  {$I Goccia.AST.Node.ThreadState.inc}

end.
